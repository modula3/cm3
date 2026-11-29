(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: Coverage.m3                                           *)
(* Last modified on Tue Jan  3 14:45:34 PST 1995 by kalsow     *)
(*      modified on Wed Mar 13 01:32:19 1991 by muller         *)

MODULE Coverage;

IMPORT Text, M3ID, Value, Host, Scanner, Target, TInt, CG, Word;
IMPORT MSIR, MSIRBuilder, MSIREmit;

TYPE
  ProcHead = REF RECORD
    next   : ProcHead;
    proc   : Value.T;
    name   : TEXT;
    offset : INTEGER;
    offsetMSIR : INTEGER := -1;  (* byte offset of cnt[p] (MSIR walk) *)
  END;

CONST
  MaxLine = 100000;

VAR
  Header  : TEXT;
  Trailer : TEXT;

TYPE
  LineSeen = {no, yes, generated};

VAR
  minLine : INTEGER := LAST (INTEGER);
  maxLine : INTEGER := FIRST (INTEGER);
  used    : REF ARRAY OF LineSeen := NIL;
  procs   : ProcHead := NIL;
  nProcs  : INTEGER := 0;
  tbl     : CG.Var := NIL;
  lines_offset : INTEGER;

  (* The MSIR walk's table (D38): a ptr to it, the byte offset of lines[0],
     and the lines it has counted (CountLine's "generated" is the CG walk's;
     both walks run until D25 step 6b). *)
  tblMSIR      : MSIR.Value := NIL;
  linesOffMSIR : INTEGER := 0;
  countedMSIR  : REF ARRAY OF BOOLEAN := NIL;

PROCEDURE NoteLine () =
  VAR line: INTEGER;  file: TEXT;
  BEGIN
    IF (NOT Host.coverage) THEN RETURN END;
    Scanner.Here (file, line);
    IF (line > MaxLine) THEN RETURN END;
    IF NOT Text.Equal (file, Host.filename) THEN RETURN END;
    minLine := MIN (minLine, line);
    maxLine := MAX (maxLine, line);
    WHILE (used = NIL) OR (LAST (used^) < line) DO Expand () END;
    used[line] := LineSeen.yes;
  END NoteLine;

PROCEDURE Expand () =
  BEGIN
    IF (used = NIL) THEN
      used := NEW (REF ARRAY OF LineSeen, 100);
    ELSE
      WITH new = NEW (REF ARRAY OF LineSeen, 2 * NUMBER (used^)) DO
        FOR i := 0 TO LAST (used^) DO new[i] := used[i] END;
        used := new;
      END;
    END;
  END Expand;

PROCEDURE NoteProcedure (v: Value.T) =
  BEGIN
    IF (NOT Host.coverage) THEN RETURN END;
    WITH p = NEW (ProcHead) DO
      p.next   := procs;
      p.proc   := v;
      p.offset := -1;
      procs := p;
    END;
    INC (nProcs);
  END NoteProcedure;

PROCEDURE GenerateTables () =
  VAR
    nLines    := MAX (0, maxLine - minLine) + 1;
    l_header  := TLen (Header);
    l_fname   := TLen (Host.filename);
    l_trailer := TLen (Trailer);
    size    : INTEGER;
    p       : ProcHead;
    i, len  : INTEGER;
  BEGIN
    IF (NOT Host.coverage) THEN RETURN END;

    (* compute the size of the coverrage tables *)
    size := 0;
    INC (size, l_header * Target.Char.size);     (*header*)
    INC (size, Target.Integer.size);             (*timestamp*)
    INC (size, Target.Integer.size);             (*fileLen*)
    INC (size, l_fname * Target.Char.size);      (*file*)
    INC (size, Target.Integer.size);             (*firstLine*)
    INC (size, Target.Integer.size);             (*nLines*)
    INC (size, nLines * Target.Integer.size);    (*lines*)
    INC (size, Target.Integer.size);             (*nProcs*)
    p := procs;  i := 0;
    WHILE (p # NIL) DO
      IF (p.proc # NIL) THEN
        p.name := M3ID.ToText (Value.CName (p.proc));
        len := TLen (p.name);
        INC (size, Target.Integer.size);         (*len[p]*)
        INC (size, len * Target.Char.size);      (*pname[p]*)
        INC (size, Target.Integer.size);         (*cnt[p]*)
        INC (i);
      END;
      p := p.next;
    END;
    INC (size, l_trailer * Target.Char.size);  (*trailer*)

    (* allocate the variable *)
    tbl := CG.Declare_global (M3ID.NoID, size, Target.Address.align,
                              CG.Type.Struct, 0, exported := FALSE, init := TRUE);

    (* initialize the coverage tables *)
    CG.Begin_init (tbl);
    size := 0;

    CG.Init_chars (size, Header, FALSE);
    INC (size, l_header * Target.Char.size);     (*header*)

    (* CG.Init_int (size, Target.Integer.size, TInt.Zero, FALSE); *)
    INC (size, Target.Integer.size);             (*timestamp*)

    CG.Init_intt (size, Target.Integer.size, Text.Length (Host.filename), FALSE);
    INC (size, Target.Integer.size);             (*fileLen*)

    CG.Init_chars (size, Host.filename, FALSE);
    INC (size, l_fname * Target.Char.size);      (*file*)

    CG.Init_intt (size, Target.Integer.size, minLine, FALSE);
    INC (size, Target.Integer.size);             (*firstLine*)

    CG.Init_intt (size, Target.Integer.size, nLines, FALSE);
    INC (size, Target.Integer.size);             (*nLines*)

    lines_offset := size;
    FOR x := 0 TO nLines-1 DO
      IF (used # NIL) AND (used [x+minLine] # LineSeen.no)
        THEN len := 0;
        ELSE len := -1;
      END;
      CG.Init_intt (size, Target.Integer.size, len, FALSE);
      INC (size, Target.Integer.size);    (*lines[x]*)
    END;

    CG.Init_intt (size, Target.Integer.size, i, FALSE);
    INC (size, Target.Integer.size);             (*nProcs*)

    p := procs;
    WHILE (p # NIL) DO
      IF (p.proc # NIL) THEN
        len := TLen (p.name);

        CG.Init_intt (size, Target.Integer.size, Text.Length (p.name), FALSE);
        INC (size, Target.Integer.size);         (*len[p]*)

        CG.Init_chars (size, p.name, FALSE);
        INC (size, len * Target.Char.size);      (*pname[p]*)

        (* CG.Init_int (size, Target.Integer.size, 0, FALSE); *)
        p.offset := size;
        INC (size, Target.Integer.size);         (*cnt[p]*)
      END;
      p := p.next;
    END;

    CG.Init_chars (size, Trailer, FALSE);
    INC (size, l_trailer * Target.Char.size);    (*trailer*)

    CG.End_init (tbl);
  END GenerateTables;

PROCEDURE TLen (t: TEXT): INTEGER =
  VAR Grain := Target.Integer.size DIV Target.Char.size;
  BEGIN
    RETURN (Text.Length (t) + Grain - 1) DIV Grain * Grain;
  END TLen;

PROCEDURE CountLine () =
  VAR line, offset: INTEGER;  file: TEXT;
  BEGIN
    IF (NOT Host.coverage) THEN RETURN END;
    Scanner.Here (file, line);
    IF (line > MaxLine) THEN RETURN END;
    IF NOT Text.Equal (file, Host.filename) THEN RETURN END;
    IF used [line] = LineSeen.generated THEN RETURN END;
    <*ASSERT tbl # NIL*>
    offset := lines_offset + (line - minLine) * Target.Integer.size;
    CG.Load_int (Target.Integer.cg_type, tbl, offset);
    CG.Load_integer (Target.Integer.cg_type, TInt.One);
    CG.Add (Target.Word.cg_type);
    CG.Store_int (Target.Integer.cg_type, tbl, offset);
    used [line] := LineSeen.generated;
  END CountLine;

PROCEDURE CountProcedure (v: Value.T) =
  VAR p: ProcHead;
  BEGIN
    IF (NOT Host.coverage) THEN RETURN END;
    <*ASSERT tbl # NIL*>

    (* find the corresponding Proc *)
    p := procs;
    WHILE (p # NIL) DO
      IF (p.proc = v) THEN EXIT END;
      p := p.next;
    END;
    <*ASSERT p # NIL *>

    CG.Load_int (Target.Integer.cg_type, tbl, p.offset);
    CG.Load_integer (Target.Integer.cg_type, TInt.One);
    CG.Add (Target.Word.cg_type);
    CG.Store_int (Target.Integer.cg_type, tbl, p.offset);
  END CountProcedure;

(*------------------------------------------------------------ MSIR walk ---*)

PROCEDURE GenerateTablesMSIR () =
  VAR
    nLines := MAX (0, maxLine - minLine) + 1;
    ib     := Target.Integer.bytes;
    size   := 0;
    pos    := 0;
    nP     := 0;
    p      : ProcHead;
    bytes  : REF ARRAY OF [0..255];
    words  : REF ARRAY OF MSIR.Value;
    intT   : MSIR.T;
    ca     : MSIR.ConstArray;

  PROCEDURE PutChars (t: TEXT) =
    (* t's characters, padded with zeros to TLen (t) *)
    BEGIN
      FOR k := 0 TO Text.Length (t) - 1 DO
        bytes[pos + k] := ORD (Text.GetChar (t, k));
      END;
      INC (pos, TLen (t));
    END PutChars;

  PROCEDURE PutInt (v: INTEGER) =
    (* v as a target integer, in the target's byte order *)
    BEGIN
      FOR k := 0 TO ib - 1 DO
        WITH b = Word.Extract (v, 8 * k, 8) DO
          IF Target.endian = Target.Endian.Little
            THEN bytes[pos + k] := b;
            ELSE bytes[pos + ib - 1 - k] := b;
          END;
        END;
      END;
      INC (pos, ib);
    END PutInt;

  BEGIN
    IF (NOT Host.coverage) OR (NOT MSIREmit.IsEnabled ())
       OR (MSIREmit.CurrentModule () = NIL) THEN
      RETURN;
    END;

    (* the size of the table, in bytes, as GenerateTables computes it *)
    size := TLen (Header) + 2 * ib + TLen (Host.filename) + 2 * ib
              + nLines * ib + ib + TLen (Trailer);
    p := procs;
    WHILE (p # NIL) DO
      IF (p.proc # NIL) THEN
        p.name := M3ID.ToText (Value.CName (p.proc));
        INC (size, ib + TLen (p.name) + ib);
        INC (nP);
      END;
      p := p.next;
    END;
    bytes := NEW (REF ARRAY OF [0..255], size);
    FOR k := 0 TO size - 1 DO bytes[k] := 0 END;

    PutChars (Header);
    PutInt (0);                                  (*timestamp*)
    PutInt (Text.Length (Host.filename));        (*fileLen*)
    PutChars (Host.filename);                    (*file*)
    PutInt (minLine);                            (*firstLine*)
    PutInt (nLines);                             (*nLines*)
    linesOffMSIR := pos;
    FOR x := 0 TO nLines - 1 DO                  (*lines[x]*)
      IF (used # NIL) AND (used [x + minLine] # LineSeen.no)
        THEN PutInt (0);
        ELSE PutInt (-1);
      END;
    END;
    PutInt (nP);                                 (*nProcs*)
    p := procs;
    WHILE (p # NIL) DO
      IF (p.proc # NIL) THEN
        PutInt (Text.Length (p.name));           (*len[p]*)
        PutChars (p.name);                       (*pname[p]*)
        p.offsetMSIR := pos;
        PutInt (0);                              (*cnt[p]*)
      END;
      p := p.next;
    END;
    PutChars (Trailer);
    <* ASSERT pos = size *>

    (* the bytes as target integers: the array is integer-aligned, so its
       counters can be loaded and stored as integers *)
    intT  := MSIR.TI (Target.Integer.size);
    words := NEW (REF ARRAY OF MSIR.Value, size DIV ib);
    FOR w := 0 TO LAST (words^) DO
      VAR v := 0;
      BEGIN
        FOR k := 0 TO ib - 1 DO
          WITH b = bytes[w * ib + k] DO
            IF Target.endian = Target.Endian.Little
              THEN v := Word.Insert (v, b, 8 * k, 8);
              ELSE v := Word.Insert (v, b, 8 * (ib - 1 - k), 8);
            END;
          END;
        END;
        IF (ib < BYTESIZE (INTEGER)) AND Word.Extract (v, 8 * ib - 1, 1) = 1 THEN
          (* sign-extend a word narrower than the host's *)
          v := Word.Or (v, Word.Shift (-1, 8 * ib));
        END;
        words[w] := MSIR.ConstInt (intT, v);
      END;
    END;
    ca := MSIR.NewConstArray ("m3_coverage", intT, words^);
    MSIR.ConstArraySetWritable (ca);
    MSIR.ModuleAddConstArray (MSIREmit.CurrentModule (), ca);
    tblMSIR := MSIR.ConstArrayValue (ca);
    IF (used # NIL) THEN
      countedMSIR := NEW (REF ARRAY OF BOOLEAN, NUMBER (used^));
      FOR k := 0 TO LAST (countedMSIR^) DO countedMSIR[k] := FALSE END;
    END;
  END GenerateTablesMSIR;

PROCEDURE CountLineMSIR () =
  VAR line: INTEGER;  file: TEXT;
  BEGIN
    IF (tblMSIR = NIL) OR (countedMSIR = NIL)
       OR (NOT MSIRBuilder.InProc ()) THEN
      RETURN;
    END;
    Scanner.Here (file, line);
    IF (line < minLine) OR (line > maxLine) THEN RETURN END;
    IF NOT Text.Equal (file, Host.filename) THEN RETURN END;
    IF countedMSIR [line] THEN RETURN END;
    MSIR.BuildCovCount (MSIRBuilder.CurrentBlock (), tblMSIR,
                        linesOffMSIR + (line - minLine) * Target.Integer.bytes);
    countedMSIR [line] := TRUE;
  END CountLineMSIR;

PROCEDURE CountProcedureMSIR (v: Value.T) =
  VAR p := procs;
  BEGIN
    IF (tblMSIR = NIL) OR (NOT MSIRBuilder.InProc ()) THEN RETURN END;
    WHILE (p # NIL) AND (p.proc # v) DO p := p.next END;
    IF (p = NIL) OR (p.offsetMSIR < 0) THEN RETURN END;
    MSIR.BuildCovCount (MSIRBuilder.CurrentBlock (), tblMSIR, p.offsetMSIR);
  END CountProcedureMSIR;

PROCEDURE RegisterMSIR () =
  BEGIN
    IF (tblMSIR = NIL) OR (NOT MSIRBuilder.InProc ()) THEN RETURN END;
    MSIR.BuildCovRegister (MSIRBuilder.CurrentBlock (), tblMSIR);
  END RegisterMSIR;

PROCEDURE Reset () =
  BEGIN
    tblMSIR := NIL;
    countedMSIR := NIL;
    linesOffMSIR := 0;
    minLine := LAST (INTEGER);
    maxLine := FIRST (INTEGER);
    used    := NIL;
    procs   := NIL;
    nProcs  := 0;
    tbl     := NIL;
  END Reset;

BEGIN
  (* This initialization is designed so that the special header and trailer
     strings recognized by the coverage analyzer don't appear as literals
     in this module. *)
  Header  := "<<";
  Header  := Header & "<<Coverage 1.0";
  Trailer := "Coverage 1.0>>";
  Trailer := Trailer & ">>";
END Coverage.

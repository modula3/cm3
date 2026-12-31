(* RT0.RefHeader is a packed record one word wide.  The runtime reads and
   writes its fields as fields; the compiler reads 'typecode', 'gray' and
   'dirty' from the header word itself (TYPECODE, ISTYPE, NARROW, TYPECASE
   and the GC barriers), and writes a TEXT literal's whole header word.  On
   a little-endian target a field at bit offset o is at bit o of the word;
   on a big-endian target it is at bit W - o - size.  The two views must
   agree on either byte order.

   Checked: the header's typecode against TYPECODE for a REF, an object
   and an open array, before and after a collection; a TEXT literal's
   header against TYPECODE, ISTYPE, NARROW and TYPECASE, and its whole
   header word; the word image of a header record with every field set;
   the store barrier's view of 'dirty'; and 'weak' after WeakRef.FromRef
   with a clean-up. *)

UNSAFE MODULE Main;

IMPORT RT0, RTCollector, WeakRef, Compiler, Word, IO, Fmt;

TYPE
  Hdr = UNTRACED REF RT0.RefHeader;
  R = REF RECORD a, b: INTEGER END;
  O = OBJECT x: INTEGER;  next: REFANY END;
  A = REF ARRAY OF INTEGER;

CONST W = BITSIZE (Word.T);

CONST EndianName = ARRAY Compiler.ENDIAN OF TEXT {"little", "big"};

VAR failures := 0;

PROCEDURE Check (ok: BOOLEAN;  what: TEXT) =
  BEGIN
    IF ok
      THEN IO.Put ("ok   " & what & "\n");
      ELSE IO.Put ("FAIL " & what & "\n");  INC (failures);
    END;
  END Check;

PROCEDURE HeaderOf (r: REFANY): Hdr =
  BEGIN
    RETURN LOOPHOLE (r, ADDRESS) - ADRSIZE (RT0.RefHeader);
  END HeaderOf;

PROCEDURE WordOf (r: REFANY): Word.T =
  BEGIN
    RETURN LOOPHOLE (HeaderOf (r), UNTRACED REF Word.T)^;
  END WordOf;

PROCEDURE Pos (offset, size: CARDINAL): CARDINAL =
  (* where a field at 'offset' of 'size' bits sits in the header word *)
  BEGIN
    IF Compiler.ThisEndian = Compiler.ENDIAN.BIG
      THEN RETURN W - offset - size;
      ELSE RETURN offset;
    END;
  END Pos;

PROCEDURE Put (VAR w: Word.T;  offset, size: CARDINAL;  v: Word.T) =
  BEGIN
    w := Word.Insert (w, v, Pos (offset, size), size);
  END Put;

PROCEDURE Typecodes (r: R;  o: O;  a: A;  when: TEXT) =
  BEGIN
    Check (HeaderOf (r).typecode = TYPECODE (r)
           AND TYPECODE (r) = TYPECODE (R), "REF typecode " & when);
    Check (HeaderOf (o).typecode = TYPECODE (o)
           AND TYPECODE (o) = TYPECODE (O), "object typecode " & when);
    Check (HeaderOf (a).typecode = TYPECODE (a)
           AND TYPECODE (a) = TYPECODE (A), "open array typecode " & when);
  END Typecodes;

TYPE K = {Nil, Ref, Text, Other};

PROCEDURE Kind (x: REFANY): K =
  BEGIN
    TYPECASE x OF
    | NULL => RETURN K.Nil;
    | R => RETURN K.Ref;
    | TEXT => RETURN K.Text;
    ELSE RETURN K.Other;
    END;
  END Kind;

PROCEDURE CleanUp (<*UNUSED*> READONLY w: WeakRef.T;
                   <*UNUSED*> r: REFANY) =
  BEGIN
  END CleanUp;

VAR
  r: R;  o: O;  a: A;  x: REFANY;  t: TEXT;  w: Word.T;
  h: RT0.RefHeader;  wr: WeakRef.T;

BEGIN
  Check (BYTESIZE (RT0.RefHeader) = BYTESIZE (Word.T), "header is one word");

  (* typecodes: the runtime wrote the header, the compiler reads it *)
  r := NEW (R, a := 1, b := 2);
  o := NEW (O, x := 3);
  a := NEW (A, 5);
  Typecodes (r, o, a, "after NEW");
  RTCollector.Collect ();
  Typecodes (r, o, a, "after a collection");

  (* a TEXT literal: the compiler wrote the header, both read it *)
  t := "p457";
  x := t;
  Check (HeaderOf (x).typecode = RT0.TextLitTypecode, "TEXT literal header typecode");
  Check (TYPECODE (x) = RT0.TextLitTypecode, "TEXT literal TYPECODE");
  Check (ISTYPE (x, TEXT) AND NOT ISTYPE (x, R), "TEXT literal ISTYPE");
  Check (NARROW (x, TEXT) = t, "TEXT literal NARROW");
  Check (Kind (x) = K.Text AND Kind (r) = K.Ref, "TEXT literal TYPECASE");
  w := 0;  Put (w, 0, 1, 0);  Put (w, 1, 20, RT0.TextLitTypecode);
  Check (WordOf (x) = w, "TEXT literal header word");

  (* the word image of a header with every field set *)
  h := RT0.RefHeader {forwarded := TRUE, typecode := 16_ABCDE, dirty := FALSE,
                      gray := TRUE, weak := FALSE, marka := TRUE,
                      markb := FALSE, spare := 45};
  w := 0;
  Put (w, 0, 1, 1);  Put (w, 1, 20, 16_ABCDE);  Put (w, 21, 1, 0);
  Put (w, 22, 1, 1);  Put (w, 23, 1, 0);  Put (w, 24, 1, 1);
  Put (w, 25, 1, 0);  Put (w, 26, W - 26, 45);
  Check (LOOPHOLE (h, Word.T) = w, "header word image of a record");
  IF LOOPHOLE (h, Word.T) # w THEN
    IO.Put ("  " & EndianName[Compiler.ThisEndian] & "-endian: got "
            & Fmt.Unsigned (LOOPHOLE (h, Word.T)) & ", expected "
            & Fmt.Unsigned (w) & "\n");
  END;

  (* the store barrier reads 'dirty'; afterwards it must be set *)
  RTCollector.Collect ();
  o.next := r;
  Check (HeaderOf (o).dirty, "dirty after a store into a surviving object");

  (* weak *)
  Check (NOT HeaderOf (r).weak, "no weak before WeakRef.FromRef");
  wr := WeakRef.FromRef (r, CleanUp);
  Check (HeaderOf (r).weak, "weak after WeakRef.FromRef");
  Check (WeakRef.ToRef (wr) = r, "WeakRef.ToRef");
  Check (HeaderOf (r).typecode = TYPECODE (r), "typecode beside weak");

  IF failures = 0
    THEN IO.Put ("OK\n");
    ELSE IO.Put (Fmt.Int (failures) & " FAILED\n");
  END;
END Main.

(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: ArrayType.m3                                          *)
(* Last modified on Tue May 23 15:24:26 PDT 1995 by kalsow     *)
(*      modified on Sun Feb 24 04:39:01 1991 by muller         *)

MODULE ArrayType;

IMPORT Align, M3, M3CG, Type, TypeRep, Error, Token;
IMPORT OpenArrayType, RecordType;
IMPORT Word, Target, TInt, TipeMap, TipeDesc, ErrType;
IMPORT MSIR, MSIRBuilder, MSIRType;
IMPORT WebInfo;
FROM Scanner IMPORT Match, GetToken, cur;

VAR MaxBitSize := LAST (INTEGER);

TYPE
  P = Type.T BRANDED "ArrayType.P" OBJECT
        indexType        : Type.T  := NIL;
        elementType      : Type.T  := NIL;
        alignment        : INTEGER := 0;
        n_elts           : INTEGER := 0;
        elt_align        : INTEGER := 0;
        elt_pack         : INTEGER := 0;
        total_size       : INTEGER := 0;
        fixedDepth       : INTEGER := 0; (* # of dimensions, lazily computed. *) 
        openCousin       : Type.T  := NIL;  (* == ARRAY OF elementType *)
        eltsBitAddressed : BOOLEAN := FALSE;
        (* ^Could be FALSE even if elements are BITS n FOR, if 
            n is divisible by 8. *) 
      OVERRIDES
        check      := Check;
        no_straddle:= IsStraddleFree;
        isEqual    := EqualChk;
        isSubtype  := Subtyper;
        compile    := Compiler;
        initCost   := InitCoster;
        initValue := GenInit;
        describe := Describe;
        mapper     := GenMap;
        gen_desc   := GenDesc;
        fprint     := FPrinter;
      END;

(* EXPORTED: *)
PROCEDURE Parse (): Type.T =
  TYPE TK = Token.T;
  VAR p, p0: P;
  BEGIN
    Match (TK.tARRAY);
    IF (cur.token IN Token.TypeStart) THEN
      p0 := New (NIL, NIL);  p := p0;
      LOOP
        p.indexType := Type.Parse ();
        IF (cur.token # TK.tCOMMA) THEN EXIT END;
        GetToken (); (* , *)
        p.elementType := New (NIL, NIL);
        p := p.elementType;
      END;
      Match (TK.tOF);
      p.elementType := Type.Parse ();
      RETURN p0;
    ELSE
      (* must be an open array *)
      Match (TK.tOF);
      RETURN OpenArrayType.New (Type.Parse ());
    END;
  END Parse;

PROCEDURE Reduce (t: Type.T): P =
  (* Strip Named and Packed.  NIL if that's not an array type. *) 
  BEGIN
    t := Type.StripPacked (t);
    IF (t = NIL) OR (t.info.class # Type.Class.Array) THEN RETURN NIL END;
    RETURN t;
  END Reduce;

(* EXPORTED: *)
PROCEDURE New (index, element: Type.T): Type.T =
  VAR p: P;
  BEGIN
    p := NEW (P);
    TypeRep.Init (p, Type.Class.Array);
    p.indexType  := index;
    p.elementType := element;
    p.fixedDepth  := -1; 
    RETURN p;
  END New;

PROCEDURE FixedDepth (p: P): INTEGER =
  VAR eltType: Type.T;
  BEGIN
    IF p = NIL THEN RETURN 0 END;
    IF p.fixedDepth <= 0 THEN (* Compute it lazily and cache. *) 
      p.fixedDepth := 1;
      eltType := Reduce (p.elementType);
      IF eltType # NIL THEN
        INC (p.fixedDepth, FixedDepth (eltType));
      END;
    END;
    RETURN p.fixedDepth;
  END FixedDepth;

(* EXPORTED: *)
PROCEDURE TotalDepth (t: Type.T): INTEGER =
(* Total number of dimensions of t, open + fixed.
   Works on open array t too. *) 
  VAR p: P; 
  VAR openDepth: INTEGER; 
  BEGIN
    IF t = NIL THEN RETURN 0 END;
    IF OpenArrayType.Is (t) THEN
      openDepth := OpenArrayType.OpenDepth (t);
      p := Reduce (OpenArrayType.NonopenEltType (t));
      RETURN openDepth + FixedDepth (p);
    ELSE
      p := Reduce (t);
      RETURN FixedDepth (p); 
    END;
  END TotalDepth;

(* EXPORTED: *)
PROCEDURE Is (t: Type.T): BOOLEAN =
(* An array type, open or fixed. *)
  VAR p := Reduce (t);
  BEGIN
    IF p # NIL THEN RETURN TRUE
    ELSE RETURN OpenArrayType.Is (t)
    END
  END Is;

(* EXPORTED: *)
PROCEDURE IsFixed (t: Type.T): BOOLEAN =
(* A fixed array type. *)
  VAR p := Reduce (t);
  BEGIN
    RETURN p # NIL;
  END IsFixed;

(* EXPORTED: *)
PROCEDURE Split (t: Type.T;  VAR index, element: Type.T): BOOLEAN =
(* Succeeds on an open array too. *) 
  VAR p := Reduce (t);
  BEGIN
    IF (p # NIL) THEN
      index := p.indexType;  element := p.elementType;
      RETURN TRUE;
    ELSIF OpenArrayType.Split (t, element) THEN
      index := NIL;
      RETURN TRUE;
    ELSE
      RETURN FALSE;
    END;
  END Split;

(* EXPORTED: *)
PROCEDURE EltPack (t: Type.T): INTEGER =
(* If 'array' is an array type, returns the packed size in bits of
   its elements.  If 'array' is an open array type, this is for the
   outermost fixed array dimension, if such exists.  If t is not an
   array type, returns 0. *)
  VAR p := Reduce (t);
  BEGIN
    IF (p # NIL) THEN
      RETURN p.elt_pack;
    ELSIF OpenArrayType.Is (t) THEN
      RETURN OpenArrayType.EltPack (t);
    ELSE
      RETURN 0;
    END;
  END EltPack;

(* EXPORTED: *)
PROCEDURE EltAlign (t: Type.T): INTEGER =
(* If 'array' is an array type, returns the bit alignment of its
   elements.  If t is open, returns the nearest non-open or non-array
   alignment. If array is not an array type, returns Target.Byte. *)
  VAR p:= Reduce (t);
  BEGIN
    IF (p # NIL) THEN
      RETURN p.elt_align;
    ELSIF OpenArrayType.Is (t) THEN
      RETURN OpenArrayType.EltAlign (t);
    ELSE (* Not an array. *) 
      RETURN Target.Byte;
    END;
  END EltAlign;

(* EXPORTED: *)
PROCEDURE OpenCousin (t: Type.T): Type.T =
(* If 't' is an 'ARRAY I OF X', returns 'ARRAY OF X', otherwise
   returns 't'. *)
  VAR p := Reduce (t);
  BEGIN
    IF (p # NIL) THEN
      IF (p.openCousin = NIL) THEN
        p.openCousin := OpenArrayType.New (p.elementType);
      END;
      RETURN p.openCousin;
    ELSE
      RETURN t;
    END;
  END OpenCousin;

(* EXPORTED: *)
PROCEDURE RowsArePadded (t: Type.T;  depth: INTEGER): BOOLEAN =
(* PRE: t is Checked. *)
  VAR index, elt, eindex, eelt: Type.T;  stride, n: INTEGER;
      info: Type.Info;
  BEGIN
    FOR k := 2 TO depth DO
      IF NOT Split (t, index, elt) THEN RETURN FALSE END;
      (* how far apart t's elements are *)
      IF index # NIL THEN
        stride := EltPack (t);
      ELSE
        EVAL Type.CheckInfo (elt, info);
        stride := info.size;
      END;
      (* and how much of that a fixed row's own elements take *)
      IF Split (elt, eindex, eelt) AND eindex # NIL THEN
        IF NOT TInt.ToInt (Type.Number (eindex), n) THEN RETURN FALSE END;
        IF stride # n * EltPack (elt) THEN RETURN TRUE END;
      END;
      t := elt;
    END;
    RETURN FALSE;
  END RowsArePadded;

(* EXPORTED: *)
PROCEDURE PaddedRowsByElement (a, b: Type.T): BOOLEAN =
  VAR depth := MAX (OpenArrayType.OpenDepth (a), OpenArrayType.OpenDepth (b));
  BEGIN
    (* the padded side must be a fixed array, of a shape known statically *)
    IF RowsArePadded (a, depth) AND OpenArrayType.OpenDepth (a) > 0 THEN
      RETURN FALSE;
    END;
    IF RowsArePadded (b, depth) AND OpenArrayType.OpenDepth (b) > 0 THEN
      RETURN FALSE;
    END;
    RETURN TRUE;
  END PaddedRowsByElement;

PROCEDURE LayoutsDiffer (a, b: Type.T): BOOLEAN =
(* PRE: a and b are Checked. *)
  VAR depth := MAX (OpenArrayType.OpenDepth (a), OpenArrayType.OpenDepth (b));
  BEGIN
    RETURN depth > 1 AND Is (a) AND Is (b)
       AND (RowsArePadded (a, depth) OR RowsArePadded (b, depth));
  END LayoutsDiffer;

CONST RowChunk = 56;  (* bits copied at a time: 7 + 56 <= 64 *)

(* Whether the array laid out flat at "flat", of the given sizes, has rows
   that do not fill their bytes, so that its layout is not a dope's; and if
   so the number of rows, the bits of each row's elements, and the bytes
   from one row to the next. *)
PROCEDURE PaddedRows (flat: MSIR.Value;  READONLY sizes: ARRAY OF INTEGER;
                      eltPack: INTEGER;
                      VAR rows, rowBits, rowBytes: INTEGER): BOOLEAN =
  VAR d := NUMBER (sizes);  rowT: MSIR.T;  wb: INTEGER;
  BEGIN
    IF eltPack <= 0 OR eltPack >= Target.Byte OR d < 2 THEN RETURN FALSE END;
    rows := 1;
    FOR k := 0 TO d - 2 DO rows := rows * sizes[k] END;
    rowBits := sizes[d - 1] * eltPack;
    IF rows <= 1 THEN RETURN FALSE END;
    (* The bytes from one row to the next: those of the row's type, which
       are the bytes its elements fill, or more. *)
    rowBytes := (rowBits + Target.Byte - 1) DIV Target.Byte;
    rowT := MSIR.EltType (MSIR.ValueType (flat));
    FOR k := 0 TO d - 2 DO
      IF rowT # NIL AND MSIR.Kind (rowT) = MSIR.TypeKind.FixedArray
        THEN rowT := MSIR.FixedArrayElt (rowT);
        ELSE rowT := NIL;
      END;
    END;
    IF rowT # NIL AND MSIR.Kind (rowT) = MSIR.TypeKind.FixedArray THEN
      wb := MSIR.BitWidth (MSIR.FixedArrayElt (rowT));
      IF 0 < wb AND wb <= Target.Byte THEN  (* bytes, or a BOOLEAN in each *)
        rowBytes := MAX (rowBytes, MSIR.FixedArrayLen (rowT));
      END;
    END;
    RETURN rowBytes * Target.Byte # rowBits;
  END PaddedRows;

(* EXPORTED: *)
PROCEDURE FlatData (flat: MSIR.Value;  READONLY sizes: ARRAY OF INTEGER;
                    eltPack: INTEGER): MSIR.Value =
  VAR
    intT := MSIR.TI (Target.Integer.size);
    rows, rowBits, rowBytes, total, full, tail, wb: INTEGER;
    b: MSIR.Block;  copy, r, c, src, pos, at, v: MSIR.Value;
    l, lc: MSIRBuilder.CountedLoop;
  BEGIN
    IF NOT PaddedRows (flat, sizes, eltPack, rows, rowBits, rowBytes) THEN
      RETURN flat;
    END;
    total    := (rows * rowBits + Target.Byte - 1) DIV Target.Byte;
    full     := rowBits DIV RowChunk;
    tail     := rowBits MOD RowChunk;
    b := MSIRBuilder.CurrentBlock ();
    IF b = NIL THEN RETURN NIL END;
    copy := MSIR.BuildAlloca (b, "", MSIR.TI (Target.Byte));
    IF total > 1 THEN MSIR.AllocaSetCount (copy, total) END;
    MSIRBuilder.EmitZeroBytes (copy, total);
    r := MSIRBuilder.BeginCountedLoop (MSIR.ConstInt (intT, rows), l);
    IF r = NIL THEN RETURN NIL END;
    b := MSIRBuilder.CurrentBlock ();
    src := MSIR.BuildPtrAddDyn (b, "", flat,
             MSIR.BuildIMul (b, "", r, MSIR.ConstInt (intT, rowBytes)));
    pos := MSIR.BuildIMul (b, "", r, MSIR.ConstInt (intT, rowBits));
    IF full > 0 THEN
      c := MSIRBuilder.BeginCountedLoop (MSIR.ConstInt (intT, full), lc);
      IF c = NIL THEN RETURN NIL END;
      b := MSIRBuilder.CurrentBlock ();
      at := MSIR.BuildIMul (b, "", c, MSIR.ConstInt (intT, RowChunk));
      v := MSIRBuilder.ExtractRawAt (src, at, RowChunk);
      MSIRBuilder.InsertBitsAt (copy,
        MSIR.BuildIAdd (MSIRBuilder.CurrentBlock (), "", pos, at), RowChunk, v);
      MSIRBuilder.EndCountedLoop (lc);
    END;
    IF tail > 0 THEN
      v := MSIRBuilder.ExtractRawBits (src, full * RowChunk, tail, wb);
      MSIRBuilder.InsertBitsAt (copy,
        MSIR.BuildIAdd (MSIRBuilder.CurrentBlock (), "", pos,
                        MSIR.ConstInt (intT, full * RowChunk)),
        tail, v);
    END;
    MSIRBuilder.EndCountedLoop (l);
    RETURN copy;
  END FlatData;

(* EXPORTED: *)
PROCEDURE UnflatData (dst, src: MSIR.Value;
                      READONLY sizes: ARRAY OF INTEGER;  eltPack: INTEGER) =
  VAR
    intT := MSIR.TI (Target.Integer.size);
    rows, rowBits, rowBytes, full, tail, n: INTEGER;
    b: MSIR.Block;  r, c, row, pos, at, v: MSIR.Value;
    l, lc: MSIRBuilder.CountedLoop;
  BEGIN
    IF NOT PaddedRows (dst, sizes, eltPack, rows, rowBits, rowBytes) THEN
      n := 1;
      FOR k := 0 TO LAST (sizes) DO n := n * sizes[k] END;
      IF eltPack > 0 THEN
        MSIRBuilder.EmitMemcpy (dst, src, (n * eltPack + Target.Byte - 1)
                                            DIV Target.Byte,
                                0 (* elements under a byte *));
      END;
      RETURN;
    END;
    full := rowBits DIV RowChunk;
    tail := rowBits MOD RowChunk;
    r := MSIRBuilder.BeginCountedLoop (MSIR.ConstInt (intT, rows), l);
    IF r = NIL THEN RETURN END;
    b := MSIRBuilder.CurrentBlock ();
    row := MSIR.BuildPtrAddDyn (b, "", dst,
             MSIR.BuildIMul (b, "", r, MSIR.ConstInt (intT, rowBytes)));
    pos := MSIR.BuildIMul (b, "", r, MSIR.ConstInt (intT, rowBits));
    IF full > 0 THEN
      c := MSIRBuilder.BeginCountedLoop (MSIR.ConstInt (intT, full), lc);
      IF c = NIL THEN RETURN END;
      b := MSIRBuilder.CurrentBlock ();
      at := MSIR.BuildIMul (b, "", c, MSIR.ConstInt (intT, RowChunk));
      v := MSIRBuilder.ExtractRawAt (src, MSIR.BuildIAdd (b, "", pos, at),
                                     RowChunk);
      MSIRBuilder.InsertBitsAt (row, at, RowChunk, v);
      MSIRBuilder.EndCountedLoop (lc);
    END;
    IF tail > 0 THEN
      b := MSIRBuilder.CurrentBlock ();
      at := MSIR.ConstInt (intT, full * RowChunk);
      v := MSIRBuilder.ExtractRawAt (src, MSIR.BuildIAdd (b, "", pos, at), tail);
      MSIRBuilder.InsertBitsAt (row, at, tail, v);
    END;
    MSIRBuilder.EndCountedLoop (l);
  END UnflatData;

(* EXPORTED: *)
PROCEDURE EltsAreBitAddressed (t: Type.T): BOOLEAN =
(* PRE: t is Checked. *)
  VAR p:= Reduce (t);
  BEGIN
    RETURN (p # NIL) AND (p.eltsBitAddressed);
  END EltsAreBitAddressed;

(* EXPORTED: *)
(* Externally dispatched-to: *) 
PROCEDURE Check (p: P) =
  VAR min_size: INTEGER;
  VAR elt_info: Type.Info;
  BEGIN
    p.indexType := Type.Check (p.indexType);
    IF NOT Type.IsOrdinal (p.indexType) THEN
      Error.Msg ("Array index type must be an ordinal type (2.2.3).");
      p.indexType := ErrType.T;
    END;

    p.elementType := Type.CheckInfo (p.elementType, (*OUT*) elt_info);
    IF (elt_info.class = Type.Class.OpenArray) THEN
      Error.Msg ("Fixed array element type cannot be open array (2.2.3).");
    END;

    IF NOT TInt.ToInt (Type.Number (p.indexType), (*OUT*) p.n_elts) THEN
      Error.Msg ("CM3 restriction: array type has too many elements");
(* FIXME: Tell the user how many are allowed.*)
(* FIXME: Cross-compile 32-bit host to 64-bit target. *)
      p.n_elts := 1;
    END;

    p.elt_align := elt_info.alignment;
    IF (elt_info.class = Type.Class.Packed) THEN
      (* Find an element alignment that won't cause word straddle. *)
      p.elt_pack  := elt_info.size; (* The BITS n size. *)
      p.alignment := ArrayAlignWithPackedElts (p);
      p.eltsBitAddressed
         := (p.elt_pack < Target.Byte) OR (p.elt_pack MOD p.alignment # 0);
    ELSE
      (* Natural element alignment is the alignment of the whole array. *)
      p.elt_pack := RecordType.RoundUp (elt_info.size, elt_info.alignment); 
      p.alignment := elt_info.alignment;
      p.eltsBitAddressed := FALSE;
    END;

    IF (p.n_elts > 0) AND (p.elt_pack > 0)
      AND (p.n_elts > MaxBitSize DIV p.elt_pack) THEN
      Error.Msg ("CM3 restriction: array type too large");
(* FIXME: Tell the user how large it can be.*)
(* FIXME: Cross-compile 32-bit host to 64-bit target. *)
      min_size := 0;
      p.total_size := 0;
    ELSE
      min_size := p.elt_pack * p.n_elts;
      p.total_size := RecordType.RoundUp (min_size, p.alignment);
    END;

    p.info.size      := p.total_size;
    p.info.min_size  := min_size;
    p.info.alignment := p.alignment;
    p.info.mem_type  := M3CG.Type.Struct;
    p.info.stk_type  := M3CG.Type.Addr;
    p.info.class     := Type.Class.Array;
    p.info.isTraced  := elt_info.isTraced;
    p.info.isEmpty   := elt_info.isEmpty;
    p.info.isSolid   := elt_info.isSolid
                        AND (p.elt_pack <= elt_info.size)
                        AND (p.total_size <= min_size);
    p.info.hash      := Word.Plus (Word.Times (23, p.n_elts),
                              Word.Times (29, p.elt_pack));
  END Check;

PROCEDURE ArrayAlignWithPackedElts (p: P): INTEGER =
(* The smallest alignment of the whole array that will statically ensure
   elements won't straddle word boundaries, ensured either because
   the entire array ends before crossing a word boundary, or because 
   word boundaries occur only at element boundaries. *) 
  VAR trialAlign, offset: INTEGER;
  BEGIN
    FOR a := FIRST (Target.Alignments) (* Smallest *)
             TO LAST (Target.Alignments) DO
      trialAlign := Target.Alignments[a];
      IF trialAlign > Target.Word.align THEN EXIT END; 
      offset := Target.Word.size;
      LOOP (* Backwards through multiples of trialAlign within a word. *)
        DEC (offset, trialAlign);
        IF NOT IsStraddleFree (p, offset, IsEltOrField := TRUE) THEN EXIT
        ELSIF offset <= 0 THEN RETURN trialAlign
        END
      END;
    END;
    Error.Msg
      ("CM3 restriction: Scalars in packed array elements cannot cross "
        & "word boundaries (2.2.5).");
    RETURN Target.Byte;
  END ArrayAlignWithPackedElts;

(* Externally dispatched-to: *) 
PROCEDURE IsStraddleFree
  (p: P;  offset: INTEGER; <*UNUSED*> IsEltOrField: BOOLEAN): BOOLEAN =
  VAR x0 := offset MOD Target.Word.size;  x := x0;
  BEGIN
    FOR i := 0 TO p.n_elts-1 DO
      IF NOT Type.StraddleFreeScalars
               (p.elementType, offs := x, IsEltOrField := TRUE)
      THEN RETURN FALSE
      END;
      x := (x + p.elt_pack) MOD Target.Word.size;
      IF (x = x0) THEN EXIT END;
    END;
    RETURN TRUE;
  END IsStraddleFree;

(* Externally dispatched-to: *) 
PROCEDURE Compiler (p: P) =
  VAR self, index, elt: INTEGER;
  BEGIN
    Type.Compile (p.indexType);
    Type.Compile (p.elementType);
    self  := Type.GlobalUID (p);
    index := Type.GlobalUID (p.indexType);
    elt   := Type.GlobalUID (p.elementType);
    WebInfo.Declare_array (self, index, elt, p.total_size);
  END Compiler;

(* Externally dispatched-to: *) 
PROCEDURE EqualChk (a: P;  t: Type.T;  x: Type.Assumption): BOOLEAN =
  VAR b: P := t;
  BEGIN
    RETURN Type.IsEqual (a.elementType, b.elementType, x)
       AND Type.IsEqual (a.indexType, b.indexType, x);
  END EqualChk;

(* Externally dispatched-to: *) 
PROCEDURE Subtyper (a: P;  tb: Type.T): BOOLEAN =
  VAR ta, eb: Type.T;  b: P;
  BEGIN
    ta := a;

    (* peel off the fixed dimensions of A and matching open dimensions of B *)
    LOOP
      a := Reduce (ta);
      IF (a = NIL) OR NOT OpenArrayType.Split (tb, eb) THEN EXIT END;
      ta := a.elementType;
      tb := eb;
    END;

    (* peel off the fixed dimensions as long as the sizes are equal *)
    LOOP
      a := Reduce (ta);  b := Reduce (tb);
      IF (a = NIL) OR (b = NIL) THEN EXIT END;
      IF (a.indexType # b.indexType) THEN
        IF NOT TInt.EQ (Type.Number (a.indexType), Type.Number (b.indexType))
        THEN
          RETURN FALSE;
        END;
      END;
      ta := a.elementType;
      tb := b.elementType;
    END;

    RETURN Type.IsEqual (ta, tb, NIL);
  END Subtyper;

(* Externally dispatched-to: *) 
PROCEDURE InitCoster (p: P; zeroed: BOOLEAN): INTEGER =
  VAR n, m, res: Target.Int;  x: INTEGER;
  BEGIN
    x := Type.InitCost (p.elementType, zeroed);
    IF NOT TInt.FromInt (x, m) THEN
      RETURN LAST (INTEGER);
    END;
    n := Type.Number (p.indexType);
    IF TInt.LT (n, TInt.Zero) THEN (*open array?*) RETURN 20 * x END;
    IF NOT TInt.Multiply (m, n, res) THEN RETURN LAST (INTEGER) END;
    IF NOT TInt.ToInt (res, x) THEN RETURN LAST (INTEGER) END;
    RETURN x;
  END InitCoster;

CONST MaxUnrolledInits = 4;      (* element inits emitted inline *)
      MaxSubByteInits  = 256;    (* likewise, of elements not on bytes *)

PROCEDURE GenInit (p: P;  base: MSIR.Value;  bitOff: INTEGER;
                   zeroed: BOOLEAN) =
  VAR
    intT := MSIR.TI (Target.Integer.size);
    l    : MSIRBuilder.CountedLoop;
    idx, arr, elt : MSIR.Value;
    b    : MSIR.Block;
  BEGIN
    IF p.n_elts <= 0 THEN RETURN END;
    IF p.elt_pack MOD Target.Byte # 0 OR bitOff MOD Target.Byte # 0 THEN
      IF p.n_elts <= MaxSubByteInits THEN
        FOR i := 0 TO p.n_elts - 1 DO
          Type.InitValue (p.elementType, base, bitOff + i * p.elt_pack, zeroed);
        END;
      ELSE
        (* A loop over groups of elements that are a whole number of bytes
           together (two of four bits, eight of twelve): each element of a
           group is at a known bit offset from the group's first byte.
           Then the elements left over. *)
        VAR per  := Target.Byte DIV Align.GCD (p.elt_pack, Target.Byte);
            full := p.n_elts DIV per;
            grp  : MSIR.Value;
        BEGIN
          b := MSIRBuilder.CurrentBlock ();
          IF b = NIL THEN RETURN END;
          idx := MSIRBuilder.BeginCountedLoop (MSIR.ConstInt (intT, full), l);
          IF idx = NIL THEN RETURN END;
          b := MSIRBuilder.CurrentBlock ();
          grp := MSIR.BuildPtrAddDyn (b, "", base,
                   MSIR.BuildIMul (b, "", idx,
                     MSIR.ConstInt (intT, per * p.elt_pack DIV Target.Byte)));
          FOR k := 0 TO per - 1 DO
            Type.InitValue (p.elementType, grp, bitOff + k * p.elt_pack, zeroed);
          END;
          MSIRBuilder.EndCountedLoop (l);
          FOR i := full * per TO p.n_elts - 1 DO
            Type.InitValue (p.elementType, base, bitOff + i * p.elt_pack, zeroed);
          END;
        END;
      END;
    ELSIF p.n_elts <= MaxUnrolledInits THEN
      FOR i := 0 TO p.n_elts - 1 DO
        Type.InitValue (p.elementType, base, bitOff + i * p.elt_pack, zeroed);
      END;
    ELSE
      b := MSIRBuilder.CurrentBlock ();
      IF b = NIL THEN RETURN END;
      arr := MSIRBuilder.BuildPtrByteOff (b, "", base, bitOff DIV Target.Byte);
      idx := MSIRBuilder.BeginCountedLoop (MSIR.ConstInt (intT, p.n_elts), l);
      IF idx = NIL THEN RETURN END;
      b := MSIRBuilder.CurrentBlock ();
      elt := MSIR.BuildPtrAddDyn (b, "", arr,
               MSIR.BuildIMul (b, "", idx,
                 MSIR.ConstInt (intT, p.elt_pack DIV Target.Byte)));
      Type.InitValue (p.elementType, elt, 0, zeroed);
      MSIRBuilder.EndCountedLoop (l);
    END;
  END GenInit;

(* The array type in m's type table (O24): the MSIR array its code uses,
   or, where that is bytes (elements packed off a byte), one built for the
   table, of its elements at their stride. *)
PROCEDURE Describe (p: P;  m: MSIR.Module) =
  VAR uid := Type.GlobalUID (p);  t := MSIRType.Translate (p);
      elt: MSIR.T;
  BEGIN
    IF t = NIL OR MSIR.Kind (t) # MSIR.TypeKind.FixedArray
       OR MSIR.TypeUID (t) # uid THEN
      elt := MSIRType.FieldType (p.elementType);
      IF elt = NIL THEN RETURN END;
      t := MSIR.TFixedArray (p.n_elts, elt);
      MSIR.SetTypeUID (t, uid);
      MSIR.SetTypeAlign (t, p.info.alignment);
      MSIR.SetArrayStride (t, p.elt_pack);
    END;
    MSIR.ModuleAddType (m, t);
    IF RecordType.HeldInline (p.elementType) THEN
      Type.Describe (p.elementType);
    END;
  END Describe;

(* Externally dispatched-to: *) 
PROCEDURE GenMap (p: P;  offset, size: INTEGER;  refs_only: BOOLEAN) =
  BEGIN
    EVAL size;
    IF (p.n_elts <= 0) THEN RETURN END;
    TipeMap.Add (offset, TipeMap.Op.Mark, 0);
    Type.GenMap (p.elementType, offset, p.elt_pack, refs_only);
    TipeMap.Add (offset + p.elt_pack, TipeMap.Op.Array_1, p.n_elts);
    TipeMap.SetCursor (offset + p.total_size);
  END GenMap;

(* Externally dispatched-to: *) 
PROCEDURE GenDesc (p: P) =
  BEGIN
    IF TipeDesc.AddO (TipeDesc.Op.Array, p) THEN
      TipeDesc.AddX (Type.Number (p.indexType));
      Type.GenDesc (p.elementType);
    END;
  END GenDesc;

(* Externally dispatched-to: *) 
PROCEDURE FPrinter (p: P;  VAR x: M3.FPInfo) =
  BEGIN
    x.tag      := "ARRAY";
    x.n_nodes  := 2;
    x.nodes[0] := p.indexType;
    x.nodes[1] := p.elementType;
  END FPrinter;

BEGIN
END ArrayType.

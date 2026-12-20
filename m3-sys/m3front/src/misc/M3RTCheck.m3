(* Copyright (C) 2026, the CM3 contributors.                   *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

MODULE M3RTCheck;

IMPORT M3ID, Scope, Value, Type, RecordType, RefType, EnumType, Field;
IMPORT Expr, Error, Scanner, Target, TInt, M3RT, Fmt;

(* What is checked.

   The tables below (CheckRT0, CheckRTExFrame) are the contract between
   the runtime's declarations and M3RT: one line per field, naming the
   field as the runtime declares it, the M3RT value for its offset, and its
   size.  The sizes are those M3RT's own comments and Init's increments
   give: "I" for an INTEGER field (M3RT's IP), "A" for an ADDRESS, REF or
   PROCEDURE field (AP), 8 for a byte, 64 for the fingerprint.  Everything
   is in bits and for the current target, so a 32-bit target checks its
   own layout.

     RT0 record (or type)  M3RT
     --------------------  ----------------------------------------------
     ModuleInfo            MI_*, MI_SIZE
     ImportInfo            II_*, II_SIZE
     ProcInfo              PI_*, PI_SIZE
     Revelation            RV_*, RV_SIZE
     Typecell              TC_*, TC_SIZE, TC_ALIGN  (brand_ptr = TC_brand)
     ObjectTypecell        OTC_*, OTC_SIZE  (common = a Typecell at 0)
     ArrayTypecell         ATC_*, ATC_SIZE  (common = a Typecell at 0)
     ProcedureClosure      CL_*, CL_SIZE;  ClosureMarker = CL_marker_value
     ExceptionDesc         ED_*, ED_SIZE
     RaiseActivation       EA_*, EA_SIZE
     RefHeaderBits         RH_* bit offsets and sizes; RefHeader and
                           RefHeaderBits are one word each (see below)
     TypeKind              TypeKind, element by element
     NilTypecode ...       NULL_typecode ... MUTEX_typecode

     RTExFrame (ex_frame)  M3RT
     --------------------  ----------------------------------------------
     Frame^                EF_next, EF_class, EF_SIZE
     PF1^                  EF1_*, EF1_SIZE  (info = a RaiseActivation)
     PF2^                  EF2_*, EF2_SIZE
     PF3^                  EF3_*, EF3_SIZE
     PF4^                  EF4_*, EF4_SIZE
     ScopeKind             HandlerClass, element by element
     Alloca_jmpbuf         Target.Alloca_jmpbuf

   RTExFrame is compiled only for targets that use ex_frame, so its frames
   are checked when such a target builds m3core.  RTException, which once
   declared the activation, now uses RT0.RaiseActivation.

   What is not checked, and why.

   - OA_* (the open-array dope): the compiler's own, with no runtime
     declaration (D24).
   - EX_* (scope descriptors for stack walkers): no runtime declares them
     and no part of the compiler uses them.
   - MUTEX_acquire, MUTEX_release: method offsets in MUTEX's method suite,
     which MutexRep declares as an object type, not a record.
   - RT0.TypeLink and the brand record behind RT0.BrandPtr: M3RT has no
     constants for them; the compiler lays them out from Target.
   - The object header's bits as the runtime reads them.  RT0 states the
     header twice: RefHeader, the word the runtime reads through RT0's
     accessors, which extract fields at literal bit positions in RT0.m3
     (code, not a declaration, so not checked here); and RefHeaderBits,
     the packed record that is its "conceptual definition", whose fields
     are checked against RH_*.  The front end's offsets in a packed record
     are logical bit numbers, the same on every target; the lowerings
     place them in the target's byte order, as CG does (MSIRBuilder, "the
     byte order of packed bits"), so on a big-endian target a field's
     logical bit k is not Word bit k of the header word, and RT0's
     accessors and the packed record agree only on a little-endian one
     (D24's third point, the header as a packed record again, would make
     the record the only statement).  M3RT has no RH_SIZE: the compiler
     takes the header to be one word, Target.Address.size bits, and that
     is what is checked. *)

VAR
  rt0, rtExFrame := M3ID.NoID;

  (* the record being checked *)
  recName   : TEXT;
  recType   : Type.T;
  recInfo   : Type.Info;
  recOrigin : INTEGER;

PROCEDURE Unit (name: M3ID.T;  interface: BOOLEAN;  scope: Scope.T) =
  BEGIN
    IF rt0 = M3ID.NoID THEN
      rt0 := M3ID.Add ("RT0");
      rtExFrame := M3ID.Add ("RTExFrame");
    END;
    IF interface AND name = rt0 THEN
      CheckRT0 (scope);
    ELSIF NOT interface AND name = rtExFrame THEN
      CheckRTExFrame (scope);
    END;
  END Unit;

(*------------------------------------------------------------- RT0 ---*)

PROCEDURE CheckRT0 (s: Scope.T) =
  CONST U = "RT0";
  VAR
    I := Target.Integer.size;  (* an INTEGER field: M3RT's IP *)
    A := Target.Address.size;  (* an ADDRESS, REF or PROCEDURE field: AP *)
  BEGIN
    IF Record (s, U, "ModuleInfo") THEN
      F ("file",           "MI_file",           M3RT.MI_file,           A);
      F ("type_cells",     "MI_type_cells",     M3RT.MI_type_cells,     A);
      F ("type_cell_ptrs", "MI_type_cell_ptrs", M3RT.MI_type_cell_ptrs, A);
      F ("full_rev",       "MI_full_rev",       M3RT.MI_full_rev,       A);
      F ("partial_rev",    "MI_part_rev",       M3RT.MI_part_rev,       A);
      F ("proc_info",      "MI_proc_info",      M3RT.MI_proc_info,      A);
      F ("try_scopes",     "MI_try_scopes",     M3RT.MI_try_scopes,     A);
      F ("var_map",        "MI_var_map",        M3RT.MI_var_map,        A);
      F ("gc_map",         "MI_gc_map",         M3RT.MI_gc_map,         A);
      F ("imports",        "MI_imports",        M3RT.MI_imports,        A);
      F ("link_state",     "MI_link_state",     M3RT.MI_link_state,     I);
      F ("binder",         "MI_binder",         M3RT.MI_binder,         A);
      F ("gc_flags",       "MI_gc_flags",       M3RT.MI_gc_flags,       I);
      Size ("MI_SIZE", M3RT.MI_SIZE);
    END;

    IF Record (s, U, "ImportInfo") THEN
      F ("import", "II_import", M3RT.II_import, A);
      F ("binder", "II_binder", M3RT.II_binder, A);
      F ("next",   "II_next",   M3RT.II_next,   A);
      Size ("II_SIZE", M3RT.II_SIZE);
    END;

    IF Record (s, U, "ProcInfo") THEN
      F ("proc", "PI_proc", M3RT.PI_proc, A);
      F ("name", "PI_name", M3RT.PI_name, A);
      Size ("PI_SIZE", M3RT.PI_SIZE);
    END;

    IF Record (s, U, "Revelation") THEN
      F ("lhs_id", "RV_lhs_id", M3RT.RV_lhs_id, I);
      F ("rhs_id", "RV_rhs_id", M3RT.RV_rhs_id, I);
      Size ("RV_SIZE", M3RT.RV_SIZE);
    END;

    IF Record (s, U, "Typecell") THEN
      F ("typecode",      "TC_typecode",      M3RT.TC_typecode,      I);
      F ("selfID",        "TC_selfID",        M3RT.TC_selfID,        I);
      F ("fp",            "TC_fp",            M3RT.TC_fp,            64);
      F ("traced",        "TC_traced",        M3RT.TC_traced,        8);
      F ("kind",          "TC_kind",          M3RT.TC_kind,          8);
      F ("link_state",    "TC_link_state",    M3RT.TC_link_state,    8);
      F ("dataAlignment", "TC_dataAlignment", M3RT.TC_dataAlignment, 8);
      F ("dataSize",      "TC_dataSize",      M3RT.TC_dataSize,      I);
      F ("type_map",      "TC_type_map",      M3RT.TC_type_map,      A);
      F ("gc_map",        "TC_gc_map",        M3RT.TC_gc_map,        A);
      F ("type_desc",     "TC_type_desc",     M3RT.TC_type_desc,     A);
      F ("initProc",      "TC_initProc",      M3RT.TC_initProc,      A);
      F ("brand_ptr",     "TC_brand",         M3RT.TC_brand,         A);
      F ("name",          "TC_name",          M3RT.TC_name,          A);
      F ("next",          "TC_next",          M3RT.TC_next,          A);
      Size ("TC_SIZE", M3RT.TC_SIZE);
      Align ("TC_ALIGN", M3RT.TC_ALIGN);
    END;

    IF Record (s, U, "ObjectTypecell") THEN
      F ("common",         "TC_SIZE",            0, M3RT.TC_SIZE);
      F ("parentID",       "OTC_parentID",       M3RT.OTC_parentID,       I);
      F ("linkProc",       "OTC_linkProc",       M3RT.OTC_linkProc,       A);
      F ("dataOffset",     "OTC_dataOffset",     M3RT.OTC_dataOffset,     I);
      F ("methodOffset",   "OTC_methodOffset",   M3RT.OTC_methodOffset,   I);
      F ("methodSize",     "OTC_methodSize",     M3RT.OTC_methodSize,     I);
      F ("defaultMethods", "OTC_defaultMethods", M3RT.OTC_defaultMethods, A);
      F ("parent",         "OTC_parent",         M3RT.OTC_parent,         A);
      Size ("OTC_SIZE", M3RT.OTC_SIZE);
    END;

    IF Record (s, U, "ArrayTypecell") THEN
      F ("common",      "TC_SIZE",         0, M3RT.TC_SIZE);
      F ("nDimensions", "ATC_nDimensions", M3RT.ATC_nDimensions, I);
      F ("elementSize", "ATC_elementSize", M3RT.ATC_elementSize, I);
      Size ("ATC_SIZE", M3RT.ATC_SIZE);
    END;

    IF Record (s, U, "ProcedureClosure") THEN
      F ("marker", "CL_marker", M3RT.CL_marker, I);
      F ("proc",   "CL_proc",   M3RT.CL_proc,   A);
      F ("frame",  "CL_frame",  M3RT.CL_frame,  A);
      Size ("CL_SIZE", M3RT.CL_SIZE);
    END;
    Const (s, U, "ClosureMarker", "CL_marker_value", M3RT.CL_marker_value);

    IF Record (s, U, "ExceptionDesc") THEN
      F ("uid",      "ED_uid",      M3RT.ED_uid,      I);
      F ("name",     "ED_name",     M3RT.ED_name,     A);
      F ("implicit", "ED_implicit", M3RT.ED_implicit, I);
      Size ("ED_SIZE", M3RT.ED_SIZE);
    END;

    IF Record (s, U, "RaiseActivation") THEN
      F ("exception", "EA_exception", M3RT.EA_exception, A);
      F ("arg",       "EA_arg",       M3RT.EA_arg,       A);
      F ("module",    "EA_module",    M3RT.EA_module,    A);
      F ("line",      "EA_line",      M3RT.EA_line,      I);
      F ("pc",        "EA_pc",        M3RT.EA_pc,        A);
      F ("info0",     "EA_info0",     M3RT.EA_info0,     A);
      F ("info1",     "EA_info1",     M3RT.EA_info1,     A);
      F ("un_except", "EA_un_except", M3RT.EA_un_except, A);
      F ("un_arg",    "EA_un_arg",    M3RT.EA_un_arg,    A);
      Size ("EA_SIZE", M3RT.EA_SIZE);
    END;

    (* The object header: see "What is not checked" above. *)
    IF Record (s, U, "RefHeaderBits") THEN
      F ("forwarded", "RH_forwarded_offset", M3RT.RH_forwarded_offset,
                                              M3RT.RH_forwarded_size);
      F ("typecode",  "RH_typecode_offset",  M3RT.RH_typecode_offset,
                                              M3RT.RH_typecode_size);
      F ("dirty",     "RH_dirty_offset",     M3RT.RH_dirty_offset,
                                              M3RT.RH_dirty_size);
      F ("gray",      "RH_gray_offset",      M3RT.RH_gray_offset,
                                              M3RT.RH_gray_size);
      Size ("the header word", Target.Address.size);
    END;
    IF Record (s, U, "RefHeader") THEN
      Size ("the header word", Target.Address.size);
    END;

    Enum (s, U, "TypeKind", "TypeKind", TypeKindNames);

    Const (s, U, "NilTypecode",     "NULL_typecode",    M3RT.NULL_typecode);
    Const (s, U, "TextLitTypecode", "TEXT_typecode",    M3RT.TEXT_typecode);
    Const (s, U, "AddressTypecode", "ADDRESS_typecode", M3RT.ADDRESS_typecode);
    Const (s, U, "RefanyTypecode",  "REFANY_typecode",  M3RT.REFANY_typecode);
    Const (s, U, "RootTypecode",    "ROOT_typecode",    M3RT.ROOT_typecode);
    Const (s, U, "UnRootTypecode",  "UNTRACED_ROOT_typecode",
                                    M3RT.UNTRACED_ROOT_typecode);
    Const (s, U, "MutexTypecode",   "MUTEX_typecode",   M3RT.MUTEX_typecode);
  END CheckRT0;

CONST
  TypeKindNames = ARRAY M3RT.TypeKind OF TEXT {
    "Unknown", "Ref", "Obj", "Array" };

(*------------------------------------------------------- RTExFrame ---*)

PROCEDURE CheckRTExFrame (s: Scope.T) =
  CONST U = "RTExFrame";
  VAR
    I := Target.Integer.size;
    A := Target.Address.size;
  BEGIN
    IF Record (s, U, "Frame", referent := TRUE) THEN
      F ("next",  "EF_next",  M3RT.EF_next,  A);
      F ("class", "EF_class", M3RT.EF_class, I);
      Size ("EF_SIZE", M3RT.EF_SIZE);
    END;

    IF Record (s, U, "PF1", referent := TRUE) THEN
      F ("next",    "EF_next",     M3RT.EF_next,     A);
      F ("class",   "EF_class",    M3RT.EF_class,    I);
      F ("handles", "EF1_handles", M3RT.EF1_handles, A);
      F ("info",    "EF1_info",    M3RT.EF1_info,    M3RT.EA_SIZE);
      F ("jmpbuf",  "EF1_jmpbuf",  M3RT.EF1_jmpbuf,  A); (* Alloca_jmpbuf *)
      Size ("EF1_SIZE", M3RT.EF1_SIZE);
    END;

    IF Record (s, U, "PF2", referent := TRUE) THEN
      F ("next",    "EF_next",     M3RT.EF_next,     A);
      F ("class",   "EF_class",    M3RT.EF_class,    I);
      F ("handler", "EF2_handler", M3RT.EF2_handler, A);
      F ("frame",   "EF2_frame",   M3RT.EF2_frame,   A);
      Size ("EF2_SIZE", M3RT.EF2_SIZE);
    END;

    IF Record (s, U, "PF3", referent := TRUE) THEN
      F ("next",   "EF_next",    M3RT.EF_next,    A);
      F ("class",  "EF_class",   M3RT.EF_class,   I);
      F ("raises", "EF3_raises", M3RT.EF3_raises, A);
      Size ("EF3_SIZE", M3RT.EF3_SIZE);
    END;

    IF Record (s, U, "PF4", referent := TRUE) THEN
      F ("next",  "EF_next",   M3RT.EF_next,   A);
      F ("class", "EF_class",  M3RT.EF_class,  I);
      F ("mutex", "EF4_mutex", M3RT.EF4_mutex, A);
      Size ("EF4_SIZE", M3RT.EF4_SIZE);
    END;

    Enum (s, U, "ScopeKind", "HandlerClass", HandlerClassNames);
    Const (s, U, "Alloca_jmpbuf", "Target.Alloca_jmpbuf",
           ORD (Target.Alloca_jmpbuf), qualify := FALSE);
  END CheckRTExFrame;

CONST
  HandlerClassNames = ARRAY M3RT.HandlerClass OF TEXT {
    "Except", "ExceptElse", "Finally", "FinallyProc",
    "Raises", "RaisesNone", "Lock" };

(*------------------------------------------------------------ checks ---*)

PROCEDURE Record (s: Scope.T;  unit, name: TEXT;  referent := FALSE): BOOLEAN =
  (* Make "unit.name" (its referent, if "referent") the record that F, Size
     and Align check.  FALSE, after reporting why, if there is no such
     record. *)
  VAR
    v := Find (s, unit, name, Value.Class.Type);
    t: Type.T;
    fields: Value.T;
  BEGIN
    IF v = NIL THEN RETURN FALSE END;
    recName := unit & "." & name;
    t := Value.ToType (v);
    IF referent THEN
      IF NOT RefType.Split (t, t) THEN
        Fail (v.origin, recName & " is not a reference type, as M3RT expects");
        RETURN FALSE;
      END;
      recName := recName & "^";
    END;
    t := Type.CheckInfo (t, recInfo);
    IF NOT RecordType.Split (t, fields) THEN
      Fail (v.origin, recName & " is not a record, as M3RT expects");
      RETURN FALSE;
    END;
    recType := t;
    recOrigin := v.origin;
    RETURN TRUE;
  END Record;

PROCEDURE F (field, m3rt: TEXT;  offset, size: INTEGER) =
  (* The current record's field "field" is at bit "offset" (M3RT's "m3rt")
     and has "size" bits. *)
  VAR v: Value.T;  fi: Field.Info;  ti: Type.Info;
  BEGIN
    IF NOT RecordType.LookUp (recType, M3ID.Add (field), v) THEN
      Fail (recOrigin, recName & " has no field \"" & field
                         & "\", which M3RT." & m3rt & " describes");
      RETURN;
    END;
    Field.Split (v, fi);
    EVAL Type.CheckInfo (fi.type, ti);
    IF fi.offset # offset THEN
      Fail (v.origin, Fmt.F ("%s.%s is at bit %s, but M3RT.%s is %s",
                             recName, field, Fmt.Int (fi.offset),
                             m3rt, Fmt.Int (offset)));
    END;
    IF ti.size # size THEN
      Fail (v.origin, Fmt.F ("%s.%s has %s bits, but M3RT (%s) expects %s",
                             recName, field, Fmt.Int (ti.size),
                             m3rt, Fmt.Int (size)));
    END;
  END F;

PROCEDURE Size (m3rt: TEXT;  size: INTEGER) =
  BEGIN
    IF recInfo.size # size THEN
      Fail (recOrigin, Fmt.F ("%s has %s bits, but M3RT (%s) expects %s",
                              recName, Fmt.Int (recInfo.size),
                              m3rt, Fmt.Int (size)));
    END;
  END Size;

PROCEDURE Align (m3rt: TEXT;  align: INTEGER) =
  BEGIN
    IF recInfo.alignment # align THEN
      Fail (recOrigin, Fmt.F ("%s is aligned to %s bits, but M3RT.%s is %s",
                              recName, Fmt.Int (recInfo.alignment),
                              m3rt, Fmt.Int (align)));
    END;
  END Align;

PROCEDURE Enum (s: Scope.T;  unit, name, m3rt: TEXT;
                READONLY elts: ARRAY OF TEXT) =
  (* "unit.name" is an enumeration with the elements of M3RT's "m3rt",
     "elts", in order. *)
  VAR v := Find (s, unit, name, Value.Class.Type);  t: Type.T;  e: Value.T;
  BEGIN
    IF v = NIL THEN RETURN END;
    t := Value.ToType (v);
    IF NOT EnumType.Is (t) THEN
      Fail (v.origin, unit & "." & name & " is not an enumeration, as M3RT."
                        & m3rt & " is");
      RETURN;
    END;
    IF EnumType.NumElts (t) # NUMBER (elts) THEN
      Fail (v.origin, Fmt.F ("%s.%s has %s elements, but M3RT.%s has %s",
                             unit, name, Fmt.Int (EnumType.NumElts (t)),
                             m3rt, Fmt.Int (NUMBER (elts))));
      RETURN;
    END;
    FOR i := 0 TO LAST (elts) DO
      IF NOT EnumType.LookUp (t, M3ID.Add (elts[i]), e) THEN
        Fail (v.origin, Fmt.F ("%s.%s has no element %s, which M3RT.%s has",
                               unit, name, elts[i], m3rt));
      ELSIF OrdOf (e) # i THEN
        Fail (e.origin, Fmt.FN ("%s.%s.%s is element %s, but %s in M3RT.%s",
                                ARRAY OF TEXT {unit, name, elts[i],
                                               Fmt.Int (OrdOf (e)),
                                               Fmt.Int (i), m3rt}));
      END;
    END;
  END Enum;

PROCEDURE Const (s: Scope.T;  unit, name, m3rt: TEXT;  value: INTEGER;
                 qualify := TRUE) =
  (* "unit.name" is a constant whose value (its ordinal) is M3RT's "m3rt",
     "value". *)
  VAR v := Find (s, unit, name, Value.Class.Expr);  x: INTEGER;
  BEGIN
    IF v = NIL THEN RETURN END;
    IF qualify THEN m3rt := "M3RT." & m3rt END;
    x := OrdOf (v);
    IF x # value THEN
      Fail (v.origin, Fmt.F ("%s.%s is %s, but %s is %s", unit, name,
                             Fmt.Int (x), m3rt, Fmt.Int (value)));
    END;
  END Const;

PROCEDURE Find (s: Scope.T;  unit, name: TEXT;  class: Value.Class): Value.T =
  (* The value "unit.name" of class "class" in "s"; or NIL, reported. *)
  VAR v := Scope.LookUp (s, M3ID.Add (name), strict := TRUE);
  BEGIN
    IF v = NIL OR Value.ClassOf (v) # class THEN
      Fail (Scanner.offset, unit & " does not declare " & name
                              & ", which M3RT describes");
      RETURN NIL;
    END;
    RETURN v;
  END Find;

PROCEDURE OrdOf (v: Value.T): INTEGER =
  (* The value of the constant or enumeration element "v", or FIRST
     (INTEGER) if it has none. *)
  VAR
    e := Expr.ConstValue (Value.ToExpr (v));
    min, max: Target.Int;
    x, y: INTEGER;
  BEGIN
    IF e = NIL THEN RETURN FIRST (INTEGER) END;
    Expr.GetBounds (e, min, max);
    IF NOT TInt.ToInt (min, x) OR NOT TInt.ToInt (max, y) OR x # y THEN
      RETURN FIRST (INTEGER);
    END;
    RETURN x;
  END OrdOf;

PROCEDURE Fail (origin: INTEGER;  msg: TEXT) =
  VAR save := Scanner.offset;
  BEGIN
    Scanner.offset := origin;
    Error.Msg ("runtime layout differs from the compiler's (M3RT): " & msg);
    Scanner.offset := save;
  END Fail;

BEGIN
END M3RTCheck.

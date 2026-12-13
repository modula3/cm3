MODULE MSIRPuns;

IMPORT Type, Module, Value, Field, RecordType, ObjectType, MSIR;
IMPORT ArrayType, OpenArrayType, RefType, OpaqueType, Revelation;
IMPORT IntIntTbl;

VAR
  inside : IntIntTbl.T := NIL;  (* uid -> 1: a punned container *)
  slots  : IntIntTbl.T := NIL;  (* uid -> 1: a reference type with punned slots *)
  memo   : IntIntTbl.T := NIL;  (* uid -> 0/1: IsPunned's answers *)
  none   : BOOLEAN := TRUE;     (* nothing punned at all *)

PROCEDURE UID (t: Type.T): INTEGER =
  BEGIN
    RETURN Type.GlobalUID (Type.Base (t));
  END UID;

PROCEDURE Begin (puns: Module.PunList) =
  BEGIN
    inside := NEW (IntIntTbl.Default).init ();
    slots  := NEW (IntIntTbl.Default).init ();
    memo   := NEW (IntIntTbl.Default).init ();
    none   := (puns = NIL);
    WHILE puns # NIL DO
      AddInside (puns.type, deref := TRUE);
      puns := puns.next;
    END;
  END Begin;

(* t's memory is seen as another type: so is all of it.  If t is a
   reference type, its slots; and, if deref, its referent too. *)
PROCEDURE AddInside (t: Type.T;  deref: BOOLEAN) =
  VAR u: Type.T;  info: Type.Info;  e, idx, tgt, z: Type.T;  x: Revelation.TypeSet;
      v: Value.T;  f: Field.Info;  dummy: INTEGER;
  BEGIN
    IF t = NIL THEN RETURN END;
    u := Type.CheckInfo (Type.Base (Type.StripPacked (t)), info);
    CASE info.class OF
    | Type.Class.Ref =>
        EVAL slots.put (UID (u), 1);
        IF deref AND RefType.Split (u, tgt) THEN AddInside (tgt, FALSE) END;
        RETURN;
    | Type.Class.Procedure =>
        EVAL slots.put (UID (u), 1);
        RETURN;
    | Type.Class.Opaque =>
        EVAL slots.put (UID (u), 1);
        IF NOT deref THEN RETURN END;
        (* its referent: whatever it is revealed to be, here *)
        z := Revelation.LookUp (u);
        IF z # NIL THEN AddInside (z, deref) END;
        Revelation.LookUpAll (u, x);
        FOR i := 0 TO x.cnt - 1 DO AddInside (x.types[i], deref) END;
        WHILE x.others # NIL DO
          AddInside (x.others.type, deref);
          x.others := x.others.next;
        END;
        AddInside (OpaqueType.Super (u), deref);
        RETURN;
    | Type.Class.Object =>
        EVAL slots.put (UID (u), 1);
        IF NOT deref THEN RETURN END;
        (* below: an object reference's referent *)
    | Type.Class.Record, Type.Class.Array, Type.Class.OpenArray =>
        (* below *)
    ELSE
        RETURN;  (* a scalar that is not a reference *)
    END;
    IF inside.get (UID (u), dummy) THEN RETURN END;
    EVAL inside.put (UID (u), 1);
    CASE info.class OF
    | Type.Class.Record =>
        IF RecordType.Split (u, v) THEN
          WHILE v # NIL DO
            Field.Split (v, f);  AddInside (f.type, FALSE);  v := v.next;
          END;
        END;
    | Type.Class.Object =>
        (* its fields and its supertypes' *)
        v := ObjectType.FieldList (u);
        WHILE v # NIL DO
          Field.Split (v, f);  AddInside (f.type, FALSE);  v := v.next;
        END;
        AddInside (ObjectType.Super (u), deref := TRUE);
    | Type.Class.Array =>
        IF ArrayType.Split (u, idx, e) THEN AddInside (e, FALSE) END;
    | Type.Class.OpenArray =>
        IF OpenArrayType.Split (u, e) THEN AddInside (e, FALSE) END;
    ELSE
    END;
  END AddInside;

PROCEDURE IsPunned (t: Type.T): BOOLEAN =
  VAR u: Type.T;  uid, ans: INTEGER;  info: Type.Info;
      v: Value.T;  f: Field.Info;  e, idx: Type.T;  r := FALSE;
  BEGIN
    IF none OR t = NIL THEN RETURN FALSE END;
    u := Type.CheckInfo (Type.Base (Type.StripPacked (t)), info);
    uid := UID (u);
    IF memo.get (uid, ans) THEN RETURN ans = 1 END;
    EVAL memo.put (uid, 0);  (* no inline cycles, but be safe *)
    IF inside.get (uid, ans) THEN
      r := TRUE;
    ELSE
      (* does it hold a punned container inline?  (A field or element
         that is a reference holds a slot, not its referent.) *)
      CASE info.class OF
      | Type.Class.Record =>
          IF RecordType.Split (u, v) THEN
            WHILE v # NIL AND NOT r DO
              Field.Split (v, f);  r := Inline (f.type);  v := v.next;
            END;
          END;
      | Type.Class.Object =>
          v := ObjectType.FieldList (u);
          WHILE v # NIL AND NOT r DO
            Field.Split (v, f);  r := Inline (f.type);  v := v.next;
          END;
          IF NOT r THEN r := IsPunned (ObjectType.Super (u)) END;
      | Type.Class.Array =>
          IF ArrayType.Split (u, idx, e) THEN r := Inline (e) END;
      | Type.Class.OpenArray =>
          IF OpenArrayType.Split (u, e) THEN r := Inline (e) END;
      | Type.Class.Opaque =>
          (* as the object type it is revealed to be, here *)
          VAR z := Revelation.LookUp (u);  x: Revelation.TypeSet;  BEGIN
            IF z # NIL THEN r := IsPunned (z) END;
            Revelation.LookUpAll (u, x);
            FOR i := 0 TO x.cnt - 1 DO
              IF NOT r THEN r := IsPunned (x.types[i]) END;
            END;
            WHILE x.others # NIL AND NOT r DO
              r := IsPunned (x.others.type);  x.others := x.others.next;
            END;
            IF NOT r THEN r := IsPunned (OpaqueType.Super (u)) END;
          END;
      ELSE
      END;
    END;
    EVAL memo.put (uid, ORD (r));
    RETURN r;
  END IsPunned;

(* Is t, held inline in a container, a punned container itself? *)
PROCEDURE Inline (t: Type.T): BOOLEAN =
  VAR info: Type.Info;
  BEGIN
    EVAL Type.CheckInfo (Type.Base (Type.StripPacked (t)), info);
    CASE info.class OF
    | Type.Class.Record, Type.Class.Array, Type.Class.OpenArray =>
        RETURN IsPunned (t);
    ELSE
        RETURN FALSE;
    END;
  END Inline;

PROCEDURE IsSlotPunned (t: Type.T): BOOLEAN =
  VAR dummy: INTEGER;
  BEGIN
    IF none OR t = NIL THEN RETURN FALSE END;
    RETURN slots.get (UID (Type.StripPacked (t)), dummy);
  END IsSlotPunned;

PROCEDURE RefKey (t: Type.T;  VAR uid: INTEGER): MSIR.SlotKind =
  VAR u: Type.T;  info: Type.Info;
  BEGIN
    uid := 0;
    IF t = NIL THEN RETURN MSIR.SlotKind.None END;
    u := Type.CheckInfo (Type.Base (Type.StripPacked (t)), info);
    CASE info.class OF
    | Type.Class.Opaque =>
        RETURN MSIR.SlotKind.AnyRef;
    | Type.Class.Ref =>
        IF RefType.IsBranded (u) THEN RETURN MSIR.SlotKind.AnyRef END;
    | Type.Class.Object =>
        IF ObjectType.IsBranded (u) THEN RETURN MSIR.SlotKind.AnyRef END;
    | Type.Class.Procedure =>
        (* procedure types are structural: never the same as an opaque *)
    ELSE
        RETURN MSIR.SlotKind.None;
    END;
    uid := UID (u);
    RETURN MSIR.SlotKind.Ref;
  END RefKey;

(* addr reaches a slot of type t (an array element): say which reference
   class it holds, unless the module puns t's slots (O25). *)
PROCEDURE NoteSlot (addr: MSIR.Value;  t: Type.T) =
  VAR uid: INTEGER;  kind: MSIR.SlotKind;
  BEGIN
    IF addr = NIL OR t = NIL OR IsSlotPunned (t) THEN RETURN END;
    kind := RefKey (t, uid);
    IF kind # MSIR.SlotKind.None THEN MSIR.SetAddrSlot (addr, kind, uid) END;
  END NoteSlot;

BEGIN
END MSIRPuns.

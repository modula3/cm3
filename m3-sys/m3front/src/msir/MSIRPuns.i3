(* MSIRPuns: the types the module being compiled puns, and the alias
   facts MSIR carries for reference-valued slots (O25).

   A type is punned when the module views memory of it as another type
   too: it is the source or the target of a LOOPHOLE, the type of an
   ADR's argument, or the reference type an ADDRESS is converted to
   (Module.NotePun).  Two kinds of memory follow from a punned type:
   - slots: a punned reference type's slots (variables, fields, elements
     holding its values) may be read or written as another type;
   - containers: the referent of a punned reference type, and a punned
     record, object or array, is memory seen as another type, and so is
     everything held in it: its fields (and an object's supertypes'), its
     elements, and their slots.
   MSIRBuilder.BuildFieldAddr records each punned container it names
   (MSIRType.FieldOf says which) in the MSIR module, whose field.addrs
   then promise nothing for it (MSIR.ModuleAddPunned); NoteSlot leaves a
   punned slot's address without a reference type.  A safe module puns
   nothing. *)

INTERFACE MSIRPuns;

IMPORT Type, Module, MSIR;

PROCEDURE Begin (puns: Module.PunList);
(* Start a unit whose module noted puns (Module.NotePun). *)

PROCEDURE IsPunned (t: Type.T): BOOLEAN;
(* Is the container t (a record, object or array) punned in the current
   unit: in a punned type's memory, or holding such memory inline? *)

PROCEDURE IsSlotPunned (t: Type.T): BOOLEAN;
(* Are the slots of the reference type t punned in the current unit? *)

PROCEDURE RefKey (t: Type.T;  VAR uid: INTEGER): MSIR.SlotKind;
(* The alias class of a slot of type t, whatever the unit puns: None if t
   is not a reference type; AnyRef for a reference type that may be the
   same type as another under a revelation (an opaque type, or a branded
   one, which a full revelation can make equal to an opaque type), whose
   GlobalUID would then not name all its slots; otherwise Ref, with uid
   its GlobalUID.  It depends on t alone, so every module gives a type
   the same class. *)

PROCEDURE NoteSlot (addr: MSIR.Value;  t: Type.T);
(* addr, an array element's address, reaches a slot of type t: record its
   reference class (MSIR.SetAddrSlot, O25), unless the module puns t. *)

END MSIRPuns.

(* Copyright (C) 2027 The Modula-3 contributors.  See COPYRIGHT. *)

MODULE M3CG_Once;

IMPORT M3CG, M3CG_MultiPass, M3ID, Target, TargetMap;
<*NOWARN*> IMPORT M3CG_Ops;  (* reveals M3CG.T *)
FROM M3CG IMPORT Name, ByteSize, ByteOffset, Alignment, Type, MType, ZType,
  IType, TypeUID, Frequency, Var, Proc;
FROM M3CG_Binary IMPORT Op;
FROM Target IMPORT CGType;

(*----------------------------------------------------------------- marks ---*)

TYPE
  (* What a value on the stack, or in a variable, was computed from.  NIL is
     a value that nothing can change, or that it doesn't matter for. *)
  Item = REF RECORD
    load  := -1;           (* the operation that loads it from memory *)
    from  : Item := NIL;   (* the address it loads from *)
    var   := 0;            (* the tag of a variable of the frame that it is a
                              load of, or of a procedure it is the result of *)
    addr  := 0;            (* the tag of a variable it is an address in *)
    index := FALSE;        (* left is an address, and right an index *)
    left, right: Item := NIL;
  END;

  (* A variable, or a procedure *)
  Info = RECORD
    frame   := FALSE;        (* a variable of a frame *)
    const   := FALSE;
    struct  := FALSE;
    from    : Item := NIL;   (* what is stored in it, or returned *)
    other   := FALSE;        (* so is something else *)
    uses    := 0;            (* loads of it *)
    seen    := -1;           (* Visit: ORD (again) *)
    targets : Targets := NIL;
    declare := -1;           (* its declaration *)
    formals : REF ARRAY OF INTEGER := NIL;
    exported:= FALSE;        (* the procedure is *)
    taken   := FALSE;        (* its address is *)
  END;

  (* The variables of the frame that an address can be in *)
  Targets = REF RECORD
    tags  : ARRAY [0 .. 7] OF INTEGER;
    n     := 0;
    other := FALSE;          (* and elsewhere *)
    more  := FALSE;          (* and in other variables of the frame *)
  END;

  Test = REF RECORD
    item : Item;
    again: BOOLEAN;          (* the value is used after the test *)
    next : Test;
  END;

  (* a store_indirect, or a copy *)
  Store = REF RECORD
    address, value: Item;
    next: Store;
  END;

  Load = REF RECORD
    item: Item;
    next: Load;
  END;

  State = RECORD
    marks  : Marks;
    infos  : REF ARRAY OF Info;
    called : INTEGER;        (* the tag of all procedures whose address is
                                taken; the next ones are for their formals *)
    stack  : REF ARRAY OF Item;
    depth  := 0;
    params : REF ARRAY OF Item;
    nParams:= 0;
    tests  : Test := NIL;
    stores : Store := NIL;
    loads  : Load := NIL;
  END;

CONST
  Floats = SET OF CGType {CGType.Reel, CGType.LReel, CGType.XReel};

PROCEDURE Mark (ops: M3CG_MultiPass.T): Marks =
  VAR
    s: State;
    last, formals := 0;
    t: Test;  st: Store;  l: Load;
  BEGIN
    FOR i := 0 TO LAST (ops.data^) DO
      TYPECASE ops.data[i] OF
      | M3CG_MultiPass.declare_procedure_t (op) =>
          last := MAX (last, op.tag);
          formals := MAX (formals, op.n_params);
      | M3CG_MultiPass.op_tag_t (op) => last := MAX (last, op.tag);
      ELSE
      END;
    END;
    s.marks  := NEW (Marks, NUMBER (ops.data^));
    FOR i := 0 TO LAST (s.marks^) DO s.marks[i] := FALSE; END;
    s.infos  := NEW (REF ARRAY OF Info, last + 2 + formals);
    s.called := last + 1;
    s.stack  := NEW (REF ARRAY OF Item, 64);
    s.params := NEW (REF ARRAY OF Item, 64);

    Walk (s, ops.data^);

    (* A procedure that is exported, or whose address is taken, may be called
       from anywhere. *)
    FOR i := 0 TO s.called - 1 DO
      WITH p = s.infos[i] DO
        IF (p.exported OR p.taken) AND p.formals # NIL THEN
          FOR j := 0 TO LAST (p.formals^) DO
            WITH v = s.infos[p.formals[j]] DO
              IF v.struct THEN Assign (v, NEW (Item, load := v.declare)); END;
              v.other := TRUE;
              IF p.taken THEN
                Assign (v, NEW (Item, var := s.called + 1 + j));
              END;
            END;
          END;
        END;
        IF p.taken THEN
          Assign (s.infos[s.called], NEW (Item, var := i));
        END;
      END;
    END;

    (* Now that all that is stored in each variable is known, so is where each
       address points. *)
    st := s.stores;
    WHILE st # NIL DO StoreIndirect (s, st); st := st.next; END;
    l := s.loads;
    WHILE l # NIL DO LoadIndirect (s, l.item); l := l.next; END;

    t := s.tests;
    WHILE t # NIL DO Visit (s, t.item, t.again); t := t.next; END;
    RETURN s.marks;
  END Mark;

PROCEDURE Visit (VAR s: State;  item: Item;  again: BOOLEAN) =
  (* The value of item is tested; again: and it is used elsewhere too. *)
  BEGIN
    WHILE item # NIL DO
      IF item.load >= 0 AND again THEN s.marks[item.load] := TRUE; END;
      IF item.var # 0 THEN
        WITH v = s.infos[item.var],  a = again OR v.uses > 1 DO
          IF v.seen < ORD (a) THEN
            v.seen := ORD (a);
            Visit (s, v.from, a);
          END;
        END;
      END;
      Visit (s, item.left, again);
      item := item.right;
    END;
  END Visit;

PROCEDURE Assign (VAR v: Info;  value: Item) =
  BEGIN
    IF value = NIL THEN
      v.other := TRUE;
    ELSIF v.from = NIL THEN
      v.from := value;
    ELSE
      v.from := NEW (Item, left := value, right := v.from);
    END;
  END Assign;

PROCEDURE StoreIndirect (VAR s: State;  st: Store) =
  VAR t := FindTargets (s, st.address);
  BEGIN
    FOR i := 0 TO t.n - 1 DO
      Assign (s.infos[t.tags[i]], st.value);
    END;
    IF t.more THEN
      s.tests := NEW (Test, item := st.value, again := TRUE, next := s.tests);
    END;
  END StoreIndirect;

PROCEDURE LoadIndirect (VAR s: State;  item: Item) =
  VAR t := FindTargets (s, item.from);
  BEGIN
    FOR i := 0 TO t.n - 1 DO
      INC (s.infos[t.tags[i]].uses);
      item.right := NEW (Item, var := t.tags[i], right := item.right);
    END;
    IF NOT t.other THEN item.load := -1; END;
  END LoadIndirect;

PROCEDURE FindTargets (VAR s: State;  address: Item): Targets =
  VAR t := NEW (Targets);
  BEGIN
    AddTargets (s, t, address);
    RETURN t;
  END FindTargets;

PROCEDURE AddTargets (VAR s: State;  t: Targets;  address: Item) =
  BEGIN
    IF address = NIL OR address.load >= 0 THEN
      t.other := TRUE;
    ELSIF address.addr # 0 THEN
      AddTarget (t, address.addr);
    ELSIF address.var # 0 THEN
      WITH v = s.infos[address.var] DO
        IF v.targets = NIL THEN
          v.targets := NEW (Targets, other := TRUE);  (* ends a recursion *)
          VAR all := NEW (Targets, other := v.other); BEGIN
            AddTargets (s, all, v.from);
            v.targets := all;
          END;
        END;
        FOR i := 0 TO v.targets.n - 1 DO AddTarget (t, v.targets.tags[i]); END;
        t.other := t.other OR v.targets.other;
        t.more  := t.more OR v.targets.more;
      END;
    ELSE
      AddTargets (s, t, address.left);
      IF NOT address.index THEN AddTargets (s, t, address.right); END;
    END;
  END AddTargets;

PROCEDURE AddTarget (t: Targets;  tag: INTEGER) =
  BEGIN
    FOR i := 0 TO t.n - 1 DO
      IF t.tags[i] = tag THEN RETURN; END;
    END;
    IF t.n > LAST (t.tags)
      THEN t.other := TRUE;  t.more := TRUE;
      ELSE t.tags[t.n] := tag;  INC (t.n);
    END;
  END AddTarget;

(*------------------------------------------------------------------ walk ---*)

(* If the front end found an error, the stack may be out of step. *)

PROCEDURE Push (VAR s: State;  item: Item := NIL) =
  BEGIN
    IF s.depth > LAST (s.stack^) THEN Expand (s.stack); END;
    s.stack[s.depth] := item;
    INC (s.depth);
  END Push;

PROCEDURE Expand (VAR a: REF ARRAY OF Item) =
  VAR b := NEW (REF ARRAY OF Item, 2 * NUMBER (a^));
  BEGIN
    SUBARRAY (b^, 0, NUMBER (a^)) := a^;
    a := b;
  END Expand;

PROCEDURE Top (READONLY s: State;  n := 0): Item =
  BEGIN
    IF n < s.depth
      THEN RETURN s.stack[s.depth - 1 - n];
      ELSE RETURN NIL;
    END;
  END Top;

PROCEDURE Pop (VAR s: State;  n := 1) =
  BEGIN
    s.depth := MAX (0, s.depth - n);
  END Pop;

PROCEDURE Combine (VAR s: State;  n: INTEGER) =
  (* Replace the top n values by one computed from them. *)
  VAR item := Top (s);
  BEGIN
    FOR i := 1 TO n - 1 DO
      WITH x = Top (s, i) DO
        IF    item = NIL THEN item := x;
        ELSIF x # NIL    THEN item := NEW (Item, left := x, right := item);
        END;
      END;
    END;
    Pop (s, n);
    Push (s, item);
  END Combine;

PROCEDURE IsTested (VAR s: State;  n: INTEGER;  again: BOOLEAN) =
  (* The value at depth n is tested. *)
  VAR item := Top (s, n);
  BEGIN
    IF item # NIL THEN
      s.tests := NEW (Test, item := item, again := again, next := s.tests);
    END;
  END IsTested;

PROCEDURE Loaded (VAR s: State;  load: INTEGER;  from: Item): Item =
  VAR item := NEW (Item, load := load, from := from);
  BEGIN
    IF from # NIL THEN
      s.loads := NEW (Load, item := item, next := s.loads);
    END;
    RETURN item;
  END Loaded;

PROCEDURE StoreTo (VAR s: State;  address, value: Item) =
  BEGIN
    IF address # NIL THEN
      s.stores := NEW (Store, address := address, value := value,
                       next := s.stores);
    END;
  END StoreTo;

PROCEDURE Call (VAR s: State;  proc: INTEGER;  type: Type) =
  (* proc: its tag, or s.called if it is called through a variable *)
  VAR formals := s.infos[proc].formals;  tag: INTEGER;
  BEGIN
    FOR i := 0 TO s.nParams - 1 DO
      tag := 0;
      IF proc = s.called THEN
        IF proc + 1 + i <= LAST (s.infos^) THEN tag := proc + 1 + i; END;
      ELSIF formals # NIL AND i <= LAST (formals^) THEN
        tag := formals[i];
      END;
      IF tag # 0 THEN Pass (s, s.infos[tag], s.params[i]); END;
    END;
    IF type # CGType.Void THEN Push (s, NEW (Item, var := proc)); END;
    s.nParams := 0;
  END Call;

PROCEDURE Pass (VAR s: State;  VAR formal: Info;  actual: Item) =
  BEGIN
    IF formal.struct
      THEN Assign (formal, Loaded (s, formal.declare, actual));
      ELSE Assign (formal, actual);
    END;
  END Pass;

PROCEDURE PopParam (VAR s: State;  struct: BOOLEAN) =
  VAR item := Top (s);
  BEGIN
    Pop (s);
    IF s.nParams > LAST (s.params^) THEN Expand (s.params); END;
    IF struct AND item = NIL THEN
      item := NEW (Item);  (* an address that we know nothing of *)
    END;
    s.params[s.nParams] := item;
    INC (s.nParams);
  END PopParam;

PROCEDURE Walk (VAR s: State;  READONLY ops: ARRAY OF M3CG_MultiPass.op_t) =
  VAR
    proc     := 0;       (* whose formals are being declared *)
    nFormals := 0;
    body     := 0;       (* whose code it is *)
    item: Item;
  BEGIN
    FOR i := 0 TO LAST (ops) DO
      CASE ops[i].op OF

      | Op.import_procedure =>
          (* Nothing is known of its formals. *)
          proc := 0;

      | Op.declare_procedure =>
          WITH op = NARROW (ops[i], M3CG_MultiPass.declare_procedure_t) DO
            proc     := op.tag;
            s.infos[proc].exported := op.exported;
            nFormals := 0;
            s.infos[proc].formals := NEW (REF ARRAY OF INTEGER, op.n_params);
            FOR j := 0 TO op.n_params - 1 DO s.infos[proc].formals[j] := 0; END;
          END;

      | Op.declare_param =>
          WITH op = NARROW (ops[i], M3CG_MultiPass.declare_param_t),
               v = s.infos[op.tag] DO
            v.frame    := TRUE;
            v.struct   := op.type = CGType.Struct;
            v.declare  := i;
            IF proc # 0 AND nFormals <= LAST (s.infos[proc].formals^) THEN
              s.infos[proc].formals[nFormals] := op.tag;
              INC (nFormals);
            END;
          END;

      | Op.declare_local, Op.declare_temp =>
          s.infos[NARROW (ops[i], M3CG_MultiPass.op_tag_t).tag].frame := TRUE;

      | Op.declare_constant =>
          s.infos[NARROW (ops[i], M3CG_MultiPass.op_tag_t).tag].const := TRUE;

      | Op.declare_segment =>
          WITH op = NARROW (ops[i], M3CG_MultiPass.declare_segment_t) DO
            s.infos[op.tag].const := op.is_const;
          END;

      | Op.init_proc =>
          s.infos[NARROW (ops[i], M3CG_MultiPass.init_proc_t).proc].taken := TRUE;

      | Op.begin_procedure =>
          body := NARROW (ops[i], M3CG_MultiPass.begin_procedure_t).proc;
          Pop (s, s.depth);
          s.nParams := 0;

      | Op.load =>
          WITH op = NARROW (ops[i], M3CG_MultiPass.load_t),
               v = s.infos[op.var] DO
            IF v.frame THEN
              INC (v.uses);
              Push (s, NEW (Item, var := op.var));
            ELSIF v.const THEN
              Push (s);
            ELSE
              Push (s, NEW (Item, load := i));
            END;
          END;

      | Op.load_address =>
          WITH op = NARROW (ops[i], M3CG_MultiPass.load_address_t) DO
            IF s.infos[op.var].frame
              THEN Push (s, NEW (Item, addr := op.var));
              ELSE Push (s);
            END;
          END;

      | Op.load_indirect =>
          item := Top (s);
          Pop (s);
          Push (s, Loaded (s, i, item));

      | Op.store =>
          WITH op = NARROW (ops[i], M3CG_MultiPass.store_t),
               v = s.infos[op.var] DO
            IF v.frame THEN Assign (v, Top (s)); END;
            Pop (s);
          END;

      | Op.store_indirect =>
          StoreTo (s, Top (s, 1), Top (s));
          Pop (s, 2);

      | Op.copy =>
          StoreTo (s, Top (s, 1), Loaded (s, i, Top (s)));
          Pop (s, 2);

      | Op.copy_n =>
          IsTested (s, 0, FALSE);
          StoreTo (s, Top (s, 2), Loaded (s, i, Top (s, 1)));
          Pop (s, 3);

      | Op.load_nil, Op.load_integer, Op.load_float, Op.load_static_link,
        Op.landing_pad =>
          Push (s);

      | Op.load_procedure =>
          s.infos[NARROW (ops[i], M3CG_MultiPass.load_procedure_t).proc].taken := TRUE;
          Push (s);

      | Op.if_true, Op.if_false =>
          IsTested (s, 0, FALSE);
          Pop (s);

      | Op.if_compare =>
          Compare (s, NARROW (ops[i], M3CG_MultiPass.if_compare_t).type);

      | Op.compare =>
          Compare (s, NARROW (ops[i], M3CG_MultiPass.compare_t).ztype);
          Push (s);

      | Op.case_jump =>
          (* The back end may test the value, and then index a table by it. *)
          IsTested (s, 0, TRUE);
          Pop (s);

      | Op.exit_proc =>
          IF NARROW (ops[i], M3CG_MultiPass.exit_proc_t).type # CGType.Void THEN
            Assign (s.infos[body], Top (s));
            Pop (s);
          END;

      | Op.max =>
          (* The larger is found by a test, and then used. *)
          Largest (s, NARROW (ops[i], M3CG_MultiPass.max_t).type);
      | Op.min =>
          Largest (s, NARROW (ops[i], M3CG_MultiPass.min_t).type);
      | Op.abs =>
          IF NOT NARROW (ops[i], M3CG_MultiPass.abs_t).type IN Floats THEN
            IsTested (s, 0, TRUE);
          END;

      | Op.index_address =>
          item := NEW (Item, left := Top (s, 1), right := Top (s), index := TRUE);
          Pop (s, 2);
          Push (s, item);

      | Op.add, Op.subtract, Op.multiply, Op.divide, Op.div, Op.mod,
        Op.and, Op.or, Op.xor, Op.shift, Op.shift_left, Op.shift_right,
        Op.rotate, Op.rotate_left, Op.rotate_right,
        Op.extract_n, Op.insert_mn =>
          Combine (s, 2);
      | Op.extract, Op.insert_n =>
          Combine (s, 3);
      | Op.insert =>
          Combine (s, 4);

      | Op.set_union, Op.set_difference, Op.set_intersection,
        Op.set_sym_difference, Op.set_range =>
          Pop (s, 3);
      | Op.set_member, Op.set_compare =>
          Pop (s, 2);
          Push (s);
      | Op.set_singleton, Op.zero_n =>
          Pop (s, 2);
      | Op.zero, Op.pop, Op.pop_static_link =>
          Pop (s);

      | Op.swap =>
          item := Top (s, 1);
          IF s.depth >= 2 THEN
            s.stack[s.depth - 2] := Top (s);
            s.stack[s.depth - 1] := item;
          END;

      | Op.check_nil, Op.check_lo, Op.check_hi, Op.check_range =>
          IsTested (s, 0, TRUE);
      | Op.check_index =>
          IsTested (s, 0, FALSE);
          IsTested (s, 1, TRUE);
          Pop (s);
      | Op.check_eq =>
          IsTested (s, 0, FALSE);
          IsTested (s, 1, FALSE);
          Pop (s, 2);

      | Op.start_call_direct, Op.start_call_indirect =>
          s.nParams := 0;
      | Op.pop_param =>
          PopParam (s, struct := FALSE);
      | Op.pop_struct =>
          PopParam (s, struct := TRUE);
      | Op.call_direct =>
          WITH op = NARROW (ops[i], M3CG_MultiPass.call_direct_t) DO
            Call (s, op.proc, op.type);
          END;
      | Op.invoke_direct =>
          WITH op = NARROW (ops[i], M3CG_MultiPass.invoke_direct_t) DO
            Call (s, op.proc, op.type);
          END;
      | Op.call_indirect =>
          Pop (s);
          Call (s, s.called, NARROW (ops[i], M3CG_MultiPass.call_indirect_t).type);
      | Op.invoke_indirect =>
          Pop (s);
          Call (s, s.called, NARROW (ops[i], M3CG_MultiPass.invoke_indirect_t).type);

      (* No back end repeats an atomic operation. *)
      | Op.store_ordered =>
          Pop (s, 2);
      | Op.load_ordered =>
          Pop (s);
          Push (s);
      | Op.exchange, Op.fetch_and_op =>
          Pop (s, 2);
          Push (s);
      | Op.compare_exchange =>
          Pop (s, 3);
          Push (s);

      ELSE (* leaves the stack alone, or changes the top value in place *)
      END;
    END;
  END Walk;

PROCEDURE Compare (VAR s: State;  type: ZType) =
  (* Nothing checks a floating-point value before using it. *)
  BEGIN
    IF NOT type IN Floats THEN
      IsTested (s, 0, FALSE);
      IsTested (s, 1, FALSE);
    END;
    Pop (s, 2);
  END Compare;

PROCEDURE Largest (VAR s: State;  type: ZType) =
  BEGIN
    IF NOT type IN Floats THEN
      IsTested (s, 0, TRUE);
      IsTested (s, 1, TRUE);
    END;
    Combine (s, 2);
  END Largest;

(*------------------------------------------------------------- code generator ---*)

TYPE
  (* buffers the operations *)
  Buffer = M3CG_MultiPass.T OBJECT
    target: M3CG.T;
  OVERRIDES
    end_unit := EndUnit;
  END;

  (* passes them on *)
  Out = M3CG.T OBJECT
    ops     : REF ARRAY OF M3CG_MultiPass.op_t;
    marks   : Marks;
    i       := 0;                          (* the operation *)
    proc    := 0;                          (* whose formals are declared *)
    formals : Formals := NIL;              (* the marked ones *)
  OVERRIDES
    declare_procedure := DeclareProcedure;
    declare_param     := DeclareParam;
    begin_procedure   := BeginProcedure;
    load              := Load_;
    load_indirect     := LoadIndirect_;
    copy              := Copy;
    copy_n            := CopyN;
  END;

  Formals = REF RECORD
    proc: INTEGER;
    var : Var;
    next: Formals;
  END;

PROCEDURE New (child: M3CG.T): M3CG.T =
  BEGIN
    RETURN NEW (Buffer, target := child).Init ();
  END New;

PROCEDURE EndUnit (self: Buffer) =
  VAR out: Out;
  BEGIN
    M3CG_MultiPass.end_unit (self);
    out := NEW (Out, child := self.target, ops := self.data,
                marks := Mark (self));
    self.Replay (out, out.i);
  END EndUnit;

PROCEDURE DeclareProcedure (self: Out;  n: Name;  n_params: INTEGER;
                            return_type: Type;  lev: INTEGER;
                            cc: Target.CallingConvention;
                            exported: BOOLEAN;  parent: Proc;
                            return_typeid: TypeUID;
                            return_typename: Name): Proc =
  BEGIN
    self.proc := NARROW (self.ops[self.i], M3CG_MultiPass.op_tag_t).tag;
    RETURN self.child.declare_procedure (n, n_params, return_type, lev, cc,
                                         exported, parent, return_typeid,
                                         return_typename);
  END DeclareProcedure;

PROCEDURE DeclareParam (self: Out;  n: Name;  s: ByteSize;  a: Alignment;
                        t: Type;  m3t: TypeUID;  in_memory, up_level: BOOLEAN;
                        f: Frequency;  typename: Name): Var =
  VAR v := self.child.declare_param (n, s, a, t, m3t, in_memory, up_level, f,
                                     typename);
  BEGIN
    IF self.marks[self.i] THEN
      self.formals := NEW (Formals, proc := self.proc, var := v,
                           next := self.formals);
    END;
    RETURN v;
  END DeclareParam;

PROCEDURE BeginProcedure (self: Out;  p: Proc) =
  VAR
    proc := NARROW (self.ops[self.i], M3CG_MultiPass.begin_procedure_t).proc;
    f := self.formals;
  BEGIN
    self.child.begin_procedure (p);
    WHILE f # NIL DO
      IF f.proc = proc THEN self.child.once (f.var); END;
      f := f.next;
    END;
  END BeginProcedure;

PROCEDURE Load_ (self: Out;  v: Var;  o: ByteOffset;  t: MType;  u: ZType) =
  BEGIN
    self.child.load (v, o, t, u);
    Keep (self, u);
  END Load_;

PROCEDURE LoadIndirect_ (self: Out;  o: ByteOffset;  t: MType;  u: ZType) =
  BEGIN
    self.child.load_indirect (o, t, u);
    Keep (self, u);
  END LoadIndirect_;

PROCEDURE Keep (self: Out;  t: ZType) =
  BEGIN
    IF self.marks[self.i] THEN Once (self, Temp (self, t), t); END;
  END Keep;

PROCEDURE Copy (self: Out;  n: INTEGER;  t: MType;  overlap: BOOLEAN) =
  VAR source: Var;
  BEGIN
    IF self.marks[self.i] THEN
      source := Temp (self, CGType.Addr);
      HideTarget (self);
      self.child.load (source, 0, CGType.Addr, CGType.Addr);
    END;
    self.child.copy (n, t, overlap);
  END Copy;

PROCEDURE CopyN (self: Out;  u: IType;  t: MType;  overlap: BOOLEAN) =
  VAR n, source: Var;
  BEGIN
    IF self.marks[self.i] THEN
      n := Temp (self, u);
      source := Temp (self, CGType.Addr);
      HideTarget (self);
      self.child.load (source, 0, CGType.Addr, CGType.Addr);
      self.child.load (n, 0, u, u);
    END;
    self.child.copy_n (u, t, overlap);
  END CopyN;

PROCEDURE HideTarget (self: Out) =
  (* A compiler that doesn't know which variable is the target of a copy can't
     use the source in its place. *)
  BEGIN
    Once (self, Temp (self, CGType.Addr), CGType.Addr);
  END HideTarget;

PROCEDURE Temp (self: Out;  t: ZType): Var =
  (* Pop a value into a new temporary.  It isn't freed: a back end may leave
     a load of it on its stack for some time. *)
  VAR v := self.child.declare_temp (TargetMap.CG_Bytes[t],
                                    TargetMap.CG_Align_bytes[t], t,
                                    in_memory := FALSE, typename := M3ID.NoID);
  BEGIN
    self.child.store (v, 0, t, t);
    RETURN v;
  END Temp;

PROCEDURE Once (self: Out;  v: Var;  t: ZType) =
  BEGIN
    self.child.once (v);
    self.child.load (v, 0, t, t);
  END Once;

BEGIN
END M3CG_Once.

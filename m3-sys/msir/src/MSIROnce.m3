(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

MODULE MSIROnce;

IMPORT MSIR, MSIRRuntime, RTParams, Text, TextRefTbl;
FROM MSIR IMPORT Op, ParamMode, ValueKind;

CONST
  Address = SET OF Op {
    Op.Convert, Op.PtrAdd, Op.PtrAddDyn, Op.FieldAddr, Op.ArrayElemAddr };

  (* a result that can be had by computing it again from the operands *)
  Pure = Address + SET OF Op {
    Op.ZExt, Op.SExt, Op.INarrow, Op.Select, Op.ExtractValue,
    Op.IAdd, Op.ISub, Op.IMul, Op.IDiv, Op.IMod, Op.IUDiv, Op.IUMod,
    Op.IAnd, Op.IOr, Op.IXor, Op.IShl, Op.ILShr, Op.IAShr, Op.IRotL, Op.IRotR };

  Tests = SET OF Op {
    Op.ICmp, Op.Case, Op.Typecase, Op.Istype,
    Op.IAddOverflows, Op.ISubOverflows, Op.IMulOverflows };

  Direct   = SET OF Op { Op.Call, Op.Invoke };
  Indirect = SET OF Op { Op.CallIndirect, Op.InvokeIndirect };
  Branches = SET OF Op { Op.Br, Op.CondBr, Op.Invoke, Op.InvokeIndirect };

TYPE
  (* what is known of a value, and, if it is the address of a variable, of
     the variable *)
  Note = REF RECORD
    run:    INTEGER;         (* the Mark that made it *)
    uses   := 0;             (* of the value *)
    from:   Values := NIL;   (* formal, block parameter: what it is given *)
    tested := -1;            (* the value is: ORD (and used elsewhere) *)
    reads  := 0;             (* of the variable *)
    writes: Writes := NIL;   (* to the variable, or a call that may write it *)
    held   := -1;            (* as tested, for what the variable holds *)
  END;

  Values = REF RECORD v: MSIR.Value;  next: Values END;
  Writes = REF RECORD i: MSIR.Insn;  arg: INTEGER;  next: Writes END;
    (* arg: the variable's address is the call's argument arg *)

  Insns = REF RECORD i: MSIR.Insn;  next: Insns END;
  Procs = REF RECORD p: MSIR.Proc;  next: Procs END;

  (* the procedures with n parameters, and the indirect calls with n
     arguments *)
  Arity = RECORD procs: Procs := NIL;  calls: Insns := NIL;  tested := -1 END;

  Work = REF RECORD
    v: MSIR.Value;
    variable: BOOLEAN;  (* v is the address of a variable that is tested *)
    again: BOOLEAN;     (* and used elsewhere too *)
    next: Work;
  END;

VAR
  off     := RTParams.IsPresent ("nomsironce");
  run     := 0;
  work:    Work;
  results: TextRefTbl.T;  (* procedure name -> Values, what it returns *)
  arities: REF ARRAY OF Arity;

PROCEDURE Mark (m: MSIR.Module) =
  VAR w: Work;
  BEGIN
    IF off THEN RETURN END;
    INC (run);
    work := NIL;
    results := NEW (TextRefTbl.Default).init ();
    arities := NEW (REF ARRAY OF Arity, 16);
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      Scan (MSIR.ModuleProc (m, i));
    END;
    WHILE work # NIL DO
      w := work;  work := w.next;
      IF w.variable THEN Held (w.v, w.again) ELSE Tested (w.v, w.again) END;
    END;
    results := NIL;  arities := NIL;
  END Mark;

(*--------------------------------------------------------------- the module *)

PROCEDURE Scan (p: MSIR.Proc) =
  VAR b: MSIR.Block;  i: MSIR.Insn;  op: Op;  v: MSIR.Value;  rets: Values := NIL;
  BEGIN
    IF MSIR.ProcBlockCount (p) = 0 THEN RETURN END;
    Grow (MSIR.ProcParamCount (p));
    WITH a = arities[MSIR.ProcParamCount (p)] DO
      a.procs := NEW (Procs, p := p, next := a.procs);
    END;
    FOR k := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, k);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);  op := MSIR.InsnOp (i);
        FOR u := 0 TO MSIR.InsnUseCount (i) - 1 DO
          v := MSIR.InsnUse (i, u);
          IF Tracked (v) THEN INC (NoteOf (v).uses) END;
        END;
        IF op = Op.Load THEN
          v := Variable (MSIR.InsnOperand (i, 0));
          IF v # NIL THEN INC (NoteOf (v).reads) END;
        ELSIF op = Op.Store OR op = Op.GcStore THEN
          Write (i, MSIR.InsnOperand (i, 1), 0);
          Escape (MSIR.InsnOperand (i, 0));
        ELSIF op = Op.Select THEN
          Escape (MSIR.InsnOperand (i, 1));
          Escape (MSIR.InsnOperand (i, 2));
        ELSIF op IN Direct THEN
          Call (i, MSIR.InsnCallee (i));
        ELSIF op IN Indirect THEN
          VAR n := MSIR.InsnOperandCount (i) - 1;
          BEGIN
            Grow (n);
            WITH a = arities[n] DO
              a.calls := NEW (Insns, i := i, next := a.calls);
            END;
            FOR u := 0 TO n - 1 DO Write (i, MSIR.InsnOperand (i, u + 1), u) END;
          END;
        ELSIF op = Op.Ret AND MSIR.InsnOperandCount (i) > 0 THEN
          rets := NEW (Values, v := MSIR.InsnOperand (i, 0), next := rets);
        ELSIF op IN Tests OR MSIRRuntime.IsCheck (op) THEN
          FOR u := 0 TO MSIR.InsnOperandCount (i) - 1 DO
            (* a multi-way branch tests the value and then uses it *)
            Add (MSIR.InsnOperand (i, u), FALSE, op = Op.Case OR op = Op.Typecase);
          END;
        END;
        IF op IN Branches THEN
          Branch (i, 0);
          IF op # Op.Br THEN Branch (i, 1) END;
        END;
      END;
    END;
    IF rets # NIL THEN EVAL results.put (MSIR.ProcName (p), rets) END;
  END Scan;

(* Make arities[n] exist. *)
PROCEDURE Grow (n: INTEGER) =
  VAR a := arities;
  BEGIN
    IF n > LAST (a^) THEN
      arities := NEW (REF ARRAY OF Arity, MAX (2 * NUMBER (a^), n + 1));
      SUBARRAY (arities^, 0, NUMBER (a^)) := a^;
    END;
  END Grow;

PROCEDURE Call (i: MSIR.Insn;  callee: MSIR.Proc) =
  VAR body := MSIR.ProcBlockCount (callee) > 0;  v: MSIR.Value;
  BEGIN
    FOR k := 0 TO MSIR.InsnOperandCount (i) - 1 DO
      v := MSIR.InsnOperand (i, k);
      Write (i, v, k);
      IF body AND k < MSIR.ProcParamCount (callee) THEN
        Give (MSIR.ProcParam (callee, k), v);
      END;
    END;
  END Call;

PROCEDURE Branch (i: MSIR.Insn;  k: INTEGER) =
  VAR v: MSIR.Value;
  BEGIN
    FOR j := 0 TO MSIR.InsnBrArgCount (i, k) - 1 DO
      v := MSIR.InsnBrArg (i, k, j);
      Give (MSIR.BlockParamValue (MSIR.InsnBrTarget (i, k), j), v);
      Escape (v);
    END;
  END Branch;

PROCEDURE Give (to, v: MSIR.Value) =
  VAR n := NoteOf (to);
  BEGIN
    n.from := NEW (Values, v := v, next := n.from);
  END Give;

(* i, a store or a call, may write the variable that addr is in. *)
PROCEDURE Write (i: MSIR.Insn;  addr: MSIR.Value;  arg: INTEGER) =
  VAR v := Variable (addr);  n: Note;
  BEGIN
    IF v # NIL THEN
      n := NoteOf (v);
      n.writes := NEW (Writes, i := i, arg := arg, next := n.writes);
      IF MSIR.InsnOp (i) # Op.Store THEN INC (n.reads) END;
    END;
  END Write;

(* v is put where it is not followed.  If it is the address of a variable,
   what the variable holds may be tested anywhere. *)
PROCEDURE Escape (v: MSIR.Value) =
  VAR a := Variable (v);
  BEGIN
    IF a # NIL THEN Add (a, TRUE, TRUE) END;
  END Escape;

PROCEDURE Add (v: MSIR.Value;  variable, again: BOOLEAN) =
  BEGIN
    IF Tracked (v) THEN
      work := NEW (Work, v := v, variable := variable, again := again, next := work);
    END;
  END Add;

(*--------------------------------------------------------- what is tested *)

(* v is tested, or something computed from it is; again: and is used
   elsewhere too. *)
PROCEDURE Tested (v: MSIR.Value;  again: BOOLEAN) =
  VAR n := NoteOf (v);  d := MSIR.ValueDefInsn (v);  a: MSIR.Value;  ref: REFANY;
      op: Op;
  BEGIN
    again := again OR n.uses > 1;
    IF n.tested >= ORD (again) THEN RETURN END;
    n.tested := ORD (again);
    AddAll (n.from, again);
    IF MSIR.GetValueKind (v) = ValueKind.Param THEN
      EachActual (v, FALSE, again);
    END;
    IF d = NIL THEN RETURN END;
    op := MSIR.InsnOp (d);
    IF op = Op.Load THEN
      a := Variable (MSIR.InsnOperand (d, 0));
      IF a # NIL THEN Add (a, TRUE, again) END;
      IF again AND NOT InFrame (a) AND Keepable (MSIR.ValueType (v)) THEN
        MSIR.InsnSetOnce (d);
      END;
    ELSIF op IN Pure THEN
      FOR k := 0 TO MSIR.InsnOperandCount (d) - 1 DO
        Add (MSIR.InsnOperand (d, k), FALSE, again);
      END;
    ELSIF op IN Direct THEN
      IF MSIR.ProcBlockCount (MSIR.InsnCallee (d)) > 0
        AND results.get (MSIR.ProcName (MSIR.InsnCallee (d)), ref) THEN
        AddAll (ref, again);
      END;
    ELSIF op IN Indirect THEN
      WITH c = arities[MSIR.InsnOperandCount (d) - 1] DO
        IF c.tested < ORD (again) THEN
          c.tested := ORD (again);
          VAR p := c.procs;
          BEGIN
            WHILE p # NIL DO
              IF results.get (MSIR.ProcName (p.p), ref) THEN AddAll (ref, again) END;
              p := p.next;
            END;
          END;
        END;
      END;
    END;
  END Tested;

PROCEDURE AddAll (l: Values;  again: BOOLEAN) =
  BEGIN
    WHILE l # NIL DO Add (l.v, FALSE, again);  l := l.next END;
  END AddAll;

(* Add what the calls that may be of formal v's procedure, through a variable
   or as a method, give v; or the variables they give it the addresses of. *)
PROCEDURE EachActual (v: MSIR.Value;  variable, again: BOOLEAN) =
  VAR
    p := MSIR.ValueProc (v);  k := MSIR.ValueParam (v);
    c := arities[MSIR.ProcParamCount (p)].calls;
  BEGIN
    WHILE c # NIL DO
      IF SameModes (c.i, p) THEN
        WITH a = MSIR.InsnOperand (c.i, k + 1) DO
          IF NOT variable THEN Add (a, FALSE, again)
          ELSIF Variable (a) # NIL THEN Add (Variable (a), TRUE, again)
          END;
        END;
      END;
      c := c.next;
    END;
  END EachActual;

(* Can indirect call i be of p, which has as many parameters?  Its builder
   says which arguments are large values. *)
PROCEDURE SameModes (i: MSIR.Insn;  p: MSIR.Proc): BOOLEAN =
  CONST Large = SET OF ParamMode { ParamMode.Result, ParamMode.Copied };
  VAR a, f: ParamMode;
  BEGIN
    FOR k := 0 TO MSIR.ProcParamCount (p) - 1 DO
      a := MSIR.InsnArgMode (i, k);  f := MSIR.ProcParamMode (p, k);
      IF a # f AND (a IN Large OR f IN Large) THEN RETURN FALSE END;
    END;
    RETURN TRUE;
  END SameModes;

(* What variable v holds is tested. *)
PROCEDURE Held (v: MSIR.Value;  again: BOOLEAN) =
  VAR n := NoteOf (v);  w := n.writes;  l := n.from;  op: Op;
  BEGIN
    again := again OR n.reads > 1;
    IF n.held >= ORD (again) THEN RETURN END;
    n.held := ORD (again);
    WHILE w # NIL DO
      op := MSIR.InsnOp (w.i);
      IF op = Op.Store OR op = Op.GcStore THEN
        Stored (w.i, again);
      ELSIF op IN Direct THEN
        Called (w.i, w.arg, MSIR.InsnCallee (w.i), again);
      ELSE
        VAR p := arities[MSIR.InsnOperandCount (w.i) - 1].procs;
        BEGIN
          WHILE p # NIL DO
            IF SameModes (w.i, p.p) THEN Passed (p.p, w.arg, again) END;
            p := p.next;
          END;
        END;
      END;
      w := w.next;
    END;
    IF MSIR.GetValueKind (v) = ValueKind.Param THEN
      WHILE l # NIL DO
        IF Variable (l.v) # NIL THEN Add (Variable (l.v), TRUE, again) END;
        l := l.next;
      END;
      EachActual (v, TRUE, again);
    END;
  END Held;

(* Store i's value is tested. *)
PROCEDURE Stored (i: MSIR.Insn;  again: BOOLEAN) =
  VAR v := MSIR.InsnOperand (i, 0);  d := MSIR.ValueDefInsn (v);
  BEGIN
    IF d # NIL AND MSIR.InsnOp (d) = Op.Load AND Aggregate (MSIR.ValueType (v)) THEN
      Copied (i, MSIR.InsnOperand (d, 0), again);
    ELSE
      Add (v, FALSE, again);
    END;
  END Stored;

(* i copies a record or an array from src to a variable that is tested. *)
PROCEDURE Copied (i: MSIR.Insn;  src: MSIR.Value;  again: BOOLEAN) =
  VAR v := Variable (src);
  BEGIN
    IF v # NIL THEN Add (v, TRUE, again) END;
    IF again AND NOT InFrame (v) THEN MSIR.InsnSetOnce (i) END;
  END Copied;

(* Call i of p has the address of a variable that is tested as its argument
   arg. *)
PROCEDURE Called (i: MSIR.Insn;  arg: INTEGER;  p: MSIR.Proc;  again: BOOLEAN) =
  VAR name := MSIR.ProcName (p);
  BEGIN
    IF MSIR.ProcBlockCount (p) > 0 THEN
      Passed (p, arg, again);
    ELSIF Text.Equal (name, "memcpy") OR Text.Equal (name, "memmove") THEN
      IF arg = 0 THEN Copied (i, MSIR.InsnOperand (i, 1), again) END;
    ELSIF Text.Equal (name, "RTMisc__CopyElements") AND arg = 1 THEN
      (* not compiled in line, so the copy is opaque *)
      WITH v = Variable (MSIR.InsnOperand (i, 0)) DO
        IF v # NIL THEN Add (v, TRUE, again) END;
      END;
    END;
  END Called;

PROCEDURE Passed (p: MSIR.Proc;  arg: INTEGER;  again: BOOLEAN) =
  BEGIN
    IF arg < MSIR.ProcParamCount (p)
      AND MSIR.ProcParamMode (p, arg) IN SET OF ParamMode { ParamMode.Var, ParamMode.Result } THEN
      Add (MSIR.ProcParam (p, arg), TRUE, again);
    END;
  END Passed;

(*----------------------------------------------------------------- values *)

PROCEDURE Tracked (v: MSIR.Value): BOOLEAN =
  BEGIN
    RETURN v # NIL
       AND MSIR.GetValueKind (v) IN SET OF ValueKind {
             ValueKind.Param, ValueKind.BlockParam, ValueKind.InsnResult };
  END Tracked;

PROCEDURE NoteOf (v: MSIR.Value): Note =
  VAR n: Note;
  BEGIN
    v := MSIR.ValueOrigin (v);
    n := MSIR.ValueNote (v);
    IF n = NIL OR n.run # run THEN
      n := NEW (Note, run := run);
      MSIR.SetValueNote (v, n);
    END;
    RETURN n;
  END NoteOf;

(* The variable that addr is in, if it can be known: one of the frame (the
   Alloca's result), or a formal that is passed by reference (the Param),
   which may be in the caller's frame or not; else NIL. *)
PROCEDURE Variable (addr: MSIR.Value): MSIR.Value =
  VAR d: MSIR.Insn;
  BEGIN
    LOOP
      IF addr = NIL THEN RETURN NIL END;
      d := MSIR.ValueDefInsn (addr);
      IF d = NIL THEN
        IF MSIR.GetValueKind (addr) = ValueKind.Param
          AND MSIR.ProcParamMode (MSIR.ValueProc (addr), MSIR.ValueParam (addr))
                # ParamMode.ByValue THEN
          RETURN addr;
        END;
        RETURN NIL;
      END;
      IF MSIR.InsnOp (d) IN SET OF Op {Op.Alloca, Op.AllocaDyn} THEN RETURN addr END;
      IF NOT MSIR.InsnOp (d) IN Address THEN RETURN NIL END;
      addr := MSIR.InsnOperand (d, 0);
    END;
  END Variable;

(* Is variable v (Variable's result) in the procedure's own frame?  No other
   thread has its address, in a safe module. *)
PROCEDURE InFrame (v: MSIR.Value): BOOLEAN =
  BEGIN
    RETURN v # NIL AND MSIR.ValueDefInsn (v) # NIL;
  END InFrame;

PROCEDURE Aggregate (t: MSIR.T): BOOLEAN =
  BEGIN
    RETURN MSIR.Kind (t) IN SET OF MSIR.TypeKind {
             MSIR.TypeKind.Struct, MSIR.TypeKind.FixedArray };
  END Aggregate;

PROCEDURE Keepable (t: MSIR.T): BOOLEAN =
  BEGIN
    CASE MSIR.Kind (t) OF
    | MSIR.TypeKind.I8, MSIR.TypeKind.I16, MSIR.TypeKind.I32, MSIR.TypeKind.I64,
      MSIR.TypeKind.W8, MSIR.TypeKind.W16, MSIR.TypeKind.W32, MSIR.TypeKind.W64,
      MSIR.TypeKind.Ptr, MSIR.TypeKind.GcRef => RETURN TRUE;
    | MSIR.TypeKind.IWide => RETURN MSIR.BitWidth (t) <= 64;  (* a packed field *)
    ELSE RETURN Aggregate (t);
    END;
  END Keepable;

BEGIN
END MSIROnce.

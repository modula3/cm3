(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

MODULE MSIRBarrier;

IMPORT MSIR, MSIRRuntime, RefSeq, Target, Text, TextIntTbl, TextRefTbl;
FROM MSIR IMPORT Op;

CONST
  MaxDepth = 20;  (* of an address computation compared or followed *)
  MaxKnown = 50;  (* the slots, and the references, remembered at once *)

  (* An address within what operand 0 addresses, at a known place *)
  AddrOps = SET OF Op {Op.PtrAdd, Op.FieldAddr, Op.ArrayElemAddr};

  (* Changes no memory that a slot may be in.  Allocation may run the
     collector, which moves only what no thread refers to. *)
  Quiet = SET OF Op {
    Op.Alloca, Op.Load, Op.GcLoad, Op.GcDirty,
    Op.PtrAdd, Op.FieldAddr, Op.PtrAddDyn, Op.ArrayElemAddr,
    Op.OpenArraySize, Op.OpenArrayElemAddr, Op.Method, Op.Istype,
    Op.New, Op.OpenArrayNew,
    Op.ExtractValue, Op.Select, Op.Convert,
    Op.IAdd, Op.ISub, Op.IMul, Op.IDiv, Op.IMod, Op.IUDiv, Op.IUMod,
    Op.IAnd, Op.IOr, Op.IXor, Op.IShl, Op.ILShr, Op.IAShr, Op.IRotL, Op.IRotR,
    Op.FAdd, Op.FSub, Op.FMul, Op.FDiv, Op.FNeg, Op.FPAbs,
    Op.FPFloor, Op.FPCeil, Op.FPRound, Op.ICmp, Op.FCmp,
    Op.SIToFP, Op.FPToSI, Op.FPExt, Op.FPTrunc, Op.ZExt, Op.SExt, Op.INarrow,
    Op.SetUnion, Op.SetIntersect, Op.SetDifference, Op.SetMember,
    Op.SetSymDifference, Op.SetSingleton, Op.SetRange,
    Op.IAddOverflows, Op.ISubOverflows, Op.IMulOverflows,
    Op.Br, Op.CondBr, Op.Case, Op.Typecase, Op.Ret, Op.Unreachable };

TYPE
  (* What is known at a point of the code.  The lists are never changed, so
     blocks share them. *)
  State = RECORD
    mems   : Mem := NIL;    nMems  := 0;
    solid  : Known := NIL;  nSolid := 0;
  END;

  Mem = REF RECORD        (* the slot at addr holds val *)
    addr  : MSIR.Value;
    val   : MSIR.Value;
    local : MSIR.Insn;    (* the variable addr is in, if only loads and
                             stores reach that; else NIL *)
    next  : Mem;
  END;

  Known = REF RECORD      (* val is not NIL: its object has been reached *)
    val  : MSIR.Value;
    by   : MSIR.Insn;     (* the gc.load or gc.store that did *)
    next : Known;
  END;

  Proc = RECORD
    p      : MSIR.Proc;
    same   : TextRefTbl.T;   (* a load's result -> the value it is, by name *)
    repl   : TextRefTbl.T;   (* a removed gc.load's -> what to use instead *)
    keep   : TextRefTbl.T;   (* gc.loads that stand for a NIL check removed *)
    escape : TextRefTbl.T;   (* an alloca -> itself, if its address goes
                                anywhere but to loads and stores *)
    checks : RefSeq.T;       (* the NIL checks to remove *)
  END;

VAR mod: MSIR.Module;  (* the one being done *)

PROCEDURE Resolve (m: MSIR.Module) =
  VAR p: MSIR.Proc;  n: INTEGER;  keep: TextRefTbl.T;
  BEGIN
    mod := m;
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      p := MSIR.ModuleProc (m, i);
      n := GcLoads (p);
      IF n > 0 THEN
        INC (counts.loads, n);
        keep := NEW (TextRefTbl.Default).init ();
        IF n > 1 THEN Reuse (p, keep) END;
        Compared (p, keep);
      END;
    END;
  END Resolve;

PROCEDURE GcLoads (p: MSIR.Proc): INTEGER =
  VAR b: MSIR.Block;  n := 0;
  BEGIN
    FOR k := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, k);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        IF MSIR.InsnOp (MSIR.BlockInsn (b, j)) = Op.GcLoad THEN INC (n) END;
      END;
    END;
    RETURN n;
  END GcLoads;

(*--------------------------------------------------------------- reuse ---*)

PROCEDURE Reuse (p: MSIR.Proc;  keep: TextRefTbl.T) =
  VAR
    n     := MSIR.ProcBlockCount (p);
    q     : Proc;
    pred  := Preds (p);
    out   := NEW (REF ARRAY OF State, n);
    done  := NEW (REF ARRAY OF BOOLEAN, n);
    stack := NEW (REF ARRAY OF INTEGER, n);
    sp, k : INTEGER;
    s     : State;
  BEGIN
    q.p := p;
    q.keep := keep;
    q.same   := NEW (TextRefTbl.Default).init ();
    q.repl   := NEW (TextRefTbl.Default).init ();
    q.escape := NEW (TextRefTbl.Default).init ();
    q.checks := NEW (RefSeq.T).init ();
    FindEscapes (q);
    FOR j := 0 TO n - 1 DO done[j] := FALSE END;
    FOR j := 0 TO n - 1 DO
      (* a block after the one block it is entered from *)
      sp := 0;  k := j;
      WHILE k >= 0 AND NOT done[k] AND sp < n DO
        stack[sp] := k;  INC (sp);  k := pred[k];
      END;
      WHILE sp > 0 DO
        DEC (sp);  k := stack[sp];
        IF NOT done[k] THEN
          s := State {};
          IF pred[k] >= 0 AND done[pred[k]] THEN s := out[pred[k]] END;
          Walk (q, MSIR.ProcBlock (p, k), s);
          out[k] := s;  done[k] := TRUE;
        END;
      END;
    END;
    IF q.repl.size () > 0 OR q.checks.size () > 0 THEN Rewrite (q) END;
  END Reuse;

(* The index of the one block each is entered from, of its own scope; -1 if
   there is none. *)
PROCEDURE Preds (p: MSIR.Proc): REF ARRAY OF INTEGER =
  CONST None = -1;  Many = -2;
  VAR
    n     := MSIR.ProcBlockCount (p);
    index := NEW (TextIntTbl.Default).init (n);
    pred  := NEW (REF ARRAY OF INTEGER, n);
    b     : MSIR.Block;
    s     : MSIR.Scope;
    to    : REF ARRAY OF MSIR.Block;
    k     : INTEGER;
  BEGIN
    FOR j := 0 TO n - 1 DO
      EVAL index.put (MSIR.BlockLabel (MSIR.ProcBlock (p, j)), j);
      pred[j] := None;
    END;
    FOR j := 0 TO n - 1 DO
      to := MSIR.BlockTargets (MSIR.ProcBlock (p, j));
      FOR t := 0 TO LAST (to^) DO
        IF index.get (MSIR.BlockLabel (to[t]), k) THEN
          IF pred[k] = None THEN pred[k] := j ELSE pred[k] := Many END;
        END;
      END;
    END;
    FOR j := 0 TO n - 1 DO
      b := MSIR.ProcBlock (p, j);  s := MSIR.BlockScope (b);
      IF j = 0 OR pred[j] < 0
         OR MSIR.BlockScope (MSIR.ProcBlock (p, pred[j])) # s
         OR s # NIL AND MSIR.ScopeEntry (s) = b THEN
        pred[j] := None;
      END;
    END;
    RETURN pred;
  END Preds;

PROCEDURE Walk (VAR q: Proc;  b: MSIR.Block;  VAR s: State) =
  VAR i: MSIR.Insn;  op: Op;  res, addr, val: MSIR.Value;
      root, by: MSIR.Insn;
  BEGIN
    FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
      i := MSIR.BlockInsn (b, j);  op := MSIR.InsnOp (i);
      CASE op OF
      | Op.Load =>
          (* a variable of the procedure's own *)
          addr := MSIR.InsnOperand (i, 0);  res := MSIR.InsnResult (i);
          root := Local (q, addr);
          IF root # NIL AND NOT Aggregate (res) THEN
            val := Find (q, s, addr, res);
            IF val # NIL
              THEN EVAL q.same.put (MSIR.ValueName (res), val);
              ELSE Add (s, addr, res, root);
            END;
          END;
      | Op.GcLoad =>
          addr := MSIR.InsnOperand (i, 0);  res := MSIR.InsnResult (i);
          val := Find (q, s, addr, res);
          IF val # NIL THEN
            EVAL q.same.put (MSIR.ValueName (res), val);
            EVAL q.repl.put (MSIR.ValueName (res), val);
          ELSE
            Add (s, addr, res, Local (q, addr));
            Reached (q, s, addr, i);
          END;
      | Op.Store, Op.GcStore =>
          val := Canon (q, MSIR.InsnOperand (i, 0));
          addr := MSIR.InsnOperand (i, 1);
          root := Local (q, addr);
          Kill (s, addr, root, val);
          IF NOT Aggregate (val) AND (root # NIL OR Held (q, val)) THEN
            Add (s, addr, val, root);
          END;
          IF op = Op.GcStore THEN Reached (q, s, addr, i) END;
      | Op.NilCheck =>
          by := Solid (q, s, MSIR.InsnOperand (i, 0));
          IF by # NIL THEN
            q.checks.addhi (i);
            IF MSIR.InsnOp (by) = Op.GcLoad THEN
              EVAL q.keep.put (MSIR.ValueName (MSIR.InsnResult (by)), by);
            END;
          END;
      ELSE
        IF NOT op IN Quiet AND NOT MSIRRuntime.IsCheck (op) THEN Forget (s) END;
      END;
    END;
  END Walk;

PROCEDURE Add (VAR s: State;  addr, val: MSIR.Value;  root: MSIR.Insn) =
  BEGIN
    IF s.nMems >= MaxKnown THEN s.mems := NIL;  s.nMems := 0 END;
    INC (s.nMems);
    s.mems := NEW (Mem, addr := addr, val := val, local := root, next := s.mems);
  END Add;

(* The value known to be in the slot at addr, if it can stand for like. *)
PROCEDURE Find (VAR q: Proc;  READONLY s: State;  addr, like: MSIR.Value)
  : MSIR.Value =
  VAR m := s.mems;
  BEGIN
    WHILE m # NIL DO
      IF SameAddr (q, m.addr, addr, 0) THEN
        IF MSIR.Equal (MSIR.ValueType (m.val), MSIR.ValueType (like)) THEN
          RETURN Canon (q, m.val);
        END;
        RETURN NIL;
      END;
      m := m.next;
    END;
    RETURN NIL;
  END Find;

(* Drop what a store of val to addr, in local variable root if not NIL, may
   change. *)
PROCEDURE Kill (VAR s: State;  addr: MSIR.Value;  root: MSIR.Insn;
                val: MSIR.Value) =
  VAR m := s.mems;  new: Mem := NIL;  changed := FALSE;
  BEGIN
    WHILE m # NIL DO
      IF m.local # root OR root = NIL AND Apart (m.addr, addr, val) THEN
        new := NEW (Mem, addr := m.addr, val := m.val, local := m.local,
                    next := new);
      ELSE
        changed := TRUE;
      END;
      m := m.next;
    END;
    IF changed THEN s.mems := new END;
  END Kill;

(* Drop all but the local variables: another procedure or thread may have
   changed anything else. *)
PROCEDURE Forget (VAR s: State) =
  VAR m := s.mems;  new: Mem := NIL;
  BEGIN
    WHILE m # NIL DO
      IF m.local # NIL THEN
        new := NEW (Mem, addr := m.addr, val := m.val, local := m.local,
                    next := new);
      END;
      m := m.next;
    END;
    s.mems := new;
  END Forget;

(* Is a store of val to addr sure not to change the reference at held, neither
   being in a local variable?  By the fields they are: two different fields
   of objects or records are different variables, whatever the objects.  That
   is, where memory has the types its addresses say (ModuleTypedMemory), and
   neither container is one that the module views as another type. *)
PROCEDURE Apart (held, addr, val: MSIR.Value): BOOLEAN =
  VAR a := MSIR.ValueDefInsn (held);  b := MSIR.ValueDefInsn (addr);
  BEGIN
    IF Aggregate (val) OR NOT MSIR.ModuleTypedMemory (mod) THEN RETURN FALSE END;
    RETURN a # NIL AND b # NIL
       AND MSIR.InsnOp (a) = Op.FieldAddr AND MSIR.InsnOp (b) = Op.FieldAddr
       AND (MSIR.InsnTypeUid (a) # MSIR.InsnTypeUid (b)
            OR MSIR.InsnFieldIndex (a) # MSIR.InsnFieldIndex (b))
       AND NOT MSIR.ModuleIsPunned (mod, MSIR.InsnTypeUid (a))
       AND NOT MSIR.ModuleIsPunned (mod, MSIR.InsnTypeUid (b));
  END Apart;

(* An access through addr has reached the object it is in: the reference it
   starts from is not NIL. *)
PROCEDURE Reached (VAR q: Proc;  VAR s: State;  addr: MSIR.Value;
                   by: MSIR.Insn) =
  VAR v := addr;  d := MSIR.ValueDefInsn (v);  off, steps := 0;
  BEGIN
    WHILE d # NIL AND steps < MaxDepth AND MSIR.InsnOp (d) IN AddrOps DO
      IF MSIR.InsnOp (d) = Op.ArrayElemAddr THEN RETURN END;
      INC (off, MSIR.InsnExtractIdx (d));  INC (steps);
      v := MSIR.InsnOperand (d, 0);  d := MSIR.ValueDefInsn (v);
    END;
    IF 0 <= off AND off < Target.First_readable_addr AND Named (v)
       AND Solid (q, s, v) = NIL THEN
      IF s.nSolid >= MaxKnown THEN s.solid := NIL;  s.nSolid := 0 END;
      INC (s.nSolid);
      s.solid := NEW (Known, val := Canon (q, v), by := by, next := s.solid);
    END;
  END Reached;

(* The instruction that shows that v is not NIL, or NIL if none is known. *)
PROCEDURE Solid (VAR q: Proc;  READONLY s: State;  v: MSIR.Value): MSIR.Insn =
  VAR k := s.solid;  c := Canon (q, v);
  BEGIN
    WHILE k # NIL DO
      IF Same (k.val, c) THEN RETURN k.by END;
      k := k.next;
    END;
    RETURN NIL;
  END Solid;

(*-------------------------------------------------------------- values ---*)

(* Does v have a name of its own?  A parameter, or an instruction's result. *)
PROCEDURE Named (v: MSIR.Value): BOOLEAN =
  BEGIN
    RETURN v # NIL AND MSIR.ValueName (v) # NIL
       AND (MSIR.GetValueKind (v) = MSIR.ValueKind.Param
            OR MSIR.GetValueKind (v) = MSIR.ValueKind.BlockParam
            OR MSIR.ValueDefInsn (v) # NIL);
  END Named;

(* The value that v, a load's result, is known to be; else v. *)
PROCEDURE Canon (VAR q: Proc;  v: MSIR.Value): MSIR.Value =
  VAR ref: REFANY;
  BEGIN
    IF Named (v) AND q.same.get (MSIR.ValueName (v), ref) THEN RETURN ref END;
    RETURN v;
  END Canon;

(* One value?  By name: RetypeValue makes copies. *)
PROCEDURE Same (u, v: MSIR.Value): BOOLEAN =
  BEGIN
    RETURN u = v
        OR Named (u) AND Named (v)
           AND Text.Equal (MSIR.ValueName (u), MSIR.ValueName (v));
  END Same;

(* Is it sure that u and v are one address? *)
PROCEDURE SameAddr (VAR q: Proc;  u, v: MSIR.Value;  depth: INTEGER): BOOLEAN =
  VAR a, b: MSIR.Insn;  ku, kv: MSIR.ValueKind;
  BEGIN
    IF u = NIL OR v = NIL OR depth > MaxDepth THEN RETURN FALSE END;
    u := Canon (q, u);  v := Canon (q, v);
    IF Same (u, v) THEN RETURN TRUE END;
    ku := MSIR.GetValueKind (u);  kv := MSIR.GetValueKind (v);
    IF ku # kv THEN RETURN FALSE END;
    CASE ku OF
    | MSIR.ValueKind.ConstInt, MSIR.ValueKind.GlobalRef,
      MSIR.ValueKind.StructFieldRef =>
        RETURN MSIR.Equal (MSIR.ValueType (u), MSIR.ValueType (v))
           AND MSIR.SameConst (u, v);
    | MSIR.ValueKind.InsnResult =>
        a := MSIR.ValueDefInsn (u);  b := MSIR.ValueDefInsn (v);
        IF a = NIL OR b = NIL  (* a symbol, such as a typecell *)
           OR MSIR.InsnOp (a) # MSIR.InsnOp (b)
           OR NOT MSIR.InsnOp (a) IN SET OF Op {
                Op.PtrAdd, Op.FieldAddr, Op.ArrayElemAddr, Op.PtrAddDyn,
                Op.Narrow, Op.Convert, Op.IAdd, Op.ISub, Op.IMul, Op.ZExt, Op.SExt }
           OR MSIR.InsnExtractIdx (a) # MSIR.InsnExtractIdx (b)
           OR NOT MSIR.Equal (MSIR.ValueType (u), MSIR.ValueType (v))
           OR MSIR.InsnOperandCount (a) # MSIR.InsnOperandCount (b) THEN
          RETURN FALSE;
        END;
        IF MSIR.InsnOp (a) = Op.Narrow THEN  (* not the typecell *)
          RETURN SameAddr (q, MSIR.InsnOperand (a, 0), MSIR.InsnOperand (b, 0),
                           depth + 1);
        END;
        FOR k := 0 TO MSIR.InsnOperandCount (a) - 1 DO
          IF NOT SameAddr (q, MSIR.InsnOperand (a, k), MSIR.InsnOperand (b, k),
                           depth + 1) THEN
            RETURN FALSE;
          END;
        END;
        RETURN TRUE;
    ELSE RETURN FALSE;
    END;
  END SameAddr;

PROCEDURE Aggregate (v: MSIR.Value): BOOLEAN =
  BEGIN
    CASE MSIR.Kind (MSIR.ValueType (v)) OF
    | MSIR.TypeKind.I1 .. MSIR.TypeKind.I64, MSIR.TypeKind.W8 .. MSIR.TypeKind.W64,
      MSIR.TypeKind.F32 .. MSIR.TypeKind.F128, MSIR.TypeKind.Ptr,
      MSIR.TypeKind.GcRef =>
        RETURN FALSE;
    ELSE RETURN TRUE;
    END;
  END Aggregate;

(* Is v a reference that the procedure holds, as the collector sees it?  Not
   one read without the barrier from anywhere but a local variable. *)
PROCEDURE Held (VAR q: Proc;  v: MSIR.Value): BOOLEAN =
  VAR d: MSIR.Insn;
  BEGIN
    IF MSIR.Kind (MSIR.ValueType (v)) # MSIR.TypeKind.GcRef
       OR NOT Named (v) THEN
      RETURN FALSE;
    END;
    d := MSIR.ValueDefInsn (v);
    IF d = NIL THEN RETURN TRUE END;  (* a parameter *)
    CASE MSIR.InsnOp (d) OF
    | Op.GcLoad, Op.New, Op.OpenArrayNew, Op.Call, Op.CallIndirect =>
        RETURN TRUE;
    | Op.Load => RETURN Local (q, MSIR.InsnOperand (d, 0)) # NIL;
    ELSE RETURN FALSE;
    END;
  END Held;

(*----------------------------------------------------- local variables ---*)

(* The alloca that addr is in, if only loads and stores reach it. *)
PROCEDURE Local (VAR q: Proc;  addr: MSIR.Value): MSIR.Insn =
  VAR d := MSIR.ValueDefInsn (addr);  steps := 0;  ref: REFANY;
  BEGIN
    WHILE d # NIL AND steps < MaxDepth AND MSIR.InsnOp (d) IN AddrOps DO
      d := MSIR.ValueDefInsn (MSIR.InsnOperand (d, 0));  INC (steps);
    END;
    IF d = NIL OR MSIR.InsnOp (d) # Op.Alloca
       OR q.escape.get (MSIR.ValueName (MSIR.InsnResult (d)), ref) THEN
      RETURN NIL;
    END;
    RETURN d;
  END Local;

PROCEDURE FindEscapes (VAR q: Proc) =
  VAR b: MSIR.Block;  i: MSIR.Insn;  op: Op;

  PROCEDURE Note (v: MSIR.Value) =
    (* v goes somewhere else: so does the alloca it may be in *)
    VAR d := MSIR.ValueDefInsn (v);
    BEGIN
      WHILE d # NIL AND MSIR.InsnOp (d) IN AddrOps DO
        d := MSIR.ValueDefInsn (MSIR.InsnOperand (d, 0));
      END;
      IF d # NIL AND MSIR.InsnOp (d) = Op.Alloca THEN
        EVAL q.escape.put (MSIR.ValueName (MSIR.InsnResult (d)), d);
      END;
    END Note;

  BEGIN
    FOR k := 0 TO MSIR.ProcBlockCount (q.p) - 1 DO
      b := MSIR.ProcBlock (q.p, k);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);  op := MSIR.InsnOp (i);
        FOR u := 0 TO MSIR.InsnUseCount (i) - 1 DO
          IF NOT ((op = Op.Load OR op = Op.GcLoad OR op IN AddrOps) AND u = 0
                  OR (op = Op.Store OR op = Op.GcStore) AND u = 1) THEN
            IF MSIR.InsnUse (i, u) # NIL THEN Note (MSIR.InsnUse (i, u)) END;
          END;
        END;
      END;
    END;
  END FindEscapes;

(*------------------------------------------------------------- changes ---*)

PROCEDURE Rewrite (VAR q: Proc) =
  VAR
    b     : MSIR.Block;
    insns : REF ARRAY OF MSIR.Insn;
    i     : MSIR.Insn;
    v, new : MSIR.Value;
    ref   : REFANY;
    gone  := 0;   (* checks are in the order they were met, not the code's *)
  BEGIN
    FOR k := 0 TO MSIR.ProcBlockCount (q.p) - 1 DO
      b := MSIR.ProcBlock (q.p, k);
      insns := MSIR.BlockTakeInsns (b);
      FOR j := 0 TO LAST (insns^) DO
        i := insns[j];
        IF MSIR.InsnOp (i) = Op.GcLoad
           AND q.repl.get (MSIR.ValueName (MSIR.InsnResult (i)), ref) THEN
          INC (counts.reused);
        ELSIF MSIR.InsnOp (i) = Op.NilCheck AND Listed (q.checks, i) THEN
          INC (gone);
        ELSE
          FOR u := 0 TO MSIR.InsnUseCount (i) - 1 DO
            v := MSIR.InsnUse (i, u);
            IF Named (v) AND q.repl.get (MSIR.ValueName (v), ref) THEN
              (* a use may see the value at a type of its own (RetypeValue) *)
              new := ref;
              IF NOT MSIR.Equal (MSIR.ValueType (new), MSIR.ValueType (v)) THEN
                new := MSIR.RetypeValue (new, MSIR.ValueType (v));
              END;
              MSIR.InsnSetUse (i, u, new);
            END;
          END;
          MSIR.BlockAppendInsn (b, i);
        END;
      END;
    END;
    INC (counts.checks, gone);
  END Rewrite;

PROCEDURE Listed (s: RefSeq.T;  i: MSIR.Insn): BOOLEAN =
  BEGIN
    FOR k := 0 TO s.size () - 1 DO
      IF s.get (k) = i THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END Listed;

(*------------------------------------------------------------ compared ---*)

(* The gc.loads whose results are used, and only to compare them or to test
   them for NIL, become loads.  One whose result nothing uses is there for
   its barrier (CompareSwap), and keeps it; so does one that stands for a NIL
   check (keep), since an optimiser may leave out a load. *)
PROCEDURE Compared (p: MSIR.Proc;  keep: TextRefTbl.T) =
  VAR
    other := NEW (TextRefTbl.Default).init ();  (* values used otherwise *)
    tested := NEW (TextRefTbl.Default).init ();
    b: MSIR.Block;  i: MSIR.Insn;  v: MSIR.Value;  name: TEXT;  ref: REFANY;
  BEGIN
    FOR k := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, k);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);
        FOR u := 0 TO MSIR.InsnUseCount (i) - 1 DO
          v := MSIR.InsnUse (i, u);
          IF Named (v) THEN
            IF MSIR.InsnOp (i) = Op.ICmp
              THEN EVAL tested.put (MSIR.ValueName (v), i);
              ELSE EVAL other.put (MSIR.ValueName (v), i);
            END;
          END;
        END;
      END;
    END;
    FOR k := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, k);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);
        IF MSIR.InsnOp (i) = Op.GcLoad THEN
          name := MSIR.ValueName (MSIR.InsnResult (i));
          IF tested.get (name, ref) AND NOT other.get (name, ref)
             AND NOT keep.get (name, ref) THEN
            MSIR.InsnDropReadBarrier (i);
            INC (counts.compared);
          END;
        END;
      END;
    END;
  END Compared;

BEGIN
END MSIRBarrier.

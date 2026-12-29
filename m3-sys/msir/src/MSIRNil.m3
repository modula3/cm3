(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

MODULE MSIRNil;

IMPORT MSIR, MSIRLayout, MSIRRuntime, Target, Text, TextRefTbl, TextIntTbl;
FROM MSIR IMPORT Op, NilNeed;

CONST
  MaxDepth = 100;  (* of the search for a use; beyond it, a value may be unused *)

  (* An address within what operand 0 addresses.  Not ptr.add_dyn: its offset
     may be anything (ADDRESS arithmetic). *)
  AddrOps = SET OF Op {Op.PtrAdd, Op.FieldAddr, Op.ArrayElemAddr};

  (* No effect but the result, so used only if the result is. *)
  PureOps = SET OF Op {
    Op.Load, Op.PtrAdd, Op.FieldAddr, Op.PtrAddDyn, Op.ArrayElemAddr,
    Op.OpenArraySize, Op.OpenArrayElemAddr, Op.Method, Op.Istype,
    Op.ExtractValue, Op.Select, Op.Convert,
    Op.IAdd, Op.ISub, Op.IMul, Op.IDiv, Op.IMod, Op.IUDiv, Op.IUMod,
    Op.IAnd, Op.IOr, Op.IXor, Op.IShl, Op.ILShr, Op.IAShr, Op.IRotL, Op.IRotR,
    Op.FAdd, Op.FSub, Op.FMul, Op.FDiv, Op.FNeg, Op.FPAbs,
    Op.FPFloor, Op.FPCeil, Op.FPRound, Op.ICmp, Op.FCmp,
    Op.SIToFP, Op.FPToSI, Op.FPExt, Op.FPTrunc, Op.ZExt, Op.SExt, Op.INarrow,
    Op.SetUnion, Op.SetIntersect, Op.SetDifference, Op.SetMember,
    Op.SetSymDifference, Op.SetSingleton, Op.SetRange,
    Op.IAddOverflows, Op.ISubOverflows, Op.IMulOverflows };

  CallOps = SET OF Op {Op.Call, Op.CallIndirect, Op.Invoke, Op.InvokeIndirect};

  (* What may lie between a check and the access that makes it: nothing the
     program can observe if the access faults.  Allocation is not
     observable, nor are the barriers; another check that fails reports an
     error of the same statement, whose order of evaluation is open. *)
  Transparent = PureOps + SET OF Op {
    Op.Alloca, Op.GcLoad, Op.GcDirty, Op.New,
    Op.NilCheck, Op.RangeCheck, Op.SubscriptCheck, Op.ShapeCheck, Op.Narrow,
    Op.IAddOvf, Op.ISubOvf, Op.IMulOvf };

TYPE
  Tri = {Unknown, No, Yes};

  Use = RECORD
    block : INTEGER;       (* the block's index in the procedure *)
    at    : INTEGER;       (* the instruction's in the block *)
    k     : INTEGER;       (* the operand *)
    insn  : MSIR.Insn;
  END;

  (* What the procedure does with one parameter or instruction's result. *)
  Info = REF RECORD
    uses   : REF ARRAY OF Use;   (* in the order of the code *)
    n      := 0;
    used   := Tri.Unknown;       (* on every path from its definition? *)
    slot   := Tri.Unknown;       (* a variable only loaded and stored? *)
    first  : REF ARRAY OF INTEGER := NIL;  (* its first use in each block *)
    liveIn : REF ARRAY OF Tri := NIL;      (* at each block's start *)
  END;

  Proc = RECORD
    p      : MSIR.Proc;
    infos  : TextRefTbl.T;       (* a value's name -> its Info *)
    blocks : TextIntTbl.T;       (* a block's label -> its index *)
  END;

PROCEDURE Resolve (m: MSIR.Module;  policy: Policy) =
  VAR p: MSIR.Proc;
  BEGIN
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      p := MSIR.ModuleProc (m, i);
      IF HasChecks (p) THEN DoProc (p, policy) END;
    END;
  END Resolve;

PROCEDURE HasChecks (p: MSIR.Proc): BOOLEAN =
  VAR b: MSIR.Block;
  BEGIN
    FOR k := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, k);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        IF Optional (MSIR.BlockInsn (b, j)) THEN RETURN TRUE END;
      END;
    END;
    RETURN FALSE;
  END HasChecks;

PROCEDURE Optional (i: MSIR.Insn): BOOLEAN =
  BEGIN
    RETURN MSIR.InsnOp (i) = Op.NilCheck
       AND MSIR.InsnNilNeed (i) # NilNeed.Always;
  END Optional;

PROCEDURE DoProc (p: MSIR.Proc;  policy: Policy) =
  VAR
    q     : Proc;
    n     := MSIR.ProcBlockCount (p);
    drops := NEW (REF ARRAY OF REF ARRAY OF BOOLEAN, n);
  BEGIN
    q.p := p;
    IF policy # Policy.None THEN Index (q) END;
    (* Decide first: the uses' positions are those of the code as it is. *)
    FOR k := 0 TO n - 1 DO
      drops[k] := Decide (q, MSIR.ProcBlock (p, k), k, policy);
    END;
    FOR k := 0 TO n - 1 DO
      IF drops[k] # NIL THEN
        VAR b := MSIR.ProcBlock (p, k);  insns := MSIR.BlockTakeInsns (b);
        BEGIN
          FOR j := 0 TO LAST (insns^) DO
            IF NOT drops[k][j] THEN MSIR.BlockAppendInsn (b, insns[j]) END;
          END;
        END;
      END;
    END;
  END DoProc;

(* Which of b's checks go?  NIL if none does. *)
PROCEDURE Decide (VAR q: Proc;  b: MSIR.Block;  bx: INTEGER;
                  policy: Policy): REF ARRAY OF BOOLEAN =
  VAR
    n    := MSIR.BlockInsnCount (b);
    drop : REF ARRAY OF BOOLEAN := NIL;
    i    : MSIR.Insn;
  BEGIN
    FOR j := 0 TO n - 1 DO
      i := MSIR.BlockInsn (b, j);
      IF Optional (i) AND NOT Needed (q, b, bx, j, i, policy) THEN
        IF drop = NIL THEN
          drop := NEW (REF ARRAY OF BOOLEAN, n);
          FOR k := 0 TO n - 1 DO drop[k] := FALSE END;
        END;
        drop[j] := TRUE;
      END;
    END;
    RETURN drop;
  END Decide;

PROCEDURE Needed (VAR q: Proc;  b: MSIR.Block;  bx, j: INTEGER;  i: MSIR.Insn;
                  policy: Policy): BOOLEAN =
  VAR r := MSIR.InsnOperand (i, 0);
  BEGIN
    IF policy = Policy.None THEN RETURN FALSE END;
    CASE Following (q, b, bx, j, r) OF
    | Access.Sure  => RETURN policy = Policy.All;
    | Access.Maybe => RETURN TRUE;
    | Access.None  =>
        IF MSIR.InsnNilNeed (i) = NilNeed.Access THEN RETURN FALSE END;
        RETURN policy # Policy.Loads OR LoadedLater (q, r, 0);
    END;
  END Needed;

(* One value?  By name: RetypeValue makes copies. *)
PROCEDURE Same (u, v: MSIR.Value): BOOLEAN =
  VAR a, b: TEXT;
  BEGIN
    IF u = v THEN RETURN TRUE END;
    IF u = NIL OR v = NIL
       OR MSIR.GetValueKind (u) # MSIR.GetValueKind (v) THEN
      RETURN FALSE;
    END;
    CASE MSIR.GetValueKind (u) OF
    | MSIR.ValueKind.InsnResult, MSIR.ValueKind.Param,
      MSIR.ValueKind.BlockParam =>
        a := MSIR.ValueName (u);  b := MSIR.ValueName (v);
        RETURN a # NIL AND b # NIL AND Text.Equal (a, b);
    ELSE RETURN FALSE;
    END;
  END Same;

(*--------------------------------------------- the access after a check ---*)

TYPE Access = {
  None,      (* no access through r follows *)
  Maybe,     (* only loads whose value may be unused *)
  Sure };    (* one that faults if r is NIL, whatever the optimiser does *)

(* What follows the check of r at instruction j of b, before anything the
   program could observe. *)
PROCEDURE Following (VAR q: Proc;  b: MSIR.Block;  bx, j: INTEGER;
                     r: MSIR.Value): Access =
  VAR
    addrs : ARRAY [0 .. 7] OF MSIR.Value;   (* addresses within r^ *)
    offs  : ARRAY [0 .. 7] OF INTEGER;      (* their least offsets from r *)
    n     := 1;
    res   := Access.None;
    i     : MSIR.Insn;
    op    : Op;
    off   : INTEGER;

  PROCEDURE Within (v: MSIR.Value): BOOLEAN =
    BEGIN
      FOR k := 0 TO n - 1 DO
        IF Same (addrs[k], v) THEN off := offs[k];  RETURN TRUE END;
      END;
      RETURN FALSE;
    END Within;

  BEGIN
    addrs[0] := r;  offs[0] := 0;
    FOR k := j + 1 TO MSIR.BlockInsnCount (b) - 1 DO
      i  := MSIR.BlockInsn (b, k);
      op := MSIR.InsnOp (i);
      IF op IN AddrOps AND Within (MSIR.InsnOperand (i, 0)) THEN
        IF op # Op.ArrayElemAddr THEN INC (off, MSIR.InsnExtractIdx (i)) END;
        IF 0 <= off AND off < Target.First_readable_addr
           AND n < NUMBER (addrs) THEN
          addrs[n] := MSIR.InsnResult (i);  offs[n] := off;  INC (n);
        END;
      ELSE
        CASE op OF
        | Op.Load, Op.AtomicLoad =>
            IF Within (MSIR.InsnOperand (i, 0))
               AND Touches (MSIR.InsnResult (i)) THEN
              IF Used (q, MSIR.InsnResult (i), bx, 0) THEN
                RETURN Access.Sure;
              END;
              res := Access.Maybe;
            END;
        | Op.GcLoad, Op.GcDirty =>
            (* the barrier reads the object, or the reference loaded *)
            IF Within (MSIR.InsnOperand (i, 0)) THEN RETURN Access.Sure END;
        | Op.Store, Op.GcStore =>
            IF Within (MSIR.InsnOperand (i, 1))
               AND Touches (MSIR.InsnOperand (i, 0)) THEN
              RETURN Access.Sure;
            END;
        ELSE
        END;
      END;
      IF NOT op IN Transparent THEN RETURN res END;
    END;
    RETURN res;
  END Following;

(* Does loading or storing v touch memory?  Not if its type is a record of no
   fields or an array of no elements. *)
PROCEDURE Touches (v: MSIR.Value): BOOLEAN =
  VAR align: INTEGER;
  BEGIN
    RETURN MSIRLayout.Size (MSIR.ValueType (v), align) # 0;
  END Touches;

(* Is there a load through r or an address in r^ whose value may be unused
   (WITH z = r.b DO P (); EVAL z END)? *)
PROCEDURE LoadedLater (VAR q: Proc;  r: MSIR.Value;  depth: INTEGER): BOOLEAN =
  VAR f := InfoOf (q, r);  op: Op;
  BEGIN
    IF f = NIL OR depth > MaxDepth THEN RETURN FALSE END;
    FOR u := 0 TO f.n - 1 DO
      WITH w = f.uses[u] DO
        op := MSIR.InsnOp (w.insn);
        IF op IN AddrOps AND w.k = 0
           AND LoadedLater (q, MSIR.InsnResult (w.insn), depth + 1)
           OR op IN SET OF Op {Op.Load, Op.AtomicLoad}
           AND Touches (MSIR.InsnResult (w.insn))
           AND NOT Used (q, MSIR.InsnResult (w.insn), w.block, 0) THEN
          RETURN TRUE;
        END;
      END;
    END;
    RETURN FALSE;
  END LoadedLater;

(*------------------------------------------------------------- the uses ---*)

PROCEDURE Index (VAR q: Proc) =
  VAR
    n   := MSIR.ProcBlockCount (q.p);
    b   : MSIR.Block;
    i   : MSIR.Insn;
    v   : MSIR.Value;
    f   : Info;
    ref : REFANY;
  BEGIN
    q.infos  := NEW (TextRefTbl.Default).init ();
    q.blocks := NEW (TextIntTbl.Default).init (n);
    FOR bx := 0 TO n - 1 DO
      b := MSIR.ProcBlock (q.p, bx);
      EVAL q.blocks.put (MSIR.BlockLabel (b), bx);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);
        FOR k := 0 TO MSIR.InsnUseCount (i) - 1 DO
          v := MSIR.InsnUse (i, k);
          IF Keyed (v) THEN
            IF q.infos.get (MSIR.ValueName (v), ref) THEN
              f := ref;
            ELSE
              f := NEW (Info, uses := NEW (REF ARRAY OF Use, 2));
              EVAL q.infos.put (MSIR.ValueName (v), f);
            END;
            IF f.n > LAST (f.uses^) THEN
              VAR new := NEW (REF ARRAY OF Use, 2 * f.n);
              BEGIN
                SUBARRAY (new^, 0, f.n) := f.uses^;
                f.uses := new;
              END;
            END;
            f.uses[f.n] := Use {block := bx, at := j, k := k, insn := i};
            INC (f.n);
          END;
        END;
      END;
    END;
  END Index;

PROCEDURE InfoOf (VAR q: Proc;  v: MSIR.Value): Info =
  VAR ref: REFANY;
  BEGIN
    IF NOT Keyed (v) OR NOT q.infos.get (MSIR.ValueName (v), ref) THEN
      RETURN NIL;
    END;
    RETURN ref;
  END InfoOf;

(* Does v have an Info?  A parameter, or an instruction's result. *)
PROCEDURE Keyed (v: MSIR.Value): BOOLEAN =
  BEGIN
    RETURN v # NIL
       AND (MSIR.GetValueKind (v) = MSIR.ValueKind.Param
            OR MSIR.ValueDefInsn (v) # NIL);
  END Keyed;

(* Is v, computed in block bx, used by something that has an effect,
   whatever path is taken from there?  FALSE if in doubt.  "Whatever path":
   an optimiser may move a load to the one branch that uses it.  A call
   that raises does not count as a path: the load cannot move past a call
   that may do anything.  A question met again while it is being answered
   (a loop) is answered No, so a value carried round a loop that never
   uses it is unused. *)
PROCEDURE Used (VAR q: Proc;  v: MSIR.Value;  bx, depth: INTEGER): BOOLEAN =
  VAR f := InfoOf (q, v);
  BEGIN
    IF f = NIL OR depth > MaxDepth THEN RETURN FALSE END;
    IF f.used = Tri.Unknown THEN
      f.used := Tri.No;
      FOR u := 0 TO f.n - 1 DO
        IF f.uses[u].block = bx AND UsedBy (q, f.uses[u], depth + 1) THEN
          f.used := Tri.Yes;
          EXIT;
        END;
      END;
    END;
    RETURN f.used = Tri.Yes;
  END Used;

PROCEDURE UsedBy (VAR q: Proc;  READONLY u: Use;  depth: INTEGER): BOOLEAN =
  VAR op := MSIR.InsnOp (u.insn);
  BEGIN
    IF op IN PureOps THEN
      RETURN Used (q, MSIR.InsnResult (u.insn), u.block, depth);
    ELSIF op IN CallOps OR MSIRRuntime.IsCheck (op) THEN
      RETURN TRUE;
    END;
    CASE op OF
    | Op.Store, Op.GcStore =>
        RETURN u.k # 0 OR StoreUsed (q, u, MSIR.InsnOperand (u.insn, 1), depth);
    | Op.CondBr, Op.Case, Op.Typecase =>
        RETURN u.k = 0;   (* the others are arguments to blocks *)
    | Op.Ret, Op.RetThroughEnvelope, Op.Raise, Op.GcLoad, Op.GcDirty,
      Op.OpenArrayNew, Op.AtomicLoad, Op.AtomicStore, Op.AtomicRMW,
      Op.AtomicCmpXchg =>
        RETURN TRUE;
    ELSE
        RETURN FALSE;
    END;
  END UsedBy;

(* Is what u stores at addr used?  In memory outside the frame it is; in a
   variable, if the variable is read before it is stored again. *)
PROCEDURE StoreUsed (VAR q: Proc;  READONLY u: Use;  addr: MSIR.Value;
                     depth: INTEGER): BOOLEAN =
  VAR root := Root (addr);  f: Info;
  BEGIN
    IF root = NIL OR MSIR.InsnOp (root) # Op.Alloca THEN RETURN TRUE END;
    f := InfoOf (q, MSIR.InsnResult (root));
    IF IsSlot (f) THEN
      RETURN LiveAfter (q, f, u.block, After (f, u), depth);
    END;
    (* A record, an array or a variable whose address is taken: used if
       that is passed to a call from here. *)
    FOR k := 0 TO f.n - 1 DO
      WITH w = f.uses[k] DO
        IF w.block = u.block AND w.at > u.at
           AND MSIR.InsnOp (w.insn) IN CallOps THEN
          RETURN TRUE;
        END;
      END;
    END;
    RETURN FALSE;
  END StoreUsed;

(* The instruction that made the variable or reference addr points into, or
   NIL (a parameter, a global). *)
PROCEDURE Root (addr: MSIR.Value): MSIR.Insn =
  VAR i := MSIR.ValueDefInsn (addr);
  BEGIN
    WHILE i # NIL
      AND MSIR.InsnOp (i) IN AddrOps + SET OF Op {Op.PtrAddDyn, Op.Convert} DO
      i := MSIR.ValueDefInsn (MSIR.InsnOperand (i, 0));
    END;
    RETURN i;
  END Root;

(* Is the variable only loaded and stored whole? *)
PROCEDURE IsSlot (f: Info): BOOLEAN =
  VAR ok: BOOLEAN;
  BEGIN
    IF f.slot = Tri.Unknown THEN
      f.slot := Tri.Yes;
      FOR u := 0 TO f.n - 1 DO
        WITH w = f.uses[u] DO
          CASE MSIR.InsnOp (w.insn) OF
          | Op.Load, Op.GcLoad   => ok := TRUE;
          | Op.Store, Op.GcStore => ok := w.k = 1;
          ELSE                      ok := FALSE;
          END;
          IF NOT ok THEN f.slot := Tri.No;  EXIT END;
        END;
      END;
    END;
    RETURN f.slot = Tri.Yes;
  END IsSlot;

(* The index in f.uses of the first use after u. *)
PROCEDURE After (f: Info;  READONLY u: Use): INTEGER =
  VAR lo := 0;  hi := f.n;  mid: INTEGER;
  BEGIN
    WHILE lo < hi DO
      mid := (lo + hi) DIV 2;
      WITH w = f.uses[mid] DO
        IF w.block < u.block OR w.block = u.block AND w.at <= u.at
          THEN lo := mid + 1;
          ELSE hi := mid;
        END;
      END;
    END;
    RETURN lo;
  END After;

(* Is the variable's value used, from its use number `from' in block bx on? *)
PROCEDURE LiveAfter (VAR q: Proc;  f: Info;  bx, from, depth: INTEGER)
  : BOOLEAN =
  VAR k := from;
  BEGIN
    IF depth > MaxDepth THEN RETURN FALSE END;
    WHILE k < f.n AND f.uses[k].block = bx DO
      WITH w = f.uses[k], op = MSIR.InsnOp (w.insn) DO
        IF op = Op.Store OR op = Op.GcStore THEN RETURN FALSE END;
        IF op = Op.GcLoad
           OR Used (q, MSIR.InsnResult (w.insn), bx, depth + 1) THEN
          RETURN TRUE;
        END;
      END;
      INC (k);
    END;
    RETURN LiveOut (q, f, bx, depth + 1);
  END LiveAfter;

PROCEDURE LiveOut (VAR q: Proc;  f: Info;  bx, depth: INTEGER): BOOLEAN =
  VAR b := MSIR.ProcBlock (q.p, bx);  n := MSIR.BlockInsnCount (b);
      i: MSIR.Insn;
  BEGIN
    IF n = 0 THEN RETURN FALSE END;
    i := MSIR.BlockInsn (b, n - 1);
    CASE MSIR.InsnOp (i) OF
    | Op.Br =>
        RETURN LiveIn (q, f, MSIR.InsnBrTarget (i, 0), depth);
    | Op.CondBr =>
        RETURN LiveIn (q, f, MSIR.InsnBrTarget (i, 0), depth)
           AND LiveIn (q, f, MSIR.InsnBrTarget (i, 1), depth);
    | Op.Case =>
        FOR k := 0 TO MSIR.InsnCaseLabelCount (i) - 1 DO
          IF NOT LiveIn (q, f, MSIR.InsnCaseLabel (i, k).block, depth) THEN
            RETURN FALSE;
          END;
        END;
        RETURN LiveIn (q, f, MSIR.InsnCaseDefault (i), depth);
    | Op.Typecase =>
        FOR k := 0 TO MSIR.InsnTypecaseClauseCount (i) - 1 DO
          IF NOT LiveIn (q, f, MSIR.InsnTypecaseClause (i, k).block, depth) THEN
            RETURN FALSE;
          END;
        END;
        RETURN TRUE;
    ELSE
        (* a return, a fault, a raise; FINALLY code, not followed *)
        RETURN FALSE;
    END;
  END LiveOut;

PROCEDURE LiveIn (VAR q: Proc;  f: Info;  b: MSIR.Block;  depth: INTEGER)
  : BOOLEAN =
  VAR bx: INTEGER;  n := MSIR.ProcBlockCount (q.p);
  BEGIN
    IF depth > MaxDepth OR NOT q.blocks.get (MSIR.BlockLabel (b), bx) THEN
      RETURN FALSE;
    END;
    IF f.first = NIL THEN
      f.first  := NEW (REF ARRAY OF INTEGER, n);
      f.liveIn := NEW (REF ARRAY OF Tri, n);
      FOR k := 0 TO n - 1 DO f.first[k] := f.n;  f.liveIn[k] := Tri.Unknown END;
      FOR k := f.n - 1 TO 0 BY -1 DO f.first[f.uses[k].block] := k END;
    END;
    IF f.liveIn[bx] = Tri.Unknown THEN
      f.liveIn[bx] := Tri.No;
      IF LiveAfter (q, f, bx, f.first[bx], depth) THEN
        f.liveIn[bx] := Tri.Yes;
      END;
    END;
    RETURN f.liveIn[bx] = Tri.Yes;
  END LiveIn;

BEGIN
END MSIRNil.

MODULE MSIRRuntime;

IMPORT MSIR, Fmt, Target, TInt, Word, M3RT, IntSeq;
FROM MSIR IMPORT Op;

CONST
  LtPred = ARRAY BOOLEAN OF MSIR.CmpPred {MSIR.CmpPred.Slt, MSIR.CmpPred.Ult};
  GtPred = ARRAY BOOLEAN OF MSIR.CmpPred {MSIR.CmpPred.Sgt, MSIR.CmpPred.Ugt};

VAR
  seq := 0;                  (* for unique block labels *)
  slot: MSIR.Value := NIL;   (* the current proc's type-test answer *)

CONST NoArgs = ARRAY OF MSIR.Value {};

PROCEDURE IsCheck (op: Op): BOOLEAN =
  BEGIN
    RETURN op IN SET OF Op {Op.NilCheck, Op.RangeCheck, Op.SubscriptCheck,
                            Op.Fault, Op.ShapeCheck, Op.Narrow,
                            Op.IAddOvf, Op.ISubOvf, Op.IMulOvf};
  END IsCheck;

PROCEDURE Expands (i: MSIR.Insn): BOOLEAN =
  VAR op := MSIR.InsnOp (i);
  BEGIN
    RETURN IsCheck (op) OR MSIR.InsnHasReadBarrier (i)
        OR op IN SET OF Op {Op.Istype, Op.New, Op.OpenArrayNew, Op.Raise,
                            Op.Method, Op.CovCount, Op.CovRegister};
  END Expands;

CONST AllocHook = ARRAY MSIR.AllocKind OF MSIR.RtHook {
  MSIR.RtHook.NewTracedRef, MSIR.RtHook.NewUntracedRef,
  MSIR.RtHook.NewTracedObj, MSIR.RtHook.NewUntracedObj,
  MSIR.RtHook.NewTracedArray, MSIR.RtHook.NewUntracedArray };

(* The operand count of an atomic op that names a traced container. *)
CONST AtomicBarrieredOps = ARRAY [Op.AtomicLoad .. Op.AtomicCmpXchg] OF INTEGER {
  -1 (* AtomicLoad *), 3 (* AtomicStore *), 3 (* AtomicRMW *),
  4 (* AtomicCmpXchg *) };

PROCEDURE Hooks (m: MSIR.Module): SET OF MSIR.RtHook =
  VAR
    s := SET OF MSIR.RtHook {};
    p: MSIR.Proc;  b: MSIR.Block;  i: MSIR.Insn;  op: Op;
  BEGIN
    FOR pi := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      p := MSIR.ModuleProc (m, pi);
      (* MSIRToM3CG lowers unreachable code, a re-raise and the end of a
         FINALLY that cannot return to M3CG's abort, and the integrated
         back end's abort calls RTHooks.ReportFault (B60). *)
      IF MSIR.ProcScopeCount (p) > 1 THEN
        s := s + SET OF MSIR.RtHook {MSIR.RtHook.ReportFault};
      END;
      (* MSIRToC's ex_seh RAISES check ends in an unreachable fault *)
      IF Target.Has_SEH AND MSIR.ProcChecksRaises (p) THEN
        s := s + SET OF MSIR.RtHook {MSIR.RtHook.ReportFault};
      END;
      FOR k := 0 TO MSIR.ProcBlockCount (p) - 1 DO
        b := MSIR.ProcBlock (p, k);
        FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          i := MSIR.BlockInsn (b, j);
          op := MSIR.InsnOp (i);
          IF IsCheck (op) OR op IN SET OF Op {Op.Unreachable, Op.Raise} THEN
            (* a raise expands to RaiseEx and unreachable (Raise); a kept
               check faults through ReportFault too *)
            s := s + SET OF MSIR.RtHook {MSIR.RtHook.ReportFault};
          END;
          s := s + ExpandHooks (i);
          (* the ops the lowerings expand themselves *)
          CASE op OF
          | Op.GcDirty =>
              s := s + SET OF MSIR.RtHook {MSIR.RtHook.CheckStoreTraced};
          | Op.GcStore =>
              IF MSIR.InsnOperandCount (i) = 3 THEN  (* barriered *)
                s := s + SET OF MSIR.RtHook {MSIR.RtHook.CheckStoreTraced};
              END;
          | Op.GcLoadBlock =>
              s := s + SET OF MSIR.RtHook {MSIR.RtHook.CheckLoadTracedBlock};
          | Op.AtomicLoad, Op.AtomicStore, Op.AtomicRMW, Op.AtomicCmpXchg =>
              (* a store into a traced container (its last operand) gets
                 the write barrier *)
              IF MSIR.InsnOperandCount (i) = AtomicBarrieredOps[op] THEN
                s := s + SET OF MSIR.RtHook {MSIR.RtHook.CheckStoreTraced};
              END;
          | Op.Typecase =>
              s := s + SET OF MSIR.RtHook {MSIR.RtHook.ScanTypecase};
          ELSE
          END;
        END;
      END;
      (* The EH lowerings (MSIREH, MSIRToM3CG) re-raise through
         ResumeRaiseEx only in a procedure that may re-raise; ex_frame
         targets need the frame hooks for any EH scope or RAISES check;
         ex_stack targets check a RAISES clause in a landing pad around the
         body, with CheckRaises, and resume the exception it lets through.
         ex_seh (Target.Has_SEH) needs neither: MSIRToC's filters and the
         RAISES check are m3core's RTExSeh, not RTHooks. *)
      IF MSIR.ProcMayReraise (p) THEN
        s := s + SET OF MSIR.RtHook {MSIR.RtHook.ResumeRaiseEx};
      END;
      IF MSIR.ProcChecksRaises (p) AND Target.Has_stack_walker THEN
        s := s + SET OF MSIR.RtHook {MSIR.RtHook.CheckRaises,
                                     MSIR.RtHook.ResumeRaiseEx};
      END;
      IF (MSIR.ProcScopeCount (p) > 1 OR MSIR.ProcChecksRaises (p))
         AND NOT Target.Has_stack_walker AND NOT Target.Has_SEH THEN
        s := s + SET OF MSIR.RtHook {MSIR.RtHook.PushEFrame,
                                     MSIR.RtHook.PopEFrame};
      END;
    END;
    IF MSIR.ModuleTextLitCount (m) > 0 THEN
      s := s + SET OF MSIR.RtHook {MSIR.RtHook.TextLitInfo ..
                                   MSIR.RtHook.TextLitGetWideChars};
    END;
    RETURN s;
  END Hooks;

PROCEDURE ExpandHooks (i: MSIR.Insn;  keep: Keep := NIL): SET OF MSIR.RtHook =
  VAR op := MSIR.InsnOp (i);  s := SET OF MSIR.RtHook {};
  BEGIN
    IF NOT Expands (i) OR IsCheck (op) AND keep # NIL AND keep (i) THEN
      RETURN s;
    END;
    IF IsCheck (op) THEN
      (* its fault block (CallHook) *)
      s := s + SET OF MSIR.RtHook {MSIR.RtHook.ReportFault};
    END;
    IF op IN SET OF Op {Op.Istype, Op.Narrow}
       AND MSIR.InsnTypeTest (i) = MSIR.TypeTest.Subtype THEN
      s := s + SET OF MSIR.RtHook {MSIR.RtHook.CheckIsType};
    ELSIF op IN SET OF Op {Op.New, Op.OpenArrayNew} THEN
      s := s + SET OF MSIR.RtHook {AllocHook [MSIR.InsnAllocKind (i)]};
    ELSIF MSIR.InsnHasReadBarrier (i) THEN
      s := s + SET OF MSIR.RtHook {MSIR.RtHook.CheckLoadTracedRef};
    ELSIF op = Op.CovRegister THEN
      s := s + SET OF MSIR.RtHook {MSIR.RtHook.RegisterCoverage};
    ELSIF op = Op.Raise THEN
      s := s + SET OF MSIR.RtHook {MSIR.RtHook.RaiseEx};
      IF MSIR.InsnOperandCount (i) = 1
         AND MSIR.ExcDescArgByRef (MSIR.InsnExcDesc (i)) THEN
        s := s + SET OF MSIR.RtHook {MSIR.RtHook.NewTracedRef};
      END;
    END;
    RETURN s;
  END ExpandHooks;

CONST HookName = ARRAY MSIR.RtHook OF TEXT {
  "ReportFault", "CheckIsType", "RaiseEx",
  "NewTracedRef", "NewUntracedRef", "NewTracedObj", "NewUntracedObj",
  "NewTracedArray", "NewUntracedArray",
  "CheckLoadTracedRef", "CheckStoreTraced", "CheckLoadTracedBlock",
  "ScanTypecase", "ResumeRaiseEx", "PushEFrame", "PopEFrame", "CheckRaises",
  "TextLitInfo", "TextLitGetChar", "TextLitGetWideChar",
  "TextLitGetChars", "TextLitGetWideChars", "RegisterCoverage" };

PROCEDURE HookNameOf (h: MSIR.RtHook): TEXT =
  BEGIN
    RETURN HookName[h];
  END HookNameOf;

PROCEDURE Unbound (m: MSIR.Module): TEXT =
  VAR need := Hooks (m);
  BEGIN
    FOR h := FIRST (MSIR.RtHook) TO LAST (MSIR.RtHook) DO
      IF h IN need AND MSIR.ModuleRtHook (m, h) = NIL THEN
        RETURN "RTHooks." & HookName[h];
      END;
    END;
    RETURN NIL;
  END Unbound;

PROCEDURE Hook (m: MSIR.Module;  h: MSIR.RtHook): MSIR.Proc =
  VAR p := MSIR.ModuleRtHook (m, h);
  BEGIN
    <* ASSERT p # NIL *>  (* the front end binds Hooks (m) *)
    RETURN p;
  END Hook;

(* The procedure that method i looks up, in block b: the suite pointer is
   the object's first word; the slot is at the op's offset, plus the
   holder's OTC_methodOffset if it has one (QualifyExpr's code before). *)
PROCEDURE Method (b: MSIR.Block;  i: MSIR.Insn): MSIR.Value =
  VAR
    ptrT  := MSIR.TPtr (MSIR.TVoid ());
    intT  := MSIR.TI (Target.Integer.size);
    off   := MSIR.InsnMethodOffset (i);
    suite := MSIR.BuildLoad (b, "", ptrT,
               MSIR.BuildConvert (b, "", MSIR.InsnOperand (i, 0),
                                  MSIR.TPtr (ptrT)));
    slot  : MSIR.Value;
  BEGIN
    IF MSIR.InsnOperandCount (i) = 2 THEN
      VAR cell := MSIR.InsnOperand (i, 1);
          base := MSIR.BuildLoad (b, "", intT,
                    MSIR.BuildPtrAdd (b, "", cell,
                                      M3RT.OTC_methodOffset DIV Target.Byte));
      BEGIN
        slot := MSIR.BuildPtrAddDyn (b, "", suite,
                  MSIR.BuildIAdd (b, "", base, MSIR.ConstInt (intT, off)));
      END;
    ELSIF off = 0 THEN
      slot := suite;
    ELSE
      slot := MSIR.BuildPtrAdd (b, "", suite, off);
    END;
    RETURN MSIR.BuildLoad (b, "", ptrT, slot);
  END Method;

(* Raise as i in block b, which it ends: RTHooks.RaiseEx (exc, arg,
   module, line), with arg the runtime's argument word.  As the C backend:
   a by-reference argument (an aggregate, or wider than an address,
   wide sets included) is copied to a new heap box (Exceptionz's raiser
   procedure); any other is converted to an address. *)
PROCEDURE Raise (m: MSIR.Module;  b: MSIR.Block;  i: MSIR.Insn) =
  VAR
    exc  := MSIR.InsnExcDesc (i);
    ptrT := MSIR.TPtr (MSIR.TVoid ());
    intT := MSIR.TI (Target.Integer.size);
    arg  : MSIR.Value;
  BEGIN
    IF MSIR.InsnOperandCount (i) = 0 THEN
      arg := MSIR.ConstNil (ptrT);
    ELSIF MSIR.ExcDescArgByRef (exc) THEN
      VAR
        t    := MSIR.ExcDescArgType (exc);
        val  := MSIR.BuildLoad (b, "", t, MSIR.InsnOperand (i, 0));
        cell := MSIR.ExcDescBoxCell (exc);
        box  : MSIR.Value;
      BEGIN
        (* another unit's typecell: through the module's link to it, here *)
        IF MSIR.ExcDescBoxLinked (exc) THEN
          cell := MSIR.BuildLoad (b, "", ptrT, cell);
        END;
        box := MSIR.BuildCall (b, "", Hook (m, MSIR.RtHook.NewTracedRef),
                               ARRAY OF MSIR.Value {cell});
        box := MSIR.BuildConvert (b, "", box, ptrT);
        MSIR.BuildStore (b, val, box);
        arg := box;
      END;
    ELSE
      <* ASSERT MSIR.Kind (MSIR.ValueType (MSIR.InsnOperand (i, 0)))
                # MSIR.TypeKind.IWide *>  (* wider than an address: by reference *)
      arg := MSIR.BuildConvert (b, "", MSIR.InsnOperand (i, 0), ptrT);
    END;
    EVAL MSIR.BuildCall (b, "", Hook (m, MSIR.RtHook.RaiseEx),
           ARRAY OF MSIR.Value {
             MSIR.ExcDescValue (exc), arg,
             MSIR.StructFieldRef (MSIR.ModuleInfoName (m), 0, ptrT),
             MSIR.ConstInt (intT, MSIR.InsnSrcLine (i))});
    MSIR.BuildUnreachable (b);
  END Raise;

(* Allocate as i (new or openarray.new) in block b: the allocator's
   result, as i's type. *)
PROCEDURE Allocate (m: MSIR.Module;  b: MSIR.Block;
                    i: MSIR.Insn): MSIR.Value =
  VAR
    cell := MSIR.InsnOperand (i, 0);
    hook := Hook (m, AllocHook [MSIR.InsnAllocKind (i)]);
    raw: MSIR.Value;
  BEGIN
    IF MSIR.InsnOp (i) = Op.New THEN
      raw := MSIR.BuildCall (b, "", hook, ARRAY OF MSIR.Value {cell});
    ELSE
      (* the open-array shape the allocator takes: elt_ptr, then the
         number of dimensions, then the sizes, at M3RT.OA_elt_ptr and on *)
      VAR
        ndims  := MSIR.InsnOperandCount (i) - 1;
        ptrT   := MSIR.TPtr (MSIR.TVoid ());
        intT   := MSIR.TI (Target.Integer.size);
        ipB    := Target.Integer.size DIV Target.Byte;
        shapeB := M3RT.OA_sizes DIV Target.Byte;
        flds   := NEW (REF ARRAY OF MSIR.Field, ndims + 2);
        shape  : MSIR.Value;
      BEGIN
        flds[0] := MSIR.Field {name := "", type := ptrT};
        flds[1] := MSIR.Field {name := "", type := intT};
        FOR k := 0 TO ndims - 1 DO
          flds[2 + k] := MSIR.Field {name := "", type := intT};
        END;
        (* BuildAlloca places every alloca at the head of the entry *)
        shape := MSIR.BuildAlloca (b, "", MSIR.TStruct ("__oa_shape", flds^));
        MSIR.BuildStore (b, MSIR.BuildPtrAdd (b, "", shape, shapeB + ipB),
                         MSIR.BuildPtrAdd (b, "", shape, 0));
        MSIR.BuildStore (b, MSIR.ConstInt (intT, ndims),
                         MSIR.BuildPtrAdd (b, "", shape, shapeB));
        FOR k := 1 TO ndims DO
          MSIR.BuildStore (b, MSIR.BuildConvert (b, "", MSIR.InsnOperand (i, k), intT),
                           MSIR.BuildPtrAdd (b, "", shape, shapeB + ipB * k));
        END;
        raw := MSIR.BuildCall (b, "", hook, ARRAY OF MSIR.Value {cell, shape});
      END;
    END;
    RETURN MSIR.BuildConvert (b, "", raw, MSIR.ValueType (MSIR.InsnResult (i)));
  END Allocate;

PROCEDURE HasCheck (b: MSIR.Block): BOOLEAN =
  BEGIN
    FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
      IF Expands (MSIR.BlockInsn (b, j)) THEN RETURN TRUE END;
    END;
    RETURN FALSE;
  END HasCheck;

PROCEDURE NewBlk (p: MSIR.Proc;  like: MSIR.Block;  tag: TEXT;
                  cold := FALSE): MSIR.Block =
  VAR b := MSIR.NewBlock ("chk." & tag & "." & Fmt.Int (seq),
                          ARRAY OF MSIR.BlockParam {});
  BEGIN
    INC (seq);
    MSIR.ProcAddBlock (p, b);
    IF cold THEN
      follow.addhi (Cold);
    ELSE
      (* after the last block of the code being written, so that most
         branches fall through *)
      follow.addhi (follow.get (at));
      follow.put (at, follow.size () - 1);
      at := follow.size () - 1;
    END;
    MSIR.BlockSetScope (b, MSIR.BlockScope (like));
    RETURN b;
  END NewBlk;

(* Is bound c the extreme (lowest if lo, else highest) of the w-bit
   integers, so that comparing against it can never fail?  A non-constant
   bound, or one represented otherwise, just costs a compare. *)
PROCEDURE Extreme (c: MSIR.Value;  lo, unsigned: BOOLEAN;  w: INTEGER): BOOLEAN =
  BEGIN
    RETURN MSIR.GetValueKind (c) = MSIR.ValueKind.ConstInt
       AND 1 <= w AND w <= 64
       AND TInt.EQ (MSIR.GetTIntVal (c), MSIR.IntExtreme (w, lo, unsigned));
  END Extreme;

(* Is the reference v of the type tested by i (istype or narrow)?  Built
   from block cur, which may end; cur is then where the answer is known.
   The code the front end's CG walk emitted for NARROW. *)
PROCEDURE TypeTest (m: MSIR.Module;  p: MSIR.Proc;  like: MSIR.Block;
                    VAR cur: MSIR.Block;  i: MSIR.Insn): MSIR.Value =
  VAR
    v    := MSIR.InsnOperand (i, 0);
    intT := MSIR.TI (Target.Integer.size);
    i1   := MSIR.TI1 ();
    cell, tc, word, hdr, rtc, raw: MSIR.Value;
    yes, no, join, notNil, tagged, untagged, other: MSIR.Block;
  BEGIN
    IF MSIR.InsnTypeTest (i) = MSIR.TypeTest.Null THEN
      RETURN MSIR.BuildICmp (cur, "", MSIR.CmpPred.Eq, v,
                             MSIR.ConstNil (MSIR.ValueType (v)));
    END;
    cell := MSIR.InsnOperand (i, 1);
    notNil   := NewBlk (p, like, "tt.notnil");
    tagged   := NewBlk (p, like, "tt.tagged");
    untagged := NewBlk (p, like, "tt.untagged");
    IF MSIR.InsnTypeTest (i) = MSIR.TypeTest.Subtype THEN
      other := NewBlk (p, like, "tt.subtype");
    END;
    no   := NewBlk (p, like, "tt.no");
    yes  := NewBlk (p, like, "tt.yes");
    join := NewBlk (p, like, "tt.join");
    tc := MSIR.BuildLoad (cur, "", intT, cell);  (* TC_typecode, at 0 *)

    (* NIL is of every reference type *)
    MSIR.BuildCondBr (cur, MSIR.BuildICmp (cur, "", MSIR.CmpPred.Eq, v,
                                           MSIR.ConstNil (MSIR.ValueType (v))),
                      yes, NoArgs, notNil, NoArgs);

    (* a tagged reference (low bit set) has REFANY's typecode *)
    word := MSIR.BuildConvert (notNil, "", v, intT);
    MSIR.BuildCondBr (notNil,
      MSIR.BuildICmp (notNil, "", MSIR.CmpPred.Ne,
                      MSIR.BuildIAnd (notNil, "", word, MSIR.ConstInt (intT, 1)),
                      MSIR.ConstInt (intT, 0)),
      tagged, NoArgs, untagged, NoArgs);
    MSIR.BuildCondBr (tagged,
      MSIR.BuildICmp (tagged, "", MSIR.CmpPred.Eq,
                      MSIR.ConstInt (intT, M3RT.REFANY_typecode), tc),
      yes, NoArgs, no, NoArgs);

    (* the typecode in the header, one word before the referent, at
       M3RT.RH_shift in that word (D24) *)
    hdr := MSIR.BuildLoad (untagged, "", intT,
             MSIR.BuildPtrAdd (untagged, "", v,
                               -(Target.Address.size DIV Target.Byte)));
    rtc := MSIR.BuildIAnd (untagged, "",
             MSIR.BuildILShr (untagged, "", hdr,
                              MSIR.ConstInt (intT,
                                M3RT.RH_shift (M3RT.RH_typecode_offset,
                                               M3RT.RH_typecode_size))),
             MSIR.ConstInt (intT, Word.LeftShift (1, M3RT.RH_typecode_size) - 1));
    IF MSIR.InsnTypeTest (i) # MSIR.TypeTest.Subtype THEN other := no END;
    MSIR.BuildCondBr (untagged,
      MSIR.BuildICmp (untagged, "", MSIR.CmpPred.Eq, rtc, tc),
      yes, NoArgs, other, NoArgs);

    (* an object or opaque type: the runtime decides *)
    IF other # no THEN
      raw := MSIR.BuildCall (other, "", Hook (m, MSIR.RtHook.CheckIsType),
                             ARRAY OF MSIR.Value {v, cell});
      MSIR.BuildCondBr (other,
        MSIR.BuildICmp (other, "", MSIR.CmpPred.Ne, raw,
                        MSIR.ConstInt (MSIR.ValueType (raw), 0)),
        yes, NoArgs, no, NoArgs);
    END;

    (* the answer goes through the proc's slot: the lowerings do not take
       block arguments *)
    MSIR.BuildStore (yes, MSIR.ConstInt (i1, 1), slot);
    MSIR.BuildBr (yes, join, NoArgs);
    MSIR.BuildStore (no, MSIR.ConstInt (i1, 0), slot);
    MSIR.BuildBr (no, join, NoArgs);
    cur := join;
    RETURN MSIR.BuildLoad (join, "", i1, slot);
  END TypeTest;

(* The read barrier on the traced reference r, just read: if the object it
   refers to may hold references to pages that the collector is still to
   move or clean (its header's gray bit), RTHooks.CheckLoadTracedRef cleans
   it.  Not for NIL, nor a tagged reference (low bit set), which have no
   header.  Built from block cur; cur is then where r can be used.

   The header is loaded with acquire: a thread that finds the gray bit clear
   must go on to see the object as the thread that cleaned it left it
   (RTCollector.StoreHeader).

   The usual reference is to an object that is not gray: each test says so,
   and the call is out of line where the back end can put it there. *)
PROCEDURE ReadBarrier (m: MSIR.Module;  p: MSIR.Proc;  like: MSIR.Block;
                       VAR cur: MSIR.Block;  r: MSIR.Value) =
  VAR
    intT   := MSIR.TI (Target.Integer.size);
    zero   := MSIR.ConstInt (intT, 0);
    notNil := NewBlk (p, like, "gc.ref");
    header := NewBlk (p, like, "gc.header");
    gray   := NewBlk (p, like, "gc.gray");
    done   := NewBlk (p, like, "gc.done");
    word, hdr: MSIR.Value;
  BEGIN
    MSIR.BuildCondBr (cur, MSIR.BuildICmp (cur, "", MSIR.CmpPred.Eq, r,
                                           MSIR.ConstNil (MSIR.ValueType (r))),
                      done, NoArgs, notNil, NoArgs, MSIR.Usual.False);
    word := MSIR.BuildConvert (notNil, "", r, intT);
    MSIR.BuildCondBr (notNil,
      MSIR.BuildICmp (notNil, "", MSIR.CmpPred.Ne,
                      MSIR.BuildIAnd (notNil, "", word, MSIR.ConstInt (intT, 1)),
                      zero),
      done, NoArgs, header, NoArgs, MSIR.Usual.False);
    hdr := MSIR.BuildAtomicLoad (header, "", intT,
             MSIR.BuildPtrAdd (header, "", r, -Target.Address.bytes),
             MSIR.MemOrder.Acquire);
    MSIR.BuildCondBr (header,
      MSIR.BuildICmp (header, "", MSIR.CmpPred.Ne,
                      MSIR.BuildIAnd (header, "", hdr,
                        MSIR.ConstInt (intT,
                          Word.LeftShift (1, M3RT.RH_shift (M3RT.RH_gray_offset,
                                                            M3RT.RH_gray_size)))),
                      zero),
      gray, NoArgs, done, NoArgs, MSIR.Usual.False);
    EVAL MSIR.BuildCall (gray, "", Hook (m, MSIR.RtHook.CheckLoadTracedRef),
                         ARRAY OF MSIR.Value {r});
    MSIR.BuildBr (gray, done, NoArgs);
    cur := done;
  END ReadBarrier;

(* The condition under which check i fails, built from block cur (which
   a narrow's type test moves on). *)
PROCEDURE FailCond (m: MSIR.Module;  p: MSIR.Proc;  like: MSIR.Block;
                    VAR cur: MSIR.Block;  i: MSIR.Insn): MSIR.Value =
  VAR v := MSIR.InsnOperand (i, 0);  b := cur;
  BEGIN
    CASE MSIR.InsnOp (i) OF
    | Op.Narrow =>
        VAR is := TypeTest (m, p, like, cur, i);
        BEGIN
          RETURN MSIR.BuildICmp (cur, "", MSIR.CmpPred.Eq, is,
                                 MSIR.ConstInt (MSIR.TI1 (), 0));
        END;
    | Op.NilCheck =>
        RETURN MSIR.BuildICmp (b, "", MSIR.CmpPred.Eq, v,
                               MSIR.ConstNil (MSIR.ValueType (v)));
    | Op.ShapeCheck =>
        RETURN MSIR.BuildICmp (b, "", MSIR.CmpPred.Ne, v,
                               MSIR.InsnOperand (i, 1));
    | Op.SubscriptCheck =>
        RETURN MSIR.BuildICmp (b, "", MSIR.CmpPred.Uge, v,
                               MSIR.InsnOperand (i, 1));
    | Op.IAddOvf, Op.ISubOvf, Op.IMulOvf =>
        RETURN MSIR.BuildOverflows (b, "", OvfFlagOp (MSIR.InsnOp (i)), v,
                                    MSIR.InsnOperand (i, 1));
    | Op.RangeCheck =>
        VAR
          lo := MSIR.InsnOperand (i, 1);
          hi := MSIR.InsnOperand (i, 2);
          u  := MSIR.InsnCheckUnsigned (i);
          w  := MSIR.BitWidth (MSIR.ValueType (v));
          below, above: MSIR.Value := NIL;
        BEGIN
          IF NOT Extreme (lo, TRUE, u, w) THEN
            below := MSIR.BuildICmp (b, "", LtPred[u], v, lo);
          END;
          IF NOT Extreme (hi, FALSE, u, w) THEN
            above := MSIR.BuildICmp (b, "", GtPred[u], v, hi);
          END;
          IF below = NIL AND above = NIL THEN
            RETURN MSIR.ConstInt (MSIR.TI1 (), 0);
          ELSIF below = NIL THEN RETURN above
          ELSIF above = NIL THEN RETURN below
          ELSE RETURN MSIR.BuildIOr (b, "", below, above)
          END;
        END;
    ELSE <* ASSERT FALSE *>
    END;
  END FailCond;

(* A checked arithmetic op's overflow flag, and its plain operation. *)
PROCEDURE OvfFlagOp (op: Op): Op =
  BEGIN
    CASE op OF
    | Op.IAddOvf => RETURN Op.IAddOverflows;
    | Op.ISubOvf => RETURN Op.ISubOverflows;
    | Op.IMulOvf => RETURN Op.IMulOverflows;
    ELSE <* ASSERT FALSE *>
    END;
  END OvfFlagOp;

PROCEDURE Plain (b: MSIR.Block;  i: MSIR.Insn): MSIR.Value =
  VAR x := MSIR.InsnOperand (i, 0);  y := MSIR.InsnOperand (i, 1);
  BEGIN
    CASE MSIR.InsnOp (i) OF
    | Op.IAddOvf => RETURN MSIR.BuildIAdd (b, "", x, y);
    | Op.ISubOvf => RETURN MSIR.BuildISub (b, "", x, y);
    | Op.IMulOvf => RETURN MSIR.BuildIMul (b, "", x, y);
    ELSE <* ASSERT FALSE *>
    END;
  END Plain;

(* In b, cov_count i: table[off] := table[off] + 1, an integer (D38). *)
PROCEDURE CovCount (b: MSIR.Block;  i: MSIR.Insn) =
  VAR
    intT := MSIR.TI (Target.Integer.size);
    p    := MSIR.BuildPtrAdd (b, "", MSIR.InsnOperand (i, 0),
                              MSIR.InsnCheckCode (i));
    n    := MSIR.BuildLoad (b, "", intT, p);
  BEGIN
    MSIR.BuildStore (b, MSIR.BuildIAdd (b, "", n, MSIR.ConstInt (intT, 1)), p);
  END CovCount;

(* In b, report check i's failure: RTHooks.ReportFault (module,
   line * 32 + code), which does not return. *)
PROCEDURE CallHook (m: MSIR.Module;  b: MSIR.Block;  i: MSIR.Insn) =
  VAR
    ptrT := MSIR.TPtr (MSIR.TVoid ());
    intT := MSIR.TI (Target.Integer.size);
  BEGIN
    EVAL MSIR.BuildCall (b, "", Hook (m, MSIR.RtHook.ReportFault),
           ARRAY OF MSIR.Value {
             MSIR.StructFieldRef (MSIR.ModuleInfoName (m), 0, ptrT),
             MSIR.ConstInt (intT, MSIR.InsnSrcLine (i) * 32
                                  + MSIR.InsnCheckCode (i))});
    MSIR.BuildUnreachable (b);
  END CallHook;

(* Does p test a type by its typecell (needing the answer slot)? *)
PROCEDURE NeedsSlot (p: MSIR.Proc): BOOLEAN =
  VAR b: MSIR.Block;  i: MSIR.Insn;
  BEGIN
    FOR k := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, k);
      FOR j := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, j);
        IF MSIR.InsnOp (i) IN SET OF Op {Op.Istype, Op.Narrow}
           AND MSIR.InsnTypeTest (i) # MSIR.TypeTest.Null THEN
          RETURN TRUE;
        END;
      END;
    END;
    RETURN FALSE;
  END NeedsSlot;

(* Where the blocks go.  follow[k] is the index of the block to go after
   block k (End: none), or Cold for one that goes after all the others (a
   check's fault).  A new block is added at the end of the procedure, and
   Reorder puts them all in their places when it is expanded. *)
CONST End = -1;  Cold = -2;
VAR
  follow: IntSeq.T := NIL;
  at: INTEGER := 0;  (* the block the next new one goes after *)

PROCEDURE Reorder (p: MSIR.Proc) =
  VAR n := follow.size ();  order := NEW (REF ARRAY OF INTEGER, n);
      j, k := 0;
  BEGIN
    WHILE k # End DO order[j] := k;  INC (j);  k := follow.get (k) END;
    FOR c := 0 TO n - 1 DO
      IF follow.get (c) = Cold THEN order[j] := c;  INC (j) END;
    END;
    <* ASSERT j = n *>
    MSIR.ProcOrderBlocks (p, order^);
  END Reorder;

PROCEDURE ExpandProc (m: MSIR.Module;  p: MSIR.Proc;  keep: Keep) =
  VAR
    k := 0;
    n := MSIR.ProcBlockCount (p);
  BEGIN
    IF n = 0 THEN RETURN END;
    follow := NEW (IntSeq.T).init (2 * n);
    FOR j := 1 TO n - 1 DO follow.addhi (j) END;
    follow.addhi (End);
    slot := NIL;
    IF NeedsSlot (p) THEN
      slot := MSIR.BuildAlloca (MSIR.ProcEntry (p), "", MSIR.TI1 ());
    END;
    (* New blocks are added at the end, and examined in turn. *)
    WHILE k < MSIR.ProcBlockCount (p) DO
      VAR b := MSIR.ProcBlock (p, k);
      BEGIN
        IF HasCheck (b) THEN
          VAR insns := MSIR.BlockTakeInsns (b);  cur := b;
          BEGIN
            at := k;
            FOR j := 0 TO LAST (insns^) DO
              VAR i := insns[j];
              BEGIN
                (* the code that replaces i is at i's line, so that the
                   debugger steps to it there: a NEW's allocator call, a
                   check's test and its fault *)
                MSIR.SetCurrentSrcLine (MSIR.InsnSrcLine (i));
                IF MSIR.InsnOp (i) = Op.Fault THEN
                  (* a terminator: the call and unreachable end the block *)
                  CallHook (m, cur, i);
                ELSIF MSIR.InsnOp (i) = Op.Raise THEN
                  Raise (m, cur, i);
                ELSIF MSIR.InsnOp (i) = Op.CovCount THEN
                  CovCount (cur, i);
                ELSIF MSIR.InsnOp (i) = Op.CovRegister THEN
                  EVAL MSIR.BuildCall (cur, "", Hook (m, MSIR.RtHook.RegisterCoverage),
                         ARRAY OF MSIR.Value {MSIR.InsnOperand (i, 0)});
                ELSIF MSIR.InsnOp (i) = Op.Istype THEN
                  (* the test's answer replaces i's result *)
                  MSIR.InsnMakeCopy (i, TypeTest (m, p, b, cur, i));
                  MSIR.BlockAppendInsn (cur, i);
                ELSIF MSIR.InsnOp (i) = Op.Method THEN
                  MSIR.InsnMakeCopy (i, Method (cur, i));
                  MSIR.BlockAppendInsn (cur, i);
                ELSIF MSIR.InsnOp (i) IN SET OF Op {Op.New, Op.OpenArrayNew} THEN
                  MSIR.InsnMakeCopy (i, Allocate (m, cur, i));
                  MSIR.BlockAppendInsn (cur, i);
                ELSIF MSIR.InsnHasReadBarrier (i) THEN
                  MSIR.InsnDropReadBarrier (i);
                  MSIR.BlockAppendInsn (cur, i);
                  ReadBarrier (m, p, b, cur, MSIR.InsnResult (i));
                ELSIF IsCheck (MSIR.InsnOp (i))
                      AND (keep = NIL OR NOT keep (i)) THEN
                  VAR fail  := FailCond (m, p, b, cur, i);
                      fault := NewBlk (p, b, "fault", cold := TRUE);
                      cont  := NewBlk (p, b, "cont");
                  BEGIN
                    MSIR.BuildCondBr (cur, fail,
                                      fault, ARRAY OF MSIR.Value {},
                                      cont,  ARRAY OF MSIR.Value {});
                    CallHook (m, fault, i);
                    cur := cont;
                    IF MSIR.InsnOp (i) IN SET OF Op {Op.IAddOvf, Op.ISubOvf,
                                                     Op.IMulOvf} THEN
                      (* past the check: the plain operation's result *)
                      MSIR.InsnMakeCopy (i, Plain (cur, i));
                      MSIR.BlockAppendInsn (cur, i);
                    ELSIF MSIR.InsnOp (i) = Op.Narrow THEN
                      (* the narrowed value: v, at the result's type *)
                      MSIR.InsnMakeCopy (i,
                        MSIR.BuildConvert (cur, "", MSIR.InsnOperand (i, 0),
                                           MSIR.ValueType (MSIR.InsnResult (i))));
                      MSIR.BlockAppendInsn (cur, i);
                    END;
                  END;
                ELSE
                  MSIR.BlockAppendInsn (cur, i);
                END;
              END;
            END;
          END;
        END;
        INC (k);
      END;
    END;
    MSIR.SetCurrentSrcLine (0);
    IF follow.size () > n THEN Reorder (p) END;
    follow := NIL;
  END ExpandProc;

PROCEDURE Expand (m: MSIR.Module;  keep: Keep := NIL) =
  BEGIN
    (* the check blocks' labels numbered per unit, so that a unit's output
       does not depend on the units the same cm3 compiled before it (as
       master's #1631 for C); unique within the unit, which one Expand
       expands whole *)
    seq := 0;
    FOR i := 0 TO MSIR.ModuleProcCount (m) - 1 DO
      ExpandProc (m, MSIR.ModuleProc (m, i), keep);
    END;
  END Expand;

BEGIN
END MSIRRuntime.

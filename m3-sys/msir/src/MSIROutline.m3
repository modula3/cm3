(* Copyright (C) 2026 The Modula-3 contributors.  See COPYRIGHT. *)

MODULE MSIROutline;

IMPORT MSIR, MSIRLayout, MSIREHPlan, Target, Fmt, Text, RefSeq, TextRefTbl;
FROM MSIR IMPORT Op;

VAR serial := 0;                (* names the blocks Finally makes *)

TYPE
  (* A way out of the FINALLY code, and the code q returns for it. *)
  Exit = REF RECORD
    code    : INTEGER;
    kind    : ExitKind;
    target  : MSIR.Block := NIL;            (* Unwind *)
    types   : REF ARRAY OF MSIR.T := NIL;   (* the values it carries *)
    slots   : REF ARRAY OF MSIR.Value;      (* in p: their slots *)
    first   := 0;                           (* q's parameter for slots[0] *)
  END;
  ExitKind = {End, Return, Unwind};

(* Is b in the FINALLY code, the blocks of fc and of the scopes in it? *)
PROCEDURE In (fc: MSIR.Scope;  b: MSIR.Block): BOOLEAN =
  BEGIN
    RETURN MSIR.ScopeIsAncestor (fc, MSIR.BlockScope (b));
  END In;

(* A value of p's own: a parameter, a block parameter or an instruction's
   result, as against a constant or a global (a descriptor's or constant
   array's address is an InsnResult made by no instruction). *)
PROCEDURE Local (v: MSIR.Value): BOOLEAN =
  BEGIN
    IF v = NIL THEN RETURN FALSE END;
    CASE MSIR.GetValueKind (v) OF
    | MSIR.ValueKind.Param, MSIR.ValueKind.BlockParam => RETURN TRUE;
    | MSIR.ValueKind.InsnResult => RETURN MSIR.ValueDefInsn (v) # NIL;
    ELSE RETURN FALSE;
    END;
  END Local;

(* The blocks an instruction branches to (a terminator's successors). *)
PROCEDURE Targets (i: MSIR.Insn): RefSeq.T =
  VAR r := NEW (RefSeq.T).init ();
  BEGIN
    CASE MSIR.InsnOp (i) OF
    | Op.Br, Op.UnwindTo => r.addhi (MSIR.InsnBrTarget (i, 0));
    | Op.CondBr =>
        r.addhi (MSIR.InsnBrTarget (i, 0));
        r.addhi (MSIR.InsnBrTarget (i, 1));
    | Op.Case =>
        r.addhi (MSIR.InsnCaseDefault (i));
        FOR k := 0 TO MSIR.InsnCaseLabelCount (i) - 1 DO
          r.addhi (MSIR.InsnCaseLabel (i, k).block);
        END;
    | Op.Typecase =>
        FOR k := 0 TO MSIR.InsnTypecaseClauseCount (i) - 1 DO
          r.addhi (MSIR.InsnTypecaseClause (i, k).block);
        END;
    ELSE
    END;
    RETURN r;
  END Targets;

PROCEDURE Last (b: MSIR.Block): MSIR.Insn =
  BEGIN
    IF MSIR.BlockInsnCount (b) = 0 THEN RETURN NIL END;
    RETURN MSIR.BlockInsn (b, MSIR.BlockInsnCount (b) - 1);
  END Last;

(* "%x.12" -> "c.x.12", "a.y" -> "c.y": a capture's parameter name, as
   m3front names them. *)
PROCEDURE CapName (v: MSIR.Value;  k: INTEGER): TEXT =
  VAR n := MSIR.ValueName (v);
  BEGIN
    IF n = NIL OR Text.Length (n) = 0 THEN RETURN "c.v" & Fmt.Int (k) END;
    IF Text.GetChar (n, 0) = '%' THEN n := Text.Sub (n, 1) END;
    IF Text.Length (n) > 2 AND Text.GetChar (n, 1) = '.'
       AND Text.GetChar (n, 0) IN SET OF CHAR {'a', 'c'} THEN
      n := Text.Sub (n, 2);
    END;
    IF Text.Length (n) = 0 THEN RETURN "c.v" & Fmt.Int (k) END;
    RETURN "c." & n;
  END CapName;

(* A name for q, unique in m. *)
PROCEDURE NewName (m: MSIR.Module;  p: MSIR.Proc): TEXT =
  VAR base := MSIRLayout.ProcSymbol (m, p) & "__finally";  n := 1;
      name := base & Fmt.Int (n);
  PROCEDURE Used (t: TEXT): BOOLEAN =
    VAR pn: TEXT;
    BEGIN
      FOR k := 0 TO MSIR.ModuleProcCount (m) - 1 DO
        pn := MSIR.ProcName (MSIR.ModuleProc (m, k));
        IF pn # NIL AND Text.Equal (pn, t) THEN RETURN TRUE END;
      END;
      RETURN FALSE;
    END Used;
  BEGIN
    WHILE Used (name) DO INC (n);  name := base & Fmt.Int (n) END;
    RETURN name;
  END NewName;

PROCEDURE Finally (m: MSIR.Module;  p: MSIR.Proc;  fc: MSIR.Scope;
                   viaEnv := FALSE): MSIR.Proc =
  VAR
    f       := MSIR.ScopeOwner (fc);
    entry   := MSIR.ScopeEntry (fc);
    pEntry  := MSIR.ProcEntry (p);
    region  := NEW (RefSeq.T).init ();     (* MSIR.Block: the FINALLY code *)
    rootBlk := NEW (RefSeq.T).init ();     (* those in fc itself *)
    inner   := NEW (RefSeq.T).init ();     (* MSIR.Scope: the scopes in fc *)
    caps    := NEW (RefSeq.T).init ();     (* MSIR.Value: p's, used in it *)
    capIdx  := NEW (TextRefTbl.Default).init ();  (* name -> REF INTEGER *)
    outside := NEW (TextRefTbl.Default).init ();  (* names used elsewhere *)
    defined := NEW (TextRefTbl.Default).init ();  (* names it defines *)
    private := NEW (RefSeq.T).init ();     (* MSIR.Insn: allocas it alone uses *)
    exits   := NEW (RefSeq.T).init ();     (* Exit *)
    endExit, retExit: Exit := NIL;
    b, d, call, entryQ: MSIR.Block;
    i, t: MSIR.Insn;  v, r: MSIR.Value;  e: Exit;  ref: REFANY;
    nParams: INTEGER;  q: MSIR.Proc;  resT: MSIR.T;
    line := 0;  fresh := FALSE;
    i32 := MSIR.TI (32);
    env: MSIR.Value := NIL;  capVals: REF ARRAY OF MSIR.Value;
    ptrT := MSIR.TPtr (MSIR.TVoid ());

  PROCEDURE DefinedIn (v: MSIR.Value): BOOLEAN =
    VAR r: REFANY;
    BEGIN
      RETURN MSIR.GetValueKind (v) # MSIR.ValueKind.Param
             AND defined.get (MSIR.ValueName (v), r);
    END DefinedIn;

  PROCEDURE AddExit (kind: ExitKind;  target: MSIR.Block;
                     READONLY types: ARRAY OF MSIR.T): Exit =
    VAR x: Exit;
    BEGIN
      FOR k := 0 TO exits.size () - 1 DO
        x := exits.get (k);
        IF x.kind = kind AND x.target = target THEN RETURN x END;
      END;
      x := NEW (Exit, kind := kind, target := target,
                types := NEW (REF ARRAY OF MSIR.T, NUMBER (types)),
                slots := NEW (REF ARRAY OF MSIR.Value, NUMBER (types)));
      x.types^ := types;
      IF kind = ExitKind.End THEN x.code := 0 ELSE x.code := exits.size () + 1 END;
      exits.addhi (x);
      RETURN x;
    END AddExit;

  BEGIN
    <* ASSERT MSIR.ScopeKindOf (fc) = MSIR.ScopeKind.FinallyCode *>
    INC (serial);

    (* The FINALLY code's blocks and scopes. *)
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      IF In (fc, b) THEN
        region.addhi (b);
        IF MSIR.BlockScope (b) = fc THEN rootBlk.addhi (b) END;
        FOR k := 0 TO MSIR.BlockParamCount (b) - 1 DO
          EVAL defined.put (MSIR.ValueName (MSIR.BlockParamValue (b, k)), NIL);
        END;
        FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          v := MSIR.InsnResult (MSIR.BlockInsn (b, ii));
          IF v # NIL THEN EVAL defined.put (MSIR.ValueName (v), NIL) END;
        END;
      END;
    END;
    FOR k := 1 TO MSIR.ProcScopeCount (p) - 1 DO
      WITH s = MSIR.ProcScopeAt (p, k) DO
        IF s # fc AND MSIR.ScopeIsAncestor (fc, s) THEN inner.addhi (s) END;
      END;
    END;
    <* ASSERT entry # NIL AND In (fc, entry) AND entry # pEntry *>
    IF MSIR.BlockInsnCount (entry) > 0 THEN
      line := MSIR.InsnSrcLine (MSIR.BlockInsn (entry, 0));
    END;

    (* What the rest of p uses: no value the FINALLY code defines, no
       branch into it (the EH mechanism alone enters FINALLY code). *)
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      IF NOT In (fc, b) THEN
        FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          i := MSIR.BlockInsn (b, ii);
          FOR k := 0 TO MSIR.InsnUseCount (i) - 1 DO
            v := MSIR.InsnUse (i, k);
            IF Local (v) THEN
              <* ASSERT NOT DefinedIn (v), "MSIROutline: a value of FINALLY code used after it" *>
              EVAL outside.put (MSIR.ValueName (v), NIL);
            END;
          END;
        END;
        t := Last (b);
        IF t # NIL THEN
          WITH ts = Targets (t) DO
            FOR k := 0 TO ts.size () - 1 DO
              <* ASSERT NOT In (fc, ts.get (k)), "MSIROutline: a branch into FINALLY code" *>
            END;
          END;
        END;
      END;
    END;

    (* The allocas only the FINALLY code uses (its own variables and
       temporaries, which the builder hoists to p's entry) move with it;
       every other value of p's it uses is a capture. *)
    FOR k := 0 TO region.size () - 1 DO
      b := region.get (k);
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        FOR u := 0 TO MSIR.InsnUseCount (i) - 1 DO
          v := MSIR.InsnUse (i, u);
          IF NOT Local (v) OR DefinedIn (v)
             OR capIdx.get (MSIR.ValueName (v), ref) THEN
            (* q's own, or seen *)
          ELSIF MSIR.ValueBlock (v) = pEntry
                AND MSIR.InsnOp (MSIR.ValueDefInsn (v)) = Op.Alloca
                AND NOT outside.get (MSIR.ValueName (v), ref) THEN
            private.addhi (MSIR.ValueDefInsn (v));
            EVAL capIdx.put (MSIR.ValueName (v), NIL);
          ELSE
            WITH n = NEW (REF INTEGER) DO
              n^ := caps.size ();
              EVAL capIdx.put (MSIR.ValueName (v), n);
            END;
            caps.addhi (v);
          END;
        END;
      END;
    END;

    (* Its ways out. *)
    FOR k := 0 TO region.size () - 1 DO
      b := region.get (k);
      t := Last (b);
      <* ASSERT t # NIL *>
      CASE MSIR.InsnOp (t) OF
      | Op.EndFinally =>
          IF MSIR.BlockScope (b) = fc THEN
            endExit := AddExit (ExitKind.End, NIL, ARRAY OF MSIR.T {});
          END;
      | Op.RetThroughEnvelope =>
          IF MSIR.InsnOperandCount (t) > 0 THEN
            retExit := AddExit (ExitKind.Return, NIL,
                                ARRAY OF MSIR.T {MSIR.ProcResultType (p)});
          ELSE
            retExit := AddExit (ExitKind.Return, NIL, ARRAY OF MSIR.T {});
          END;
      | Op.UnwindTo =>
          d := MSIR.InsnBrTarget (t, 0);
          IF NOT In (fc, d) THEN
            VAR ts := NEW (REF ARRAY OF MSIR.T, MSIR.BlockParamCount (d));
            BEGIN
              FOR j := 0 TO LAST (ts^) DO
                ts[j] := MSIR.ValueType (MSIR.BlockParamValue (d, j));
              END;
              EVAL AddExit (ExitKind.Unwind, d, ts^);
            END;
          END;
      | Op.Ret => <* ASSERT FALSE, "MSIROutline: ret in FINALLY code" *>
      ELSE
        WITH ts = Targets (t) DO
          FOR j := 0 TO ts.size () - 1 DO
            <* ASSERT In (fc, ts.get (j)), "MSIROutline: a branch out of FINALLY code" *>
          END;
        END;
      END;
    END;

    (* q: the captures, then each exit's slots' addresses. *)
    nParams := caps.size ();
    IF viaEnv THEN nParams := 1 END;
    FOR k := 0 TO exits.size () - 1 DO
      e := exits.get (k);
      e.first := nParams;
      INC (nParams, NUMBER (e.types^));
    END;
    VAR params := NEW (REF ARRAY OF MSIR.Param, nParams);
        names := NEW (TextRefTbl.Default).init ();  n: TEXT;
    BEGIN
      IF viaEnv THEN
        <* ASSERT nParams = 1 AND exits.size () <= 1 *>
        params[0] := MSIR.Param {"c.env", ptrT, MSIR.ParamMode.ByValue};
      ELSE
      FOR k := 0 TO caps.size () - 1 DO
        v := caps.get (k);
        n := CapName (v, k);
        IF names.get (n, ref) THEN n := n & "_" & Fmt.Int (k) END;
        EVAL names.put (n, NIL);
        params[k] := MSIR.Param {n, MSIR.ValueType (v), MSIR.ParamMode.ByValue};
      END;
      END;
      FOR k := 0 TO exits.size () - 1 DO
        e := exits.get (k);
        FOR j := 0 TO LAST (e.types^) DO
          params[e.first + j] := MSIR.Param {"c.out" & Fmt.Int (e.code) & "_" & Fmt.Int (j),
                                             MSIR.TPtr (e.types[j]),
                                             MSIR.ParamMode.ByValue};
        END;
      END;
      IF exits.size () <= 1 THEN
        resT := MSIR.TVoid ();
      ELSE
        resT := i32;
      END;
      q := MSIR.NewProc (NewName (m, p), params^, resT);
    END;
    MSIR.ProcSetLinkage (q, MSIR.Linkage.Internal);
    MSIR.ProcSetSrcLoc (q, MSIR.ProcSrcFile (p), line);
    MSIR.ProcInheritNames (q, p);
    MSIR.ModuleAddProc (m, q);
    MSIR.SetCurrentSrcLine (line);

    (* Its scopes and blocks, the FINALLY code's entry first (or a new
       entry, if the FINALLY code branches to its own), and the allocas
       only they use, at q's entry. *)
    FOR k := 0 TO inner.size () - 1 DO
      WITH s = NARROW (inner.get (k), MSIR.Scope) DO
        MSIR.ProcMoveScope (s, p, q);
        IF MSIR.ScopeParent (s) = fc THEN MSIR.ScopeSetParent (s, MSIR.ProcScope (q)) END;
      END;
    END;
    FOR k := 0 TO region.size () - 1 DO
      t := Last (region.get (k));
      WITH ts = Targets (t) DO
        FOR j := 0 TO ts.size () - 1 DO
          IF ts.get (j) = entry THEN fresh := TRUE END;
        END;
      END;
    END;
    IF fresh THEN
      entryQ := MSIR.NewBlock ("finout.entry." & Fmt.Int (serial), ARRAY OF MSIR.BlockParam {});
      MSIR.ProcAddBlock (q, entryQ);
      MSIR.BuildBr (entryQ, entry, ARRAY OF MSIR.Value {});
    ELSE
      entryQ := entry;
    END;
    MSIR.ProcRemoveBlock (p, entry);
    MSIR.ProcAddBlock (q, entry);
    FOR k := 0 TO region.size () - 1 DO
      b := region.get (k);
      IF b # entry THEN
        MSIR.ProcRemoveBlock (p, b);
        MSIR.ProcAddBlock (q, b);
      END;
    END;
    FOR k := 0 TO rootBlk.size () - 1 DO
      MSIR.BlockSetScope (rootBlk.get (k), NIL);
    END;
    IF private.size () > 0 THEN
      VAR old := MSIR.BlockTakeInsns (pEntry);  moved: BOOLEAN;
      BEGIN
        FOR k := 0 TO LAST (old^) DO
          moved := FALSE;
          FOR j := 0 TO private.size () - 1 DO
            IF private.get (j) = old[k] THEN moved := TRUE END;
          END;
          IF NOT moved THEN MSIR.BlockAppendInsn (pEntry, old[k]) END;
        END;
        old := MSIR.BlockTakeInsns (entryQ);
        FOR j := 0 TO private.size () - 1 DO
          MSIR.BlockAppendInsn (entryQ, private.get (j));
        END;
        FOR k := 0 TO LAST (old^) DO MSIR.BlockAppendInsn (entryQ, old[k]) END;
      END;
    END;

    (* What q has for each of p's values: a parameter, or a load from the
       record, which p fills at the start of the TRY FINALLY's body. *)
    capVals := NEW (REF ARRAY OF MSIR.Value, caps.size ());
    IF NOT viaEnv THEN
      FOR k := 0 TO LAST (capVals^) DO capVals[k] := MSIR.ProcParam (q, k) END;
    ELSIF caps.size () > 0 THEN
      VAR off := NEW (REF ARRAY OF INTEGER, caps.size ());  size, a := 0;
          old: REF ARRAY OF MSIR.Insn;  body := MSIR.ScopeEntry (f);
      BEGIN
        FOR k := 0 TO LAST (off^) DO
          VAR sz := MSIRLayout.Size (MSIR.ValueType (caps.get (k)), a);
          BEGIN
            <* ASSERT sz >= 0 AND a <= Target.Word.bytes *>
            size := (size + a - 1) DIV a * a;
            off[k] := size;
            INC (size, sz);
          END;
        END;
        old := MSIR.BlockTakeInsns (pEntry);
        env := MSIR.BuildAlloca (pEntry, "", MSIR.TFixedArray (
                 (size + Target.Word.bytes - 1) DIV Target.Word.bytes,
                 MSIR.TI (Target.Word.size)));
        FOR k := 0 TO LAST (old^) DO MSIR.BlockAppendInsn (pEntry, old[k]) END;
        old := MSIR.BlockTakeInsns (body);
        FOR k := 0 TO LAST (off^) DO
          MSIR.BuildStore (body, caps.get (k), MSIR.BuildPtrAdd (body, "", env, off[k]));
        END;
        FOR k := 0 TO LAST (old^) DO MSIR.BlockAppendInsn (body, old[k]) END;
        old := MSIR.BlockTakeInsns (entryQ);
        FOR k := 0 TO LAST (off^) DO
          r := MSIR.BuildPtrAdd (entryQ, "", MSIR.ProcParam (q, 0), off[k]);
          v := caps.get (k);
          IF MSIR.HoldsGcRef (MSIR.ValueType (v)) THEN
            capVals[k] := MSIR.BuildUnbarrieredLoad (entryQ, "", MSIR.ValueType (v), r);
          ELSE
            capVals[k] := MSIR.BuildLoad (entryQ, "", MSIR.ValueType (v), r);
          END;
        END;
        FOR k := 0 TO LAST (old^) DO MSIR.BlockAppendInsn (entryQ, old[k]) END;
      END;
    END;

    (* Its uses of p's values are uses of those. *)
    FOR k := 0 TO region.size () - 1 DO
      b := region.get (k);
      FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
        i := MSIR.BlockInsn (b, ii);
        FOR u := 0 TO MSIR.InsnUseCount (i) - 1 DO
          v := MSIR.InsnUse (i, u);
          IF Local (v) AND capIdx.get (MSIR.ValueName (v), ref) AND ref # NIL
             AND NOT DefinedIn (v) THEN
            r := capVals[NARROW (ref, REF INTEGER)^];
            IF NOT MSIR.Equal (MSIR.ValueType (r), MSIR.ValueType (v)) THEN
              r := MSIR.RetypeValue (r, MSIR.ValueType (v));
            END;
            MSIR.InsnSetUse (i, u, r);
          END;
        END;
      END;
    END;

    (* Its ways out return their codes, the values they carry stored in
       p's slots first; through q's envelopes from inside its scopes. *)
    FOR k := 0 TO region.size () - 1 DO
      b := region.get (k);
      t := Last (b);
      e := NIL;
      CASE MSIR.InsnOp (t) OF
      | Op.EndFinally =>
          IF MSIR.BlockScope (b) = MSIR.ProcScope (q) THEN e := endExit END;
      | Op.RetThroughEnvelope => e := retExit;
      | Op.UnwindTo =>
          FOR j := 0 TO exits.size () - 1 DO
            WITH x = NARROW (exits.get (j), Exit) DO
              IF x.kind = ExitKind.Unwind AND x.target = MSIR.InsnBrTarget (t, 0) THEN
                e := x;
              END;
            END;
          END;
      ELSE
      END;
      IF e # NIL THEN
        VAR old := MSIR.BlockTakeInsns (b);  code: MSIR.Value := NIL;
        BEGIN
          FOR j := 0 TO LAST (old^) - 1 DO MSIR.BlockAppendInsn (b, old[j]) END;
          MSIR.SetCurrentSrcLine (MSIR.InsnSrcLine (t));
          FOR j := 0 TO LAST (e.types^) DO
            IF e.kind = ExitKind.Return THEN
              v := MSIR.InsnOperand (t, 0);
            ELSE
              v := MSIR.InsnBrArg (t, 0, j);
            END;
            MSIR.BuildStore (b, v, MSIR.ProcParam (q, e.first + j));
          END;
          IF NOT MSIR.Equal (resT, MSIR.TVoid ()) THEN
            code := MSIR.ConstInt (i32, e.code);
          END;
          IF MSIR.BlockScope (b) = MSIR.ProcScope (q) THEN
            MSIR.BuildRet (b, code);
          ELSE
            MSIR.BuildRetThroughEnvelope (b, code);
          END;
        END;
      END;
    END;

    (* In p, the FINALLY code is now the call of q, and the continuation of
       the outcome it returns. *)
    MSIR.SetCurrentSrcLine (line);
    call := MSIR.NewBlock ("finout.call." & Fmt.Int (serial), ARRAY OF MSIR.BlockParam {});
    MSIR.ProcAddBlock (p, call);
    MSIR.BlockSetScope (call, fc);
    MSIR.ScopeSetEntry (fc, call);
    MSIR.ScopeSetFinally (f, call);
    VAR args := NEW (REF ARRAY OF MSIR.Value, nParams);
    BEGIN
      IF viaEnv THEN
        IF env = NIL THEN env := MSIR.ConstNil (ptrT) END;
        args[0] := env;
        MSIR.ScopeSetCleanup (f, q, env);
      ELSE
        FOR k := 0 TO caps.size () - 1 DO args[k] := caps.get (k) END;
      END;
      FOR k := 0 TO exits.size () - 1 DO
        e := exits.get (k);
        FOR j := 0 TO LAST (e.types^) DO
          e.slots[j] := MSIR.BuildAlloca (call, "", e.types[j]);
          args[e.first + j] := e.slots[j];
        END;
      END;
      r := MSIR.BuildCall (call, "", q, args^);
    END;
    IF exits.size () = 0 THEN
      MSIR.BuildUnreachable (call);
    ELSIF exits.size () = 1 THEN
      Continue (exits.get (0), call);
    ELSE
      VAR cases := NEW (REF ARRAY OF MSIR.CaseLabel, exits.size () - 1);
          dflt: MSIR.Block;
      BEGIN
        FOR k := 0 TO exits.size () - 1 DO
          e := exits.get (k);
          d := MSIR.NewBlock ("finout.k" & Fmt.Int (e.code) & "." & Fmt.Int (serial),
                              ARRAY OF MSIR.BlockParam {});
          MSIR.ProcAddBlock (p, d);
          MSIR.BlockSetScope (d, fc);
          Continue (e, d);
          IF k < exits.size () - 1 THEN
            cases[k] := MSIR.CaseLabel {e.code, e.code, d, line};
          ELSE
            dflt := d;
          END;
        END;
        MSIR.BuildCase (call, r, 0, exits.size (), dflt, cases);
      END;
    END;
    RETURN q;
  END Finally;

(* What the FINALLY code did for exit e, in block b of p, after q returns:
   end_finally, a return of the slot's value, or an unwind to the target
   with the slots' values. *)
PROCEDURE Continue (e: Exit;  b: MSIR.Block) =
  VAR vals := NEW (REF ARRAY OF MSIR.Value, NUMBER (e.types^));
  BEGIN
    FOR j := 0 TO LAST (vals^) DO
      IF MSIR.HoldsGcRef (e.types[j]) THEN
        (* a stack slot: no barrier *)
        vals[j] := MSIR.BuildUnbarrieredLoad (b, "", e.types[j], e.slots[j]);
      ELSE
        vals[j] := MSIR.BuildLoad (b, "", e.types[j], e.slots[j]);
      END;
    END;
    CASE e.kind OF
    | ExitKind.End => MSIR.BuildEndFinally (b);
    | ExitKind.Return =>
        IF NUMBER (vals^) > 0 THEN
          MSIR.BuildRetThroughEnvelope (b, vals[0]);
        ELSE
          MSIR.BuildRetThroughEnvelope (b, NIL);
        END;
    | ExitKind.Unwind => MSIR.BuildUnwindTo (b, e.target, vals^);
    END;
  END Continue;

PROCEDURE ForFrames (m: MSIR.Module) =
  VAR p: MSIR.Proc;  s, f: MSIR.Scope;  k := 0;  j: INTEGER;
  BEGIN
    (* A scope's parent comes before it, so the outermost first; what is in
       the code moved is done in its new procedure, added to m. *)
    WHILE k < MSIR.ModuleProcCount (m) DO
      p := MSIR.ModuleProc (m, k);
      j := 1;
      WHILE MSIR.ProcBlockCount (p) > 0 AND j < MSIR.ProcScopeCount (p) DO
        s := MSIR.ProcScopeAt (p, j);
        IF MSIR.ScopeKindOf (s) = MSIR.ScopeKind.FinallyCode THEN
          f := MSIR.ScopeOwner (s);
          IF MSIR.ScopeIsLock (f) THEN
            MSIR.ScopeSetMutex (f, Released (p, s));
          ELSIF MSIR.ScopeCleanup (f) = NIL AND Callable (p, f, s) THEN
            EVAL Finally (m, p, s, viaEnv := TRUE);
          END;
        END;
        INC (j);
      END;
      INC (k);
    END;
  END ForFrames;

(* The mutex the FINALLY code fc of a LOCK releases: the first argument of
   its one indirect call; or NIL. *)
PROCEDURE Released (p: MSIR.Proc;  fc: MSIR.Scope): MSIR.Value =
  VAR mu: MSIR.Value := NIL;  b: MSIR.Block;  i: MSIR.Insn;
  BEGIN
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      IF In (fc, b) THEN
        FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          i := MSIR.BlockInsn (b, ii);
          IF MSIR.InsnOp (i) = Op.CallIndirect THEN
            <* ASSERT mu = NIL *>
            mu := MSIR.InsnOperand (i, 1);
          END;
        END;
      END;
    END;
    (* a value the FINALLY code makes is no use on entry to the LOCK *)
    WHILE mu # NIL AND Local (mu) AND MSIR.ValueBlock (mu) # NIL AND In (fc, MSIR.ValueBlock (mu)) DO
      i := MSIR.ValueDefInsn (mu);
      IF i = NIL OR MSIR.InsnOp (i) # Op.Convert THEN RETURN NIL END;
      mu := MSIR.InsnOperand (i, 0);
    END;
    RETURN mu;
  END Released;

(* Can the runtime run FINALLY code fc, f's, by calling a procedure? *)
PROCEDURE Callable (p: MSIR.Proc;  f, fc: MSIR.Scope): BOOLEAN =
  VAR b, d: MSIR.Block;  i: MSIR.Insn;  v: MSIR.Value;  a: INTEGER;
  BEGIN
    FOR bi := 0 TO MSIR.ProcBlockCount (p) - 1 DO
      b := MSIR.ProcBlock (p, bi);
      IF In (fc, b) THEN
        FOR ii := 0 TO MSIR.BlockInsnCount (b) - 1 DO
          i := MSIR.BlockInsn (b, ii);
          CASE MSIR.InsnOp (i) OF
          | Op.RetThroughEnvelope => RETURN FALSE;
          | Op.UnwindTo =>
              IF NOT In (fc, MSIR.InsnBrTarget (i, 0)) THEN RETURN FALSE END;
          | Op.HandlerActivation =>
              IF MSIREHPlan.HandlerOwner (MSIR.BlockScope (b)) = f THEN RETURN FALSE END;
          ELSE
          END;
          FOR u := 0 TO MSIR.InsnUseCount (i) - 1 DO
            v := MSIR.InsnUse (i, u);
            IF Local (v) THEN
              d := MSIR.ValueBlock (v);
              IF d # NIL AND NOT In (fc, d)
                 AND MSIR.ScopeIsAncestor (f, MSIR.BlockScope (d)) THEN
                RETURN FALSE;
              END;
              IF MSIRLayout.Size (MSIR.ValueType (v), a) < 0
                 OR a > Target.Word.bytes THEN RETURN FALSE END;
            END;
          END;
        END;
      END;
    END;
    RETURN TRUE;
  END Callable;

BEGIN
END MSIROutline.

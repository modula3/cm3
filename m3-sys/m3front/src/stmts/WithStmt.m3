(* Copyright (C) 1992, Digital Equipment Corporation           *)
(* All rights reserved.                                        *)
(* See the file COPYRIGHT for a full description.              *)

(* File: WithStmt.m3                                           *)
(* Last modified on Tue Jun 20 09:28:07 PDT 1995 by kalsow     *)
(*      modified on Fri Jun 16 12:48:09 PDT 1995 by ericv      *)
(*      modified on Tue Jun 26 08:01:23 1990 by muller         *)

MODULE WithStmt;

IMPORT M3ID, CG, Expr, Scope, Value, Variable, OpenArrayType;
IMPORT Type, Stmt, StmtRep, Token, M3RT, Target, Tracer, AssignStmt;
IMPORT ArrayExpr;
FROM Scanner IMPORT Match, MatchID, GetToken, cur;
IMPORT MSIR, MSIRBitLoc, MSIRBuilder, MSIRType, CaptureAnalysis;

TYPE
  Kind = {designator, openarray, structure, other};

  P = Stmt.T OBJECT
        var     : Variable.T;
        expr    : Expr.T;
        scope   : Scope.T;
        body    : Stmt.T;
        kind    : Kind;
      OVERRIDES
        check       := Check;
        compile     := Compile;
        outcomes    := GetOutcome;
        compileMSIR := CompileMSIR;
        capture  := Capture;
      END;

PROCEDURE Parse (): Stmt.T =
  TYPE TK = Token.T;
  BEGIN
    Match (TK.tWITH);
    RETURN ParseTail ();
  END Parse;

PROCEDURE ParseTail (): Stmt.T =
  TYPE TK = Token.T;
  VAR p: P;  id: M3ID.T;  trace: Tracer.T;
  VAR u: BOOLEAN := FALSE; (* WITH-bound Id has UNUSED pragma. *) 
  BEGIN
    p := NEW (P);
    StmtRep.Init (p);
    IF cur.token = TK.tUNUSED THEN
      u := TRUE; 
      GetToken (); (* UNUSED *)
      Match (TK.tENDPRAGMA);
    END; 
    id := MatchID ();
    trace := Variable.ParseTrace ();
    p.var := Variable.New (id, u);
    Match (TK.tEQUAL);
    p.expr := Expr.Parse ();
    p.scope := Scope.New1 (p.var);
    Variable.BindTrace (p.var, trace);
    IF (cur.token = TK.tCOMMA) THEN
      GetToken (); (* , *)
      p.body := ParseTail ();
    ELSE
      Match (TK.tDO);
      p.body := Stmt.Parse ();
      Match (TK.tEND);
    END;
    Scope.PopNew ();
    RETURN p;
  END ParseTail;

PROCEDURE Check (p: P;  VAR cs: Stmt.CheckState) =
  VAR t: Type.T;  zz: Scope.T;
  BEGIN
    Expr.TypeCheck (p.expr, cs);
    t := Expr.TypeOf (p.expr);

    IF OpenArrayType.Is (t) THEN
      p.kind := Kind.openarray;
      Variable.NeedsAddress (p.var);
      ArrayExpr.NoteTargetType (p.expr, t);
    ELSIF Expr.IsDesignator (p.expr) THEN
      p.kind := Kind.designator;
      Expr.NeedsAddress (p.expr);
    ELSIF Type.IsStructured (t) THEN
      p.kind := Kind.structure;
      Variable.NeedsAddress (p.var);
      AssignStmt.Check (t, p.expr, cs);
    ELSE
      p.kind := Kind.other;
    END;
      
    Variable.BindType (p.var, t, indirect := (p.kind = Kind.designator),
                       readonly := NOT Expr.IsWritable (p.expr, traced := FALSE),
                       open_array_ok := TRUE,  needs_init := FALSE);
    IF (p.kind = Kind.designator) THEN
      (* An alias of a packed field or element keeps its packing. *)
      VAR rep := Expr.RepTypeOf (p.expr);
      BEGIN
        IF Type.StripPacked (rep) # rep THEN Variable.SetRepType (p.var, rep) END;
      END;
    END;

    Scope.TypeCheck (p.scope, cs);
    zz := Scope.Push (p.scope);
      Stmt.TypeCheck (p.body, cs);
    Scope.Pop (zz);
    Scope.WarnUnused (p.scope);
  END Check;

PROCEDURE Compile (p: P): Stmt.Outcomes =
  VAR
    oc: Stmt.Outcomes;
    zz: Scope.T;
    info: Type.Info;
    val: CG.Val;
    bits: CG.Val := NIL;   (* designator: the dynamic bits past its base *)
    static_bits := 0;      (* designator: the static bits past its base *)
    base_align  : CG.Alignment;  (* designator: its base's alignment *)
    dope_size: INTEGER;
    t, tlhs: Type.T;
    global, indirect, traced: BOOLEAN;
  BEGIN
    t := Type.CheckInfo (Value.TypeOf (p.var), info);

    (* evaluate the expr outside the new scope and capture its value *)
    EVAL Expr.CheckUseFailure (p.expr);
    CASE p.kind OF
    | Kind.designator =>
        Variable.Split (p.var, tlhs, global, indirect, traced);
        Expr.PrepLValue (p.expr, traced);
        (* A packed field or element need not start on a byte: bind the alias
           to the designator's base and keep the bits past it beside it. *)
        Expr.CompileLValue (p.expr, traced);
        IF CG.Split_bit_address (static_bits, base_align) THEN
          bits := CG.Pop ();
        END;
        val := CG.Pop ();
    | Kind.structure =>
        tlhs := Value.TypeOf (p.var);
        ArrayExpr.NoteUseTargetVar (p.expr);
        AssignStmt.PrepForEmit (tlhs, p.expr, initializing := TRUE);
    | Kind.openarray, Kind.other =>
        Expr.Prep (p.expr);
        Expr.Compile (p.expr);
        val := CG.Pop ();
    END;

    (* open the new scope *)
    zz := Scope.Push (p.scope);
      Scope.Enter (p.scope);

      (* initialize the variable *)
      CASE p.kind OF
      | Kind.designator =>
          CG.Push (val);
          Variable.SetLValue (p.var);
          CG.Free (val);
          IF (bits # NIL) THEN CG.Push (bits) END;
          IF (static_bits # 0) OR (bits # NIL) THEN
            Variable.SetBitLValue (p.var, static_bits, base_align, bits # NIL);
          END;
          IF (bits # NIL) THEN CG.Free (bits) END;
      | Kind.openarray =>
          (* Copy dope-only into p.var. *)
          dope_size := OpenArrayType.OpenDepth(t) * Target.Integer.pack;
          (* p.var will have been declared with independently-computed
             size equal to dope_size.  See Variable.Declare. *)
          INC (dope_size, M3RT.OA_sizes);
          Variable.LoadLValue (p.var);
          CG.Push (val);
          CG.Copy (dope_size, overlap := FALSE);
          CG.Free (val);

(* CHECK: p.expr can, if it's a truly dynamic open array constructor, be
          compiled as a heap-allocated temporary, complete with contiguous
          dope.  This will keep a pointer only to its interior, i.e., its
          elements.  Is this enough to protect it from CG? See heapTempPtr
          in ArrayExpr.m3, which maintains a pointer to the dope, but it
          will remain until the containing procedure is exited -- overly
          long. *)
          
      | Kind.structure =>
          Variable.LoadLValue (p.var);
          AssignStmt.DoEmit (tlhs, p.expr, initializing := TRUE);
      | Kind.other =>
          (* The alias is a scalar variable, represented as its type less
             any BITS FOR (Variable.Check), and is stored so.  Stored at
             the packed size (WITH w = F ().s, s a field of five bits)
             only those bits of it were written, and it read 25 for -7. *)
          EVAL Type.CheckInfo (Type.StripPacked (t), info);
          Variable.LoadLValue (p.var);
          CG.Push (val);
          CG.Store_indirect (info.stk_type, 0, info.size);
          CG.Free (val);
      END;
      Variable.ScheduleTrace (p.var);

      oc := Stmt.Compile (p.body);
      Scope.Exit (p.scope);
    Scope.Pop (zz);
    RETURN oc;
  END Compile;

PROCEDURE CompileMSIR (p: P) =
  (* Every path that cannot bind the alias abandons the procedure; returning
     quietly would omit the WITH body.  Abandon keeps the first reason, so a
     callee that already abandoned is the one reported. *)
  VAR
    addr:               MSIR.Value;
    val:                MSIR.Value;
    mt:                 MSIR.T;
    t:                  Type.T;
    global, indirect,
    lhs:                BOOLEAN;
    bfLoc:              MSIRBitLoc.T;
    container:          MSIR.Value;   (* heap object holding the designator *)
  BEGIN
    CASE p.kind OF
    | Kind.designator =>
        (* A designator with no byte address (packed sub-byte field or
           element): bind the alias as a bit-field VIEW by reference, its
           base evaluated once, reads via ExtractBitLoc and writes via
           InsertBitLoc, matching the C backend (writes reach the field).
           Fixes RTCollector.RebuildFreelist's `WITH space = page.desc.space`. *)
        IF Expr.BitLocMSIR (p.expr, bfLoc) THEN
          (* A nested procedure that uses the alias receives it through a
             view of its base and index (B50). *)
          MSIRBuilder.BindVarBitField (p.var, bfLoc,
                                       captured := Variable.IsUpLevel (p.var));
        ELSIF MSIRBuilder.IsAbandoned () THEN
          RETURN;
        ELSE
          (* container: the heap object that stores THROUGH the alias must
             dirty (write barrier); BindVarAddr records it for the alias. *)
          addr := Expr.HeapLValueMSIR (p.expr, container);
          IF addr = NIL THEN
            (* Any other no-lvalue designator (enum literal, method ref, ...):
               not assignable, so a read-only by-value copy is correct. *)
            IF MSIRBuilder.IsAbandoned () THEN RETURN END;
            val := Expr.CompileMSIR (p.expr);
            IF val = NIL THEN
              MSIRBuilder.Abandon ("WITH designator: no value");  RETURN
            END;
            IF NOT Variable.AddLocalMSIR (p.var, MSIRBuilder.CurrentBlock (),
                                          force := TRUE) THEN
              MSIRBuilder.Abandon ("WITH designator: no local slot");  RETURN
            END;
            addr := MSIRBuilder.LookupVarAddr (p.var);
            IF addr = NIL THEN
              MSIRBuilder.Abandon ("WITH designator: no local slot");  RETURN
            END;
            MSIR.BuildStore (MSIRBuilder.CurrentBlock (),
              MSIRBuilder.FitToSlot (MSIRBuilder.CurrentBlock (), val,
                                     MSIR.EltType (MSIR.ValueType (addr))),
              addr);
          ELSE
            Variable.Split (p.var, t, global, indirect, lhs);
            mt := MSIRType.Translate (Variable.StorageType (p.var));
            IF mt = NIL THEN
              MSIRBuilder.Abandon ("WITH designator: unsupported type");
              RETURN;
            END;
            MSIRBuilder.BindVarAddr (p.var, addr, mt, container);
            (* The alias to a debugger: a slot holding the designator's
               address, described as the variable one dereference further,
               as the CG walk declares the alias (a pointer local of an
               indirect type).  The code reads the alias through addr; an
               optimizer drops the slot and keeps the description. *)
            VAR blk := MSIRBuilder.CurrentBlock ();
                slot := MSIR.BuildAlloca (blk, MSIRBuilder.UniqueLocalName (
                          Value.GlobalName (p.var, dots := FALSE, with_module := FALSE) & ".alias"),
                          MSIR.TPtr (mt));
            BEGIN
              IF slot # NIL THEN
                MSIR.SetAllocaDbg (slot, MSIRType.DbgType (t),
                                   line := Variable.DeclLine (p.var),
                                   indirect := TRUE);
                MSIR.BuildStore (blk, MSIR.RetypeValue (addr, MSIR.TPtr (mt)), slot);
              END;
            END;
          END;
        END;

    | Kind.openarray =>
        (* Bind the alias variable to the lvalue address (dope vector pointer).
           For open-array constructors that cannot be materialized in MSIR
           (e.g. packed sub-byte arrays), abandon the procedure. *)
        addr := ArrayExpr.OpenLValueMSIR (p.expr, container);
        IF addr = NIL THEN
          MSIRBuilder.Abandon ("WITH open array: no lvalue");  RETURN
        END;
        Variable.Split (p.var, t, global, indirect, lhs);
        mt := MSIRType.Translate (Variable.StorageType (p.var));
        IF mt = NIL THEN
          MSIRBuilder.Abandon ("WITH open array: unsupported type");  RETURN
        END;
        MSIRBuilder.BindVarAddr (p.var, addr, mt, container);

    | Kind.other, Kind.structure =>
        (* Rvalue (scalar or aggregate): compile into a fresh alloca and bind
           the alias variable to that slot. *)
        val := Expr.CompileMSIR (p.expr);
        IF val = NIL THEN
          MSIRBuilder.Abandon ("WITH value: no value");  RETURN
        END;
        IF NOT Variable.AddLocalMSIR (p.var, MSIRBuilder.CurrentBlock()) THEN
          MSIRBuilder.Abandon ("WITH value: no local slot");  RETURN
        END;
        addr := MSIRBuilder.LookupVarAddr (p.var);
        IF addr = NIL THEN
          MSIRBuilder.Abandon ("WITH value: no local slot");  RETURN
        END;
        MSIR.BuildStore (MSIRBuilder.CurrentBlock (),
            MSIRBuilder.FitToSlot (MSIRBuilder.CurrentBlock (), val,
                                   MSIR.EltType (MSIR.ValueType (addr))),
            addr);

    END; (* CASE p.kind *)

    Variable.ScheduleTrace (p.var);
    Stmt.CompileMSIR (p.body);
  END CompileMSIR;

PROCEDURE GetOutcome (p: P): Stmt.Outcomes =
  BEGIN
    RETURN Stmt.GetOutcome (p.body);
  END GetOutcome;

PROCEDURE Capture (p: P;  ca: CaptureAnalysis.T) =
  BEGIN
    Expr.Capture (p.expr, ca);
    Stmt.Capture (p.body, ca);
    (* p.var is the WITH-bound alias — not an outer capture *)
  END Capture;

BEGIN
END WithStmt.

UNSAFE MODULE Pun;

(* A and B are punned here (the LOOPHOLE in Run), so their fields' accesses
   carry no alias information and F must reload pa.x. *)
TYPE
  A = RECORD x: INTEGER END;
  B = RECORD y: INTEGER END;

PROCEDURE F (pa: UNTRACED REF A;  pb: UNTRACED REF B): INTEGER =
  BEGIN
    pa.x := 1;  pb.y := 2;
    RETURN pa.x;
  END F;

PROCEDURE Run (): INTEGER =
  VAR pa := NEW (UNTRACED REF A);
  BEGIN
    RETURN F (pa, LOOPHOLE (pa, UNTRACED REF B));
  END Run;

(* QA and QB slots are punned here (the LOOPHOLE in Elts), so G's
   element accesses say nothing of their reference types and G must
   reload bs[0]. *)
TYPE
  QA = UNTRACED REF RECORD qa: INTEGER END;
  QB = UNTRACED REF RECORD qb: INTEGER END;
  QAs = UNTRACED REF ARRAY [0..1] OF QA;
  QBs = UNTRACED REF ARRAY [0..1] OF QB;

PROCEDURE G (bs: QBs;  as: QAs;  a: QA): BOOLEAN =
  VAR b := bs[0];
  BEGIN
    as[0] := a;
    RETURN bs[0] = b;
  END G;

PROCEDURE Elts (): BOOLEAN =
  VAR bs := NEW (QBs);
  BEGIN
    RETURN G (bs, LOOPHOLE (bs, QAs), NEW (QA));
  END Elts;

BEGIN
END Pun.

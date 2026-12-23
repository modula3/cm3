(* Statically initialized packed fields of 33 to 63 bits, whose word has
   its top bit set.  Each record lies between two integers, so that a
   word taken for the initializer before it shows. *)
MODULE Wide;
FROM Check IMPORT Chk;

TYPE
  Flag = BITS 1 FOR BOOLEAN;
  U63 = BITS 63 FOR [0 .. LAST (INTEGER)];
  S63 = BITS 63 FOR [-16_4000000000000000 .. 16_3FFFFFFFFFFFFFFF];
  U61 = BITS 61 FOR [0 .. 16_1FFFFFFFFFFFFFFF];
  U33 = BITS 33 FOR [0 .. 16_1FFFFFFFF];
  RA = RECORD a: Flag;  f: U63 END;                  (* f at the top *)
  RB = RECORD f: U63;  a: Flag END;                  (* a at the top *)
  RS = RECORD a: Flag;  f: S63 END;
  RC = RECORD a: BITS 3 FOR [0 .. 7];  f: U61 END;
  RD = RECORD a: BITS 31 FOR [0 .. 16_7FFFFFFF];  f: U33 END;
  All = RECORD
    x0: INTEGER;  ra: RA;  x1: INTEGER;  rb: RB;  x2: INTEGER;
    rs1: RS;  rs2: RS;  rs3: RS;  x3: INTEGER;  rc: RC;  x4: INTEGER;
    rd: RD;  x5: INTEGER;
  END;

CONST
  call = All {
    x0 := 10, ra := RA {TRUE, LAST (INTEGER)},
    x1 := 11, rb := RB {LAST (INTEGER), TRUE},
    x2 := 12, rs1 := RS {TRUE, -1}, rs2 := RS {FALSE, -16_4000000000000000},
              rs3 := RS {TRUE, 16_3FFFFFFFFFFFFFFF},
    x3 := 13, rc := RC {7, 16_1FFFFFFFFFFFFFFF},
    x4 := 14, rd := RD {16_7FFFFFFF, 16_1FFFFFFFF},
    x5 := 15};

VAR
  gall := call;
  gra := RA {TRUE, LAST (INTEGER)};
  grb := RB {LAST (INTEGER), FALSE};
  grs := RS {FALSE, -1};

PROCEDURE Fields (what: TEXT;  READONLY r: All) =
  BEGIN
    Chk (what & " x0", r.x0, 10);
    Chk (what & " RA.a", ORD (r.ra.a), 1);
    Chk (what & " RA.f", r.ra.f, LAST (INTEGER));
    Chk (what & " x1", r.x1, 11);
    Chk (what & " RB.f", r.rb.f, LAST (INTEGER));
    Chk (what & " RB.a", ORD (r.rb.a), 1);
    Chk (what & " x2", r.x2, 12);
    Chk (what & " RS {TRUE, -1}.a", ORD (r.rs1.a), 1);
    Chk (what & " RS {TRUE, -1}.f", r.rs1.f, -1);
    Chk (what & " RS {FALSE, FIRST}.a", ORD (r.rs2.a), 0);
    Chk (what & " RS {FALSE, FIRST}.f", r.rs2.f, -16_4000000000000000);
    Chk (what & " RS {TRUE, LAST}.a", ORD (r.rs3.a), 1);
    Chk (what & " RS {TRUE, LAST}.f", r.rs3.f, 16_3FFFFFFFFFFFFFFF);
    Chk (what & " x3", r.x3, 13);
    Chk (what & " RC.a", r.rc.a, 7);
    Chk (what & " RC.f", r.rc.f, 16_1FFFFFFFFFFFFFFF);
    Chk (what & " x4", r.x4, 14);
    Chk (what & " RD.a", r.rd.a, 16_7FFFFFFF);
    Chk (what & " RD.f", r.rd.f, 16_1FFFFFFFF);
    Chk (what & " x5", r.x5, 15);
  END Fields;

PROCEDURE Run () =
  VAR lall := call;
  BEGIN
    Fields ("global", gall);
    Fields ("local", lall);
    Chk ("global RA.a", ORD (gra.a), 1);
    Chk ("global RA.f", gra.f, LAST (INTEGER));
    Chk ("global RB.f", grb.f, LAST (INTEGER));
    Chk ("global RB.a", ORD (grb.a), 0);
    Chk ("global RS.a", ORD (grs.a), 0);
    Chk ("global RS.f", grs.f, -1);
  END Run;

BEGIN
END Wide.

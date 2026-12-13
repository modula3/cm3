(* Fields and elements at bit positions that are not known until run time:
   elements of packed arrays that are records or arrays themselves, their
   fields and elements, and whole values of them, read and written through
   every form of designator.  Each is checked against a plain copy, and
   against the bytes it is held in: element i of an array is at bit i times
   the element's size and a field at its offset, bits numbered from the
   least significant bit of the first byte on a little-endian target and
   from the most significant on a big-endian one.  No scalar crosses a 32-bit word, so the types are legal on every
   target. *)
UNSAFE MODULE Main;
IMPORT IO, Fmt, Word;

TYPE
  Bit  = BITS 1 FOR BOOLEAN;
  Nib  = BITS 4 FOR [0 .. 15];
  Byte = BITS 8 FOR [0 .. 255];
  S6   = BITS 6 FOR [-32 .. 31];

  R12 = RECORD f: Nib;  g: Byte END;
  A12 = ARRAY [0 .. 1] OF BITS 12 FOR R12;

  R10 = RECORD n: Nib;  s: S6 END;
  A10 = ARRAY [0 .. 2] OF BITS 10 FOR R10;

  V63 = BITS 63 FOR ARRAY [0 .. 62] OF Bit;      (* nine bytes, off a byte *)
  A63 = ARRAY [0 .. 7] OF V63;

  V68 = BITS 68 FOR ARRAY [0 .. 16] OF Nib;      (* more than a word *)
  A68 = ARRAY [0 .. 4] OF V68;

  Row = BITS 12 FOR ARRAY [0 .. 2] OF Nib;
  Out = RECORD pad: Nib;  rows: BITS 24 FOR ARRAY [0 .. 1] OF Row;  tail: Nib END;
  AO  = ARRAY [0 .. 3] OF BITS 36 FOR Out;

  (* the arrays of records again, at bit offsets in a record *)
  Sh  = RECORD
          p: Nib;  b12: BITS 24 FOR A12;  q: Nib;
          b10: BITS 30 FOR A10;  z: BITS 2 FOR [0 .. 3];
        END;
  ASh = ARRAY [0 .. 2] OF Sh;

  Box = RECORD
    pre: Byte;
    a12: A12;  m1: Byte;
    a10: A10;  m2: Byte;
    a63: A63;  m3: Byte;
    a68: A68;  m4: Byte;
    ao : AO;   m5: Byte;
    sh : ASh;  post: Byte;
  END;

VAR
  box: Box;
  hp := NEW (REF Box);
  s12f, s12g: ARRAY [0 .. 1] OF INTEGER;
  s10n, s10s: ARRAY [0 .. 2] OF INTEGER;
  s63: ARRAY [0 .. 7], [0 .. 62] OF BOOLEAN;
  s68: ARRAY [0 .. 4], [0 .. 16] OF INTEGER;
  sop, sot: ARRAY [0 .. 3] OF INTEGER;
  sor: ARRAY [0 .. 3], [0 .. 1], [0 .. 2] OF INTEGER;
  t12f, t12g: ARRAY [0 .. 2], [0 .. 1] OF INTEGER;
  t10n, t10s: ARRAY [0 .. 2], [0 .. 2] OF INTEGER;
  shp, shq, shz: ARRAY [0 .. 2] OF INTEGER;
  seed: INTEGER;
  errs, sum: INTEGER;
  big: BOOLEAN;  (* the target is big-endian *)

PROCEDURE Rnd (n: INTEGER): INTEGER =
  BEGIN
    seed := (seed * 25173 + 13849) MOD 65536;
    RETURN (seed DIV 16) MOD n;
  END Rnd;

PROCEDURE Is (got, want: INTEGER) =
  BEGIN
    IF got # want THEN INC (errs) END;
    sum := (sum * 31 + got) MOD 1000003;
  END Is;

PROCEDURE Raw (a: ADDRESS;  pos, width: INTEGER): INTEGER =
  VAR v := 0;  p: UNTRACED REF [0 .. 255];
  BEGIN
    IF big THEN
      FOR k := 0 TO width - 1 DO
        p := a + (pos + k) DIV 8;
        v := v * 2 + Word.Extract (p^, 7 - (pos + k) MOD 8, 1);
      END;
    ELSE
      FOR k := width - 1 TO 0 BY -1 DO
        p := a + (pos + k) DIV 8;
        v := v * 2 + Word.Extract (p^, (pos + k) MOD 8, 1);
      END;
    END;
    RETURN v;
  END Raw;

PROCEDURE Get12 (READONLY a: A12;  i: INTEGER): INTEGER =
  BEGIN
    RETURN a[i].g * 16 + a[i].f;
  END Get12;

PROCEDURE Bump (VAR b: Box;  i, r: INTEGER): INTEGER =
  BEGIN
    WITH x = b.ao[i].rows[r] DO
      PROCEDURE Up (c: INTEGER) =
        BEGIN
          x[c] := (x[c] + 1) MOD 16;
        END Up;
      BEGIN
        Up (1);  Up (2);
        RETURN x[1] + x[2];
      END;
    END;
  END Bump;

PROCEDURE Step (VAR b: Box) =
  VAR i, j, k, m, r, s, c, v: INTEGER;  t12: R12;  t63: V63;  t68: V68;
  BEGIN
    CASE Rnd (18) OF
    | 0 => i := Rnd (2);  v := Rnd (16);  b.a12[i].f := v;  s12f[i] := v;
           v := Rnd (256);  b.a12[i].g := v;  s12g[i] := v;
    | 1 => i := Rnd (2);
           IF s12g[i] < 255 THEN INC (b.a12[i].g);  INC (s12g[i]) END;
           IF s12f[i] > 0 THEN DEC (b.a12[i].f);  DEC (s12f[i]) END;
    | 2 => i := Rnd (2);  j := Rnd (2);
           IF Rnd (2) = 0 THEN
             b.a12[i] := b.a12[j];
           ELSE
             t12 := b.a12[j];  b.a12[i] := t12;
           END;
           s12f[i] := s12f[j];  s12g[i] := s12g[j];
    | 3 => i := Rnd (3);  v := Rnd (64) - 32;  b.a10[i].s := v;  s10s[i] := v;
           v := Rnd (16);  b.a10[i].n := v;  s10n[i] := v;
    | 4 => i := Rnd (3);
           WITH x = b.a10[i].s DO
             IF x < 31 THEN INC (x);  INC (s10s[i]) END;
           END;
           WITH e = b.a10[i] DO
             IF e.s > -32 AND e.n < 15 THEN
               DEC (e.s, 1);  DEC (s10s[i]);  INC (e.n);  INC (s10n[i]);
             END;
           END;
    | 5 => i := Rnd (8);  j := Rnd (63);  b.a63[i][j] := Rnd (2) = 1;
           s63[i][j] := b.a63[i][j];
    | 6 => i := Rnd (8);  j := Rnd (8);
           IF Rnd (2) = 0 THEN
             b.a63[i] := b.a63[j];
           ELSE
             t63 := b.a63[j];  b.a63[i] := t63;
           END;
           s63[i] := s63[j];
    | 7 => i := Rnd (5);  j := Rnd (17);  v := Rnd (16);  b.a68[i][j] := v;
           s68[i][j] := v;
    | 8 => i := Rnd (5);  j := Rnd (5);
           IF Rnd (2) = 0 THEN
             b.a68[i] := b.a68[j];
           ELSE
             t68 := b.a68[j];  b.a68[i] := t68;
           END;
           s68[i] := s68[j];
    | 9 => i := Rnd (4);  r := Rnd (2);  c := Rnd (3);  v := Rnd (16);
           b.ao[i].rows[r][c] := v;  sor[i][r][c] := v;
           v := Rnd (16);  b.ao[i].pad := v;  sop[i] := v;
           v := Rnd (16);  b.ao[i].tail := v;  sot[i] := v;
    | 10 => i := Rnd (4);  j := Rnd (4);  r := Rnd (2);  s := Rnd (2);
            CASE Rnd (3) OF
            | 0 => b.ao[i].rows[r] := b.ao[j].rows[s];  sor[i][r] := sor[j][s];
            | 1 => b.ao[i].rows := b.ao[j].rows;  sor[i] := sor[j];
            ELSE   b.ao[i] := b.ao[j];  sor[i] := sor[j];  sop[i] := sop[j];
                   sot[i] := sot[j];
            END;
    | 11 => i := Rnd (4);  r := Rnd (2);
            v := Bump (b, i, r);
            sor[i][r][1] := (sor[i][r][1] + 1) MOD 16;
            sor[i][r][2] := (sor[i][r][2] + 1) MOD 16;
            Is (v, sor[i][r][1] + sor[i][r][2]);
    | 12 => i := Rnd (2);  Is (Get12 (b.a12, i), s12g[i] * 16 + s12f[i]);
    | 13 => k := Rnd (3);  i := Rnd (2);  v := Rnd (16);
            b.sh[k].b12[i].f := v;  t12f[k][i] := v;
            v := Rnd (256);  b.sh[k].b12[i].g := v;  t12g[k][i] := v;
            IF t12g[k][1 - i] > 0 THEN
              DEC (b.sh[k].b12[1 - i].g);  DEC (t12g[k][1 - i]);
            END;
    | 14 => k := Rnd (3);  i := Rnd (3);  v := Rnd (64) - 32;
            b.sh[k].b10[i].s := v;  t10s[k][i] := v;
            v := Rnd (16);  b.sh[k].b10[i].n := v;  t10n[k][i] := v;
            WITH x = b.sh[k].b10[(i + 1) MOD 3].s DO
              IF x > -32 THEN DEC (x);  DEC (t10s[k][(i + 1) MOD 3]) END;
            END;
    | 15 => k := Rnd (3);  v := Rnd (16);  b.sh[k].p := v;  shp[k] := v;
            v := Rnd (16);  b.sh[k].q := v;  shq[k] := v;
            v := Rnd (4);  b.sh[k].z := v;  shz[k] := v;
    | 16 => k := Rnd (3);  m := Rnd (3);  i := Rnd (2);  j := Rnd (2);
            CASE Rnd (4) OF
            | 0 => b.sh[k].b12[i] := b.a12[j];
                   t12f[k][i] := s12f[j];  t12g[k][i] := s12g[j];
            | 1 => b.a12[i] := b.sh[k].b12[j];
                   s12f[i] := t12f[k][j];  s12g[i] := t12g[k][j];
            | 2 => b.sh[k].b12 := b.sh[m].b12;
                   t12f[k] := t12f[m];  t12g[k] := t12g[m];
            ELSE   b.sh[k].b12[i] := b.sh[m].b12[j];
                   t12f[k][i] := t12f[m][j];  t12g[k][i] := t12g[m][j];
            END;
    ELSE    k := Rnd (3);  m := Rnd (3);  i := Rnd (3);  j := Rnd (3);
            CASE Rnd (4) OF
            | 0 => b.sh[k].b10 := b.a10;  t10n[k] := s10n;  t10s[k] := s10s;
            | 1 => b.a10 := b.sh[k].b10;  s10n := t10n[k];  s10s := t10s[k];
            | 2 => b.sh[k] := b.sh[m];
                   t12f[k] := t12f[m];  t12g[k] := t12g[m];
                   t10n[k] := t10n[m];  t10s[k] := t10s[m];
                   shp[k] := shp[m];  shq[k] := shq[m];  shz[k] := shz[m];
            ELSE   b.sh[k].b10[i] := b.a10[j];
                   t10n[k][i] := s10n[j];  t10s[k][i] := s10s[j];
            END;
    END;
  END Step;

PROCEDURE Check (READONLY b: Box) =
  VAR a: ADDRESS;
  BEGIN
    FOR i := 0 TO 1 DO Is (b.a12[i].f, s12f[i]);  Is (b.a12[i].g, s12g[i]) END;
    FOR i := 0 TO 2 DO Is (b.a10[i].n, s10n[i]);  Is (b.a10[i].s, s10s[i]) END;
    FOR i := 0 TO 7 DO
      FOR j := 0 TO 62 DO Is (ORD (b.a63[i][j]), ORD (s63[i][j])) END;
    END;
    FOR i := 0 TO 4 DO
      FOR j := 0 TO 16 DO Is (b.a68[i][j], s68[i][j]) END;
    END;
    FOR i := 0 TO 3 DO
      Is (b.ao[i].pad, sop[i]);  Is (b.ao[i].tail, sot[i]);
      FOR r := 0 TO 1 DO
        FOR c := 0 TO 2 DO Is (b.ao[i].rows[r][c], sor[i][r][c]) END;
      END;
    END;
    FOR k := 0 TO 2 DO
      Is (b.sh[k].p, shp[k]);  Is (b.sh[k].q, shq[k]);  Is (b.sh[k].z, shz[k]);
      FOR i := 0 TO 1 DO
        Is (b.sh[k].b12[i].f, t12f[k][i]);  Is (b.sh[k].b12[i].g, t12g[k][i]);
      END;
      FOR i := 0 TO 2 DO
        Is (b.sh[k].b10[i].n, t10n[k][i]);  Is (b.sh[k].b10[i].s, t10s[k][i]);
      END;
    END;
    (* the bytes *)
    a := ADR (b.a12);
    FOR i := 0 TO 1 DO
      Is (Raw (a, 12 * i, 4), s12f[i]);  Is (Raw (a, 12 * i + 4, 8), s12g[i]);
    END;
    a := ADR (b.a10);
    FOR i := 0 TO 2 DO
      Is (Raw (a, 10 * i, 4), s10n[i]);
      Is (Raw (a, 10 * i + 4, 6), (s10s[i] + 64) MOD 64);
    END;
    a := ADR (b.a63);
    FOR i := 0 TO 7 DO
      FOR j := 0 TO 62 DO Is (Raw (a, 63 * i + j, 1), ORD (s63[i][j])) END;
    END;
    a := ADR (b.a68);
    FOR i := 0 TO 4 DO
      FOR j := 0 TO 16 DO Is (Raw (a, 68 * i + 4 * j, 4), s68[i][j]) END;
    END;
    a := ADR (b.ao);
    FOR i := 0 TO 3 DO
      Is (Raw (a, 36 * i, 4), sop[i]);  Is (Raw (a, 36 * i + 28, 4), sot[i]);
      FOR r := 0 TO 1 DO
        FOR c := 0 TO 2 DO
          Is (Raw (a, 36 * i + 4 + 12 * r + 4 * c, 4), sor[i][r][c]);
        END;
      END;
    END;
    a := ADR (b.sh);
    FOR k := 0 TO 2 DO
      Is (Raw (a, 64 * k, 4), shp[k]);  Is (Raw (a, 64 * k + 28, 4), shq[k]);
      Is (Raw (a, 64 * k + 62, 2), shz[k]);
      FOR i := 0 TO 1 DO
        Is (Raw (a, 64 * k + 4 + 12 * i, 4), t12f[k][i]);
        Is (Raw (a, 64 * k + 8 + 12 * i, 8), t12g[k][i]);
      END;
      FOR i := 0 TO 2 DO
        Is (Raw (a, 64 * k + 32 + 10 * i, 4), t10n[k][i]);
        Is (Raw (a, 64 * k + 36 + 10 * i, 6), (t10s[k][i] + 64) MOD 64);
      END;
    END;
    Is (b.pre, 16_A5);  Is (b.m1, 16_5A);  Is (b.m2, 16_C3);  Is (b.m3, 16_3C);
    Is (b.m4, 16_96);  Is (b.m5, 16_0F);  Is (b.post, 16_69);
  END Check;

PROCEDURE Run (VAR b: Box;  name: TEXT) =
  BEGIN
    seed := 4711;  errs := 0;  sum := 0;
    FOR i := 0 TO 1 DO s12f[i] := 0;  s12g[i] := 0 END;
    FOR i := 0 TO 2 DO s10n[i] := 0;  s10s[i] := 0 END;
    FOR i := 0 TO 7 DO FOR j := 0 TO 62 DO s63[i][j] := FALSE END END;
    FOR i := 0 TO 4 DO FOR j := 0 TO 16 DO s68[i][j] := 0 END END;
    FOR i := 0 TO 3 DO
      sop[i] := 0;  sot[i] := 0;
      FOR r := 0 TO 1 DO FOR c := 0 TO 2 DO sor[i][r][c] := 0 END END;
    END;
    FOR k := 0 TO 2 DO
      shp[k] := 0;  shq[k] := 0;  shz[k] := 0;
      FOR i := 0 TO 1 DO t12f[k][i] := 0;  t12g[k][i] := 0 END;
      FOR i := 0 TO 2 DO t10n[k][i] := 0;  t10s[k][i] := 0 END;
    END;
    b.pre := 16_A5;  b.m1 := 16_5A;  b.m2 := 16_C3;  b.m3 := 16_3C;
    b.m4 := 16_96;  b.m5 := 16_0F;  b.post := 16_69;
    FOR n := 1 TO 30000 DO
      Step (b);
      IF n MOD 500 = 0 THEN Check (b) END;
    END;
    Check (b);
    IO.Put (name & ": " & Fmt.Int (errs) & " wrong, sum " & Fmt.Int (sum) & "\n");
  END Run;

VAR one := 1;
BEGIN
  big := LOOPHOLE (ADR (one), UNTRACED REF [0 .. 255])^ = 0;
  Run (box, "global");
  Run (hp^, "heap");
END Main.

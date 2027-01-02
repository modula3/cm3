INTERFACE Consts;

TYPE
  Pt = RECORD x, y: INTEGER END;
  Packed = RECORD a: BITS 3 FOR [0..7];  b: BITS 13 FOR [0..8191];  t: TEXT END;

CONST
  Here = Pt {3, 4};
  Bits = Packed {5, 4097, "bits"};

END Consts.

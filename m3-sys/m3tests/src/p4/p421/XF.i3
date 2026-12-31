INTERFACE XF;

IMPORT X;

(* X.T's layout: a unit that imports this interface sees it; any other unit
   finds it only through XF's link information ("magic"). *)
REVEAL X.T = BRANDED "p421 X.T" OBJECT a, b: INTEGER END;

END XF.

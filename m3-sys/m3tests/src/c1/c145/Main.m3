(* WinUser.NMHDR is the size of three addresses: a window handle, an id the
   size of a pointer, and a 32-bit code padded to a pointer.  It was
   declared BITS (BITSIZE (ADDRESS) * 3 * 8) FOR RECORD ..., eight times
   that, so every record that begins with one (WinCommCtrl.NMCUSTOMDRAW,
   WinListView's notifications) was 21 addresses too big, with its other
   fields that much too far along.

   Checked when this is compiled: each type below is INTEGER packed into
   its own size if the condition holds and into no bits, an error, if not.
   (The Win32 interfaces are declared for every target, but a program that
   imports them links only on Windows.) *)
MODULE Main;
IMPORT WinUser, WinCommCtrl;

CONST
  A = BYTESIZE (ADDRESS);
  W = BITSIZE (INTEGER);

TYPE
  HeaderIsThreeAddresses
    = BITS W * ORD (BYTESIZE (WinUser.NMHDR) = 3 * A) FOR INTEGER;
  DrawIsNotMuchMore
    = BITS W * ORD (BYTESIZE (WinCommCtrl.NMCUSTOMDRAW) <= 12 * A) FOR INTEGER;

VAR h: HeaderIsThreeAddresses;  d: DrawIsNotMuchMore;

BEGIN
  h := 0;  d := h;
END Main.

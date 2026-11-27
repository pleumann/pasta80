(* ===================================================================== *)
(* === MSX terminal support ============================================ *)
(* ===================================================================== *)

(* Screen control for the MSX console. Most escape sequences are the same
   as VT52, the exceptions are cursor visibility (ESC x/y), colors (BIOS)
   and inverse display (not available). Needs bdos.pas for ConOut/__puts. *)

{$l msxterm.asm }

(**
 * Returns the width of the screen in characters, as set by the WIDTH or
 * MODE command (system variable LINLEN).
 *)
function ScreenWidth: Integer; register; inline
(
  $2a / >$f3b0 /  (* ld   hl,(LINLEN) *)
  $26 / 0         (* ld   h,0         *)
);

(**
 * Returns the height of the screen in characters.
 *)
function ScreenHeight: Integer; register; inline
(
  $21 / >24   (* ld   hl,24   *)
);

(**
 * Sets the width of the screen in characters, like the WIDTH or MODE command
 * does. Valid values are 1..40, or 1..80 for the MSX2 target running on an
 * MSX2 or newer (which switches to the 80 column text mode then). Clears the
 * screen. The width is not restored when the program ends.
 *)
{$ifdef SYS_MSX2}
procedure SetScreenWidth(Width: Integer); register; external '__setwidth80';
{$else}
procedure SetScreenWidth(Width: Integer); register; external '__setwidth';
{$endif}


(**
 * Clears the screen. Uses the most recently defined text color and
 * background for the attribute area.
 *)
procedure ClrScr; register;                 external '__clrscr';

(**
 * Moves the the cursor (aka printing position) to a given location. Note
 * that Pascal expects the screen column (X) first, followed by the screen
 * row (Y).
 *)
procedure GotoXY(X, Y: Integer); register;  external '__gotoxy';

(**
 * Shows the cursor.
 *)
procedure CursorOn; register;               external '__cursor_on';

(**
 * Hides the cursor.
 *)
procedure CursorOff; register;              external '__cursor_off';

(**
 * Clear everything from the current cursor position to the end of the
 * line.
 *)
procedure ClrEol; register; inline
(
  $3e / 27 /                  (* ld   a,27      *)
  $cd / ConOut /              (* call ConOut    *)
  $3e / 'K' /                 (* ld   a,'K'     *)
  $cd / ConOut                (* call ConOut    *)
);

(**
 * Clear everything from the current cursor position to the end of the
 * screen.
 *)
procedure ClrEos; register; inline
(
  $3e / 27 /                  (* ld   a,27      *)
  $cd / ConOut /              (* call ConOut    *)
  $3e / 'J' /                 (* ld   a,'J'     *)
  $cd / ConOut                (* call ConOut    *)
);

(**
 * Inserts an empty line at the current cursor position, scrolling
 * everything that follows down.
 *)
procedure InsLine; register; inline
(
  $3e / 27 /                  (* ld   a,27      *)
  $cd / ConOut /              (* call ConOut    *)
  $3e / 'L' /                 (* ld   a,'L'     *)
  $cd / ConOut                (* call ConOut    *)
);

(**
 * Deletes a line at the current cursor position, scrolling everything that
 * follows up.
 *)
procedure DelLine; register; inline
(
  $3e / 27 /                  (* ld   a,27      *)
  $cd / ConOut /              (* call ConOut    *)
  $3e / 'M' /                 (* ld   a,'M'     *)
  $cd / ConOut                (* call ConOut    *)
);

(**
 * Sets the text color (0..15). In text mode this affects the whole screen.
 *)
procedure TextColor(I: Integer); register;      external '__textfg';

(**
 * Sets the text background (0..15). In text mode this affects the whole
 * screen.
 *)
procedure TextBackground(I: Integer); register; external '__textbg';

(**
 * Sets the video to "high", whatever that is supposed be. Currently a
 * no-op and just defined to allow other code to build.
 *)
procedure HighVideo; register; inline
(
  (* TODO implement me! *)
);

(**
 * Sets the video to "low", whatever that is supposed be. Currently a
 * no-op and just defined to allow other code to build.
 *)
procedure LowVideo; register; inline
(
  (* TODO implement me! *)
);

(**
 * Sets the video to "norm", whatever that is supposed be. Currently a
 * no-op and just defined to allow other code to build.
 *)
procedure NormVideo; register; inline
(
  (* TODO implement me! *)
);

(**
 * Activates inverse display. Not available on the MSX, so a no-op that is
 * just defined to allow other code to build.
 *)
procedure InverseOn; register; inline
(
);

(**
 * Deactivates inverse display. Not available on the MSX, so a no-op that
 * is just defined to allow other code to build.
 *)
procedure InverseOff; register; inline
(
);

(* ===================================================================== *)
(* === VT52 terminal support =========================================== *)
(* ===================================================================== *)

(* Screen control for an 80x24 VT52 terminal, written to the console via
   ConOut. Needs a platform layer that provides ConOut/__puts. *)

{$l vt52.asm    }

(**
 * Returns the width of the terminal in characters.
 *)
function ScreenWidth: Integer; register; inline
(
  $21 / >80   (* ld   hl,80   *)
);

(**
 * Returns the height of the terminal in characters.
 *)
function ScreenHeight: Integer; register; inline
(
  $21 / >24   (* ld   hl,24   *)
);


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
 * Sets the text color (0..7).
 *)
procedure TextColor(I: Integer); register;      external '__textfg';

(**
 * Sets the text background (0..7).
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
 * Activates inverse display.
 *)
procedure InverseOn;
begin
  Write(#27'p');
end;

(**
 * Deactivates inverse display.
 *)
procedure InverseOff;
begin
  Write(#27'q');
end;

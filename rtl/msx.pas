(* ===================================================================== *)
(* === MSX run-time library ============================================ *)
(* ===================================================================== *)

{$i system.pas  }
{$i bdos.pas    }
{$i msxterm.pas }

{$l msx.asm     }

(* --------------------------------------------------------------------- *)
(* --- MSX specifics --------------------------------------------------- *)
(* --------------------------------------------------------------------- *)

(**
 * Returns True if the machine runs at 50 Hz, False if at 60 Hz.
 *)
function Is50Hz: Boolean; register; external '__msx_50hz';

(**
 * Waits for the given interval in milliseconds. Counts the system timer
 * JIFFY, so the resolution is 20 ms (50 Hz) or 16.7 ms (60 Hz).
 *)
procedure Delay(Duration: Integer);
var
  Jiffy: Integer absolute $fc9e;
  Start, Ticks: Integer;
begin
  if Duration <= 0 then Exit;

  if Is50Hz then
    Ticks := Duration div 20
  else
    Ticks := Duration div 50 * 3 + Duration mod 50 * 3 div 50;

  Start := Jiffy;
  while Jiffy - Start < Ticks do;
end;

end.

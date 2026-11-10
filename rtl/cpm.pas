(* ===================================================================== *)
(* === CP/M run-time library =========================================== *)
(* ===================================================================== *)

{$i system.pas  }
{$i bdos.pas    }
{$i vt52.pas    }

(* --------------------------------------------------------------------- *)
(* --- CP/M 3 specifics ------------------------------------------------ *)
(* --------------------------------------------------------------------- *)

(**
 * Waits for the given interval in milliseconds. Assumes a CP/M platform
 * with BDOS call 141 (i.e. normally CP/M 3, but tnylpo has this as an
 * extension) and a "tick" value of 20 ms (which is the case for both the
 * Spectrum Next's CP/M and tnylpo).
 *)
procedure Delay(Duration: Integer);
var
  A: Byte;
begin
  A := BDos(141, Duration div 20);
end;

end.

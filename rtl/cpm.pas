(* ===================================================================== *)
(* === CP/M run-time library =========================================== *)
(* ===================================================================== *)

(* Serves both --cpm (CP/M 2.2, runs on CP/M 3, too) and --cpm3 (needs
   CP/M 3, defines SYS_CPM3). The terminal is a VT52 unless --vt100 is
   given. *)

{$i system.pas  }
{$i bdos.pas    }

{$ifdef OPT_VT100}
{$i vt100.pas   }
{$else}
{$i vt52.pas    }
{$endif}

(* --------------------------------------------------------------------- *)
(* --- Timing ---------------------------------------------------------- *)
(* --------------------------------------------------------------------- *)

{$ifdef SYS_CPM3}

(**
 * Waits for the given interval in milliseconds. Uses BDOS call 141, which
 * CP/M 3 has (tnylpo has it as an extension), and assumes a "tick" value of
 * 20 ms (which is the case for both the Spectrum Next's CP/M and tnylpo).
 *)
procedure Delay(Duration: Integer);
var
  A: Byte;
begin
  A := BDos(141, Duration div 20);
end;

{$else}

(**
 * Waits for the given interval in milliseconds. CP/M 2.2 has no timer, so
 * this is a busy loop, like in Turbo Pascal 3. It assumes a Z80 running at
 * 4 MHz. Negative values don't wait at all.
 *)
procedure Delay(Duration: Integer); register; external '__delay';

{$endif}

end.

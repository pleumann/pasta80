(**
 * Prints colored text at random locations.
 *)
program Crt;

var
  I, Y, X, Z, F, B: Integer;

begin
  ClrScr;
  I := 0;
  while I < 10000 do
  begin
    X := 1 + Random(ScreenWidth - 10);  (* Keep the last column free, so *)
                                        (* the bottom line doesn't scroll. *)
    Y := 1 + Random(ScreenHeight);
    GotoXY(X,Y);
    {$ifndef SYS_MSX}       (* Colors apply to the whole screen on MSX. *)
    repeat
      F := Random(8);
      B := Random(8);
    until F <> B;
    TextColor(F);
    TextBackground(B);
    {$endif}
    Write('* Pascal *');
    I := I + 1;
  end;
end.

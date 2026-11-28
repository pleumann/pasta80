(**
 * Prints a hex-dump of a given file. Name is passed on the command line.
 *)
program HexDump;

{$ifndef SYS_CPM}
  {$ifndef SYS_AGON}
    {$error Agon, CP/M, or MSX required.}
  {$endif}
{$endif}

{$u+}

function HexStr(Value: Integer; Digits: Integer): String;
const
  Hex: String = '0123456789ABCDEF';
var
  S: String;
begin
  S := '';

  while (Value <> 0) or (Digits <> 0) do
  begin
    S := Hex[1 + Value mod 16] + S;
    Value := Value div 16;
    Digits := Digits - 1;
  end;

  HexStr := S;
end;

var
  T: Text;
  I: Integer;
  C: Char;
  S: String;
begin
  if ParamCount = 0 then
  begin
    WriteLn('File name missing.');
    Halt(1);
  end;

  Assign(T, ParamStr(1));
  Reset(T);

  I := 0;
  S := '';

  (* 8 bytes per line, grouped in pairs like xxd does, so a line takes 35
     characters and fits even narrow screens (MSX has 37 by default). *)
  repeat
    Read(T, C);
    if I mod 8 = 0 then Write(HexStr(I, 4), ':');
    if I mod 2 = 0 then Write(' ');
    Write(HexStr(Ord(C), 2));
    if (C >= ' ') and (C <= '~') then
      S := S + C
    else
      S := S + '.';
    I := I + 1;

    if I mod 8 = 0 then
    begin
      WriteLn('  ', S);
      S := '';
    end;
  until C = #26;

  if I mod 8 <> 0 then
  begin
    while I mod 8 <> 0 do
    begin
      if I mod 2 = 0 then Write(' ');
      Write('  ');
      Inc(I);
    end;
    WriteLn('  ', S);
  end;

  Close(T);
end.
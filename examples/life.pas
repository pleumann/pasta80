(**
 * Game of life.
 *)
program Life;

const
  Width    = 32;
  Height   = 20;
  Percent  = 20;

var
  Map: array[0..1] of array[0..19] of array[0..31] of Byte;
  This, Next, Cycle, Live, Margin, CursorX, CursorY: Integer;
  Cell: string[2];
  Cursor: string[2];
  Full: string[2];
  C: Char;
  Paused: Boolean;

{$ifdef SYS_MSX}
const
  Colors: array[0..5] of Integer = (Blue, Red, Magenta, Green, Cyan, Yellow);
{$endif}

procedure Paint;
var
  X, Y, Color: Integer;
begin
  Color := 1 + (Cycle Mod 6);
  for Y := 0 to Height - 1 do
  begin
    GotoXY(Margin, 1 + Y);
    for X := 0 to Width - 1 do
      begin
        {$ifdef SYS_MSX}      (* Colors apply to the whole screen on MSX. *)
        if (X = CursorX) and (Y = CursorY) then Write(Cursor)
        else if Map[This][Y][X] = 1 then Write(Full)
        else Write(Cell);
        {$else}
        if Map[This][Y][X] = 1 then TextBackground(Color);
        if (X = CursorX) and (Y = CursorY) then Write(Cursor) else Write(Cell);
        TextBackground(Black);
        {$endif}
      end;
  end;
end;

function Alive(X,Y: Integer): Boolean;
var
  L, R, U, D, Count: Integer;
begin
  if X = 0 then L := Width - 1 else L := X - 1;
  if Y = 0 then U := Height - 1 else U := Y - 1;

  if X = Width-1 then R := 0 else R := X + 1;
  if Y = Height-1 then D := 0 else D := Y + 1;

  Count := Map[This][U][L] + Map[This][U][X] + Map[This][U][R]
         + Map[This][Y][L]                   + Map[This][Y][R]
         + Map[This][D][L] + Map[This][D][X] + Map[This][D][R];

  Alive := (Map[This][Y][X] = 1) and (Count=2) or (Count=3);
end;

procedure Think;
var
  X, Y, Temp: Integer;
begin
  Live := 0;

  for Y := 0 to Height - 1 do
    for X := 0 to Width  - 1 do
      if Alive(X, Y) then
      begin
        Map[Next][Y][X] := 1;
        Live := Live + 1;
      end
      else
        Map[Next][Y][X] := 0;

  Temp := This; This := Next; Next := Temp;
end;

procedure Setup;
var
  X, Y: Integer;
begin
  if ScreenWidth < 2 * Width then
  begin
    Cell := ' ';
    Full := '#';
    Cursor := 'O';
    Margin := 1 + (ScreenWidth - Width) div 2;
  end
  else
  begin
    Cell := '  ';
    Full := '##';
    Cursor := '[]';
    Margin := 8;
  end;

  Live := 0; This := 0; Next := 1;
  CursorX := Width div 2; CursorY := Height div 2;

  for Y := 0 to Height - 1 do
    for X := 0 to Width - 1 do
      if Random(100) < Percent then
      begin
        Map[This][Y][X] := 1;
        Inc(Live);
      end
      else
        Map[This][Y][X] := 0
end;

begin
  CursorOff;

  {$ifdef SYS_ZX}
  Border(Black);
  {$endif}

  TextBackground(Black);
  ClrScr;
  Randomize;
  Setup;

  Paused := False;

  while True do
  begin
    if (KeyPressed) then
    case ReadKey of
      'a': CursorX := (CursorX + Width - 1) mod Width;
      's': CursorY := (CursorY + 1) mod Height;
      'd': CursorX := (CursorX + 1) mod Width;
      'w': CursorY := (CursorY + Height - 1) mod Height;
      'p': Paused := not Paused;
      't', ' ': Map[This][CursorY][CursorX] := 1 - Map[This][CursorY][CursorX];
      'q': break;
    end;

    {$ifdef SYS_MSX}
    TextColor(Colors[Cycle mod 6]);
    {$endif}
    Paint;
    {$ifndef SYS_MSX}
    TextBackground(White);
    TextColor(Black);
    {$endif}
    GotoXY(Margin, 22);

    if ScreenWidth < 2 * Width then
      Write(' C: ', Cycle:3, ' L: ', Live:3, ' wasd/p/t/q')
    else
      Write(' Cycle: ', Cycle:5,'  Alive: ', Live:3, ' Keys: wasd/p/t/q ':38);

    {$ifndef SYS_MSX}
    TextBackground(Black);
    TextColor(White);
    {$endif}

    if not Paused then 
    begin
      Inc(Cycle);
      Think;
    end;
  end;

  CursorOn;
end.
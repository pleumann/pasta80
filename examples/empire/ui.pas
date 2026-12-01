const
  BottomPaneRows = 3;
  DetailsWidth = 12;
  MaxMessages = 23;

type
  Str80 = String[80];

var
  TopH, SplitCol, SplitRow, SelectedPlanet: Integer;
  InputActive, MessagesOpen, OverlapFleetOn: Boolean;
  InputPrompt, InputBuf: String;
  LastStardate: Str16;
  LastBlinkTime: Real;
  MsgLog: array[1..MaxMessages] of Str80;
  MsgColor: array[1..MaxMessages] of Integer;
  MsgHead, MsgCount: Integer;

procedure InitUI;
begin
  TopH := ScreenHeight - BottomPaneRows - 1;
  SplitCol := ScreenWidth - DetailsWidth;
  SplitRow := TopH + 1;
  SelectedPlanet := 1;
  InputActive := False;
  MessagesOpen := False;
  OverlapFleetOn := True;
  InputPrompt := '';
  InputBuf := '';
  LastStardate := '';
  LastBlinkTime := CurrentTime;
  MsgHead := 0;
  MsgCount := 0;
end;

procedure FocusInput;
begin
  if InputActive then
    GotoXY(1 + Length(InputPrompt) + Length(InputBuf), SplitRow + 3)
  else
    GotoXY(1, SplitRow + 3);
end;

function OwnerColor(OwnerId: Integer): Integer;
begin
  case OwnerId of
    1: OwnerColor := Cyan;
    2: OwnerColor := Red;
  else
    OwnerColor := Green;
  end;
end;

procedure SetOwnerColor(OwnerId: Integer);
begin
  TextColor(OwnerColor(OwnerId));
end;

procedure SetMsgColor(Tag: Integer);
begin
  if Tag < 0 then
    TextColor(White)
  else
    SetOwnerColor(Tag);
end;

procedure RenderHorizDivider;
var
  X: Integer;
begin
  GotoXY(1, SplitRow);
  for X := 1 to ScreenWidth do
    if X = SplitCol then
      Write('+')
    else
      Write('-');
end;

procedure RenderLines;
var
  Y: Integer;
begin
  TextColor(White);
  ClrScr;

  for Y := 1 to ScreenHeight do
  begin
    GotoXY(SplitCol, Y);
    Write('|');
  end;

  RenderHorizDivider;
end;

function StarScreenX(PX: Integer): Integer;
begin
  StarScreenX := 1 + (PX * (SplitCol - 4)) div (GridW - 1);
end;

function StarScreenY(PY: Integer): Integer;
begin
  StarScreenY := 1 + (PY * (TopH - 1)) div (GridH - 1);
end;

function PlanetChar(var P: PlanetRec): Char;
var
  Ch: Char;
begin
  case P.Owner of
    1: Ch := 'p';
    2: Ch := 'c';
  else
    Ch := 'n';
  end;
  if P.Production >= 4 then
    Ch := UpCase(Ch);
  PlanetChar := Ch;
end;

procedure RenderPlanet(I: Integer);
begin
  if MessagesOpen then
    Exit;
  GotoXY(StarScreenX(Planets[I].X), StarScreenY(Planets[I].Y));
  if I = SelectedPlanet then
  begin
    TextBackground(OwnerColor(Planets[I].Owner));
    TextColor(Black);
  end
  else
    SetOwnerColor(Planets[I].Owner);
  Write(PlanetChar(Planets[I]), I);
  if I = SelectedPlanet then
    TextBackground(Black);
  TextColor(White);
end;

procedure RenderStarChart;
var
  I: Integer;
begin
  for I := 1 to PlanetCount do
    RenderPlanet(I);
end;

function PlanetLabelWidth(PlanetId: Integer): Integer;
begin
  if PlanetId < 10 then
    PlanetLabelWidth := 2
  else
    PlanetLabelWidth := 3;
end;

function PlanetAtCell(X, Y: Integer): Integer;
var
  I, PX, PY: Integer;
begin
  PlanetAtCell := 0;
  for I := 1 to PlanetCount do
  begin
    PY := StarScreenY(Planets[I].Y);
    if Y = PY then
    begin
      PX := StarScreenX(Planets[I].X);
      if (X >= PX) and (X < PX + PlanetLabelWidth(I)) then
      begin
        PlanetAtCell := I;
        Exit;
      end;
    end;
  end;
end;

function IsFleetVisible(Slot: Integer): Boolean;
begin
  IsFleetVisible := (Fleets[Slot].State < 3) and ((Difficulty = 0) or (Fleets[Slot].Owner = 1) or (Fleets[Slot].State >= 1));
end;

function FleetAtCell(X, Y, SkipSlot: Integer): Integer;
var
  I: Integer;
begin
  FleetAtCell := 0;
  for I := 1 to FleetCount do
    if (I <> SkipSlot) and IsFleetVisible(I) and (Fleets[I].SX = X) and (Fleets[I].SY = Y) then
    begin
      FleetAtCell := I;
      Exit;
    end;
end;

function FleetGlyph(Slot: Integer): Char;
var
  S: Real;
  Tier: Integer;
  Glyphs: Str16;
begin
  if (Difficulty > 0) and (Fleets[Slot].Owner <> 1) and (Fleets[Slot].State < 2) then
    FleetGlyph := '?'
  else
  begin
    S := Fleets[Slot].Ships;
    if S >= 1024 then
      Tier := 3
    else if S >= 256 then
      Tier := 2
    else
      Tier := 1;
    if Fleets[Slot].Owner = 1 then
      Glyphs := 'oO@'
    else
      Glyphs := '+*#';
    FleetGlyph := Glyphs[Tier];
  end;
end;

procedure DrawFleet(Slot: Integer);
begin
  if MessagesOpen or (Fleets[Slot].SX <= 0) then
    Exit;
  if (not OverlapFleetOn) and (PlanetAtCell(Fleets[Slot].SX, Fleets[Slot].SY) > 0) then
    Exit;
  GotoXY(Fleets[Slot].SX, Fleets[Slot].SY);
  SetOwnerColor(Fleets[Slot].Owner);
  Write(FleetGlyph(Slot));
  TextColor(White);
  FocusInput;
end;

procedure RestorePlanet(P, SkipSlot: Integer);
var
  I: Integer;
begin
  RenderPlanet(P);
  if OverlapFleetOn then
    for I := 1 to FleetCount do
      if (I <> SkipSlot) and IsFleetVisible(I) and (PlanetAtCell(Fleets[I].SX, Fleets[I].SY) = P) then
        DrawFleet(I);
  FocusInput;
end;

procedure EraseFleet(Slot: Integer);
var
  P, Other: Integer;
begin
  if MessagesOpen or (Fleets[Slot].SX <= 0) then
    Exit;
  Other := FleetAtCell(Fleets[Slot].SX, Fleets[Slot].SY, Slot);
  P := PlanetAtCell(Fleets[Slot].SX, Fleets[Slot].SY);
  if Other > 0 then
  begin
    if (P = 0) or OverlapFleetOn then
      DrawFleet(Other);
  end
  else if P > 0 then
    RestorePlanet(P, Slot)
  else
  begin
    GotoXY(Fleets[Slot].SX, Fleets[Slot].SY);
    Write(' ');
    FocusInput;
  end;
end;

procedure UpdateFleetBlink;
var
  I, P: Integer;
  Changed: Boolean;
begin
  if CurrentTime - LastBlinkTime < 0.5 then
    Exit;
  LastBlinkTime := CurrentTime;
  OverlapFleetOn := not OverlapFleetOn;
  if MessagesOpen then
    Exit;
  Changed := False;
  for I := 1 to FleetCount do
    if (Fleets[I].SX > 0) and IsFleetVisible(I) then
    begin
      P := PlanetAtCell(Fleets[I].SX, Fleets[I].SY);
      if P > 0 then
      begin
        Changed := True;
        if OverlapFleetOn then
          DrawFleet(I)
        else
          RenderPlanet(P);
      end;
    end;
  if Changed then
    FocusInput;
end;

procedure UpdateFleetPos(Slot: Integer);
var
  X0, Y0, X1, Y1, NX, NY: Integer;
  T: Real;
begin
  X0 := StarScreenX(Planets[Fleets[Slot].Source].X);
  Y0 := StarScreenY(Planets[Fleets[Slot].Source].Y);
  X1 := StarScreenX(Planets[Fleets[Slot].Destination].X);
  Y1 := StarScreenY(Planets[Fleets[Slot].Destination].Y);
  T := (CurrentTime - Fleets[Slot].Start) / (Fleets[Slot].Enter - Fleets[Slot].Start);
  if T < 0 then T := 0
  else if T > 1 then T := 1;
  NX := X0 + Round(T * (X1 - X0));
  NY := Y0 + Round(T * (Y1 - Y0));
  if (NX <> Fleets[Slot].SX) or (NY <> Fleets[Slot].SY) then
  begin
    EraseFleet(Slot);
    Fleets[Slot].SX := NX;
    Fleets[Slot].SY := NY;
    DrawFleet(Slot);
  end;
end;

procedure WritePadded(X, Y, W: Integer; S: String);
begin
  GotoXY(X, Y);
  Write(Copy(AlignStr(S, W), 1, W));
end;

procedure WriteRHS(Row: Integer; S: String);
begin
  WritePadded(SplitCol + 1, Row, DetailsWidth - 1, S);
end;

function FormatStardate(T: Real): Str16;
var
  D, Y: Real;
  Yr, Day: Integer;
begin
  D := Int((T + 0.0001) / 9.0) * 9.0;
  Y := Int(D / YearDays);
  Yr := BaseYear + Round(Y);
  Day := 1 + Round(D - Y * YearDays);
  FormatStardate := Int2Str(Yr) + '.' + Int2Str(Day);
end;

function StardateStr: Str16;
begin
  StardateStr := FormatStardate(CurrentTime);
end;

procedure RenderStardate;
var
  S: Str16;
begin
  S := StardateStr;
  if S <> LastStardate then
  begin
    LastStardate := S;
    WriteRHS(1, AlignStr(S, -(DetailsWidth - 1)));
    FocusInput;
  end;
end;

procedure WriteMenuItem(Row: Integer; Key: Char; Rest: String);
begin
  GotoXY(SplitCol + 1, Row);
  TextColor(White);
  Write('[');
  TextColor(Yellow);
  Write(Key);
  TextColor(White);
  Write(Copy(AlignStr(']' + Rest, DetailsWidth - 3), 1, DetailsWidth - 3));
end;

procedure RenderMenu(PlanetId: Integer);
begin
  WriteMenuItem(SplitRow - 5, 'P', 'lanet');
  if Planets[PlanetId].Owner = 1 then
    WriteMenuItem(SplitRow - 4, 'S', 'end to')
  else
    WriteMenuItem(SplitRow - 4, 'S', 'end from');
  if MessagesOpen then
    WriteMenuItem(SplitRow - 3, 'M', 'ap')
  else
    WriteMenuItem(SplitRow - 3, 'M', 'essages');
  WriteMenuItem(SplitRow - 1, 'R', 'estart');
  WriteMenuItem(SplitRow + 1, 'Q', 'uit');
end;

procedure RenderPlanetShipInfo(PlanetId: Integer);
var
  P: PlanetRec;
begin
  P := Planets[PlanetId];
  SetOwnerColor(P.Owner);
  if (P.Owner = 1) or (Difficulty = 0) then
  begin
    WriteRHS(8, '  ' + Real2Str(P.Ships));
    WriteRHS(11, '');
    WriteRHS(12, '');
  end
  else if P.SeenTime[1] >= 0 then
  begin
    WriteRHS(8, '  ~' + Real2Str(P.SeenShips[1]));
    WriteRHS(11, 'Seen:');
    WriteRHS(12, '  ' + FormatStardate(P.SeenTime[1]));
  end
  else
  begin
    WriteRHS(8, '  ???');
    WriteRHS(11, '');
    WriteRHS(12, '');
  end;
  TextColor(White);
end;

procedure RenderPlanetShips(PlanetId: Integer);
begin
  RenderPlanetShipInfo(PlanetId);
  FocusInput;
end;

procedure RenderPlanetDetails(PlanetId: Integer);
var
  P: PlanetRec;
begin
  P := Planets[PlanetId];
  WriteRHS(2, '');
  SetOwnerColor(P.Owner);
  WriteRHS(3, 'Planet:');
  WriteRHS(4, '  #' + Int2Str(PlanetId) + ' (' + Chr(Ord('A') + P.X) + Int2Str(P.Y + 1) + ')');
  WriteRHS(5, 'Owner:');
  WriteRHS(6, '  ' + P.OwnerName);
  WriteRHS(7, 'Ships:');
  WriteRHS(9, 'Prod:');
  WriteRHS(10, '  ' + Int2Str(P.Production) + '/wk');
  RenderPlanetShipInfo(PlanetId);
  RenderMenu(PlanetId);
  FocusInput;
end;

procedure WriteMsgLine(X, Y, W, Tag: Integer; S: String);
begin
  SetMsgColor(Tag);
  WritePadded(X, Y, W, S);
  TextColor(White);
end;

procedure RenderMessages;
var
  TopRow, Row, Idx, Shown: Integer;
begin
  if MessagesOpen then
    TopRow := 1
  else
    TopRow := SplitRow + 1;

  Row := SplitRow + 2;
  if (MsgCount = 0) and MessagesOpen then
  begin
    WritePadded(1, Row, SplitCol - 1, '(no messages)');
    Row := Row - 1;
  end
  else
  begin
    Idx := MsgHead;
    Shown := 0;
    while (Row >= TopRow) and (Shown < MsgCount) do
    begin
      WriteMsgLine(1, Row, SplitCol - 1, MsgColor[Idx], MsgLog[Idx]);
      Row := Row - 1;
      Shown := Shown + 1;
      Idx := Idx - 1;
      if Idx < 1 then
        Idx := MaxMessages;
    end;
  end;
  while Row >= TopRow do
  begin
    WritePadded(1, Row, SplitCol - 1, '');
    Row := Row - 1;
  end;
end;

procedure ToggleMessages(PlanetId: Integer);
var
  I: Integer;
begin
  MessagesOpen := not MessagesOpen;
  if MessagesOpen then
    RenderMessages
  else
  begin
    for I := 1 to TopH do
      WritePadded(1, I, SplitCol - 1, '');
    RenderHorizDivider;
    RenderMessages;
    RenderStarChart;
    for I := 1 to FleetCount do
      if (Fleets[I].State < 3) and (Fleets[I].SX > 0) and IsFleetVisible(I) then
        DrawFleet(I);
  end;
  RenderMenu(PlanetId);
  FocusInput;
end;

procedure ShowStatus(Msg: String; ColorTag: Integer);
begin
  if not MessagesOpen then
  begin
    if MsgCount > 0 then
      WriteMsgLine(1, SplitRow + 1, SplitCol - 1, MsgColor[MsgHead], MsgLog[MsgHead])
    else
      WritePadded(1, SplitRow + 1, SplitCol - 1, '');
  end;
  WriteMsgLine(1, SplitRow + 2, SplitCol - 1, ColorTag, StardateStr + ': ' + Msg);
  FocusInput;
end;

procedure ShowColoredMessage(Msg: String; ColorTag: Integer);
var
  Entry: Str80;
begin
  if Msg = '' then
  begin
    if not MessagesOpen then
      RenderMessages;
    FocusInput;
    Exit;
  end;
  Entry := Copy(StardateStr + ': ' + Msg, 1, SplitCol - 2);
  MsgHead := MsgHead + 1;
  if MsgHead > MaxMessages then
    MsgHead := 1;
  if MsgCount < MaxMessages then
    MsgCount := MsgCount + 1;
  MsgLog[MsgHead] := Entry;
  MsgColor[MsgHead] := ColorTag;
  RenderMessages;
  FocusInput;
end;

procedure ShowMessage(Msg: String);
begin
  ShowColoredMessage(Msg, -1);
end;

procedure StartPrompt(Prompt: String);
begin
  InputActive := True;
  InputPrompt := Prompt;
  InputBuf := '';
  WritePadded(1, SplitRow + 3, SplitCol - 1, Prompt);
  FocusInput;
end;

procedure ClearPrompt;
begin
  InputActive := False;
  InputPrompt := '';
  InputBuf := '';
  WritePadded(1, SplitRow + 3, SplitCol - 1, '');
  FocusInput;
end;

function HandlePromptKey(Ch: Char; var ResultStr: String): Integer;
begin
  HandlePromptKey := 0;
  if (Ch = #13) or (Ch = #10) then
  begin
    ResultStr := InputBuf;
    ClearPrompt;
    HandlePromptKey := 1;
  end
  else if Ch = #27 then
  begin
    ClearPrompt;
    HandlePromptKey := -1;
  end
  else if (Ch = #8) or (Ch = #127) then
  begin
    if Length(InputBuf) > 0 then
    begin
      InputBuf := Copy(InputBuf, 1, Length(InputBuf) - 1);
      FocusInput;
      Write(' ');
      FocusInput;
    end;
  end
  else if (Ch >= ' ') and (Length(InputBuf) < 16) then
  begin
    InputBuf := InputBuf + Ch;
    Write(Ch);
  end;
end;

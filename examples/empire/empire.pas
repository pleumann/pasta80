program Empire;

{$ifndef FPC}
  {$ifndef SYS_CPM}
    {$error CP/M required.}
  {$endif}
  {$ifdef SYS_MSX}
    {$error CP/M required.}
  {$endif}
{$endif}

{$ifdef FPC}
uses Crt;
{$endif}

{$i str.pas}
{$i model.pas}
{$i ai.pas}
{$i ui.pas}

var
  TickPlanet, TickFleet, PromptMode, SendSource, SendDest, GameWinner: Integer;
  TickOdd: Boolean;

procedure SelectPlanet(Arg: String);
var
  N, Err, OldSelected: Integer;
begin
  Arg := TrimStr(Arg);
  if Arg = '' then
  begin
    ShowMessage('');
    Exit;
  end;
  Val(Arg, N, Err);
  if (Err <> 0) or (N < 1) or (N > PlanetCount) then
    ShowMessage('Invalid planet (1-' + Int2Str(PlanetCount) + ')')
  else
  begin
    OldSelected := SelectedPlanet;
    SelectedPlanet := N;
    UpdatePlanet(N);
    if OldSelected <> N then
      RestorePlanet(OldSelected, 0);
    RestorePlanet(N, 0);
    RenderPlanetDetails(N);
    ShowMessage('Selected planet ' + Int2Str(N));
  end;
end;

procedure StartSendCommand;
begin
  if Planets[SelectedPlanet].Owner = 1 then
  begin
    SendSource := SelectedPlanet;
    SendDest := 0;
    PromptMode := 2;
    StartPrompt('Target planet: ');
  end
  else
  begin
    SendSource := 0;
    SendDest := SelectedPlanet;
    PromptMode := 2;
    StartPrompt('Source planet: ');
  end;
end;

procedure HandleSendPlanet(Arg: String);
var
  N, Err: Integer;
begin
  Arg := TrimStr(Arg);
  if Arg = '' then
  begin
    ShowMessage('');
    Exit;
  end;
  Val(Arg, N, Err);
  if (Err <> 0) or (N < 1) or (N > PlanetCount) then
  begin
    ShowMessage('Invalid planet (1-' + Int2Str(PlanetCount) + ')');
    Exit;
  end;

  if SendSource <> 0 then
  begin
    if N = SendSource then
    begin
      ShowMessage('Cannot send to same planet');
      Exit;
    end;
    SendDest := N;
  end
  else
  begin
    if Planets[N].Owner <> 1 then
    begin
      ShowMessage('Not your planet');
      Exit;
    end;
    SendSource := N;
  end;

  UpdatePlanet(SendSource);
  if Planets[SendSource].Ships < 1 then
  begin
    ShowMessage('No ships on planet #' + Int2Str(SendSource));
    Exit;
  end;
  PromptMode := 3;
  StartPrompt('Ships [' + Real2Str(Int(Planets[SendSource].Ships)) + ']: ');
end;

procedure HandleSendCount(Arg: String);
var
  Count: Real;
  Err, Slot: Integer;
begin
  Arg := TrimStr(Arg);
  UpdatePlanet(SendSource);
  if Planets[SendSource].Owner <> 1 then
    ShowMessage('Source planet lost')
  else if Planets[SendSource].Ships < 1 then
    ShowMessage('No ships on planet #' + Int2Str(SendSource))
  else
  begin
    if Arg = '' then
    begin
      Count := Int(Planets[SendSource].Ships);
      Err := 0;
    end
    else
    begin
      Val(Arg, Count, Err);
      Count := Int(Count);
    end;
    if (Err <> 0) or (Count < 1) or (Count > Int(Planets[SendSource].Ships)) then
      ShowMessage('Invalid ship count')
    else
    begin
      Slot := LaunchFleet(SendSource, SendDest, Count);
      if Slot = 0 then
        ShowMessage('Hyperspace traffic jam!')
      else
      begin
        if SelectedPlanet = SendSource then
          RenderPlanetShips(SelectedPlanet);
        ShowColoredMessage('Sent ' + Real2Str(Count) + ' #' + Int2Str(SendSource) + '->#' + Int2Str(SendDest) + ' (' + Real2Str(Fleets[Slot].Enter - CurrentTime) + 'd)', 1);
      end;
    end;
  end;
end;

procedure TickPlanetStep;
var
  LaunchedFrom: Integer;
  OldShips, NewShips: String;
begin
  if (TickPlanet = SelectedPlanet) and ((Planets[TickPlanet].Owner = 1) or (Difficulty = 0)) then
  begin
    OldShips := Real2Str(Planets[TickPlanet].Ships);
    UpdatePlanet(TickPlanet);
    NewShips := Real2Str(Planets[TickPlanet].Ships);
    if NewShips <> OldShips then
      RenderPlanetShips(TickPlanet);
  end
  else
    UpdatePlanet(TickPlanet);
  TickPlanet := TickPlanet + 1;
  if TickPlanet > PlanetCount then
    TickPlanet := 1;

  TickAI(LaunchedFrom);
  if LaunchedFrom = SelectedPlanet then
    RenderPlanetShips(SelectedPlanet);
  RenderStardate;
end;

function OwnerCode(OwnerId: Integer): Char;
begin
  case OwnerId of
    1: OwnerCode := 'P';
    2: OwnerCode := 'C';
  else
    OwnerCode := 'N';
  end;
end;

procedure CheckFleetSensors(Slot: Integer);
const
  SpotRange = 100.0;
  ScanRange = 50.0;
var
  Dst: Integer;
  Rem: Real;
begin
  Dst := Fleets[Slot].Destination;
  if ((Fleets[Slot].Owner = 1) and (Planets[Dst].Owner = 2)) or
     ((Fleets[Slot].Owner <> 1) and (Planets[Dst].Owner = 1)) then
  begin
    Rem := Fleets[Slot].Enter - CurrentTime;
    if (Fleets[Slot].State < 2) and (Rem <= ScanRange) then
    begin
      Fleets[Slot].State := 2;
      if Fleets[Slot].Owner <> 1 then
      begin
        ShowColoredMessage('Incoming fleet (' + Real2Str(Fleets[Slot].Ships) + ') at #' + Int2Str(Dst), Fleets[Slot].Owner);
        DrawFleet(Slot);
      end;
    end
    else if (Fleets[Slot].State = 0) and (Rem <= SpotRange) then
    begin
      Fleets[Slot].State := 1;
      if Fleets[Slot].Owner <> 1 then
        ShowColoredMessage('Incoming fleet at #' + Int2Str(Dst), Fleets[Slot].Owner);
    end;
  end
  else if Fleets[Slot].State >= 1 then
  begin
    if (Fleets[Slot].Owner <> 1) and (Difficulty > 0) then
    begin
      EraseFleet(Slot);
      Fleets[Slot].SX := 0;
      Fleets[Slot].SY := 0;
    end;
    Fleets[Slot].State := 0;
  end;
  if (Fleets[Slot].Owner = 1) or (Difficulty = 0) or (Fleets[Slot].State >= 1) then
    UpdateFleetPos(Slot);
end;

procedure TickFleetStep;
var
  Dst, AttOwner, Winner: Integer;
  Finished, Captured, WasHostile, PlayerInvolved: Boolean;
begin
  if FleetCount = 0 then
    Exit;
  if TickFleet > FleetCount then
    TickFleet := 1;
  if CurrentTime >= Fleets[TickFleet].Enter then
  begin
    Dst := Fleets[TickFleet].Destination;
    AttOwner := Fleets[TickFleet].Owner;
    WasHostile := AttOwner <> Planets[Dst].Owner;
    PlayerInvolved := (AttOwner = 1) or (Planets[Dst].Owner = 1);
    if Fleets[TickFleet].State < 3 then
    begin
      EraseFleet(TickFleet);
      Fleets[TickFleet].SX := 0;
      Fleets[TickFleet].SY := 0;
      Fleets[TickFleet].State := 3;
    end;
    StepFleetArrival(TickFleet, Finished, Captured);
    if not Finished then
    begin
      if Dst = SelectedPlanet then
        RenderPlanetShips(Dst);
      if PlayerInvolved then
        ShowStatus('#' + Int2Str(Dst) + ' battle: ' + OwnerCode(AttOwner) + ' ' + Real2Str(Fleets[TickFleet].Ships) + ' vs ' + OwnerCode(Planets[Dst].Owner) + ' ' + Real2Str(Planets[Dst].Ships), AttOwner);
      TickFleet := TickFleet + 1;
    end
    else
    begin
      if Captured then
        RestorePlanet(Dst, 0);
      if Dst = SelectedPlanet then
      begin
        if Captured then
          RenderPlanetDetails(Dst)
        else
          RenderPlanetShips(Dst);
      end;
      if Captured then
        ShowColoredMessage('#' + Int2Str(Dst) + ' captured by ' + Planets[Dst].OwnerName, Planets[Dst].Owner)
      else if WasHostile and PlayerInvolved then
        ShowColoredMessage('#' + Int2Str(Dst) + ' held (' + Real2Str(Planets[Dst].Ships) + ' left)', Planets[Dst].Owner)
      else if (not WasHostile) and (AttOwner = 1) then
        ShowColoredMessage('Fleet arrived at #' + Int2Str(Dst), 1);
      if GameWinner = 0 then
      begin
        Winner := CheckWinner;
        if Winner > 0 then
        begin
          GameWinner := Winner;
          case Winner of
            1: ShowColoredMessage('Victory! All enemy forces defeated.', 1);
            2: ShowColoredMessage('Defeat! All your forces were lost.', 2);
          else
            ShowMessage('Draw! Both empires destroyed.');
          end;
          ShowMessage('Press R to restart or Q to quit.');
        end;
      end;
    end;
  end
  else
  begin
    CheckFleetSensors(TickFleet);
    TickFleet := TickFleet + 1;
  end;
  if TickFleet > FleetCount then
    TickFleet := 1;
end;

procedure TickBackground;
begin
  Delay(20);
  CurrentTime := CurrentTime + 0.02;
  if TickOdd then
    TickFleetStep
  else
    TickPlanetStep;
  TickOdd := not TickOdd;
  UpdateFleetBlink;
end;

procedure PromptDifficulty;
const
  DiffPrompt = 'Difficulty (0:Easy 1:Norm 2:Hard) [0]: ';
var
  Ch: Char;
  Arg: String;
  Status, Level, Err: Integer;
  Chosen: Boolean;
begin
  Chosen := False;
  Difficulty := 0;
  ShowMessage('Shall we play a game?');
  StartPrompt(DiffPrompt);
  repeat
    Ch := ReadKey;
    if Ch = #0 then
      Ch := ReadKey
    else
    begin
      Status := HandlePromptKey(Ch, Arg);
      if Status = -1 then
        Chosen := True
      else if Status = 1 then
      begin
        Arg := TrimStr(Arg);
        if Arg = '' then
          Chosen := True
        else
        begin
          Val(Arg, Level, Err);
          if (Err = 0) and (Level >= 0) and (Level <= 2) then
          begin
            Difficulty := Level;
            Chosen := True;
          end
          else
          begin
            ShowMessage('Enter 0, 1, or 2');
            StartPrompt(DiffPrompt);
          end;
        end;
      end;
    end;
  until Chosen;
  ShowMessage('Difficulty ' + Int2Str(Difficulty) + ' active');
end;

procedure StartNewGame;
begin
  InitModel;
  InitAI;
  InitUI;
  TickPlanet := 1;
  TickFleet := 1;
  TickOdd := False;
  GameWinner := 0;
  PromptMode := 0;
  RenderLines;
  RenderStarChart;
  RenderPlanetDetails(1);
  RenderStardate;
  PromptDifficulty;
end;

function IsYes(Arg: String): Boolean;
begin
  Arg := ToUpper(TrimStr(Arg));
  IsYes := (Arg = 'Y') or (Arg = 'YES');
end;

procedure FinishQuit(var Done: Boolean);
begin
  if GameWinner <> 1 then
    ShowMessage('Resigning command. The computer sends its regards.');
  Done := True;
end;

procedure RunLoop;
var
  Ch: Char;
  Arg: String;
  Status, Mode: Integer;
  Done: Boolean;
begin
  Done := False;
  PromptMode := 0;
  ShowMessage('');
  repeat
    while KeyPressed and not Done do
    begin
      Ch := ReadKey;
      if Ch = #0 then
        Ch := ReadKey
      else if InputActive then
      begin
        Status := HandlePromptKey(Ch, Arg);
        if Status = 1 then
        begin
          Mode := PromptMode;
          PromptMode := 0;
          case Mode of
            1: SelectPlanet(Arg);
            2: HandleSendPlanet(Arg);
            3: HandleSendCount(Arg);
            4: if IsYes(Arg) then StartNewGame;
            5: if IsYes(Arg) then FinishQuit(Done);
          end;
        end
        else if Status = -1 then
        begin
          PromptMode := 0;
          ShowMessage('Cancelled');
        end;
      end
      else
      begin
        case UpCase(Ch) of
          'P':
            begin
              PromptMode := 1;
              StartPrompt('Planet ID: ');
            end;
          'S': StartSendCommand;
          'M': ToggleMessages(SelectedPlanet);
          #27: if MessagesOpen then ToggleMessages(SelectedPlanet);
          'R': if GameWinner > 0 then
            StartNewGame
          else
          begin
            PromptMode := 4;
            StartPrompt('Restart? (y/n): ');
          end;
          'Q': if GameWinner > 0 then
            FinishQuit(Done)
          else
          begin
            PromptMode := 5;
            StartPrompt('Quit? (y/n): ');
          end;
        end;
      end;
    end;
    if not Done then
      TickBackground;
  until Done;
end;

begin
  StartNewGame;
  RunLoop;
  TextColor(White);
  GotoXY(1, ScreenHeight);
end.

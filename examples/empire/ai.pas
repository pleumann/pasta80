const
  AiHomeReserve = 50.0;
  AiMinSurplus = 40.0;

var
  AiPlanet, AiHome, AiNextHome, AiBestHomeDist, AiBestTarget: Integer;
  AiBestScore: Real;

procedure InitAI;
begin
  AiPlanet := 1;
  AiHome := 2;
  AiNextHome := 0;
  AiBestHomeDist := 9999;
  AiBestTarget := 0;
  AiBestScore := -1;
end;

function HasComputerFleetTo(Dst: Integer): Boolean;
var
  I: Integer;
begin
  HasComputerFleetTo := False;
  for I := 1 to FleetCount do
    if (Fleets[I].Owner = 2) and (Fleets[I].Destination = Dst) then
    begin
      HasComputerFleetTo := True;
      Exit;
    end;
end;

function AiDefenseAtArrival(Id: Integer; Flight: Real): Real;
var
  Known, Age: Real;
begin
  if Planets[Id].Owner = 2 then
    AiDefenseAtArrival := Planets[Id].Ships + Flight * Planets[Id].Production / ProductionPeriod
  else if Planets[Id].SeenTime[2] >= 0 then
  begin
    Known := Planets[Id].SeenShips[2];
    Age := CurrentTime - Planets[Id].SeenTime[2];
    if Age < 0 then Age := 0;
    AiDefenseAtArrival := Known + (Age + Flight) * Planets[Id].Production / ProductionPeriod;
  end
  else
    AiDefenseAtArrival := 180.0 + Flight * Planets[Id].Production / ProductionPeriod;
end;

function AiTargetScore(Id: Integer): Real;
var
  Flight, Defense: Real;
begin
  Flight := TravelTime(Planets[AiHome].X, Planets[AiHome].Y, Planets[Id].X, Planets[Id].Y);
  Defense := AiDefenseAtArrival(Id, Flight);
  AiTargetScore := Planets[Id].Production * 10000.0 / ((Defense + 10.0) * Flight);
end;

function AiMaxFleets: Integer;
begin
  case Difficulty of
    0: AiMaxFleets := 8;
    1: AiMaxFleets := 16;
  else
    AiMaxFleets := MaxPlayerFleets;
  end;
end;

function CanAiLaunch(IsReinf: Boolean): Boolean;
var
  I, Att, Reinf, Limit: Integer;
begin
  Att := 0;
  Reinf := 0;
  for I := 1 to FleetCount do
    if Fleets[I].Owner = 2 then
    begin
      if Planets[Fleets[I].Destination].Owner = 2 then
        Reinf := Reinf + 1
      else
        Att := Att + 1;
    end;
  Limit := AiMaxFleets;
  if IsReinf then
    CanAiLaunch := (Att + Reinf < Limit) and (Reinf < Limit - 2)
  else
    CanAiLaunch := (Att + Reinf < Limit) and (Att < Limit - 2);
end;

function HasSpottedThreat(Id: Integer): Boolean;
var
  I: Integer;
begin
  HasSpottedThreat := False;
  for I := 1 to FleetCount do
    if (Fleets[I].Destination = Id) and (Fleets[I].Owner <> 2) and (Fleets[I].State >= 1) and (Fleets[I].State < 3) then
    begin
      HasSpottedThreat := True;
      Exit;
    end;
end;

procedure TryDefendPlanet(Id: Integer; var LaunchedFrom: Integer);
var
  I: Integer;
  AttShips, FriendlyShips, EarliestHit, Rem, Flight, Need: Real;
begin
  AttShips := 0;
  EarliestHit := 0;
  for I := 1 to FleetCount do
    if (Fleets[I].Destination = Id) and (Fleets[I].Owner <> 2) and (Fleets[I].State = 2) then
    begin
      AttShips := AttShips + Fleets[I].Ships;
      if (EarliestHit = 0) or (Fleets[I].Enter < EarliestHit) then
        EarliestHit := Fleets[I].Enter;
    end;
  if AttShips <= 0 then
    Exit;

  Rem := EarliestHit - CurrentTime;
  Flight := TravelTime(Planets[AiHome].X, Planets[AiHome].Y, Planets[Id].X, Planets[Id].Y);
  if (Rem <= 0) or (Flight >= Rem) then
    Exit;

  FriendlyShips := 0;
  for I := 1 to FleetCount do
    if (Fleets[I].Destination = Id) and (Fleets[I].Owner = 2) and (Fleets[I].State < 3) and (Fleets[I].Enter < EarliestHit) then
      FriendlyShips := FriendlyShips + Fleets[I].Ships;

  UpdatePlanet(Id);
  UpdatePlanet(AiHome);
  Need := Int(AttShips + 10.99 - (AiDefenseAtArrival(Id, Rem) + FriendlyShips));
  if (Need >= 1) and (Planets[AiHome].Ships - AiHomeReserve >= Need) then
  begin
    if LaunchFleet(AiHome, Id, Need) > 0 then
      LaunchedFrom := AiHome;
  end;
end;

procedure TickAI(var LaunchedFrom: Integer);
var
  Id, DX, DY, Dist: Integer;
  Score, Flight, Need, Surplus: Real;
begin
  LaunchedFrom := 0;
  Id := AiPlanet;
  if Planets[Id].Owner = 2 then
  begin
    if (Planets[Id].Ships >= 30) or (Id = AiHome) or (Planets[AiHome].Owner <> 2) then
    begin
      DX := Planets[Id].X - 12;
      DY := Planets[Id].Y - 10;
      Dist := DX * DX + DY * DY;
      if (AiNextHome = 0) or (Dist < AiBestHomeDist) then
      begin
        AiBestHomeDist := Dist;
        AiNextHome := Id;
      end;
    end;
    if (Id <> AiHome) and (Planets[AiHome].Owner = 2) and CanAiLaunch(True) then
    begin
      if HasSpottedThreat(Id) then
        TryDefendPlanet(Id, LaunchedFrom)
      else
      begin
        Surplus := Int(Planets[Id].Ships - (5 + Planets[Id].Production));
        if (Surplus >= AiMinSurplus) and (LaunchFleet(Id, AiHome, Surplus) > 0) then
          LaunchedFrom := Id;
      end;
    end;
  end
  else if (Planets[AiHome].Owner = 2) and (not HasComputerFleetTo(Id)) then
  begin
    Score := AiTargetScore(Id);
    if (AiBestTarget = 0) or (Score > AiBestScore) then
    begin
      AiBestTarget := Id;
      AiBestScore := Score;
    end;
  end;

  AiPlanet := AiPlanet + 1;
  if AiPlanet > PlanetCount then
  begin
    AiPlanet := 1;
    if (Planets[AiHome].Owner = 2) and (AiBestTarget > 0) and (not HasComputerFleetTo(AiBestTarget)) and CanAiLaunch(False) then
    begin
      UpdatePlanet(AiHome);
      Flight := TravelTime(Planets[AiHome].X, Planets[AiHome].Y, Planets[AiBestTarget].X, Planets[AiBestTarget].Y);
      Need := Int(AiDefenseAtArrival(AiBestTarget, Flight) + 10.99);
      if (Planets[AiHome].Ships - AiHomeReserve >= Need) and (Need >= 1) then
      begin
        if LaunchFleet(AiHome, AiBestTarget, Need) > 0 then
          LaunchedFrom := AiHome;
      end;
    end;
    if (AiNextHome > 0) and ((Difficulty >= 2) or (Planets[AiHome].Owner <> 2)) then
      AiHome := AiNextHome;
    AiNextHome := 0;
    AiBestHomeDist := 9999;
    AiBestTarget := 0;
    AiBestScore := -1;
  end;
end;

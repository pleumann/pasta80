type 
  PlanetRec = record
    Production: Integer;      (* Ships per week             *)
    Ships: Real;              (* Ships                      *)
    Owner,                    (* Player number              *)
    X, Y: Integer;            (* Coordinates                *)
    OwnerName: Str16;         (* Redundant to avoid lookup  *)
    Last: Real;               (* Last access timestamp      *)
    SeenShips: array[1..2] of Real;
    SeenTime: array[1..2] of Real;
  end;

  FleetRec = record
    State: Integer;           (* 0=hidden,1=spot,2=size,3=battle *)
    Ships: Real;              (* Ships in fleet.            *)
    Start,                    (* Depart timestamp           *)
    Enter: Real;              (* Arrive timestamp           *)
    Source,                   (* Origin planet id           *)
    SX, SY,                   (* Current position           *)
    Destination,              (* Target planet id           *)
    Owner: Integer;           (* Owner id                   *)
    OwnerName: Str16;         (* Redundant to avoid lookup  *)
  end;

const
  PlanetCount = 30;
  GridW = 25;
  GridH = 20;
  MaxPlayerFleets = 32;
  MaxFleets = 64;             (* 2 * MaxPlayerFleets *)
  ProductionPeriod = 7.0;     (* Seconds (days) per production week *)
  YearDays = 365.0;           (* Days per stardate year *)

var
  Planets: array[1..PlanetCount] of PlanetRec;
  Fleets: array[1..MaxFleets] of FleetRec;
  FleetCount, Difficulty, BaseYear: Integer;
  CurrentTime: Real;

procedure UpdatePlanet(PlanetId: Integer);
var
  Elapsed: Real;
begin
  Elapsed := CurrentTime - Planets[PlanetId].Last;
  if Elapsed > 0 then
  begin
    Planets[PlanetId].Ships := Planets[PlanetId].Ships + Elapsed * Planets[PlanetId].Production / ProductionPeriod;
    Planets[PlanetId].Last := CurrentTime;
  end;
end;

function TravelTime(X0, Y0, X1, Y1: Integer): Real;
begin
  TravelTime := Round(Sqrt(Sqr(X0 - X1) + Sqr(Y0 - Y1))) * 8 + 20;
end;

function IsFreePos(X, Y, PlacedCount: Integer): Boolean;
var
  I: Integer;
  Ok: Boolean;
begin
  Ok := True;
  I := 1;
  while (I <= PlacedCount) and Ok do
  begin
    if Sqr(X - Planets[I].X) + Sqr(Y - Planets[I].Y) < 5 then
      Ok := False;
    I := I + 1;
  end;
  IsFreePos := Ok;
end;

procedure InitModel;
var
  Planet: PlanetRec;
  N, Tries: Integer;
begin
  Randomize;
  BaseYear := 2000 + Random(7000);
  CurrentTime := Random(40) * 9.0;
  for N := 1 to PlanetCount do
  begin
    Planet.Production := 1 + Random(5);
    Planet.Ships := 50 + Random(250);
    Planet.Owner := 0;
    Planet.Last := CurrentTime;
    Planet.SeenShips[1] := -1;
    Planet.SeenTime[1] := -1;
    Planet.SeenShips[2] := -1;
    Planet.SeenTime[2] := -1;
    if N = 1 then
    begin
      Planet.OwnerName := 'Player';
      Planet.Owner := 1;
      Planet.Production := 10;
      Planet.Ships := 1000;
      Planet.X := 19;
      Planet.Y := 5;
    end
    else if N = 2 then
    begin
      Planet.OwnerName := 'Computer';
      Planet.Owner := 2;
      Planet.Production := 10;
      Planet.Ships := 1000;
      Planet.X := 5;
      Planet.Y := 14;
    end
    else
    begin
      Planet.OwnerName := 'Neutral';
      Tries := 0;
      repeat
        if (Tries < 50) and (Random(3) = 0) then
        begin
          Planet.X := Round(((Random + Random) * 0.5) * (GridW - 1));
          Planet.Y := Round(((Random + Random) * 0.5) * (GridH - 1));
        end
        else
        begin
          Planet.X := Random(GridW);
          Planet.Y := Random(GridH);
        end;
        if Planet.X < 0 then Planet.X := 0
        else if Planet.X >= GridW then Planet.X := GridW - 1;
        if Planet.Y < 0 then Planet.Y := 0
        else if Planet.Y >= GridH then Planet.Y := GridH - 1;
        Tries := Tries + 1;
      until IsFreePos(Planet.X, Planet.Y, N - 1) or (Tries >= 100);
    end;
    Planets[N] := Planet;
  end;
  FleetCount := 0;
  Difficulty := 0;
end;

function OwnerFleetCount(OwnerId: Integer): Integer;
var
  I, C: Integer;
begin
  C := 0;
  for I := 1 to FleetCount do
    if Fleets[I].Owner = OwnerId then
      C := C + 1;
  OwnerFleetCount := C;
end;

function OwnerPlanetCount(OwnerId: Integer): Integer;
var
  I, C: Integer;
begin
  C := 0;
  for I := 1 to PlanetCount do
    if Planets[I].Owner = OwnerId then
      C := C + 1;
  OwnerPlanetCount := C;
end;

function CheckWinner: Integer;
var
  PAlive, CAlive: Boolean;
begin
  PAlive := (OwnerPlanetCount(1) > 0) or (OwnerFleetCount(1) > 0);
  CAlive := (OwnerPlanetCount(2) > 0) or (OwnerFleetCount(2) > 0);
  if PAlive and CAlive then
    CheckWinner := 0
  else if PAlive then
    CheckWinner := 1
  else if CAlive then
    CheckWinner := 2
  else
    CheckWinner := 3;
end;

function LaunchFleet(Src, Dst: Integer; Count: Real): Integer;
var
  I: Integer;
begin
  if (FleetCount >= MaxFleets) or (OwnerFleetCount(Planets[Src].Owner) >= MaxPlayerFleets) then
  begin
    LaunchFleet := 0;
    Exit;
  end;

  UpdatePlanet(Src);
  Planets[Src].Ships := Planets[Src].Ships - Count;
  FleetCount := FleetCount + 1;
  I := FleetCount;
  Fleets[I].State := 0;
  Fleets[I].Ships := Count;
  Fleets[I].Start := CurrentTime;
  Fleets[I].Enter := CurrentTime + TravelTime(Planets[Src].X, Planets[Src].Y, Planets[Dst].X, Planets[Dst].Y);
  Fleets[I].Source := Src;
  Fleets[I].SX := 0;
  Fleets[I].SY := 0;
  Fleets[I].Destination := Dst;
  Fleets[I].Owner := Planets[Src].Owner;
  Fleets[I].OwnerName := Planets[Src].OwnerName;
  LaunchFleet := I;
end;

procedure StepFleetArrival(Slot: Integer; var Finished, Captured: Boolean);
var
  Dst, OldOwner, AttOwner: Integer;
  AttLoss, DefLoss: Real;
begin
  Dst := Fleets[Slot].Destination;
  OldOwner := Planets[Dst].Owner;
  AttOwner := Fleets[Slot].Owner;
  UpdatePlanet(Dst);
  Captured := False;
  if AttOwner = OldOwner then
  begin
    Planets[Dst].Ships := Planets[Dst].Ships + Fleets[Slot].Ships;
    Finished := True;
  end
  else
  begin
    AttLoss := Planets[Dst].Ships * (0.1 + Random * 0.2);
    DefLoss := Fleets[Slot].Ships * (0.1 + Random * 0.2);
    if AttLoss < 1 then AttLoss := 1;
    if DefLoss < 1 then DefLoss := 1;
    Fleets[Slot].Ships := Fleets[Slot].Ships - AttLoss;
    Planets[Dst].Ships := Planets[Dst].Ships - DefLoss;

    if (Fleets[Slot].Ships < 1) and (Planets[Dst].Ships < 1) then
    begin
      Planets[Dst].Ships := 0;
      Finished := True;
    end
    else if Planets[Dst].Ships < 1 then
    begin
      Planets[Dst].Ships := Fleets[Slot].Ships;
      Planets[Dst].Owner := AttOwner;
      Planets[Dst].OwnerName := Fleets[Slot].OwnerName;
      Captured := True;
      Finished := True;
    end
    else if Fleets[Slot].Ships < 1 then
      Finished := True
    else
    begin
      Fleets[Slot].Enter := CurrentTime + 0.6;
      Finished := False;
    end;

    if (AttOwner = 1) or (AttOwner = 2) then
    begin
      Planets[Dst].SeenShips[AttOwner] := Planets[Dst].Ships;
      Planets[Dst].SeenTime[AttOwner] := CurrentTime;
    end;
    if Captured and ((OldOwner = 1) or (OldOwner = 2)) then
    begin
      Planets[Dst].SeenShips[OldOwner] := Planets[Dst].Ships;
      Planets[Dst].SeenTime[OldOwner] := CurrentTime;
    end;
  end;

  if Finished then
  begin
    if Slot < FleetCount then
      Fleets[Slot] := Fleets[FleetCount];
    FleetCount := FleetCount - 1;
  end;
end;

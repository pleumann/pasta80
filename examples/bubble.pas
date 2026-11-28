(**
 * Good old-fashioned bubble-sort.
 *)
program Bubble;

const
  Count = 200;

type
  TArray = array[1..Count] of Integer;

var
  Numbers: TArray;
  I: Integer;

procedure Dump(var A: TArray);
var
  I, X: Integer;
begin
  X := 0;
  for I := 1 to Count do
  begin
    if X + 4 > ScreenWidth then
    begin
      WriteLn;
      X := 0;
    end;
    Write(A[I]:4);
    X := X + 4;
  end;
  WriteLn;
  WriteLn;
end;

procedure Sort(var A: TArray);
var
  I, J, Temp: Integer;
  Changed: Boolean;
begin
  for I := Count downto 2 do
  begin
    Changed := False;
    for J := 1 to I - 1 do
    begin
      if (A[J] > A[J + 1]) then
      begin
        Temp := A[J];
        A[J] := A[J+1];
        A[J+1] := Temp;
        Changed := True;
      end;
    end;
    if not Changed then Exit;
  end;
end;

begin
  WriteLn('*** Bubblesort ***');
  WriteLn;

  WriteLn('Generating ', Count, ' random numbers...');
  WriteLn;
  for I := 1 to Count do
    Numbers[I] := Random(Count);
  
  Dump(Numbers);

  WriteLn('Sorting array of ', Count, ' numbers...');
  WriteLn;
  Sort(Numbers);

  Dump(Numbers);

  WriteLn('Done.');
end.
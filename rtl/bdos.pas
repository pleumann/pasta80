(* ===================================================================== *)
(* === BDOS console, keyboard, command line and files ================== *)
(* ===================================================================== *)

(* Everything that only relies on the CP/M 2.2 BDOS interface (plus the
   BIOS console functions), so it can be shared by all CP/M-compatible
   platforms. *)

{$l bdos.asm    }

(* --------------------------------------------------------------------- *)
(* --- Console output -------------------------------------------------- *)
(* --------------------------------------------------------------------- *)

const
  (**
   * Defines the line break convention used by CP/M.
   *)
  LineBreak = #13#10;

procedure ConOut(C: Char); register;        external '__conout';

(* -------------------------------------------------------------------------- *)
(* --- Keyboard support ----------------------------------------------------- *)
(* -------------------------------------------------------------------------- *)

(* The CP/M 2.2 BDOS keeps a key that function 11 (or console output, when
   checking for Ctrl-S) has seen in a buffer of its own, which function 6
   bypasses. Mixing them loses keys. So on CP/M 2.2 the console goes through
   the BIOS only, like in Turbo Pascal 3, which never fills that buffer, and
   BDOS function 10 (ReadLn) sees the same keys as KeyPressed and ReadKey.
   CP/M 3's function 6 does respect the buffer, so there we stay with the
   BDOS, where GET, PUT and SUBMIT can see us. MSX-DOS has its own BDOS
   without that buffer, so it uses the BDOS, too. Only CP/M 2.2 (SYS_CPM2)
   goes through the BIOS. *)

{$ifndef SYS_CPM2}

(**
 * Returns True if a key has been pressed (and can be queried using the
 * ReadKey function), False if not.
 *)
function KeyPressed: Boolean;
begin
  KeyPressed := BDOS(11, 0) <> 0;
end;

(**
 * Reads a key press and returns the corresponding ASCII character. Does
 * not echo the character to the screen. Waits for a key press, if
 * necessary, so use KeyPressed first if you don't want your program to be
 * delayed.
 *)
function ReadKey: Char;
begin
  {$ifdef SYS_MSX}
  (* Waits in the BIOS, which shows the cursor meanwhile. *)
  ReadKey := Chr(BDOS(7, 0));
  {$else}
  repeat until KeyPressed;
  ReadKey := Chr(BDOS(6, 255));
  {$endif}
end;

{$else}

(**
 * Returns True if a key has been pressed (and can be queried using the
 * ReadKey function), False if not.
 *)
function KeyPressed: Boolean; register;    external '__keypressed';

(**
 * Reads a key press and returns the corresponding ASCII character. Does
 * not echo the character to the screen. Waits for a key press, if
 * necessary, so use KeyPressed first if you don't want your program to be
 * delayed.
 *)
function ReadKey: Char; register;          external '__readkey';

{$endif}

(* -------------------------------------------------------------------------- *)
(* --- Command-line parameters ---------------------------------------------- *)
(* -------------------------------------------------------------------------- *)

(**
 * Returns the number of command line parameters.
 *)
function ParamCount: Byte;
var
  CmdLine: String absolute $80;
  C, D: Boolean;
  I, J: Byte;
begin
  C := True;
  J := 0;

  for I := 1 to Length(CmdLine) do
  begin
    D := CmdLine[I] > ' ';
    if not C and D then Inc(J);
    C := D;
  end;

  ParamCount := J;
end;

(**
 * Returns the I'th command line parameter, if it exists, or an empty
 * string otherwise.
 *)
function ParamStr(I: Byte): String;
var
  CmdLine: String absolute $80;
  C, D: Boolean;
  J, K: Byte;
begin
  C := True;
  K := 1;

  for J := 1 to Length(CmdLine) do
  begin
    D := CmdLine[J] > ' ';

    if not C and D then
      K := J
    else if C and not D then
    begin
      if I = 0 then
      begin
        Dec(J);
        Break;
      end;

      Dec(I);
    end;

    C := D;
  end;

  if I = 0 then
    ParamStr := Copy(CmdLine, K, J - K + 1)
  else
    ParamStr := '';
end;

(* -------------------------------------------------------------------------- *)
(* --- CP/M BDOS interface including error handling ------------------------- *)
(* -------------------------------------------------------------------------- *)


(**
 * Performs a BDOS call for the given function number and parameter value
 * and stores a failure in LastError. Random read and write (33, 34) return
 * 0 on success and an error code otherwise. The directory functions (open,
 * close, delete, make, rename) return the position of the directory entry
 * in its record (0..3) on success and 255 on failure. Some emulators always
 * return 0, but a real BDOS doesn't. Function 35 (file size) has no defined
 * return value on CP/M 2.2, so it isn't called through here.
 * TODO Check if we can merge this with the built-in BDos and BDosHL
 * functions.
 *)
procedure BDosCatch(Func: Byte; Param: Integer);
var
  A: Byte;
begin
  if LastError <> 0 then Exit;
  A := BDos(Func, Param);
  (* WriteLn('BDos(', Func, ') returned A=' , A); *)
  if (A = 255) or (A <> 0) and (Func in [33, 34]) then LastError := A;
end;


(* --------------------------------------------------------------------- *)
(* --- Internal implementation of "raw" untyped files ------------------ *)
(* --------------------------------------------------------------------- *)

type
  (**
   * Represents a CP/M file control block.
   *)
  FileControlBlock = record
    DR: Byte;                           (* Drive number                       *)
    FN: array[0..7] of Char;            (* File name, 8 chars, space-padded   *)
    TN: array[0..2] of Char;            (* Extension, 3 chars, space-padded   *)
    EX, S1, S2, RC: Byte;               (* CP/M internal stuff                *)
    AL: array[0..15] of Byte;           (* CP/M internal stuff                *)
    CR: Byte;                           (* CP/M internal stuff                *)
    RL: Integer; RH: Byte;              (* 24 bit random record number        *)
    SL: Integer; SH: Byte;              (* Record count, not part of CP/M FCB *)
    IsOpen: Boolean;                    (* File is open, not part of CP/M FCB *)
  end;

procedure BlockAssign(var F: FileControlBlock; S: String);
var
  I, L, P, Q: Integer;
begin
  if LastError <> 0 then Exit;

  with F do
  begin
    L := Length(S);

    if (L > 1) and (S[2] = ':') then
    begin
      DR := Ord(UpCase(S[1])) - 64;
      Delete(S, 1, 2);
      Dec(L, 2);
    end
    else DR := 0;

    IsOpen := False;

    P := Pos('.', S);
    if P = 0 then P := L + 1;

    Q := P - 1;
    if Q > 8 then Q := 8;

    for I := 1 to Q do FN[I - 1] := UpCase(S[I]);
    for I := Q + 1 to 8 do FN[I - 1] := ' ';

    Q := L - P;
    if Q > 3 then Q := 3;

    for I := 1 to Q do TN[I - 1] := UpCase(S[P + I]);
    for I := Q + 1 to 3 do TN[I - 1] := ' ';
(*
    Write(DR, ':');
    for I := 0 to 7 do Write(FN[I]);
    Write('.');
    for I := 0 to 2 do Write(TN[I]);
    WriteLn;
*)
  end;
end;

procedure BlockErase(var F: FileControlBlock);
begin
  if LastError <> 0 then Exit;
  BDosCatch(19, Addr(F));
end;

procedure BlockRename(var F: FileControlBlock; S: String);
var
  G: FileControlBlock;
  A: Byte;
begin
  if LastError <> 0 then Exit;
  BlockAssign(G, S);
  if LastError <> 0 then Exit;
{$ifndef SYS_CPM3}
  (* CP/M 2.2's BDOS doesn't check whether the new name exists and creates
     a second directory entry with it (the CCP's REN checks this itself).
     CP/M 3 checks it. Open, not Search First, because the latter would
     copy a directory record to the current DMA address. *)
  G.EX := 0;
  G.S2 := 0;
  if BDos(15, Addr(G)) <> 255 then
  begin
    LastError := 255;
    Exit;
  end;
{$endif}
  Move(G, F.AL, 12);
  BDosCatch(23, Addr(F));
end;

procedure BlockReset(var F: FileControlBlock);
var
  A: Byte;
begin
  if LastError <> 0 then Exit;

  with F do
  begin
    EX := 0;
    S1 := 0;
    S2 := 0;
    RC := 0;
    CR := 0;

    RL := 0;
    RH := 0;

    BDosCatch(15, Addr(F));
    (* No check here: CP/M 2.2 defines no return value for function 35, and
       DR's BDOS always returns 255 (its directory search ran to the end). *)
    if LastError = 0 then A := BDos(35, Addr(F));

    SL := RL; SH := RH;

    RL := 0;
    RH := 0;

    IsOpen := LastError = 0;
 end;
end;

procedure BlockRewrite(var F: FileControlBlock);
var
  A: Byte;
begin
  if LastError <> 0 then Exit;

  with F do
  begin
    EX := 0;
    S1 := 0;
    S2 := 0;
    RC := 0;
    CR := 0;

    RL := 0;
    RH := 0;

    SL := 0;
    SH := 0;
  end;

  A := BDos(*Catch*)(19, Addr(F));
  BDosCatch(22, Addr(F));

  F.IsOpen := LastError = 0;
end;

procedure BlockClose(var F: FileControlBlock);
begin
  (* Closing an unopened FCB could overwrite the directory entry of an
     existing file with the same name. TP3 silently ignores it, too. *)
  if not F.IsOpen then Exit;

  BDosCatch(16, Addr(F));
  F.IsOpen := False;
end;

function BlockFilePos(var F: FileControlBlock): Integer;
begin
  BlockFilePos := F.RL;
end;

function BlockFileSize(var F: FileControlBlock): Integer;
var
  I: Integer;
begin
  BlockFileSize := F.SL;
end;

function BlockEof(var F: FileControlBlock): Boolean;
begin
  with F do
    BlockEof := (RL = SL) and (RH = SH);
end;

procedure BlockSeek(var F: FileControlBlock; I: Integer);
begin
  if LastError <> 0 then Exit;

  F.RL := I;
end;

procedure BlockBlockRead(var F: FileControlBlock; var Buffer; Count: Integer; var Actual: Integer);
var
  DMA: Integer;
begin
  if LastError <> 0 then Exit;

  DMA := Addr(Buffer);
  Actual := 0;

  while Count > 0 do
  begin
    BDosCatch(26, DMA);
    BDosCatch(33, Addr(F));

    (* 1 is unwritten data within an extent, 4 an unwritten extent (for
       example right after a file of exactly 16K). Both mean end of file. *)
    if (LastError = 1) or (LastError = 4) then
    begin
      LastError := 0;
      Exit;
    end;

    if LastError <> 0 then Exit;

    Inc(F.RL);
    Inc(DMA, 128);
    Inc(Actual);
    Dec(Count);
  end;
end;

procedure BlockBlockWrite(var F: FileControlBlock; var Buffer; Count: Integer; var Actual: Integer);
var
  DMA: Integer;
begin
  if LastError <> 0 then Exit;

  DMA := Addr(Buffer);
  Actual := 0;

  while Count > 0 do
  begin
    BDosCatch(26, DMA);
    BDosCatch(34, Addr(F));

    if LastError <> 0 then Exit;

    Inc(F.RL);
    Inc(DMA, 128);
    Inc(Actual);
    Dec(Count);

    if F.RL > F.SL then F.SL := F.RL;
  end;
end;

{$i files.pas}

(* -------------------------------------------------------------------------- *)
(* --- Pascal Compiler ------------------------------------------------------ *)
(* -------------------------------------------------------------------------- *)

program Pasta;

{$mode delphi}

uses
  {$ifdef darwin} BaseUnix, {$endif} SysUtils, Keyboard, Dos, Math, Process;

{$i rtl/version.inc}

(* -------------------------------------------------------------------------- *)
(* --- Utility functions ---------------------------------------------------- *)
(* -------------------------------------------------------------------------- *)

(**
 * Returns the compiler version in human-readable form, e.g. 100 -> "1.00".
 *)
function VersionStr: String;
var
  S: String;
begin
  S := IntToStr(Version);
  Insert('.', S, Length(S) - 1);
  VersionStr := S;
end;

function ReplaceChar(S: String; C, D: Char): String;
var
  I: Integer;
begin
  for I := 1 to Length(S) do
    if S[I] = C then S[I] := D;

  ReplaceChar := S;
end;

(**
 * Converts the given string to upper case.
 *)
function UpperStr(S: String): String;
var
  I: Integer;
begin
  for I := 1 to Length(S) do S[I] := UpCase(S[I]);
  UpperStr := S;
end;

(**
 * Converts the given string to lower case.
 *)
function LowerStr(S: String): String;
var
  I: Integer;
begin
  for I := 1 to Length(S) do S[I] := LowerCase(S[I]);
  LowerStr := S;
end;

function IsAlpha(C: Char): Boolean;
begin
  if (C >= 'a') and (C <= 'z') then
    IsAlpha := True
  else if (C >= 'A') and (C <= 'Z') then
    IsAlpha := True
  else
    IsAlpha := False;
end;

(**
 * Converts the given integer to a string.
 *)
function IntToStr(I: Integer): String;
const
  N = 0;
var
  S: String;
begin
  Str(I, S);
  IntToStr := S;
end;

(**
 * Converts the given integer to a hex number of the given length.
 *)
function IntToHex(Value, Digits: Integer): String;
const
  Hex: String[16] = '0123456789ABCDEF';
var
  S: String;
begin
  S := '';

  while (Value <> 0) or (Digits > 0) do
  begin
    S := Hex[1 + Value and 15] + S;
    Value := Value shr 4;
    Digits := Digits - 1;
  end;

  IntToHex := S;
end;

(**
 * Pads the string with spaces at the end, so it has at least the given number
 * of characters.
 *)
function PadStr(S: String; N: Integer): String;
const
  Spaces = '                ';
begin
  if Length(S) >= Abs(N) then
    PadStr := S
  else
  begin
    while Length(S) < N do
      S := S + Spaces;
    PadStr := Copy(S, 1, N);
  end
end;

(**
 * Trims the given string by removing all characters <= ' ' from left and right
 * sides.
 *)
function TrimStr(S: String): String;
var
  I, J: Integer;
begin
  I := 1;
  while ((I <= Length(S)) and (S[I] <= ' ')) do
    I := I + 1;
  J := Length(S) + 1;
  while ((J > I) and (S[J-1] <= ' ')) do
    J := J - 1;
  TrimStr := Copy(S, I, J - I);
end;

(**
 * Checks if the given string starts with the given substring.
 *)
function StartsWith(Str, SubStr: String): Boolean;
begin
  if Length(Str) < Length(SubStr) then
  begin
    StartsWith := False;
    Exit;
  end;

  SetLength(Str, Length(SubStr));
  StartsWith := Str = SubStr;
end;

(**
 * Checks if the given string starts with the given substring.
 *)
function EndsWith(Str, SubStr: String): Boolean;
begin
  if Length(Str) < Length(SubStr) then
  begin
    EndsWith := False;
    Exit;
  end;

  EndsWith := Copy(Str, Length(Str) - Length(SubStr) + 1, 255) = SubStr;
end;

(**
 * Encodes the given floating-point number (enclosed in a string) the way
 * the Real type needs it.
 *)
function EncodeReal(S: String): String;
var
  Number, Mantissa: Extended;
  Sign: Boolean;
  Exponent, I: Integer;
  Bytes: array[0..5] of Byte;
begin
  Val(S, Number);
  Sign := False;
  Mantissa := 0;
  Exponent := 0;

  if Number = 0 then
  begin
    EncodeReal := '$0000,$0000,$0000';
    Exit;
  end;

  if Number < 0 then
  begin
    Sign := True;
    Number := -Number;
  end;

  FRExp(Number, Mantissa, Exponent);

  if Exponent < -127 then
  begin
    EncodeReal := '$0000,$0000,$0000';
    Exit;
  end;

  Bytes[0] := Exponent + 128;

  for I := 5 downto 1 do
  begin
    Mantissa := Mantissa * 256;
    Bytes[I] := Trunc(Mantissa);
    Mantissa := Frac(Mantissa);
  end;

  if not Sign then Dec(Bytes[5], 128);

  // TODO: If the 11.th. hex digit is larger than 7 the
  // number should be rounded by adding 1 to BCDEH.

  EncodeReal := '0x' + IntToHex(Bytes[1], 2) + IntToHex(Bytes[0], 2) + ',' +
                '0x' + IntToHex(Bytes[3], 2) + IntToHex(Bytes[2], 2) + ',' +
                '0x' + IntToHex(Bytes[5], 2) + IntToHex(Bytes[4], 2);
end;

(**
 * Checks whether the given floating-point literal is one the Real type and
 * the run-time conversion (Val, Read) accept. The rules are those of CNVN
 * in math48, so that a literal and the same text passed to Val agree: the
 * exponent has to be in -38..37, there may be no more than 38 decimals, and
 * the value has to stay below 2^127 (about 1.7E+38). A value too small to
 * represent is not an error, it becomes zero.
 *
 * CNVN scales the digits by the power of ten with a single FPMUL, which
 * reports an overflow as soon as the two binary exponents add up to more
 * than 127, even where the normalized product would still fit. This is why
 * 15E37 is fine and 16E37 is not, in TP3 as well, and why the same test is
 * made here.
 *)
function RealInRange(S: String): Boolean;
var
  Number, Mantissa: Extended;
  P, Dot, Exponent, Code, E1, E2: Integer;
begin
  P := Pos('E', UpperStr(S));
  if P = 0 then P := Length(S) + 1;

  Dot := Pos('.', S);
  if (Dot <> 0) and (P - Dot - 1 > 38) then Exit(False);

  Val(Copy(S, 1, P - 1), Number, Code);
  if (Code <> 0) or (Number >= 1.7014118346046923E38) then Exit(False);

  if P > Length(S) then Exit(True);

  if Length(S) - P > 4 then Exit(False);
  Val(Copy(S, P + 1, 255), Exponent, Code);
  if (Code <> 0) or (Exponent < -38) or (Exponent > 37) then Exit(False);

  if (Number = 0) or (Exponent <= 0) then Exit(True);

  FRExp(Number, Mantissa, E1);
  FRExp(IntPower(10.0, Exponent), Mantissa, E2);
  RealInRange := E1 + E2 <= 127;
end;

function NativeToPosix(Native: String): String;
begin
  {$ifdef windows}
  NativeToPosix := ReplaceChar(Native, '\', '/');
  {$else}
  NativeToPosix := Native;
  {$endif}
end;

function PosixToNative(Posix : string): string;
begin
  {$ifdef windows}
  PosixToNative := ReplaceChar(Posix, '/', '\');
  {$else}
  PosixToNative := Posix;
  {$endif}
end;

(**
 * Returns the parent directory of the given directory.
 *)
function ParentDir(DirName: String): String;
var
  I: Integer;
begin
  I := Length(DirName);
  while (I > 0) and (DirName[I] <> '/') do
    I := I - 1;

  ParentDir := Copy(DirName, 1, I - 1);
end;

(**
 * Returns the name part of a path only.
 *)
function NameOnly(Path: String): String;
var
  I: Integer;
begin
  I := Length(Path);
  while (I > 0) and (Path[I] <> '/') do
    I := I - 1;

  NameOnly := Copy(Path, I + 1, 255);
end;

(**
 * Changes the extension of the given filename to a new one (or appends it, if
 * there is no file extension at all. The new extension is supposed to start
 * with a dot.
 *)
function ChangeExt(FileName, NewExt: String): String;
var
  I: Integer;
begin
  I := Length(FileName);
  while (I > 0) and (FileName[I] <> '.') and (FileName[I] <> '/') do
    I := I - 1;

  if (I = 0) or (FileName[I] = '/') then
    ChangeExt := FileName + NewExt
  else
    ChangeExt := Copy(FileName, 1, I - 1) + NewExt;
end;

(**
 *
 *)
function FAbsolute(Name: String): String;
begin
  FAbsolute := NativeToPosix(FExpand(Name));
end;

(**
 * Returns a given file name as a relative file name based on the current
 * directory if that it possible (i.e. if is contained in that directory).
 * Otherwise it stays unchanged.
 *)
function FRelative(Name: String): String;
var
  Dir: String;
begin
  Dir := FAbsolute('.') + '/';
  if Copy(Name, 1, Length(Dir)) = Dir then
    FRelative := Copy(Name, Length(Dir) + 1, 255)
  else
    FRelative := Name;
end;

function IsRelative(Path: String): Boolean;
begin
  IsRelative := False;

  if Length(Path) >= 1 then
  begin
    if Path[1] = '/' then Exit;

    if Length(Path) >= 2 then
    begin
      if IsAlpha(Path[1]) and (Path[2] = ':') then
      begin
        if (Length(Path) >= 3) and (Path[3] = '/') then Exit;
        WriteLn('Warning: "', Path, '" can lead to trouble.');
      end;
    end;
  end;

  IsRelative := True;
end;

(**
 * Returns the size of the given file, or -1 if the file does not exist.
 *)
function FSize(Name: String): Integer;
var
  F: File;
  SaveMode: Integer;
begin
  SaveMode := FileMode;
  FileMode := 0;

  {$I-}
  Assign(F, PosixToNative(Name));
  Reset(F, 1);
  if IOResult = 0 then
  begin
    FSize := FileSize(F);
    Close(F);
  end
  else FSize := -1;
  {$I+}

  FileMode := SaveMode;
end;

(**
 * Copies a file, returns Boolean reflecting success or failure.
 *)
function CopyFile(SrcName, DstName: String): Boolean;
var
  Src, Dst: File;
  Buffer: array[0..511] of Byte;
  Count: Integer;
begin
  {$I-}
  Assign(Dst, DstName);
  Rewrite(Dst, 1);

  Assign(Src, SrcName);
  Reset(Src, 1);

  BlockRead(Src, Buffer, 512, Count);

  while (IOResult = 0) and (Count <> 0) do
  begin
    BlockWrite(Dst, Buffer, Count);
    BlockRead(Src, Buffer, 512, Count);
  end;

  Close(Src);
  Close(Dst);
  {$I+}

  CopyFile := IOResult = 0;
end;

{$ifdef darwin}
function ResolveLink(const APath: string): string;
var
  Buf: array[0..255] of char;
  Len: Integer;
  S: String;
begin
  Len := fpReadLink(PChar(APath), Buf, SizeOf(Buf));
  if Len = -1 then
    ResolveLink := APath
  else
  begin
    SetString(S, Buf, Len);
    ResolveLink := S;
  end;
end;
{$endif}

(**
 * Returns the compiler's home directory (where it is installed).
 *)
function GetHomeDir: String;
var
  S: String;
begin
  {$ifdef darwin}
  S := ParentDir(ParamStr(0));
  if S = '' then
  begin
    RunCommand('which', [ParamStr(0)], S);
    S := ParentDir(ResolveLink(TrimStr(S)));
  end
  else S := FAbsolute(S);
  {$else}
  S := ParentDir(FAbsolute(NativeToPosix(ParamStr(0))));
  if S = '' then S := FAbsolute('.');
  {$endif}
  GetHomeDir := S;
end;

(**
 * Returns the user's home directory (where we expect the config).
 *)
function GetUserDir: String;
begin
  {$ifdef windows}
  GetUserDir := NativeToPosix(GetEnv('USERPROFILE'));
  {$else}
  GetUserDir := NativeToPosix(GetEnv('HOME'));
  {$endif}
end;

var
  LastExitCode: Integer = 0;

(**
 * Replacement for Dos.Exec based on ExecuteProcess, since Dos.Exec cuts the
 * command line off after 255 characters, which is too short for Fuse. Splits
 * the command line into arguments the same way. Like the original, it sets
 * DosError, and DosExitCode below returns the program's exit code. Note that
 * ExecuteProcess also raises EOSError if the program exits with 127, which is
 * what the shell returns for a command it cannot find.
 *
 * To go back to Dos.Exec (e.g. without SysUtils), just remove this procedure,
 * DosExitCode and LastExitCode.
 *)
procedure Exec(const Path, ComLine: String);
begin
  DosError := 0;
  LastExitCode := 0;
  try
    LastExitCode := ExecuteProcess(Path, ComLine);
  except
    on EOSError do DosError := 2;
  end;
end;

(**
 * Replaces Dos.DosExitCode to go with Exec above.
 *)
function DosExitCode: Integer;
begin
  DosExitCode := LastExitCode;
end;

var
  (**
   * Set when Execute could not start a program. Checked by the self test,
   * which has to fail if a tool is missing.
   *)
  ExecuteFailed: Boolean = False;

(**
 * Executes the given program with the given arguments.
 *)
procedure Execute(Path, Args: String);
begin
  (* When Output is a pipe, it's buffered, so the program's output would
     appear in the middle of ours. *)
  Flush(Output);

  {$ifndef windows}
  if EndsWith(Path, '.exe') then
    Exec('/bin/sh', '-c "mono ''' + Path + ''' ' + Args + '"')
  {$ifdef darwin}
  else if EndsWith(Path, '.app') then
    Exec('/bin/sh', '-c "open -n -W -a ''' + Path + ''' --args ' + Args + '"')
  {$endif}
  else
    Exec('/bin/sh', '-c "''' + Path + ''' ' + Args + '"');
  {$else}
  Args := ReplaceChar(Args, '''', '"');
  Exec(Path, Args);
  {$endif}

  if DosError <> 0 then
  begin
    ExecuteFailed := True;
    {$ifdef windows}
    WriteLn('The program "', PosixToNative(Path), '" cannot be executed.');
    {$endif}
    WriteLn('Is it installed? If so, please check your PATH and/or your ~/.pasta80.cfg file.');
  end;
end;

procedure DeleteFile(const Name: String);
var
  F: File;
begin
  Assign(F, Name);
  {$i-}
  Erase(F);
  IOResult;
  {$i+}
end;

procedure CleanDir(const Dir: String);
var
  R: SearchRec;
  F: File;
begin
  FindFirst(Dir + '/*', Archive, R);
  while DosError = 0 do
  begin
    Assign(F, Dir + '/' + R.Name);
    Erase(F);
    FindNext(R);
  end;

  FindClose(R);
end;

function StrFromFile(const FileName: string): String;
var
  T: Text;
  A, S: String;
begin
  A := '';
  Assign(T, FileName);
  {$i-}
  Reset(T);
  while not Eof(T) do
  begin
    ReadLn(T, S);
    if Length(A) <> 0 then A := A + #10;
    A := A + S;
  end;
  Close(T);
  if IOResult <> 0 then
    WriteLn('Warning: Cannot read ''', FileName, '. Assuming empty.');
  {$i+}
  StrFromFile := A;
end;

procedure StrToFile(const S, FileName: string);
var
  T: Text;
begin
  Assign(T, FileName);
  {$i-}
  Rewrite(T);
  WriteLn(T, S);
  Close(T);
  {$i+}

  if IOResult <> 0 then
    WriteLn('Warning: Cannot write ''', FileName, '. Assuming empty.');
end;

(**
 * Checks whether the given buffer starts with a +3DOS header that describes
 * a BASIC program.
 *)
function IsBasicHeader(const Buffer: array of Byte; Count: Integer): Boolean;
const
  Signature = 'PLUS3DOS';
var
  I: Integer;
begin
  IsBasicHeader := (Count >= 128) and (Buffer[15] = 0);
  for I := 0 to 7 do
    if Buffer[I] <> Ord(Signature[I + 1]) then IsBasicHeader := False;
end;

(**
 * Checks whether the given file is a BASIC program with +3DOS header, which
 * is what the ZX loaders need to be.
 *)
function IsBasicLoader(const FileName: String): Boolean;
var
  F: File;
  Buffer: array[0..127] of Byte;
  Count: Integer;
begin
  IsBasicLoader := False;

  {$i-}
  Assign(F, FileName);
  Reset(F, 1);
  if IOResult <> 0 then Exit;

  BlockRead(F, Buffer, SizeOf(Buffer), Count);
  IsBasicLoader := (IOResult = 0) and IsBasicHeader(Buffer, Count);

  Close(F);
  IOResult;
  {$i+}
end;

(**
 * Adjusts the CLEAR statement that opens a BASIC loader in +3DOS format to the
 * given RAMTOP. Everything else in the loader is supposed to be derived from
 * RAMTOP at runtime. A loader that doesn't follow this convention is left
 * alone (with a warning). Returns False only for actual I/O errors.
 *)
function PatchLoader(const FileName: String; RamTop: Integer): Boolean;
var
  F: File;
  Buffer: array[0..143] of Byte;
  Count, I: Integer;
  S: String;
  Ok: Boolean;
begin
  PatchLoader := False;

  {$i-}
  Assign(F, FileName);
  Reset(F, 1);
  if IOResult <> 0 then Exit;

  BlockRead(F, Buffer, SizeOf(Buffer), Count);
  if IOResult <> 0 then
  begin
    Close(F);
    IOResult;
    Exit;
  end;

  (* Expected: +3DOS header, BASIC program, first line "CLEAR nnnnn" with the
   * number in small integer form, and a RAMTOP that also has five digits. *)
  Ok := (Count = SizeOf(Buffer)) and IsBasicHeader(Buffer, Count)
    and (Buffer[132] = $FD) and (Buffer[138] = $0E)
    and (Buffer[139] = 0) and (Buffer[140] = 0)
    and (RamTop >= 10000) and (RamTop <= 65535);

  for I := 133 to 137 do
    Ok := Ok and (Chr(Buffer[I]) in ['0'..'9']);

  if Ok then
  begin
    S := IntToStr(RamTop);
    for I := 1 to 5 do Buffer[132 + I] := Ord(S[I]);
    Buffer[141] := RamTop and $FF;
    Buffer[142] := RamTop shr 8;
    Buffer[143] := 0;

    Seek(F, 133);
    BlockWrite(F, Buffer[133], 11);
  end
  else
    WriteLn('Warning: Unable to patch loader');

  Close(F);
  PatchLoader := IOResult = 0;
  {$i+}
end;

(* -------------------------------------------------------------------------- *)
(* --- Config handling ------------------------------------------------------ *)
(* -------------------------------------------------------------------------- *)

type
  (**
   * The platforms we currently support. --cpm is CP/M 2.2, which runs on
   * CP/M 3, too. --cpm3 needs CP/M 3 and uses its features.
   *)
  TBinaryType = (btCPM, btCPM3, btZX, btZX128, btZXN, btAgon, btMSX1, btMSX2);

  (**
   * The possible output formats.
   *)
  TTargetFormat = (tfBinary, tfPlus3Dos, tfTape, tfSnapshot, tfRunDir, tfMOSlet);

  (**
   * A range of valid addresses, both inclusive. Min = Max means the address
   * is fixed and can't be changed.
   *)
  TAddrRange = record
    Min, Max: Integer;
  end;

const
  (**
   * Default start addresses per platform.
   *)
  DefaultOrigins: array[TBinaryType] of Integer = (
    $0100, $0100, $8000, $8000, $8000, $0000, $0100, $0100
  );

  (**
   * Valid start addresses per platform.
   *)
  OriginRanges: array[TBinaryType] of TAddrRange = (
    (Min: $0100; Max: $0100),
    (Min: $0100; Max: $0100),
    (Min: $6000; Max: $FFFF),
    (Min: $6000; Max: $FFFF),
    (Min: $6000; Max: $FFFF),
    (Min: $0000; Max: $0000),
    (Min: $0100; Max: $0100),
    (Min: $0100; Max: $0100)
  );

  (**
   * Default end addresses (inclusive, top of stack) per platform. On CP/M and
   * MSX this is a conservative guess, so users may go above it. The program
   * checks the actual TPA when it starts. Banked CP/M 3 systems have a larger
   * TPA than CP/M 2.2 (the Next's ends at $F205, tnylpo's at $FEF4). The
   * MSX-DOS TPA ends lower than CP/M's, depending on DOS version and disk
   * interfaces.
   *)
  DefaultLimits: array[TBinaryType] of Integer = (
    $DFFF, $EFFF, $FFFF, $FFFF, $FFFF, $FFFF, $CFFF, $CFFF
  );

  (**
   * Highest end addresses per platform when overlays are in use, since the
   * overlay window sits at the top of memory.
   *)
  OverlayLimits: array[TBinaryType] of Integer = (
    $FFFF, $FFFF, $FFFF, $BFFF, $DFFF, $DFFF, $FFFF, $FFFF
  );

  (**
   * Lowest end address that can be set by the user.
   *)
  MinLimit = $0FFF;

var
  (**
   * The type of binary we are generating.
   *)
  Binary: TBinaryType = btCPM;

  (**
   * The format we are producing.
   *)
  Format: TTargetFormat = tfBinary;

  (**
   * Custom origin of program, or -1 if no custom origin has been set.
   *)
  AddrOrigin: Integer = -1;

  (**
   * Custom end address of program (inclusive), or -1 if no custom end address
   * has been set.
   *)
  AddrLimit: Integer = -1;

  StackSize: Integer = 4096;

  Overlays: Boolean = True;
  Release: Boolean = False;
  KeepInt: Boolean = False;
  UsePrinter: Boolean = False;

  (**
   * Whether the CP/M terminal is a VT100 (ANSI) instead of a VT52.
   *)
  UseVT100: Boolean = False;

  (**
   * The BASIC loader to put in front of the code on the ZX targets, set by
   * --loader. Empty means the stock one from misc/ that fits the target.
   *)
  LoaderFile: String = '';

  (**
   * The command line arguments to be applied when starting the program,
   * for platforms that support it. Currently only used internally during
   * self-testing.
   *)
   StartParams: String = '';

var
  HomeDir, SjAsmCmd, NanoCmd, CodeCmd, TnylpoCmd, FuseCmd: String;
  MonkeyCmd, CSpectCmd, ImagePath, FabAgonDir: String;
  OpenMsxCmd, MsxDisk, MsxArgs: String;
  AltEditor: Boolean;

var
  SrcFile, AsmFile, BinFile: String;

(**
 * Tries to setup the compiler's home directory and the paths to various tools,
 * first by "guessing" via "which", then by loading a config file.
 *)
procedure LoadConfig;
var
  T: Text;
  UserDir, S, Key, Value: String;
  P: Integer;
begin
  HomeDir := GetHomeDir;
  UserDir := GetUserDir;

  SjAsmCmd  := 'sjasmplus';
  NanoCmd   := 'nano';
  CodeCmd   := 'code';
  TnylpoCmd := 'tnylpo';
  FuseCmd   := {$ifdef darwin} 'Fuse.app' {$else} 'fuse' {$endif};
  MonkeyCmd := 'hdfmonkey';
  CSpectCmd := {$ifndef windows} 'CSpect.exe' {$else} 'CSpect' {$endif};
  ImagePath := 'tbblue.img';
  OpenMsxCmd := {$ifdef darwin} 'openMSX.app' {$else} 'openmsx' {$endif};
  MsxDisk   := 'nextor';
  MsxArgs   := '';

  {$I-}
  Assign(T, UserDir + '/.pasta80.cfg');
  Reset(T);
  if IOResult = 0 then
  begin
    while not Eof(T) do
    begin
      ReadLn(T, S);
      if not StartsWith(S, '#') and (Length(S) <> 0) then
      begin
        P := Pos('=', S);
        if P <> 0 then
        begin
          Key := LowerStr(TrimStr(Copy(S, 1, P - 1)));
          Value := NativeToPosix(TrimStr(Copy(S, P + 1, Length(S))));

          if StartsWith(Value, '~') then
            Value := UserDir + Copy(Value, 2, 255);

          if (Key = 'home') or (Key = 'pasta') then
            HomeDir := Value
          else if Key = 'assembler' then
            SjAsmCmd := Value
          else if Key = 'editor' then
            NanoCmd := Value
          else if Key = 'vscode' then
            CodeCmd := Value
          else if Key = 'tnylpo' then
            TnylpoCmd := Value
          else if Key = 'fuse' then
            FuseCmd := Value
          else if Key = 'hdfmonkey' then
            MonkeyCmd := Value
          else if Key = 'cspect' then
            CSpectCmd := Value
          else if Key = 'image' then
            ImagePath := Value
          else if (Key = 'agon') or (Key = 'fabagon') then
            FabAgonDir := Value
          else if Key = 'openmsx' then
            OpenMsxCmd := Value
          else if Key = 'msxdisk' then
            MsxDisk := Value
          else if Key = 'msxargs' then
          begin
            (* Arguments can contain more paths, so expand those, too. *)
            P := Pos(' ~/', Value);
            while P <> 0 do
            begin
              Value := Copy(Value, 1, P) + UserDir + Copy(Value, P + 2, Length(Value));
              P := Pos(' ~/', Value);
            end;
            MsxArgs := Value;
          end
          else
          begin
            WriteLn('Invalid config key: ' + Key);
            Halt;
          end;
        end;
      end;
    end;
    Close(T);
  end
  else
  begin
    WriteLn('Warning: File ~/.pasta80.cfg not found. Please consider creating it.');
    WriteLn;
  end;
  {$I+}

  AltEditor := GetEnv('TERM_PROGRAM') = 'vscode'; // Are we running inside VSC?
end;

procedure WriteCheck(B: Boolean);
begin
  if B then Write('[X] ') else Write('[ ] ');
end;

function CheckPath(const Src: String; var Dst: String): Boolean;
const
  Cmd = {$ifdef windows} 'where' {$else} 'which' {$endif};
  {$ifdef darwin}
  Fuse = '/Applications/Fuse.app/Contents/MacOS/Fuse';
  OpenMsx = '/Applications/openMSX.app/Contents/MacOS/openmsx';
  {$endif}
begin
  if Pos('/', Src) <> 0 then
  begin
    Dst := FAbsolute(Src);
    {$ifdef windows}
    if not EndsWith(Dst, '.exe') then Dst := Dst + '.exe';
    {$endif}
    CheckPath := FSize(Dst) <> -1;
  end
  {$ifdef darwin}
  else if Src = 'Fuse.app' then
  begin
    if FSize(Fuse) <> -1 then
    begin
      Dst := Fuse;
      CheckPath := True;
    end
    else if FSize(GetHomeDir + Fuse) <> -1 then
    begin
      Dst := GetHomeDir + Fuse;
      CheckPath := True;
    end
    else
    begin
      Dst := Src;
      CheckPath := False;
    end
  end
  else if Src = 'openMSX.app' then
  begin
    Dst := OpenMsx;
    if FSize(Dst) = -1 then Dst := GetUserDir + OpenMsx;
    if FSize(Dst) <> -1 then
      CheckPath := True
    else
    begin
      Dst := Src;
      CheckPath := False;
    end;
  end
  {$endif}
  else
  begin
    if RunCommand(Cmd, Src, Dst) then
    begin
      Dst := TrimStr(Dst);
      CheckPath := True;
    end
    else CheckPath := False;
  end;
end;

procedure Doctor;
var
  S: String;
begin
  S := GetUserDir + '/.pasta80.cfg';

  WriteLn;
  WriteLn('--- Settings ---');
  WriteLn;
  WriteCheck(FSize(S) <> -1);
  WriteLn('Read from: ', S);
  WriteLn;
  WriteLn('--- Compiler ---');
  WriteLn;
  WriteCheck(FSize(HomeDir + '/rtl/system.pas') <> -1);
  Writeln('Directory: ', HomeDir);
  WriteCheck(CheckPath(SjAsmCmd, S));
  Writeln('Assembler: ', S);
  WriteLn;
  WriteLn('--- Mini IDE ---');
  WriteLn;
  if AltEditor then
    WriteCheck(CheckPath(CodeCmd, S))
  else
    WriteCheck(CheckPath(NanoCmd, S));
  Writeln('Editor   : ', S);
  WriteLn;
  WriteCheck(CheckPath(TnylpoCmd, S));
  Writeln('Tnylpo   : ', S);
  WriteCheck(CheckPath(FuseCmd, S));
  Writeln('Fuse     : ', S);
  WriteCheck(CheckPath(CSpectCmd, S));
  Writeln('CSpect   : ', S);
  WriteCheck(CheckPath(FabAgonDir + '/fab-agon-emulator', S));
  Writeln('Fab Agon : ', ParentDir(S));
  WriteCheck(CheckPath(OpenMsxCmd, S));
  Writeln('OpenMSX  : ', S);
  WriteLn;
  WriteLn('--- SpecNext ---');
  WriteLn;
  WriteCheck(FSize(ImagePath) <> -1);
  Writeln('SD card  : ', ImagePath);
  WriteCheck(CheckPath(MonkeyCmd, S));
  Writeln('HdfMonkey: ', S);
  {$ifndef windows}
  WriteCheck(CheckPath('mono', S));
  Writeln('Mono     : ', S);
  {$endif}
  WriteLn;
  WriteLn('--- MSX ---');
  WriteLn;
  WriteCheck(FSize(MsxDisk + '/COMMAND2.COM') <> -1);
  Writeln('Disk dir : ', MsxDisk);
  WriteCheck(MsxArgs <> '');
  Writeln('Arguments: ', MsxArgs);
  WriteLn;
end;

procedure Emit(Tag, Instruction, Comment: String); forward;
procedure EmitI(S: String); forward;
procedure Error(Message: String); forward;
procedure SetLibrary(FileName: String); forward;

(* -------------------------------------------------------------------------- *)
(* --- Input ---------------------------------------------------------------- *)
(* -------------------------------------------------------------------------- *)

type
  (**
   * Represents a source file being processed. We maintain a linked list of such
   * sources that we treat like a stack to deal with (potentially nested)
   * includes.
   *)
  PSource = ^TSource;
  TSource = record
    Name: String;
    Input:  Text;
    Buffer: String;
    Line:   Integer;
    Column: Integer;
    Next: PSource;
  end;

var
  (**
   * The pointer to the current source file.
   *)
  Source: PSource;

(**
 * Open the given input file. The same procedure is called for the initial
 * input file and for all nested includes.
 *)
procedure OpenInput(FileName: String);
var
  Tmp: PSource;
begin
  if (Source <> nil) and IsRelative(FileName) then
    FileName := ParentDir(FAbsolute(Source^.Name)) + '/' + FileName;

  Tmp := Source;
  while Tmp <> nil do
  begin
    if Tmp^.Name = FileName then Error('Cyclic include');
    Tmp := Tmp^.Next;
  end;

  New(Tmp);

  with Tmp^ do
  begin
    Name := FileName;
    {$I-}
    Assign(Input, FileName);
    Reset(Input);
    if IOResult <> 0 then
    begin
      Dispose(Tmp);
      Error('File "' + PosixToNative(FileName) + '" not found');
    end;
    {$I+}
    Buffer := '';
    Line := 0;
    Column := 1;
    Next := Source;
  end;

  Source := Tmp;
end;

(**
 * Closes the current input file and resumes scanning/parsing of the enclosing
 * input file (if one exists).
 *)
procedure CloseInput;
var
  Tmp: PSource;
begin
  Tmp := Source;
  Source := Tmp^.Next;
  Close(Tmp^.Input);
  Dispose(Tmp);
end;

procedure EmitC(S: String); forward;

(**
 * Returns (and consumes) the next input character. This function is called
 * routinely by the scanner.
 *)
function GetChar: Char;
begin
  with Source^ do
  begin
    if Column > Length(Buffer) then
    begin
      if Eof(Input) then
      begin
        if Next <> nil then
        begin
          CloseInput;
          GetChar := ' ';
          Exit;
        end
        else Error('Unexpected end of source');
      end;

      ReadLn(Input, Buffer);
      EmitC('[' + IntToStr(Line) + '] ' + Buffer); // TODO Make this configurable?
      Buffer := Buffer + #13;
      Line := Line + 1;
      Column := 1;
    end;

    GetChar := Buffer[Column];
    Inc(Column);
  end;
end;

(**
 * Pushes back a single character. This - admittedly slightly ugly - procedure
 * is called by the scanner. It must not be called at the beginning of a line
 * or source code file, but this never happens.
 *)
procedure UngetChar;
begin
  Source^.Column := Source^.Column - 1;
end;

(* -------------------------------------------------------------------------- *)
(* --- String table --------------------------------------------------------- *)
(* -------------------------------------------------------------------------- *)

function GetLabel(Prefix: String): String; forward;

type
  (**
   * A linked list of string constants used in the program. No duplicates. The
   * strings are written at the end of parsing each overlay and at the end of
   * the main program.
   *
   * TODO Make this a hash table in case we want to run on 8 bit.
   * TODO Add something similar for Real constants and maybe for set constants.
   *)
  PStringLiteral = ^TStringLiteral;
  TStringLiteral = record
    Tag: String;
    Value: String;
    Next: PStringLiteral;
  end;

var
  (**
   * The head of our list.
   *)
  Strings: PStringLiteral;

(**
 * Adds a string to the list and returns a label under which it is accessible
 * for assembly code. If the string is already part of the list the existing
 * label will be returned.
 *)
function AddString(S: String): String;
var
  Temp: PStringLiteral;
begin
  Temp := Strings;
  while Temp <> nil do
  begin
    if Temp^.Value = S then
    begin
      AddString := Temp^.Tag;
      Exit;
    end;
    Temp := Temp^.Next;
  end;

  New(Temp);
  Temp^.Tag := GetLabel('string');
  Temp^.Value := S;
  Temp^.Next := Strings;
  Strings := Temp;
  AddString := Strings^.Tag;
end;

procedure ClearStrings;
var
  Tmp: PStringLiteral;
begin
  while Strings <> nil do
  begin
    Tmp := Strings;
    Strings := Tmp^.Next;
    Dispose(Tmp);
  end;
end;

(* -------------------------------------------------------------------------- *)
(* --- Symbol table --------------------------------------------------------- *)
(* -------------------------------------------------------------------------- *)

type
  TSymbolClass = (scConst, scType, scArrayType, scRecordType, scEnumType,
                  scStringType, scSetType, scSubrangeType, scPointerType,
                  scFileType, scAliasType, scVar, scLabel, scProc, scFunc,
                  scScope);

  (**
   * Boolean properties of a symbol. Not all of them apply to all kinds of
   * symbols.
   *)
  TSymbolFlag = (sfMagic,               // Magics are built into the compiler
                 sfReference,           // Symbol is a reference (var param)
                 sfRegister,            // Register calling convention
                 sfForward,             // Forward-declared procedure/function
                 sfExternal,            // External, to be resolved by assembler
                 sfAlive,               // Needed, according to dependency analysis
                 sfBanked);             // Procedure/function lives in an overlay

  TSymbolFlags = set of TSymbolFlag;

  (**
   * Some forward-defined pointer types needed for our symbol table.
   *)
  PSymbol = ^TSymbol;
  PDependency = ^TDependency;

  (**
   * Represents an entry in our symbol table. The symbol table is a linked list
   * that operates a bit like a stack: New identifiers are put at the front and
   * may shadow existing ones. Identifiers are removed in reverse order once
   * they fall out of scope. Not all fields are used by all kinds of symbols,
   * some have a different meaning depending on the symbol they are used for.
   * "Value", for instance, can be the integer value of a constant, but also the
   * size of a type. This, although working, is slightly ugly and maybe worth a
   * clean-up.
   *)
  TSymbol = record
    Name: String;                       // Name of the symbol
    Kind: TSymbolClass;                 // Kind of the symbol
    DataType: PSymbol;                  // Data type, array type or return type
    ArgTypes: array[0..15] of PSymbol;  // Procedure/function parameter types
    ArgIsRef: array[0..15] of Boolean;  // Procedure/function "var" parameters
    Level: Integer;                     // Level of procedure/function, 0=global
    Value, Value2: Integer;             // Value(s) or size(s) of symbol
    Tag: String;                        // External label or address of symbol
    IndexType: PSymbol;                 // Index type of arrays
    Low, High: Integer;                 // Values of a range or an array index
    Prev, Next: PSymbol;                // Previous and next in linked list
    Flags: TSymbolFlags;                // Boolean properties, see above
    SavedParams: PSymbol;               // Original parameters, forward-case only
    DependsOn: PDependency;             // Procedures/functions this one calls
    CalledInBlock: Integer;             // Last global block calling this one
    BankNo: Byte;
  end;

  (**
   * An entry in the list of dependencies of a global procedure or function,
   * i.e. another global procedure or function it calls (directly or from one
   * of its nested ones). Used for dependency analysis.
   *)
  TDependency = record
    Symbol: PSymbol;                    // The procedure/function called
    Next: PDependency;                  // Next entry, nil at the end
  end;

var
  (**
   * The head (aka newest entry) of our symbol table. Searches for an identifier
   * usually start from here.
   *)
  SymbolTable: PSymbol = nil;

  (**
   * The most recent scope marker.
   *)
  CurrentScope: PSymbol = nil;

  (**
   * The last built-in identifier.
   *)
  LastBuiltIn: PSymbol = nil;

  CurrentBlock: PSymbol = nil;

  (**
   * Number of global blocks seen so far, incremented when entering one. A
   * symbol whose CalledInBlock equals it is already in the dependency list of
   * CurrentBlock, so dependency analysis doesn't have to search that list.
   *)
  BlockCount: Integer = 0;

  (**
   * Nesting level and variable offset. Maintained by compiler.
   *)
  Level, Offset: Integer;

  (**
   * Pointers to several important built-in base types.
   *)
  dtInteger, dtBoolean, dtChar, dtByte, dtString, dtReal, dtPointer, dtFile,
  dtText, dtUnknown: PSymbol;

  (**
   * Pointers to the built-in Mem[] and Port[] pseudo-arrays.
   *)
  MemArray, PortArray: PSymbol;

  (**
   * Pointers to a whole lot of built-in procedures and functions that are
   * considered "magic" and cannot be defined in Pascal. This is mostly because
   * their number or type of parameters is not fixed.
   *)
  AssertProc, BreakProc, ContProc, ExitProc, HaltProc, StrProc, ReadProc,
  ReadLnProc, WriteProc, WriteLnProc, EraseProc, RenameProc, AssignProc,
  ResetProc, RewriteProc, AppendProc, FlushProc, CloseProc, SeekProc,
  SeekEofFunc, SeekEolnFunc, BlockReadProc, BlockWriteProc, FilePosFunc,
  FileSizeFunc, EolFunc, EofFunc, AbsFunc, AddrFunc, DisposeProc, EvenFunc,
  HighFunc, LowFunc, NewProc, OddFunc, OrdFunc, PredFunc, FillProc, IncProc,
  DecProc, ConcatFunc, ValProc, IncludeProc, ExcludeProc, PtrFunc, SizeFunc,
  SuccFunc, BDosFunc, BDosHLFunc, DebugProc, RandomFunc,
  InsertProc, DeleteProc: PSymbol;

  SmartLink: Boolean = True; (* TODO Move elsewhere *)

const
  Banked: Boolean = False;
  CurrentOverlay: Byte = 0;
  CurrentBank: Byte = 0;
  ToastrackBanks: array[0..9] of Byte = (0, 0, 1, 1, 3, 3, 4, 4, 6, 6);

(**
 * Returns whether the current target loads its overlays from files (see
 * ParseFileOverlay and rtl/fileovr.asm), as opposed to keeping them in RAM.
 * It doesn't say whether the program actually has overlays.
 *)
function UsesFileOverlays: Boolean;
begin
  UsesFileOverlays := Binary in [btCPM, btCPM3, btMSX1, btMSX2];
end;

(**
 * Returns whether the current target loads an overlay from its file each time
 * it is needed (CP/M, MSX1), into a window just below the end address. On the
 * MSX2, all overlays are loaded into RAM segments once, at startup, and
 * switching between them is just a matter of mapping (see rtl/mapovr.asm).
 *)
function LoadsOverlaysOnCall: Boolean;
begin
  LoadsOverlaysOnCall := Binary in [btCPM, btCPM3, btMSX1];
end;

(**
 * Returns the program's origin, which can either be the default address for
 * the current target or a custom address set by the user.
 *)
function GetOrigin: Integer;
begin
  if AddrOrigin >= 0 then
    GetOrigin := AddrOrigin
  else
    GetOrigin := DefaultOrigins[Binary];
end;

(**
 * Returns the highest end address possible for the current combination of
 * target, format and (optionally) overlays. Overlays are only known once the
 * program has been parsed, and CurrentOverlay keeps its value until the next
 * compile, so the IDE must not take them into account.
 *)
function GetMaxLimit(WithOverlays: Boolean): Integer;
var
  Res: Integer;
begin
  Res := $FFFF;
  if (Format = tfMOSlet) and (Res > $7FFF) then Res := $7FFF;
  if WithOverlays and (CurrentOverlay <> 0) and (Res > OverlayLimits[Binary]) then
    Res := OverlayLimits[Binary];
  GetMaxLimit := Res;
end;

(**
 * Returns the program's end address (inclusive), which can either be the
 * default address for the current target or a custom address set by the user.
 *)
function GetLimit: Integer;
var
  Res: Integer;
begin
  if AddrLimit >= 0 then
    GetLimit := AddrLimit
  else
  begin
    Res := DefaultLimits[Binary];
    if Res > GetMaxLimit(True) then Res := GetMaxLimit(True);
    GetLimit := Res;
  end;
end;

(**
 * Checks a pair of start and end addresses against what the current
 * combination of target, format and (if already known) overlays allows. Either
 * address may be -1, meaning the default. This is the single place that knows
 * the rules. The command line, the IDE and the compiler itself all use it.
 * Returns an error message, or an empty string if both addresses are fine.
 *)
function CheckRange(Start, Limit: Integer; WithOverlays: Boolean): String;
var
  R: TAddrRange;
  Max: Integer;
  S: String;
begin
  S := '';

  Max := GetMaxLimit(WithOverlays);

  if Start < 0 then Start := DefaultOrigins[Binary];
  if Limit < 0 then
  begin
    Limit := DefaultLimits[Binary];
    if Limit > Max then Limit := Max;
  end;

  R := OriginRanges[Binary];
  if (Start < R.Min) or (Start > R.Max) then
  begin
    if R.Min = R.Max then
      S := 'Start address is fixed at $' + IntToHex(R.Min, 4) + ' for this target.'
    else
      S := 'Start address must be between $' + IntToHex(R.Min, 4)
        + ' and $' + IntToHex(R.Max, 4) + '.';
  end
  else if (Limit < MinLimit) or (Limit > Max) then
  begin
    S := 'End address must be between $' + IntToHex(MinLimit, 4)
      + ' and $' + IntToHex(Max, 4);
    if Max < GetMaxLimit(False) then S := S + ' with overlays';
    S := S + '.';
  end
  else if Start >= Limit then
    S := 'Start address must be below end address.';

  CheckRange := S;
end;

(**
 * Checks the current start and end addresses and reports an error if they
 * don't fit the target. Used as a safety net when compiling and, once the
 * overlays are known, at the end of the program.
 *)
procedure CheckAddresses;
var
  S: String;
begin
  S := CheckRange(AddrOrigin, AddrLimit, True);
  if S <> '' then Error(S);
end;

(**
 * Disposes a single symbol table entry and rewires Sym to its predecessor
 * (Sym^.Prev), so it can be used to walk and free a whole chain in a loop.
 * Also frees any side chain the symbol exclusively owns but that is not
 * reachable through the main symbol table list (record field lists, saved
 * forward-declaration parameters), recursively applying the same logic.
 *)
procedure FreeAndNilSymbol(var Sym: PSymbol);
var
  Tmp: PSymbol;
  Dep: PDependency;
begin
  Tmp := Sym^.Prev;

  while Sym^.DependsOn <> nil do
  begin
    Dep := Sym^.DependsOn^.Next;
    Dispose(Sym^.DependsOn);
    Sym^.DependsOn := Dep;
  end;

  if Sym^.Kind = scRecordType then
    while Sym^.DataType <> nil do
      FreeAndNilSymbol(Sym^.DataType);

  if (Sym^.Kind in [scProc, scFunc]) and (Sym^.SavedParams <> nil) then
    while Sym^.SavedParams <> nil do
      FreeAndNilSymbol(Sym^.SavedParams);

  Dispose(Sym);

  Sym := Tmp;
end;

(**
 * Opens a scope, which mainly adds a new scope marker at the front of the
 * symbol table. If AdjustLevel is true (which is the case for procedures and
 * functions, especially nested ones) level and variable offset are affected,
 * too.
 *)
procedure OpenScope(AdjustLevel: Boolean);
var
  Sym: PSymbol;
begin
  New(Sym);
  FillChar(Sym^, SizeOf(TSymbol), 0);

  Sym^.Kind := scScope;
  Sym^.Prev := SymbolTable;
  Sym^.DataType := CurrentScope;
  if SymbolTable <> nil then SymbolTable^.Next := Sym;
  Sym^.Value := Offset;
  SymbolTable := Sym;
  CurrentScope := Sym;

  if AdjustLevel then
  begin
    if Level = 7 then Error('Nesting too deep.');

    Level := Level + 1;
    Offset := 0;
  end;
end;

(**
 * Closes a scope, removing all symbols up to and including the most recent
 * scope marker. Adjusts level, if requested. Will also detect unimplemented
 * forward procedures/functions in that scope and raise errors if any are
 * found.
 *)
procedure CloseScope(AdjustLevel: Boolean);
var
  Kind: TSymbolClass;
begin
  while SymbolTable <> CurrentScope do
  begin
    Kind := SymbolTable^.Kind;

    if ((Kind = scProc) or (Kind = scFunc)) then with SymbolTable^ do
    begin
      if sfForward in Flags then
        Error('Unresolved forward declaration "' + SymbolTable^.Name + '"');

      (* Nameless entries are the placeholders left behind when the body of a
         forward declaration is parsed. They share the tag of the real one. *)
      if SmartLink and (Level = 0) and (Flags * [sfExternal, sfMagic] = []) and (Name <> '') then
      begin
        if sfAlive in Flags then
        begin
          Emit('__USE' + Tag, 'equ 1', '');
        end
        else
          Emit('__USE' + Tag, 'equ 0', '');
      end;
    end;

    FreeAndNilSymbol(SymbolTable);
  end;

  CurrentScope := SymbolTable^.DataType;

  if AdjustLevel then
  begin
    Level := Level - 1;
    Offset := SymbolTable^.Value;
  end;

  FreeAndNilSymbol(SymbolTable);
end;

procedure Dependencies(Sym: PSymbol);
var
  Dep: PDependency;
begin
  with Sym^ do
  begin
    //WriteLn('*** ', Name);

    if sfAlive in Flags then Exit;

    //WriteLn(Name, ' is alive');

    Include(Flags, sfAlive);

    Dep := DependsOn;
    while Dep <> nil do
    begin
      Dependencies(Dep^.Symbol);
      Dep := Dep^.Next;
    end;
  end;
end;

procedure AddDependency(Src, Dst: PSymbol);
var
  Dep: PDependency;
begin
    if (Src <> nil) then
    begin
      if (Dst <> Src) and (Dst^.CalledInBlock <> BlockCount) then with Src^ do
      begin
        Dst^.CalledInBlock := BlockCount;

        //WriteLn(CurrentBlock^.Name, ' depends on ', Sym^.Name);

        New(Dep);
        Dep^.Symbol := Dst;
        Dep^.Next := DependsOn;
        DependsOn := Dep;
      end
    end
    else
    begin
      //WriteLn('Main program depends on ', Sym^.Name);
      Dependencies(Dst);
    end;
  end;
(**
 * Searches the symbol table for the given identifier. Returns the symbol or
 * nil if it does not exist. The search starts and stops at the given symbols,
 * so passing the current scope as the second symbol would perform a local
 * search, while passing nil would perform a global one. Runtime is O(n) due
 * to the fact that we use a linked list for the symbol table (but modern
 * machines are so fast we don't notice).
 *)
function Lookup(Name: string; Start, Stop: PSymbol): PSymbol;
var
  Sym: PSymbol;
begin
  Name := UpperStr(Name);
  Sym := Start;
  while Sym <> Stop do
  begin
    if UpperStr(Sym^.Name) = Name then
    begin
      Lookup := Sym;
      Exit;
    end;
    Sym := Sym^.Prev;
  end;

  Lookup := nil;
end;

(**
 * Searches the local scope for the given identifier and returns the
 * corresponding symbol. Throws an error if the symbol cannot be found.
 *)
function LookupLocalOrFail(Name: String): PSymbol;
var
  Sym: PSymbol;
begin
  Sym := Lookup(Name, SymbolTable, CurrentScope);
  if Sym = nil then Error('Unknown identifier "' + Name + '"');
  LookupLocalOrFail := Sym;
end;

(**
 * Searches the global scope for the given identifier and returns the
 * corresponding symbol. Throws an error if the symbol cannot be found.
 *)
function LookupGlobalOrFail(Name: String): PSymbol;
var
  Sym: PSymbol;
begin
  Sym := Lookup(Name, SymbolTable, nil);
  if Sym = nil then Error('Unknown identifier "' + Name + '"');
  LookupGlobalOrFail := Sym;
end;

(**
 * Searches the built-ins for the given identifier and returns the
 * corresponding symbol. Throws an error if the symbol cannot be found.
 *)
function LookupBuiltInOrFail(Name: String): PSymbol;
var
  Sym: PSymbol;
begin
  Sym := Lookup(Name, LastBuiltIn, nil);
  if Sym = nil then Error('Not supported.');
  LookupBuiltInOrFail := Sym;
end;

(**
 * This procedure is called when a procedure or function header is fully
 * parsed. It calculates the final offsets of all parameters relative to the
 * base pointer according to their sizes. We cannot do this earlier because we
 * don't know in advance the number of parameters, nor their sizes.
 *)
procedure AdjustOffsets;
var
  Sym, Sym2: PSymbol;
  I: Integer;
begin
  Sym := SymbolTable;
  I := 0;
  while (Sym^.Kind<>scProc) and (Sym^.Kind<>scFunc) do
  begin
    if Sym^.Kind = scVar then
    begin
      Sym^.Value := Sym^.Value - Offset + 4;
      I := I + 1;
    end;
    Sym := Sym^.Prev;
  end;
  if Sym^.Kind = scFunc then
    I := I - 1;
  Sym^.Value := I;

  Sym2 := SymbolTable;
  while I > 0 do
  begin
    if Sym2^.Kind = scVar then
    begin
      Sym^.ArgTypes[I-1] := Sym2^.DataType;
      Sym^.ArgIsRef[I-1] := sfReference in Sym2^.Flags;
      I := I - 1;
    end;
    Sym2 := Sym2^.Prev;
  end;

  Offset := 0;
end;

(**
 * Creates a new symbol of the given kind. Makes sure the given name (if any)
 * is unique within the local scope.
 *)
function CreateSymbol(Kind: TSymbolClass; Name: String): PSymbol;
var
  Sym: PSymbol;
begin
  if (Length(Name) <> 0) and (Lookup(Name, SymbolTable, CurrentScope) <> nil) then
    Error('Duplicate symbol "' + Name + '"');

  New(Sym);
  FillChar(Sym^, SizeOf(TSymbol), 0);
  Sym^.Kind := Kind;
  Sym^.Name := Name;
  Sym^.Level := Level;
  Sym^.Prev := SymbolTable;
  Sym^.Tag := '';

  SymbolTable^.Next := Sym;
  SymbolTable := Sym;

  CreateSymbol := Sym;
end;

(**
 * Sets the data type of a variable or parameter. This is also the moment when
 * the offset of the symbol on the stack will be assigned (although, for
 * parameters, it will be adjusted later once all parameters are known).
 *)
procedure SetDataType(Sym: PSymbol; DataType: PSymbol; IsParam: Boolean);
var
  Size: Integer;
begin
  Sym^.DataType := DataType;

  if (Level = 0) and (Sym^.Tag = '') then
  begin
    // TODO Improve this! It's an ugly way of detecting global variables.
    // TODO Move away from mixed code/data to a separate data segment.
  end
  else
  begin
    if sfReference in Sym^.Flags then
      Size := 2                            // A var parameter requires two bytes
    else if IsParam and (DataType^.Kind = scStringType) then
      Size := 256                          // __loadstr always reserves 256 bytes
    else if DataType^.Value = 1 then
      Size := 2                            // Two bytes is also the minimum on the stack
    else
      Size := DataType^.Value;             // Everything else just uses its real size

    Offset := Offset - Size;
    Sym^.Value := Offset;
  end;
end;

// TODO Do we really need this?
function RegisterType(Name: String; Size: Integer): PSymbol;
var
  Sym: PSymbol;
begin
  Sym := CreateSymbol(scType, Name);
  Sym^.Value := Size;

  RegisterType := Sym;
end;

// TODO Do we really need this?
function NewEnumType(Name: String): PSymbol;
var
  Sym: PSymbol;
begin
  Sym := CreateSymbol(scEnumType, Name);
  Sym^.Value := 1;
  NewEnumType := Sym;
end;

// TODO Do we really need this?
function NewConst(Name: String; DataType: PSymbol; Value: Integer): PSymbol;
var
  Sym: PSymbol;
begin
  Sym := CreateSymbol(scConst, Name);
  Sym^.DataType := DataType;
  Sym^.Value := Value;
  NewConst := Sym;
end;

(**
 * Registers a new magic symbol of the given type and with the given name.
 * Magic symbols are those that get their own parsing, usually because
 * they have a variable parameter list.
 *)
function RegisterMagic(Kind: TSymbolClass; Name: String): PSymbol;
var
  Sym: PSymbol;
begin
  Sym := CreateSymbol(Kind, Name);
  Include(Sym^.Flags, sfMagic);
  RegisterMagic := Sym;
end;

function TypeName(Symbol: PSymbol): String;
var
  S: String;
begin
  S := Symbol^.Name;

  if S = '' then
  begin
    case Symbol^.Kind of
      scAliasType:    S := ' alias';
      scArrayType:    S := ' array';
      scEnumType:     S := ' enum';
      scFileType:     S := ' file';
      scPointerType:  S := ' pointer';
      scRecordType:   S := ' record';
      scSetType:      S := ' set';
      scStringType:   S := ' string';
      scSubrangeType: S := ' subrange';
    end;

    S := 'anonymous' + S + ' type';
  end;

  TypeName := S;
end;

(**
 * Tells whether the given type is an ordinal one, that is, whether its values
 * can be counted and thus incremented or decremented. Note that callers
 * interested in how wide such a value is must look at its Value (size), not at
 * the type itself: a subrange carries dtInteger as its base type but may well
 * occupy a single byte.
 *)
function IsOrdinal(DataType: PSymbol): Boolean;
begin
  IsOrdinal := (DataType = dtInteger) or (DataType = dtByte) or (DataType = dtChar)
            or (DataType^.Kind = scEnumType) or (DataType^.Kind = scSubrangeType);
end;

(**
 * Registers all symbols that must be baked into the compiler and cannot be
 * defined by means of Pascal source code.
 *)
procedure RegisterAllBuiltIns;
begin
  dtInteger := RegisterType('Integer', 2);
  dtInteger^.Low := -32768;
  dtInteger^.High := 32767;

  dtBoolean := NewEnumType('Boolean');
  dtBoolean^.Low := 0;
  dtBoolean^.High := 1;
  dtBoolean^.Tag := '__boolean_enum';
  NewConst('False', dtBoolean, 0);
  NewConst('True', dtBoolean, 1);

  dtChar := RegisterType('Char', 1);
  dtChar^.Low := 0;
  dtChar^.High := 255;
  dtChar^.Value := 1;
  dtByte := RegisterType('Byte', 1);
  dtByte^.Low := 0;
  dtByte^.High := 255;
  dtByte^.Value := 1;

  dtString := CreateSymbol(scStringType, 'String');
  dtString^.Value := 256;

  (* Placeholder sizes. The real ones depend on the platform's
     FileControlBlock and are only known once the RTL has been parsed;
     ParseProgram patches these from FileRec/TextRec at that point. *)
  dtFile := CreateSymbol(scFileType, 'File');
  dtFile^.Value := 256;

  dtText := CreateSymbol(scFileType, 'Text');
  dtText^.Value := 256;

  dtReal := CreateSymbol(scType, 'Real');
  dtReal^.Value := 6;

  dtPointer := CreateSymbol(scPointerType, 'Pointer');
  dtPointer^.Value := 2;

  dtUnknown := CreateSymbol(scType, '<unknown>');
  dtUnknown^.Value := 0;

  MemArray := CreateSymbol(scVar, 'Mem');
  MemArray^.DataType := dtByte;
  Include(MemArray^.Flags, sfMagic);

  PortArray := CreateSymbol(scVar, 'Port');
  PortArray^.DataType := dtByte;
  Include(PortArray^.Flags, sfMagic);

  AssertProc := RegisterMagic(scProc, 'Assert');
  DebugProc := RegisterMagic(scProc, 'Debug');
  BreakProc := RegisterMagic(scProc, 'Break');
  ContProc := RegisterMagic(scProc, 'Continue');
  DisposeProc := RegisterMagic(scProc, 'Dispose');
  ExitProc := RegisterMagic(scProc, 'Exit');
  HaltProc := RegisterMagic(scProc, 'Halt');
  NewProc := RegisterMagic(scProc, 'New');
  StrProc := RegisterMagic(scProc, 'Str');
  ReadProc := RegisterMagic(scProc, 'Read');
  ReadLnProc := RegisterMagic(scProc, 'ReadLn');
  WriteProc := RegisterMagic(scProc, 'Write');
  WriteLnProc := RegisterMagic(scProc, 'WriteLn');

  EraseProc := RegisterMagic(scProc, 'Erase');
  RenameProc := RegisterMagic(scProc, 'Rename');

  AssignProc := RegisterMagic(scProc, 'Assign');
  ResetProc := RegisterMagic(scProc, 'Reset');
  RewriteProc := RegisterMagic(scProc, 'Rewrite');
  AppendProc := RegisterMagic(scProc, 'Append');
  CloseProc := RegisterMagic(scProc, 'Close');
  FlushProc := RegisterMagic(scProc, 'Flush');
  SeekProc := RegisterMagic(scProc, 'Seek');
  SeekEofFunc := RegisterMagic(scFunc, 'SeekEof');
  SeekEolnFunc := RegisterMagic(scFunc, 'SeekEoln');

  BlockReadProc := RegisterMagic(scProc, 'BlockRead');
  BlockWriteProc := RegisterMagic(scProc, 'BlockWrite');

  FilePosFunc := RegisterMagic(scFunc, 'FilePos');
  FileSizeFunc := RegisterMagic(scFunc, 'FileSize');
  EolFunc := RegisterMagic(scFunc, 'Eoln');
  EofFunc := RegisterMagic(scFunc, 'Eof');

  IncProc := RegisterMagic(scProc, 'Inc');
  DecProc := RegisterMagic(scProc, 'Dec');

  ConcatFunc := RegisterMagic(scFunc, 'Concat');
  ValProc := RegisterMagic(scProc, 'Val');

  IncludeProc := RegisterMagic(scProc, 'Include');
  ExcludeProc := RegisterMagic(scProc, 'Exclude');

  InsertProc := RegisterMagic(scProc, 'Insert');
  DeleteProc := RegisterMagic(scProc, 'Delete');

  FillProc := RegisterMagic(scProc, 'FillChar');

  AbsFunc := RegisterMagic(scFunc, 'Abs');
  AddrFunc := RegisterMagic(scFunc, 'Addr');
  EvenFunc := RegisterMagic(scFunc, 'Even');
  HighFunc := RegisterMagic(scFunc, 'High');
  LowFunc := RegisterMagic(scFunc, 'Low');
  OddFunc := RegisterMagic(scFunc, 'Odd');
  OrdFunc := RegisterMagic(scFunc, 'Ord');
  PredFunc := RegisterMagic(scFunc, 'Pred');
  PtrFunc := RegisterMagic(scFunc, 'Ptr');
  SizeFunc := RegisterMagic(scFunc, 'SizeOf');
  SuccFunc := RegisterMagic(scFunc, 'Succ');
  RandomFunc := RegisterMagic(scFunc, 'Random');

  if Binary in [btCPM, btCPM3, btMSX1, btMSX2] then
  begin
    BDosFunc := RegisterMagic(scFunc, 'Bdos');
    BDosHLFunc := RegisterMagic(scFunc, 'BdosHL');
  end
  else if Binary = btAgon then
  begin
    BDosFunc := RegisterMagic(scFunc, 'Bdos');    (* temporary until we remove the BDOS references*)
    BDosHLFunc := RegisterMagic(scFunc, 'BdosHL');
  end;
end;

(* --------------------------------------------------------------------- *)
(* --- Preprocessor ---------------------------------------------------- *)
(* --------------------------------------------------------------------- *)

type
  (**
   * A conditional definition (i.e. a symbol handled by $IFDEF etc.). We
   * don't ever delete those that get undefined, but rather change their
   * value to False.
   *)
  PDefine = ^TDefine;
  TDefine = record
    Key: String;
    Value: Boolean;
    Next: PDefine;
  end;

var
  Defines: PDefine = nil;               // The head of the definition list
  IfDefStack: array[0..15] of Boolean;  // The stack for nested $IFDEFs
  IfDefLevel: Integer = -1;             // Index in that stack
  ScannerMuted: Boolean = False;        // Whether the scanner is muted

  AbsCode: Boolean = False;             // Controls absolute mode
  CheckBreak: Boolean = False;          // Controls break checking
  IOMode: Boolean = True;               // Controls IO checking
  StackMode: Boolean = False;           // Controls stack checking

(**
 * Clears all defines. Needed for multiple compiler runs in IDE.
 *)
procedure ClearDefines;
var
  P: PDefine;
begin
  while Defines <> nil do
  begin
    P := Defines^.Next;
    Dispose(Defines);
    Defines := P;
  end;
end;

(**
 * Searches for a conditional definition. Returns either the pointer, if
 * found, or nil otherwise.
 *)
function FindDefine(S: String): PDefine;
var
  P: PDefine;
begin
  P := Defines;
  while P <> nil do
  begin
    if P^.Key = S then Exit(P);
    P := P^.Next;
  end;

  Exit(nil);
end;

(**
 * Returns the value of a conditional definition, or False if that
 * definition does not exist.
 *)
function GetDefine(S: String): Boolean;
var
  P: PDefine;
begin
  P := FindDefine(UpperStr(S));
  if P = nil then
    Exit(False)
  else
    Exit(P^.Value);
end;

(**
 * Sets the value of the given conditional definition.
 *)
procedure SetDefine(S: String; B: Boolean);
var
  P: PDefine;
begin
  S := UpperStr(S);

  P := FindDefine(S);
  if P = nil then
  begin
    New(P);
    P^.Key := S;
    P^.Value := B;
    P^.Next := Defines;
    Defines := P;
  end
  else P^.Value := B;

  if B then EmitI('define ' + S) else EmitI('undefine ' + S);
end;

(**
 * Pushes the current state of the preprocessor to the stack. This happens
 * whenever we encounter an $IFDEF or $IFNDEF.
 *)
procedure PushIfDefState;
begin
  if IfDefLevel = High(IfDefStack) then Error('Too many $ifdefs');
  Inc(IfDefLevel);
  IfDefStack[IfDefLevel] := ScannerMuted;
end;

(**
 * Pops the previous state of the preprocessor off the stack. This happens
 * whenever we encounter an $ENDIF.
 *)
procedure PopIfDefState;
begin
  if IfDefLevel = -1 then Error('Missing $ifdef');
  ScannerMuted := IfDefStack[IfDefLevel];
  Dec(IfDefLevel);
end;

(**
 * Queries the previous state of the preprocessor without actually popping
 * if off the stack. This is used for handling $ELSE.
 *)
function TopIfDefState: Boolean;
begin
  if IfDefLevel = -1 then Error('Missing $ifdef');
  TopIfDefState := IfDefStack[IfDefLevel];
end;

(**
 * Handles the given directive. Directives are Pascal's way of dealing with
 * conditional compilation, compiler switches, and things like includes.
 * New directives should be added here.
 *)
procedure HandleDirective(C: String);
var
  S, T: String;
  P: Integer;

  (**
   * Throws an error.
   *)
  procedure Invalid;
  begin
    Error('Invalid directive: ' + S);
  end;

  (**
   * Handles one or more switches. Multiple switches must be separated by commas
   * and not repeat the initial dollar sign.
   *)
  procedure Switches;
  var
    I: Byte;
    C: Char;
    B: Boolean;
  begin
    I := 1;
    repeat
      if I + 2 > Length(S) then
        Invalid;

      C := S[I + 1];

      case S[I + 2] of
        '+': B := True;
        '-': B := False;
      else
        Invalid;
      end;

      case C of
        'a': AbsCode    := B;
        'i': IOMode     := B;
        'k': StackMode  := B;
        'u': CheckBreak := B;
      else
        Invalid;
      end;

      Inc(I, 3);
      if (I <= Length(S)) and (S[I] <> ',') then
        Invalid;
    until I > Length(S);
  end;

begin
  P := Pos(' ', C);
  if P = 0 then
  begin
    S := LowerStr(C);
    T := '';
  end
  else
  begin
    S := LowerStr(TrimStr(Copy(C, 1, P - 1)));
    T := TrimStr(Copy(C, P + 1, 255));
  end;

  if S = '$ifdef' then
  begin
    PushIfDefState;
    ScannerMuted := ScannerMuted or not GetDefine(T);
  end
  else if S = '$ifndef' then
  begin
    PushIfDefState;
    ScannerMuted := ScannerMuted or GetDefine(T);
  end
  else if S = '$else' then
  begin
    if not TopIfDefState then ScannerMuted := not ScannerMuted;
  end
  else if S = '$endif' then
    PopIfDefState
  else if not ScannerMuted then
  begin
    if S = '$define' then
      SetDefine(T, True)
    else if S = '$undef' then
      SetDefine(T, False)
    else if S = '$error' then
      Error(T)
    else if S = '$i' then
      OpenInput(NativeToPosix(T))
    else if S = '$l' then
      SetLibrary(NativeToPosix(T))
    else if S = '$m' then
    begin
      Val(T, StackSize, P);
      if P <> 0 then Error('Invalid stack size');
    end
    else
      Switches;
  end;
end;

(* --------------------------------------------------------------------- *)
(* --- Scanner --------------------------------------------------------- *)
(* --------------------------------------------------------------------- *)

type
  (**
   * An enumeration type containing all possible tokens. The order is
   * significant and must not be changed without changing the TokenStr array
   * accordingly. Also all tokens representing keywords are in one large,
   * alphabetically sorted block.
   *)
  TToken = (toNone, toComment,
            toIdent, toNumber, toString, toFloat, toAdd, toSub, toMul, toDiv,
            toEq, toNeq, toLt, toLeq, toGt, toGeq, toLParen, toRParen, toLBrack, toRBrack,
            toBecomes, toComma, toColon, toSemicolon, toPeriod, toCaret, toRange,
            toAbsolute, toAnd, toArray, toBegin, toCase, toConst, toDivKw, toDo, toDownto, toElse, toEnd,
            toExternal, toFile, toFor, toForward, toFunction, toGoto, toIf, toIn, toInline, toLabel, toMod,
            toNil, toNot, toOf, toOr, toOverlay, toPacked, toProcedure, toProgram, toRecord, toRepeat, toSet,
            toShl, toShr, toStringKw, toThen, toTo, toType, toUntil, toVar, toWhile, toWith, toXor,
            toEof);

  (**
   * Describes the state of our scanner, basically the last generated token.
   * TODO Eliminate this type. We only ever need a single one.
   *)
  TScanner = record
    Token:    TToken;
    StrValue: String;
    NumValue: Integer;
  end;

const
  (**
   * An array containing textual representations of all possible tokens. The
   * order is significant and must not be changed without changing the TToken
   * type accordingly. Also all tokens representing keywords are in one large,
   * alphabetically sorted block.
   *)
  TokenStr: array[TToken] of String =
           ('<nul>', '{...}',
            'Identifier', 'Number', 'String', 'Real', '+', '-', '*', '/',
            '=', '#', '<', '<=', '>', '>=', '(', ')', '[', ']',
            ':=', ',', ':', ';', '.', '^', '..',
            'absolute', 'and', 'array', 'begin', 'case', 'const', 'div', 'do', 'downto', 'else', 'end',
            'external', 'file', 'for', 'forward', 'function', 'goto', 'if', 'in', 'inline', 'label', 'mod',
            'nil', 'not', 'of', 'or', 'overlay', 'packed', 'procedure', 'program', 'record', 'repeat', 'set',
            'shl', 'shr', 'string', 'then', 'to', 'type', 'until', 'var', 'while', 'with', 'xor',
            '<eof>');

  (**
   * Indices of the first and last keywords. Required for keyword detection.
   *)
  FirstKeyword = toAbsolute;
  LastKeyword = toXor;

var
  (**
   * The state of our scanner. Basically the lookahead token, i.e. the next
   * token to process.
   *)
  Scanner: TScanner;

  (**
   * The line and column of the current token.
   *)
  TokenLine, TokenColumn: Integer;

(**
 * Returns True if the given character is a valid Pascal identifier head.
 *)
function IsIdentHead(C: Char): Boolean;
begin
  IsIdentHead := (C >= 'A') and (C <= 'Z') or (C >= 'a') and (C <= 'z') or (C = '_');
end;

(**
 * Returns True if the given character is a valid Pascal identifier tail.
 *)
function IsIdentTail(C: Char): Boolean;
begin
  IsIdentTail := IsIdentHead(C) or (C >= '0') and (C <= '9');
end;

(**
 * Returns True if the given character is a decimal digit.
 *)
function IsDecDigit(C: Char): Boolean;
begin
  IsDecDigit := (C >= '0') and (C <= '9');
end;

(**
 * Returns True if the given character is a valid hexadecimal digit.
 *)
function IsHexDigit(C: Char): Boolean;
begin
  IsHexDigit := IsDecDigit(C) or (C >= 'A') and (C <= 'F') or (C >= 'a') and (C <= 'f');
end;

(**
 * Returns True if the given character is a valid binary digit.
 *)
function IsBinDigit(C: Char): Boolean;
begin
  IsBinDigit := (C = '0') or (C = '1');
end;

(**
 * Looks up a keyword and returns its token. Returns toIdent if the string is
 * an ordinary identifier.
 *
 * TODO Make this a binary search or use hashing.
 *)
function LookupKeyword(Ident: String): TToken;
var
  T: TToken;
begin
  Ident := LowerStr(Ident);

  for T := FirstKeyword to LastKeyword do
    if TokenStr[T] = Ident then
    begin
      LookupKeyword := T;
      Exit;
    end;

  LookupKeyword := toIdent;
end;

var
  (**
   * The lookahead character, i.e. the next character to process.
   *)
  C: Char;

(**
 * Scans the input and generates the next token. A bit lengthy, but it does the
 * job.
 *
 * TODO Pull a couple of longer blocks into their own procedures.
 *)
procedure NextToken;

  function DecDigit(C: Char): Integer;
  begin
    if C in ['0'..'9'] then
      DecDigit := Ord(C) - Ord('0')
    else
      Error('Decimal digit expected.');
  end;

  function HexDigit(C: Char): Integer;
  begin
    case C of
      '0'..'9': HexDigit := Ord(C) - Ord('0');
      'A'..'F': HexDigit := Ord(C) - Ord('A') + 10;
      'a'..'f': HexDigit := Ord(C) - Ord('a') + 10;
    else
      Error('Hexadecimal digit expected');
    end;
  end;

var
  I: Integer;
begin
  repeat
    repeat
      // Ignore whitespace
      while (C <= ' ') do
      begin
        C := GetChar;
      end;

      with Scanner do
      begin
        // Start a new token
        Token := toNone;
        StrValue := '';
        NumValue := 0;
        TokenLine := Source^.Line;
        TokenColumn := Source^.Column - 1;

        if IsIdentHead(C) then
        begin
          // Identifier
          StrValue := C;
          C := GetChar;
          while IsIdentTail(C) do
          begin
            StrValue := StrValue + C;
            C := GetChar;
          end;
          Token := LookupKeyword(StrValue);
        end
        else if IsDecDigit(C) then
        begin
          // Let's start with an integer number
          Token := toNumber;
          repeat
            StrValue := StrValue + C;
            NumValue := 10 * NumValue + DecDigit(C);
            C := GetChar;
          until not IsDecDigit(C);

          // Might turn out to be floating point
          if C = '.' then
          begin
            C := GetChar;
            if C = '.' then
            begin
              UngetChar;
              Break;
            end;

            Token := toFloat;
            StrValue := StrValue + '.';

            while IsDecDigit(C) do
            begin
              StrValue := StrValue + C;
              C := GetChar;
            end;
          end;

          // And even have an exponential part
          if (C = 'E') or (C = 'e') then
          begin
            Token := toFloat;

            StrValue := StrValue + C;
            C := GetChar;

            if (C = '+') or (C = '-') then
            begin
              StrValue := StrValue + C;
              C := GetChar;
            end;

            repeat
              StrValue := StrValue + C;
              DecDigit(C);
              C := GetChar;
            until not IsDecDigit(C);
          end;

          if (Token = toFloat) and not RealInRange(StrValue) then
            Error('Real constant out of range');
        end
        else if C = '$' then
        begin
          // Hex numbers are numbers, too.
          Token := toNumber;
          StrValue := '$';
          C := GetChar;

          repeat
            StrValue := StrValue + C;
            NumValue := (NumValue shl 4) + HexDigit(C);
            C := GetChar;
          until not IsHexDigit(C);
        end
        else if C = '%' then
        begin
          // Binary numbers are numbers, too.
          Token := toNumber;
          StrValue := '%';
          C := GetChar;

          if not IsBinDigit(C) then Error('Binary digit expected');

          repeat
            StrValue := StrValue + C;
            NumValue := (NumValue shl 1);
            if C = '1' then NumValue := NumValue + 1;
            C := GetChar;
          until not IsBinDigit(C);
        end
        else if (C = '''') or (C = '#') then
        begin
          // Strings come in various forms
          Token := toString;

          repeat
            if C = '''' then
            begin
              // Standard string delimited by apostrophes
              C := GetChar;
              while True do
              begin
                while (C <> '''') and (C <> #26) do
                begin
                  StrValue := StrValue + C;
                  C := GetChar;
                end;

                if C = #26 then Error('Unterminated String') else C := GetChar; (* ??? *)

                if C = '''' then
                begin
                  StrValue := StrValue + '''';
                  C := GetChar;
                end
                else Break;
              end;
            end
            else
            begin
              // Hash sign followed by an ASCII code (decimal or hex)
              C := GetChar;
              I := 0;
              if C = '$' then
              begin
                C := GetChar;
                repeat
                  I := (I shl 4) + HexDigit(C);
                  C := GetChar;
                until not IsHexDigit(C);
              end
              else
              begin
                repeat
                  I := I * 10 + DecDigit(C);
                  C := GetChar;
                until not IsDecDigit(C);
              end;
              StrValue := StrValue + Char(I);
            end;
          until (C <> '''') and (C <> '#');
        end
        else if C = '{' then
        begin
          // Standard Pascal comments
          StrValue := '{';
          repeat
            C := GetChar;
            StrValue := StrValue + C;
          until C = '}';

          // Handle directives before reading the next character, so that an
          // include is already open when we do (the character must come from
          // the included file, not from the rest of the current line).
          StrValue := Copy(StrValue, 2, Length(StrValue) - 2);
          Token := toComment;
          if (StrValue <> '') and (StrValue[1] = '$') then
            HandleDirective(StrValue);

          C := GetChar;
        end
        else
        begin
          // Various Single-character tokens
          case C of
            '+': Token := toAdd;
            '-': Token := toSub;
            '*': Token := toMul;
            '/': Token := toDiv;
            '=': Token := toEq;
            '<': Token := toLt;
            '>': Token := toGt;
            '(': Token := toLParen;
            ')': Token := toRParen;
            '[': Token := toLBrack;
            ']': Token := toRBrack;
            ':': Token := toColon;
            ',': Token := toComma;
            ';': Token := toSemicolon;
            '.': Token := toPeriod;
            '^': Token := toCaret;
            else Error('Invalid character "' + C + '"');
          end;

          C := GetChar;

          // These might turn out to be multi-character tokens
          case Token of
            toDiv:
              if C = '/' then               // C-style one-line comment
              begin
                Source^.Column := Length(Source^.Buffer) + 1;
                C := GetChar;
                Token := toComment;
              end;
            toLt:
              if C = '>' then               // Not equal
              begin
                Token := toNeq;
                C := GetChar;
              end
              else if C = '=' then          // Less than or equal
              begin
                Token := toLeq;
                C := GetChar;
              end;

            toGt:
              if C = '=' then               // Greater than or equal
              begin
                Token := toGeq;
                C := GetChar;
              end;

            toLParen:
              if C = '.' then               // Alternative notation for [
              begin
                Token := toLBrack;
                C := GetChar;
              end
              else if C = '*' then          // Alternative notation for comments
              begin
                C := GetChar;
                StrValue := '(*' + C;
                repeat
                  while C <> '*' do
                  begin
                    C := GetChar;
                    StrValue := StrValue + C;
                  end;
                  C := GetChar;
                  StrValue := StrValue + C;
                until C = ')';

                // See above: Directives first, then the next character.
                StrValue := Copy(StrValue, 3, Length(StrValue) - 4);
                Token := toComment;
                if (StrValue <> '') and (StrValue[1] = '$') then
                  HandleDirective(StrValue);

                C := GetChar;
              end;

            toColon:
              if C = '=' then               // Assignment operator
              begin
                Token := toBecomes;
                C := GetChar;
              end;

            toPeriod:
              if C = ')' then               // Alternative notation for ]
              begin
                Token := toRBrack;
                C := GetChar;
              end
              else if C = '.' then          // Double dot for ranges
              begin
                Token := toRange;
                C := GetChar;
              end;
          end;
        end;
      end;
    until Scanner.Token <> toComment;
  until not ScannerMuted;
end;

(**
 * Returns a control character. Called if the previous character was a '^'.
 *)
function GetCtrlChar: Integer;
begin
  if not (C in [' '..'~']) then
    Error('Invalid control character ^' + C);
  GetCtrlChar := Ord(UpCase(C)) xor $40;
  C := GetChar;
end;

(**
 * Parses one or more adjacent string and control-character fragments (e.g.
 * 'AB'^C'DE') into a single compile-time string. Assumes the caller has
 * already established that a string value is expected here, i.e. that
 * neither a pointer type nor a dereference can be meant by '^' at this
 * point.
 *)
function ParseStringLiteral: String;
var
  S: String;
begin
  S := '';
  while Scanner.Token in [toString, toCaret] do
  begin
    if Scanner.Token = toString then
    begin
      S := S + Scanner.StrValue;
      NextToken;
    end
    else
    begin
      S := S + Chr(GetCtrlChar);
      NextToken;
    end;
  end;
  ParseStringLiteral := S;
end;

(**
 * Throws an error if the current (lookahead) token type is not the expected
 * one.
 *)
procedure Expect(Token: TToken);
begin
  if Scanner.Token <> Token then
    Error('Expected "' + TokenStr[Token] + '", but got "' + TokenStr[Scanner.Token] + '"');
end;

(* -------------------------------------------------------------------------- *)
(* --- Error handling ------------------------------------------------------- *)
(* -------------------------------------------------------------------------- *)

type
  (**
   * Raised by Error to unwind the parser back to the point where parsing was
   * started, running normal Pascal stack unwinding (and hence finalization
   * of local managed-type variables, mainly AnsiStrings in our case) along the
   * way. We don't want to refine this any further (including error info, for
   * instance) because ultimately we will not be using it as it is not a Turbo
   * Pascal 3-5 feature. It's just a replacement for SetJmp/LongJmp, which,
   * unfortunately, leak memory.
   *)
  ECompileError = class(TObject)
  end;

var
  (**
   * The file in which an error occurred.
   *)
  ErrorFile: String;

  (**
   * The line and column where an error occurred.
   *)
  ErrorLine, ErrorColumn: Integer;

  (**
   * Whether a try/except block is currently in place to catch ECompileError,
   * i.e. whether Error should raise it or just halt directly.
   *)
  HasStoredState: Boolean;

(**
 * Reports an error and raises ECompileError to unwind back to the point
 * where parsing was started.
 *)
procedure Error; (* (Message: String) *)
var
  I: Integer;
begin
  WriteLn;

  if Source <> nil then
  begin
    WriteLn(Source^.Buffer);
    for I := 1 to TokenColumn - 1 do Write(' ');
    WriteLn('^');
    WriteLn('*** Error at ', PosixToNative(FRelative(Source^.Name)), '(', TokenLine, ',', TokenColumn, '): ', Message);
    ErrorFile := Source^.Name;
    ErrorLine := TokenLine;
    ErrorColumn := TokenColumn;
  end
  else
  begin
    WriteLn('*** Error: ', Message);
    ErrorLine := 0;
    ErrorColumn := 0;
  end;

  if HasStoredState then
    raise ECompileError.Create
  else
  begin
    WriteLn;
    Halt(1);
  end;
end;

(* -------------------------------------------------------------------------- *)
(* --- Emitter -------------------------------------------------------------- *)
(* -------------------------------------------------------------------------- *)

type
  (**
   * An element of "outgoing code". These are organized in a linked list and
   * subject to optimization. The list will be flushed on each label that is
   * being written and at the end of a procedure or function.
   *
   * TODO Simplify this. Write either a label (which always goes directly into
   * the file) or an instruction. Split instruction into opcode and the two
   * arguments, so the optimizer's life gets easier. Maybe drop comments
   * completely.
   *)
  PCode = ^TCode;
  TCode = record
    Tag, Instruction, Comment: String;  // Label, instruction, and comment
    Next, Prev: PCode;                  // Successor and predecessor

    // TODO Make this Instr, Oper1, Oper2
  end;

var
  (**
   * The text file we are writing assembly code to.
   *)
  Target: Text;

  (**
   * The index of the next label we will generate.
   *)
  NextLabel: Integer;

  (**
   * Reflects whether the optimizer is enabled.
   *
   * TODO Move this into a central place together with other compiler switches.
   *)
  Optimize: Boolean = True;

  (**
   * Contains the current jump target for the Exit statement.
   *
   * TODO Should this be elsewhere, maybe together with Break/Continue?
   *)
  ExitTarget: String;

  (**
   * The most recent line of assembly code generated.
   *
   * TODO Should we have a sentinel here to make the optimizer code simpler?
   *)
  Code: PCode = nil;

  Muted: Integer = 0;

procedure MuteEmitter;
begin
  Inc(Muted);
end;

procedure UnmuteEmitter;
begin
  Dec(Muted);
end;

(**
 * Appends a line of assembly code consisting of the three given elements, any
 * of which may be the empty string.
 *)
procedure AppendCode(Tag, Instruction, Comment: String);
var
  Temp: PCode;
begin
  New(Temp);
  Temp^.Tag := Tag;
  Temp^.Instruction := Instruction;
  Temp^.Comment := Comment;
  Temp^.Prev := Code;
  Temp^.Next := nil;
  if Code <> nil then
    Code^.Next := Temp;
  Code := Temp;
end;

(**
 * Removes the most-recently generated line of assembly code.
 *)
procedure RemoveCode;
var
  Temp: PCode;
begin
  Temp := Code;
  Code := Code^.Prev;
  if Code <> nil then
    Code^.Next := nil;
  Dispose(Temp);
end;

(**
 * Opens the target file.
 *)
procedure OpenTarget(Filename: String);
begin
  Assign(Target, Filename);
  Rewrite(Target);
end;

(**
 * Generates a new, unique label with the given prefix.
 *
 * TODO Is this in the right place?
 *)
function GetLabel; (* (Prefix: String): String *)
begin
  GetLabel := Prefix + IntToStr(NextLabel);
  NextLabel := NextLabel + 1;
end;

// Emit(Col1, Col2, Col3, Col4)

procedure Emit0(Tag, Instruction, Comment: String);
var
  P: Integer;
  S: String;
begin
  if (Tag = '') and (Instruction = '') and (Comment <> '') then
  begin
    WriteLn(Target, '; ', Comment);
    Exit;
  end;

  S := '';

  if Tag <> '' then S := S + Tag + ':';

  if Instruction <> '' then
  begin
(*
    if Instruction = 'ld de,(hl)' then
      Instruction := 'ld e,(hl) \ inc hl \ ld d,(hl)'
    else if Instruction = 'ld (hl),de' then
      Instruction := 'ld (hl),e \ inc hl \ ld (hl),d'
    else if Instruction = 'ld bc,(hl)' then
      Instruction := 'ld c,(hl) \ inc hl \ ld b,(hl)';
*)

    P := Pos(' ', Instruction);
    if P <> 0 then
      Instruction := PadStr(Copy(Instruction, 1, P-1), 7) + ' ' + Copy(Instruction, P+1, 255);

    S := PadStr(S, 16) + Instruction;
  end;

  if Comment <> '' then
    S := PadStr(S, 40) + '; ' + Comment;

  WriteLn(Target, S);
end;

procedure Flush;
var
  Temp: PCode;
begin
  if not Optimize or (Code = nil) then Exit;

  while Code^.Prev <> nil do
    Code := Code^.Prev;

  while Code <> nil do
  begin
    if (Code^.Tag <> '') or (Code^.Instruction <> '') or (Code^.Comment <> '') then
      Emit0(Code^.Tag, Code^.Instruction, Code^.Comment);
    Temp := Code;
    Code := Code^.Next;
    Dispose(Temp);
  end;
end;

procedure SetLibrary; (* (FileName: String) *)
begin
  if (Source <> nil) and IsRelative(FileName) then
    FileName := ParentDir(FAbsolute(Source^.Name)) + '/' + FileName;

  Flush;
  Emit0('', 'include "' + FileName + '"', '');
end;

function DoOptimize: Boolean;
var
  Op1, Op2, S: String;
  Prev: PCode;
begin
  (* Try to eliminate the most embarrassing generated instruction pairs. *)

  DoOptimize := True;

  if (Code <> nil) then
  begin
    Prev := Code^.Prev;
    if Prev = nil then
    begin
      DoOptimize := False;
      Exit;
    end;

    if StartsWith(Prev^.Instruction, 'db ') and StartsWith(Code^.Instruction, 'db ') then
      // Ensure merged lines are String[255]-safe and readable.
      if Length(Prev^.Instruction) + Length(Code^.Instruction) <= 80 then
      begin
        Prev^.Instruction := Prev^.Instruction + ',' + Copy(Code^.Instruction, 4, 255);
        RemoveCode;
        Exit;
      end;

    if StartsWith(Prev^.Instruction, 'dw ') and StartsWith(Code^.Instruction, 'dw ') then
      // Ensure merged lines are String[255]-safe and readable.
      if Length(Prev^.Instruction) + Length(Code^.Instruction) <= 80 then
      begin
        Prev^.Instruction := Prev^.Instruction + ',' + Copy(Code^.Instruction, 4, 255);
        RemoveCode;
        Exit;
      end;

    if StartsWith(Prev^.Instruction, 'push ') and StartsWith(Code^.Instruction, 'pop ') then
    begin
      Op1 := Copy(Prev^.Instruction, 6, 255);
      Op2 := Copy(Code^.Instruction, 5, 255);

      if Op1 = Op2 then
      begin
        RemoveCode;
        RemoveCode;
        Exit;
      end;

      if (Op1 <> 'af') and (Op2 <> 'af') then
      begin
        if (Op1 = 'de') and (Op2 = 'hl') or (Op1 = 'hl') and (Op2 = 'de') then
          Prev^.Instruction := 'ex de,hl'
        else
          Prev^.Instruction := 'ld ' + Op2 + ',' + Op1;
        RemoveCode;
        Exit;
      end
      // else if (Op1 = 'hl') and (Op2 = 'af') then
      // begin
      //   RemoveCode;
      //   RemoveCode;
      //   Code^.Instruction := 'ccf';
      //   Code^.Prev.Instruction := 'dec a';
      //   Exit;
      // end;
    end;

    if (Prev^.Instruction = 'pushfp') and (Code^.Instruction = 'popfp') then
    begin
      RemoveCode;
      RemoveCode;
      Exit;
    end;

    if (Code^.Instruction = 'ex de,hl') and (Prev^.Instruction = 'ex de,hl') then
    begin
      RemoveCode;
      RemoveCode;
      Exit;
    end;

    if (Prev^.Instruction = 'ld l,a') and (Code^.Instruction = 'bit 0,l') then
    begin
      if (Prev^.Prev <> nil) and (Prev^.Prev^.Instruction = 'ld h,0') then
      begin
        RemoveCode;
        RemoveCode;
        Code^.Instruction := 'and a';
        Exit;
      end;
    end;

    if (Code^.Instruction = '') and (Code^.Comment <> '') and StartsWith(Prev^.Instruction, 'push') then
    begin
      Code^.Instruction := Prev^.Instruction;
      Prev^.Instruction := '';

      Prev^.Comment := Code^.Comment;
      Code^.Comment := '';
      Exit;
    end;

    if (Code^.Instruction = 'ld bc,de') and StartsWith(Prev^.Instruction, 'ld de,') then
    begin
      RemoveCode;
      Code^.Instruction := 'ld bc,' + Copy(Code^.Instruction, 7, 255);
      Exit;
    end;

    if (Code^.Instruction = 'ld bc,hl') and (Prev^.Instruction = 'ld l,a') then
    begin
      if (Prev^.Prev <> nil) and (Prev^.Prev^.Instruction = 'ld h,0') then
      begin
        RemoveCode;
        RemoveCode;
        Code^.Instruction := 'ld c,a';
        Exit;
      end;
    end;

    if (Code^.Instruction = 'add hl,de') and (Prev^.Instruction = 'ld de,2') then
    begin
      Prev^.Instruction := 'inc hl';
      Code^.Instruction := 'inc hl';
      Exit;
    end;

    if (Code^.Instruction = 'add hl,de') and (Prev^.Instruction = 'ld de,1') then
    begin
      Prev^.Instruction := 'inc hl';
      RemoveCode;
      Exit;
    end;

    if (Code^.Instruction = 'add hl,de') and (Prev^.Instruction = 'ld de,0') then
    begin
      RemoveCode;
      RemoveCode;
      Exit;
    end;

    if (Code^.Instruction = 'add hl,de') and (Prev^.Instruction = 'ld de,-1') then
    begin
      Prev^.Instruction := 'dec hl';
      RemoveCode;
      Exit;
    end;

    if (Code^.Instruction = 'add hl,de') and (Prev^.Instruction = 'ld de,-2') then
    begin
      Prev^.Instruction := 'dec hl';
      Code^.Instruction := 'dec hl';
      Exit;
    end;

    (* --- for later ---
    if (Code^.Instruction = 'ld (hl),de') and StartsWith(Prev^.Instruction, 'ld de,') and (StartsWith(Prev^.Prev^.Instruction, 'ld hl,global')) then
    begin

      Addr := Copy(Prev^.Prev^.Instruction, 7, 255);

      Prev^.Prev^.Instruction := '';
      Code^.Instruction := 'ld (' + Addr + '),de';
      WriteLn('--> ', Code^.Instruction);

      Exit;
    end;
    *)

    if (Code^.Instruction = 'ld a,e') and StartsWith(Prev^.Instruction, 'ld de,') then
    begin
      RemoveCode;
      Code^.Instruction := 'ld a,' + Copy(Code^.Instruction, 7, 255);
      Exit;
    end;

    if (Code^.Instruction = 'ex de,hl') and StartsWith(Prev^.Instruction, 'ld de,') then
    begin
      if IsDecDigit(Prev^.Instruction[7]) then
      begin
        Prev^.Instruction := 'ld hl,' + Copy(Prev^.Instruction, 7, 255);
        RemoveCode;
        Exit;
      end;
    end;

    if (Code^.Instruction = 'ld de,(hl)') and StartsWith(Prev^.Instruction, 'ld hl,') then
    begin
      Prev^.Instruction := 'ld hl,(' + Copy(Prev^.Instruction, 7, 255) + ')';
      Code^.Instruction := 'ex de,hl';
      Exit;
    end;

    if (Code^.Instruction = 'pop hl') and StartsWith(Prev^.Instruction, 'ld de,') then
    begin
      if (Prev^.Prev <> nil) and (Prev^.Prev^.Instruction = 'push hl') then
      begin
        Prev^.Prev^.Instruction := Prev^.Instruction;
        Prev^.Instruction := 'push hl';
        Exit;
      end;
    end;

    if (Code^.Instruction = 'pop de') and StartsWith(Prev^.Instruction, 'ld hl,') and (Prev^.Prev^.Instruction = 'push de') then
    begin
      Prev^.Prev^.Instruction := Prev^.Instruction;
      RemoveCode;
      RemoveCode;
      Exit;
    end;

    if (Code^.Instruction = 'pop hl') and StartsWith(Prev^.Instruction, 'ld de,') then
    begin
      if (Prev^.Prev <> nil) and (Prev^.Prev^.Instruction = 'push de') then
      begin
        Prev^.Prev^.Instruction := 'ex de,hl';
        RemoveCode;

        if Prev^.Prev^.Prev <> nil then
        begin
          S := Prev^.Prev^.Prev^.Instruction;

          if S = 'ex de,hl' then
          begin
            Prev^.Prev^.Prev^.Instruction := '';
            Prev^.Prev^.Instruction := '';
          end
          else if StartsWith(S, 'ld de,') and IsDecDigit(S[7]) then
          begin
            Prev^.Prev^.Prev^.Instruction := 'ld hl,' + Copy(S, 7, 255);
            Prev^.Prev^.Instruction := '';
          end;
        end;

        Exit;
      end;
    end;

    if (Code^.Instruction = 'call __int16_eq') and (Prev^.Instruction = 'ld de,0') then
    begin
      Prev^.Instruction := 'call __int16_eq0';
      RemoveCode;
      Exit;
    end;

    if (Code^.Instruction = 'call __int16_neq') and (Prev^.Instruction = 'ld de,0') then
    begin
      Prev^.Instruction := 'call __int16_neq0';
      RemoveCode;
      Exit;
    end;

    if (Code^.Instruction = 'call __int_shl') and (Prev^.Instruction = 'ld de,8') then
    begin
      Prev^.Instruction := 'ld h,l';
      Code^.Instruction := 'ld l,0';
      Exit;
    end;

    if (Code^.Instruction = 'call __int_shr') and (Prev^.Instruction = 'ld de,8') then
    begin
      Prev^.Instruction := 'ld l,h';
      Code^.Instruction := 'ld h,0';
      Exit;
    end;

  end;

  DoOptimize := False;
end;

procedure Emit; (* (Tag, Instruction, Comment: String) *)
begin
  if Muted > 0 then Exit;

  if not Optimize then
  begin
    Emit0(Tag, Instruction, Comment);
    Exit;
  end;

  if Tag <> '' then
    Flush;

  AppendCode(Tag, Instruction, Comment);

  while DoOptimize do
  begin
  end;
end;

procedure EmitI; (* (S: String) *)
begin
  Emit('', S, '');
end;

procedure EmitC; (* (S: String) *)
begin
  Emit('', '', S)
  //Flush;
  //WriteLn(Target, '; ', S);
end;

procedure EmitInclude(S: String);
begin
  EmitI('include "' +  S + '"');
end;

procedure EmitClear(Bytes: Integer); forward;

procedure EmitCall(Sym: PSymbol);
var
  I, J, K: Integer;
begin
  with Sym^ do
    if SmartLink and (Level = 0) and (Flags * [sfExternal, sfMagic] = []) then
      AddDependency(CurrentBlock, Sym);

  if sfRegister in Sym^.Flags then
  begin
    (* This is a bit broken. Checks should probably be done when parsing the
       signatures. Also, what happens if we don't have enough (or the right)
       registers for all parameters? *)
    if (Sym^.Value = 1) and (Sym^.ArgTypes[0] = dtReal) then
      EmitI('popfp')
    else
    begin
      if Sym^.Value >= 3 then
        EmitI('pop bc');
      if Sym^.Value >= 2 then
        EmitI('pop de');
      if Sym^.Value >= 1 then
        EmitI('pop hl');
    end;
  end;

  if (Sym^.Level = 0) and (sfBanked in Sym^.Flags) and not (Banked and (CurrentBank = Sym^.BankNo)) then
  begin
    //WriteLn('Emitting call to ', Sym^.Name, ' in bank ', Sym^.BankNo);
    EmitI('ld a,' + IntToStr(Sym^.BankNo));
    EmitI('ld hl,' + Sym^.Tag);
    EmitI('call farcall');
  end
  else
    EmitI('call ' + Sym^.Tag);

  if sfRegister in Sym^.Flags then
  begin
    if Sym^.Kind = scFunc then
    begin
      if Sym^.DataType = dtReal then
        EmitI('pushfp')
      else
        EmitI('push hl');
    end;
  end
  else
  begin
    K := 0;
    for I := 0 to Sym^.Value - 1 do
    begin
      if Sym^.ArgIsRef[I] then J := 2 else
      begin
        (* __loadstr always reserves 256 bytes on the stack regardless of the
           declared string length, so cleanup must always free 256 bytes for
           string value parameters — not just DataType^.Value (= N+1). *)
        if Sym^.ArgTypes[I]^.Kind = scStringType then J := 256 else
        begin
          J := Sym^.ArgTypes[I]^.Value;
          if J < 2 then J := 2;
        end;
      end;
      K:= K + J;
    end;

    if K <> 0 then
    begin
      EmitC('Post call cleanup ' + IntToStr(K) + ' bytes');
      EmitClear(K);
    end;
  end;
end;

(**
 * Emits the file header.
 *)
procedure EmitHeader(Home: String; SrcFile: String);
begin
  EmitC('');
  EmitC('program ' + SrcFile);
  EmitC('');

  EmitI('if __SJASMPLUS__ < 0x011600');
  EmitI('LUA');
  EmitI('local ok, v = pcall(sj.get_define, "__VERSION__")');
  EmitI('v = ok and v and v:gsub("\"", "") or "unknown"');
  EmitI('print("Warning: sjasmplus 1.22.0 recommended, you have " .. v .. ".\n")');
  EmitI('ENDLUA');
  EmitI('endif');

  SetDefine('PASTA', True);

  case Binary of
    btAgon:   begin
                SetDefine('CPU_EZ80', True);
                SetDefine('SYS_AGON', True);
                EmitI('defdevice AGON,$2000,136');
                EmitI('device AGON');
              end;

    btCPM,
    btCPM3:   begin
                SetDefine('CPU_Z80', True);
                SetDefine('SYS_CPM', True);
                if Binary = btCPM then
                  SetDefine('SYS_CPM2', True)
                else
                  SetDefine('SYS_CPM3', True);
                EmitI('device NOSLOT64K');
              end;

    (* MSX-DOS is CP/M compatible, so SYS_CPM holds there, too. *)
    btMSX1,
    btMSX2:    begin
                SetDefine('CPU_Z80', True);
                SetDefine('SYS_CPM', True);
                SetDefine('SYS_MSX', True);
                if Binary = btMSX2 then SetDefine('SYS_MSX2', True);
                EmitI('device NOSLOT64K');
              end;

    btZX:    begin
                SetDefine('CPU_Z80', True);
                SetDefine('SYS_ZX', True);
                SetDefine('SYS_ZX48', True);
                EmitI('device ZXSPECTRUM48, $' + IntToHex(GetOrigin - 1, 4));
              end;

    btZX128:  begin
                SetDefine('CPU_Z80', True);
                SetDefine('SYS_ZX', True);
                SetDefine('SYS_ZX128', True);
                EmitI('device ZXSPECTRUM128, $' + IntToHex(GetOrigin - 1, 4));
              end;

    btZXN:    begin
                SetDefine('CPU_Z80N', True);
                SetDefine('SYS_ZX', True);
                SetDefine('SYS_ZXNEXT', True);
                EmitI('device ZXSPECTRUMNEXT');
              end;
  end;

  (* Defines that mirror a command line switch carry an OPT_ prefix. User code
   * sets defines through the same namespace (see the $define directive), and
   * the RTL reacts to these in its own $ifdefs, so a plain name like PRINTER
   * would silently change what the RTL does the moment someone happens to use
   * it for their own purposes. *)

  if UsePrinter then SetDefine('OPT_PRINTER', True);
  if UseVT100 then SetDefine('OPT_VT100', True);
  if Release then SetDefine('OPT_RELEASE', True);

  EmitI('org $' + IntToHex(GetOrigin, 4));
  Emit('TEXT', 'jp __init', '');

  if Binary in [btZX128, btZXN] then
    Emit('numpages', 'db 0', 'Number of overlay pages');
end;

(**
 * Returns the BASIC loader that goes in front of the code on the ZX targets:
 * the one given with --loader, or else the stock one matching the target.
 * Only the tape and runnable-directory formats carry a loader at all; the
 * others never ask.
 *)
function LoaderPath: String;
begin
  if LoaderFile <> '' then
    LoaderPath := LoaderFile
  else if Binary = btZXN then
    LoaderPath := HomeDir + '/misc/specnext.bas'
  else if Binary = btZX128 then
    LoaderPath := HomeDir + '/misc/spec128.bas'
  else
    LoaderPath := HomeDir + '/misc/spec48.bas';
end;

(**
 * Emits the file footer.
 *)
procedure EmitFooter(BinFile: String);
var
  BinFile2, Loader: String;
  I: Integer;
  OvrKind: String;
  MapperOvr: Boolean;

  (**
   * Helper that emits the instructions necessary for writing the ZX overlays
   * regardless of the chosen file format (because of the shared logic).
   *)
  procedure WriteZXOverlays(BaseName: String);
  var
    OvrIdx, OvrStr, OvrOff, OvrLen: String;
    I: Integer;
  begin
    for I := 0 to CurrentOverlay - 1 do
    begin
      if Binary = btZXN then
      begin
        EmitI('slot 7');
        EmitI('page ' + IntToStr(I + 32));
      end
      else
      begin
        EmitI('slot 3');
        EmitI('page ' + IntToStr(ToastrackBanks[I]));
      end;

      OvrIdx := IntToStr(I);
      OvrStr := Copy('00', Length(OvrIdx), 2) + OvrIdx;
      OvrOff := 'OVR_' + OvrIdx + '_START';
      OvrLen := 'OVR_' + OvrIdx + '_END - ' + OvrOff;

      if Format = tfTape then
        EmitI('savetap "' + BaseName + '",CODE,"' + OvrStr + '",' + OvrOff + ',' + OvrLen)
      else if Format = tfBinary then
        EmitI('savebin "' + BaseName + '.' + OvrStr + '",' + OvrOff + ',' + OvrLen)
      else if Format = tfPlus3Dos then
        EmitI('save3dos "' + BaseName + '.' + OvrStr + '",' + OvrOff + ',' + OvrLen + ',3,' + OvrOff)
      else if Format = tfRunDir then
        EmitI('save3dos "' + BaseName + '/' + OvrStr + '",' + OvrOff + ',' + OvrLen + ',3,' + OvrOff)
      else
        Error('Overlays not allowed for this format. How did you get here?');
    end;
  end;

begin
  if (Binary = btAgon) and (CurrentOverlay <> 0) then
    Emit('ovl_name', 'db "' + ChangeExt(NameOnly(BinFile), '.ovr') + '",0', '');

  (* On the MSX2, the overlay window occupies $8000-$BFFF, so the resident
   * code must end below it, and the stack lives above it. The heap consists
   * of two free blocks then, one between code and window (in the file, like
   * the single block elsewhere), and one between window and stack (set up at
   * runtime, see main). Together they are limited to 32767 bytes, like the
   * single block, which is done by shortening the lower one. *)
  MapperOvr := (Binary = btMSX2) and (CurrentOverlay <> 0);

  if MapperOvr then
  begin
    Emit('STACK_TOP', 'equ LIMIT', '');
    Emit('STACK', '= STACK_TOP-' + IntToStr(StackSize), '');
    Emit('HEAP_HIGH', '= STACK-$C000', '');
    Emit('HEAP', '= $', '');
    Emit('HEAP_LOW', '= $8000-HEAP', '');
    EmitI('if HEAP_LOW + HEAP_HIGH > 32767');
    Emit('HEAP_LOW', '= 32767-HEAP_HIGH', '');
    EmitI('endif');
    EmitI('if HEAP_HIGH >= 4');
    EmitI('dw $C000');       (* Lower free block: Next = upper block *)
    EmitI('else');
    EmitI('dw 0');           (* Lower free block: Next = nil *)
    EmitI('endif');
    EmitI('dw HEAP_LOW');    (* Lower free block: Size *)
    Emit('TEXT_END', '= $', '');
  end
  else
  begin
    Emit('HEAP', '= $', '');
    EmitI('dw 0');           (* Initial free block: Next = nil *)
    EmitI('dw STACK-HEAP');  (* Initial free block: Size = STACK - HEAP *)
    Emit('TEXT_END', '= $', '');

    (* File overlays share an 8K window at the top, and the stack starts
     * below it. Otherwise the stack starts right at the end address. *)
    if LoadsOverlaysOnCall and (CurrentOverlay <> 0) then
    begin
      Emit('OVR_WINDOW', 'equ LIMIT-$2000', '');
      Emit('STACK_TOP', 'equ OVR_WINDOW', '');
    end
    else
      Emit('STACK_TOP', 'equ LIMIT', '');

    Emit('STACK', '= STACK_TOP-' + IntToStr(StackSize), '');
    EmitI('if HEAP + 32767 < STACK');
    Emit('STACK', '= HEAP + 32767', '');
    EmitI('endif');
  end;

  EmitC('');
  EmitC('end');
  EmitC('');

  BinFile2 := PosixToNative(BinFile);

  EmitI('LUA');
  EmitI('if sj.calc("__ERRORS__") ~= 0 then print() end');

  (* The resident code ends at HEAP. With file overlays, it may have already
   * run beyond 64K before an overlay, and the org back to it then wraps
   * around. The address saved before the overlay still tells the truth. *)
  EmitI('ProgEnd = sj.calc("HEAP")');
  if UsesFileOverlays then
    for I := 0 to CurrentOverlay - 1 do
      EmitI('ProgEnd = math.max(ProgEnd, sj.calc("OLD_ORG_' + IntToStr(I) + '"))');

  if MapperOvr then
    EmitI('SegInfo("Program",sj.calc("TEXT"),ProgEnd,sj.calc("$8000-TEXT"), "")')
  else
    EmitI('SegInfo("Program",sj.calc("TEXT"),ProgEnd,sj.calc("STACK-TEXT"), "")');
  if MapperOvr then
  begin
    EmitI('SegInfo("Heap",sj.calc("HEAP"),sj.calc("HEAP+HEAP_LOW"), 32767, "")');
    EmitI('if sj.calc("HEAP_HIGH") >= 4 then SegInfo("Heap",0xC000,sj.calc("STACK"), 32767, "") end');
  end
  else
    EmitI('SegInfo("Heap",sj.calc("HEAP"),sj.calc("STACK"), 32767, "")');
  EmitI('SegInfo("Stack",sj.calc("STACK"),sj.calc("STACK_TOP"),65535, "")');

  if CurrentOverlay <> 0 then
  begin
    EmitI('print()');

    (* Where the overlays live, which decides how OvrInfo reports them. *)
    if UsesFileOverlays then
      OvrKind := 'file'
    else if Binary = btZX128 then
      OvrKind := 'bank'
    else if Binary = btZXN then
      OvrKind := 'page'
    else
      OvrKind := 'addr';

    for I := 0 to CurrentOverlay - 1 do
      EmitI('OvrInfo("' + IntToStr(I) + '","' + OvrKind + '")');
  end;

  if MapperOvr then
  begin
    EmitI('if sj.calc("TEXT_END")>0x8000 then print() error("\nProgram too large.") end');
    EmitI('if sj.calc("STACK")<0xC000 then print() error("\nEnd address too low for overlays.") end');
  end
  else
    EmitI('if ProgEnd>sj.calc("STACK") then print() error("\nProgram too large.") end');
  EmitI('if sj.calc("__ERRORS__") ~= 0 then sj.exit() end');

  EmitI('ENDLUA');

  if Binary = btZX128 then
  begin
    EmitI('slot 3');
    EmitI('page 0');
    EmitI('org 23388');
    EmitI('db 16');
  end;

  if (Binary = btZX128) or (Binary = btZXN) then
  begin
    EmitI('org numpages');
    EmitI('db ' + IntToStr(CurrentOverlay));
  end;

  if Binary in [btCPM, btCPM3, btMSX1, btMSX2] then
  begin
    (* The overlays have already been saved, see ParseFileOverlay. *)
    EmitI('savebin "' + BinFile + '",$0100,TEXT_END-$0100');
  end
  else if Binary = btAgon then
  begin
    EmitI('savebin "' + BinFile + '",$0000,TEXT_END');
    if CurrentOverlay <> 0 then
      EmitI('savedev "' + ChangeExt(BinFile, '.ovr') + '",8,0,' + IntToStr(CurrentOverlay * 8192))
    else
  end
  else if Format = tfBinary then
  begin
    EmitI('savebin "' + BinFile + '",TEXT,TEXT_END-TEXT');
    WriteZXOverlays(ChangeExt(BinFile, ''))
  end
  else if Format = tfPlus3Dos then
  begin
    EmitI('save3dos "' + BinFile + '",TEXT,TEXT_END-TEXT,3,TEXT');
    WriteZXOverlays(ChangeExt(BinFile, ''))
  end
  else if Format = tfTape then
  begin
    EmitI('emptytap "' + BinFile2 + '"');

    EmitI('org 0');

    Loader := LoaderPath;

    if AddrOrigin >= 0 then
    begin
      Loader := ChangeExt(AsmFile, '.ldr');
      if not CopyFile(LoaderPath, Loader)
        or not PatchLoader(Loader, GetOrigin - 1) then
          Error('Cannot prepare loader');
    end;

    EmitI('incbin "' + PosixToNative(Loader) + '"');

    EmitI('savetap "' + BinFile2 + '",BASIC,"run.bas",$0080,$-$0080,0');
    EmitI('savetap "' + BinFile2 + '",CODE,"bin",TEXT,TEXT_END-TEXT');
    WriteZXOverlays(BinFile2);
  end
  else if Format = tfRunDir then
  begin
    {$i-}
    MkDir(BinFile);
    IOResult;
    CleanDir(BinFile);
    {$i+}

    CopyFile(LoaderPath, BinFile + '/run.bas');
    if (AddrOrigin >= 0)
      and not PatchLoader(BinFile + '/run.bas', GetOrigin - 1) then
        Error('Cannot prepare loader');
    EmitI('save3dos "' + BinFile + '/bin",TEXT,TEXT_END-TEXT,3,TEXT');
    WriteZXOverlays(BinFile + '/');
  end
  else if Format = tfSnapshot then
    EmitI('savesna "' + BinFile + '",TEXT');

  if (Binary in [btZX, btZX128]) and not Release then
      EmitI('.BPLIST "' + ChangeExt(BinFile, '.brk') + '" fuse');
end;

(**
 * Collects (textual) info about all variables from the given symbol to the most
 * recent scope marker, so they can be added to the generated assembly.
 *)
procedure CollectVars(Sym: PSymbol; var S: String);
begin
  if Sym^.Kind <> scScope then CollectVars(Sym^.Prev, S);

  if Sym^.Kind = scVar then
  begin
    if S <> '' then S := S + ', ' + Sym^.Name else S := Sym^.Name;
    S := S + '(';
    if Sym^.Tag <> '' then
      S := S + '@' + Sym^.Tag + ')'
    else
    begin
    if Sym^.Value > 0 then S := S + '+';
    S := S + IntToStr(Sym^.Value) + ')';
    end;
  end;
end;

(**
 * Emits the given Pascal string (length byte first) as db statements, with the
 * given tag on the first one. Mostly escaping of problematic characters. Long
 * strings are split over several lines, because sjasmplus accepts at most 128
 * bytes per db. The peephole optimizer never merges lines into more than 80
 * characters, so it cannot undo this.
 *)
procedure EmitAsmStr(Tag: String; const S: String);
const
  MaxBytes = 64;
var
  T: String;
  Quotes: Boolean;
  I, Bytes: Integer;
  C: Char;
begin
  T := 'db ' + IntToStr(Length(S));
  Bytes := 1;
  Quotes := False;

  for I := 1 to Length(S) do
  begin
    if Bytes = MaxBytes then
    begin
      if Quotes then T := T + '"';
      Emit(Tag, T, '');
      Tag := '';
      T := 'db ';
      Bytes := 0;
      Quotes := False;
    end;

    C := S[I];
    if (C < ' ') or (C > '~') or (C = '"') or (C = '´') or (C = '\') then
    begin
      if Quotes then
      begin
        T := T + '"';
        Quotes := False;
      end;
      if Bytes <> 0 then T := T + ',';
      T := T + IntToStr(Ord(C));
    end
    else
    begin
      if not Quotes then
      begin
        if Bytes <> 0 then T := T + ',';
        T := T + '"';
        Quotes := True;
      end;
      T := T + C;
    end;

    Inc(Bytes);
  end;

  if Quotes then T := T + '"';

  Emit(Tag, T, '');
end;

(**
 * Emits all strings collected in the string list as db items, disposing them on
 * the way. Stops at the given entry, which may be nil to emit the whole list.
 * Called once after each overlay (with the value of the list pointer immediately
 * before the overlay) and once at the end of the whole program (with nil).
 *)
procedure EmitStrings(Stop: PStringLiteral);
var
  Temp: PStringLiteral;
begin
  while Strings <> Stop do
  begin
    EmitC('');
    EmitAsmStr(Strings^.Tag, Strings^.Value);
    Temp := Strings^.Next;
    Dispose(Strings);
    Strings := Temp;
  end;
end;

procedure EmitSpace(Bytes: Integer); forward;

(*
 * Emits the prologue for a procedure or function that uses the standard
 * calling convention. The stack frame looks like this:
 *
 * +------------------+
 * | result (if any)  |
 * | 1st argument     |
 * | ...              |
 * | nth argument     |
 * | return addr      |
 * | old base pointer | <-- frame pointer
 * | 1st local        |
 * | ...              |
 * | nth local        | <-- stack pointer
 * +------------------+
 *
 * All access to local variables that are stored on the stack happens via the
 * frame pointer. The frame pointer is kept in the display entry matching the
 * nesting level of the procedure of function. It is not kept in a register
 * pair. The old frame pointer for that nesting level is stored on the stack.
 * Arguments are cleanup up by the caller.
 *)
procedure EmitPrologue(Sym: PSymbol);
var
  V: String;
begin
  V := '';
  CollectVars(SymbolTable, V);
  if V <> '' then
  begin
    EmitC('var ' + V);
    EmitC('');
  end;

  if Sym = Nil then
  begin
    Emit('main', '', '');
    EmitI('ld (display),sp');
    if CurrentOverlay <> 0 then
    begin
      (* Overlays are only known to be in use at this point, so the reset of
       * the overlay state on a ZX (re)start via USR lives here, not in
       * __init. *)
      if Binary in [btZX128, btZXN] then
      begin
        EmitI('ld hl,mystack+64');
        EmitI('ld (localsp),hl');
        EmitI('ld a,$ff');
        EmitI('ld (curpage),a');
      end;

      if Binary = btZX128 then
      begin
        EmitI('ld a,0');
        EmitI('call banksel');
      end
      else if Binary = btZXN then
      begin
        EmitI('ld a,32');
        EmitI('call banksel');
      end
      else if Binary = btAgon then
      begin
        EmitI('call overload');
        EmitI('ld a,8');
        EmitI('call banksel');
      end
      else if Binary = btMSX2 then
      begin
        (* The upper free block of the heap, see EmitFooter. *)
        EmitI('if HEAP_HIGH >= 4');
        EmitI('ld hl,0');
        EmitI('ld ($C000),hl');
        EmitI('ld hl,HEAP_HIGH');
        EmitI('ld ($C002),hl');
        EmitI('endif');
        EmitI('call ovlinit');
      end
      else if UsesFileOverlays then
      begin
        (* Nothing loaded yet, so no overlay number may match. *)
        EmitI('ld a,$ff');
        EmitI('ld (curpage),a');
      end;
    end;
  end
  else
  begin
    Emit(Sym^.Tag, '', 'Prologue');
    EmitI('ld hl,(display+' + IntToStr(Level * 2) + ')');
    EmitI('push hl');

    EmitI('ld (display+' + IntToStr(Level * 2) + '),sp');

    EmitSpace(-Offset);

    if StackMode then
      EmitCall(LookupBuiltInOrFail('CheckStack'));
  end;
end;

(**
 * Emits the epilogue to a procedure or function that uses standard calling
 * convention. Restores the old frame pointer.
 *)
procedure EmitEpilogue(Sym: PSymbol);
begin
  if Sym <> nil then
  begin
    Emit(ExitTarget, 'ld sp,(display+' + IntToStr(Level * 2) + ')', 'Epilogue');

    EmitI('pop hl');
    EmitI('ld (display+' + IntToStr(Level * 2) + '),hl');
  end;

  EmitI('ret');
end;

(**
 * Emits code that puts the address of the given symbol on the stack. Takes into
 * account the addressing mode (global vs. local), indirection and a possible
 * offset.
 *)
procedure EmitAddress(Sym: PSymbol);
begin
  with Sym^ do
  begin
    if (Tag <> '') and (Tag <> 'RESULT') then (* TODO: This is ugly. *)
    begin
      Emit('', 'ld hl,' + Tag, 'Global ' + Name);
      EmitI('push hl');
    end
    else
    begin
      // TODO: Make this a macro to ease optimization?
      Emit('', 'ld hl,(display+' + IntToStr(Level * 2) + ')', 'Local ' + Name);
      if Value <> 0 then
      begin
        Emit('', 'ld de,' + IntToStr(Value), '');
        Emit('', 'add hl,de', '');
      end;
      Emit('', 'push hl', '');
    end;

    if sfReference in Flags then
    begin
      // TODO: Make this a macro to ease optimization?
      Emit('', 'pop hl', '');
      Emit('', 'ld e,(hl)', '');
      Emit('', 'inc hl', '');
      Emit('', 'ld d,(hl)', '');
      Emit('', 'push de', '');
    end;

    if Value2 <> 0 then
    begin
      EmitI('pop hl');
      if Value2 <> 0 then
      begin
        EmitI('ld de,' + IntToStr(Value2));
        EmitI('add hl,de');
      end;
      EmitI('push hl');
    end;
  end;
end;

(**
 * Emits code that pops an address off the stack and pushes data located at
 * that address on the stack. Takes into account the given datatype (mostly
 * for the size)
 *)
procedure EmitLoad(DataType: PSymbol);
begin
  if DataType = dtUnknown then
    Error('Cannot read through untyped pointer');

  if DataType^.Kind = scStringType then
  begin
    EmitI('pop hl');
    EmitI('call __loadstr');
    Exit;
  end;

  if DataType = dtReal then
  begin
    EmitI('pop hl');
    EmitI('call __loadfp');
    EmitI('pushfp');
    Exit;
  end;

  case DataType^.Value of
    1: begin
          EmitI('pop hl');
          EmitI('ld d,0');
          EmitI('ld e,(hl)');
          EmitI('push de');
        end;
    2: begin
          EmitI('pop hl');
          EmitI('ld de,(hl)');
          EmitI('push de');
       end;
    else
    begin
      Emit('', 'pop hl', 'Load');
      EmitI('ld bc,' + IntToStr(DataType^.Value));
      EmitI('call __load16');
    end
  end;
end;

(**
 * Emits code that pops an address off the stack and pushes data located at
 * that address on the stack. Takes into account the given datatype (mostly
 * for the size)
 *)procedure EmitStore(DataType: PSymbol);
begin
  if DataType^.Kind = scStringType then
  begin
    if Optimize and (Code <> nil) then
    begin
      if Code^.Instruction = 'call __loadstr' then
      begin
        RemoveCode;
        EmitI('pop de');
        EmitI('ld a,' + IntToStr(DataType^.Value - 1));
        EmitI('call __movestr');
        Exit;
      end;
    end;

    EmitI('ld a,' + IntToStr(DataType^.Value - 1));
    EmitI('call __storestr');
    Exit;
  end;

  if DataType = dtReal then
  begin
    EmitI('popfp');
    EmitI('exx');
    EmitI('pop hl');
    EmitI('call __storefp');
    Exit;
  end;


  case DataType^.Value of
    1: begin
          EmitI('pop de');
          EmitI('pop hl');
          EmitI('ld (hl),e');
        end;
    2: begin
          EmitI('pop de');
          EmitI('pop hl');
          EmitI('ld (hl),de');
        end;
    else
    begin
      if Optimize and (Code^.Instruction = 'call __load16') then
      begin
        RemoveCode;
        EmitI('pop de');
        EmitI('ldir');
      end
      else
      begin
        EmitI('ld bc,' + IntToStr(DataType^.Value));
        EmitI('call __store16');
      end;
    end;
  end;
end;

procedure EmitLiteral(Value: Integer);
begin
  Emit('', 'ld de,' + IntToStr(Value), 'Literal ' + IntToStr(Value));
  EmitI('push de');
end;

(**
 * Return assembly that emits a given number of zero bytes. Works around
 * an sjasmplus bug that lets "db 1,0" truncate the program counter to
 * 16 bits when no other directive does.
 *)
function ZeroFill(Count: Integer): String;
begin
  if Count = 1 then
    ZeroFill := 'db 0'
  else
    ZeroFill := 'ds ' + IntToStr(Count) + ',0';
end;

(**
 * Emits code that grows the stack by the given number of bytes.
 *)
procedure EmitSpace; (* (Bytes: Integer) *)
begin
  if Bytes <= 10 then
  begin
    while Bytes > 1 do
    begin
      EmitI('push hl');
      Bytes := Bytes - 2;
    end;
    if Bytes > 0 then EmitI('dec sp');
  end
  else if Bytes = 256 then
    EmitI('call __mkstr')
  else
  begin
    Emit('', 'ld hl,-' + IntToStr(Bytes), 'Space');
    EmitI('add hl,sp');
    EmitI('ld sp,hl');
  end;
end;

(**
 * Emits code that shrinks the stack by the given number of bytes.
 *)
procedure EmitClear; (* (Bytes: Integer) *)
begin
  if Bytes <= 10 then
  begin
    while Bytes > 1 do
    begin
      EmitI('pop hl');
      Bytes := Bytes - 2;
    end;
    if Bytes > 0 then EmitI('inc sp');
  end
  else if Bytes = 256 then
    EmitI('call __rmstr')
  else
  begin
    Emit('', 'ld hl,' + IntToStr(Bytes), 'Clear');
    EmitI('add hl,sp');
    EmitI('ld sp,hl');
  end;
end;

(**
 * Emits code implementing the given relational operator for 16 bit integers.
 *)
procedure EmitRelOp(Op: TToken);
begin
  if (Op = toGt) or (Op = toLeq) then
  begin
    Emit('','pop hl', 'RelOp ' + IntToStr(Ord(Op)));
    EmitI('pop de');
  end
  else
  begin
    Emit('','pop de', 'RelOp ' + IntToStr(Ord(Op)));
    EmitI('pop hl');
  end;

  case Op of
    toEq:         EmitI('call __int16_eq');
    toNeq:        EmitI('call __int16_neq');
    toLt, toGt:   EmitI('call __int16_lt');
    toLeq, toGeq: EmitI('call __int16_geq');
  end;

  Emit('', 'ld h,0', '');
  Emit('', 'ld l,a', '');
  Emit('', 'push hl', '');
end;

procedure EmitUnOp(Op: TToken; DataType: PSymbol); forward;

(**
 * Emits code implementing the given relational operator for strings.
 *)
procedure EmitStrOp(Op: TToken);
var
  Invert: Boolean;
begin
  Invert := (Op = toNeq) or (Op = toGt) or (Op = toGeq);

  case Op of
    toEq, toNeq: EmitI('call __streq');
    toLt, toGeq: EmitI('call __strlt');
    toGt, toLeq: EmitI('call __strleq');
  end;

  EmitClear(512);

  EmitI('push de');
  if Invert then EmitUnOp(toNot, dtBoolean);
end;

procedure EmitNeg(DataType: PSymbol); forward;

(**
 * Emits the given set operation.
 *)
procedure EmitSetOp(Op: TToken);
var
  Invert: Boolean;
begin
  Invert := Op = toNeq;

  if Op = toIn then
  begin
    EmitI('call __setmember');
    EmitClear(34);
    EmitI('push de');
  end
  else
  begin
    case Op of
      toAdd: EmitI('call __setadd');
      toSub: EmitI('call __setsub');
      toMul: EmitI('call __setmul');

      toEq, toNeq: EmitI('call __seteq');
      toLeq: EmitI('call __setleq');
      toGeq: EmitI('call __setgeq');
    end;

    if Op in [toAdd, toSub, toMul] then
      EmitClear(32)
    else
    begin
      EmitClear(64);
      EmitI('push de');
    end;

    if Invert then EmitUnOp(toNot, dtBoolean);
  end;
end;

(**
 * Emits code implementing the given mathematic operation for floats.
 *)
procedure EmitFloatOp(Op: TToken);
var
  Invert: Boolean;
begin
  EmitI('popfp');
  EmitI('exx');
  EmitI('popfp');

  Invert := (Op = toNeq) or (Op = toGt) or (Op = toGeq);

  case Op of
    toAdd: EmitI('call __fpadd');
    toSub: EmitI('call __fpsub');
    toMul: EmitI('call __fpmul');
    toDiv: EmitI('call __fpdiv');

    toEq, toNeq: EmitI('call __flteq');
    toLt, toGeq: EmitI('call __fltlt');
    toGt, toLeq: EmitI('call __fltleq');
  else
    Error(TokenStr[Op] + ' not allowed for Real');
  end;

  if Op in [toAdd, toSub, toMul, toDiv] then
  begin
    EmitI('pushfp');
  end
  else EmitI('push de');

  if Invert then EmitUnOp(toNot, dtBoolean);
end;

(**
 * Emits code that performs an unconditional jump to the given target.
 *)
procedure EmitJump(Target: String);
begin
    EmitI('jp ' + Target);
end;

(**
 * Emits code that performs a conditional jump to the given target.
 *)
procedure EmitJumpIf(When: Boolean; Target: String);
begin
  EmitI('pop hl');
  EmitI('bit 0,l');
  if When then
    EmitI('jp nz,' + Target)
  else
    EmitI('jp z,' + Target);
end;

(**
 * Emits code the performs the given math or bit binary operation on integers.
 * Data type is also passed as a parameter because some 8 bit cases can be
 * implemented by shorter code.
 *)
procedure EmitBinOp(Op: TToken; DataType: PSymbol);
begin
  Emit('', 'pop de', '');
  Emit('', 'pop hl', '');

  case Op of
    toAdd: EmitI('add hl,de');
    toSub: begin
             EmitI('xor a');
             EmitI('sbc hl,de');
           end;
    toMul: Emit('', 'call __mul16', 'Mul');
    toDivKW: Emit('', 'call __sdiv16c', 'Div');
    toMod: begin Emit('', 'call __sdiv16c', 'Mod'); EmitI('ex hl,de'); end;
    toAnd: begin
             EmitI('ld a,h'); EmitI('and d'); EmitI('ld h,a');
             EmitI('ld a,l'); EmitI('and e'); EmitI('ld l,a');
           end;
    toOr: begin
             EmitI('ld a,h'); EmitI('or d'); EmitI('ld h,a');
             EmitI('ld a,l'); EmitI('or e'); EmitI('ld l,a');
           end;
    toXor: begin
             EmitI('ld a,h'); EmitI('xor d'); EmitI('ld h,a');
             EmitI('ld a,l'); EmitI('xor e'); EmitI('ld l,a');
           end;
    toShl: begin
              EmitI('call __int_shl');
           end;
    toShr: begin
              EmitI('call __int_shr');
           end;
    end;
  Emit('', 'push hl', '');
end;

(**
 * Emits code the performs the given math or bit unary operation on integers.
 * Data type is also passed as a parameter because some 8 bit cases can be
 * implemented by shorter code.
 *)
procedure EmitUnOp; (* (Op: TToken; DataType: PSymbol) *)
begin
  case Op of
    toNot:
      begin
        Emit('', 'pop hl', 'Not');
        if DataType = dtBoolean then
        begin
          EmitI('ld a,1');
          EmitI('xor l');
          EmitI('ld l,a');
        end
        else
        begin
          if DataType = dtInteger then
          begin
            EmitI('ld a,h');
            EmitI('cpl');
            EmitI('ld h,a');
          end;
          EmitI('ld a,l');
          EmitI('cpl');
          EmitI('ld l,a');
        end;
        EmitI('push hl');
      end;
  end;
end;

(**
 * Emits code that implements negation for the data type passed as a parameter.
 *)
procedure EmitNeg; (* (DataType: PSymbol) *)
begin
  if (DataType = dtInteger) or (DataType = dtByte) then
  begin
    EmitI('pop de');
    EmitI('and a');
    EmitI('sbc hl,hl');
    EmitI('sbc hl,de');
    EmitI('push hl');
  end
  else if DataType = dtReal then
  begin
    EmitI('popfp');

    EmitI('ld a,b');
    EmitI('xor 128');
    EmitI('ld b,a');

    EmitI('pushfp');
  end
  else Error('Invalid type ' + TypeName(DataType));
end;

(**
 * Emits code that performs increment-by-one for the given data type (basically
 * 8 or 16 bit integer).
 *)
procedure EmitInc(DataType: PSymbol);
begin
  EmitI('pop hl');

  if DataType^.Value = 2 then
    EmitI('call __inc16')
  else
    EmitI('inc (hl)');
end;

(**
 * Emits code that performs decrement-by-one for the given data type (basically
 * 8 or 16 bit integer).
 *)
procedure EmitDec(DataType: PSymbol);
begin
  EmitI('pop hl');

  if DataType^.Value = 2 then
    EmitI('call __dec16')
  else
    EmitI('dec (hl)');
end;

(**
 * Emits code that performs shift-left-by-one for the given data type (basically
 * 8 or 16 bit integer).
 *)
procedure EmitShl;
begin
  EmitI('pop hl');
  EmitI('add hl,hl');
  EmitI('push hl');
end;

(**
 * Emits the Str(V, S) statement with zero format specifiers. Type of value
 * and string variable are given as parameters. All values are on the stack.
 *)
procedure EmitStr(DataType, VarType: PSymbol);
begin
  while DataType^.Kind = scSubrangeType do
    DataType := DataType^.DataType;

  EmitI('ld a,' + IntToStr(VarType^.Value - 1));

  if (DataType = dtInteger) or (DataType = dtByte) then
  begin
    EmitI('pop de');
    EmitI('pop hl');
    EmitI('call __strn');
  end
  else if DataType = dtChar then
  begin
    EmitI('pop de');
    EmitI('pop hl');
    EmitI('call __strc');
  end
  else if DataType^.Kind = scStringType then
  begin
    EmitI('pop de');
    { String on stack }
    EmitI('call __strs');
  end
  else if DataType = dtReal then
  begin
    EmitI('pop de');
    EmitI('exx');
    EmitI('popfp');
    EmitI('call __strf');
  end
  else if DataType^.Kind = scEnumType then
  begin
    EmitI('pop de');
    EmitI('pop bc');
    EmitI('ld hl,' + DataType^.Tag);
    EmitI('call __stre');
  end
  else Error('Unprintable type: ' + TypeName(DataType));
end;

(**
 * Emits the Str(V, S) statement with one format specifier. Type of value
 * and string variable are given as parameters. All values are on the stack.
 *)
procedure EmitStr1(DataType, VarType: PSymbol);
begin
  while DataType^.Kind = scSubrangeType do
    DataType := DataType^.DataType;

  EmitI('ld a,' + IntToStr(VarType^.Value - 1));

  if (DataType = dtInteger) or (DataType = dtByte) then
  begin
    EmitI('pop de');
    EmitI('pop bc');
    EmitI('pop hl');
    EmitI('call __strn_fmt');
  end
  else if DataType = dtChar then
  begin
    EmitI('pop de');
    EmitI('pop bc');
    EmitI('pop hl');
    EmitI('call __strc_fmt');
  end
  else if DataType^.Kind = scStringType then
  begin
    EmitI('pop de');
    EmitI('pop bc');  (* C = width, used by __strs_fmt *)
    { String on stack }
    EmitI('call __strs_fmt');
  end
  else if DataType = dtReal then
  begin
    EmitI('pop de'); (* addr *)
    EmitI('pop bc'); (* width *)
    EmitI('exx');
    EmitI('popfp');
    EmitI('call __strf_exp');
  end
  else if DataType^.Kind = scEnumType then
  begin
    EmitI('pop de');              (* DE = destination *)
    EmitI('pop bc');              (* C = width *)
    EmitI('pop hl');              (* L = enum value *)
    EmitI('ld b,c');              (* B = width *)
    EmitI('ld c,l');              (* C = enum value, B = width *)
    EmitI('ld hl,' + DataType^.Tag);
    EmitI('call __stre_fmt');
  end
  else Error('Unprintable type: ' + TypeName(DataType));
end;

(**
 * Emits the Str(V, S) statement with two format specifiers. Type of value
 * and string variable are given as parameters. All values are on the stack.
 *)
procedure EmitStr2(DataType, VarType: PSymbol);
begin
  EmitI('ld a,' + IntToStr(VarType^.Value - 1));

  if DataType = dtReal then
  begin
    EmitI('pop hl'); (* address *)
    EmitI('pop de'); (* decimals  *)
    EmitI('pop bc'); (* width    *)
    EmitI('exx');
    EmitI('popfp');
    EmitI('call __strf_fix');
  end
  else Error('Unprintable type: ' + TypeName(DataType));
end;

(**
 * Emits the console Write statement with zero format specifiers. The type of
 * the value is given as parameter. The value resides on the stack.
 *
 * TODO Merge with or leverage code from EmitStr?
 *)
procedure EmitWrite(DataType: PSymbol);
begin
  while DataType^.Kind = scSubrangeType do
    DataType := DataType^.DataType;

  if (DataType = dtInteger) or (DataType = dtByte) then
  begin
    Emit('', 'pop hl', '');
    EmitI('call __putn');
  end
  else if DataType = dtChar then
  begin
    Emit('', 'pop de', '');
    EmitI('ld a,e');
    EmitI('call __putc');
  end
  else if DataType^.Kind = scStringType then
  begin
    if Optimize and (Code <> nil) then
    begin
      if Code^.Instruction = 'call __loadstr' then
      begin
        RemoveCode;
        EmitI('call __puts');
        Exit;
      end;
    end;

    EmitI('ld hl,0');
    EmitI('add hl,sp');
    EmitI('call __puts');
    EmitI('call __rmstr');
  end
  else if DataType = dtReal then
  begin
    EmitI('popfp');
    EmitI('call __putf');
  end
  else if DataType^.Kind = scEnumType then
  begin
    EmitI('pop hl');
    EmitI('ld de,' + DataType^.Tag);
    EmitI('call __pute');
  end
  else Error('Unprintable type: ' + TypeName(DataType));
end;

(**
 * Emits the console Write statement with one format specifier. The type of
 * the value is given as parameter. All values reside on the stack.
 *
 * TODO Merge with or leverage code from EmitStr1?
 *)
procedure EmitWrite1(DataType: PSymbol);
begin
  while DataType^.Kind = scSubrangeType do
    DataType := DataType^.DataType;

  Emit('', 'pop bc', '');

  if (DataType = dtInteger) or (DataType = dtByte) then
  begin
    Emit('', 'pop hl', '');
    EmitI('call __putn_fmt');
  end
  else if DataType = dtChar then
  begin
    Emit('', 'pop hl', '');
    EmitI('call __putc_fmt');
  end
  else if DataType^.Kind = scStringType then
  begin
    EmitI('ld hl,0');
    EmitI('add hl,sp');
    EmitI('call __puts_fmt');
    EmitI('call __rmstr');
  end
  else if DataType = dtReal then
  begin
    EmitI('exx');
    EmitI('popfp');
    EmitI('call __putf_exp');
  end
  else if DataType^.Kind = scEnumType then
  begin
    EmitI('pop hl');
    EmitI('ld de,' + DataType^.Tag);
    EmitI('call __pute_fmt');
  end
  else Error('Unprintable type: ' + TypeName(DataType));
end;

(**
 * Emits the console Write statement with two format specifiers. The type of
 * the value is given as parameter. All values reside on the stack.
 *
 * TODO Merge with or leverage code from EmitStr2?
 *)
procedure EmitWrite2(DataType: PSymbol);
begin
  if DataType <> dtReal then Error('Unprintable type for format 2: ' + TypeName(DataType));

  EmitI('pop bc');
  EmitI('pop de');
  EmitI('exx');
  EmitI('popfp');
  EmitI('call __putf_fix');
end;

(**
 * Flushes and closes the assembly target file.
 *)
procedure CloseTarget;
begin
  Flush;
  Close(Target);
end;

(**
 * Emits a promotion from a single character to a string.
 *)
procedure EmitCharToString;
begin
  EmitI('pop de');
  EmitI('call __char2str');
end;

(* -------------------------------------------------------------------------- *)
(* --- Type checker --------------------------------------------------------- *)
(* -------------------------------------------------------------------------- *)

type
  (**
   * The types of type check we can perform.
   *
   * TODO Check whether this distinction still makes sense.
   *)
  TTypeCheck = (tcExact, tcAssign, tcExpr);

(**
 * Reduces an ordinal type to the type it is compatible with: aliases and
 * subranges to their base type, and Byte to Integer.
 *)
function OrdinalBase(T: PSymbol): PSymbol;
begin
  while T^.Kind in [scAliasType, scSubrangeType] do T := T^.DataType;
  if T = dtByte then T := dtInteger;
  OrdinalBase := T;
end;

(**
 * Checks that T is a scalar (ordinal) type and returns it unchanged.
 *)
function CheckScalar(T: PSymbol): PSymbol;
begin
  if not (T^.Kind in [scType, scEnumType, scSubrangeType, scAliasType])
    or (OrdinalBase(T) = dtReal) or (OrdinalBase(T) = dtUnknown) then
      Error('Scalar expected');
  CheckScalar := T;
end;

(**
 * Checks that the scalar type T is compatible with the element type Elem
 * (of a set, or of a case selector) and returns T unchanged. A nil on either
 * side, as produced by the empty set, is compatible with everything.
 *)
function CheckElement(Elem, T: PSymbol): PSymbol;
begin
  if (Elem <> nil) and (T <> nil) and (OrdinalBase(Elem) <> OrdinalBase(T)) then
    Error('Incompatible types');
  CheckElement := T;
end;

(**
 * Performs assignment type check. Might promote either type to the other
 * depending on the kind of check.
 *)
function TypeCheck(Left, Right: PSymbol; Check: TTypeCheck): PSymbol;
begin
  if Left = nil then Error('Error in TypeCheck: Left = nil');
  if Right = nil then Error('Error in TypeCheck: Right = nil');

  if Left^.Kind = scSubrangeType then Left := Left^.DataType;
  if Right^.Kind = scSubrangeType then Right := Right^.DataType;

  if Left = Right then
  begin
    TypeCheck := Left;
    Exit;
  end;

  (* The empty set has no element type and is compatible with every set. *)
  if (Left^.Kind = scSetType) and (Right^.Kind = scSetType) then
  begin
    CheckElement(Left^.DataType, Right^.DataType);
    if Left^.DataType = nil then TypeCheck := Right else TypeCheck := Left;
    Exit;
  end;

  if (Left^.Kind = scPointerType) and (Right^.Kind = scPointerType) then
  begin
    if (Left^.DataType <> nil) and (Right^.DataType <> nil) and (Left^.DataType <> Right^.DataType) then
      Error('Incompatible pointer types');

    TypeCheck := Left;
    Exit;
  end;

  if (Left = dtReal) and ((Right = dtInteger) or (Right = dtByte)) then
  begin
    EmitI('pop hl');
    EmitI('call FLOAT');
    EmitI('pushfp');
    TypeCheck := dtReal;
    Exit;
  end;

  if ((Left = dtInteger) or (Left = dtByte)) and (Right = dtReal) and (Check <> tcAssign) then
  begin
    EmitI('popfp');
    EmitI('exx');
    EmitI('pop hl');
    EmitI('exx');
    EmitI('pushfp');
    EmitI('exx');
    EmitI('call FLOAT');
    EmitI('exx');
    EmitI('popfp');
    EmitI('exx');
    EmitI('pushfp');
    EmitI('exx');
    EmitI('pushfp');
    TypeCheck := dtReal;
    Exit;
  end;

  if Check = tcExpr then
  begin
    if (Left^.Kind = scStringType) and (Right^.Kind = scStringType) then
    begin
      TypeCheck := dtString;
      Exit;
    end;

    if (Left = dtInteger) and (Right = dtByte) or (Left = dtByte) and (Right = dtInteger) then
    begin
      TypeCheck := dtInteger;
      Exit;
    end;
  end
  else if Check = tcAssign then
  begin
    if (Left^.Kind = scStringType) and (Right^.Kind = scStringType) then
    begin
      (* Clamp the length byte of the string on the stack to the target type's
         maximum length, so that value parameters and assignments to shorter
         string types never carry oversized data into the callee's frame. *)
      if Left^.Value < Right^.Value then
      begin
        EmitI('ld a,' + IntToStr(Left^.Value - 1));
        EmitI('call __strclamp');
      end;
      TypeCheck := Left;
      Exit;
    end;

    if (Left = dtInteger) and (Right = dtByte) then
    begin
      TypeCheck := dtInteger;
      Exit;
    end
    else if (Left = dtByte) and (Right = dtInteger) then
    begin
      TypeCheck := dtByte;
      Exit;
    end
  end;

  if (Left^.Kind = scStringType) and (Right = dtChar) then
  begin
    EmitCharToString;
    TypeCheck := dtString;
    Exit;
  end;

  if Check = tcExact then
  begin
    if (Left^.Kind = scStringType) and (Right^.Kind = scStringType) then
    begin
      TypeCheck := dtString;
      Exit;
    end;
  end;

  Error('Type error, expected ' + TypeName(Left) + ', got ' + TypeName(Right));
end;

(* -------------------------------------------------------------------------- *)
(* --- Parser --------------------------------------------------------------- *)
(* -------------------------------------------------------------------------- *)

(**
 * Expects a certain token then consumes it. Shorthand for a very frequent
 * statement sequence. Saves a line of code here and there.
 *)
procedure ParseToken(T: TToken);
begin
  Expect(T);
  NextToken;
end;

function ParseExpression: PSymbol; forward;

(**
 * Parses a (potentially empty) chain of Pascal selectors, that is, array
 * indexing ([]), field selection (.), and pointer dereference (^). Used by
 * ParseVariableAccess (coming from a variable) and ParseVariableChain (coming
 * from an expression). Variable and Offset implement deferred global-address
 * optimisation:
 * - When Offset >= 0 the base address has not been emitted yet
 *   and will be folded with constant field offsets at compile time
 * - When Offset = -1 the address is already on the stack and Variable is
 *   unused.
 *)
function ParseSelectorChain(Variable, DataType: PSymbol; Offset: Integer): PSymbol;
var
  Field: PSymbol;
  Size: Integer;

  procedure DelayedEmitAddr;
  begin
    if Offset >= 0 then
    begin
      EmitI('ld hl,' + Variable^.Tag + ' + ' + IntToStr(Offset));
      EmitI('push hl');
      Offset := -1;
    end;
  end;

begin
  while Scanner.Token in [toLBrack, toPeriod, toCaret] do
  begin
    if Scanner.Token = toLBrack then
    begin
      DelayedEmitAddr;

      repeat
        NextToken;
        if DataType^.Kind = scArrayType then
        begin
          TypeCheck(DataType^.IndexType, ParseExpression, tcExpr);

          if DataType^.IndexType^.Low <> 0 then
          begin
            EmitLiteral(DataType^.IndexType^.Low);
            EmitBinOp(toSub, dtInteger);
          end;

          DataType := DataType^.DataType;

          Size := DataType^.Value;
          if Size > 1 then
          begin
            case Size of
              2: EmitShl;
              4: begin EmitShl; EmitShl; end;
              else begin
                EmitLiteral(Size);
                EmitBinOp(toMul, dtInteger);
              end;
            end;
          end;
          EmitBinOp(toAdd, dtInteger);
        end
        else if DataType^.Kind = scStringType then
        begin
          TypeCheck(dtInteger, ParseExpression, tcExpr);
          DataType := dtChar;
          EmitBinOp(toAdd, dtInteger);
        end
        else Error('Not an array or a string');
      until Scanner.Token <> toComma;

      Expect(toRBrack);
      NextToken;
    end
    else if Scanner.Token = toPeriod then
    begin
      if DataType^.Kind <> scRecordType then
        Error('Not a record');

      NextToken;
      Expect(toIdent);
      Field := Lookup(Scanner.StrValue, DataType^.DataType, nil);
      if Field = nil then Error('Unknown field "' + Scanner.StrValue + '"');

      DataType := Field^.DataType;

      if Offset >= 0 then
        Inc(Offset, Field^.Value)
      else
      begin
        if Field^.Value <> 0 then
        begin
          EmitLiteral(Field^.Value);
          EmitBinOp(toAdd, dtInteger);
        end;
      end;

      NextToken;
    end
    else
    begin
      DelayedEmitAddr;

      if DataType^.Kind <> scPointerType then
        Error('Not a pointer');

      NextToken;

      EmitI('pop hl');
      EmitI('ld e,(hl)');
      EmitI('inc hl');
      EmitI('ld d,(hl)');
      EmitI('push de');

      if DataType = dtPointer then
        DataType := dtUnknown
      else
        DataType := DataType^.DataType;
    end;
  end;

  DelayedEmitAddr;
  ParseSelectorChain := DataType;
end;

(**
 * Parses access to a variable, result in the final address being on the stack.
 * Defers emitting the base address for globals so the assembler can fold
 * constant field offsets at compile time.
 *)
function ParseVariableAccess(Symbol: PSymbol): PSymbol;
var
  Offset: Integer;
begin
  if (Symbol^.Tag <> '') and (Symbol^.Tag <> 'RESULT') then
    Offset := 0
  else
  begin
    EmitAddress(Symbol);
    Offset := -1;
  end;
  ParseVariableAccess := ParseSelectorChain(Symbol, Symbol^.DataType, Offset);
end;

(**
 * Continues variable access when the address is already on the stack. Used
 * when a pointer expression (rather than a variable) is the var-param root.
 *)
function ParseVariableChain(DataType: PSymbol): PSymbol;
begin
  ParseVariableChain := ParseSelectorChain(nil, DataType, -1);
end;

(**
 * Parses a single actual argument for a procedure or function call.
 *)
procedure ParseArgument(Sym: PSymbol; I: Integer);
var
  Sym2, T: PSymbol;
begin
  if Sym^.ArgIsRef[I] then
  begin
    Expect(toIdent);
    Sym2 := LookupGlobalOrFail(Scanner.StrValue);
    if Sym2^.Kind = scVar then
    begin
      NextToken;
      T := ParseVariableAccess(Sym2);
    end
    else
    begin
      T := ParseExpression;
      if T^.Kind <> scPointerType then
        Error('Variable or pointer dereference expected');
      Expect(toCaret);
      NextToken;
      if T = dtPointer then T := dtUnknown else T := T^.DataType;
      T := ParseVariableChain(T);
    end;
    if Sym^.ArgTypes[I] <> nil then
      TypeCheck(Sym^.ArgTypes[I], T, tcAssign);
  end
  else
    TypeCheck(Sym^.ArgTypes[I], ParseExpression, tcAssign);
end;

(**
 * Parses the list of actual arguments for a procedure or function call.
 *)
procedure ParseArguments(Sym: PSymbol);
var
  I, J: Integer;
begin
  I := 0;
  J := Sym^.Value;

  if J <> 0 then
  begin
    Expect(toLParen);
    NextToken;

    ParseArgument(Sym, I);
    I := I + 1;

    while I < Sym^.Value do
    begin
      Expect(toComma);
      NextToken;
      ParseArgument(Sym, I);
      I := I + 1;
    end;

    Expect(toRParen);
    NextToken;
  end
  else if Scanner.Token = toLParen then Error('Arguments not allowed here')
end;

(**
 * Parses a reference to a variable or pointer dereference for use as a var
 * parameter. Accepts either a plain variable (possibly with field/index/deref
 * access) or any pointer expression followed by at least one ^, so that e.g.
 * FillChar(GetDisplayFile^, ...) and FillChar(BytePtr(16384)^, ...) work.
 *)
function ParseVariableRef: PSymbol;
var
  Sym: PSymbol;
  T: PSymbol;
begin
  Expect(toIdent);
  Sym := LookupGlobalOrFail(Scanner.StrValue);
  if Sym^.Kind = scVar then
  begin
    NextToken;
    ParseVariableRef := ParseVariableAccess(Sym);
  end
  else
  begin
    T := ParseExpression;
    if T^.Kind <> scPointerType then
      Error('Variable or pointer dereference expected');
    Expect(toCaret);
    NextToken;
    if T = dtPointer then T := dtUnknown else T := T^.DataType;
    ParseVariableRef := ParseVariableChain(T);
  end;
end;

(**
 * Parses read access to a "magic" built-in variable. Currently only used for
 * Mem[] and Port[].
 *)
function ParseBuiltInVarRead(Sym: PSymbol): PSymbol;
begin
  if (Sym = MemArray) or (Sym = PortArray) then
  begin
    ParseToken(toLBrack);
    TypeCheck(dtInteger, ParseExpression, tcAssign);
    ParseToken(toRBrack);

    if Sym = MemArray then
    begin
      EmitI('pop hl');
      EmitI('ld e,(hl)')
    end
    else
    begin
      EmitI('pop bc');
      EmitI('in e,(c)');
    end;

    EmitI('ld d,0');
    EmitI('push de');
  end
  else Error('Invalid magic var: ' + Sym^.Name);

  ParseBuiltInVarRead := dtByte;
end;

(**
 * Parses write access to a "magic" built-in variable. Currently only used for
 * Mem[] and Port[].
 *)
procedure ParseBuiltInVarWrite(Sym: PSymbol);
begin
  if (Sym = MemArray) or (Sym = PortArray) then
  begin
    ParseToken(toLBrack);
    TypeCheck(dtInteger, ParseExpression, tcAssign);
    ParseToken(toRBrack);
    ParseToken(toBecomes);
    TypeCheck(dtByte, ParseExpression, tcAssign);

    if Sym = MemArray then
    begin
      EmitI('pop de');
      EmitI('pop hl');
      EmitI('ld (hl),e');
    end
    else
    begin
      EmitI('pop hl');
      EmitI('pop bc');
      EmitI('out (c),l');
    end;
  end
  else Error('Invalid magic var: ' + Sym^.Name);
end;

(**
 * Parses a built-in function, which is basically every pre-defined function
 * that does not have a fixed syntax (variable parameters, for instance).
 *
 * TODO Split this into multiple procedures?
 *)
function ParseBuiltInFunction(Func: PSymbol): PSymbol;
var
  T, Sym: PSymbol;
  Old: PCode;
begin
  if Func^.Kind <> scFunc then
    Error('Not a built-in function: ' + Func^.Name);

  if Func = RandomFunc then
  begin
    NextToken;

    if Scanner.Token = toLParen then
      Sym := LookupBuiltInOrFail('RandomInt')
    else
      Sym := LookupBuiltInOrFail('RandomReal');

    ParseArguments(Sym);
    EmitCall(Sym);

    ParseBuiltInFunction := Sym^.DataType;

    Exit;
  end;

  NextToken; Expect(toLParen); NextToken;

  if Func = AbsFunc then
  begin
    Sym := ParseExpression;

    if (Sym = dtInteger) or (Sym = dtByte) then
    begin
      EmitI('pop hl');
      EmitI('call __abs16');
      EmitI('push hl');

      ParseBuiltInFunction := dtInteger;
    end
    else if Sym = dtReal then
    begin
      EmitI('popfp');
      EmitI('res 7,b');
      EmitI('pushfp');

      ParseBuiltInFunction := dtReal;
    end
    else Error('Integer or Real expected');
  end
  else if Func = AddrFunc then
  begin
    Expect(toIdent);
    Sym := LookupGlobalOrFail(Scanner.StrValue);
    NextToken;
    ParseVariableAccess(Sym);
    ParseBuiltInFunction := dtInteger;
  end
  else if Func = PtrFunc then
  begin
    TypeCheck(dtInteger, ParseExpression, tcAssign);
    ParseBuiltInFunction := dtPointer;
  end
  else if Func = SizeFunc then
  begin
    if Release then MuteEmitter;

    Expect(toIdent);
    Sym := LookupGlobalOrFail(Scanner.StrValue);
    NextToken;

    if Sym^.Kind = scVar then
    begin
      Old := Code;
      Sym := ParseVariableAccess(Sym);
      while Code <> Old do RemoveCode;
    end;

    if Release then UnmuteEmitter;

    if Sym^.Kind in [scType, scArrayType, scRecordType, scEnumType, scStringType,
                     scFileType, scSubrangeType] then
      EmitLiteral(Sym^.Value)
    else
      Error('Cannot apply SizeOf to ' + Sym^.Name);

    ParseBuiltInFunction := dtInteger;
  end
  else if Func = OrdFunc then
  begin
    T := ParseExpression;
    if T^.Kind <> scPointerType then CheckScalar(T);
    ParseBuiltInFunction := dtInteger;
  end
  else if Func = OddFunc then
  begin
    CheckScalar(ParseExpression);
    Emit('', 'pop hl', 'Odd');
    EmitI('ld a,l');
    EmitI('and 1');
    EmitI('ld l,a');
    EmitI('ld h,0');
    EmitI('push hl');
    ParseBuiltInFunction := dtBoolean;
  end
  else if Func = EvenFunc then
  begin
    CheckScalar(ParseExpression);
    Emit('', 'pop hl', 'Even');
    EmitI('ld a,l');
    EmitI('and 1');
    EmitI('xor 1');
    EmitI('ld l,a');
    EmitI('ld h,0');
    EmitI('push hl');
    ParseBuiltInFunction := dtBoolean;
  end
  else if Func = PredFunc then
  begin
    ParseBuiltInFunction := CheckScalar(ParseExpression);
    // This should probably go elsewhere.
    EmitI('pop de');
    EmitI('dec de');
    EmitI('push de');
  end
  else if Func = SuccFunc then
  begin
    ParseBuiltInFunction := CheckScalar(ParseExpression);
    // This should probably go elsewhere.
    EmitI('pop de');
    EmitI('inc de');
    EmitI('push de');
  end
  else if (Func = BdosFunc) or (Func = BDosHLFunc) then
  begin
    TypeCheck(dtInteger, ParseExpression, tcAssign);
    if Scanner.Token = toComma then
    begin
      NextToken;
      TypeCheck(dtInteger, ParseExpression, tcAssign);
    end
    else EmitLiteral(0);

    EmitI('pop de');
    EmitI('pop hl');
    //EmitI('push ix');
    EmitI('ld c,l');
    EmitI('call 5');
    //EmitI('pop ix');

    if Func = BdosFunc then
    begin
      EmitI('ld l,a');
      EmitI('ld h,0');
    end;

    EmitI('push hl');

    ParseBuiltInFunction := dtByte;
  end
  else if (Func = HighFunc) or (Func = LowFunc) then
  begin
    Expect(toIdent);
    Sym := LookupGlobalOrFail(Scanner.StrValue);
    NextToken;
    if Sym^.Kind = scVar then
    begin
      Old := Code;
      Sym := ParseVariableAccess(Sym);
      while Code <> Old do RemoveCode;
    end;
    if Sym^.Kind = scArrayType then Sym := Sym^.IndexType;
    if Sym^.Kind = scSetType then Sym := Sym^.DataType;
    if Sym = nil then Error('Eeek!');
    if Func = HighFunc then EmitLiteral(Sym^.High) else EmitLiteral(Sym^.Low);

    if Sym^.Kind = scSubrangeType then Sym := Sym^.DataType;

    ParseBuiltInFunction := Sym;
  end
  else if Func = ConcatFunc then
  begin
    TypeCheck(dtString, ParseExpression, tcExact);

    while Scanner.Token = toComma do
    begin
      NextToken;
      TypeCheck(dtString, ParseExpression, tcExact);
      EmitI('call __stradd');
      EmitClear(256);
    end;

    ParseBuiltInFunction := dtString;
  end
  else if (Func = FilePosFunc) or (Func = FileSizeFunc) or (Func = EolFunc) or (Func = EofFunc) or (Func = SeekEofFunc) or (Func = SeekEolnFunc) then
  begin
    EmitLiteral(0);

    T := ParseVariableRef;
    if T^.Kind <> scFileType then Error('File type expected');

    if (T = dtFile) or (T^.DataType = dtFile) then
      Sym := LookupBuiltInOrFail('Block' + Func^.Name)
    else if T = dtText then
      Sym := LookupBuiltInOrFail('Text' + Func^.Name)
    else
      Sym := LookupBuiltInOrFail('File' + Func^.Name);

    EmitCall(Sym);
    ParseBuiltInFunction := Sym^.DataType;
  end
  else
    Error('Cannot handle: ' + Func^.Name);

    Expect(toRParen); NextToken;
end;

(**
 * Parses a format specifier (used in Write, WriteLn and Str statements)
 * and puts the results on the stack.
 *)
function ParseFormat: Integer;
begin
  if Scanner.Token = toColon then
  begin
    NextToken;
    TypeCheck(dtInteger, ParseExpression, tcExpr);
    if Scanner.Token = toColon then
    begin
      NextToken;
      TypeCheck(dtInteger, ParseExpression, tcExpr);
      ParseFormat := 2;
    end
    else ParseFormat := 1;
  end
  else ParseFormat := 0;
end;

(**
 * Emits a console read for the given data type.
 *)
procedure EmitReadConsole(T: PSymbol);
begin
  if T = dtInteger then
    EmitI('call __getn')
  else if T = dtChar then
    EmitI('call __getc')
  else if T = dtReal then
    EmitI('call __getr')
  else if T^.Kind = scEnumType then
  begin
    EmitI('ld de,' + T^.Tag);
    EmitI('call __gete');
  end
  else if T^.Kind = scStringType then
  begin
    EmitI('ld a,' + IntToStr(T^.Value - 1));
    EmitI('call __gets');
  end
  else Error('Unreadable type');
end;

(**
 * Parses a built-in procedure, which is basically every pre-defined procedure
 * that does not have a fixed syntax (variable parameters, for instance).
 *
 * TODO Split this into multiple procedures?
 *)
procedure ParseBuiltInProcedure(Proc: PSymbol; BreakTarget, ContTarget: String);
var
  Sym, T, TT, V, U: PSymbol;
  F, Size: Integer;
begin
  if Proc^.Kind <> scProc then
    Error('Not a built-in procedure: ' + Proc^.Name);

  if Proc = AssertProc then
  begin
    if Release then MuteEmitter;

    NextToken; Expect(toLParen); NextToken;

    TypeCheck(dtBoolean, ParseExpression, tcExact);

    Emit('', 'pop bc', '');
    Emit('', 'ld hl, ' + AddString(Source^.Name), '');
    Emit('', 'ld de, ' + IntToStr(Source^.Line), '');
    Emit('', 'call __assert', '');

    Expect(toRParen); NextToken;

    if Release then UnmuteEmitter;
  end
  else if Proc = DebugProc then
  begin
    if Release then MuteEmitter;

    NextToken;

    if Scanner.Token = toLParen then
    begin
      NextToken;

      TypeCheck(dtBoolean, ParseExpression, tcExact);

      if Binary = btZXN then
      begin
        EmitI('pop af');
        EmitI('jr nc,$+4');
        EmitI('db $fd, $00');
      end
      else if Binary = btAgon then
      begin
        EmitI('pop af');
        EmitI('jr nc,$+4');
        EmitI('out ($10),a');
      end
      else if Binary in [btZX, btZX128] then
      begin
        EmitI('pop hl');
        EmitI('.setbp "z80:hl!=0"');
      end
      else if Binary in [btMSX1, btMSX2] then
      begin
        (* openMSX watches port $2D and checks the condition in L. *)
        EmitI('pop hl');
        EmitI('out ($2d),a');
      end;

      Expect(toRParen); NextToken;
    end
    else
    begin
      if Binary = btZXN then
        EmitI('db $fd, $00')
      else if Binary = btAgon then
        EmitI('out ($10),a')
      else if Binary in [btZX, btZX128] then
      begin
        EmitI('.setbp');
      end
      else if Binary in [btMSX1, btMSX2] then
        EmitI('out ($2f),a');  (* openMSX watches port $2F. *)
    end;

    if Release then UnmuteEmitter;
  end
  else if Proc = BreakProc then
  begin
    if BreakTarget = '' then Error('Not in loop');
    Emit('', 'jp ' + BreakTarget, 'Break');
    NextToken;
  end
  else if Proc = ContProc then
  begin
    if ContTarget = '' then Error('Not in loop');
    Emit('', 'jp ' + ContTarget, 'Continue');
    NextToken;
  end
  else if Proc = ExitProc then
  begin
    NextToken;
    if Scanner.Token = toLParen then
    begin
      (* Find the result variable (tagged 'RESULT') in the symbol table *)
      Sym := SymbolTable;
      while (Sym <> nil) and ((Sym^.Kind <> scVar) or (Sym^.Tag <> 'RESULT')) do
        Sym := Sym^.Prev;
      if Sym = nil then Error('Exit with value only allowed in functions');

      NextToken;
      EmitAddress(Sym);
      T := TypeCheck(Sym^.DataType, ParseExpression, tcAssign);
      EmitStore(T);
      Expect(toRParen);
      NextToken;
    end;
    Emit('', 'jp ' + ExitTarget, 'Exit');
  end
  else if Proc = HaltProc then
    begin
    NextToken;
    if Scanner.Token = toLParen then
    begin
      NextToken;
      TypeCheck(dtByte, ParseExpression, tcExpr);
      EmitI('pop hl');
      EmitI('ld (__exitcode),hl');
      (* TODO Currently ignored. CP/M 2.2 does not support this. *)
      Expect(toRParen);
      NextToken;
    end
    else
    begin
      EmitI('ld hl,0');
      EmitI('ld (__exitcode),hl');
    end;

    EmitI('jp __done')
  end
  else if (Proc = IncludeProc) or (Proc = ExcludeProc) then
  begin
    NextToken;
    Expect(toLParen);
    NextToken;

    V := ParseVariableRef;

    if V^.Kind <> scSetType then Error('Set variable expected');

    Expect(toComma);
    NextToken;

    CheckElement(V^.DataType, CheckScalar(ParseExpression));

    Expect(toRParen);
    NextToken;

    EmitI('pop de');
    EmitI('pop hl');

    if Proc = IncludeProc then
      EmitI('call __setinclude')
    else
      EmitI('call __setexclude');
  end
  else if Proc = InsertProc then
  begin
    NextToken;
    Expect(toLParen);
    NextToken;

    (* TypeCheck also accepts (and promotes) single characters. *)
    TypeCheck(dtString, ParseExpression, tcAssign);

    Expect(toComma);
    NextToken;

    V := ParseVariableRef;
    if V^.Kind <> scStringType then Error('String variable expected');

    Expect(toComma);
    NextToken;

    TypeCheck(dtInteger, ParseExpression, tcAssign);

    Expect(toRParen);
    NextToken;

    (* Pass capacity in the variable that ultimately needs to carry it. *)
    Emit('', 'ld b,' + IntToStr(V^.Value - 1), 'Capacity');
    EmitI('call __insert');
    EmitClear(260);                 (* 256 source + 2 dest + 2 start *)
  end
  else if Proc = DeleteProc then
  begin
    NextToken;
    Expect(toLParen);
    NextToken;

    V := ParseVariableRef;
    if V^.Kind <> scStringType then Error('String variable expected');

    Expect(toComma);
    NextToken;

    TypeCheck(dtInteger, ParseExpression, tcAssign);

    Expect(toComma);
    NextToken;

    TypeCheck(dtInteger, ParseExpression, tcAssign);

    Expect(toRParen);
    NextToken;

    EmitI('call __delete');          (* Cleans up its own arguments *)
  end
  else if (Proc = ReadProc) or (Proc = ReadLnProc) then
  begin
    NextToken;

    if Scanner.Token = toLParen then
    begin
      NextToken;
      T := ParseVariableRef;

      if T = dtText then
      begin
        EmitI('pop hl');
        EmitI('ld (__cur_file),hl');

        while Scanner.Token = toComma do
        begin
          NextToken;

          EmitI('ld hl,(__cur_file)');
          EmitI('push hl');

          T := ParseVariableRef;

          if T^.Kind = scStringType then
          begin
            EmitLiteral(T^.Value - 1);  (* Declared capacity of S *)
            EmitCall(LookupBuiltInOrFail('TextReadStr'));
          end
          else if T = dtChar then
            EmitCall(LookupBuiltInOrFail('TextReadChar'))
          else if T = dtInteger then
            EmitCall(LookupBuiltInOrFail('TextReadInt'))
          else if T = dtReal then
            EmitCall(LookupBuiltInOrFail('TextReadFloat'))
          else if T^.Kind = scEnumType then
          begin
            EmitI('ld hl,' + T^.Tag);
            EmitI('push hl');
            EmitCall(LookupBuiltInOrFail('TextReadEnum'));
          end
          else
            Error('Unreadable type');

          (* A malformed number is reported through LastError like any other
             I/O error, so it needs the same {$i+} check every other file
             operation gets. This also picks up genuine read errors, which
             used to sit in LastError unnoticed until the next operation. *)
          if IOMode then EmitCall(LookupBuiltInOrFail('BDosThrow'));
        end;

        if (Proc = ReadLnProc) and (T^.Kind <> scStringType) then
        begin
          EmitI('ld hl,(__cur_file)');
          EmitI('push hl');
          EmitCall(LookupBuiltInOrFail('TextSkipToEoln'));
        end;
      end
      else if T^.Kind = scFileType then
      begin
        EmitI('pop hl');
        EmitI('ld (__cur_file),hl');

        while Scanner.Token = toComma do
        begin
          NextToken;

          EmitI('ld hl,(__cur_file)');
          EmitI('push hl');

          TT := ParseVariableRef;
          if TT <> T^.DataType then Error('Type mismatch');

          EmitCall(LookupBuiltInOrFail('FileRead'));
        end;
      end
      else
      begin
        EmitI('call __getline');

        EmitI('pop hl');
        EmitReadConsole(T);
        if IOMode then EmitCall(LookupBuiltInOrFail('BDosThrow'));
        while Scanner.Token = toComma do
        begin
          NextToken;
          T := ParseVariableRef;
          EmitI('pop hl');
          EmitReadConsole(T);
          if IOMode then EmitCall(LookupBuiltInOrFail('BDosThrow'));
        end;
      end;

      Expect(toRParen);
      NextToken;
    end
    else EmitI('call __getline');
  end
  else if (Proc = WriteProc) or (Proc = WriteLnProc) then
  begin
    NextToken;

    if Scanner.Token = toLParen then
    begin
      NextToken;

      T := ParseExpression;

      if T = dtText then
      begin
        EmitI('pop hl');

        EmitI('ld (__cur_file),hl');
        EmitSpace(256);
        EmitI('ld hl,0');
        EmitI('add hl,sp');
        EmitI('ld (__text_buf), hl');

        while Scanner.Token = toComma do
        begin
          NextToken;

          T := ParseExpression;
          F := ParseFormat;

          EmitI('ld hl,(__text_buf)');
          EmitI('push hl');

          V := dtString;

          case F of
            0: EmitStr(T, V);
            1: EmitStr1(T, V); (* Broken? *)
            2: EmitStr2(T, V); (* Broken? *)
          end;

          EmitI('ld hl,(__cur_file)');
          EmitI('push hl');
          EmitI('ld hl,(__text_buf)');
          EmitI('call __loadstr');
          EmitCall(LookupBuiltInOrFail('TextWriteStr'));
        end;

        EmitClear(256);

        if Proc = WriteLnProc then
        begin
          EmitI('ld hl,(__cur_file)');
          EmitI('push hl');
          EmitCall(LookupBuiltInOrFail('TextWriteEoln'));
        end;
      end
      else if T^.Kind = scFileType then
      begin
        EmitI('pop hl');
        EmitI('ld (__cur_file),hl');

        while Scanner.Token = toComma do
        begin
          NextToken;

          EmitI('ld hl,(__cur_file)');
          EmitI('push hl');

          TT := ParseVariableRef;
          if TT <> T^.DataType then Error('Type mismatch');

          EmitCall(LookupBuiltInOrFail('FileWrite'));
        end;

        if IOMode then EmitCall(LookupBuiltInOrFail('BDosThrow'));
      end
      else
      begin
        case ParseFormat of
          0: EmitWrite(T);
          1: EmitWrite1(T);
          2: EmitWrite2(T);
        end;

        while Scanner.Token = toComma do
        begin
          NextToken;
          T := ParseExpression;
          case ParseFormat of
            0: EmitWrite(T);
            1: EmitWrite1(T);
            2: EmitWrite2(T);
          end;
        end;

        if Proc = WriteLnProc then EmitI('call __newline');
      end;

      Expect(toRParen);
      NextToken;
    end
    else if Proc = WriteLnProc then EmitI('call __newline');
  end
  else if Proc = IncProc then
  begin
    NextToken;
    Expect(toLParen);
    NextToken;
    V := ParseVariableRef;
    if (V^.Kind = scPointerType) or (IsOrdinal(V) and (V^.Value = 2)) then
    begin
      if (V^.Kind = scPointerType) and (V <> dtPointer) then
        Size := V^.DataType^.Value
      else
        Size := 1;

      if Scanner.Token = toComma then
      begin
        NextToken;
        TypeCheck(dtInteger, ParseExpression, tcExpr);
        if Size <> 1 then
        begin
          EmitI('ld hl,' + IntToStr(Size));
          EmitI('pop de');
          EmitI('call __mul16');
          EmitI('ld bc,hl');
        end
        else EmitI('pop bc');
        EmitI('pop hl');
        EmitI('call __inc16by');
      end
      else
      begin
        if Size <> 1 then
        begin
          EmitI('ld bc,' + IntToStr(Size));
          EmitI('pop hl');
          EmitI('call __inc16by');
        end
        else EmitInc(dtInteger);
      end;
    end
    else if IsOrdinal(V) then
    begin
      if Scanner.Token = toComma then
      begin
        NextToken;
        TypeCheck(dtInteger, ParseExpression, tcExpr);
        EmitI('pop bc');
        EmitI('pop hl');
        EmitI('ld a,(hl)');
        EmitI('add a,c');
        EmitI('ld (hl),a');
      end
      else EmitInc(V);
    end
    else Error('Ordinal or pointer type expected');

    Expect(toRParen);
    NextToken;
  end
  else if Proc = DecProc then
  begin
    NextToken;
    Expect(toLParen);
    NextToken;
    V := ParseVariableRef;
    if (V^.Kind = scPointerType) or (IsOrdinal(V) and (V^.Value = 2)) then
    begin
      if (V^.Kind = scPointerType) and (V <> dtPointer) then
        Size := V^.DataType^.Value
      else
        Size := 1;

      if Scanner.Token = toComma then
      begin
        NextToken;
        TypeCheck(dtInteger, ParseExpression, tcExpr);
        if Size <> 1 then
        begin
          EmitI('ld hl,' + IntToStr(Size));
          EmitI('pop de');
          EmitI('call __mul16');
          EmitI('ld bc,hl');
        end
        else EmitI('pop bc');
        EmitI('pop hl');
        EmitI('call __dec16by');
      end
      else
      begin
        if Size <> 1 then
        begin
          EmitI('ld bc,' + IntToStr(Size));
          EmitI('pop hl');
          EmitI('call __dec16by');
        end
        else EmitDec(dtInteger);
      end;
    end
    else if IsOrdinal(V) then
    begin
      if Scanner.Token = toComma then
      begin
        NextToken;
        TypeCheck(dtInteger, ParseExpression, tcExpr);
        EmitI('pop bc');
        EmitI('pop hl');
        EmitI('ld a,(hl)');
        EmitI('sub a,c');
        EmitI('ld (hl),a');
      end
      else EmitDec(V);
    end
    else Error('Ordinal or pointer type expected');

    Expect(toRParen);
    NextToken;
  end
  else if Proc = StrProc then
  begin
    NextToken;
    Expect(toLParen);
    NextToken;

    T := ParseExpression;
    F := ParseFormat;

    Expect(toComma);
    NextToken;

    V := ParseVariableRef;

    case F of
      0: EmitStr(T, V);
      1: EmitStr1(T, V);
      2: EmitStr2(T, V);
    end;

    Expect(toRParen);
    NextToken;
  end
  else if Proc = ValProc then
  begin
    NextToken;
    Expect(toLParen);
    NextToken;

    T := ParseExpression;
    if T^.Kind <> scStringType then Error('String expected');

    Expect(toComma);
    NextToken;

    T := ParseVariableRef;
    if (T <> dtInteger) and (T <> dtReal) and (T^.Kind <> scEnumType) then Error('Numeric variable expected');

    if Scanner.Token = toComma then
    begin
      NextToken;

      U := ParseVariableRef;
      if U <> dtInteger then Error('Integer variable expected');
    end
    else
    begin
      EmitI('ld hl,__val_dummy');
      EmitI('push hl');
      U := nil;
    end;

    if T = dtInteger then
      EmitI('call __val_int')
    else if T^.Kind = scEnumType then
    begin
      EmitI('ld de,' + T^.Tag);
      EmitI('call __val_enum');
    end
    else
      EmitI('call __val_float');

    if U = nil then
      EmitI('jp c,__val_error');

    Expect(toRParen);
    NextToken;
  end
  else if Proc = NewProc then
  begin
    NextToken; Expect(toLParen); NextToken;

    Expect(toIdent);
    Sym := LookupGlobalOrFail(Scanner.StrValue);
    NextToken;
    T := ParseVariableAccess(Sym);

    // EmitI('pop hl');
    // EmitI('ld e,(hl)');
    // EmitI('inc hl');
    // EmitI('ld d,(hl)');
    // EmitI('push de');

    EmitLiteral(T^.DataType^.Value);
    EmitCall(LookupBuiltInOrFail('GetMem'));

    Expect(toRParen); NextToken;
  end
  else if Proc = DisposeProc then
  begin
    NextToken; Expect(toLParen); NextToken;

    T := ParseExpression;
    if T^.Kind <> scPointerType then Error('Pointer type needed');
    (*
    Expect(toIdent);
    Sym := LookupGlobal(Scanner.StrValue);
    if Sym = nil then Error('Identifier "' + Scanner.StrValue + '" not found.');
    NextToken;
    T := ParseVariableAccess(Sym);
    *)
    // EmitI('pop hl');
    // EmitI('ld e,(hl)');
    // EmitI('inc hl');
    // EmitI('ld d,(hl)');
    // EmitI('push de');

    EmitLiteral(T^.DataType^.Value);
    EmitCall(LookupBuiltInOrFail('FreeMem'));

    Expect(toRParen); NextToken;
  end
  else if Proc = FillProc then
  begin
    NextToken;
    Expect(toLParen);
    NextToken;

    T := ParseVariableRef;

    Expect(toComma);
    NextToken;

    T := ParseExpression;
    if OrdinalBase(T) <> dtInteger then Error('Integer expr expected');

    Expect(toComma);
    NextToken;

    CheckScalar(ParseExpression);

    Expect(toRParen);
    NextToken;

    EmitI('pop bc');
    EmitI('pop de');
    EmitI('pop hl');
    EmitI('call __fillchar');
  end
  else if Proc = AssignProc then
  begin
    NextToken;
    Expect(toLParen);
    NextToken;
    T := ParseVariableRef;
    if T^.Kind <> scFileType then Error('File type expected');
    Expect(toComma);
    NextToken;
    U := ParseExpression;
    if U^.Kind <> scStringType then Error('String expected');
    Expect(toRParen);
    NextToken;

    if (T = dtFile) or (T^.DataType = dtFile) then
      EmitCall(LookupBuiltInOrFail('BlockAssign'))
    else if T = dtText then
      EmitCall(LookupBuiltInOrFail('TextAssign'))
    else
    begin
      EmitLiteral(T^.DataType^.Value);
      EmitCall(LookupBuiltInOrFail('FileAssign'));
    end;
  end
  else if  (Proc = EraseProc) or  (Proc = RenameProc) or (Proc = ResetProc) or (Proc = RewriteProc) or (Proc = AppendProc) or (Proc = CloseProc) or (Proc = FlushProc) then
  begin
    NextToken;
    Expect(toLParen);
    NextToken;
    T := ParseVariableRef;
    if T^.Kind <> scFileType then Error('File type expected');

    { Rename takes a second parameter (new filename) }
    if Proc = RenameProc then
    begin
      Expect(toComma);
      NextToken;
      U := ParseExpression;
      if U^.Kind <> scStringType then Error('String expected');
    end;

    Expect(toRParen);
    NextToken;

    if (T = dtFile) or (T^.DataType = dtFile) or (Proc = EraseProc) or (Proc = RenameProc) then
      Sym := LookupBuiltInOrFail('Block' + Proc^.Name)
    else if T = dtText then
      Sym := LookupBuiltInOrFail('Text' + Proc^.Name)
    else
      Sym := LookupBuiltInOrFail('File' + Proc^.Name);

    EmitCall(Sym);

    if IOMode then EmitCall(LookupBuiltInOrFail('BDosThrow'));
  end
  else if Proc = SeekProc then
  begin
    NextToken;
    Expect(toLParen);
    NextToken;
    T := ParseVariableRef;
    if T^.Kind <> scFileType then Error('File type expected');

    Expect(toComma);
    NextToken;

    if OrdinalBase(ParseExpression) <> dtInteger then Error('Integer expected');

    Expect(toRParen);
    NextToken;

    if (T = dtFile) or (T^.DataType = dtFile) then
      EmitCall(LookupBuiltInOrFail('BlockSeek'))
    else if T <> dtText then
      EmitCall(LookupBuiltInOrFail('FileSeek'))
    else
      Error('Not allowed.');

    if IOMode then EmitCall(LookupBuiltInOrFail('BDosThrow'));
  end
  else if (Proc = BlockReadProc) or (Proc = BlockWriteProc) then
  begin
    NextToken;

    Expect(toLParen);
    NextToken;

    T := ParseVariableRef;
    if T^.Kind <> scFileType then Error('File type expected');

    Expect(toComma);
    NextToken;

    ParseVariableRef; (* Src or dest *)

    Expect(toComma);
    NextToken;

    TypeCheck(dtInteger, ParseExpression, tcExpr);

    if Scanner.Token = toComma then
    begin
      NextToken;
      ParseVariableRef; (* Actual bytes, check for integer!? *)
    end
    else EmitLiteral(0);

    Expect(toRParen);
    NextToken;

    EmitCall(LookupBuiltInOrFail('Block' + Proc^.Name));
    if IOMode then EmitCall(LookupBuiltInOrFail('BDosThrow'));

    // By Name umlenken auf Implementierung.
  end
  else
    Error('Cannot handle: ' + Proc^.Name);
end;

(**
 * Parses a scalar constant, storing the Value, and returns its type. Performs
 * various checks and throws errors accordingly.
 *)
function ParseScalar(var Value: Integer): PSymbol;
var
  AType, CoSym: PSymbol;
  Neg: Boolean;
begin
  if Scanner.Token = toSub then
  begin
    Neg := True;
    NextToken;
  end
  else Neg := False;

  if Scanner.Token = toNumber then
  begin
    AType := dtInteger;
    Value := Scanner.NumValue;
  end
  else if (Scanner.Token = toString) and not Neg then
  begin
    if Length(Scanner.StrValue) <> 1 then Error('Invalid type');

    AType := dtChar;
    Value := Ord(Scanner.StrValue[1]);
  end
  else if (Scanner.Token = toCaret) and not Neg then
  begin
    AType := dtChar;
    Value := GetCtrlChar;
  end
  else if Scanner.Token = toIdent then
  begin
    CoSym := LookupGlobalOrFail(Scanner.StrValue);
    AType := CoSym^.DataType;
    Value := CoSym^.Value;

    if (CoSym^.Kind <> scConst) then
      Error('Not a constant');
    CheckScalar(AType);
  end
  else Error('Invalid type');

  if Neg then
  begin
    if AType <> dtInteger then Error('Integer expected');
    Value := -Value;
  end;

  NextToken;

  ParseScalar := AType;
end;

(**
 * Parses a scalar range, storing the First and Last values, and returns its
 * type. Performs various checks and throws errors accordingly. The range may
 * be "degenerate" (i.e. just one value, not dots), in which case First and
 * Last are equal.
 *)
function ParseScalarRange(var First, Last: Integer): PSymbol;
var
  AType: PSymbol;
begin
  AType := ParseScalar(First);

  if Scanner.Token = toRange then
  begin
    NextToken;
    if ParseScalar(Last) <> AType then Error('Incompatible types');
  end
  else Last := First;

  ParseScalarRange := AType;
end;

(**
 * Parses a set constant and generates a 32 byte block containing the proper
 * bits.
 *
 * TODO Can we keep set constants in a table similar to strings, ensure
 * uniqueness and write them later in one go?
 *)
function ParseSetConstant: PSymbol;
var
  I, First, Last: Integer;
  Sym, AType, BType: PSymbol;
  S: string;
  Bits: array[0..31] of Byte;
begin
  for I := 0 to 31 do Bits[I] := 0;

  AType := nil;
  while Scanner.Token <> toRBrack do
  begin
    BType := CheckElement(AType, ParseScalarRange(First, Last));
    if (First < 0) or (First > 255) or (Last < 0) or (Last > 255) then
      Error('Value out of range');
    if (Last < First) then
      Error('Invalid range');

    AType := BType;

    for I := First to Last do
    begin
      Bits[I shr 3] := Bits[I shr 3] or (1 shl (I and 7));
    end;
    if Scanner.Token = toComma then NextToken;
  end;

  S := '$' + IntToHex(Bits[0], 2);
  for I := 1 to 31 do S := S + ',$' + IntToHex(Bits[I], 2);
  EmitI('db ' + S);

  Sym := CreateSymbol(scSetType, '');
  Sym^.Value := 32;
  Sym^.DataType := AType;

  ParseSetConstant := Sym;
end;

(**
 * Parses a set expression and generates a 32 byte block containing the proper
 * bits on the stack.
 *
 * TODO Can we detect the constant case and generate the bits at compile-time?
 *)
function ParseSet: PSymbol;
var
  Sym, AType, BType: PSymbol;
begin
  EmitI('call __set_empty');
  EmitI('ex de,hl');
  EmitI('add hl,sp');
  EmitI('push hl');

  AType := nil;
  while Scanner.Token <> toRBrack do
  begin
    BType := CheckElement(AType, CheckScalar(ParseExpression));
    //if (First < 0) or (First > 255) or (Last < 0) or (Last > 255) then
    //  Error('Value out of range');
    //if (Last < First) then
    //  Error('Invalid range');

    if Scanner.Token = toRange then
    begin
      NextToken;
      CheckElement(BType, CheckScalar(ParseExpression));

      EmitI('pop bc');
      EmitI('pop de');
      EmitI('pop hl');
      EmitI('push hl');
      EmitI('call __setinclude_range');
    end
    else
    begin
      EmitI('pop de');
      EmitI('pop hl');
      EmitI('push hl');
      EmitI('call __setinclude');
    end;

    AType := BType;

    if Scanner.Token = toComma then NextToken;
  end;

  EmitI('pop hl');

  Sym := CreateSymbol(scSetType, '');
  Sym^.Value := 32;
  Sym^.DataType := AType;

  ParseSet := Sym;
end;

(**
 * Parses a factor, which is the smallest building block of an expression. A
 * factor can be a constant, a variable, a function call or a literal number,
 * string, set or pointer. We also handle unary operators on this level.
 *)
function ParseFactor: PSymbol;
var
  Sym: PSymbol; T: PSymbol;
  Op: TToken;
  Tag, S: String;
begin
  if Scanner.Token = toIdent then
  begin
    Sym := LookupGlobalOrFail(Scanner.StrValue);

    (* This is a dirty hack, but ok for now. *)
    if (Sym^.Kind = scVar) and (Sym^.Tag = 'RESULT') then
      Sym := Sym^.Prev^.Prev;

    if (Sym^.Kind = scVar) and (sfMagic in Sym^.Flags) then
    begin
      NextToken;
      T := ParseBuiltInVarRead(Sym);
    end
    else if Sym^.Kind = scVar then
    begin
      NextToken;
      T := ParseVariableAccess(Sym);

      // if not (T^.Kind in [scType, scEnumType]) then Error('" ' + Sym^.Name + '" is not a simple type.');
      (* File types are never communicated by value, only by reference. *)
      if (T^.Kind <> scFileType) and (T <> dtText) then EmitLoad(T);
    end
    else if Sym^.Kind = scConst then
    begin
      T := Sym^.DataType;
      if T = dtReal then
      begin
        EmitI('constfp ' + Sym^.Tag);
        EmitI('pushfp');
      end
      else
      begin
        if Sym^.Tag <> '' then
        begin
          EmitI('ld hl,' + Sym^.Tag);
          EmitI('call __loadstr');
        end
        else
          EmitLiteral(Sym^.Value);
      end;
      NextToken;
    end
    else if (Sym^.Kind = scFunc) and (sfMagic in Sym^.Flags) then
    begin
      T := ParseBuiltInFunction(Sym);
    end
    else if Sym^.Kind = scFunc then
    begin
      T := Sym^.DataType; (* Type = Type(func) *)
      if not (sfRegister in Sym^.Flags) then
      begin
        (* For string return types, __loadstr/string ops expect 256 bytes on the
           stack (same convention as for string value parameters).  Reserve the
           full 256 bytes so that the result slot has the right size. *)
        if T^.Kind = scStringType then EmitSpace(256)
        else if T^.Value = 1 then EmitLiteral(0)
        else EmitSpace(T^.Value); (* Result *)
      end;
      NextToken;
      ParseArguments(Sym);
      EmitCall(Sym);
    end
    else if Sym^.Kind in [scType,scEnumType] then
    begin
      NextToken;
      Expect(toLParen);
      NextToken;
      CheckScalar(ParseExpression);
      Expect(toRParen);
      NextToken;

      T := Sym;
    end
    else
    begin
      Error('"' + Scanner.StrValue + '" cannot be used in expressions.');
    end;
  end
  else if Scanner.Token in [toString, toCaret] then
  begin
    S := ParseStringLiteral;
    if Length(S) = 1 then
    begin
      T := dtChar;
      EmitLiteral(Ord(S[1]));
    end
    else
    begin
      T := dtString;
      Tag := AddString(S);
      EmitI('ld hl,' + Tag);
      EmitI('push hl');
      EmitLoad(T);
    end;
  end
  else if Scanner.Token = toFloat then
  begin
    T := dtReal;
    //Tag := AddString(Scanner.StrValue + ' ');
    EmitI('constfp ' + EncodeReal(Scanner.StrValue));
    EmitI('pushfp');
    NextToken;
  end
  else if Scanner.Token = toNumber then
  begin
    T := dtInteger;
    EmitLiteral(Scanner.NumValue);
    NextToken;
  end
  else if Scanner.Token = toNil then
  begin
    T := dtPointer;
    EmitLiteral(0);
    NextToken;
  end
  (* true false + String constants *)
  else if Scanner.Token = toLParen then
  begin
    NextToken; T := ParseExpression; Expect(toRParen); NextToken;
  end
  else if Scanner.Token = toLBrack then
  begin
    NextToken;

    T := ParseSet;

    Expect(toRBrack);
    NextToken;
  end
  else if Scanner.Token in [toAdd, toSub, toNot] then
  begin
    Op := Scanner.Token;
    NextToken;
    T := ParseFactor;

    (* Like the binary operators, compute anything integral in 16 bit. Turbo
       Pascal 3 does the same: not B for a Byte B = 1 yields -2, not 254. *)
    if T^.Kind = scSubrangeType then T := T^.DataType;
    if T = dtByte then T := dtInteger;

    if T = dtChar then Error('not only applicable to Integer, Byte, Real or Boolean');
    case Op of
      toAdd: begin (* Nop *) end;
      toSub: EmitNeg(T);
      toNot: EmitUnOp(toNot, T);
    end;
  end
  else Error('Factor expected');

  ParseFactor := T;
end;

(**
 * Parses a term, which can be a factor or any number of factors connected by
 * multiplicative, dividing or bitshifting operators.
 *)
function ParseTerm: PSymbol;
var
  Op: TToken;
  T: PSymbol;
begin
  T := ParseFactor;

  if T^.Kind = scSubrangeType then T := T^.DataType;

  if (T = dtInteger) or (T = dtByte) then
    while Scanner.Token in [toMul, toDiv, toDivKW, toMod, toAnd, toShl, toShr] do
    begin
      Op := Scanner.Token;
      NextToken;
      if Op = toDiv then T := TypeCheck(dtReal, T, tcExpr);
      T := TypeCheck(T, ParseFactor, tcExpr);
      if T = dtReal then EmitFloatOp(Op) else EmitBinOp(Op, T);
    end
  else if T = dtBoolean then
    while Scanner.Token = toAnd do
    begin
      Op := Scanner.Token;
      NextToken;
      T := TypeCheck(T, ParseFactor, tcExact);
      EmitBinOp(Op, T);
    end
  else if T = dtReal then
    while Scanner.Token in [toMul, toDiv, toMod] do
    begin
      Op := Scanner.Token;
      NextToken;
      T := TypeCheck(T, ParseFactor, tcExpr);
      EmitFloatOp(Op);
    end
  else if T^.Kind = scSetType then
    while Scanner.Token in [toMul] do
    begin
      Op := Scanner.Token;
      NextToken;
      T := TypeCheck(T, ParseFactor, tcExpr);
      EmitSetOp(Op);
    end;

  ParseTerm := T;
end;

(**
 * Parses a simple expression, which can be a term or any number of terms
 * connected by additive or subtrative operators.
 *)
function ParseSimpleExpression: PSymbol;
var
  Op: TToken;
  T: PSymbol;
begin
  T := ParseTerm;

  if T^.Kind = scSubrangeType then T := T^.DataType;

  if (T = dtInteger) or (T = dtByte) then
    while Scanner.Token in [toAdd, toSub, toOr, toXor] do
    begin
      Op := Scanner.Token;
      NextToken;
      T := TypeCheck(T, ParseTerm, tcExpr);
      if T = dtReal then EmitFloatOp(Op) else EmitBinOp(Op, T);
    end
  else if T = dtBoolean then
    while Scanner.Token in [toOr, toXor] do
    begin
      Op := Scanner.Token;
      NextToken;
      T := TypeCheck(T, ParseTerm, tcExact);
      EmitBinOp(Op, T);
    end
  else if (T = dtChar) or (T^.Kind = scStringType) then
  begin
    while Scanner.Token = toAdd do
    begin
      T := TypeCheck(dtString, T, tcExact);
      NextToken;
      T := TypeCheck(dtString, ParseTerm, tcExact);
      EmitI('call __stradd');
      EmitClear(256);
    end
  end
  else if T = dtReal then
    while Scanner.Token in [toAdd, toSub] do
    begin
      Op := Scanner.Token;
      NextToken;
      T := TypeCheck(T, ParseTerm, tcExpr);
      EmitFloatOp(Op);
    end
  else if T^.Kind = scSetType then
    while Scanner.Token in [toAdd, toSub] do
    begin
      Op := Scanner.Token;
      NextToken;
      T := TypeCheck(T, ParseTerm, tcExpr);
      EmitSetOp(Op);
    end;


  (* WriteLn('Type of SimpleExpression is ', T); *)

  ParseSimpleExpression := T;
end;

(**
 * Parses an expression, which can be one simple expression or two simple
 * expressions connected by a relational operator.
 *)
function ParseExpression; (* : PSymbol *)
var
  Op: TToken;
  T, U: PSymbol;
begin
  T := ParseSimpleExpression;
  if Scanner.Token = toIn then
  begin
    CheckScalar(T);

    NextToken;
    U := ParseExpression;
    if U^.Kind <> scSetType then Error('Set needed');
    CheckElement(U^.DataType, T);

    EmitSetOp(toIn);

    T := dtBoolean;
  end
  else if (T^.Kind = scSetType) and (Scanner.Token in [toEq, toNeq, toLeq, toGeq]) then
  begin
    Op := Scanner.Token;
    //WriteLn(Op);
    NextToken;

    U := ParseExpression;
    if U^.Kind <> scSetType then Error('Set needed');
    CheckElement(T^.DataType, U^.DataType);

    EmitSetOp(Op);

    T := dtBoolean;
  end
  else if (Scanner.Token >= toEq) and (Scanner.Token <= toGeq) then
  begin
    Op := Scanner.Token;
    NextToken;
    (*
      * ii ib bi bb zz cc
      *)
    T := TypeCheck(T, ParseSimpleExpression, tcExpr);
    if T^.Kind = scStringType then
      EmitStrOp(Op)
    else if T = dtReal then
      EmitFloatOp(Op)
    else
      EmitRelOp(Op);
    T := dtBoolean;                       // We know it will be Boolean.
  end;

  (* WriteLn('Type of Expression is ', T); *)

  ParseExpression := T;
end;

(**
 * Parses an assignment.
 *)
procedure ParseAssignment(Sym: PSymbol);
var
  T: PSymbol;
begin
  if Sym^.Kind <> scVar then Error('"' + Scanner.StrValue + '" not a var.');
  NextToken;

  T := ParseVariableAccess(Sym);

  //if not (T^.Kind in [scType, scEnumType]) then Error('" ' + Sym^.Name + '" is not a simple type.');

  Expect(toBecomes);
  NextToken;

  (* Check against the target type, but store with it, not with whatever the
     check returns: TypeCheck reduces a subrange to its base type, and storing
     with that would write two bytes into a one byte variable. *)
  TypeCheck(T, ParseExpression, tcAssign);

  EmitStore(T);
end;

procedure ParseStatement(ContTarget, BreakTarget: String); forward;

(**
 * Parses a single "with" variable, which must be of a record type. Creates
 * "proxy" variables for all fields contained in the record.
 *
 * TODO Should we simply create a scope instead of this "stunt" using anonymous
 * variables?
 *)
procedure ParseWithVar;
var
  Sym, Field, FieldRef, DataType: PSymbol;
  Address: Integer;
begin
  Expect(toIdent);
  Sym := LookupGlobalOrFail(Scanner.StrValue);
  if Sym^.Kind <> scVar then Error('Variable expected');
  NextToken;

  Offset := Offset - 2;
  Address := Offset;
  DataType := ParseVariableAccess(Sym);

  if DataType^.Kind <> scRecordType then Error('Record type expected');

  Field := DataType^.DataType;
  while Field <> nil do
  begin
    FieldRef := CreateSymbol(scVar, ''); // Create anonymously so duplicate
    FieldRef^.Name := Field^.Name;       // identifiers are not a problem
    FieldRef^.DataType := Field^.DataType;
    FieldRef^.Value := Address;
    FieldRef^.Value2 := Field^.Value;
    Include(FieldRef^.Flags, sfReference);
    FieldRef^.Level := Level;
    // WriteLn('Create ' , Field^.Name, ' at level ', Level, 'in ', Sym^.Name, ' address ', Address, ' Offset ', Field^.Value);
    Field := Field^.Prev;
  end;
end;

(**
 * Parses a "with" statement, "opening" the scopes of a single record variable
 * or a list of such variables and making the contained fields directly
 * accessible as variables.
 *)
procedure ParseWith(ContTarget, BreakTarget: String);
var
  OldSymbols: PSymbol;
  Count, I: Integer;
begin
  OldSymbols := SymbolTable;

  ParseWithVar;
  Count := 1;

  while Scanner.Token = toComma do
  begin
    NextToken;
    ParseWithVar;
    Inc(Count);
  end;

  Expect(toDo);
  NextToken;

  // TODO Check global (not in unit tests), Local, Var, Nested, Comma
  // Optimize simple case 'with R do X := 5;' to avoid double addressing

  // TODO What happens to the stack if we exit a with statement early via
  // Break or Exit?

  ParseStatement(ContTarget, BreakTarget);

  Offset := Offset + 2 * Count;
  for I := 1 to Count do EmitI('pop bc');

  while SymbolTable <> OldSymbols do
    FreeAndNilSymbol(SymbolTable);
end;

(**
 * Parses an inline term, which is, in the easiest case, a number representing
 * a Z80 opcode, but can also refer to identifiers such as constants, variables,
 * procedures or functions (in which case either the value or the address would
 * be inserted into the outgoing assembly code). The special symbol "*" refers
 * to the "current address" and allows PC-relative addressing (useful for
 * relative jumps).
 *)
procedure ParseInlineTerm(var S: String; var W: Boolean);
var
  Sym: PSymbol;
begin
  if Scanner.Token = toNumber then
  begin
    S := S + IntToStr(Scanner.NumValue);
    if Scanner.NumValue > 255 then W := True;
    NextToken;
  end
  else if Scanner.Token = toIdent then
  begin
    Sym := LookupGlobalOrFail(Scanner.StrValue);

    if (Sym^.Kind = scConst) and (Sym^.DataType = dtInteger) then
    begin
      S := S + IntToStr(Sym^.Value);
      if Sym^.Value > 255 then W := True;
    end
    else if (Sym^.Kind = scVar) and (Sym^.Level = 0) then
    begin
      S := S + Sym^.Tag;
      W := True;
    end
    else if (Sym^.Kind = scVar) and (Sym^.Level > 0) then
    begin
      S := S + IntToStr(Sym^.Value);
      W := True;
    end
    else if (Sym^.Kind = scProc) or (Sym^.Kind = scFunc) then
    begin
      S := S + Sym^.Tag;
      W := True;
    end
    else
      Error(S + ' not allowed here');

    NextToken;
  end
  else if Scanner.Token = toMul then
  begin
    S := S + '$';
    W := True;
    NextToken;
  end
  else if (Scanner.Token = toString) and (Length(Scanner.StrValue) = 1) then
  begin
    S := S + IntToStr(Ord(Scanner.StrValue[1]));
    NextToken;
  end
  else Error('Invalid inline code');
end;

(**
 * Parses a single expression inside an inline statement, which is mainly a list
 * of inline terms connected by additive or subtractive operators.
 *)
procedure ParseInlineExpr;
var
  S: String;
  W: Boolean;
  O: TToken;
begin
  S := '';
  W := False;
  O := toNone;

  if Scanner.Token in [toLt, toGt] then
  begin
    O := Scanner.Token;
    NextToken;
  end;

  ParseInlineTerm(S, W);
  while Scanner.Token in [toAdd, toSub] do
  begin
    W := True;
    if Scanner.Token = toAdd then S := S + '+' else S := S + '-';
    NextToken;
    ParseInlineTerm(S, W);
  end;

  if O = toLt then
    EmitI('db lo(' + S + ')')
  else if (O = toGt) or W then
    EmitI('dw ' + S)
  else EmitI('db ' + S);
end;

(**
 * Parses an inline statement including the opening and closing parentheses. It
 * consists of a number of inline expressions separated by "/" characters.
 *)
procedure ParseInline;
begin
  Expect(toLParen);
  NextToken;

  if Scanner.Token <> toRParen then
  begin
    ParseInlineExpr;
    while Scanner.Token = toDiv do
    begin
      NextToken;
      ParseInlineExpr;
    end;
  end;

  Expect(toRParen);
  NextToken;
end;

procedure ParseCaseLabel(T: PSymbol; OfTarget: String);
var
  Low, High: Integer;
begin
  CheckElement(T, ParseScalarRange(Low, High));

  if High = Low then
  begin
    EmitI('ld hl,' + IntToStr(High));
    EmitI('call __int16_eq');
    EmitI('and a');
    EmitI('jp nz,' + OfTarget);
  end
  else
  begin
    EmitI('ld bc,' + IntToStr(Low));
    EmitI('ld hl,' + IntToStr(High));
    EmitI('call __int16_case');
    EmitI('and a');
    EmitI('jp nz,' + OfTarget);
  end;
end;

procedure ParseStatementList(ContTarget, BreakTarget: String); forward;

procedure ParseCaseStatement(ContTarget, BreakTarget: String);
var
  T: PSymbol;
  OfTarget, NextTest, EndTarget: String;
begin
  EndTarget := GetLabel('end');

  NextToken;
  T := CheckScalar(ParseExpression);

  EmitI('pop de');

  Expect(toOf);
  NextToken;

  while Scanner.Token in [toSub, toIdent, toNumber, toString, toCaret] do
  begin
    OfTarget := GetLabel('case');
    NextTest := GetLabel('test');

    ParseCaseLabel(T, OfTarget);
    while Scanner.Token = toComma do
    begin
      NextToken;
      ParseCaseLabel(T, OfTarget);
    end;

    Expect(toColon);
    NextToken;

    EmitI('jp ' + NextTest);

    Emit(OfTarget, '', '');

    ParseStatement(ContTarget, BreakTarget);
    EmitI('jp ' + EndTarget);
    Emit(NextTest, '', '');

    if Scanner.Token <> toSemicolon then Break;
    NextToken;
  end;

  if Scanner.Token = toElse then
  begin
    NextToken;
    ParseStatementList(ContTarget, BreakTarget);
  end;

  Emit(EndTarget, '', '');

  Expect(toEnd);
  NextToken;
end;

(**
 * Parses a statement, which can be an atomic statement like a procedure call,
 * an assignment, a label or a piece of inline assembly, or a compound statement
 * like if/while/repeat/for or a begin..end block.
 *)
procedure ParseStatement; (* (ContTarget, BreakTarget: String) *)
var
  Sym: PSymbol;
  Tag, Tag2, Tag3, Tag4: String;
  Delta: Integer;
  T: PSymbol;
begin
  if CheckBreak then EmitI('call __checkbreak');

  if Scanner.Token = toNumber then
  begin
    Sym := LookupGlobalOrFail(IntToStr(Scanner.NumValue));

    if Sym^.Kind = scLabel then
    begin
      NextToken;
      Expect(toColon);
      NextToken;
      Emit(Sym^.Tag, '', '');
    end;
  end
  else if Scanner.Token = toIdent then
  begin
    Sym := LookupGlobalOrFail(Scanner.StrValue);

    if Sym^.Kind = scLabel then
    begin
      NextToken;
      Expect(toColon);
      NextToken;
      Emit(Sym^.Tag, '', '');
    end;
  end;

  if Scanner.Token = toIdent then
  begin
    Sym := LookupGlobalOrFail(Scanner.StrValue);

    if (Sym^.Kind = scProc) and (sfMagic in Sym^.Flags) then
    begin
      ParseBuiltInProcedure(Sym, BreakTarget, ContTarget);
    end
    else if Sym^.Kind = scProc then
    begin
      NextToken;
      if Scanner.Token = toBecomes then Error('"' + Sym^.Name + '" not a var.');

      ParseArguments(Sym);

      EmitCall(Sym);
    end
    else if (Sym^.Kind = scFunc) and (sfMagic in Sym^.Flags) then
    begin
      T := ParseBuiltInFunction(Sym);
      if T = dtReal then EmitI('popfp')
      else if T^.Kind = scStringType then EmitClear(256)
      else EmitI('pop hl');
    end
    else if Sym^.Kind = scFunc then
    begin
      T := Sym^.DataType;
      if not (sfRegister in Sym^.Flags) then
      begin
        if T^.Kind = scStringType then EmitSpace(256)
        else if T^.Value = 1 then EmitLiteral(0)
        else EmitSpace(T^.Value);
      end;
      NextToken;
      ParseArguments(Sym);
      EmitCall(Sym);
      if not (sfRegister in Sym^.Flags) then
      begin
        if T^.Kind = scStringType then EmitClear(256)
        else if T^.Value = 1 then EmitClear(2)
        else EmitClear(T^.Value);
      end
      else
      begin
        if T = dtReal then EmitI('popfp')
        else EmitI('pop hl');
      end;
    end
    else if (Sym^.Kind = scVar) and (sfMagic in Sym^.Flags) then
    begin
      NextToken;
      ParseBuiltInVarWrite(Sym);
    end
    else
    begin
      ParseAssignment(Sym);
    end;
  end
  else if Scanner.Token = toBegin then
  begin
    NextToken; ParseStatement(ContTarget, BreakTarget);
    while Scanner.Token = toSemicolon do
    begin
      NextToken;
      ParseStatement(ContTarget, BreakTarget);
    end;
    Expect(toEnd); NextToken;
  end
  else if Scanner.Token = toIf then
  begin
    NextToken; TypeCheck(dtBoolean, ParseExpression, tcExact); Expect(toThen); NextToken;

    Tag := GetLabel('false');

    EmitJumpIf(False, Tag);

    ParseStatement(ContTarget, BreakTarget);

    if Scanner.Token = toElse then
    begin
      Tag2 := GetLabel('endif');
      EmitI('jp ' + Tag2);

      Emit(Tag, '', '');

      NextToken;
      ParseStatement(ContTarget, BreakTarget);

      Emit(Tag2, '', '');
    end
    else
    begin
      Emit(Tag, '', '');
    end;

  end
  else if Scanner.Token = toWhile then
  begin
    (* Break would jump to false *)

    Tag := GetLabel('while');
    Tag2 := GetLabel('false');

    Emit(Tag, '', '');

    NextToken; TypeCheck(dtBoolean, ParseExpression, tcExact); Expect(toDo); NextToken;

    EmitJumpIf(False, Tag2);

    ParseStatement(Tag, Tag2);

    EmitI('jp ' + Tag);         (* TODO Move this elsewhere. *)
    Emit(Tag2, '', '');
  end
  else if Scanner.Token = toRepeat then
  begin
    Tag := GetLabel('repeat');
    Tag2 := GetLabel('break');

    (* break would jump to label after until *)

    Emit(Tag, '', '');

    NextToken; ParseStatement(Tag, Tag2);
    while Scanner.Token = toSemicolon do
    begin
      NextToken;
      ParseStatement(Tag, Tag2);
    end;
    Expect(toUntil); NextToken;

    TypeCheck(dtBoolean, ParseExpression, tcExact);

    EmitJumpIf(False, Tag);
    Emit(Tag2, '', '');
  end
  else if Scanner.Token = toFor then
  begin
    (* break would jump to cleanup after for *)

    NextToken;
    Expect(toIdent);

    Sym := LookupGlobalOrFail(Scanner.StrValue);
    if Sym^.Kind <> scVar then Error('Identifier "' + Scanner.StrValue + '" not a var.');

    (* Like Turbo Pascal 3, we compute the number of iterations up front, in
       16 bit and from the untruncated start value. The loop then counts down
       to zero, while the loop variable follows along and may wrap around if
       it is only a byte wide. *)

    EmitAddress(Sym);
    NextToken; Expect(toBecomes); NextToken; TypeCheck(Sym^.DataType, ParseExpression, tcAssign);

    Emit('', 'pop de', 'Keep untruncated start value');
    Emit('', 'pop hl', '');
    Emit('', 'push de', '');
    Emit('', 'push hl', '');
    Emit('', 'push de', '');

    EmitStore(Sym^.DataType);

    if Scanner.Token = toTo then
      Delta := 1
    else if Scanner.Token = toDownTo then
      Delta := -1
    else
      Error('"to" or "downto" expected.');

    NextToken; TypeCheck(Sym^.DataType, ParseExpression, tcAssign); Expect(toDo); (* final value on stack *)

    Tag := GetLabel('forloop');
    Tag3 := GetLabel('forbreak');
    Tag4 := GetLabel('fornext');

    (* Flipping the sign bits turns the signed comparison into an unsigned one
       without changing the difference. Neither inc hl nor push touch the
       carry, and a count of 0 after the inc means 65536 iterations. *)

    Emit('', 'pop de', 'Compute iteration count');
    Emit('', 'pop hl', '');
    if Delta = 1 then Emit('', 'ex de,hl', '');
    Emit('', 'ld a,h', '');
    Emit('', 'xor $80', '');
    Emit('', 'ld h,a', '');
    Emit('', 'ld a,d', '');
    Emit('', 'xor $80', '');
    Emit('', 'ld d,a', '');
    Emit('', 'sbc hl,de', '');
    Emit('', 'inc hl', '');
    Emit('', 'push hl', '');
    Emit('', 'jp c,' + Tag3, '');

    Offset := Offset - 2;

    Emit(Tag, '', '');

    NextToken;
    ParseStatement(Tag4, Tag3);

    Emit(Tag4, '', '');

    Emit('', 'pop hl', 'Count down and check');
    Emit('', 'dec hl', '');
    Emit('', 'push hl', '');
    Emit('', 'ld a,h', '');
    Emit('', 'or l', '');
    Emit('', 'jp z,' + Tag3, '');

    EmitAddress(Sym);
    if Delta = 1 then EmitInc(Sym^.DataType) else EmitDec(Sym^.DataType);

    EmitJump(Tag);

    Emit(Tag3, 'pop de', 'Cleanup count'); (* Cleanup loop variable *)

    Offset := Offset + 2;
  end
  else if Scanner.Token = toCase then
  begin
    ParseCaseStatement(ContTarget, BreakTarget);
  end
  else if Scanner.Token = toWith then
  begin
    NextToken;
    ParseWith(ContTarget, BreakTarget);
  end
  else if Scanner.Token = toInline then
  begin
    NextToken;
    ParseInline;
  end
  else if Scanner.Token = toGoto then
  begin
    NextToken;

    if Scanner.Token = toIdent then
    begin
      Sym := LookupLocalOrFail(Scanner.StrValue);
      // ...
      EmitI('jp ' + Sym^.Tag);
    end
    else if Scanner.Token = toNumber then
    begin
      Sym := LookupLocalOrFail(IntToStr(Scanner.NumValue));
      // ...
      EmitI('jp ' + Sym^.Tag);
    end
    else Error('Ident or number expected');

    NextToken;
  end;
end;

function ParseTypeDef: PSymbol; forward;

(**
 * Parses a typed constant (aka an initialized variable). Typed constants are
 * always allocated statically.
 *)
procedure ParseConstValue(DataType: PSymbol);
var
  I, Value, Offset: Integer;
  Sym, T: PSymbol;
  Test: Boolean;
  S: String;
begin
  if (DataType^.Kind = scArrayType) and (DataType^.DataType = dtChar) and (Scanner.Token in [toString, toCaret]) then
  begin
    S := ParseStringLiteral;

    if Length(S) <> DataType^.IndexType^.High - DataType^.IndexType^.Low + 1 then
      Error('String length mismatch');

    for I := 1 to Length(S) do
      EmitI('db ' + IntToStr(Ord(S[I])));
  end
  else if DataType^.Kind = scArrayType then
  begin
    Expect(toLParen);
    NextToken;

    for I := DataType^.IndexType^.Low to DataType^.IndexType^.High - 1 do
    begin
      ParseConstValue(DataType^.DataType);
      Expect(toComma);
      NextToken;
    end;
    ParseConstValue(DataType^.DataType);

    Expect(toRParen);
    NextToken;
  end
  else if DataType^.Kind = scRecordType then
  begin
    Expect(toLParen);
    NextToken;

    Offset := 0;
    Test := True;
    while Test do
    begin
      Test := False;

      if Scanner.Token = toIdent then
      begin
        Sym := Lookup(Scanner.StrValue, DataType^.DataType, nil);
        if Sym = nil then Error('Unknown field "' + Scanner.StrValue + '"');

        if Sym^.Value < Offset then Error('Invalid offset');
        if Sym^.Value > Offset then
        begin
          EmitI(ZeroFill(Sym^.Value - Offset));
          Offset := Sym^.Value;
        end;

        NextToken;
        Expect(toColon);
        NextToken;

        ParseConstValue(Sym^.DataType);

        Offset := Offset + Sym^.DataType^.Value;
      end;

      if Scanner.Token = toSemicolon then
      begin
        Test := True;
        NextToken;
      end;
    end;

    if Offset < DataType^.Value then
      EmitI(ZeroFill(DataType^.Value - Offset));

    Expect(toRParen);
    NextToken;
  end
  else if DataType = dtReal then
  begin
    if Scanner.Token = toSub then
    begin
      NextToken;
      Expect(toFloat);
      Emit('', 'dw ' + EncodeReal('-' + Scanner.StrValue), '');
    end
    else
    begin
      Expect(toFloat);
      Emit('', 'dw ' + EncodeReal(Scanner.StrValue), '');
    end;

    NextToken;
  end
  else if DataType^.Kind = scStringType then
  begin
    S := ParseStringLiteral;
    EmitAsmStr('', S);
    if Length(S) < DataType^.Value - 1 then
      Emit('', ZeroFill(DataType^.Value - Length(S) - 1), '');
  end
  else if DataType^.Kind = scSetType then
  begin
    Expect(toLBrack);
    NextToken;

    T := ParseSetConstant;
    CheckElement(DataType^.DataType, T^.DataType);

    Expect(toRBrack);
    NextToken;
  end
  else
  begin
    T := ParseScalar(Value);

    while DataType^.Kind in [scAliasType, scSubrangeType] do
      DataType := DataType^.DataType;

    if not ((DataType = T) or (DataType = dtByte) and (T = dtInteger)) then
      Error('Type error');

    if DataType^.Value = 1 then
    begin
      if (Value < 0) or (Value > 255) then Error('Type error');
      Emit('', 'db ' + IntToStr(Value), '');
    end
    else
      Emit('', 'dw ' + IntToStr(Value), '')
  end;
end;

(**
 * Parses a constant declaration, which can either be a real constant or a
 * so-called typed constant, which is basically an initialized variable.
 *)
procedure ParseConst;
var
  Name, S: String;
  Sym, Sym2: PSymbol;
  Sign: Integer;
begin
  Expect(toIdent);
  Name := Scanner.StrValue;
  NextToken;

  if Scanner.Token = toColon then
  begin
    NextToken;

    Sym := CreateSymbol(scVar, Name);
    Sym^.DataType := ParseTypeDef;
    Sym^.Tag := GetLabel('const');
    Sym^.Level := 0; (* Force global *)

    Emit(Sym^.Tag, '', '');

    Expect(toEq);
    NextToken;

    ParseConstValue(Sym^.DataType);
  end
  else
  begin
    Sym := CreateSymbol(scConst, Name);

    Expect(toEq);
    NextToken;

    if Scanner.Token in [toString, toCaret] then
    begin
      S := ParseStringLiteral;
      if Length(S) = 1 then
      begin
        Sym^.DataType := dtChar;
        Sym^.Value := Ord(S[1]);
      end
      else
      begin
        Sym^.DataType := dtString;
        Sym^.Tag := AddString(S);
      end;
      Exit;
    end
    else if Scanner.Token = toIdent then
    begin
      Sym2 := LookupGlobalOrFail(Scanner.StrValue);
      if Sym2^.Kind <> scConst then Error('Not a constant: ' + Scanner.StrValue);

      Sym^.DataType := Sym2^.DataType;
      Sym^.Value := Sym2^.Value;
      Sym^.Tag := Sym2^.Tag;
    end
    else
    begin
      if Scanner.Token = toSub then
      begin
        Sign := -1;
        NextToken;
      end
      else Sign := 1;

      if Scanner.Token = toFloat then
      begin
        Sym^.DataType := dtReal;
        if Sign = -1 then
          Sym^.Tag := EncodeReal('-' + Scanner.StrValue)
        else
          Sym^.Tag := EncodeReal(Scanner.StrValue)
      end
      else
      begin
        Sym^.Value := Sign * Scanner.NumValue;
        Sym^.DataType := dtInteger;
      end;
    end;

    NextToken;
  end;
end;

(**
 * Parses a single record field name (just the name, no type).
 *)
procedure ParseField(var Fields: PSymbol);
var
  Sym: PSymbol;
begin
  Expect(toIdent);
  if Lookup(Scanner.StrValue, Fields, nil) <> nil then Error('Duplicate field "' + Scanner.StrValue + '"');

  New(Sym);
  FillChar(Sym^, SizeOf(TSymbol), 0);
  Sym^.Kind := scVar;
  Sym^.Name := Scanner.StrValue;
  Sym^.Prev := Fields;
  Fields := Sym;

  NextToken;
end;

(**
 * Parses a field group, that is, a comma-separated list of record field names
 * with a single type specification.
 *)
procedure ParseFieldGroup(var Fields: PSymbol; var Offset: Integer);
var
  Sym, Typ: PSymbol;
  Len, I: Integer;
begin
  ParseField(Fields);
  Len := 1;

  while Scanner.Token = toComma do
  begin
    NextToken;
    ParseField(Fields);
    Len := Len + 1;
  end;

  Expect(toColon);
  NextToken;
  Typ := ParseTypeDef;

  Offset := Offset + Len * Typ^.Value;
  Sym := Fields;

  for I := 1 to Len do
  begin
    Sym^.DataType := Typ;
    Sym^.Value := Offset - I * Typ^.Value;
    Sym := Sym^.Prev;
  end;
end;

(**
 * Parses a record type definition including a potentially variant part.
 *)
procedure ParseRecord(RecSym: PSymbol);
var
  Sym, CaseType: PSymbol;
  FixedSize, VariantSize, Dummy: Integer;
  Ident: String;
begin
  while Scanner.Token = toIdent do
  begin
    ParseFieldGroup(RecSym^.DataType, RecSym^.Value);
    if Scanner.Token <> toSemicolon then Break;
    NextToken;
  end;

  if Scanner.Token = toCase then
  begin
    NextToken;
    Expect(toIdent);
    Ident := Scanner.StrValue;
    NextToken;
    if Scanner.Token = toColon then
    begin
      NextToken;
      Expect(toIdent);
      CaseType := LookupGlobalOrFail(Scanner.StrValue);

      New(Sym);
      FillChar(Sym^, SizeOf(TSymbol), 0);
      Sym^.Kind := scVar;
      Sym^.Name := Ident;
      Sym^.DataType := CaseType;
      Sym^.Value := RecSym^.Value;
      Sym^.Prev := RecSym^.DataType;
      RecSym^.DataType := Sym;

      RecSym^.Value := RecSym^.Value + CaseType^.Value;

      NextToken;
    end
    else
    begin
      CaseType := LookupGlobalOrFail(Ident);
    end;

    FixedSize := RecSym^.Value;
    VariantSize := FixedSize;

    Expect(toOf);
    NextToken;

    while Scanner.Token in [toSub, toIdent, toNumber, toString, toCaret] do
    begin
      CheckElement(CaseType, ParseScalar(Dummy));
      while Scanner.Token = toComma do
      begin
        NextToken;
        CheckElement(CaseType, ParseScalar(Dummy));
      end;

      Expect(toColon);
      NextToken;

      Expect(toLParen);
      NextToken;

      ParseRecord(RecSym);
      if RecSym^.Value > VariantSize then VariantSize := RecSym^.Value;
      RecSym^.Value := FixedSize;

      Expect(toRParen);
      NextToken;

      Expect(toSemicolon);
      NextToken;
    end;

    RecSym^.Value := VariantSize;
  end;
end;

(**
 * Parses an array type definition. We support the standard form (array of
 * array) and the alternative shorthand form (one pair of brackets overall,
 * comma-separated dimensions specifiers).
 *
 * TODO Allow C-style array sizes with array[n] meaning array[0..n-1]?
 *)
procedure ParseArray(DataType: PSymbol; First: Boolean);
begin
  if First then
  begin
    Expect(toLBrack);
    NextToken;
  end;

  DataType^.IndexType := ParseTypeDef;
  if not (DataType^.IndexType^.Kind in [scType, scEnumType, scSubrangeType]) then
    Error('Not an ordinal type');

  if Scanner.Token = toComma then
  begin
    NextToken;
    DataType^.DataType := CreateSymbol(scArrayType, '');
    ParseArray(DataType^.DataType, False);
  end
  else
  begin
    Expect(toRBrack);
    NextToken;

    Expect(toOf);
    NextToken;

    DataType^.DataType := ParseTypeDef;
  end;

  DataType^.Value := (DataType^.IndexType^.High - DataType^.IndexType^.Low + 1) * DataType^.DataType^.Value;
end;

(**
 * Parses a type definition, which can be an array, a string, a file, a record,
 * a pointer, a set, a range, or a reference to an existing type (and
 * potentially nested, of course).
 *)
function ParseTypeDef; (* : PSymbol *)
var
  DataType, Sym: PSymbol;
  I: Integer;
begin
  if Scanner.Token = toArray then
  begin
    DataType := CreateSymbol(scArrayType, '');
    NextToken;

    ParseArray(DataType, True);
  end
  else if Scanner.Token = toStringKW then
  begin
    NextToken;

    DataType := CreateSymbol(scStringType, '');

    if Scanner.Token = toLBrack then
    begin
      NextToken;
      if Scanner.Token = toIdent then
      begin
        Sym := LookupGlobalOrFail(Scanner.StrValue);
        if Sym^.Kind <> scConst then Error('Not a constant: ' + Scanner.StrValue);
        TypeCheck(dtInteger, Sym^.DataType, tcAssign);
        DataType^.Value := Sym^.Value + 1;
      end
      else
      begin
        Expect(toNumber);
        DataType^.Value := Scanner.NumValue + 1;
      end;
      NextToken;
      Expect(toRBrack);
      NextToken;
    end
    else DataType^.Value := 256;
  end
  else if Scanner.Token = toFile then
  begin
    NextToken;

    if Scanner.Token = toOf then
    begin
      DataType := CreateSymbol(scFileType, '');
      NextToken;
      DataType^.DataType := ParseTypeDef;
      (* Same FileRec layout as an untyped file: the component size and
         count are fields inside it, not extra storage. *)
      DataType^.Value := dtFile^.Value;
    end
    else DataType := dtFile;
  end
  else if Scanner.Token = toRecord then
  begin
    DataType := CreateSymbol(scRecordType, '');
    NextToken;

    ParseRecord(DataType);
    Expect(toEnd);
    NextToken;
  end
  else if Scanner.Token = toSet then
  begin
    NextToken;
    Expect(toOf);
    NextToken;

    DataType := CreateSymbol(scSetType, '');
    DataType^.DataType := ParseTypeDef;

    if not (DataType^.DataType^.Kind in [scType, scEnumType, scSubrangeType]) then
      Error('Scalar type required');

    if DataType^.DataType^.Value > 1 then
      Error('Base type too large');

    DataType^.Value := 32;
  end
  else if Scanner.Token = toCaret then
  begin
    DataType := CreateSymbol(scPointerType, '');
    DataType^.Value := 2;
    NextToken;

    if Scanner.Token = toIdent then
    begin
      DataType^.DataType := Lookup(Scanner.StrValue, SymbolTable, nil);
      if DataType^.DataType = nil then DataType^.Tag := Scanner.StrValue;
      NextToken;
    end
    else DataType^.DataType := ParseTypeDef;
  end
  else if Scanner.Token = toLParen then
  begin
    DataType := CreateSymbol(scEnumType, '');
    DataType^.Tag := GetLabel('enumlit');
    DataType^.Value := 1;
    I := 0;

    Emit(DataType^.Tag, '', '');
    Emit('', 'db ' + DataType^.Tag + '_cnt', '');

    repeat
      NextToken;
      Expect(toIdent);

      Sym := CreateSymbol(scConst, Scanner.StrValue);
      Sym^.Value := I;
      // Sym^.Value2 := AddString(Sym^.Name);

      Emit('', 'dw ' + AddString(Sym^.Name), '');

      Sym^.DataType := DataType;
      I := I + 1;
      NextToken;
    until Scanner.Token <> toComma;

    Emit(DataType^.Tag + '_cnt', 'equ ' + IntToStr(I), '');

    DataType^.Low := 0;
    DataType^.High := I - 1;

    Expect(toRParen);
    NextToken;
  end
  else if (Scanner.Token = toNumber) or (Scanner.Token = toSub) then
  begin
    DataType := CreateSymbol(scSubrangeType, '');
    DataType^.DataType := dtInteger;

    ParseScalar(I);
    DataType^.Low := I;
    Expect(toRange);
    NextToken;

    if Scanner.Token = toIdent then
    begin
      Sym := LookupGlobalOrFail(Scanner.StrValue);

      if Sym^.Kind <> scConst then Error('Not a constant');
      if (Sym^.DataType <> dtInteger) and (Sym^.DataType^.Kind <> scEnumType) then Error('Not an integer or enum');

      DataType^.High := Sym^.Value;

      (* A negative lower bound needs the full 16 bit: loading a byte sized
         variable zero-extends, which would turn -100 into 156. *)
      if (DataType^.Low >= 0) and (DataType^.High < 256) then
        DataType^.Value := 1
      else
        DataType^.Value := 2;

      NextToken;
    end
    else
    begin
      if not ((Scanner.Token = toNumber) or (Scanner.Token = toSub)) then
        Expect(toNumber);
      ParseScalar(I);
      DataType^.High := I;

      (* A negative lower bound needs the full 16 bit: loading a byte sized
         variable zero-extends, which would turn -100 into 156. *)
      if (DataType^.Low >= 0) and (DataType^.High < 256) then
        DataType^.Value := 1
      else
        DataType^.Value := 2;
    end;
  end
  else if Scanner.Token = toString then
  begin
    if Length(Scanner.StrValue) <> 1 then Error('Char expected');

    DataType := CreateSymbol(scSubrangeType, '');
    DataType^.DataType := dtChar;

    DataType^.Low := Ord(Scanner.StrValue[1]);
    NextToken;
    Expect(toRange);
    NextToken;
    Expect(toString);
    if Length(Scanner.StrValue) <> 1 then Error('Char expected');
    DataType^.High := Ord(Scanner.StrValue[1]);

    DataType^.Value := 1;

    NextToken;
  end
  else begin
    Expect(toIdent);

    Sym := LookupGlobalOrFail(Scanner.StrValue);

    if Sym^.Kind = scConst then
    begin
      DataType := CreateSymbol(scSubrangeType, '');
      DataType^.DataType := Sym^.DataType;
      DataType^.Value := 1;

      Sym := LookupGlobalOrFail(Scanner.StrValue);
      DataType^.Low := Sym^.Value;
      NextToken;
      Expect(toRange);
      NextToken;

      if Scanner.Token = toIdent then
      begin
        Sym := LookupGlobalOrFail(Scanner.StrValue);

        if Sym^.Kind <> scConst then Error('Not a constant');
        if (Sym^.DataType <> dtInteger) and (Sym^.DataType^.Kind <> scEnumType) then Error('Not an integer or enum');

        DataType^.High := Sym^.Value;

        (* A negative lower bound needs the full 16 bit: loading a byte sized
           variable zero-extends, which would turn -100 into 156. *)
        if (DataType^.Low >= 0) and (DataType^.High < 256) then
          DataType^.Value := 1
        else
          DataType^.Value := 2;
      end
      else
      begin
        Expect(toNumber);
        DataType^.High := Scanner.NumValue;

        (* A negative lower bound needs the full 16 bit: loading a byte sized
           variable zero-extends, which would turn -100 into 156. *)
        if (DataType^.Low >= 0) and (DataType^.High < 256) then
          DataType^.Value := 1
        else
          DataType^.Value := 2;
      end;

      NextToken;
    end
    else
    begin
      while Sym^.Kind = scAliasType do Sym := Sym^.DataType;

      if not (Sym^.Kind in [scType, scArrayType, scRecordType, scEnumType, scStringType, scSetType, scPointerType, scSubrangeType, scFileType]) then
        Error('Not a type: ' + Scanner.StrValue);

      DataType := Sym;
      NextToken;
    end;
  end;

  ParseTypeDef := DataType;
end;

(**
 * Parses a type reference, which is basically the name of a built-in or
 * user-defined type. Needed for parameters. These are not allowed to come
 * up with new (and hence anonymous) types.
 *)
function ParseTypeRef: PSymbol;
var
  DataType: PSymbol;
begin
  if Scanner.Token = toStringKW then
    DataType := dtString
  else if Scanner.Token = toFile then
    DataType := dtFile
  else
  begin
    Expect(toIdent);
    DataType := LookupGlobalOrFail(Scanner.StrValue);

    while DataType^.Kind = scAliasType do
      DataType := DataType^.DataType;

    if not (DataType^.Kind in [scType, scArrayType, scRecordType, scEnumType, scStringType, scSetType, scSubrangeType, scPointerType, scFileType]) then Error('Type expected');
  end;

  NextToken;

  ParseTypeRef := DataType;
end;

(**
 * Parses a single variable or parameter name.
 *
 * TODO Is this worth its own procedure? Only used by variable and parameter lists.
 *)
procedure ParseVar;
var
  Name: String;
begin
  Expect(toIdent);
  Name := Scanner.StrValue;
  NextToken;

  CreateSymbol(scVar, Name);
  (*
  if Sym^.Level = 0 then
  begin
    Sym^.Tag := GetLabel('global');
    Emit0(Sym^.Tag, 'ds ' + IntToStr(Sym^.Bounds * 2), 'Global ' + Sym^.Name);
  end;
  *)
end;

(**
 * Parses a variable list (actually this should probably be called a variable
 * group), that is, a comma separated list of variable identifiers followed by a
 * type name or definition.
 *)
procedure ParseVarList;
var
  Old: PSymbol;
  DataType, Sym: PSymbol;
  Multi, IsAbs: Boolean;
  Tag: String;
begin
  Multi := False;
  IsAbs := False;

  Old := SymbolTable;
  ParseVar;
  while Scanner.Token = toComma do
  begin
    Multi := True;
    NextToken; ParseVar;
  end;

  Expect(toColon);
  NextToken;

  DataType := ParseTypeDef;

    // WriteLn('Var type is ', DataType^.Name);
    // if DataType^.Kind = scArrayType then WriteLn(' of ', DataType^.DataType^.Name);

  if Scanner.Token = toAbsolute then
  begin
    if Multi then Error('"absolute" only allowed for single variables');

    NextToken;
    if Scanner.Token = toNumber then
      Tag := IntToStr(Scanner.NumValue)
    else if Scanner.Token = toString then
      Tag := Scanner.StrValue
    else if Scanner.Token = toIdent then
    begin
      Sym := LookupGlobalOrFail(Scanner.StrValue);
      if Sym^.Tag = '' then Error('Not addressable');
      Tag := Sym^.Tag;
    end
    else Error('Address expected');

    NextToken;
    IsAbs := True;
  end;

  while Old<>SymbolTable do
  begin
    Old := Old^.Next;
    if Old^.Kind = scVar then
    begin
      if AbsCode and (DataType^.Value <= 32) then Old^.Level := 0;

      SetDataType(Old, DataType, False);
      if IsAbs then Old^.Tag := Tag
      else if Old^.Level = 0 then
      begin
        Old^.Tag := GetLabel('global');
        Emit(Old^.Tag, ZeroFill(Old^.DataType^.Value), 'Global ' + Old^.Name);
      end;
    end;

//    Tmp^.DataType := DataType;
    //if High >= Low then Tmp^.Bounds := High - Low + 1;
//    Tmp := Tmp^.Prev;
    //Offset := Offset + (High - Low + 1) * 2 - 2;
  end;
end;

(**
 * Parses a parameter list (actually this should probably be called a parameter
 * group), that is, a comma-separated list of variable names followed by a
 * single type reference. Whether these are "var" parameters or not is being
 * passed as a parameter.
 *)
procedure ParseParamList(IsRef: Boolean);
var
  Old: PSymbol;
  DataType: PSymbol;
begin
  Old := SymbolTable;
  ParseVar;
  if IsRef then Include(SymbolTable^.Flags, sfReference);
  while Scanner.Token = toComma do
  begin
    NextToken; ParseVar;
    if IsRef then Include(SymbolTable^.Flags, sfReference);
  end;

  if not IsRef or (Scanner.Token = toColon) then
  begin
    Expect(toColon);
    NextToken;
    DataType := ParseTypeRef;
    if (DataType^.Kind = scFileType) and not IsRef then
      Error('File types must be passed by reference.');
  end
  else DataType := nil;

  (*if (DataType^.Kind in [scArrayType, scRecordType]) and not isRef then
    Error('Structured parameters must be passed by reference');*)

  while Old<>SymbolTable do
  begin
    Old := Old^.Next;
    if Old^.Kind = scVar then
      SetDataType(Old, DataType, True);
  end;
end;

(**
 * Parses a label definition, which can be numeric or alphanimeric.
 *)
procedure ParseLabelDef;
var
  S: PSymbol;
begin
  if Scanner.Token = toIdent then
  begin
    S := CreateSymbol(scLabel, Scanner.StrValue);
  end
  else if Scanner.Token = toNumber then
  begin
    S := CreateSymbol(scLabel, IntToStr(Scanner.NumValue));
  end
  else Error('Identifier or number expected');

  S^.Tag := GetLabel('label');
  NextToken;
end;

procedure ParseBlock(Sym: PSymbol); forward;

(**
 * Parses a procedure or function declaration. It can be either a forward
 * declaration or the actual implementation, in which case the corresponding
 * block is parsed, too.
 *)
procedure ParseProcFunc(Sym: PSymbol);
var
  NewSym, ResVar, FwdSym, P: PSymbol;
  Token: TToken;
  S: String;
  IsRef: Boolean;
begin
  Token := Scanner.Token;
  NextToken; Expect(toIdent);

  FwdSym := Lookup(Scanner.StrValue, SymbolTable, CurrentScope);
  if (FwdSym <> nil) and (sfForward in FwdSym^.Flags) then
  begin
    if Token = toProcedure then
      NewSym := CreateSymbol(scProc, '')
    else
      NewSym := CreateSymbol(scFunc, '');

    if NewSym^.Kind <> FwdSym^.Kind then Error('Proc/Func mismatch');

    Exclude(FwdSym^.Flags, sfForward);

    OpenScope(True);

    NewSym^.Tag := FwdSym^.Tag;
    if FwdSym^.SavedParams <> nil then
    begin
      P := FwdSym^.SavedParams;
      while P^.Prev <> nil do
      begin
        P := P^.Prev;
      end;
      P^.Prev := SymbolTable;
      SymbolTable^.Next := P;
      SymbolTable := FwdSym^.SavedParams;
      FwdSym^.SavedParams := nil;
    end;

    NextToken;
    Expect(toSemicolon);
    NextToken;

    NewSym := FwdSym;
  end
  else
  begin
    if Token = toProcedure then
    begin
      NewSym := CreateSymbol(scProc, Scanner.StrValue);
      NewSym^.Tag := GetLabel('__' + NewSym^.Name);
    end
    else
    begin
      NewSym := CreateSymbol(scFunc, Scanner.StrValue);
      NewSym^.Tag := GetLabel('__' + NewSym^.Name);
    end;

    OpenScope(True);
  end;

  if FwdSym = nil then
  begin
    if Token = toFunction then
    begin
      ResVar := CreateSymbol(scVar, Scanner.StrValue);
      ResVar^.Tag := 'RESULT';
    end;
    NextToken;

    if Scanner.Token = toLParen then
    begin
      NextToken;

      IsRef := False;
      if Scanner.Token = toVar then
      begin
        IsRef := True;
        NextToken;
      end;

      ParseParamList(IsRef);
      while Scanner.Token = toSemicolon do
      begin
        NextToken;

        IsRef := False;
        if Scanner.Token = toVar then
        begin
          IsRef := True;
          NextToken;
        end;

        ParseParamList(IsRef); (* ParamGroup *)
      end;
      Expect(toRParen);
      NextToken;
    end;

    if NewSym^.Kind = scFunc then
    begin
      Expect(toColon);
      NextToken;

      NewSym^.DataType := ParseTypeRef;
      ResVar^.DataType := NewSym^.DataType;

      if NewSym^.DataType^.Kind = scFileType then Error('Files types not allowed as return values.');
    end;

    AdjustOffsets;

    Expect(toSemicolon);
    NextToken;

    while Scanner.Token in [toExternal,toForward,toIdent] do
    begin
      if Scanner.Token = toExternal then
      begin
        NextToken;
        Include(NewSym^.Flags, sfExternal);
        if Scanner.Token = toString then
        begin
          NewSym^.Tag := Scanner.StrValue;
          NextToken;
        end
        else
          NewSym^.Tag := '__' + LowerStr(NewSym^.Name);
      end
      else if Scanner.Token = toForward then
      begin
        Include(NewSym^.Flags, sfForward);
        (* Callers before the body need to know where it will live. *)
        if Banked then Include(NewSym^.Flags, sfBanked);
        NewSym^.BankNo := CurrentBank;
        NextToken;
      end
      else
      begin
        S := LowerCase(Scanner.StrValue);
        if S = 'stdcall' then
          Exclude(NewSym^.Flags, sfRegister)
        else if S = 'register' then
          Include(NewSym^.Flags, sfRegister)
        else Error('Unknown modifier ' + S);

        NextToken;
      end;

      Expect(toSemicolon);
      NextToken;
    end;

    if sfForward in NewSym^.Flags then
    begin
      if SymbolTable^.Kind = scScope then
      begin
        NewSym^.SavedParams := nil
      end
      else
      begin
        NewSym^.SavedParams := SymbolTable;
        NewSym^.Next^.Next^.Prev := nil;
        NewSym^.Next^.Next := nil;
        SymbolTable := NewSym^.Next;
      end;
    end
  end;

  if NewSym^.Flags * [sfExternal, sfForward] = [] then
  begin
    if (Scanner.Token = toInline) then
    begin
      if SmartLink and (NewSym^.Level = 0) then
        EmitI('if __USE' + NewSym^.Tag);
      Emit(NewSym^.Tag, '', '');
      NextToken;
      ParseInline;
      EmitI('ret');
      if SmartLink and (NewSym^.Level = 0) then
        EmitI('endif');
      Expect(toSemicolon);
      NextToken;
    end
    else
    begin
      if sfRegister in NewSym^.Flags then
        Error('Register calling convention requires external or inline');
      if (FwdSym <> nil) and (((sfBanked in NewSym^.Flags) <> Banked) or (Banked and (NewSym^.BankNo <> CurrentBank))) then
        Error('Forward declaration and body must be in the same overlay');
      if Banked then
        Include(NewSym^.Flags, sfBanked)
      else
        Exclude(NewSym^.Flags, sfBanked);
      NewSym^.BankNo := CurrentBank;
      //if Banked then WriteLn('Proc/Func ', NewSym^.Name, ' is in bank ', CurrentBank);

      ParseBlock(NewSym);
      Expect(toSemicolon);
      NextToken;
    end;
  end;

  CloseScope(True);

  EmitC('');
end;

(**
 * Checks whether the given platform supports overlays.
 *)
function SupportsOverlays(Binary: TBinaryType; Format: TTargetFormat): Boolean;
begin
  case Binary of
    btAgon,
    btCPM,
    btCPM3,
    btMSX1,
    btMSX2:   SupportsOverlays := Format = tfBinary;
    btZX:     SupportsOverlays := False;
    btZX128,
    btZXN:    SupportsOverlays := True;
  end;
end;

(**
 * Checks whether overlay markers take effect in the current build. Overlays
 * only holds what the user asked for (--no-ovr), so it survives switching
 * machine or format in interactive mode.
 *)
function OverlaysActive: Boolean;
begin
  OverlaysActive := Overlays and SupportsOverlays(Binary, Format);
end;

procedure ParseOverlay(Sym: PSymbol);
var
  S, T: String;
  Start: Integer;
  OldStrings: PStringLiteral;
begin
  if CurrentOverlay = 10 then Error('Too many overlays');

  CurrentBank := ToastrackBanks[CurrentOverlay];
  if Odd(CurrentOverlay) then Start := $E000 else Start := $C000;

  S := IntToStr(CurrentOverlay);
  T := IntToStr(Start);

  Emit('OLD_ORG_' + S, 'equ $', '');
  EmitI('slot 3');
  EmitI('page ' + IntToStr(CurrentBank));
  EmitI('org ' + T);
  Emit('OVR_' + S + '_PAGE', 'equ $$', '');

  Banked := True;
  OldStrings := Strings;

  while Scanner.Token = toOverlay do
  begin
    NextToken;

    if not ((Scanner.Token = toProcedure) or (Scanner.Token = toFunction)) then
      Error('Procedure or function expected');

    ParseProcFunc(Sym);
  end;

  EmitStrings(OldStrings);

  Emit('OVR_' + S + '_START', 'equ ' + T, '');
  Emit('OVR_' + S + '_END', 'equ $', '');

  if not Odd(CurrentOverlay) then
  begin
    EmitI('if $ > 0xe000');
    EmitI('LUA');
    EmitI('sj.error("Write outside overlay memory at: 57344")');
    EmitI('ENDLUA');
    EmitI('endif');
  end;

  EmitI('slot 3');
  EmitI('page 0');
  EmitI('org OLD_ORG_' + S);

  Banked := False;

  Inc(CurrentOverlay);
end;

procedure ParseNextOverlay(Sym: PSymbol);
var
  S, T: String;
  Start: Integer;
  OldStrings: PStringLiteral;
begin
  if CurrentOverlay = 64 then Error('Too many overlays');

  CurrentBank := CurrentOverlay + 32;
  //WriteLn('CurrentPage: ', CurrentBank);
  Start := $E000;

  S := IntToStr(CurrentOverlay);
  T := IntToStr(Start);

  Emit('OLD_ORG_' + S, 'equ $', '');
  EmitI('slot 7');
  EmitI('page ' + IntToStr(CurrentBank));
  EmitI('org ' + T);
  Emit('OVR_' + S + '_PAGE', 'equ $$', '');

  Banked := True;
  OldStrings := Strings;

  while Scanner.Token = toOverlay do
  begin
    NextToken;

    if not ((Scanner.Token = toProcedure) or (Scanner.Token = toFunction)) then
      Error('Procedure or function expected');

    ParseProcFunc(Sym);
  end;

  EmitStrings(OldStrings);

  //EmitI('display "Page:", $$');

  Emit('OVR_' + S + '_START', 'equ ' + T, '');
  Emit('OVR_' + S + '_END', 'equ $', '');

  //EmitI('slot 7');
  //EmitI('page 32');
  EmitI('org OLD_ORG_' + S);

  Banked := False;

  Inc(CurrentOverlay);
end;

procedure ParseAgonOverlay(Sym: PSymbol);
var
  S, T: String;
  Start: Integer;
  OldStrings: PStringLiteral;
begin
  if CurrentOverlay = 48 then Error('Too many overlays');

  CurrentBank := CurrentOverlay + 8;
  Start := $E000;

  S := IntToStr(CurrentOverlay);
  T := IntToStr(Start);

  Emit('OLD_ORG_' + S, 'equ $', '');
  EmitI('slot 7');
  EmitI('page ' + IntToStr(CurrentBank));
  EmitI('org ' + T);
  Emit('OVR_' + S + '_PAGE', 'equ $$', '');
//  EmitI('ld24 hl, $' + IntToHex($40000 + CurrentBank * 8192, 5));
//  EmitI('ld24 de, $4e000');
  EmitI('dw OVR_' + S + '_END-OVR_' + S + '_START');
  EmitI('db 0');

  Banked := True;
  OldStrings := Strings;

  while Scanner.Token = toOverlay do
  begin
    NextToken;

    if not ((Scanner.Token = toProcedure) or (Scanner.Token = toFunction)) then
      Error('Procedure or function expected');

    ParseProcFunc(Sym);
  end;

  EmitStrings(OldStrings);

  //EmitI('display "Page:", $$');

  Emit('OVR_' + S + '_START', 'equ ' + T, '');
  Emit('OVR_' + S + '_END', 'equ $', '');

  //EmitI('slot 7');
  //EmitI('page 32');
  EmitI('org OLD_ORG_' + S);

  Banked := False;

  Inc(CurrentOverlay);
end;

(**
 * Returns the name of the overlay files in CP/M's FCB format (8 + 3 chars,
 * upper case, padded with spaces). The last two characters of the extension
 * are placeholders for the overlay number, which the loader fills in.
 *)
function OverlayFcbName: String;
var
  S: String;
  P: Integer;
begin
  S := UpperStr(NameOnly(BinFile));
  P := Pos('.', S);
  if P <> 0 then S := Copy(S, 1, P - 1);
  S := Copy(S, 1, 8);
  while Length(S) < 8 do S := S + ' ';
  OverlayFcbName := S + 'O00';
end;

(**
 * Parses an overlay for targets that load overlays from files (CP/M). Like on
 * the other platforms, all overlays share a fixed 8K window, here just below
 * the end address. Each overlay goes into a file of its own (.o00 to .o99),
 * like in TP3, so they don't take more disk space than needed. The overlay is
 * assembled right into the window, saved to its file, and then the resident
 * code continues where it left off. The window is never used by resident code
 * (unless the program is too large anyway), and the overlay can't exceed the
 * window, so this never writes outside the 64K of the assembler's memory.
 *
 * On the MSX2, the overlays are loaded into 16K RAM segments at startup, two
 * per segment, like the "toastrack" on the 128K. The segments are mapped into
 * page 2, so even overlays run at $8000, odd ones at $A000.
 *)
procedure ParseFileOverlay(Sym: PSymbol);
var
  S, T: String;
  OldStrings: PStringLiteral;
begin
  if CurrentOverlay = 100 then Error('Too many overlays');

  CurrentBank := CurrentOverlay;

  S := IntToStr(CurrentOverlay);
  T := Copy('0', Length(S), 1) + S;

  Emit('OLD_ORG_' + S, 'equ $', '');
  if LoadsOverlaysOnCall then
    EmitI('org OVR_WINDOW')
  else if Odd(CurrentOverlay) then
    EmitI('org $A000')
  else
    EmitI('org $8000');
  Emit('OVR_' + S + '_START', 'equ $', '');
  Emit('OVR_' + S + '_PAGE', 'equ ' + S, '');

  Banked := True;
  OldStrings := Strings;

  while Scanner.Token = toOverlay do
  begin
    NextToken;

    if not ((Scanner.Token = toProcedure) or (Scanner.Token = toFunction)) then
      Error('Procedure or function expected');

    ParseProcFunc(Sym);
  end;

  EmitStrings(OldStrings);

  Emit('OVR_' + S + '_END', 'equ $', '');

  EmitI('assert OVR_' + S + '_END-OVR_' + S + '_START <= $2000');
  EmitI('savebin "' + ChangeExt(BinFile, '.o' + T) + '",OVR_' + S + '_START'
    + ',OVR_' + S + '_END-OVR_' + S + '_START');
  EmitI('org OLD_ORG_' + S);

  Banked := False;

  Inc(CurrentOverlay);
end;

(**
 * Parses a declaration part, which can contain the following elements any
 * number of times and in any order: constants, types, variables, labels,
 * procedures, and functions.
 *)
procedure ParseDeclarations(Sym: PSymbol);
var
  OldSyms, P, T: PSymbol;
  Name: String;
begin
  while Scanner.Token in [toConst, toType, toVar, toLabel, toOverlay, toProcedure, toFunction] do
  begin
    if Scanner.Token = toConst then
    begin
      NextToken;
      repeat
        ParseConst;
        while Scanner.Token = toComma do
        begin
          NextToken; ParseConst;
        end;
        Expect(toSemicolon);
        NextToken;
      until Scanner.Token <> toIdent;
    end

    else if Scanner.Token = toType then
    begin
      OldSyms := SymbolTable;

      NextToken;
      Expect(toIdent);

      repeat
        Name := Scanner.StrValue;

        if Lookup(Name, SymbolTable, CurrentScope) <> nil then
          Error('Duplicate identifier "' + Name + '"');

        NextToken;
        Expect(toEq);
        NextToken;

        T := ParseTypeDef;
        if T^.Name <> '' then
        begin
          P := CreateSymbol(scAliasType, Name);
          P^.DataType := T;
        end
        else T^.Name := Name;

        Expect(toSemicolon);
        NextToken;
      until Scanner.Token <> toIdent;

      P := SymbolTable;
      while P <> OldSyms do
      begin
        if (P^.Kind = scPointerType) and (P^.DataType = nil) then
        begin
          P^.DataType := Lookup(P^.Tag, SymbolTable, CurrentScope);
          if P^.DataType = nil then Error('Unresolved forward declaration "' + P^.Name + '"');
          P^.Tag := '';
        end;

        P := P^.Prev;
      end;
    end

    else if Scanner.Token = toVar then
    begin
      NextToken;
      repeat
        parseVarList;
        Expect(toSemicolon);
        NextToken;
      until Scanner.Token <> toIdent;
    end

    else if Scanner.Token = toLabel then
    begin
      NextToken;
      parseLabelDef;
      while Scanner.Token = toComma do
      begin
        NextToken;
        parseLabelDef;
      end;
      Expect(toSemicolon);
      NextToken;
    end

    else if Scanner.Token = toOverlay then
    begin
      if Level <> 0 then
        Error('Overlays only allowed on top level');

      if (Binary = btZX128) and OverlaysActive then
        ParseOverlay(Sym)
      else if (Binary = btZXN) and OverlaysActive then
        ParseNextOverlay(Sym)
      else if (Binary = btAgon) and OverlaysActive then
        ParseAgonOverlay(Sym)
      else if UsesFileOverlays and OverlaysActive then
        ParseFileOverlay(Sym)
      else
        NextToken;
    end

    else if (Scanner.Token = toProcedure) or (Scanner.Token = toFunction) then
      ParseProcFunc(Sym);
  end;
end;

(**
 * Parses a statement list, which is a (possibly empty) list of statements
 * separated by semicolons.
 *)
procedure ParseStatementList; (* (ContTarget, BreakTarget: String) *)
begin
  ParseStatement(ContTarget, BreakTarget);
  while Scanner.Token = toSemicolon do
  begin
    NextToken;
    ParseStatement(ContTarget, BreakTarget);
  end;
end;

(**
 * Parses a block, which is a set of declarations followed by a statement list
 * enclose in "begin" and "end".
 *)
procedure ParseBlock; (* (Sym: PSymbol) *)
var
  PrevBlock: PSymbol;
begin
  if SmartLink and (Sym <> nil) and (Sym^.Level = 0) then
  begin
    EmitI('if __USE' + Sym^.Tag);
    (* Calls from nested procedures count as calls from this block. *)
    PrevBlock := CurrentBlock;
    CurrentBlock := Sym;
    Inc(BlockCount);
  end;

  ParseDeclarations(Sym);

  //if Sym = nil then
    //WriteLn('Entering level ', Sym^.Level , ' block ', Sym^.Name)
  //else
  //begin
    //Writeln('Entering main block');
    //MainBlock := True;
  //end;

  ExitTarget := GetLabel('exit');
  EmitPrologue(Sym);

  Expect(toBegin);
  NextToken;

  ParseStatementList('', '');

  //if Sym <> nil then
    //WriteLn('Leaving level ', Sym^.Level , ' block ', Sym^.Name)
  //else
    //Writeln('Leaving main block');

  Expect(toEnd);
  NextToken;

  EmitEpilogue(Sym);

  if SmartLink and (Sym <> nil) and (Sym^.Level = 0) then
  begin
    CurrentBlock := PrevBlock;
    EmitI('endif');
  end;
end;

(**
 * Parses the main program. This includes automatic inclusion of the correct
 * system library (which needs its own "end." so we know when exactly the actual
 * program code starts).
 *)
procedure ParseProgram;
var
  Sym, Sym2: PSymbol;
begin
  OpenScope(False);
  RegisterAllBuiltIns;

  SetLibrary(HomeDir + '/rtl/helpers.lua');

  if Binary in [btCPM, btCPM3] then
    OpenInput(HomeDir + '/rtl/cpm.pas')
  else if Binary = btZX then
    OpenInput(HomeDir + '/rtl/zx.pas')
  else if Binary = btZX128 then
    OpenInput(HomeDir + '/rtl/zx128.pas')
  else if Binary = btAgon then
    OpenInput(HomeDir + '/rtl/agon.pas')
  else if Binary in [btMSX1, btMSX2] then
    OpenInput(HomeDir + '/rtl/msx.pas')
  else
    OpenInput(HomeDir + '/rtl/next.pas');

  NextToken;
  ParseDeclarations(nil);

  Expect(toEnd);
  NextToken;
  Expect(toPeriod);
  NextToken;

  LastBuiltIn := SymbolTable;

  Sym := Lookup('Version', LastBuiltIn, nil);
  if (Sym = nil) or (Sym^.Kind <> scConst) or (Sym^.Value <> Version) then
    Error('Compiler and RTL version mismatch. Please check --config.');

  Sym := Lookup('FileRec', LastBuiltIn, nil);
  if Sym <> nil then
  begin
    Sym2 := LookupBuiltInOrFail('File');
    Sym2^.Value := Sym^.Value;
  end;

  Sym := Lookup('TextRec', LastBuiltIn, nil);
  if Sym <> nil then
  begin
    Sym2 := LookupBuiltInOrFail('Text');
    Sym2^.Value := Sym^.Value;
  end;

  OpenScope(False);
  if Scanner.Token = toProgram then
  begin
    NextToken;
    Expect(toIdent);
    NextToken;
    Expect(toSemicolon);
    NextToken;
  end;
  parseBlock(nil);
  Expect(toPeriod);
(*
  EmitC('');
  Emit('globals', 'ds ' + IntToStr(Offset), 'Globals');
*)
  EmitStrings(nil);
  EmitC('');
  Emit('display', 'ds 16,0', 'Display');

  CloseScope(False);
  CloseScope(False);

  if CurrentOverlay <> 0 then
  begin
    EmitI('include "' + PosixToNative(HomeDir + '/rtl/overlays.asm"'));
    if Binary = btAgon then
      EmitI('include "' + PosixToNative(HomeDir + '/rtl/agonover.asm"'))
    else if UsesFileOverlays then
    begin
      if Binary = btMSX2 then
      begin
        EmitI('define MAPPER_OVERLAYS');
        Emit('OVR_COUNT', 'equ ' + IntToStr(CurrentOverlay), '');
        EmitI('include "' + PosixToNative(HomeDir + '/rtl/mapovr.asm"'));
      end;
      EmitI('include "' + PosixToNative(HomeDir + '/rtl/fileovr.asm"'));
      Emit('ovl_fcb', 'db 0,"' + OverlayFcbName + '"', 'FCB of overlay file');
      EmitI('ds 24,0');
    end;
  end;

  (* Overlays are known only now, and they may lower the end address. *)
  CheckAddresses;

  (* The RTL expects LIMIT to be exclusive, i.e. the initial stack pointer. *)
  Emit('LIMIT', '= $' + IntToHex(GetLimit + 1, 4), '');
end;

(**
 * Resets the compiler to its initial state, allowing for another compilation.
 *)
procedure ResetCompiler;
begin
  // Cannot use CloseScope because that might
  // trigger "unresolved forward" errors.
  while SymbolTable <> nil do
    FreeAndNilSymbol(SymbolTable);

  while Code <> nil do
    RemoveCode;

  C := #0;

  ErrorLine := 0;
  ErrorColumn := 0;
  Level := 0;
  Offset := 0;
  Scanner.Token := toNone;
  CurrentScope := nil;
  CurrentBlock := nil;
  BlockCount := 0;
  LastBuiltIn := nil;

  ClearStrings;
  ClearDefines;

  Source := nil;

  AbsCode := True;
  CheckBreak := False;
  IOMode := True;
  StackMode := False;

  CurrentOverlay := 0;
  Banked := False;
  Muted := 0;

  BDosFunc := nil;
  BDosHLFunc := nil;
  IfDefLevel := -1;
  ScannerMuted := False;
  CurrentBank := 0;
  NextLabel := 0;

  BinFile := '';
  AsmFile := '';
  ExitTarget := '';
end;

(**
 * Performs a build. All relevant information is assumed to be in the respective
 * global variables. The procedure does everything up to and including a
 * possible conversion to a specialized file format.
 *)
function Build: Integer;
var
  StartTime: Int64;
  Duration: Real;
  Res: Integer;
begin
  StartTime := GetMSCount;

  Res := 1;

  ResetCompiler;

  // WriteLn('[TotalAllocated=', GetHeapStatus.TotalAllocated, ']');

  AsmFile := ChangeExt(SrcFile, '.z80');

  if Binary in [btCPM, btCPM3, btMSX1, btMSX2] then
    // Shorten to 8.3 for CP/M. SrcFile is absolute, so this is safe.
    BinFile := ParentDir(SrcFile) + '/' + Copy(NameOnly(ChangeExt(SrcFile, '')), 1, 8) + '.com'
  else if Format in [tfBinary, tfPlus3Dos, tfMOSlet] then
    BinFile := ChangeExt(SrcFile, '.bin')
  else if Format = tfRunDir then
    BinFile := ChangeExt(SrcFile, '.run')
  else if Format = tfTape then
    BinFile := ChangeExt(SrcFile, '.tap')
  else if Format = tfSnapshot then
    BinFile := ChangeExt(SrcFile, '.sna');

  HasStoredState := True;

  try
    if FSize(SrcFile) = -1 then
      Error('File "' + PosixToNative(FRelative(SrcFile)) + '" not found');

    CheckAddresses;

    Res := 2;

    WriteLn('Compiling...');
    WriteLn('  ', PosixToNative(FRelative(SrcFile)),
            ' -> ', PosixToNative(FRelative(AsmFile)));

    OpenInput(SrcFile);
    OpenTarget(AsmFile);

    EmitHeader(HomeDir, SrcFile);  (* TODO Move this elsewhere. *)
    ParseProgram;
    EmitFooter(BinFile);           (* TODO Move this elsewhere. *)

    CloseTarget;
    while Source <> nil do CloseInput;

    Res := 3;

    WriteLn('Assembling...');
    WriteLn('  ', PosixToNative(FRelative(AsmFile)),
            ' -> ', PosixToNative(FRelative(BinFile)));
    WriteLn;

    if Binary = btZXN then
      Execute(SjAsmCmd,  '--zxnext --lst --syntax=abf --nologo --msg=err ''' + AsmFile + '''')
    else
      Execute(SjAsmCmd, '--lst --syntax=abf --nologo --msg=err ''' + AsmFile + '''');

    if DosError <> 0 then
      Error('Error ' + IntToStr(DosError) + ' starting assembler');
    if DosExitCode <> 0 then
      Error('Assembly failed (see output for details).');

    Duration := (GetMSCount - StartTime) / 1000.0;

    WriteLn;
    if Release then Write('Release') else Write('Debug');
    WriteLn(' build finished (', Duration:0:3, 's).');

    Res := 0;
  except
    on E: ECompileError do ;
  end;

  if Res = 2 then
  begin
    CloseTarget;
    while Source <> nil do CloseInput;
  end;

  if (Res <> 3) and not KeepInt then
  begin
    DeleteFile(AsmFile);
    DeleteFile(ChangeExt(AsmFile, '.lst'));
    DeleteFile(ChangeExt(AsmFile, '.ldr'));
  end;

  HasStoredState := False;
  Build := Res;
end;

(* --- Interactive Menu --- *)

const
  (**
   * Printable names of supported platforms. Must be aligned with TBinaryType.
   *)
  BinaryStr: array[TBinaryType] of String = ('CP/M 2.2', 'CP/M 3.0', 'ZX 48K', 'ZX 128K', 'ZX Next', 'Agon', 'MSX1', 'MSX2');

  (**
   * Printable names of supported formats. Must be aligned with TTargetFormat.
   *)
  FormatStr: array[TTargetFormat] of String = ('Raw binary', '+3DOS binary', 'Tape file', 'Snapshot', 'Runnable dir', 'MOSlet');

  (**
   * Yes/no strings. Why is this here and not in the IDE sestion?
   *)
  YesNoStr: array[Boolean] of String = ('No ', 'Yes');

  (**
   * Names of the CP/M terminals, indexed by UseVT100.
   *)
  TerminalStr: array[Boolean] of String = ('VT52 ', 'VT100');

var
  MainFile, WorkFile: String;

(**
 * Reads a key from console.
 *)
function GetKey: Char;
var
  C: Char;
  K: TKeyEvent;
begin
  InitKeyboard;
  WriteLn;
  Write('>');

  repeat
    K:=GetKeyEvent;
    K:=TranslateKeyEvent(K);
  until GetKeyEventFlags(K) = kbASCII;

  C := GetKeyEventChar(K);

  WriteLn(C);
  GetKey := C;
  DoneKeyboard;
end;

(**
 * Asks the user for a filename.
 *)
function GetFile(const S: String): String;
var
  T: String;
begin
  Write(S);
  ReadLn(T);
  if Length(T) <> 0 then
  begin
    if Pos('.', T) = 0 then T := T + '.pas';
    GetFile := FAbsolute(NativeToPosix(T));
  end;
end;


(**
 * Checks whether the given platform supports the given format.
 *)
function SupportsFormat(Binary: TBinaryType; Format: TTargetFormat): Boolean;
begin
  case Binary of
    btAgon:   SupportsFormat := Format in [tfBinary, tfMosLet];
    btCPM,
    btCPM3,
    btMSX1,
    btMSX2:   SupportsFormat := Format = tfBinary;
    btZX,
    btZX128:  SupportsFormat := Format in [tfBinary, tfPlus3Dos, tfTape, tfSnapshot];
    btZXN:    SupportsFormat := Format in [tfBinary, tfPlus3Dos, tfTape, tfRunDir];
  end;
end;

(**
 * Changes the current directory.
 *)
procedure DoDirectory;
var
  Dir: String;
begin
  Write('New directory: ');
  ReadLn(Dir);
  ChDir(Dir);
end;

(**
 * Changes the project's main file.
 *)
procedure DoMainFile;
begin
  MainFile := GetFile('Main file name: ');
end;

(**
 * Changes the current work file.
 *)
procedure DoWorkFile;
begin
  WorkFile := GetFile('Work file name: ');
end;

(**
 * Starts the editor. Asks for a file name, if necessary. Jumps to the error
 * line and column in case of a compile error.
 *)
procedure DoEdit(Error: Boolean);
var
  S: String;
begin
  if Error then
  begin
    if AltEditor then
      Execute(CodeCmd, '-g ''' + ErrorFile + ':' + IntToStr(ErrorLine) + ':' + IntToStr(ErrorColumn) + '''')
    else
      Execute(NanoCmd, '--minibar -Aicl --rcfile ''' + HomeDir + '/misc/pascal.nanorc'' +' + IntToStr(ErrorLine) + ',' + IntToStr(ErrorColumn) + ' ''' + ErrorFile + '''')
  end
  else
  begin
    if (WorkFile = '') and (MainFile = '') then DoWorkFile;

    if WorkFile <> '' then
      S := WorkFile
    else if MainFile <> '' then
      S := MainFile
    else
      Exit;

    if AltEditor then
      Execute(CodeCmd, '''' + S + '''')
    else
      Execute(NanoCmd, '--minibar -Aicl --rcfile ''' + HomeDir + '/misc/pascal.nanorc'' ''' + S + '''');
  end;
end;

(**
 * Starts a compilation. Asks for a file name if necessary. In case of an error
 * during the Pascal to Assembly translation opens the editor with the Pascal
 * file and jumps to the error position.
 *)
procedure DoCompile(Shift: Boolean);
begin
  if (WorkFile = '') and (MainFile = '') then DoWorkFile;

  if MainFile <> '' then
    SrcFile := MainFile
  else if WorkFile <> '' then
    SrcFile := WorkFile
  else
    Exit;

  if Build = 2 then
  begin
    if not AltEditor then
    begin
      WriteLn;
      Write('Press a key... ');
      GetKey;
    end;
    DoEdit(True);
  end
end;

(**
 * Runs a compiles program by invoking a suitable emulator for the current
 * target platform. Fast lets emulators that can run faster than real time
 * do so (Fuse, openMSX), which the self test uses for suites that don't need
 * real time.
 *)
procedure DoRun(Debug, Shift: Boolean; Log: String; Fast: Boolean);
const
  NullDev = {$ifdef windows} 'NUL' {$else} '/dev/null' {$endif};
  (* Silences hdfmonkey, which reports errors on stdout, for expected ones.
     Execute has no shell on Windows. *)
  Quiet = {$ifdef windows} '' {$else} ' >' + NullDev {$endif};
var
  Addr, Args, RunFile, S, OldDir: String;
  I: Integer;
  F: File;
  Head: array[0..2] of Byte;
begin
  if Length(BinFile) <> 0 then
  begin
    if Binary in [btCPM, btCPM3] then
    begin
      (* tnylpo's full-screen mode emulates a VT52. In line mode, VT100 codes
         go straight to the host's terminal, which understands them. *)
      if Shift and not UseVT100 then
        Args := '-soy -t @'
      else
        Args := '';

      if Log <> '' then
      begin
        Log := FAbsolute(Log);
        S := ChangeExt(Log, '.tny');
        StrToFile('printer file = "' + Log + '"', S);
        Args := Args + ' -f ''' + S + '''';
      end;

      Args := Args + ' ''' + NameOnly(BinFile) + '''';
      if StartParams <> '' then
        Args := Args + ' ' + StartParams;

      (* tnylpo maps the current directory to drive A:, so run the program
         from its own directory, where it finds its overlay files, too. *)
      GetDir(0, OldDir);
      ChDir(ParentDir(FAbsolute(BinFile)));

      if AltEditor then Write(#27'[40m');
      Execute(TnylpoCmd, Args);
      if AltEditor then Write(#27'[0m');

      ChDir(OldDir);

      if (Log <> '') and not KeepInt then DeleteFile(S);
    end
    else if Binary in [btMSX1, btMSX2] then
    begin
      (* openMSX shows the directory as a disk, with uppercase 8.3 names. *)
      S := MsxDisk + '/PASTA80.TMP';
      {$i-}
      MkDir(S);
      IOResult;
      {$i+}

      (* An aborted run may have left the user's AUTOEXEC.BAT in the backup.
         Put it back first, then start with an empty directory, since the
         virtual disk is only 720K. *)
      if FSize(S + '/AUTOEXEC.BAK') <> -1 then
        CopyFile(S + '/AUTOEXEC.BAK', MsxDisk + '/AUTOEXEC.BAT');
      CleanDir(S);

      RunFile := UpperStr(NameOnly(BinFile));
      CopyFile(BinFile, S + '/' + RunFile);

      (* The overlay files (.o00 etc.) of the program, if any. *)
      for I := 0 to CurrentOverlay - 1 do
      begin
        Addr := ChangeExt(BinFile, '.o' + Copy('0', Length(IntToStr(I)), 1) + IntToStr(I));
        CopyFile(Addr, S + '/' + UpperStr(NameOnly(Addr)));
      end;

      (* Back up the user's AUTOEXEC.BAT. *)
      if FSize(MsxDisk + '/AUTOEXEC.BAT') <> -1 then
        CopyFile(MsxDisk + '/AUTOEXEC.BAT', S + '/AUTOEXEC.BAK');

      if LoaderFile <> '' then
      begin
        (* StrFromFile separates lines with LF, but MSX-DOS wants CR LF. *)
        Addr := StrFromFile(LoaderFile);
        Args := '';
        for I := 1 to Length(Addr) do
          if Addr[I] = #10 then
            Args := Args + #13#10
          else
            Args := Args + Addr[I];
      end
      else
      begin
        Args := RunFile;
        if StartParams <> '' then
          Args := Args + ' ' + StartParams;
      end;

      StrToFile('CD \PASTA80.TMP'#13#10 + Args + #13, MsxDisk + '/AUTOEXEC.BAT');

      (* A write to port $2E quits, like the port $1F breakpoint for Fuse.
         Tcl braces instead of quotes, since Execute wraps it all in "". *)
      Args := '-diska ''' + PosixToNative(MsxDisk) + ''' ' + MsxArgs
        + ' -command ''debug set_watchpoint write_io 0x2e {} exit'''
        + ' -command ''set fullspeedwhenloading on'''
        + ' -command ''set throttle off''';

      (* Debug statements write to port $2F (always) or $2D (condition in
         L), and the default command of a watchpoint is "debug break". *)
      if Debug then
        Args := Args
          + ' -command ''debug set_watchpoint write_io 0x2f'''
          + ' -command ''debug set_watchpoint write_io 0x2d {[reg L] != 0}''';

      if Log <> '' then
        Args := Args
          + ' -command ''set printerlogfilename {' + PosixToNative(Log) + '}'''
          + ' -command ''plug printerport logger''';

      if not Fast then
      begin
        (* Boot at full speed, then throttle once our program starts. It
           begins with "jp __init" at $0100, like COMMAND2.COM does, so the
           jump target tells the two apart. Full speed when loading has to
           go then, too: the drive keeps spinning for a while after loading
           the program, and openMSX doesn't render frames meanwhile, so the
           screen would lag behind (e.g. when stopping at a breakpoint). *)
        Assign(F, BinFile);
        {$i-}
        Reset(F, 1);
        BlockRead(F, Head, 3);
        Close(F);
        {$i+}
        if IOResult = 0 then
          Args := Args + ' -command ''debug set_bp -once 0x0100'
            + ' {[peek16 0x0101] == 0x' + IntToHex(Head[1] + 256 * Head[2], 4) + '}'
            + ' {set throttle on; set fullspeedwhenloading off}''';
      end;

      Execute(OpenMsxCmd, Args);

      if FSize(S + '/AUTOEXEC.BAK') <> -1 then
      begin
        CopyFile(S + '/AUTOEXEC.BAK', MsxDisk + '/AUTOEXEC.BAT');
        DeleteFile(S + '/AUTOEXEC.BAK');
      end
      else
        DeleteFile(MsxDisk + '/AUTOEXEC.BAT');
    end
    else if Binary = btAgon then
    begin
      GetDir(0, S);
      ChDir(FabAgonDir);
      {$i-}
      MkDir('sdcard/pasta80.tmp');
      IOResult;
      {$i+}

      CopyFile(BinFile, 'sdcard/pasta80.tmp/' + NameOnly(BinFile));
      if CurrentOverlay <> 0 then
        CopyFile(ChangeExt(BinFile, '.ovr'), 'sdcard/pasta80.tmp/' + NameOnly(ChangeExt(BinFile, '.ovr')));

      (* Back up the user's autoexec.txt, unless an aborted run left one. *)
      if (FSize('sdcard/pasta80.tmp/autoexec.bak') = -1) and (FSize('sdcard/autoexec.txt') <> -1) then
        CopyFile('sdcard/autoexec.txt', 'sdcard/pasta80.tmp/autoexec.bak');

      if LoaderFile <> '' then
        Args := StrFromFile(LoaderFile)
      else
      begin
        (* Running "x" or "x.bin" by name would prefer /mos/x.bin, and MOS 2
           and 3 disagree on how to run from a subdirectory. *)
        if Format = tfMosLet then Addr := '0xb0000' else Addr := '0x40000';
        Args := 'load ' + NameOnly(BinFile) + ' ' + Addr + #13#10'run ' + Addr;
        if StartParams <> '' then
          Args := Args + ' ' + StartParams;
        if Log <> '' then
          Args := Args + #13#10'emulator_exit_success';
      end;

      StrToFile('cd /pasta80.tmp'#13#10 + Args, 'sdcard/autoexec.txt');

      Args := '';

      if Debug then Args := Args + ' -d';

      if Log <> '' then Args := Args + ' --printer-file ''' + Log + '''';

      Execute('./fab-agon-emulator', Args);

      if FSize('sdcard/pasta80.tmp/autoexec.bak') <> -1 then
      begin
        CopyFile('sdcard/pasta80.tmp/autoexec.bak', 'sdcard/autoexec.txt');
        DeleteFile('sdcard/pasta80.tmp/autoexec.bak');
      end
      else
        DeleteFile('sdcard/autoexec.txt');

      ChDir(S);
    end
    else if Binary in [btZX, btZX128] then
    begin
      Args := '';

      if Binary = btZX then
        Args := Args + '--machine=48'
      else
        Args := Args + '--machine=128';

      if Debug then
        Args := Args + ' --debugger-command=''' + StrFromFile(HomeDir + '/misc/fuse.brk') + #10 + StrFromFile(ChangeExt(BinFile, '.brk')) + ''''
      else
        Args := Args + ' --debugger-command=''' + StrFromFile(HomeDir + '/misc/fuse.brk') + '''';

      if Format = tfTape then
        Args := Args + ' --phantom-typist-mode=auto --tape=''' + BinFile + ''''
      else if Format = tfSnapshot then
        Args := Args + ' --snapshot=''' + BinFile + ''''
      else
      begin
        WriteLn('Tape or snapshot needed for Fuse.');
        Exit;
      end;

      if Log <> '' then Args := Args + ' --printer --textfile=''' + PosixToNative(Log) + '''';

      (* Fuse saves its settings when it quits, so whatever we pass here
         would stick and apply to the user's own sessions, too. The speed is
         always explicit, since older versions of PASTA/80 let a self test
         save 1000%. Fuse plays no sound at any speed other than 100%. *)
      Args := Args + ' --no-autosave-settings';

      if Fast then
        Args := Args + ' --speed=1000'
      else
        Args := Args + ' --speed=100';

      Execute(FuseCmd, Args);
    end
    else
    begin
      if (Format = tfTape) or (Format = tfRunDir) then
      begin
        RunFile := '/pasta80.tmp/' + NameOnly(BinFile);

        Execute(MonkeyCmd, 'mkdir ''' + ImagePath + ''' /pasta80.tmp' + Quiet);
        Execute(MonkeyCmd, 'put ''' + ImagePath + ''' ''' + BinFile + ''' /pasta80.tmp');

        (* Back up the user's autoexec.bas, unless an aborted run left one. *)
        Execute(MonkeyCmd, 'get ''' + ImagePath + ''' /pasta80.tmp/autoexec.bak autoexec.bak' + Quiet);
        if FSize('autoexec.bak') <= 0 then
        begin
          Execute(MonkeyCmd, 'get ''' + ImagePath + ''' /nextzxos/autoexec.bas autoexec.bak' + Quiet);
          if FSize('autoexec.bak') > 0 then
            Execute(MonkeyCmd, 'put ''' + ImagePath + ''' autoexec.bak /pasta80.tmp/autoexec.bak');
        end;

        if Format = tfRunDir then
          StrToFile('#autostart'#13'10 cd "' + RunFile + '"'#13'20 load "run.bas"'#13, 'lastrun.txt')
        else
          StrToFile('#autostart'#13'10.tapein "' + RunFile + '"'#13'20 load "t:"'#13'30 load ""'#13, 'lastrun.txt');

        Execute(MonkeyCmd, 'put ''' + ImagePath + ''' ''' + HomeDir + '/misc/autoexec.bas'' /nextzxos/autoexec.bas');
        Execute(MonkeyCmd, 'put ''' + ImagePath + ''' lastrun.txt /pasta80.tmp/lastrun.txt');

        Args := '-zxnext -r -nextrom -exit -mouse -printer';

        if Log <> '' then Args := Args + '=''' + Log + '''';

        Args := Args + ' -w2';

        if Debug then Args := Args + ' -brk';

        Args := Args + ' -mmc=''' + ImagePath + '''';

        Execute(CSpectCmd, Args);

        if FSize('autoexec.bak') > 0 then
        begin
          Execute(MonkeyCmd, 'put ''' + ImagePath + ''' autoexec.bak /nextzxos/autoexec.bas');
          Execute(MonkeyCmd, 'rm ''' + ImagePath + ''' /pasta80.tmp/autoexec.bak');
        end
        else
          Execute(MonkeyCmd, 'rm ''' + ImagePath + ''' /nextzxos/autoexec.bas' + Quiet);

        DeleteFile('autoexec.bak');
      end
      else
        WriteLn('Tape or runnable dir needed for CSpect.');
    end;
  end;
end;

(**
 * Runs a shell command without leaving interactive mode.
 *)
procedure DoShell;
var
  Cmd: String;
begin
  Write('Command: ');
  ReadLn(Cmd);

  {$ifdef windows}
  if Cmd = '' then
    Exec('cmd.exe', '')
  else
    Exec('cmd.exe', '-c "' + Cmd + '"');
  {$else}
  if Cmd = '' then
    Exec('/bin/bash', '')
  else
    Exec('/bin/bash', '-c "' + Cmd + '"');
  {$endif}
end;

(**
 * Lists files in the current directory that match a given pattern.
 *)
procedure DoFiles;
var
  Pattern, S: String;
  Dir: SearchRec;
  I: Integer;
begin
  Write('Mask: ');
  ReadLn(Pattern);
  WriteLn;

  {$ifdef windows}
  if Pattern = '' then Pattern := '*.*';
  {$else}
  if Pattern = '' then Pattern := '*';
  {$endif}

  I := 0;
  FindFirst(Pattern, Archive + Directory, Dir);
  while DosError = 0 do
  begin
    I := I + 1;
    if I = 4 then
    begin
      WriteLn;
      I := 0;
    end;

    S := Dir.Name;
    if Dir.Attr and Directory <> 0 then
      S := '[' + S + ']';
    Write(S + Space(19 - Length(S)) + ' ');
    FindNext(Dir);
  end;

  FindClose(Dir);
  WriteLn;
end;

(**
 * Translates a given string into a string with highlights for VT100. Basically,
 * any character following a ~ will be highlighted. Used for displaying menus.
 *)
function TermStr(S: String): String;
var
  T: String;
  I: Integer;
begin
  T := '';
  I := 1;
  while I <= Length(S) do
  begin
    C := S[I];
    if C = '~' then
    begin
      T := T + #27'[1m' + S[I + 1] + #27'[m';
      Inc(I);
    end
    else T := T + C;

    Inc(I);
  end;

  TermStr := T;
end;

(**
 * Shows the copyright header.
 *)
procedure Copyright(Ide: Boolean);
begin
  WriteLn('----------------------------------------');
  if Ide then
    WriteLn(#27'[1m', 'PASTA/80 Pascal System', #27'[m', 'Version ' + VersionStr:18)
  else
    WriteLn('PASTA/80 Pascal System', 'Version ' + VersionStr:18);

  if Binary = btZXN then
    WriteLn(BinaryStr[Binary] + ', Z80N':40)
  else if Binary = btAgon then
    WriteLn(BinaryStr[Binary] + ', eZ80':40)
  else
    WriteLn(BinaryStr[Binary] + ', Z80':40);
  WriteLn;
  WriteLn('Copyright (C) 2020-26 by  Joerg Pleumann');
  WriteLn('----------------------------------------');
  WriteLn;
end;

(**
 * Returns whether the start address is fixed for the current target.
 *)
function IsFixedOrigin: Boolean;
begin
  IsFixedOrigin := OriginRanges[Binary].Min = OriginRanges[Binary].Max;
end;

(**
 * Asks for a custom start or end address. Empty input resets it to the
 * default (-1). Anything that doesn't fit the target is silently ignored,
 * leaving the old value unchanged. A fixed start address isn't even asked for.
 *)
procedure DoAddress(IsStart: Boolean);
var
  S: String;
  I, Code: Integer;
begin
  if IsStart and IsFixedOrigin then Exit;

  if IsStart then Write('Start') else Write('End');
  Write(' address (empty = default): ');
  ReadLn(S);

  if S = '' then
    I := -1
  else
  begin
    Val(S, I, Code);
    if (Code <> 0) or (I < $0000) or (I > $FFFF) then Exit;
  end;

  if IsStart then
  begin
    if CheckRange(I, AddrLimit, False) = '' then AddrOrigin := I;
  end
  else
  begin
    if CheckRange(AddrOrigin, I, False) = '' then AddrLimit := I;
  end;
end;

(**
 * Resets custom addresses to their defaults if they no longer fit after the
 * target or format has been changed.
 *)
procedure FixAddresses;
begin
  if CheckRange(AddrOrigin, AddrLimit, False) <> '' then
  begin
    AddrOrigin := -1;
    AddrLimit := -1;
  end;
end;

(**
 * Implements the options menu of interactive mode, which is where the user can
 * select the target platform and change compiler switches.
 *)
procedure DoOptions;
var
  C: Char;
begin
  repeat
    Write(#27'[2J'#27'[H');

    Copyright(True);

    WriteLn(TermStr('Target ~machine     : '), BinaryStr[Binary]);
    WriteLn(TermStr('Output ~format      : '), FormatStr[Format]);
    if Binary in [btCPM, btCPM3] then
      WriteLn(TermStr('~Terminal type      : '), TerminalStr[UseVT100]);
    WriteLn;
    WriteLn(TermStr('~Peephole optimizer : '), YesNoStr[Optimize]);
    WriteLn(TermStr('~Dependency analysis: '), YesNoStr[SmartLink]);
    WriteLn;
    WriteLn(TermStr('~Release build      : '), YesNoStr[Release]);
    WriteLn;
    Write(TermStr('~Start address      : $'), IntToHex(GetOrigin, 4));
    if IsFixedOrigin then
      WriteLn(' (fixed)')
    else if AddrOrigin < 0 then
      WriteLn(' (default)')
    else
      WriteLn;
    Write(TermStr('~End address        : $'), IntToHex(GetLimit, 4));
    if AddrLimit < 0 then WriteLn(' (default)') else WriteLn;
    WriteLn;
    WriteLn(TermStr('~Back'));

    C := GetKey;
    case C of
      'm': begin
             if Binary = High(TBinaryType) then
               Binary := Low(TBinaryType)
             else
               Binary := Succ(Binary);

            if not SupportsFormat(Binary, Format) then Format := tfBinary;
            FixAddresses;
          end;

      'f': begin
             repeat
               if Format = High(TTargetFormat) then
                 Format := Low(TTargetFormat)
               else
                 Format := Succ(Format);
             until SupportsFormat(Binary, Format);
             FixAddresses;
           end;
      't': if Binary in [btCPM, btCPM3] then UseVT100 := not UseVT100;
      'p': Optimize := not Optimize;
      'd': SmartLink := not SmartLink;
      'r': Release := not Release;
      's': DoAddress(True);
      'e': DoAddress(False);
    end;
  until C = 'b';
end;

(**
 * Implements the main screen/menu of interactive mode.
 *)
procedure Interactive;
var
  C: Char;
  I: Integer;
begin
  while True do
  begin
    Write(#27'[2J'#27'[H');

    Copyright(True);

    WriteLn(TermStr('~Active directory: '), FExpand('.'));
    WriteLn;

    Write(TermStr('~Work file: '), PosixToNative(FRelative(WorkFile)));
    if WorkFile <> '' then
    begin
      I := FSize(WorkFile);
      if I = -1 then WriteLn(' (new file)') else WriteLn(' (', I, ' bytes)');
    end
    else WriteLn;

    Write(TermStr('~Main file: '), PosixToNative(FRelative(MainFile)));
    if MainFile <> '' then
    begin
      I := FSize(MainFile);
      if I = -1 then WriteLn(' (new file)') else WriteLn(' (', I, ' bytes)');
    end
    else WriteLn;

    WriteLn;
    WriteLn(TermStr('~Edit      ~Compile   ~Run       ~Debug'));
    WriteLn(TermStr('~Shell     ~Files     ~Options   ~Quit'));

    while True do
    begin
      C := GetKey;

      case C of
        'a': DoDirectory;
        'm': DoMainFile;
        'w': DoWorkFile;
        'e': DoEdit(False);
        'c', 'C': DoCompile(C = 'C');
        'r', 'R': DoRun(False, C = 'R', '', False);
        'd', 'D': DoRun(True, C = 'D', '', False);
        's': DoShell;
        'f': DoFiles;
        'o', 'O': begin DoOptions; Break; end;
        'q': begin WriteLn('Bye!'); WriteLn; Halt(0); end;
        else Break;
      end;
    end;
  end;
end;

(**
 * Runs the compiler's test suite for the chosen target. Requires emulator
 * and potentially other tools and images to be in place.
 *)
procedure SelfTest;
const
  (**
   * The name of our test suites (all under tests/*.pas).
   *)
  TestSuites: array[0..7] of String = (
    'core', 'heap', 'files', 'more', 'params', 'sound', 'overlays', 'errors'
  );

  (**
   * Which test suites do we need to run for which platform(s)?
   *)
  MandatoryFor: array[0..7] of set of TBinaryType = (
    [btAgon, btCPM, btMSX1, btMSX2, btZX128, btZXN],
    [btAgon, btCPM, btMSX1, btMSX2, btZX128, btZXN],
    [btAgon, btCPM, btMSX1, btMSX2,          btZXN],
    [btAgon, btCPM, btMSX1, btMSX2, btZX128, btZXN],
    [btAgon, btCPM, btMSX1, btMSX2                ],
    [btAgon,                        btZX128, btZXN],
    [btAgon, btCPM, btMSX1, btMSX2, btZX128, btZXN],
    [btAgon, btCPM, btMSX1, btMSX2, btZX128, btZXN]
  );

  (**
   * Whether a certain test needs overlays on a Spectrum. CP/M uses them for
   * the same suites, which exercises the file overlays. The overlays test
   * suite also uses them on the Agon (see below).
   *)
  NeedsOverlays: array[0..7] of Boolean = (
    True, False, True, False, False, False, True, True
  );

  (**
   * Whether a test suite has to run in real time, e.g. because its output
   * (sound) only works at normal speed. All others run as fast as the
   * emulator allows.
   *)
  RealTime: array[0..7] of Boolean = (
    False, False, False, False, False, True, False, False
  );

  (**
   * The output format to use for each target platform.
   *)
  FormatUsed: array[TBinaryType] of TTargetFormat = (
    tfBinary, tfBinary, tfTape, tfTape, tfTape, tfBinary, tfBinary, tfBinary
  );

  (**
   * Command line args. Only needed by params.pas. Multiple spaces intended.
   *)
  CmdLineArgs: array[0..7] of String = (
    '', '', '', '', 'TIC TAC     TOE', '', '', ''
  );

  (**
   * The loader to use for the errors.pas test suite per platform.
   *)
  LoaderUsed: array[TBinaryType] of String = (
    '', '', '', 'errors128.bas', 'errorsnext.bas', 'agonerrs.txt', 'msxerrs.bat', 'msxerrs.bat'
  );

  (**
   * The total number of expected tests per platform. Adjust for new tests.
   *)
  TotalTests: array[TBinaryType] of Integer = (
    1937, 0, 0, 1744, 1938, 1944, 1937, 1937
  );

  (**
   * Exit codes of the self test, continuing those of a normal build (1 is a
   * general error, 2 a compile error, 3 an assembly error). A failed build of
   * a test suite passes on the build's exit code.
   *)
  ExitToolFailed = 4;
  ExitTestsFailed = 5;

var
  I, J, PassCount, FailCount, PassTotal, FailTotal: Integer;
  S, Log: String;
  StartTime: Int64;
  Duration: Real;

  (**
   * Aborts the self test with the given message and exit code.
   *)
  procedure Fail(const Message: String; Code: Integer);
  begin
    WriteLn('*** Error: ', Message);
    WriteLn;
    Halt(Code);
  end;

  (**
   * Scans the log file of a normal test suite. Searches for passed and
   * failed assertions.
   *)
  procedure ScanNormal(FileName: String; var PassCount, FailCount: Integer);
  var
    T: Text;
    S: String;
    E: Integer;
  begin
    Assign(T, FileName);
    Reset(T);

    while not Eof(T) do
    begin
      ReadLn(T, S);

      if StartsWith(S, 'Passed assertions: ') then
        Val(TrimStr(Copy(S, 20, 255)), PassCount, E)
      else if StartsWith(S, 'Failed assertions: ') then
        Val(TrimStr(Copy(S, 20, 255)), FailCount, E);
    end;
    Close(T);
  end;

  (**
   * Scans the log file of the errors test suite. Searches for expectations
   * and the line immediately following them.
   *)
  procedure ScanErrors(FileName: String; var PassCount, FailCount: Integer);
  var
    T: Text;
    S, E: String;
    B: Boolean;
  begin
    Assign(T, FileName);
    Reset(T);

    B := False;

    while not Eof(T) do
    begin
      ReadLn(T, S);

      if B then
      begin
        if S = E then
          Inc(PassCount)
        else
          Inc(FailCount);

        B := False;
      end
      else if StartsWith(S, 'Expected output:') then
      begin
        B := True;
        E := TrimStr(Copy(S, 17, 255));
      end;
    end;
    Close(T);

    if B then Inc(FailCount);
  end;

begin
  StartTime := GetMSCount;

  UsePrinter := True;

  for I := Low(TestSuites) to High(TestSuites) do
  begin
    if Binary in MandatoryFor[I] then
    begin
      SrcFile := FAbsolute('tests/' + TestSuites[I] + '.pas');
      Log := FAbsolute('tests/' + TestSuites[I]) + '.log';
      Overlays := NeedsOverlays[I] and (UsesFileOverlays or (Binary in [btZX128, btZXN])
        or ((TestSuites[I] = 'overlays') and (Binary = btAgon)));
      Format := FormatUsed[Binary];
      if (TestSuites[I] = 'errors') and (LoaderUsed[Binary] <> '') then
        LoaderFile := HomeDir + '/misc/' + LoaderUsed[Binary]
      else
        LoaderFile := '';

      StartParams := CmdLineArgs[I];

      J := Build;
      if J <> 0 then
        Fail('Build of ' + TestSuites[I] + ' failed for ' + BinaryStr[Binary], J);

      DeleteFile(Log);
      WriteLn;
      WriteLn('Running...');

      if (TestSuites[I] = 'errors') and (Binary = btCPM) then
        for J := 1 to 34 do
        begin
          StartParams := IntToStr(J);
          DoRun(False, False, Log, not RealTime[I]);
        end
      else
        DoRun(False, False, Log, not RealTime[I]);

      if ExecuteFailed then
        Fail('Emulator for ' + TestSuites[I] + ' could not be started', ExitToolFailed);

      if FSize(Log) <= 0 then
        Fail('No output from ' + TestSuites[I] + ' on ' + BinaryStr[Binary], ExitToolFailed);

      WriteLn;
    end;
  end;

  WriteLn('======================================');
  WriteLn('Results of PASTA/80 version ', VersionStr, ' tests');
  WriteLn('======================================');

  WriteLn;
  S := {$I %FPCTARGETOS%} + ' (' + {$I %FPCTARGETCPU%} + ') ---> ' + BinaryStr[Binary];
  WriteLn('':(38 - Length(S)) div 2, S);

  PassTotal := 0;
  FailTotal := 0;

  WriteLn;
  WriteLn('Tests':8, 'Passed':10, 'Failed':10, 'Total':10);
  WriteLn('--------  --------  --------  --------');
  for I := Low(TestSuites) to High(TestSuites) do
  begin
    if Binary in MandatoryFor[I] then
    begin
      Log := FAbsolute('tests/' + TestSuites[I]) + '.log';
      PassCount := 0;
      FailCount := 0;
      if TestSuites[I] = 'errors' then
        ScanErrors(Log, PassCount, FailCount)
      else
        ScanNormal(Log, PassCount, FailCount);

      if PassCount + FailCount = 0 then
        WriteLn(TestSuites[I]:8, '???':10, '???':10, '???':10)
      else
        WriteLn(TestSuites[I]:8, PassCount:10, FailCount:10, PassCount + FailCount:10);

      Inc(PassTotal, PassCount);
      Inc(FailTotal, FailCount);
    end
    else
      WriteLn(TestSuites[I]:8, 'n/a':10, 'n/a':10, 'n/a':10);
  end;

  WriteLn('--------  --------  --------  --------');
  WriteLn('Total':8, PassTotal:10, FailTotal:10, PassTotal + FailTotal:10);
  WriteLn;

  if PassTotal + FailTotal <> TotalTests[Binary] then
  begin
    WriteLn('Wrong number of tests (', TotalTests[Binary], ' expected)!');
    WriteLn;
    FailTotal := 9999;
  end;

  Duration := (GetMSCount - StartTime) / 1000.0;

  Write('':14);
  if FailTotal = 0 then
    WriteLn(#27'[1;30;42m   PASS   '#27'[0m')
  else
    WriteLn(#27'[1;37;41m   FAIL   '#27'[0m');
  WriteLn;

  WriteLn('Tests finished (', Duration:0:3, 's).');
  WriteLn;

  if FailTotal <> 0 then Halt(ExitTestsFailed);
end;

(**
 * Process command-line parameters and, ultimately, either start a build or
 * enter interactive mode.
 *)
procedure Parameters;
var
  Ide, Tests: Boolean;
  I, Code: Integer;
begin
  if ParamCount = 0 then
  begin
    Copyright(False);

    WriteLn('Usage:');
    WriteLn('  pasta80 { <option> } <input>');
    WriteLn;
    WriteLn('Options:');
    WriteLn('  --cpm[2]       sets target to CP/M 2.2 and later (default)');
    WriteLn('  --cpm3         sets target to CP/M 3 (aka CP/M Plus)');
    WriteLn('  --[zx]48       sets target to ZX Spectrum 48K');
    WriteLn('  --[zx]128      sets target to ZX Spectrum 128K');
    WriteLn('  --[zx]next     sets target to ZX Spectrum Next');
    WriteLn('  --agon         sets target to Agon Light/Console8');
    WriteLn('  --msx[1]       sets target to MSX with MSX-DOS 1');
    WriteLn('  --msx2         sets target to MSX2 with MSX-DOS 2');
    WriteLn;
    WriteLn('  --bin          generates raw binary file (default)');
    WriteLn('  --3dos         generates binary with +3DOS header');
    WriteLn('  --tap[e]       generates .tap file with loader');
    WriteLn('  --sna[pshot]   generates .sna snapshot file');
    WriteLn('  --dir          generates .run runnable directory');
    WriteLn('  --mos[let]     generates Agon MOSlet');
    WriteLn;
    WriteLn('  --loader <fn>  uses <fn> as BASIC loader (ZX, .tap and .run)');
    WriteLn('  --start <addr> sets start address of program');
    WriteLn('  --end <addr>   sets end address of program (= top of stack)');
    WriteLn;
    WriteLn('  --release      ignores assertions and breakpoints');
    WriteLn('  --keep[int]    keeps intermediate assembly files');
    WriteLn('  --printer      redirects screen output to printer');
    WriteLn('  --vt52         uses VT52 terminal control codes (CP/M, default)');
    WriteLn('  --vt100        uses VT100/ANSI terminal control codes (CP/M)');
    WriteLn;
    WriteLn('  --[no-]opt     controls peephole optimizations (on by default)');
    WriteLn('  --[no-]dep     controls dependency analysis (on by default)');
    WriteLn('  --[no-]ovr     controls overlays (128K/Next/Agon, on by default)');
    WriteLn;
    WriteLn('  --ide          starts interactive mode');
    WriteLn('  --config       shows (and checks) the configuration');
    WriteLn('  --version      shows just the version number');
    WriteLn('  --selftest     runs the compiler''s test suite (for a target)');
    WriteLn;
    Halt(1);
  end;

  Ide := False;
  Tests := False;

  I := 1;
  SrcFile := ParamStr(I);
  while Copy(SrcFile, 1, 2) = '--' do
  begin
    if (SrcFile = '--cpm') or (SrcFile = '--cpm2') then
      Binary := btCPM
    else if SrcFile = '--cpm3' then
      Binary := btCPM3
    else if (SrcFile = '--zx48') or (SrcFile = '--48') then
      Binary := btZX
    else if (SrcFile = '--zx128') or (SrcFile = '--128') then
      Binary := btZX128
    else if (SrcFile = '--zxnext') or (SrcFile = '--next') then
      Binary := btZXN
    else if SrcFile = '--agon' then
      Binary := btAgon
    else if (SrcFile = '--msx1') or (SrcFile = '--msx') then
      Binary := btMSX1
    else if SrcFile = '--msx2' then
      Binary := btMSX2
    else if SrcFile = '--bin' then
      Format := tfBinary
    else if (SrcFile = '--mos') or (SrcFile = '--moslet') then
      Format := tfMosLet
    else if SrcFile = '--3dos' then
      Format := tfPlus3Dos
    else if SrcFile = '--dir' then
      Format := tfRunDir
    else if (SrcFile = '--tap') or (SrcFile = '--tape') then
      Format := tfTape
    else if (SrcFile = '--sna') or (SrcFile = '--snapshot') then
      Format := tfSnapshot
    else if (SrcFile = '--ovr') or (SrcFile = '--no-ovr') then
      Overlays := SrcFile = '--ovr'
    else if (SrcFile = '--opt') or (SrcFile = '--no-opt') then
      Optimize := SrcFile = '--opt'
    else if (SrcFile = '--dep') or (SrcFile = '--no-dep') then
      SmartLink := SrcFile = '--dep'
    else if SrcFile = '--release' then
      Release := True
    else if (SrcFile = '--keepint') or (SrcFile = '--keep') then
      KeepInt := True
    else if SrcFile = '--printer' then
      UsePrinter := True
    else if (SrcFile = '--vt52') or (SrcFile = '--vt100') then
      UseVT100 := SrcFile = '--vt100'
    else if SrcFile = '--loader' then
    begin
      I := I + 1;

      if (ParamStr(I) = '') or (Copy(ParamStr(I), 1, 2) = '--') then
        Error('Missing file name after --loader');

      LoaderFile := FAbsolute(NativeToPosix(ParamStr(I)));

      if FSize(LoaderFile) = -1 then
        Error('Loader "' + PosixToNative(FRelative(LoaderFile)) + '" not found');
    end
    else if SrcFile = '--start' then
    begin
      I := I + 1;

      (* Only the syntax is checked here. The range depends on the target and
         is checked when compiling, see CheckAddresses. *)
      Val(ParamStr(I), AddrOrigin, Code);
      if (ParamStr(I) = '') or (Code <> 0) or (AddrOrigin < $0000) or (AddrOrigin > $FFFF) then
        Error('Missing or invalid address after --start');
    end
    else if SrcFile = '--end' then
    begin
      I := I + 1;

      Val(ParamStr(I), AddrLimit, Code);
      if (ParamStr(I) = '') or (Code <> 0) or (AddrLimit < $0000) or (AddrLimit > $FFFF) then
        Error('Missing or invalid address after --end');
    end
    else if SrcFile = '--ide' then
      Ide := True
    else if SrcFile = '--selftest' then
      Tests := True
    else
      Error('Invalid option: ' + SrcFile);

    I := I + 1;
    SrcFile := ParamStr(I);
  end;

  if SrcFile = '' then
  begin
    if not Ide and not Tests then Error('No input file');
  end
  else
  begin
    SrcFile := FAbsolute(NativeToPosix(SrcFile));
    if Pos('.', SrcFile) = 0 then SrcFile := SrcFile + '.pas';
    AsmFile := ChangeExt(SrcFile, '.z80');
  end;

  if not SupportsFormat(Binary, Format) then
    Error(FormatStr[Format] + ' format not supported by ' + BinaryStr[Binary] + '.');

  if LoaderFile <> '' then
  begin
    if not (Binary in [btZX, btZX128, btZXN]) then
      Error('Loader not supported by ' + BinaryStr[Binary] + '.');

    if not (Format in [tfTape, tfRunDir]) then
      Error('Loader not used for ' + FormatStr[Format] + '.');

    if not IsBasicLoader(LoaderFile) then
      Error('Loader must be a BASIC program with +3DOS header.');
  end;

  if UseVT100 and not (Binary in [btCPM, btCPM3]) then
    Error('VT100 terminal not supported by ' + BinaryStr[Binary] + '.');

  (* Target and format are known only now, since options come in any order.
     Overlays aren't known yet, they are checked again when compiling. *)
  CheckAddresses;

  if Tests and (Binary = btZX) then
    Error('Tests too large for 48K Spectrum. Please use 128K instead.');

  (* tnylpo, our CP/M emulator, is a CP/M 2.2. *)
  if Tests and (Binary = btCPM3) then
    Error('Tests not available for CP/M 3. Please use CP/M instead.');

  if Ide then
  begin
    if SrcFile <> '' then WorkFile := SrcFile;
    Interactive;
  end
  else if Tests then
    SelfTest
  else
  begin
    Copyright(False);
    I := Build;
    WriteLn;
    Halt(I);
  end;
end;

(* -------------------------------------------------------------------------- *)
(* --- Main program --------------------------------------------------------- *)
(* -------------------------------------------------------------------------- *)

begin
  if ParamStr(1) = '--version' then
  begin
    WriteLn(VersionStr);
    Halt;
  end;

  LoadConfig;

  if ParamStr(1) = '--config' then
  begin
    Copyright(False);
    Doctor;
    Halt;
  end;

  Parameters;
end.

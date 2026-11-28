<p align="center"><a href="../README.md">Compiler Manual</a> | Library Reference</p>

![Logo](images/logo.jpg)

# PASTA/80 Library Reference

This reference describes all constants, types, variables, procedures and functions of the PASTA/80 run-time library. Platform-specific symbols carry the appropriate tag:

| Tag | Platform |
|-----|----------|
| **[All]** | Included on every target platform. |
| **[CPM]** | CP/M 2.2 and CP/M 3 (`--cpm` and `--cpm3`) |
| **[ZX48]** | ZX Spectrum 48K, 128K and Next |
| **[ZX128]** | ZX Spectrum 128K only |
| **[ZXNext]** | ZX Spectrum Next only |
| **[Agon]** | Agon / Console8 |
| **[MSX]** | MSX with MSX-DOS 1/2 or Nextor |

Note that * indicates "magic" symbols built into the compiler that are not defined in any `.pas` source file.

---

## Constants

| Name | Type | Value | Platform | Description |
|------|------|-------|----------|-------------|
| `False` | `Boolean` | `0` | [All*] | Boolean value "false". |
| `True` | `Boolean` | `1` | [All*] | Boolean value "true". |
| `MaxInt` | `Integer` | `32767` | [All] | Largest representable `Integer` value. |
| `MinInt` | `Integer` | `-32768` | [All] | Smallest representable `Integer` value. |
| `Black` | `Integer` | Depends | [All] | Color constant black. CP/M, ZX and Agon: `0`; MSX: `1`. |
| `Blue` | `Integer` | Depends | [All] | Color constant blue. CP/M and ZX: `1`; Agon: `4`; MSX: `5`. |
| `Red` | `Integer` | Depends | [All] | Color constant red. CP/M and ZX: `2`; Agon: `1`; MSX: `8`. |
| `Magenta` | `Integer` | Depends | [All] | Color constant magenta. CP/M and ZX: `3`; Agon: `5`; MSX: `13`. |
| `Green` | `Integer` | Depends | [All] | Color constant green. CP/M and ZX: `4`; Agon: `2`; MSX: `2`. |
| `Cyan` | `Integer` | Depends | [All] | Color constant cyan. CP/M and ZX: `5`; Agon: `6`; MSX: `7`. |
| `Yellow` | `Integer` | Depends | [All] | Color constant yellow. CP/M and ZX: `6`; Agon: `3`; MSX: `11`. |
| `White` | `Integer` | Depends | [All] | Color constant white. CP/M, ZX and Agon: `7`; MSX: `15`. |
| `LineBreak` | `String` | Depends | [All] | Line-break convention. ZX: `#13`; CP/M, MSX and Agon: `#13#10`. |

---

## Types

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Integer` | [All*] | Signed 16-bit integer (`-32768`..`32767`). |
| `Boolean` | [All*] | Boolean type; enumeration with values `False` and `True`. |
| `Char` | [All*] | 8-bit character (`#0`..`#255`). |
| `Byte` | [All*] | Unsigned 8-bit integer (`0`..`255`). |
| `String` | [All*] | Pascal string; a length byte followed by up to 255 characters. |
| `Real` | [All*] | 6-byte floating-point number in Turbo Pascal format. |
| `Pointer` | [All*] | Untyped 16-bit pointer. |
| `File` | [All*] | Untyped file. |
| `Text` | [All*] | Text file. |

---

## Variables

| Signature | Platform | Description |
|-----------|----------|-------------|
| `BufLen: Byte` | [All] | Specifies the maximum input length of the next `Read[Ln]`. Defaults to 126 and resets to that value after each input. |
| `ExitCode: Integer` | [All] | Sets the process exit code. Also set by `Halt(N)`. On Agon it becomes the process return code; on ZX machines it becomes the value of the `BC` register pair when returning to BASIC. |
| `Mem[I: Integer]: Byte` | [All*] | Byte-addressable read/write access to the entire Z80 address space. |
| `Port[I: Integer]: Byte` | [All*] | Byte-addressable read/write access to the Z80 I/O address space. |
| `AssertPassed: Integer` | [All] | Counts the number of `Assert` calls that passed. |
| `AssertFailed: Integer` | [All] | Counts the number of `Assert` calls that failed. |

---

## Procedures

### System Procedures

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Assert(B: Boolean)` | [All*] | Evaluates `B`. If the assertion fails, the source file and line number are printed and `AssertFailed` is incremented; otherwise `AssertPassed` is incremented. The program continues in either case. In release mode the code is removed entirely. |
| `Debug` | [All*] | Sets a debugger breakpoint (platform-specific encoding). Optional form: `Debug(B: Boolean)` sets the breakpoint only when `B` is true. In release mode these are removed entirely. |
| `Break` | [All*] | Exits the innermost `for`, `while` or `repeat` loop. |
| `Continue` | [All*] | Jumps to the next iteration of the innermost loop. |
| `Exit` | [All*] | Leaves the current procedure or function. In functions also usable as `Exit(Value)` to return a value. |
| `Halt` | [All*] | Terminates the program. Optional form: `Halt(ExitCode: Byte)`. |
| `New(var P: Pointer)` | [All*] | Allocates heap memory for the type that `P` points to and stores the address in `P`. |
| `Dispose(P: Pointer)` | [All*] | Frees the memory pointed to by `P` and returns it to the heap. |
| `Inc(var V [; N: Integer])` | [All*] | Increments `V` by 1 or by `N`. Valid for `Integer`, `Byte`, `Char`, enumeration and `Pointer` types; for pointers, the size of the pointed-to element is taken into account (like in C). |
| `Dec(var V [; N: Integer])` | [All*] | Decrements `V` by 1 or by `N`. Valid for `Integer`, `Byte`, `Char`, enumeration and `Pointer` types; for pointers, the size of the pointed-to element is taken into account (like in C). |
| `Val(S: String; var Scalar [; var E: Integer])` | [All*] | Converts the string `S` to a number or enumeration value. `E` is 0 on success, otherwise the error position. Note that E is an optional parameter. When omitted, any value of S that cannot be converted to the target data type will terminate the program. |
| `Str(N: Scalar; var S: String)` | [All*] | Converts `N` to a string and stores the result in `S`. Optional format specifiers: `Str(N:Width, S)` or `Str(N:Width:Decimals, S)`. |
| `Include(var S: Set; E: Element)` | [All*] | Adds element `E` to set `S`. |
| `Exclude(var S: Set; E: Element)` | [All*] | Removes element `E` from set `S`. |
| `FillChar(var Dest; Length: Integer; Data)` | [All*] | Fills `Length` bytes starting at `Dest` with the value `Data`. |
| `Move(var Source, Dest; Count: Integer)` | [All] | Copies `Count` bytes from `Source` to `Dest`. |
| `GetMem(var P: Pointer; Size: Integer)` | [All] | Low-level heap allocation: reserves `Size` bytes and stores the address in `P`. |
| `FreeMem(P: Pointer; Size: Integer)` | [All] | Low-level heap deallocation: returns `Size` bytes at address `P` to the free list. |
| `DefragMem` | [All] | Merges all free blocks that are adjacent in memory, undoing fragmentation caused by `GetMem`/`FreeMem`/`New`/`Dispose`. Not called automatically (to keep allocation/deallocation fast); call it explicitly when needed. |
| `Randomize` | [All] | Seeds the random-number generator from the Z80 R register. |

### Input / Output

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Read(...)` | [All*] | Reads values from the console or from an open file. Syntax: `Read(Var)` or `Read(TextFile, Var1, Var2, ...)`. |
| `ReadLn(...)` | [All*] | Like `Read`, but discards the rest of the input line after reading. |
| `Write(...)` | [All*] | Writes values to the console or to an open file. Supports format specifiers: `Write(Value:Width)` and `Write(Value:Width:Decimals)`. |
| `WriteLn(...)` | [All*] | Like `Write`, but appends a line break afterwards. |

Note that `Read` and `ReadLn` will trigger I/O errors if the textual
input cannot be converted to the desired data type (e.g. "xyz" for an
`Integer` variable). This is also the case for empty lines, which would
simply be ignored and leave the variable untouched in Turbo Pascal 3.
Use the {$i} compiler directive to handle these error cases gracefully.

On CP/M 3 and MSX, console input uses the line editor of the operating
system (BDOS function 10), so the editing keys are those of the system.
Ctrl-C at the start of a line ends the program, like Turbo Pascal 3 does
in its default {$c+} mode. On CP/M 2.2, `ReadLn` has its own line editor
that reads through the BIOS, like Turbo Pascal 3: Backspace and Delete
remove the last character, Ctrl-C ends the program (anywhere in the
line), and input beyond the buffer size is ignored. The {$c-} directive
is not supported.

### File Operations

Note: Unless noted otherwise, `F` can be either an untyped `File`, a typed `file of`, or a `Text` file.

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Assign(var F; Name: String)` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Associates the file variable `F` with the file name `Name`. |
| `Reset(var F)` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Opens file `F` for reading (and for writing in the case of untyped files). |
| `Rewrite(var F)` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Creates or truncates file `F` and opens it for writing. |
| `Append(var F)` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Opens file `F` for appending at the end. |
| `Close(var F)` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Closes file `F` and flushes any pending buffer data. |
| `Flush(var F)` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Writes any pending buffer data of file `F` to the medium. |
| `Seek(var F; I: Integer)` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Sets the current position in typed or untyped file `F` to the record at index `I`. |
| `Erase(var F)` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Deletes the file associated with file variable `F` from the storage medium. |
| `Rename(var F; NewName: String)` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Renames the file associated with file variable `F` to `NewName`. |
| `BlockRead(var F: File; var Buf; Count: Integer [; var Actual: Integer])` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Reads `Count` 128-byte blocks from untyped file `F` into `Buf`. The optional `Actual` receives the number actually read. |
| `BlockWrite(var F: File; var Buf; Count: Integer [; var Actual: Integer])` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Writes `Count` 128-byte blocks from `Buf` to untyped file `F`. |

### Screen and Cursor

| Signature | Platform | Description |
|-----------|----------|-------------|
| `ClrScr` | [All] | Clears the screen using the most recently set foreground and background attributes. |
| `GotoXY(X, Y: Integer)` | [All] | Moves the cursor to column `X` (1-based) and row `Y` (1-based). |
| `TextColor(Color: Integer)` | [All] | Sets the foreground color. Possible values depend on target and screen mode. Symbolic constants exist. On MSX the color applies to the whole screen. |
| `TextBackground(Color: Integer)` | [All] | Sets the background color. Possible values depend on target and screen mode. Symbolic constants exist. On MSX the color applies to the whole screen. |
| `CursorOn` | [All] | Shows the cursor. No-op on ZX. |
| `CursorOff` | [All] | Hides the cursor. No-op on ZX. |
| `ClrEol` | [CPM] [MSX] [Agon] | Clears from the cursor to the end of the current line. |
| `ClrEos` | [CPM] [MSX] [Agon] | Clears from the cursor to the end of the screen. |
| `InsLine` | [CPM] [MSX] [Agon] | Inserts a blank line at the cursor position and scrolls everything below down. |
| `DelLine` | [CPM] [MSX] [Agon] | Deletes the line at the cursor position and scrolls everything below up. |
| `HighVideo` | [CPM] [MSX] [Agon] | Switches to high-intensity / reverse video. No-op on MSX. |
| `LowVideo` | [CPM] [MSX] [Agon] | Switches to low-intensity video. No-op on MSX. |
| `NormVideo` | [CPM] [MSX] [Agon] | Restores normal video intensity. No-op on MSX. |
| `InverseOn` | [CPM] [MSX] [Agon] | Activates inverse (reverse) video display. No-op on MSX. |
| `InverseOff` | [CPM] [MSX] [Agon] | Deactivates inverse video display. No-op on MSX. |
| `Border(Color: Integer)` | [ZX48] | Sets the border color (0..7). |
| `SetGraphMode(Mode: Integer)` | [Agon] | Sets the graphics and text screen mode for Agon. |
| `SetScreenWidth(Width: Integer)` | [MSX] | Sets the screen width in characters (1..40, or 1..80 for the `--msx2` target on an MSX2 or newer), like the `WIDTH` or `MODE` command. Clears the screen. The width is not restored when the program ends. |

### Graphics

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Plot(X, Y: Byte)` | [ZX48] [Agon] | Sets a pixel at coordinates `(X, Y)`. The origin (0, 0) is in the upper-left corner. On Agon, `X` and `Y` are of type `Integer`. |
| `Draw(DX, DY: Integer)` | [ZX48] [Agon] | Draws a line from the last plot position by the relative offset `(DX, DY)`. |
| `Circle(CX, CY, Radius: Integer)` | [ZX48] [Agon] | Draws a circle with center `(CX, CY)` and the given radius. |
| `FloodFill(X, Y: Integer)` | [ZX48] [Agon] | Performs a recursive flood-fill operation starting at `(X, Y)`. Agon requires VDP 2.16.0+ for this function.|
| `SetColor(Color: Integer)` | [Agon] | Sets the graphics plot color (range depends on screen mode). |

### Sound

| Signature | Platform | Description |
|-----------|----------|-------------|
| `SoundMs(Frequency, Duration: Integer)` | [ZX48] | Plays a tone at the given frequency (Hz) for the given duration (ms). Synchronous; requires CPU speed 3.5 MHz. |
| `Sound(Frequency: Integer)` | [Agon] | Plays a tone at the given frequency (Hz) continuously in the background until a different Sound frequency is specified or until NoSound. Uses a separate channel to Beep. |
| `NoSound` | [Agon] | Stops the current sound. |
| `Beep(Duration: Real; Pitch: Integer)` | [ZX48] [Agon] | Plays a note. `Duration` is in seconds; `Pitch` is the piano key number relative to middle C (0 = middle C, like MIDI note 60). Synchronous. |

### Timing

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Delay(Duration: Integer)` | [ZX48] [CPM] [MSX] [Agon] | Waits approximately `Duration` milliseconds. On the ZX Spectrum the resolution is a multiple of 20 ms (50 Hz interrupt). On the Agon approximately 17 ms (60 Hz refresh). On MSX 20 ms or 16.7 ms, depending on the video frequency. Does not work when interrupts are disabled. On CP/M 3 the resolution is 20 ms (BDOS function 141). On CP/M 2.2 it is a busy loop that assumes a 4 MHz Z80, like in Turbo Pascal 3. |

### Memory Management (ZX Spectrum 128K / Next)

| Signature | Platform | Description |
|-----------|----------|-------------|
| `SelectBank(Bank: Byte)` | [ZX128] | Pages 128K RAM bank `Bank` into the slot at `$C000`. |
| `SetMemPage(Slot, Page: Byte)` | [ZXNext] | Maps memory page `Page` to 8K slot `Slot` (0..7). Pages range from 0..111 (1 MB RAM) or 0..223 (2 MB RAM). |

### Next Registers

| Signature | Platform | Description |
|-----------|----------|-------------|
| `SetNextReg(Number, Value: Byte)` | [ZXNext] | Writes `Value` to ZX Spectrum Next register `Number`. |
| `SetCpuSpeed(Value: Integer)` | [ZXNext] | Sets the CPU speed: 0 = 3.5 MHz, 1 = 7 MHz, 2 = 14 MHz, 3 = 28 MHz. |

### esxDOS / MOS (Low Level)

| Signature | Platform | Description |
|-----------|----------|-------------|
| `EsxDos(I: Integer; var R: Registers): Byte` | [ZXNext] | Executes esxDOS call number `I`. Arguments and return values are passed via the `Registers` structure. |
| `MOSAPI(I: Integer; var R: Registers): Byte` | [Agon] | Executes MOS API call number `I`. |

### String Operations

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Delete(var S: String; Start, Count: Integer)` | [All*] | Deletes `Count` characters from string `S` starting at position `Start` (1-based). |
| `Insert(S: String; var T: String; Start: Integer)` | [All*] | Inserts string `S` into string `T` at position `Start`. |

### Agon OS Interface

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Exec(Command, Params: String)` | [Agon] | TP4+ procedure to execute the command `Command` using the `Params` as parameters. Parameters may be empty/blank. Result is returned in `DosExitCode`. Will only work with built-in MOS commands and MOSlets - i.e. executables that run from `$B0000`. Other bin files will crash or not return. No checking is performed for load location as this needs to be done manually. |

---

## Functions

### Mathematical Functions

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Abs(I: Integer): Integer` | [All*] | Returns the absolute value of an integer. |
| `Abs(R: Real): Real` | [All*] | Returns the absolute value of a real number. |
| `ArcTan(R: Real): Real` | [All] | Arctangent of `R` (result in radians). |
| `Cos(R: Real): Real` | [All] | Cosine of `R` (radians). |
| `Exp(R: Real): Real` | [All] | Exponential function e^R. |
| `Frac(R: Real): Real` | [All] | Fractional part of `R`. |
| `Int(R: Real): Real` | [All] | Integer part of `R` (returned as `Real`). |
| `Ln(R: Real): Real` | [All] | Natural logarithm of `R`. |
| `Log(R: Real): Real` | [All] | Common logarithm (base 10) of `R`. |
| `Sin(R: Real): Real` | [All] | Sine of `R` (radians). |
| `Sqr(R: Real): Real` | [All] | Square of `R` (R²). |
| `Sqrt(R: Real): Real` | [All] | Square root of `R`. |
| `Tan(R: Real): Real` | [All] | Tangent of `R` (radians). |
| `Pi: Real` | [All] | Returns the constant π. |
| `MaxReal: Real` | [All] | Returns the largest representable floating-point number. |
| `MinReal: Real` | [All] | Returns the smallest representable floating-point number (largest negative value). |
| `Random(Range: Integer): Integer` | [All*] | Returns a pseudo-random integer in the range 0..`Range` (upper end exclusive). |
| `Random: Real` | [All*] | Returns a uniformly distributed pseudo-random real number in the range 0.0..1.0 (upper end exclusive). |
| `Round(R: Real): Integer` | [All] | Rounds `R` to the nearest integer and returns it as `Integer`. |
| `Trunc(R: Real): Integer` | [All] | Truncates the fractional part of `R` (towards zero) and returns the result as `Integer`. |

### Ordinal Functions

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Odd(Ordinal): Boolean` | [All*] | Returns `True` if the ordinal value is odd. |
| `Even(Ordinal): Boolean` | [All*] | Returns `True` if the ordinal value is even. |
| `Ord(Ordinal): Integer` | [All*] | Returns the underlying integer value of an ordinal expression. |
| `Pred(Ordinal): Ordinal` | [All*] | Returns the predecessor of an ordinal value. |
| `Succ(Ordinal): Ordinal` | [All*] | Returns the successor of an ordinal value. |
| `Chr(B: Byte): Char` | [All] | Converts byte value `B` to a `Char`. |
| `High(X): Ordinal` | [All*] | Returns the highest index value of an array or set. |
| `Low(X): Ordinal` | [All*] | Returns the lowest index value of an array or set. |

### Bit and Byte Operations

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Hi(I: Integer): Byte` | [All] | Returns the high byte of a 16-bit integer. |
| `Lo(I: Integer): Byte` | [All] | Returns the low byte of a 16-bit integer. |
| `Swap(I: Integer): Integer` | [All] | Swaps the high and low bytes of `I`. |

### Character Operations

| Signature | Platform | Description |
|-----------|----------|-------------|
| `UpCase(C: Char): Char` | [All] | Converts a lowercase letter (`a`..`z`) to the corresponding uppercase letter; other characters are unchanged. |
| `LoCase(C: Char): Char` | [All] | Converts an uppercase letter (`A`..`Z`) to the corresponding lowercase letter; other characters are unchanged. |

### Pointer and Memory

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Addr(XYZ): Integer` | [All*] | Returns the memory address of variable or routine `XYZ` as an `Integer`. |
| `Ptr(I: Integer): Pointer` | [All*] | Converts integer value `I` to an untyped `Pointer`. |
| `SizeOf(XYZ): Integer` | [All*] | Returns the size in bytes of the type or variable `XYZ`. Evaluated at compile time. |
| `MemAvail: Integer` | [All] | Returns the total number of free bytes on the heap (sum of all free blocks). |
| `MaxAvail: Integer` | [All] | Returns the size of the largest contiguous free block on the heap. |

### String Functions

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Concat(S: String; ...): String` | [All*] | Concatenates two or more strings and returns the result. |
| `Copy(S: String; Start, Count: Integer): String` | [All] | Returns `Count` characters from string `S` starting at position `Start` (1-based). |
| `Length(S: String): Integer` | [All] | Returns the current length of string `S`. |
| `Pos(S, T: String): Integer` | [All] | Searches for substring `S` in string `T` and returns the 1-based start position; `0` if not found. |

### File Functions

Note: Unless noted otherwise, `F` can be either an untyped `File`, a typed `file of`, or a `Text` file.

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Eof(var F): Boolean` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Returns `True` if the end of file has been reached or an error occurred. |
| `Eoln(var F: Text): Boolean` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Returns `True` if the current character is the end-of-line marker. |
| `SeekEof(var F: Text): Boolean` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Skips spaces and line breaks and returns `True` if end of file follows. |
| `SeekEoln(var F: Text): Boolean` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Skips spaces and tabs and returns `True` if end of line or end of file follows. |
| `FilePos(var F): Integer` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Returns the current file position (record index, 0-based). `F` must be either typed or untyped. |
| `FileSize(var F: File): Integer` | [CPM*] [MSX*] [ZXNext*] [Agon*] | Returns the total number of records in the file. `F` must be either typed or untyped. |
| `IOResult: Byte` | [All] | Returns `LastError` and resets it to `0` so that further file operations can proceed. |

### Keyboard and Timing

| Signature | Platform | Description |
|-----------|----------|-------------|
| `KeyPressed: Boolean` | [ZX48] [CPM] [MSX] [Agon] | Returns `True` if a key has been pressed and `ReadKey` can be called without blocking. |
| `ReadKey: Char` | [ZX48] [CPM] [MSX] [Agon] | Reads a key press and returns the corresponding ASCII character. Waits for a key press if none is pending. On the ZX Spectrum, requires interrupts to be enabled. |
| `Frames: Real` | [ZX48] [Agon] | Returns the number of frames since startup. On the ZX Spectrum this is the ROM's 24-bit frame counter, running at 50 Hz (multiply by 20 to get milliseconds). On the Agon it is derived from the MOS system timer and runs at 60 Hz (multiply by 17 for an approximate millisecond value). |
| `Is50Hz: Boolean` | [MSX] | Returns `True` if the machine runs at 50 Hz (PAL), `False` if at 60 Hz (NTSC). |

### Screen and Cursor

| Signature | Platform | Description |
|-----------|----------|-------------|
| `ScreenWidth: Integer` | [All] | Returns the screen width in characters. ZX: `32`; CP/M: `80`. On Agon the value is queried from the VDP and follows the current screen mode (`80` in the default mode 0). On MSX it follows `SetScreenWidth` or the `WIDTH`/`MODE` command. |
| `ScreenHeight: Integer` | [All] | Returns the screen height in characters. ZX: `22` — the ROM reserves the bottom two of the 24 physical rows for input and error messages; CP/M and MSX: `24`. On Agon the value is queried from the VDP and follows the current screen mode (`60` in the default mode 0). |
| `WhereX: Integer` | [ZX48] [Agon] | Returns the current cursor column (1-based). Note: On the Spectrum Next this currently only works in layer 0. |
| `WhereY: Integer` | [ZX48] [Agon] | Returns the current cursor row (1-based). Note: On the Spectrum Next this currently only works in layer 0. |
| `GetGraphMode: Integer` | [Agon] | Returns the current graphics and text screen mode, as set by `SetGraphMode`. |

### Graphics Queries

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Point(X, Y: Byte): Boolean` | [ZX48] [Agon] | Returns `True` if the pixel at `(X, Y)` is set. On Agon, `X` and `Y` are of type `Integer`. |

### Next Register Reads

| Signature | Platform | Description |
|-----------|----------|-------------|
| `GetNextReg(Number: Byte): Byte` | [ZXNext] | Reads the current value of ZX Spectrum Next register `Number`. |
| `GetCpuSpeed: Integer` | [ZXNext] | Returns the current CPU speed: 0 = 3.5 MHz, 1 = 7 MHz, 2 = 14 MHz, 3 = 28 MHz. |
| `GetMemPage(Slot: Byte): Byte` | [ZXNext] | Returns the 8K memory page currently mapped to slot `Slot` (0..7). |


### CP/M / MSX / Agon OS Interface

| Signature | Platform | Description |
|-----------|----------|-------------|
| `Bdos(Func: Integer [; Param: Integer]): Byte` | [CPM*] [MSX*] [Agon*] | Executes a BDOS/MOS system call and returns the result in register A as a `Byte`. If `Param` is omitted, 0 is passed. |
| `BdosHL(Func: Integer [; Param: Integer]): Integer` | [CPM*] [MSX*] [Agon*] | Like `Bdos`, but returns the full HL register value as an `Integer`. |
| `ParamCount: Byte` | [CPM] [MSX] [Agon] | Returns the number of command-line parameters. |
| `ParamStr(I: Byte): String` | [CPM] [MSX] [Agon] | Returns the `I`-th command-line parameter, or an empty string if `I` is out of range. |

## Internal

These identifiers are part of the run-time infrastructure. They may be visible in user code but are not intended for direct use.

### Types

| Signature | Platform | Description |
|-----------|----------|--------------|
| `PBlock = ^TBlock` | [All] | Pointer to a free heap block. |
| `TBlock = record Next: PBlock; Size: Integer end` | [All] | Entry in the heap free list. `Next` points to the next block; `Size` gives its size in bytes. |
| `Registers` | [ZXNext] [Agon] | Helper type for passing Z80 registers to esxDOS / MOS calls. Variant with byte fields (`F, A, C, B, E, D, L, H`) and integer fields (`AF, BC, DE, HL`). |
| `FileControlBlock` | [CPM] [MSX] [ZXNext] [Agon] | Internal file control block. CP/M: drive number, filename, extension and CP/M-internal fields. Next/Agon: handle, null-terminated filename and record position. |
| `TextRec` | [CPM] [MSX] [ZXNext] [Agon] | Internal representation of a text file. Contains a `FileControlBlock`, status flags and a 128-byte sector buffer. |
| `FileRec` | [CPM] [MSX] [ZXNext] [Agon] | Internal representation of a typed file. Contains a `FileControlBlock`, component size and count, and a 128-byte sector buffer. |

### Variables

| Signature | Platform | Description |
|-----------|----------|--------------|
| `DosError: Byte` | [Agon] | Compatibility placeholder for `Exec()` procedure. Currently holds `0`. |
| `DosExitCode: Byte` | [Agon] | Returns the value passed back from the most recent `Exec()` procedure. `0` means success. |
| `HeapPtr: PBlock` | [All] | Points to the first block of the heap free list; `nil` when the heap is empty. |
| `LastError: Byte` | [All] | Last I/O error code; `0` means no error. Set by file operations and also when `Read` cannot convert its input, which is why it exists on targets without file support as well. Most file operations are skipped while this value is non-zero. |
| `RandSeed1: Integer` | [All] | First 16-bit half of the random-number generator seed. |
| `RandSeed2: Integer` | [All] | Second 16-bit half of the random-number generator seed. |

### Procedures

| Signature | Platform | Description |
|-----------|----------|--------------|
| `CheckBreak` | [All] | Tests whether the user tried to interrupt the program and terminates the program if so. The actual key combination depends on the platform: Break+Space on ZX machines, Ctrl-C elsewhere. Inserted automatically by the compiler in appropriate places when `{$u+}` is active. |
| `CheckStack` | [All] | Checks for stack overflow. Inserted automatically by the compiler at the start of every procedure/function when `{$k+}` is active. |
| `BDosThrow` | [All] | Checks `LastError` and terminates the program with an error message if the value is non-zero. Inserted automatically by the compiler after file operations in `{$i+}` mode. |
| `BDosCatch(Func: Byte; Param: Integer)` | [CPM] [MSX] | Executes a BDOS call and stores a failure in `LastError`: 255 for the directory functions, any non-zero value for random read and write (33, 34). |
| `ConOut(C: Char)` | [CPM] [MSX] [Agon] | Sends character `C` directly to the console driver (BIOS CONOUT on CP/M 2.2, BDOS call 2 on CP/M 3 and MSX, VDP on Agon). |
| `MOSAPISeek(var R: Registers): Byte` | [Agon] | Specialised variant of the MOS API call for seek operations. |
| `MOSAPIOSCLI(I: Integer): Byte` | [Agon] | Passes a command line to MOS for execution. Used by `Exec`, which stores the result in `DosExitCode`. |

### Functions

| Signature | Platform | Description |
|-----------|----------|--------------|
| `MOSAPILength(var R: Registers): Integer` | [Agon] | Returns the length of a file opened via MOS. |
| `ParamChar(Param, Bytenum: Byte): Char` | [Agon] | Returns a single character of a command-line parameter. `ParamStr` assembles its result from these. |
| `RandomInt(Range: Integer): Integer` | [All] | Implementation behind `Random(Range)`. |
| `RandomReal: Real` | [All] | Implementation behind `Random`. |

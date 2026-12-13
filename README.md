<p align="center">Compiler Manual | <a href="docs/rtl-reference.md">Library Reference</a></p>

![Logo](docs/images/logo.jpg)

# PASTA/80 Compiler Manual

PASTA/80 is a simple [Pascal](https://en.wikipedia.org/wiki/Pascal_(programming_language)) cross compiler targeting the [Z80](https://en.wikipedia.org/wiki/Zilog_Z80) microprocessor. It generates code for these classic and modern machines:

* [CP/M](https://en.wikipedia.org/wiki/CP/M)
* [MSX](https://en.wikipedia.org/wiki/MSX) with [MSX-DOS](https://en.wikipedia.org/wiki/MSX-DOS) 1 or 2
* [ZX Spectrum 48K](https://en.wikipedia.org/wiki/Sinclair_ZX_Spectrum)
* [ZX Spectrum 128K](https://en.wikipedia.org/wiki/ZX_Spectrum#ZX_Spectrum_128)
* [ZX Spectrum Next](https://www.specnext.com)
* [Agon Light/Console8](https://agonplatform.github.io/agon-docs)

The compiler follows the single-pass recursive-descent approach championed by [Niklaus Wirth](https://de.wikipedia.org/wiki/Niklaus_Wirth), inventor of Pascal, in his books and lectures. It doesn't have an explicit syntax tree, but instead generates code on the fly during parsing. As a result, the compiler might not always generate the most efficient code possible (it definitely cannot compete with LLVM and doesn't try to), but it's very fast.

## Supported language elements

The supported Pascal dialect is an almost exact clone of the original [Turbo Pascal 3.0](https://en.wikipedia.org/wiki/Turbo_Pascal) for CP/M (see [this manual](https://bitsavers.trailing-edge.com/pdf/borland/turbo_pascal/Turbo_Pascal_Version_3.0_Reference_Manual_1986.pdf) for details). So you have at your disposal the following language elements:

* All the basic data types (`Boolean`, `Byte`, `Char`, `Integer`, `Pointer`, `Real` and `String`).
* `array of`, `record`, `set of`, enumerations, subranges and pointers as a way of building new data types.
* The decision-making elements `if..then..else` and `case..of`.
* The loop elements `for..do`, `while..do` and `repeat..until`. `for` works like in early Turbo Pascal, that is, the number of iterations is calculated once when the loop starts, and you should not mess with the loop variable.
* The `with..do` notation for "opening" records.
* `procedure` and `function` including value and `var` parameters and nesting.
* The standard procedures for screen input and output (i.e. `ReadLn`, `WriteLn` etc.).
* All conversion and utility procedures and functions that Turbo Pascal 3.0 had.
* The three kinds of disk files, that is untyped (`file`), typed (`file of`) and `Text`.
* A dynamic heap of up to 32767 bytes with `GetMem`, `FreeMem`, `New` and `Dispose`.
* Inline assembly (via opcodes, not via mnemonics, so [this page](https://clrhome.org/table/) might be handy).
* Overlays (in memory on Spectrum 128K/Next, Agon and MSX2, loaded from disk on CP/M and MSX1, see below).
* Some compiler directives including a preprocessor (see below).

The compiler also has some features that were borrowed from or inspired by later versions of Turbo Pascal:

  * Functions that can be called as procedures (i.e. ignorable results).
  * Conditional compilation via compiler directives (aka a preprocessor).
  * C-style `//` one-line comments in addition to `{..}` and `(*..*)`.
  * Binary literals (using a `%` prefix).
  * `Break` and `Continue` for loop control.
  * An optional parameter for `Exit` in functions that assigns the result (like `Exit(42)`).
  * Querying the keyboard via `KeyPressed` and `ReadKey`.
  * Color support via `TextColor` and `TextBackground` with constants for the 8 basic ZX Spectrum colors (available on all targets).
  * `Inc` and `Dec` for more efficient increasing and decreasing of variables.
  * `Include` and `Exclude` for more efficient handling of sets.
  * Enumeration types can be used in `Read[Ln]`, `Write[Ln]`, `Val` and `Str`.
  * A simple `Assert` facility that counts passes/fails and shows the failed line number.
  * Breakpoints by means of `Debug` statements in the source code (which can optionally have a condition for the trigger).

Since that covers most of the functionality of Turbo Pascal 3 you might ask what is missing. These are the current limitations:

* All the remaining compiler directives are not yet supported.
* `Mark`/`Release` are not currently supported.
* The standard files `Input`, `Output`, `Kbd`, `Con` and `Lst` are not supported.
* `Chain` and `Execute` are not supported.
* Add-on libraries from the PC version of Turbo Pascal 3.0 are not yet supported (although there are a few graphics primitives for the Agon and ZX targets).
* The new instructions of the [Z80N](https://wiki.specnext.dev/Extended_Z80_instruction_set) inside the ZX Spectrum Next and the [eZ80](https://en.wikipedia.org/wiki/Zilog_eZ80) inside the Agon are only being leveraged in a few places, not at scale.
* No separate compilation. Everything is compiled from source, always.
* Binary size is quite large compared to the original.

The [run-time library](docs/rtl-reference.md), being partially written in Pascal itself, gets quite large when compiled. I hope to bring this down again by reimplementing more of it in Z80 assembly (or improve the code generator, which, although it has a peephole optimizer, is not generating super-efficient Z80 code).

## Building and setting up the compiler

Ready-made binaries for macOS (Apple Silicon and Intel), Windows (x86_64) and Linux (x86_64, arm64 and armv6l for the Raspberry Pi Zero) are attached to each [release](https://github.com/pleumann/pasta80/releases). On macOS, Gatekeeper will refuse to run the compiler because the binary isn't signed by a registered developer. To fix this, remove the quarantine flag once after unpacking:

```bash
xattr -dr com.apple.quarantine pasta80
```

Alternatively, you can build the compiler yourself. It is written in Pascal. You can compile it with [Free Pascal](https://www.freepascal.org) (I use version 3.2.2). Just run

```bash
fpc pasta80
```

The Pascal compiler generates Z80 assembler code and relies on [sjasmplus](https://z00m128.github.io/sjasmplus) as a backend for the final translation step to binary. It can also, in `--ide` mode (see below), make use of various other external tools. The compiler tries to detect these external tools automatically (from your system's `PATH`), but sometimes it's best to create a file `.pasta80.cfg` in your home directory specifying necessary paths (there is a sample in `misc` that you can adapt).

```
# PASTA/80 config

PASTA     = ~/Spectrum/pasta80
ASSEMBLER = ~/Spectrum/sjasmplus/sjasmplus
...
```

You can check your whole setup by calling the compiler with `--config`. It will show the full paths of all internal and external requirements and whether they are fulfilled.

## Using the compiler

To run the compiler just invoke the executable with the desired target and the name of a Pascal source file to translate. The `.pas` suffix of the source file is optional.

### CP/M target

The `--cpm` parameter compiles for CP/M 2.2 (`--cpm2` works as well). It's also the implicit default target, so the following two are synonymous:

```bash
pasta80 --cpm hello.pas     # Compiles hello.pas to hello.com
pasta80 hello.pas           # Does exactly the same
```

Programs built with `--cpm` run on CP/M 2.2 and on CP/M 3. Like Turbo Pascal 3, they use the BIOS for console I/O, because the CP/M 2.2 BDOS loses keys when its console functions are mixed. `Delay` is a busy loop that assumes a 4 MHz Z80.

The `--cpm3` parameter compiles for CP/M 3 (aka CP/M Plus) instead. Such programs need CP/M 3 and use its features: Console I/O goes through the BDOS, so `GET`, `PUT` and `SUBMIT` work with them, `ReadLn` uses the line editor of the system, and `Delay` uses the system's timer (BDOS function 141).

The terminal is a VT52 by default. Use `--vt100` for a VT100 (ANSI) terminal, as found on the RC2014 and similar machines with a serial console. Colors, cursor visibility and inverse video then use the common ANSI/xterm extensions.

You can run the resulting `.com` files on a real CP/M machine or in a CP/M emulator. I recommend the excellent [tnylpo](https://gitlab.com/gbrein/tnylpo) (for which I provide binaries [here](https://github.com/pleumann/tnylpo/releases)). For programs that use VT52 control codes you have to start tnylpo in full-screen mode. Programs that use VT100 control codes run in line mode, where your terminal interprets them:

```bash
tnylpo hello                # Run in line-mode
tnylpo -s -t @ hello        # Monochrome full-screen, wait when finished
tnylpo -soy,4,0 -t @ hello  # Color full-screen, wait when finished
```

Note that tnylpo runs at full host speed, so the `Delay` of `--cpm` programs is much too short there.

| "Hello, World" in line mode  | "Hello, World" in full-screen |
| :-------: | :----: |
| ![Screenshot](docs/images/hello1.png) | ![Screenshot](docs/images/hello2.png) |


### MSX target

The MSX target is technically very close to the CP/M target. Use `--msx1` (or just `--msx`) to compile for MSX-DOS version 1, which is binary-compatible to CP/M. The resulting `.com` files also run on MSX-DOS 2 and Nextor. Like on CP/M, overlays are loaded from files (see [Overlays](#overlays)).

Use `--msx2` to compile for MSX-DOS 2 or Nextor. Without overlays, the result is the same as for `--msx1`. With overlays, the program loads all of them into RAM segments of the memory mapper when it starts, so switching between them is fast. This needs MSX-DOS 2 (or Nextor) and enough free RAM segments, otherwise the program stops with "MSX-DOS 2 required" or "Not enough memory".

### ZX Spectrum targets

To generate binaries for the ZX Spectrum 48K, 128K and Next targets, use the `--48`, `--128` and `--next` parameters, respectively. The long forms `--zx48`, `--zx128` and `--zxnext` work as well.

```bash
pasta80 --48 hello.pas      # Compiles for ZX Spectrum 48K
pasta80 --128 hello.pas     # Compiles for ZX Spectrum 128K
pasta80 --next hello.pas    # Compiles for ZX Spectrum Next
```

The main difference between the three (currently) is that the ZX Spectrum Next target supports file IO (on the SD card), while the other two do not. The remaining routines are mostly the same. Screen output is handled via `rst $10` in the ROM. In all three cases the binaries are expected to be run from address $8000 (by default, see below).

#### Tapes, snapshots and runnable directories

The default output format for the ZX Spectrum targets is a simple binary file that contains exactly the bytes of the compiled program. Use `--3dos` if you want a +3DOS header in front of it. In addition to that (and for more complex cases involving overlays), the compiler can also generate snapshot files or tape files, the latter including a suitable BASIC loader:

```bash
pasta80 --48 --snapshot examples/hello.pas # .sna file
pasta80 --48 --tape examples/jacques.pas   # .tap file with BASIC loader
```

The short forms `--sna` and `--tap` work as well.

Being self-contained, snapshots and tapes are a convenient way to distribute your programs and to launch them in an emulator, such as Fuse:

```bash
open -a Fuse examples/hello.sna         # Launch .sna file in Fuse (on Mac)
open -a Fuse examples/jacques.tap       # Launch .tap file in Fuse (on Mac)
```

| Hello world in Fuse | Frere Jacques in Fuse (yes, with sound!) |
| :-------: | :----: |
| ![Screenshot](docs/images/hello3.png) | ![Screenshot](docs/images/jacques.png) |

When compiling for the Next, another useful format is a runnable directory. It contains exactly the same files that would also be in the .tap file, including a BASIC loader named `run.bas`.

```bash
pasta80 --next --dir examples/pq.pas      # Results in directory named pq.run
```

The directory has the suffix `.run`. When attempting to enter such a directory in the Next's file browser, the loader is started automatically (press Symbol Shift + Enter to really see the contents). If you are a Mac user: Yes, it's a bit like an `.app` bundle.

Should you ever want to write your own BASIC loader (for either `--tape` or `--dir`) because the provided ones are not fancy enough, use the `--loader` parameter. The file you provide there is expected to contain a BASIC program with a valid +3DOS header.

#### Setting your own start address

By default, programs on the Spectrum targets start at address $8000. If you need more space (for instance, on the 128K with overlays, where only $8000-$BFFF is resident), use `--start` to move the start address down to $6000 or anywhere above it. Keep in mind that code below $8000 lives in contended memory and runs a bit slower. See [Memory map](#memory-map) for the other targets and for the end address.

The address can be given in decimal or hex, e.g. `--start 24576`, `--start 0x6000` or `--start '$6000'` (the quotes keep the shell from expanding `$6000`).

```bash
pasta80 --48 --tape --start 24576 examples/hello.pas
```

For `--tape` and `--dir`, the compiler then adjusts the loader accordingly: It expects the first line to start with `CLEAR nnnnn` (the start address minus one) and replaces that number. Everything else in the loader should be derived from RAMTOP (`PEEK 23730+256*PEEK 23731`), as the provided loaders do.

If you use your own loader that doesn't follow this convention, you get a warning and the loader is used as it is.

### Agon Light/Console8 target

To generate a MOS binary for the Agon target(s), use the `--agon` parameter.

The Agon target is more or less on par with the CP/M target, supporting all the
core features plus files (all three types of) and command line parameters. There
are also a few graphics primitives that would allow you to run or port some of
the graphics examples (like the 3D hat or the Mandelbrot set). It is fully
integrated into the mini IDE and supports emulation and debugging (see below).

Note that the Agon's eZ80 processor extends the Z80 address space out to 24 bit.
The code generated for the Agon target (currently) uses a 64K block of memory in
classic Z80 mode (usually running from physical address $40000) because neither
PASTA/80 nor sjasmplus directly support the flat 24 bit address space yet. You
can, however, extend this via RAM-based overlays (see below), allowing a single
program to be up to 440K in size.

PASTA/80 also supports the MOSlet format (`--moslet`, or `--mos` for short) for smaller programs that can be run
from $B0000 without overwriting a larger main (or BASIC) program running from
$40000. MOSlets cannot exceed 32K size and are not allowed to use overlays.

Note that MOS version 3 or newer is generally recommended, as some functions
expect it. Some graphics primitives require VDP 2.16 or newer to work.

## Overlays

The CP/M, MSX, ZX Spectrum 128K, ZX Spectrum Next, and Agon targets support
overlays. This means you can have larger programs than would normally fit into
the 64K address space of a Z80 machine. The rules are the same as for Turbo Pascal 3.0:

- Overlays can be applied to global procedures and functions only, not to nested ones (though nested ones will be overlaid if the containing ones are, too).
- Overlays cannot be applied to global variables, that is, you cannot use them for data (at least not without tricks).
- All consecutive procedures and functions that are marked as `overlay` go into the same overlay. Use any declaration in between to separate overlays.

In the following example, there are three overlays: Overlay 0 contains A and B, overlay 1 contains D, and overlay 2 contains E.

```pascal
overlay procedure A; (* Overlay 0 *)
begin
end;

overlay procedure B; (* Overlay 0 *)
begin
end;

procedure C; (* Not in an overlay *)
begin
end;

overlay procedure D; (* Overlay 1 *)
begin
end;

type
  Dummy = Integer;   (* Separator *)

overlay procedure E; (* Overlay 2 *)
begin
end;
```

Each overlay can have a maximum size of 8K. The compiler manages everything and
generates special "far calls" whenever necessary. Where the machine has
additional RAM, the overlays live there. Otherwise they are loaded from disk.

- For the Sinclair machines, the uppermost 16K bank (ZX Spectrum 128K) or 8K
  page (ZX Spectrum Next) will be reserved for overlays. The overlays use RAM
  bank/page switching.
- For the Agon, a single, sparse overlay file is generated and loaded to
  physical address $50000. Overlays are copied to the physical address range
  $4E000-$4FFFF as needed (the upper 8K of the 64K area for non-ADL programs).
- For CP/M and MSX, each overlay goes into a file of its own, with the name of the
  program and the extensions `.o00` to `.o99` (much like Turbo Pascal 3.0,
  which used `.000` and so on). The files have to be on the current drive when
  the program runs. The uppermost 8K below the end address are the overlay
  window, and an overlay is loaded into it from disk whenever a far call needs
  it. Since that takes a while, overlays on CP/M work best for code that is
  called rarely or runs for a long time once called. On the MSX2, all
  overlays are loaded into RAM segments of the memory mapper when the program
  starts (two overlays per 16K segment), and the segments are switched into
  the window at $8000-$BFFF as needed.

For the ZX targets, ideally combine overlays with the `--tape` parameter, as the tape loaders for 128K
and Next are fully overlay-aware.

```bash
pasta80 --128 --tape tests/core.pas # Test suite as 128K tape
```
The compiler prints a report of which overlays go into which RAM banks or pages.
```
Program   : 10781 bytes ($8000-$AA1C)
Heap      :  1507 bytes ($AA1D-$AFFF)
Stack     :  4096 bytes ($B000-$BFFF)

Overlay  0:  7399 bytes ($C000-$DCE6) in bank  0
Overlay  1:  7185 bytes ($E000-$FC10) in bank  0
Overlay  2:  2725 bytes ($C000-$CAA4) in bank  1
Overlay  3:  6293 bytes ($E000-$F894) in bank  1
Overlay  4:  6392 bytes ($C000-$D8F7) in bank  3
Overlay  5:  6527 bytes ($E000-$F97E) in bank  3
```

Overlays are enabled by default and activate automatically when the first `overlay` procedure or function is encountered (assuming the target platform supports them). They are ignored for target platforms that do not support them (currently Spectrum 48K and Agon MOSlets). To disable overlays explicitly for any platform, use the `--no-ovr` command line parameter. Where the overlay window lies and how it affects the memory available to a program is described under [Memory map](#memory-map).

**Caution**: Overlays somewhat break the safety of the Pascal language. Be
careful when using pointers or `var` parameters for passing data between
overlays. The memory you refer to may have just been paged out! It might make
sense to compile your overlays with `{$a-}`, so that all local variables are
stored on the stack (which is always visible). This is also a good idea for
the Agon, CP/M and MSX1 targets when having overlays that call into each other. Otherwise
the values of local variables get reset when overlays are switched, which
can lead to weird effects.

## Memory map

A compiled program occupies one contiguous block of memory: first the code
(including static variables), then the heap, then the stack at the very top.
The start address is where the code begins, the end address is the last byte
used by the program, which is also where the stack starts growing downwards.
Both can be set with `--start` and `--end` on the command line or under
*Options* in the IDE. Both addresses are inclusive, so the highest possible end
address is $FFFF.

| Target       | Start address (default) | Start address (range) | End address (default) | End address (max)        | Overlay window      |
| ------------ | :---------------------: | :-------------------: | :-------------------: | :----------------------: | :-----------------: |
| CP/M         | $0100                   | fixed                 | $DFFF                 | $FFFF                    | 8K below end address |
| CP/M 3       | $0100                   | fixed                 | $EFFF                 | $FFFF                    | 8K below end address |
| ZX 48K       | $8000                   | $6000-$FFFF           | $FFFF                 | $FFFF                    | -                   |
| ZX 128K      | $8000                   | $6000-$FFFF           | $FFFF                 | $FFFF, $BFFF w/ overlays | $C000-$FFFF         |
| ZX Next      | $8000                   | $6000-$FFFF           | $FFFF                 | $FFFF, $DFFF w/ overlays | $E000-$FFFF         |
| Agon         | $0000                   | fixed                 | $FFFF                 | $FFFF, $DFFF w/ overlays | $E000-$FFFF         |
| Agon MOSlet  | $0000                   | fixed                 | $7FFF                 | $7FFF                    | -                   |
| MSX1         | $0100                   | fixed                 | $CFFF                 | $FFFF                    | 8K below end address |
| MSX2         | $0100                   | fixed                 | $CFFF                 | $FFFF                    | $8000-$BFFF         |

The overlay window only exists when a program actually uses overlays, and it
reduces the memory available for code, heap and stack:

- On the 128K, Next and Agon, the window sits at the top of the memory. The
  default end address is lowered to just below it automatically, and an
  explicit end address above that results in an error.
- On CP/M and MSX1, the end address stays where it is, but the window takes the
  8K below it, and the stack starts below the window ($BFFF, $CFFF for CP/M 3
  and $AFFF for MSX1 by default).
- On the MSX2, the window sits in the middle of the memory, since MSX-DOS
  occupies the top. The code has to end below $8000, and the stack goes
  between $C000 and the end address. The heap gets what's left on both sides
  of the window (it's split into two parts). With the default end address of
  $CFFF, the space above the window is just enough for the default stack, so
  raising it with `--end` may be a good idea (the TPA of Nextor ends at
  $D905).

If a program needs a lot of heap and its code fits into resident memory
anyway, `--no-ovr` may be the better choice.

The lowest end address you can set is $0FFF, and the start address must be
below the end address. In practice, code, heap and stack have to fit between
the two, otherwise you get a "Program too large" error.

On the command line, addresses that don't fit the target are reported as errors
right away. In the IDE, the start address shows "(fixed)" for targets where it
can't be changed, values that don't fit are ignored, and custom addresses are
reset to their defaults when switching to a target or format they don't fit.

The stack gets the size set with `{$m <size>}` (4096 bytes by default), the
heap gets what remains between code and stack. Since the heap is limited to
32767 bytes, any space beyond that goes to the stack.

On CP/M, the available memory (the TPA) depends on the machine. It ends where
the BDOS begins, which is the address stored at $0006. The default end address
of $DFFF is a conservative choice that works on typical 64K CP/M 2.2 systems.
For `--cpm3` it is $EFFF, since banked CP/M 3 systems keep most of the BDOS in
another bank (the Spectrum Next's TPA, for instance, ends at $F205). A program
checks the TPA when it starts and stops with "Not enough memory" if it ends
below the program's end address. If your system has a larger TPA (most
emulators do), you can raise the end address to get more heap and stack. If it
has a smaller one (an unbanked CP/M 3, for instance), you can lower it:

```bash
pasta80 --end '$EFFF' examples/hello.pas
```

The same applies to MSX-DOS, where the TPA ends lower, depending on the DOS
version and the disk interfaces. The default end address there is $CFFF.

As with `--start`, the address can be given in decimal or hex.

## Debugging and assertions

The compiler is able to generate breakpoints for Fuse (ZX Spectrum 48K/128K),
CSpect (ZX Spectrum Next), the Fab Agon Emulator (Agon, obviously), and openMSX
(MSX). To place
such a breakpoint, simply put a `Debug` statement into your source code. The
statement accepts an optional `Boolean` parameter for making the breakpoint
conditional.

```pascal
var
  I: Integer;

begin
  Debug;                (* Triggers always when hit. *)

  for I := 1 to 20 do
  begin
    WriteLn(I);
    Debug(Odd(I));      (* Triggers for odd I only.  *)
  end;
end.
```

For Spectrum 48K/128K, the compiler generates a snippet (in a `.brk` file) you
can add to your Fuse command line. The file content is multiline, so it's a bit
tricky, but not impossible, to insert this on the command line. The IDE (see
below) handles all this for you conveniently. For Spectrum Next and Agon, the
compiler inserts special Z80 opcodes that will trigger the debuggers in CSpect
and the Fab Agon Emulator, respectively. For MSX, the compiler inserts writes to
the otherwise unused I/O ports $2F (unconditional breakpoints) and $2D
(conditional ones). The IDE starts openMSX with watchpoints on these ports, so
the emulation stops there. Use the openMSX debugger or console to inspect the
machine and continue (`debug cont`).

Assertions check a given condition and display an error message when the
condition is violated (i.e. does not evaluate to `True`). In contrast to other
languages, your program does not stop in this case. Instead, passed and failed
assertions are counted in the `AssertPassed` and `AssertFailed` variables.

```pascal
var
  I: Integer;

begin
  for I := 1 to 20 do
  begin
    WriteLn(I);
    Assert(Odd(I));
  end;

  WriteLn('Passed: ', AssertPassed);
  WriteLn('Failed: ', AssertFailed);
end.
```

Once your program is sufficiently tested, compile it with `--release` to get
a binary that does not contain any generated code for `Debug` and `Assert`.

## Compiler directives

Compiler directives control the way the compiler works. They can be used to
include Pascal or Assembly files, turn certain features of the compiler on
or off, and compile part of the source code only under certain conditions.
The latter feature can help you to maintain a common source code for the
various target platforms of PASTA/80 and, potentially, even original Turbo
Pascal.

The following table shows the supported directives:

| Directive | Purpose |
| :-------- | :------ |
| `{$i <file>}` | Includes the given Pascal file. |
| `{$l <file>}` | Includes the given Assembly file. |
| `{$m <size>}` | Sets the minimum stack size (in bytes). |
| `{$a+}`, `{$a-}` | Turns absolute addressing on or off. Default is **on**. |
| `{$i+}`, `{$i-}` | Turns IO checking on or off. Default is **on**. |
| `{$k+}`, `{$k-}` | Turns stack checking on or off. Default is **off**. |
| `{$u+}`, `{$u-}` | Turns break (Ctrl-C) checking on or off. Default is **off**. |
| `{$define <id>}` | Defines the conditional symbol `<id>`. |
| `{$undef <id>}` | Undefines the conditional symbol `<id>`. |
| `{$ifdef <id>}` | Compiles the following block only if `<id>` is defined. |
| `{$ifndef <id>}` | Compiles the following block only if `<id>` is not defined. |
| `{$else}` | Introduces an "else" branch in a conditional block (optional). |
| `{$endif}` | Finishes a conditional block (mandatory). |
| `{$error <msg>}` | Terminates the compilation with an error message. |

Several switches can be combined in one directive, separated by commas and without repeating the dollar sign, e.g. `{$a-,k+}`.

Some symbols are predefined to reflect the compiler itself, the current target platform, or compiler options:

| Directive | Defined |
| :-------- | :------ |
| `PASTA` | Always |
| `CPU_Z80`| For targets that use a standard Z80 processor |
| `CPU_Z80N`| For targets that use a Z80N processor |
| `CPU_EZ80`| For targets that use an eZ80 processor |
| `SYS_AGON`| For the Agon Light/Console8 target |
| `SYS_CPM` | For the CP/M and MSX targets (MSX-DOS is CP/M-compatible) |
| `SYS_CPM2` | For the CP/M 2.2 target (not for MSX) |
| `SYS_CPM3` | For the CP/M 3 target |
| `SYS_MSX` | For all MSX targets |
| `SYS_MSX2` | For the MSX2 target |
| `SYS_ZX` | For all ZX Spectrum targets |
| `SYS_ZX48` | For the ZX Spectrum 48K target |
| `SYS_ZX128`| For the ZX Spectrum 128K target |
| `SYS_ZXNEXT`| For the ZX Spectrum Next target |
| `OPT_PRINTER`| Reflects `--printer` switch usage |
| `OPT_VT100`| Reflects `--vt100` switch usage |
| `OPT_RELEASE`| Reflects `--release` switch usage |

As a simple example, the following code prints the CPU type using
conditional compilation. Notice how conditional blocks can be nested.

```pascal
{$ifdef CPU_EZ80}
  WriteLn('This is an eZ80.');
{$else}
  {$ifdef CPU_Z80N}
    WriteLn('This is a Z80N.');
  {$else}
    WriteLn('This is a Z80.');
  {$endif}
{$endif}
```

## Optimization

The compiler automatically uses simple Z80 peephole optimizations. It also applies dependency analysis to eliminate unused Pascal procedures and functions from both the run-time library and your code. Should you, for any reason, want to disable these optimizations, the following will do it:

```bash
pasta80 --no-opt hello.pas          # Disables peephole optimizations
pasta80 --no-dep hello.pas          # Disables dependency analysis
pasta80 --no-opt --no-dep hello.pas # Disables both
```

Note this makes your programs both larger and slower, so it's not recommended unless you are debugging a problem that looks like it could be caused by either of the two optimizations and you want to compare the assembly outputs. Add `--keep` (or `--keepint`) to keep the intermediate files (the generated `.z80` source and the `.lst` listing), which are deleted after a successful compilation otherwise.

## Examples and tests

There is a folder containing [examples](examples/README.md) and a folder containing [tests](tests/README.md) for the compiler. The main test suite `core.pas` needs to be compiled with optimizations because of its size. Otherwise it won't fit into 64K. The Spectrum 128K and Next targets can (only) handle it using overlays, the Spectrum 48K target can't. Both the examples and the tests should give you a pretty good overview of what the compiler can do.

If you want to see the full output of the tests on the console instead of inside an emulator, compile them with `--printer`, which redirects everything from the screen to the printer (LST device on CP/M and MSX, "P" channel on Spectrum, and VDU 1 on Agon). Most emulators have a means of showing the printer output on the console or writing it to a file. This also works for your own programs.

The compiler is using that mechanism in its self-testing. To run the full test suite and generate a comprehensive report, start PASTA/80 with the parameter `--selftest` and (optionally) a target platform parameter:

```bash
pasta80 --selftest           # Runs all tests for CP/M
pasta80 --selftest --msx2    # Runs all tests for MSX2
pasta80 --selftest --agon    # Runs all tests for Agon
pasta80 --selftest --128     # Runs all tests for the Spectrum 128K
pasta80 --selftest --next    # Runs all tests for the Spectrum Next
```

This requires the emulators to support capturing printer output, which is not yet the case in every official release:

* **Fab Agon Emulator** needs the `--printer-file` option, which is available since version 1.2.6.
* **CSpect** needs the printer plugin, which ships with version 3.4.0.0 (currently a beta for Patreon supporters). For older versions, copy `misc/Printer.dll` into CSpect's folder (next to CSpect.exe).
* **openMSX** has a printer logger built in. For the MSX2 overlays, the emulated machine needs enough free RAM segments, which a memory mapper extension like `-ext ram512k` (in `msxargs`) provides.
* For **Fuse**, version 1.10.1 or newer is recommended to have all features working flawlessly on all platforms. Older releases have some issues on macOS and Windows. For Linux, version 1.9.x is fine.

Assuming everything works correctly you should see a report like the following in the end:

| CP/M | Spectrum 128K | Spectrum Next | Agon |
| :---: | :---: | :---: | :---: |
| ![Screenshot](docs/images/report1.png) | ![Screenshot](docs/images/report2.png) |  ![Screenshot](docs/images/report3.png) | ![Screenshot](docs/images/report4.png) |

The exit code tells you how the tests went, too, so the self test can also be used in scripts. If one of the test suites doesn't build, you get the same codes as for an ordinary build:

| Exit code | Meaning |
| :---: | --- |
| `0` | All tests passed |
| `1` | General error |
| `2` | Compile error |
| `3` | Assembly error |
| `4` | Emulator could not be started, or a test suite produced no output |
| `5` | At least one test failed |

## Minimalistic IDE

As a fun little gimmick the compiler can be started like this

```bash
pasta80 --ide
```

to run it in an interactive mode that has an interface reminiscent of Turbo Pascal 3.0.

| Main menu | Editor |
| :-------: | :----: |
| ![Screenshot](docs/images/idemenu.png) | ![Screenshot](docs/images/ideedit.png) |

When started in an ordinary terminal, this mode relies on the editor `nano` being present on your system (on macOS you might want to install the real `nano` via a package manager because Apple sells you the much more limited `pico` editor as `nano`).

You can also run it in a shell within Visual Studio Code, in which case it would automatically use VSC's editor (via the `code` command, which, on a Mac, you might [have to make available from VSC's settings](https://code.visualstudio.com/docs/setup/mac#_configure-the-path-with-vs-code)) and act a bit like a plugin.

![Screenshot](docs/images/vsc.png)

The following external tools are supported for running compiled programs on the host machine:

* [tnylpo](https://gitlab.com/gbrein/tnylpo) for CP/M programs (press \<R\> for line mode, \<Shift-R\> for full-screen mode).
  * Some distros and package managers provide tnylpo.
  * If yours doesn't or the version is outdated, try one of the binaries I provide [here](https://github.com/pleumann/tnylpo/releases).
  * I also provide a Windows binary there.
* [Fuse](https://fuse-emulator.sourceforge.net) for programs targeting the ZX Spectrum 48K and 128K machines.
  * For macOS you can use [this fork](https://github.com/fmeunier/fuse-for-macos).
* [CSpect](https://mdf200.itch.io/cspect) for ZX Spectrum Next programs.
  * Please have [hdfmonkey](https://github.com/gasman/hdfmonkey) ready for manipulating the SD card image.
  * If you're on macOS or Linux, you also need `mono` because CSpect is a .NET application.
  * Even if you have all tools in your path, you probably need to configure at least the image location (`image`) in `.pasta80.cfg`.
  * PASTA/80 will write files to a folder `pasta80.tmp` and create a custom `autoexec.bas` to manage the automatic start (backing up and restoring your original file, if needed).
* [openMSX](https://openmsx.org) for MSX programs.
  * You need a machine with MSX-DOS 2 or [Nextor](https://github.com/Konamiman/Nextor), since PASTA/80 uses a subdirectory, and openMSX needs the system ROMs of that machine. The Philips NMS 8245 with a Nextor cartridge works well, plus a memory mapper extension for MSX2 programs with overlays.
  * Configure the directory that openMSX uses as disk A: (`msxdisk`) and the machine, cartridge and extensions (`msxargs`) in `.pasta80.cfg`. Keep the directory small, since openMSX turns it into a 720K disk.
  * PASTA/80 will write files to a folder `PASTA80.TMP` and create a custom `AUTOEXEC.BAT` to manage the automatic start (backing up and restoring your original file, if needed).
* [Fab Agon Emulator](https://github.com/tomm/fab-agon-emulator) for Agon Light/Console8 programs.
  * Please note that in this case you need to configure the emulator location (`fabagon`) in `.pasta80.cfg`, and it needs to point to the *directory, not the binary*.
  * PASTA/80 will write files to a folder `pasta80.tmp` and create a custom `autoexec.txt` to manage the automatic start (backing up and restoring your original file, if needed).

As mentioned before, everything that is in your `PATH` should be detected automatically. There are some exceptions, though, so it makes sense to copy `misc/.pasta80.cfg` to your home directory and adapt it. Use the `--config` parameter to let PASTA/80 check your setup and get feedback on what is in place and what is missing.

## Application Gallery

The following screenshots show some applications compiled for the CP/M target and running in the `tnylpo` emulator.

| 2048 | Game of Life |
| :-------: | :----: |
| ![Screenshot](docs/images/2048.png) | ![Screenshot](docs/images/life.png) |

| Micro Calc | [Galactic Empire](https://github.com/stefanhaustein/empire) |
| :-------: | :----: |
| ![Screenshot](docs/images/microcalc.png) | ![Screenshot](docs/images/empire.png) |

These screenshots show some applications compiled for the ZX Spectrum 48K target and running in the Fuse emulator.

| 2048 | Game of Life |
| :-------: | :----: |
| ![Screenshot](docs/images/2048zx.png) | ![Screenshot](docs/images/lifezx.png) |

| Graphics Demo | Equation Solver |
| :-------: | :----: |
| ![Screenshot](docs/images/graphics.png) | ![Screenshot](docs/images/pqformula.png) |

The following screenshots show two applications compiled for the ZX Spectrum Next target and running in the CSpect emulator.

| Recursive Maze | 3D Hat |
| :--------: | :--------: |
| ![Screenshot](docs/images/maze.png) | ![Screenshot](docs/images/hat256.png) |

These two were compiled for the MSX target and are running in the openMSX emulator.

| 2048 | Animals |
| :--------: | :--------: |
| ![Screenshot](docs/images/2048msx.png) | ![Screenshot](docs/images/animals.png) |

The final two screenshots show two applications compiled for the Agon target and running in the Fab Agon Emulator.

| [Tale of Ancient Land](https://gitlab.com/delysio/adventure) | Mandelbrot Set |
| :--------: | :--------: |
| ![Screenshot](docs/images/adventure.png) | ![Screenshot](docs/images/mandelbrot.png) |

I also solved all puzzles of [Advent of Code 2022](https://github.com/pleumann/aoc22) with an earlier version of the compiler and made [YouTube videos](https://youtube.com/playlist?list=PLcjDDXgGeSQ6E3NLeSOH0Tn7UorYBgUOH&si=SAoOqUbi70c4ezgi) of the solutions running on the ZX Spectrum Next, in CP/M mode.

# License

**PASTA/80 Pascal Compiler**

Copyright (c) 2020-2026 by Jörg Pleumann

The PASTA/80 compiler is free software: you can redistribute it and/or modify
it under the terms of the **GNU General Public License (GPL)** as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.

* The run-time library (folder `rtl`) comes with a **linking exception** that makes sure the GPL does not transfer to binaries created using PASTA/80.

* The examples (folder `examples`) are considered **public domain** or whatever comes closest to that in your jurisdiction.

* Individual files or folders may use different licenses, so you might want to double check.

Everything is distributed in the hope that it will be useful, but WITHOUT ANY
WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS FOR
A PARTICULAR PURPOSE. See the GNU General Public License for more details.

What does this mean for you?

* You can **use the compiler**, free of charge, to build any application, open-source or proprietary, free or paid, and distribute the generated binary without restriction. You can **distribute binaries** created with PASTA/80 under a **license of your choosing**.

* You can **modify the compiler** according to your needs. If you **distribute the compiler** or parts of it, binary or source, modified or not, you have to **comply with the rules laid out in the GPL** (copyright info, source code, ...) unless the linking exception applies.

# Acknowledgements

The math48 library is copyright (c) 1980 by Anders Hejlsberg, used by [permission](https://github.com/pleumann/pasta80/issues/7).

Some assembly routines adapted from Leventhal/Saville, "Z80 Assembly Subroutines", Osborne/McGraw-Hill 1983.

Turbo Pascal is a registered trademark of Code Gear LLC / Embarcadero.

Z80 is a registered trademark of Zilog, Inc.

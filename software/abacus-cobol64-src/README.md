# Abacus COBOL 64 v2.5 — reconstructed ca65 source

Disassembly of `abacus-cobol.d64` (© 1984 K.A. Alexander / Abacus Software), for personal porting work.
All five modules reassemble **byte-identical** to the originals (`build.sh` / `build.bat` check this).

## Layout

| Path | Contents |
|---|---|
| `src/cobol64.s` | Resident module, $0803–$20D7. Fully named and commented. |
| `src/coedit.s` | Editor overlay. Entry points and commands are named, along with the **tokeniser** (`TK_*`, `SYM_*`) and de-tokeniser (`DT_*`), which the port needs. |
| `src/cosyn.s` | Compiler pass 1 overlay (environment and data division, storage allocation). Header and a few routines so far. |
| `src/cosynp.s` | Compiler pass 2 overlay (procedure division / code generator). Verb handlers are named `G_<verb>`. |
| `src/cord.s` | Runtime interpreter and debugger overlay. The interpreter core (`X_FETCH`, `X_DISPATCH`, …) and verb handlers (`X_<verb>`) are named. |
| `src/cobol64.inc` | Resident symbols, included by every overlay. |
| `orig/` | The original files extracted from the disk image, used as the reference. |
| `tools/` | The disassembler and the hint files the sources are generated from. |
| `tools/progdump.py` | Decodes a saved program (`C1<name>` + `C2<name>`): header, symbol table, storage layout and FCBs (`--data`), and source de-tokenised back to COBOL. |
| `docs/PROGRAM_FORMAT.md` | **The program / intermediate-code format**: header, line records, tokens, operand slots, symbol table, run-time model. |
| `docs/TOKENISER.md` | The COEDIT tokeniser and line store (`LN_STORE`): interface, state, dependencies, extraction plan. |
| `tools/reach.py` | Lists the code reachable from a label in a generated `.s` file and every address it references. |
| `docs/PORTING.md` | Plan for a DOS/65 text-file compiler + separate runtime, and the remaining documentation work list. |
| `tools/cobtok.py` | **Host tokeniser**: COBOL text file → `C1`/`C2` program image, byte-identical to what COEDIT builds (`TOKENISER.md` section 8). |
| `tools/coedit_ref.py`, `tools/cobcomp_ref.py`, `tools/mos6502.py` | The original tokeniser and compiler passes, run on a small 6502 emulator, as a reference. `coedit_ref.py --export` turns a saved program back into a text file. |
| `tools/tokcheck.py` | Checks `cobtok.py` against the original code: the samples, a full compile, and random programs; and its DOS/65 dialect (`--dialect dos65`: `, ` separators, `ESCAPE`) against the COEDIT of `COBC.COM` (`tools/coedit_port.py`). |
| `tools/cobc.py` | **Host cross-compiler**: COBOL text file → compiled `C1`/`C2`. For the PC6502 (table top $B1FF, SOURCE-/OBJECT-COMPUTER `DOS65`) it runs `dos65/cobc.com` on the emulator, so build `dos65/` first; `--top $CFFF` for the C64 (then `C64`) uses `cobtok.py` and the original COSYN + COSYNP, as `--engine orig` does for any program without the screen syntax. `--computer` chooses the name. |
| `dos65/` | **DOS/65 runtime** `COBR.COM` (PC6502): `cobr.s` (hand-written PEM I/O) + generated `cord.s` / `res_c64.s`; `make` there. See `docs/PORTING.md` section 5. Also the **DOS/65 compiler** `COBC.COM` (`COBC PROG` compiles `PROG.COB`; needs `COEDIT.OVL`, `COSYN.OVL`, `COSYNP.OVL` on the current drive): `cobc.s` + generated `res_cobc.s`, with the generated `coedit.s` / `cosyn.s` / `cosynp.s` built into `COEDIT.OVL`, `COSYN.OVL`, `COSYNP.OVL` (milestone 3). `dos65.inc` and `pemcon.s` are shared by both. |
| `tools/dos65sim.py`, `tools/cobrtest.py`, `tools/cobctest.py` | Run a `.COM` on the emulator with DOS/65 PEM simulated; run the samples with `COBR.COM` as a test; check `COBC.COM` against `cobc.py`. |
| `tools/mkres.py`, `tools/resneed.py` | Cut the kept resident pieces for the port; list what a module needs from the resident module. |
| `tests/samples/` | The three sample programs as text files (exported from `orig/`), plus `RELW.COB` / `RELR.COB`, relative-file tests for the DOS/65 runtime. |

## Building with make (Linux, cc65 + python3)

| Command | What it does |
|---|---|
| `make` | Builds everything: the five C64 modules in `src/`, then `COBR.COM`, `COBRV.COM`, `COBC.COM` with its three `.ovl` files, and the sample programs in `dos65/` |
| `make compare` | Builds `src/` and checks that every module is byte-identical to `orig/` |
| `make test` | Builds `COBR.COM`, `COBRV.COM` and `COBC.COM` with its overlays and runs `tools/cobrtest.py` (the samples with the runtime) and `tools/cobctest.py` (the compiler against `cobc.py`), on the emulator with DOS/65 simulated |
| `make clean` | Deletes everything that was built, in both directories |
| `make cleandust` | Deletes the intermediate files (`.o`, `.map`, `.lst`) and keeps the built programs |

The same targets work inside `src/` or `dos65/` for that directory alone (`compare` exists only in `src/`, `test` only in `dos65/`). In `dos65/`, `make` gives `cobr.com`, `cobrv.com`, `cobc.com` with `coedit.ovl`, `cosyn.ovl` and `cosynp.ovl`, plus `ADDING`, `BUILDD1`, `LISTD1`, `RELW`, `RELR` and `FORM` as `.C1`/`.C2` files, compiled with `tools/cobc.py` for the PC6502 (table top $B1FF). One `ld65` run writes `cobc.com` and its three overlays, and the Makefile names all four as targets of that rule, so a missing or out-of-date `.ovl` file is rebuilt too. BUILD-DATA1 and LIST-DATA1 get shorter names because DOS/65 names have at most 8 characters. See the next section for using them on DOS/65.

## Compiling and running on DOS/65 (PC6502)

### Files to copy

| File | Needed for |
|---|---|
| `dos65/cobc.com` | the compiler, `COBC` |
| `dos65/coedit.ovl`, `cosyn.ovl`, `cosynp.ovl` | the compiler's three overlays. They must come from the same build as `cobc.com`; COBC refuses others (`NOT FROM THIS BUILD OF COBC.COM`) |
| `dos65/cobr.com` | the runtime, `COBR`, for a serial (ANSI/VT100) terminal or the ESP console |
| `dos65/cobrv.com` | the same runtime for the PC6502's own video card, `COBRV` (only the screen handling differs). Use it instead of `COBR` when the console is the video card |
| your `.COB` sources | text files, see below |

Put the compiler and its overlays on the drive you run COBC from, because COBC loads the overlays from the current drive. Either write the files into the disk image on the PC, for example `cpmcp -f wbw_hd512 DOS65_6502PC.IMG dos65/cobc.com dos65/*.ovl dos65/cobr.com 0:`, or send them over the serial line with XMODEM (`XMR`). XMODEM pads each file to a whole block (128 bytes, or 1 KB with XMODEM-1K); that is fine, as COBC ignores the padding of an overlay.

### Compile

```
A>COBC PROG            compiles PROG.COB into PROG.C1 and PROG.C2
A>COBC B:PROG.CBL      another drive or file type; the output goes to the drive of the source
A>COBC PROG L          also writes a printable listing, PROG.LST
A>COBC PROG P          also prints the listing on the DOS/65 list device
```

A good compile shows where the program goes:

```
COBOL 64 COMPILER FOR DOS/65
**START SYNTAX
PROG.C1  $6500-$6A53
PROG.C2  $AF87-$B1FF  (17715 BYTES FREE)
```

When there are errors, nothing is written (an older `PROG.C1`/`PROG.C2` is left as it was):
* A line the tokeniser rejects is shown with its line number, for example `000600 **INVALID ENTRY`. COBC goes on through the rest of the file and then prints `NOT COMPILED`.
* Errors found by the compiler passes are shown with the source lines before them (up to eight, as the C64 shows them): `********INVALID ENTRY` (or another message) goes under the line it belongs to. The output ends with `NOT COMPILED`.

**The listing** (`L` or `P`) has every line of the source as the compiler reads it: the 6-digit line number (columns 1-6, or 000100, 000200, … for a source without numbers), then columns 7-80 as typed. Each message is under its line, whether it comes from the tokeniser or from the compiler. The listing ends with what COBC prints at the end (the `.C1`/`.C2` lines and bytes free, or `NOT COMPILED`). It has pages of 66 lines: a header (`COBOL 64 COMPILER FOR DOS/65   PROG.COB   PAGE n`), a blank line, up to 58 lines, and a form feed between pages and at the end. It is written also when the program has errors, and the `.C1`/`.C2` files are the same with or without it. On the PC, `tools/cobc.py PROG.COB --lst` writes the same `PROG.LST`.

### Run

```
A>COBR PROG            loads PROG.C1 and PROG.C2 and runs the program
A>COBR PROG D          the same under the debugger
```

Both files are needed. Data files named in `VALUE OF FILE-ID` are on the current drive (`DRIVE-8`, or B:, C:, D: for `DRIVE-9` … `11`) and get the type `.DAT` when the name has none. `DISPLAY` goes to the console, and output to the printer goes to the DOS/65 list device. See `docs/PORTING.md` section 5.2 for the details.

A program that reads single keys (`ACCEPT-1-KEY`) takes RETURN as a key like any other. ADDING is one: type an amount and end it with `+`, `-`, `S`, `T` or `E`, without RETURN (for example `12.50+`). A RETURN becomes part of the next entry, which then gives `INVALID ENTRY`.

### Debugger

`COBR PROG D` starts COBOL 64's own debugger. It shows a menu; type the number of a choice and RETURN:

| Choice | What it does |
|---|---|
| 1 START-PROG | run from the start (again, after the end) |
| 2 RESUME-PROG | go on after a breakpoint or a single step |
| 3 SINGLE-ON / 4 SINGLE-OFF | single step: RETURN runs one statement, any other key goes back to the menu |
| 5 EXIT | back to DOS/65 |
| 6 / 7 / 8 BREAK1-3 | stop before a line: give its line number (`3400` or `003400`). An empty answer is refused; RESET-OPTIONS clears the breakpoints |
| 9 OPTIONS | list the settings |
| 10 / 11 TRACE-ON-LINE / TRACE-OFF-LINE | turn trace on or off when the program reaches a line |
| 12 / 13 TRACE-FAST / TRACE-SLOW | trace speed |
| 14 / 15 TRACE-ON / TRACE-OFF | trace every statement, or not |
| 16 RESET-OPTIONS | no breakpoints or trace lines, single step off, trace on and fast |

Trace is on at the start. Each statement is shown as `T=002500 DISPLAY CLEAR-HOME-CODE`, and the new value of a field that is stored into as `C=...`. A breakpoint shows `B=` and its line number. The statements `DEBUG-BREAK`, `DEBUG-TRACE-ON` and `DEBUG-TRACE-OFF` in a program only act in the debugger. The menu text is laid out for the C64's 40 columns, so on an 80-column terminal its lines have gaps.

### Writing the source

* **Format:** an ordinary text file in COBOL reference format. Column 7 holds `*` or `/` for a comment line, Area A starts in column 8 and Area B in column 12, and only the first 80 columns are read. Lines may end in CR LF, LF or CR, and a ^Z ends the file. Tabs go to every 8th column, so one tab at the start of a line reaches column 9, inside Area A.
* **Typing a source on DOS/65:** columns 1-6 are not part of the program, so a line typed from column 1 loses its first six characters and is rejected (`**INVALID ENTRY` on every line). The easiest way is tabs: one tab before division and section headers, paragraph names and `01`/`77` levels (column 9, in Area A), two tabs before statements (column 17, in Area B):

  ```
  <tab>identification division.
  <tab>program-id. hello.
  <tab>environment division.
  <tab>configuration section.
  <tab>source-computer. dos65.
  <tab>object-computer. dos65.
  <tab>data division.
  <tab>procedure division.
  <tab>start-up.
  <tab><tab>display "hello from dos/65".
  <tab><tab>stop run.
  ```

  `COBC HELLO` then `COBR HELLO` prints `hello from dos/65` (text in quotes keeps its case).
* **Line numbers:** if every line has 6 digits in columns 1-6, they are the line numbers (and their order decides the order of the lines). Otherwise columns 1-6 are ignored and the lines are numbered 100, 200, … in file order.
* **Case:** lower case is changed to upper case, except inside `"…"` and in comment lines.
* **What COBOL 64 accepts:** it is the C64 compiler, unchanged apart from the computer name and the screen handling below.
  * `SOURCE-COMPUTER` and `OBJECT-COMPUTER` must say `DOS65` (any other name, `C64` too, is `**INVALID ENTRY`). Sources written for the C64 need these two lines changed.
  * Files are `ASSIGN TO DISK-1541 DRIVE-8` (or `PRINTER-1525`).
  * In a relative file with sequential access, write `ACCESS MODE IS SEQUENTIAL` before `ORGANIZATION IS RELATIVE` or give a `RELATIVE KEY`, and give every `WRITE` an `INVALID KEY` (see `docs/PORTING.md` section 5.2).

  `tests/samples/*.COB` are working examples.
* **Names:** a program name is at most 8 characters, as any DOS/65 file name.

The PC can do the same with `tools/cobc.py PROG.COB`, which runs `COBC.COM` on the emulator (see `docs/PORTING.md` milestone 2 and milestone 5 step 5). The `.C1`/`.C2` files are the same as COBC's on the PC6502, so you can compile on either side and run with `COBR`.

### Screen handling (forms)

The screen syntax of Microsoft COBOL-80, with `COBR` on an ANSI/VT100 terminal (serial or ESP console) or with `COBRV` on the PC6502's video card:

```
DISPLAY (row, col) item (row, col) item ...      DISPLAY (1, 1) ERASE.
ACCEPT (row, col) item [WITH] [PROMPT] [UPDATE] [AUTO-SKIP]
       [[ON] ESCAPE imperative-statement]
ACCEPT-1-KEY (row, col) item
```

* **Position:** `(row, col)`, counted from 1, before any item. Each is a number or a numeric item without decimals, optionally `+` or `-` a number: `(R + 1, C - 2)`. 0 or less counts as 1, more than 255 as 255. Put a space after the comma.
* **ERASE**, as an item of DISPLAY, clears from the cursor to the end of the screen, so `DISPLAY (1, 1) ERASE` clears the whole screen.
* **ACCEPT** with a position or an option edits the item in a field of its size (at most 80) at the cursor. Typed characters fill it from the left (in upper case); a full field beeps and takes no more; BS or DEL deletes the last character; RETURN ends the field.
  * `PROMPT` shows the empty places as `_` while typing.
  * `UPDATE` starts from the item's value instead of spaces, so RETURN alone keeps it.
  * `AUTO-SKIP` ends the field when it is full.
  * ESC also ends the field. With `ON ESCAPE` the statement after it runs (`GO TO`, `DISPLAY`, …, up to the period); without it ESC is RETURN. As with `ON ERROR` of `FILTER-NUMERIC`, an `ACCEPT … ON ESCAPE` cannot be inside an `IF`.
  * An alphanumeric item gets the field as typed.
  * A **numeric item** (`PIC 9…`, signed or with decimals, or numeric edited such as `ZZ,ZZ9.99`) gets the number typed. The field is as wide as the item shows (digits, plus a place for the decimal point and the sign where the picture has them), and `UPDATE` starts from the item's value. On RETURN, spaces and `$ * + , /` are ignored, a `-` makes the number negative, and the value is stored aligned on the decimal point (`12.5` into `9(3)V99` is 012.50). The field then shows the value stored. Text that is not a number, has too many digits before or after the point, or is negative for an unsigned item beeps and stays in the field. ESC stores the number too, or leaves the item as it was if the text is not a number.
  * A numeric item with decimals can be accepted only with a position or an option (`ACCEPT (5, 1) AMOUNT`); a plain `ACCEPT AMOUNT` of such an item is an error, as on the C64.
* **ACCEPT without a position or options** reads a line as before, with no numeric conversion (use `FILTER-NUMERIC` there).
* ERASE, WITH, PROMPT, UPDATE and AUTO-SKIP are recognised by their text in these places, so do not use them as data names.
* **On the video card (`COBRV`)** the screen is 24 rows of 80 or 40 columns, and a position past it counts as its last row or column. A full field does not beep (the card has no bell). ERASE anywhere but at (1, 1) leaves the last cell of the screen as it was, because writing there scrolls the screen.

`tests/samples/FORM.COB` uses all of it.

## Workflow

The `.s` files are **generated**. Names and comments live in `tools/n_*.py`, and code/data hints live in `tools/h_*.py`. After editing those files, run `tools/regen.sh`, which regenerates the sources and verifies them.
Once the annotation is complete, stop regenerating and switch to editing `src/*.s` by hand for the port.

Useful helpers: `tools/peek.py <prg> <from> <to> [x]` for a quick disassembly or hex dump, `tools/gaps.py` to list unclassified bytes, and `tools/spec.py` to suggest likely code inside the gaps.

## Architecture

```
$0803-$20D7  COBOL 64   resident: menu, FCB I/O layer, overlay loader, BCD helpers,
                        reserved-word table (shared by all overlays)
$20D8-$64xx  overlay    COEDIT ('E') | COSYN ('S') | COSYNP ('P') | CORD ('D')
                        CUR_OVERLAY ($0EAF) records which one is loaded
$6500-       program    header (PH_*) + source/intermediate code   -> saved as C1<name>
     -$CFFF  tables     data-name / literal tables, built downward -> saved as C2<name>
```

* **Compile/run chain:** menu RUN → `RUN_COSYN` → pass 1 → `COMPILE_NEXT` → `RUN_COSYNP` → pass 2 → `COMPILE_NEXT` → `JMP (AFTER_COMPILE)` → offer save → `START_CORD`.
* **Intermediate code = tokenised source.** The editor tokenises every line as it is entered: reserved words become tokens, and names and literals become `$0A`+pointer into the symbol table at $CFFF. CORD interprets these lines directly. COSYN fills in the data-name entries, and COSYNP only fills the operand slots after IF/ELSE/ON ERROR/AT END/INVALID KEY. Statement tokens $10–$2F index COSYNP's `G_VERB_TABLE` (check) and CORD's `X_VERB_TABLE` (execute). Full details are in `docs/PROGRAM_FORMAT.md`.
* **Arithmetic** is packed BCD in decimal mode. Field descriptors carry a class in their high nibble, and that class is dispatched through small tables (CORD $2FC3, COSYNP $2436).
* **Calling conventions:** `PTR1` ($FB) and `PTR2` ($FD) pass pointer arguments. `RESULT` ($28) is 0 on success. X/Y hold an FCB address for I/O, with C=1 on error. `KEY_LOOKUP` is a keyword dispatcher used by the menu, the editor and the debugger.
* The program itself looks compiler-generated. The repeated `cmp / beq / bcs / bcc` triples are generated three-way IFs, and `$0F91` holds a single-character literal pool.
* **Undocumented features:** the menu command `CRIP` imports source from a SEQ file `CS<name>`, and the editor command `EBRK` jumps to a BRK at $171D (a machine-language monitor hook).

## Porting to DOS/65: what is machine-specific

1. **I/O layer (`IO_SETUP` … `DOS_POSITION`, $0B9E–$0DF2).** These routines are the only callers of OPEN, CHKIN, CHROUT, GETIN, READST and the related KERNAL calls. Keep the 12-byte FCB interface (documented above `IOB`) and re-implement the following routines on top of PEM:
   * `IO_OPEN`
   * `IO_READ`
   * `IO_WRITE`
   * `IO_CLOSE`
   * `IO_GETKEY`
   * `DOS_POSITION`, which becomes a random-record seek for the REL-file support behind `ORGANIZATION RELATIVE`
   Device 0/3 maps to console in/out, device 4 to the list device, and device 8 to disk files.
2. **Load/save (`DISK_LOAD`, `DISK_SAVE`, `SCRATCH_FILE`, `LOAD_OVERLAY`).** These use KERNAL LOAD/SAVE and the "S:" scratch command. Replace them with PEM file reads and writes, and with PEM delete.
3. **Screen.** `PRINT_LINE` uses PLOT to row 24. Replace it with CR/LF output. CORD calls PLOT only for debugger/trace output; DISPLAY writes raw bytes with no automatic newline, so PETSCII control codes used by programs need mapping. COSYN and COSYNP make no direct KERNAL calls.
4. **Memory.** `PRINT_LINE_RAM` banks the BASIC ROM out, which DOS/65 doesn't need. The fixed addresses $20D8, $6500 and $CFFF have to fit the DOS/65 TPA, so either relocate them by changing the `.org` lines (all internal references are already symbolic) or build the map around the TPA.
5. **Disk-device keywords** in COSYN (`DISK-1541`, `PRINTER-1525`, `DRIVE-8`…`11`) map onto DOS/65 drive letters.

## Status / next steps

- [x] Byte-exact reassembly of all modules
- [x] Resident module named and commented
- [x] Overlay entry points, dispatch tables, verb handlers and editor commands named
- [x] Intermediate-code format, program header and symbol table documented (`docs/PROGRAM_FORMAT.md`), with a decoder (`tools/progdump.py`) that reproduces all three sample programs
- [x] Tokeniser / line-store interface and dependencies documented (`docs/TOKENISER.md`)
- [x] Tokeniser, symbol-table routines and CORD interpreter core named
- [x] Tokeniser: internals of `PIC_PARSE` (picture classification and size, `docs/TOKENISER.md` section 7)
- [x] Porting milestone 1: host tokeniser `tools/cobtok.py`, checked byte for byte against the original code (`tools/tokcheck.py`)
- [x] Milestone 2 (PC6502), step 1: table top is a build setting (`ca65 -D TABLE_TOP=$B7FF`)
- [x] Milestone 2, step 2: host cross-compiler `tools/cobc.py`
- [x] Milestone 2, steps 3-4: `COBR.COM` runtime (`dos65/`), tested on the emulator with simulated PEM (`tools/cobrtest.py`)
- [x] Milestone 2, step 5: test on PC6502 hardware (all five samples; printer output not yet seen)
- [x] Milestone 3, DOS/65 compiler `COBC.COM` (`COEDIT`/`COSYN`/`COSYNP` as overlays): byte-identical to `cobc.py` on the emulator (`cobctest.py`), tested on PC6502 hardware with the five samples, an error listing and a source typed on DOS/65
- [x] Relative files in the DOS/65 runtime (1541 layout, extent seek; `RELW`/`RELR` in `cobrtest.py`)
- [x] COSYN: phases, SELECT/FD and the 49-byte FCB, data entries, OCCURS descriptors, storage allocation (`docs/PROGRAM_FORMAT.md` §6, `progdump.py --data`)
- [ ] COSYN: nested-OCCURS level-stack details
- [ ] COSYNP: per-verb checks and slot filling, error reporting
- [x] CORD: operand resolver and subscripts, sign representation, VALUE init, OPEN/CLOSE/READ status codes, external interface (`docs/PROGRAM_FORMAT.md` §7-8)
- [x] CORD: MOVE, numeric store, edited pictures (flag byte and rules), ROUNDED / ON SIZE ERROR
- [x] CORD: DISPLAY / ACCEPT / ACCEPT-1-KEY / FILTER-NUMERIC
- [x] CORD: PERFORM frame, WRITE / ADVANCING
- [x] CORD: IF conditions, ELSE and the shared imperative exits
- [ ] CORD: relative-file paths (status 23/24), SET, alphabetic/alphanumeric-edited MOVE (the debugger's entry points and menu are named)
- [x] Milestone 4, the debugger: `COBR PROG D` (CORD unchanged; tested in `cobrtest.py`)
- [x] Milestone 5, screen handling (MS-COBOL `DISPLAY (row, col)`, `ERASE`, `ACCEPT (row, col) ... WITH PROMPT/UPDATE/AUTO-SKIP ON ESCAPE`): steps 1 (room for the screen code: table top $B3FF, since step 7 $B1FF), 2 (tokeniser), 3 (compiler), 4 (COBR, ANSI terminal, tested on the PC6502), 5 (`cobc.py`, FORM sample, tests) and 6 (`COBRV` for the PC6502's video card) done, all tested on the PC6502; 7 (numeric fields, table top $B1FF) done on the emulator; `docs/PORTING.md` has the details
- [x] DOS/65 I/O shim (the PEM layer of `COBR.COM` and `COBC.COM`, milestones 2-3)
- [x] Milestone 6, a printable compile listing: `COBC PROG L` writes `PROG.LST`, `COBC PROG P` prints it (on the emulator; to be tried on the PC6502)
- See `docs/PORTING.md` for the target architecture and milestones

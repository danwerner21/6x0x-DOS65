# Porting plan: DOS/65 text-file compiler + run-time

Goal: compile a COBOL **text file** into an intermediate program file and run
that file with a separate run-time program on a 6502 DOS/65 machine. The
interactive editor is not a goal.

Read `PROGRAM_FORMAT.md` first; `TOKENISER.md` covers the tokeniser. The main finding there drives this plan: the
"intermediate code" is the **tokenised source** plus a symbol table, and the
tokeniser lives in the editor overlay.

---

## 1. Target architecture

```
                 COBC.COM  (compiler)                              COBR.COM (runtime)
 PROG.COB ──► [line reader] ─► [tokeniser] ─► [pass 1] ─► [pass 2] ─► PROG.CIX ──► [CORD]
 CR/LF text    pad to 74-col    from COEDIT    COSYN      COSYNP       C1+C2       interpreter
               reference fmt    TK_*/SYM_*                             image       + FCB I/O layer
```

| Piece | Origin | Keep / change |
|---|---|---|
| Line reader | new (replaces `ED_IMPORT` + `INPUT_LINE`) | Read a text line through PEM, expand tabs, pad or truncate to columns 7-80, generate BCD line numbers (or take them from columns 1-6 if present) |
| Tokeniser | COEDIT: `TK_LINE_START`…`TK_C8_WORD`, `TK_CLASSIFY`, `TK_FIND_RESERVED`, `SYM_FIND`, `SYM_ADD`, `TK_EMIT_*`, plus the code that links the finished record into the line list | Extract from COEDIT. Pure 6502 except for its input buffer |
| Reserved words | resident `RESERVED_WORDS` | Keep as is (shared by every stage) |
| Pass 1 | COSYN | Keep. Change the device/drive keywords (`DISK-1541`, `PRINTER-1525`, `DRIVE-8..11`) to DOS/65 equivalents |
| Pass 2 | COSYNP | Keep as is (no machine dependencies expected; to be confirmed) |
| Output writer | new (replaces `CMD_SAVE` / `DISK_SAVE`) | Write C1 ($6500…PH_CODE_END-1) and C2 (PH_TAB_PTR…TABLE_TOP), as one file or two |
| Runtime | CORD minus the debugger menu | Keep the interpreter. The debugger (`X_DEBUG_*`, BREAK/TRACE/SINGLE-STEP, the `$5B6C` menu) is optional |
| I/O layer | resident `IO_SETUP`…`DOS_POSITION` | Re-implement on PEM behind the same 12-byte FCB interface (see README) |
| BCD helpers, `KEY_LOOKUP`, `PRINT_LINE`, `INPUT_LINE` | resident | Keep. `PRINT_LINE` becomes CR/LF output |

The two existing hand-offs map directly onto this design:

* Compiler → runtime: today the hand-off is "`C1`/`C2` in memory, load CORD".
  In the port it becomes "write `C1`+`C2` to a file, `COBR` loads it". The
  `CMD_GET` path (`DISK_LOAD` of C1 then C2) already restores a complete
  runnable program, so the format is known to be self-contained.
* Text → tokens: `ED_IMPORT` already feeds a text file line by line to the
  tokeniser. The new compiler front end does the same thing without the
  editor around it.

## 2. Memory layout options

All of COBOL 64 uses absolute addresses: $20D8 for the overlay area, $6500
for the program, $CFFF for the table top. The program image also contains
absolute pointers (line links, symbol references, slot addresses), so an
image built for one base address only runs at that base.

1. **Simplest:** keep $6500 and $CFFF, and make the DOS/65 TPA cover
   $6500-$CFFF. The overlays move to wherever the TPA starts, by changing their
   `.org`. Because the program image keeps its addresses, a file compiled on
   the C64 runs unchanged, which helps a lot with testing.
   **Not possible on the PC6502**: DOS/65 starts at $B800 there (section 2.1).
2. **Relocate:** pick new constants for the program base and table top.
   Both compiler and runtime must agree. **Chosen for the PC6502**, moving
   only the table top (section 2.1).
3. **Relocatable images** (later): add a relocation pass to the loader.
   Every pointer in the image can be found by walking the line list and the
   symbol table with the rules in PROGRAM_FORMAT.md, which is exactly what
   `progdump.py` does.

### 2.1 Target: PC6502

The first DOS/65 target is the PC6502 (`P:\6x0x-DOS65\6502PC_firmware`).

| Range | Use |
|---|---|
| `$0000-$00FF` | Zero page. DOS/65 uses `$02-$0B`, `$2C-$45`, `$EC-$F5`; COBOL 64 uses `$28-$2A`, `$62-$69`, `$FB-$FE` (and `$00`/`$01`, to be removed). No overlap |
| `$0100-$01FF` | Stack; warm boot `JMP` at `$0100`, PEM entry `$0103`, default FCB `$0107`, default buffer `$0128-$01A7` |
| `$0200-$07FF` | BIOS buffer, low code (`$0300`), host buffer, driver work area |
| `$0800-$B7FF` | **TEA**: `.COM` files load and start at `$0800`. About 44 KB |
| `$B800-~$D98B` | DOS/65: CCM + PEM + SIM (`STARTOS = $B800`). A warm boot does not reload CCM, so a program must leave all of it alone |
| `$C000`…, `$EF00`, `$F000-$FFFF` | Banked drivers, I/O space, ROM, vectors |

Layout for the port:

```
$0800        COBR.COM / COBC.COM: start-up, the resident pieces, PEM shim
 ...         CORD (runtime) or tokeniser + COSYN/COSYNP (compiler)
$6500        program image C1: header, tokenised lines, code   (unchanged)
   ↓ ↑
$B1FF        TABLE_TOP: top of the tables (C2), $CFFF on the C64
$B200-$B7FF  COBR: screen handling (milestone 5)
```

Programs get about 19.5 KB ($6500-$B1FF) instead of about 27 KB on the C64.
The top was $B7FF until milestone 5, then $B3FF until its step 7; programs
compiled for an older top must be compiled again, and COBR refuses them.
The base can move down later, once the resident code is trimmed, but that
is a second change to the program header addresses, so it is left for now.

**Finding (step 1 of milestone 2):** only four instructions in the whole
program know where the table top is. COSYN, COSYNP and CORD find the table
through the program header (`PH_TAB_START`, `PH_TAB_PTR`); their `#$D0`
immediates are the indentation token (`$Dn`), not addresses.

| Where | Instruction | Purpose |
|---|---|---|
| COEDIT `ED_NEW_PROGRAM` $2258 | `sta TABLE_TOP` | $FF end mark of an empty table |
| COEDIT `ED_NEW_PROGRAM` $225B/$2260 | `lda #<TABLE_TOP` / `#>TABLE_TOP` | `PH_TAB_START` of an empty program |
| resident C2 save $1422/$1426 | `lda #<TABLE_TOP` / `#>TABLE_TOP` | end address of the C2 file |

These are now written with the symbol `TABLE_TOP` (hint `CONFIG`/`IMMSYM`
in `n_coedit.py`/`n_cobol64.py`, emitted by `dis65.py` as an `.ifndef`
default of $CFFF). `make` still builds the original binaries; a PC6502 build
assembles with `ca65 -D TABLE_TOP=$B7FF` (in a Makefile: `$$B7FF`), which
changes exactly the high bytes at $225A, $2261 and $1427.

On the host, `cobtok.py --top $B7FF` and `tokcheck.py --top $B7FF` use the
moved top; the reference runs patch the same bytes in the original code
(`coedit_ref.TOP_BYTES`). With the top at $B7FF all checks pass, and ADDING
compiled by the original COSYN + COSYNP equals the C64 file except for 147
pointers into the table, each moved by exactly -$1800. So the compiler
passes work unchanged with a moved table top.

Open item: COSYNP $3B7D does `jsr $D390` (inside DOS/65 on the PC6502)
after printing an error, but only when `LIB_FLAG_171A` = 1. Only the editor
command `EC_PDESC` sets that flag, so the editor-less compiler never gets
there; the call can be removed in the port.

Because the compiler is now one program without an editor, it no longer
needs an overlay scheme for the editor. COSYN (16 KB) and COSYNP (9 KB), plus
the tokeniser part of COEDIT, can still be loaded one after another if the
TPA is tight, the way `COMPILE_NEXT` chains them today.

## 3. What to verify next (documentation work list)

Ordered by how much the port depends on it.

1. ~~**Tokeniser record linking.**~~ Done: `LN_STORE` / `LN_FIND` /
   `LN_APPEND`, see `TOKENISER.md` section 1.
2. ~~**Tokeniser inputs and outputs.**~~ Done: `TOKENISER.md` sections 3-4
   (state variables, code ranges, resident dependencies, no UI calls).
   `PIC_PARSE` is in section 7.
3. ~~**COSYN.**~~ Mostly done: phases, SELECT/FD, the 49-byte FCB, data
   entries, levels, OCCURS descriptors, INDEXED BY cells, VALUE checks and
   storage allocation are in `PROGRAM_FORMAT.md` sections 6.1-6.3, and the
   routines are named in `n_cosyn.py`. `progdump.py --data` shows the
   result. Still open:
   * how the level stack (`LVL_PUSH`, `ASSIGN_ADDRS`, $3934-$3E47) handles
     nested OCCURS;
   * FCB bytes +12…+15 and +20.

   **Port impact:** the device words are plain text constants at the start
   of COSYN (`K_DISK_1541`, `K_PRINTER_1525`, `K_DRIVE_8`…`K_DRIVE_11`).
   The FCB gets device 8 or 4, an LFN from 8 to 14, and a drive from 8 to
   11. A DOS/65 version can keep this syntax and have the runtime's I/O
   layer map device/drive to a DOS/65 drive letter, or change the
   constants (same length or shorter) and the values stored. Error output
   goes only through `PRINT_LINE` / `PRINT_OUTBUF`.
4. **COSYNP.** Per-verb checks (`G_*`), how slots are filled, and the error
   reporting format (line number + message?).
5. **CORD.** Done so far (see `PROGRAM_FORMAT.md` sections 7-8):
   * the operand resolver `X_OPERAND` (group vs. PIC: info > 9999),
     subscripts, and the sign in the first digit's high nibble;
   * the 37-byte arithmetic work areas;
   * VALUE initialisation (`X_INIT_DATA`);
   * OPEN/CLOSE/READ file-status codes and the CBM DOS name OPEN builds;
   * MOVE, numeric storing, the edited-picture flags and rules,
     ROUNDED and ON SIZE ERROR;
   * the complete list of calls outside CORD.

   Still open:
   * byte-level details of the edit engine (the rules are in
     `PROGRAM_FORMAT.md` 7.2) and `X_MOVE_ALPHA_EDIT` (`$A4`/`$E3`
     receivers);
   * the relative-file paths (`23`/`24`);
   * SET (index updates).

   **Port impact:** the runtime needs exactly these resident pieces:
   * the `IO_*` routines, always called with `SEQ_FCB`. They receive a
     CBM DOS name such as `DATA1,S,W"`, so the DOS/65 layer must parse it;
   * `IO_ERR_A` = $FF for end of file and `IO_ERR_ST` = $80 for device not
     present;
   * `PRINT_LINE`, `PRINT_OUTBUF` and `INPUT_LINE`;
   * nothing for `PLOT` unless the debugger is kept; DISPLAY writes raw
     bytes, so PETSCII control codes in programs (CHR 13/147/18/146) need
     a mapping to the DOS/65 terminal;
   * the BCD helpers;
   * an exit in place of `MAIN_MENU`.

Already checked: direct KERNAL calls outside the resident I/O layer.
* **COSYN, COSYNP: none.** All their I/O goes through the resident module.
* **CORD: 3 x `PLOT`** ($2AFC, $2B20, $516C). These read and set the cursor
  column after DISPLAY, but the column is only used to restore the cursor
  after debugger/trace output. Without the debugger they can be dropped.
* **COEDIT:** `STOP`/`UDTIM` (break key during LIST), `CHKOUT`/`CHROUT` at
  $397D (drive command sent by CRUNCH) and `PLOT` (screen editor). None of
  these are in the tokeniser.

## 4. Suggested milestones

1. ~~**Host-side prototype (no 6502 needed):**~~ Done, see `TOKENISER.md`
   section 8. `tools/cobtok.py` turns a text file into C1/C2 images
   byte-identical to what COEDIT produces. `tools/tokcheck.py` proves it
   against the original code on a built-in 6502 emulator: the samples
   (exported with COEDIT's own `DT_LINE`) and random programs. The original
   COSYN + COSYNP compile the images, and ADDING comes out byte-identical to
   the compiled program saved on the C64. Not done: running the images with
   CORD, which needs the console and disk I/O behind it. That is the I/O
   layer of milestone 2.
2. **DOS/65 runtime first (PC6502):** CORD + resident pieces + PEM I/O
   shim, with the layout of section 2.1. The test programs are the samples
   in `tests/samples/`, compiled on the host for the moved table top.
   1. ~~**Table top as a build setting.**~~ Done, see section 2.1.
   2. ~~**Host cross-compile.**~~ Done: `py -3 tools/cobc.py PROG.COB`
      runs `cobtok.py` and then the original COSYN + COSYNP on the emulator,
      and saves the compiled `PROG.C1`/`PROG.C2` the way the C64 does. The
      default table top is $B7FF; `--top $CFFF` gives files a C64 can load,
      and for ADDING these are byte-identical to `orig/C1ADDING.prg` +
      `C2ADDING.prg`. Messages from both stages are printed (the compiler
      prints its listing with each message under the line it belongs to),
      and nothing is written when there are errors (exit status 1).

      Found on the way: COSYN accepts only `C64` after SOURCE-COMPUTER and
      OBJECT-COMPUTER (`K_COMPUTER_NAME` at $4276: length byte + text,
      compared over 4 bytes; any other name is `INVALID ENTRY`).

      Since changed: the DOS/65 port wants `DOS65`. In the generated
      `cosyn.s` the name (`lda COMPUTER_NAME,y` at $2435) and the bytes
      compared (`cpy #COMPUTER_NAME_SIZE` at $2441) are build settings,
      `K_COMPUTER_NAME` and 4 by default, so the C64 build is unchanged;
      `dos65/cobc.s` sets them to `K_DOS65` (`.byte 5,"DOS65"`) and 6.
      `cobc.py` patches the original COSYN on the emulator the same way
      (`cobcomp_ref.compile_image(..., computer=)`: DOS65 by default, C64
      with `--top $CFFF`, or `--computer NAME`). The samples in
      `tests/samples` say `DOS65`; `tokcheck.py` reads them with `C64` for
      its comparisons with the C64 files in `orig/`. Verified on the
      PC6502: HELLO with `DOS65` compiles and runs, with `C64` it is refused.
   3. ~~**`COBR.COM`.**~~ Done, see section 5. `COBR ADDING` loads
      `ADDING.C1` and `ADDING.C2` and runs them with the original CORD.
   4. ~~**Host test.**~~ Done: `tools/dos65sim.py` runs a `.COM` file on the
      emulator with PEM simulated and a folder as the disk, and
      `tools/cobrtest.py` runs the three samples with it (section 5.4).
      This also covers running images with CORD, which milestone 1 left
      open.
   5. ~~**On the PC6502.**~~ Done (2026-12-06): ADDING, BUILDD1, RELW and
      RELR give the same output as on the emulator, RELW/RELR including the
      second extent, and `TYPE DATA1.DAT` shows the records BUILDD1 wrote.
      LISTD1 runs to the end. Its output goes to the parallel port
      (PEM 5 → BIOS `LPT_OUT`, which drops characters after a timeout when
      no printer is ready), so the printed listing is still to be seen.
      Also still open: the console on ESP and video, and what a `BRK` (the
      runtime's fatal errors) does there.
3. **DOS/65 compiler (`COBC.COM`):** `COBC PROG` reads `PROG.COB` and
   writes `PROG.C1`/`PROG.C2`, the same files `cobc.py` makes on the host.
   It keeps the C64 structure: a resident part at $0800-$20D7 (PEM shim,
   line reader, image writer, the resident pieces the compiler uses) and
   the original overlays loaded at $20D8 one after the other: COEDIT for
   the tokeniser, then COSYN, then COSYNP. Together they are far too big
   for the TEA at once (15 + 16 + 9 KB), and loading them as overlays
   needs no change to their code. The driver does what the host harnesses
   `coedit_ref.py` and `cobcomp_ref.py` do around the original code:

   ```
   load COEDIT.OVL, ED_NEW_PROGRAM
   for each line of PROG.COB: INBUF = line number + columns 7-80, LN_STORE
   RUN_COSYN: load COSYN.OVL, run it; it chains COSYNP (COMPILE_NEXT)
   JMP (AFTER_COMPILE): no errors -> write PROG.C1 / PROG.C2
   ```

   1. ~~**Prepare the overlays.**~~ Done:
      * `reach.py` from the entry points the compiler uses (`ED_NEW_PROGRAM`
        and `LN_STORE` in COEDIT, the start of COSYN and COSYNP) gives the
        resident symbols they really need. Of the editor-only references
        that COEDIT has, none are reached.
      * Five immediates were paired with the wrong label by the
        disassembler. They were harmless on the C64 but would point at the
        wrong place once the resident part moves: COEDIT $41E6
        (`#>NAME_TEXT`), $53E4, COSYN $5768 and COSYNP $3B55 (`#>LINE_NUM`),
        plus COEDIT $42D1 (`#>D4133`, inside COEDIT). They now carry
        `IMMSYM` hints; the C64 bytes are unchanged. CORD has none.
      * `regen.sh` writes port copies of COEDIT, COSYN and COSYNP to
        `dos65/` (`--port`, as for CORD). None of them has a raw
        absolute operand left in the resident range (for immediates,
        see step 2).
      * COSYN has the same `lda $00` bug as COEDIT's `PIC_COUNT_FROM`
        (COSYN $4A44, its copy of the picture counter). COBC sets `$00` to
        $2F, the value on a C64, so that it compiles exactly as the C64
        and `cobc.py` do.
      * Not reached in a compiler without the editor: COSYN $5790
        `jsr $3036` (into COEDIT) and COSYNP $3B7D `jsr $D390`. Both run
        only with the editor loaded and `LIB_FLAG_171A` = 1.
   2. ~~**Build:**~~ Done:
      * `dos65/cobc.s` is the resident part. It holds the start-up, the
        compile chain (`RUN_COSYN`, `COMPILE_NEXT`, as at $18BE-$191D on
        the C64), `LOAD_OVERLAY` (reads `<name>.OVL` from the current
        drive, 128 bytes at a time straight to $20D8; since milestone 6
        it stops before $6000, see below), `PRINT_LINE`/`PRINT_OUTBUF`, and the
        includes. With the driver of step 3 it ends at $1B92 (about
        1.3 KB free below $20D8).
      * `mkres.py cobc` writes `dos65/res_cobc.s`: 8 ranges, 2783 bytes
        (`BCD_TO_BIN` … `MUL16`, the flags/FCB/`INBUF`/`OUTBUF`/`K_*`
        block, two messages, `ERR_COUNT`, `LINE_HDR` … `LIB_FLAG_171A`,
        `SEQ_FCB` … `UNPACK_BCD3`, and `RESERVED_WORDS` through the
        tokeniser work area to `NAME_TEXT`). `mkres.py cobr` gives
        `res_c64.s` as before.
      * The overlays are included each in a `.scope` and a segment of
        its own; `cobc.cfg` gives each segment a memory area at $20D8
        with its own output file, so one `ld65` run writes `cobc.com`,
        `coedit.ovl`, `cosyn.ovl` and `cosynp.ovl`. The .OVL files have
        the original sizes (plus a 2-byte stamp since step 3). They
        differ from the originals in 1108, 713 and 327 bytes, and every
        one of them is an operand naming a resident symbol, or the table
        top ($CFFF → $B7FF).
      * The overlays name 34 resident and KERNAL symbols that only their
        editor code uses (I/O layer, disk commands, `CHROUT`, `PLOT`, …).
        `cobc.s` points the code ones at `UNREACHED` (prints an internal
        error and exits) and the data ones at a scratch area.
      * Console output (`CON_RAW` … `CON_STR`) and the PEM equates moved
        from `cobr.s` to `pemcon.s` and `dos65.inc`, which both
        programs include. `cobr.com` is byte-identical.
      * Found on the way: three pointers to "**MEMORY SIZE EXCEEDED"
        (COEDIT $2674, COSYN $42EF, COSYNP $39A7, all reachable) and one
        to "**START EDIT" (COEDIT $227F) were plain `#$D6`/`#$10`-style
        immediates, because they point past a prefix inside a labelled
        message (`MSG_MEM_EXCEEDED+2`, `MSG_START_EDIT+6`). Moved, they
        would have printed garbage. They now have `IMMSYM` hints, and
        `dis65.py` writes the equates for symbols named in an `IMMSYM`
        expression. A scan of all immediate pairs that load `PTR1`/`PTR1H`
        finds no others; the ones in CORD are constants.
      * Zero page: the overlays use $00 (read only), $28-$2A, $62-$69 and
        $FB-$FE. DOS/65 uses $02-$09, $2C-$45 and $EC-$F5, so there is
        no clash, and `$00 = $2F` is safe.
      * Test so far: under `dos65sim.py`, `COBC ADDING` loads
        `COEDIT.OVL` and runs `ED_NEW_PROGRAM`, which leaves the empty
        program described in `TOKENISER.md` (table top $B7FF). A missing
        overlay gives `NO FILE COEDIT.OVL`.
   3. ~~**Driver:**~~ Done. `COBC PROG` (or `COBC B:PROG.CBL`; the type
      defaults to `.COB`, the output goes to the drive of the source):
      * Loads COEDIT, runs `ED_NEW_PROGRAM`, and reads the source twice.
        The first pass decides whether every line has a 6-digit number
        in columns 1-6. The second gives each line to `LN_STORE` in
        `INBUF`, with the rules of `cobsrc.read_source`: lines end at
        CR, LF or CR LF, a `$1A` ends the file, tabs go to 8-column
        stops, at most 80 columns, line numbers 100, 200, … when the
        file is not numbered, and a-z become upper case outside quotes
        except in comment lines. (`read_source` uses Python's `upper()`,
        which also changes some Latin-1 letters; COBC only changes a-z.)
      * A message from the tokeniser is a rejected line. It is shown
        with its line number (`000600 **INVALID ENTRY`), and after the
        last line the program is `NOT COMPILED`. `cobc.py` gives the
        same message with a reason added by `cobtok.py`.
      * Otherwise `PH_STATE` = 1 (as `cobc.py` does) and `RUN_COSYN`.
        `PRINT_OUTBUF` cuts the compiler's messages and listing lines as
        `cobcomp_ref.py` does (at the CR, then at the next `**` after
        the leading `*`s, without trailing spaces; empty ones are not
        shown). `COMPILE_DONE` checks `PH_STATUS` = 2 and
        `PH_ERRORS` = 0, writes `PROG.C1` and `PROG.C2` (load address
        first, the last record padded with `$1A`), and shows where they
        go and how many bytes are free, as `cobc.py` does.
      * Each overlay ends with a 2-byte stamp, a sum of the resident
        addresses the overlays call. `LOAD_OVERLAY` refuses an overlay
        from another build (`NOT FROM THIS BUILD OF COBC.COM:
        COEDIT.OVL`). Without the stamp, a stale overlay made every line
        `INVALID ENTRY`.
      * Checked by hand under `dos65sim.py`, against `cobc.py`. All five
        samples give the same C1/C2 bytes, and so do ADDING without
        sequence numbers, in lower case, with tabs, CR LF and `$1A`
        padding, and ADDING with CR-only lines, no final line end and
        an 86-column comment line. A program with compiler errors gives
        the same listing and messages, and one the tokeniser rejects
        gives the line. A missing source gives `NO FILE PROG.COB`. COBR
        runs the RELW/RELR compiled by COBC as before.
      * Found on the way: the listing printers of COSYN, COSYNP and
        COEDIT (`DT_LINE`) keep two pointers as data bytes, OUTBUF+11 and
        OUTBUF+6 (COSYNP $3B92/$3B94, COSYN $57A5/$57A7, COEDIT
        $5421/$5423). Left as plain bytes, they wrote the listing text
        into COBC itself. They are now `.word OUTBUF+11` / `OUTBUF+6`
        (`WORDS` hints; `dis65.py` now writes a reference to the high
        byte of a `.word` as `label+1`). A scan for code that loads both
        bytes of a data word holding a resident address finds no
        others. In CORD the hits are variables, not pointers.
   4. ~~**Host test:**~~ Done: `tools/cobctest.py`, part of `make test`
      (section 5.4). It runs `COBC.COM` under `dos65sim.py` and compares
      with `cobc.py` on the same text: the five samples, three source
      forms, a program with compiler errors and one with a rejected
      line, the error paths (no name, missing source, missing overlay,
      overlay of another build), and runs of the compiled programs with
      `COBR.COM`. Found on the way: a numbered source with its lines in
      another order is the same program, but not the same bytes. The
      tokeniser adds the names to the symbol table in the order it reads
      them, so C2 differs (and so it does with `cobc.py`).
   5. ~~**On the PC6502.**~~ Done (2026-12-06): `COBC ADDING` compiles
      with the same result as on the emulator (`ADDING.C1 $6500-$6A53`,
      `ADDING.C2 $B589-$B7FF`, 19253 bytes free), and `COBR ADDING` runs
      it correctly. BUILDD1 and LISTD1 also compile to the same addresses
      as on the emulator and run as the `cobc.py` builds did, and RELW
      and RELR compile to the same addresses too. A program with an
      error (RELW with `MOVE 300 TOO REL-KEY`) gives the same listing as
      on the emulator: the eight lines before the error (the compiler's
      line history), `********INVALID ENTRY`, `NOT COMPILED`. This is the
      path that wrote into COBC before the listing pointers were fixed
      (step 3); no `.C1`/`.C2` is written. RELW and RELR compiled by
      COBC run with the same output as before, including the second
      extent. A source typed on DOS/65 (no sequence numbers, lower case,
      tabs: one before Area A entries, two before statements) compiles
      to the same addresses as on the emulator and runs. Typed from
      column 1 it is rejected line by line, as `cobc.py` rejects it:
      columns 1-6 are the sequence area (README, "Writing the source").
4. ~~**The debugger.**~~ Ported (2026-12-06): `COBR PROG D` runs the
   program under CORD's own debugger. Dropping it would have gained
   nothing for programs, which are compiled for $6500 whatever CORD's
   size. CORD needed no change, because everything the debugger calls was
   already in COBR:
   * The menu reads lines with `INPUT_LINE`, `PARSE_QUOTED` and
     `KEY_LOOKUP`.
   * Single step waits for a key with `IO_GETKEY`.
   * Trace output goes through `PRINT_OUTBUF`. The `PLOT` calls after
     it only put the C64 cursor back, and COBR's `PLOT` ignores that.
   * The trace prefixes `T=`, `B=`, `S=` are read from the resident
     message "T=B=S=**START EDIT", which `res_c64.s` keeps.

   COBR sets `DEBUG_MODE` = 1 and enters at `X_DEBUG_START` ($2122).
   That entry prints `**START DEBUG`, clears the breakpoints, runs
   `X_INIT` and shows the menu (`DBG_MENU`). EXIT (`DBG_EXIT`) goes
   through `MAIN_MENU`, which in COBR returns to DOS/65. The entry
   points, the menu handlers (`DBG_*`) and the state bytes
   (`X_TRACE_ACTIVE`, `X_SINGLE_STEP`, `X_BREAK1_LINE`, …) are named in
   `tools/n_cord.py`.

   Behaviour as on the C64:
   * Trace is on from the start. Each statement is shown as
     `T=<line> <tokens>`, and a store shows its new value as `C=...`.
   * A breakpoint stops before its line (`B=<line>`) and shows the menu.
   * In single step, RETURN runs one statement and any other key goes
     back to the menu. The program's own `ACCEPT`/`ACCEPT-1-KEY` read
     from the same keyboard.
   * At the end of the program the menu comes back: START-PROG runs it
     again, EXIT leaves.
   * `DEBUG-BREAK` and `DEBUG-TRACE-ON` in a program only act in debug
     mode.
   * The menu text is laid out for 40 columns, so its lines have gaps
     on an 80-column terminal.
   * TRACE-SLOW is a fixed countdown loop (`DBG_SLOW`), so it is shorter
     on a faster CPU.

   Run on the PC6502 (2026-12-06, ADDING): the menu, `**INVALID ENTRY`
   for an answer that is not a menu number, SINGLE-ON with the trace and
   RETURN stepping, another key back to the menu, SINGLE-OFF, START-PROG
   again to the end, the menu after `**END PROG`, and EXIT. The C64 menu
   says `OPTINS` for option 9; that is the original text. Breakpoints and
   RESUME-PROG have been checked in the simulator only.

   Tested by `cobrtest.py` section 6. Cost: 29 bytes of COBR's resident
   space (29 left).
5. **Screen handling (form entry).** In progress. The syntax of Microsoft
   COBOL-80 (CP/M), as far as COBOL 64 can take it:

   ```
   DISPLAY [(pos)] item [(pos)] item ...        DISPLAY (1, 1) ERASE
   ACCEPT [(pos)] item [WITH option ...] [ON ESCAPE imperative-statement]
   pos:    (row, col)  each an integer, a numeric data item, or item + / - integer
   option: PROMPT (show the empty field), UPDATE (show the item and edit
           it), AUTO-SKIP (the field ends when it is full)
   ```

   ERASE clears the screen from the position to the end. ACCEPT with a
   position reads into a field of the item's size at that place: typing
   stops at the end of the field, backspace edits, RETURN ends it, and ESC
   runs the ON ESCAPE statement. The terminal is ANSI/VT100 first; the
   PC6502's own video card can get a COBR build of its own later (its
   control codes still to be found). Programs that use none of this are
   compiled exactly as before.

   Steps:
   1. ~~**Room in COBR.**~~ Done: the table top moves from $B7FF to $B3FF
      (`TABLE_TOP` in `cobc.s` and `cobr.s`, `cobc.py` default), leaving
      $B400-$B7FF for the screen code, which COBR will copy there at
      start-up. Programs lose 1 KB (ADDING: 18227 bytes free instead of
      19251). COBR's loader now refuses a program built for a higher top
      even when its tables start below $B400: only the padding of the
      last record (less than a page) may go above the top. Tested by
      `cobrtest.py` section 4.
   2. ~~**Tokeniser.**~~ Done: the DOS/65 dialect (`TOKENISER.md`
      section 8).
      * `, ` is a separator like a space, except before a picture string,
        also right after a word or a literal (`"A", "B"`). It is not
        stored, because the byte $2C is the token of DEBUG-BREAK.
      * ESCAPE is a reserved word, token $5D (unused until now), with a
        4-byte slot like ERROR. `mkres.py` adds it at the end of
        `RESERVED_WORDS` in both `res_cobc.s` and `res_c64.s` (8 bytes;
        with the 4 bytes of step 1's stricter loader, COBR's resident
        part now has 17 bytes free), and `RW_TABLE_END`
        becomes a label on the `$FF`.
      * ERASE, WITH, PROMPT, UPDATE and AUTO-SKIP stay ordinary names, to
        be recognised by their text in step 3, as COSYN does for `CHR` and
        `DRIVE-8`. They cost no table space, which COBR does not have.
      * In COEDIT, four hooks (`PORT_REPLACE` in `n_coedit.py`, a new
        `dis65.py --port` hint) each replace two branches by a `jmp` and a
        `nop` of the same size, so nothing else moves; an `.assert` checks
        the size. The code they jump to (`TK_SKIP_COMMA`, `TK_WORD_COMMA`,
        `TK_STRING_COMMA`, `TK_ESCAPE_SLOT`) is appended to the COEDIT
        overlay in `cobc.s`.
        The C64 build is unchanged.
      * `cobtok.py --dialect dos65` does the same, and `cobc.py` uses it
        for DOS65 programs. `tokcheck.py` check 5 compares it with the
        COEDIT of `COBC.COM`, run on the emulator by `coedit_port.py`
        (addresses from `cobc.lbl`, which `make` now writes): the samples,
        lines with the new syntax, and random programs with commas and
        ESCAPE are identical.
      * Found on the way: `n_cosyn.py` assigned `LABELS` a second time
        (for `K_COMPUTER_NAME`), which threw away its 64 other COSYN
        names. Fixed; `cosyn.s` has them back.
   3. ~~**Compiler.**~~ Done. COSYNP checks each statement (`G_*`,
      dispatched through `G_VERB_TABLE`) and fills the slots; there is no
      object code, CORD runs the tokens. Four hooks (`PORT_REPLACE` in
      `n_cosynp.py`) lead to the checks that `cobc.s` appends to the COSYNP
      overlay:
      * `G_ACCEPT` and `G_DISPLAY` start with `ACCEPT_HEAD` /
        `DISPLAY_HEAD`, which take a position before the item;
        `DISPLAY_NEXT` takes over the loop over DISPLAY's items, so each
        item may have a position, and ERASE is an item. The items
        themselves still go through the original checks.
      * A position is `(value, value)`. A value is a numeric literal or a
        numeric item without decimals (`IS_INTEGER_OPND`), optionally `+`
        or `-` a numeric literal. A `(` after a complete item is always a
        position: `PARSE_OPERAND` reads the subscript of an OCCURS item
        itself, so `T (2) (3, 4)` is element 2 at row 3, column 4.
      * `ACCEPT_TAIL` takes `WITH`, `PROMPT`, `UPDATE`, `AUTO-SKIP` and
        `[ON] ESCAPE` after the item of ACCEPT (not ACCEPT-1-KEY). The
        ESCAPE slot is filled like the one of ON ERROR in FILTER-NUMERIC
        (`CHECK_NOT_NESTED`, `TAKE_SLOT`; the period writes the line and
        the address where the program goes on). As with ON ERROR, an
        ACCEPT ... ON ESCAPE inside an IF is an error (an imperative
        statement inside another).
      * ERASE, WITH, PROMPT, UPDATE and AUTO-SKIP are compared by text
        (`P_IS_WORD`), so they cannot also be data names in these places.
      * Anything else is `**INVALID ENTRY` under the line, as for other
        statements.
      * Found on the PC6502: each overlay lists a tokenised line with its
        own copy of COEDIT's `DT_SKIP_TOKEN`, which skips the 4-byte slot
        of IF, ELSE, ERROR, END and INVALID but did not know ESCAPE. So the
        eight lines COBC lists before an error showed a filled ESCAPE slot
        as words (`ON ESCAPE OPEN DECIMAL-POINT ...`), and COSYNP's
        `SKIP_STATEMENT` could take it for tokens. Hooks at their INVALID
        test (COEDIT $58EB, COSYN $5C6F, COSYNP $405C and $2352) now test
        ESCAPE too (`dos65/dt_escape.s`, `SKIP_ESCAPE_SLOT` in `cobc.s`).
        CORD does not walk tokens this way. `cobctest.py` section 5 checks
        the listing.

      The routines the hooks use are named in `n_cosynp.py`
      (`P_NEXT_TOKEN`, `PARSE_OPERAND`, `SKIP_STATEMENT`, …). `cobctest.py`
      section 5 compiles a program with every form (and checks the ESCAPE
      slots) and one with ten bad forms. `cobc.py` still uses the
      original passes, which reject them (step 5).
   4. ~~**Runtime.**~~ Done. Four hooks in CORD (`PORT_REPLACE` in
      `n_cord.py`) jump to `dos65/screen.s`: at the start of `X_DISPLAY`,
      `X_ACCEPT` and `X_ACCEPT_1_KEY`, and in DISPLAY's loop over the
      items. What CORD still does itself is reached through labels named
      in `n_cord.py` (`X_DISPLAY_ITEM`, `X_ACCEPT_FILL`, `X_ACCEPT_LINE`,
      `X_ACCEPT_1_KEY_GET`, …).
      * The screen code is segment `HIGH` of `cobr.com` (`dos65.cfg`): it
        is linked to run at $B200 and stored after the rest of the file;
        `R_INIT` (segment `INIT`, right after it) copies it to $B200 at
        start-up, before the program is loaded over both. It is 982 bytes
        of the 1 KB; its variables are in COBR's gap after CORD (13 bytes
        left there), `jsr R_INIT` takes 3 of the resident part's 17.
      * A value of a position is read from the digits of the item or
        literal; 0 or less counts as 1, more than 255 as 255.
      * DISPLAY: a position moves the cursor before the item, ERASE clears
        from the cursor to the end of the screen.
      * ACCEPT without a position or options is the C64's (a line through
        PEM). Otherwise the item is edited in a field of its size (at most
        80) at the cursor: typed characters (in upper case) fill it from
        the left, a full field takes no more (BEL), BS or DEL deletes the
        last one, RETURN ends it. ESC ends it too: with ON ESCAPE the
        imperative statement runs (as `ON ERROR` of FILTER-NUMERIC:
        `X_TAKE_IMPERATIVE`, or `X_SKIP_TO_SLOT` after RETURN); without
        it ESC is RETURN. PROMPT shows the empty places as `_` while
        typing; UPDATE starts from the item's value instead of spaces;
        AUTO-SKIP ends the field when it is full. The item gets the field
        as typed, with no numeric conversion, as on the C64.
      * ACCEPT-1-KEY takes a position.
      * The options may be on the next line. To look for them, `R_PEEK`
        follows the line chain itself: `X_FETCH` would go on to the next
        line for good (`X_NEXT_LINE` copies the line header, checks
        breakpoints and trace, or ends the program), and restoring only
        IP afterwards made CORD skip the next line (found by BUILD-DATA1,
        whose IF follows an ACCEPT on the next line). The option words are
        taken with `X_FETCH` once they are known to be options.
      * The terminal is `dos65/term_ansi.s`: `T_GOTO` (`ESC [ row ; col
        H`) and `T_ERASE` (`ESC [ J`); since step 6 also `T_LEFT` (BS)
        and `T_BELL` (BEL). Another terminal needs a file with these four
        routines.
      * ca65 2.13 keeps `.org` mode across `.segment`: the new segments
        start with `.reloc`, and CODE goes back to `.org $20D8` for CORD.

      `cobctest.py` section 6 runs two programs on a model of an ANSI
      terminal (every form above, both ways out of an ON ESCAPE, a full
      field, the limits of a position). `cobrtest.py` checks that the
      screen code is at $B400 as copied.

      On the PC6502 (2026-12-06): FORM (`tests/samples/FORM.COB`), compiled
      with COBC and run on an ANSI terminal, gave the screen expected.
   5. ~~**Host and tests.**~~ Done. `cobc.py` has two engines:
      * `cobc`, the default for a DOS65 program at the default table top:
        `dos65/cobc.com` and its overlays run on `dos65sim.py` with the
        source on a temporary disk, and the `.C1`/`.C2` it writes are
        loaded back. The messages are COBC's console lines without the
        banner and the summary.
      * `orig`, the default otherwise (`--top $CFFF` for the C64, or the
        old $B7FF): `cobtok.py` and the original COSYN + COSYNP, as
        before. `--engine` chooses; `cobc` for another top or computer
        is refused.

      `cobctest.py` compares COBC.COM with `--engine orig` (else it would
      compare COBC.COM with itself). `FORM.COB` (the program first run on
      the PC6502) is a sample; `make` in `dos65/` compiles it, and the
      sample rules now depend on `cobc.com`. `cobrtest.py` section 7 runs
      it on the ANSI model with that session's keys and with ESC in the
      amount. The README has the syntax for users.
   6. ~~**Video card.**~~ Done on the emulator. `COBRV.COM` is `cobr.s`
      assembled with `-D VIDEO`, which includes `dos65/term_video.s`
      instead of `term_ansi.s`; nothing else differs. The card has no
      escape sequences: its BIOS driver (6x0x-DOS65,
      `6502PC_firmware/bios_video.asm`) is reached with a far call
      (function in `$32`, `JSR $FFF0`, X and Y passed through), and the
      console's WRVID knows only CR, LF and BS, and BS erases. So:
      * the cursor moves left (`T_LEFT`) by changing `CURX` ($0647), and
        the bell (`T_BELL`) does nothing (`RTC_BEEP` is empty); screen.s
        now calls these two instead of sending BS and BEL itself.
      * The cursor is a colour cell. WRVID takes it off before writing
        (restoring the colour it saved under it) and paints it after,
        but SETXY only sets `CURX`/`CURY`. So every move takes the
        cursor off first (function 59) and paints it at the new place
        (58, which saves the colour under it); otherwise the next write
        restores a stale colour, or a cursor is left behind.
      * `T_GOTO` clamps to the screen: 24 rows, 80 or 40 columns
        (`VIDEOMODE`, $064C). WRVID's wrap test is "column = last", so a
        column past it would write beyond the row and the video RAM.
      * `T_ERASE` at the top left corner is CLEARSCREEN (38). Elsewhere
        it writes spaces with WRVID (19) up to the last cell but one,
        because writing the last one scrolls the screen, then puts the
        cursor back.
      * The keyboard gives $1B for Esc and $08 for Backspace, as the
        field editor expects.
      * It fits with 3 bytes to spare ($B400-$B7FC). The ANSI build is
        3 bytes longer than before ($B400-$B7D8): `T_BELL` is a routine
        now.

      `cobctest.py` and `cobrtest.py` have a model of the card and its
      driver (`VideoCard`: the far call and PEM's console output, the
      cursor as the BIOS paints it). Every screen test of section 6, and
      a new one with an ERASE in mid-screen, runs with COBRV in 80 and 40
      columns as well, with the same screens (a position past the
      screen is its last column). The model also checks that the cursor
      colour is on the cursor's cell and nowhere else, and it catches a
      move without function 59. `cobrtest.py` section 8 runs FORM with
      COBRV.

      On the PC6502 (2026-12-06): FORM with COBRV on the video card
      worked.
   7. ~~**Numeric fields.**~~ Done on the emulator.
      * **Room:** the table top moves from $B3FF to $B1FF (`TABLE_TOP` in
        `cobr.s` and `cobc.s`, `DEFAULT_TOP` in `cobc.py`, `dos65.cfg`),
        so the screen code has $B200-$B7FF, 1.5 KB. COBR uses $50D bytes
        of it and COBRV $531 (about 0.5 KB free in each). Programs have
        512 bytes less and must be compiled again; COBR refuses a $B3FF
        build (`cobrtest.py` section 4).
      * **Run time** (`screen.s`): for an item with PIC type $B5
        (numeric) or $C5 (numeric edited), `R_FIELD` edits text in
        `INBUF` instead of the item. `R_RENDER` gives the text: for $B5 a
        sign place if signed, the digits and the decimal point (`PH`)
        before the decimals; for $C5 the item's characters. `R_CONVERT`
        compacts it into `OUTBUF` (anything below '0' but '-' and `PH` is
        dropped; '-' gives the sign) and calls CORD's own
        `X_PARSE_NUMBER`, the parser of FILTER-NUMERIC, with `OPD_A`
        describing `OUTBUF` and trace off. It stores the value through
        `X_STORE_NUM` (aligned on the point, an error with too many
        integer digits or decimals). The parser knows no sign, so a
        negative value is stored again with sign class $50 in NUM_A+37.
        On failure: BEL and back to the field; with ESC the item is left
        unchanged. The field then shows `R_RENDER` of the stored value.
      * **Compiler:** the original rejects ACCEPT into an item with
        decimals (`IS_DECIMAL_OPND` in `G_ACCEPT_OPND`). A hook at
        $2BC6 (`ACCEPT_DECIMALS` in `cobc.s`) lets it through for ACCEPT
        and notes it; `ACCEPT_TAIL` then rejects it if the statement has
        neither a position nor an option, since a plain ACCEPT copies
        text. ACCEPT-1-KEY keeps the old rule.
      * ACCEPT without a position or options is unchanged (no
        conversion), as on the C64.
      * Variables `R_NUM` and `R_SGN` are in COBR's gap after CORD (11
        bytes left), so that $B200-$B7FF does not change while a program
        runs (`cobrtest.py` checks it).

      `cobctest.py` section 6 has SCRN (signed with decimals, UPDATE,
      a negative number, text that is not a number, '-' for an unsigned
      item, numeric edited, ESC with bad text, an empty field) on the
      ANSI model and on the card model in 80 and 40 columns.
6. ~~**A printable compile listing.**~~ Done on the emulator. `COBC PROG L`
   writes `PROG.LST` on the source's drive, `COBC PROG P` sends the same
   to the list device (PEM 5); `tools/cobc.py --lst` gets it from COBC.COM
   on the emulator. All of it is in `cobc.s`, between the compiler and the
   console; the overlays are not changed.
   * **Messages.** Everything the tokeniser and the passes show goes
     through `PRINT_OUTBUF`. `MSG_KEEP` keeps each message with the number
     of its line in `MSG_STORE`, $6000-$64FF: no overlay reaches it (an
     `.assert` checks each overlay's end in whole 128-byte records, as
     `LOAD_OVERLAY` reads them), and the program starts at $6500.
     `LOAD_OVERLAY` reads no record at or above $6000: an overlay file
     sent with XMODEM-1K is padded with $1A to a whole kilobyte, and
     COSYN.OVL ($3EC9 bytes, $20D8-$5FA0) then reached $60D7. That
     overwrote the first messages, and `MSG_LIST` looped for ever in the
     padding: on the PC6502 `COBC FORM L` hung after `**START SYNTAX`
     (2026-12-06). It used to refuse a file reaching $6500 (`OVERLAY TOO
     BIG`); now it just stops, and the stamp still refuses a wrong file.
     `cobctest.py` section 7 compiles with overlays padded to 1 KB. A
     tokeniser message is about `LNUM`. A message of COSYN or COSYNP is
     about the last line of the history the compiler shows before it (a
     line that starts with 6 digits). Messages before any such line
     (`**START SYNTAX`) are not kept. When the 1280 bytes are full, the
     listing says `**MORE MESSAGES: SEE THE CONSOLE`.
   * **The listing.** When the compile is over (`COMPILE_DONE`, or the
     tokeniser's `NOT COMPILED`), `LIST_BODY` reads the source a third
     time with `READ_LINE`/`MAKE_INBUF` and writes each line (its number,
     then columns 7-80 as typed, without trailing spaces), then the
     messages about it (`MSG_LIST`, which marks them listed); any left at
     the end are listed with their numbers. Pages: `LST_PAGE` = 60 lines
     with the header and a blank line, a form feed before each new page
     and at the end, for 66-line paper.
   * **The summary.** `pemcon.s` `CON_RAW` gets an optional tee (only
     where `WITH_LISTING` is set, so `cobr.com` is unchanged): bit 7 of
     `CON_SINK` copies the console to `LST_PUT`, bit 6 keeps it from the
     console. After the body, COBC's usual end (`PROG.C1 …`, `NOT
     COMPILED`, `CANNOT WRITE …`) goes to both; `COBC_EXIT` closes the
     file (`LST_CLOSE`: form feed, last record padded with $1A). The page
     header is printed with the console routines and bit 6 set.
   * COBC's resident part grows to $2002 (213 bytes left below $20D8).

   `cobctest.py` section 7: ADDING with `L` gives the same `.C1`/`.C2`;
   every line is listed in order, in two pages with headers and form
   feeds, ending with the summary; a program with two compiler errors and
   one with a line the tokeniser rejects have each message under its
   line; `P` puts the same listing on the list device.

## 5. The DOS/65 runtime (`dos65/`)

### 5.1 Files

| File | What it is |
|---|---|
| `dos65/cobr.s` | Hand-written: start-up and loader, console and file I/O on PEM, exits. Includes the two files below |
| `dos65/cord.s` | **Generated** (`regen.sh`): `orig/CORD.prg` disassembled with `dis65.py --port`, so without the `NAME = $xxxx` equates for resident and KERNAL symbols. It is included inside `.scope CORD`, so its own labels stay private and every outside name resolves to `cobr.s` |
| `dos65/res_c64.s` | **Generated** by `tools/mkres.py`: the address ranges of `src/cobol64.s` that CORD needs unchanged (BCD helpers, `MUL16`, `PARSE_QUOTED`, `KEY_LOOKUP`, the device FCBs, `INBUF`/`OUTBUF`, the `K_*` constants, messages, `LINE_HDR`, `SEQ_FCB`, `RESERVED_WORDS`), plus the `RW_*` equates as offsets into the kept table |
| `dos65/screen.s`, `dos65/term_ansi.s`, `dos65/term_video.s` | Screen handling (milestone 5): positions, ERASE and the field editor of ACCEPT; the ANSI terminal driver (`COBR.COM`), and the video card driver (`COBRV.COM`, `-D VIDEO`). Run at $B200 |
| `dos65/dos65.inc`, `dos65/pemcon.s` | PEM equates and console output (`CON_RAW` … `CON_STR`), shared with the compiler `cobc.s` (milestone 3) |
| `dos65/dos65.cfg`, `dos65/Makefile` | Raw image at $0800: `make` gives `cobr.com` and `cobrv.com` (`-D VIDEO`), and `cobc.com` with `coedit.ovl`, `cosyn.ovl`, `cosynp.ovl` (one rule with all four as targets, since one `ld65` run writes them) |

CORD is not changed, apart from four jumps into the screen code
(milestone 5, `n_cord.py`). Everything machine-specific it calls is a
resident symbol, so `cobr.s` supplies new versions under the old names:

| Name | DOS/65 version |
|---|---|
| `IO_OPEN`, `IO_READ`, `IO_WRITE`, `IO_CLOSE`, `IO_GETKEY`, `IO_RESET` | PEM, same 12-byte FCB interface (section 5.2) |
| `PRINT_LINE`, `PRINT_OUTBUF`, `INPUT_LINE` | Console through PEM; a message always starts on a fresh line |
| `PLOT` | Reading gives the console column; setting does nothing |
| `MAIN_MENU`, `MENU_PROMPT` | Close all files and return to CCM (`RTS` with the stack pointer saved at start-up) |

`tools/resneed.py` lists what a module needs from the resident module.
In `COBR.COM`, CORD differs from `orig/CORD.prg` in 814 bytes, and every one
of them is an operand that referred to the resident module or to `PLOT`,
apart from the four screen hooks of milestone 5.

Layout: `$0800` `JMP` to the start-up code, then `cobr.s` and `res_c64.s`
up to $20C7 (17 bytes free), CORD at $20D8-$6494, the runtime's variables
at $6495-$64F4 (11 bytes free), program from $6500, tables up to $B1FF,
and $B200-$B7FF for the screen code (milestone 5, copied there from the
end of the file at start-up).
Zero page: the C64 cells, plus `$6A/$6B` for the file slot pointer.

To make room for relative files, `mkres.py` leaves out what CORD never
uses: five C64 messages (`MSG_NO_FILE`, `MSG_COMPLETED`, `MSG_ENTER_NAME`,
`MSG_START_SAVE`, `MSG_START_GET`) and $1F5D-$1FAD, the tokeniser's work
area (`TK_ENTRY`, `TK_AREA_A`; it starts out holding leftover code bytes),
which the runtime never touches. The rest of the
resident data stays, including all of `RESERVED_WORDS`: CORD reads the
token of many entries and walks the whole table.

### 5.2 Devices and files

* **Device 0, keyboard:** a line is read with PEM function 10 (with the
  DOS/65 line editing) and stored with a CR, in upper case. `ACCEPT-1-KEY`
  uses function 6 (no echo), also upper case.
* **Device 3, screen:** CR becomes CR LF; CLR (147) starts a fresh line;
  other control codes such as RVS ON/OFF (18/146) are dropped, as are bytes
  of $7F and above.
* **Device 4, printer:** the list device (PEM 5), CR becomes CR LF.
* **Device 8, disk:** up to 4 files open at a time.
  * **Name:** the FILE-ID up to the first comma. A CBM prefix such as `@0:`
    is dropped, and the name becomes upper case and 8.3 (`DATA1` →
    `DATA1.DAT`; a name with a `.` keeps its own type).
  * **Drive:** `DRIVE-8` is the current drive; `DRIVE-9`, `-10` and `-11`
    are B:, C: and D:.
  * **OPEN INPUT** opens an existing file (status 30 if there is none).
  * **OPEN OUTPUT** replaces any old file. The 1541 would refuse without
    `@0:`.
  * **Records** are stored back to back, as on the 1541. The last DOS/65
    record is padded with $1A, and a READ that starts at a $1A, or at the
    physical end, is end of file (status 10).
  * **CLOSE**, and the end of the program, write out the last record.
* **Relative files** (`ORGANIZATION RELATIVE`) work as on the 1541:
  * **Layout:** record n (1-9999) is at byte (n-1) × length of the file, so
    records may straddle DOS/65 records. An empty record is $FF followed by
    zeros, as the 1541 formats them.
  * **OPEN** (any mode) opens the file, or creates it empty. Its size is
    the record counts of its extents.
  * **WRITE** past the end first appends empty records up to the one
    written, so a file never has holes.
  * **READ** of a record that is not completely inside the file gives
    status "50" to CORD, as the 1541's RECORD NOT PRESENT does. CORD turns
    that into 24 (random access) or end of file (sequential access). An
    empty record gives 23 in random access, and sequential access skips
    it (both done by CORD).
  * **Seek:** PEM has no random read/write, so the runtime does it by hand.
    It keeps one 128-byte record of each file in its slot. To reach
    another one it closes the current extent if needed, opens (or makes)
    the right one (FCB byte 12), and sets the next-record byte (FCB byte
    32). At most 32 extents of 16 KB each, so 512 KB per file.

Found on the way: CORD's `X_OPEN` writes the `R` of OPEN INPUT and then
overwrites it with the closing `"`, so an input file is opened as
`DATA1,S,"`. The 1541 reads a SEQ file by default, so this never mattered;
the port treats anything but `W` as read.

Two quirks of the original COSYN, for writing relative-file programs
(the compiler is unchanged, so they apply on the C64 too):
* `ACCESS MODE IS SEQUENTIAL` with no `RELATIVE KEY` after it sends COSYN
  back to the top of its SELECT clause loop (`L26A1` → `L27D8`), which
  sets the organisation to sequential again. Put the ACCESS clause before
  `ORGANIZATION IS RELATIVE`, or give a RELATIVE KEY.
* A WRITE to a relative file needs `INVALID KEY` (without it COSYNP
  reports INVALID ENTRY), even in sequential access.

### 5.3 Start-up

`COBR PROG` loads `PROG.C1` then `PROG.C2` (drive and name from the
default FCB; each file starts with its load address, as written by
`cobc.py`). The loader refuses a file whose load address is outside
$6500-$B1FF, so a C64 build (table top $CFFF) can never overwrite DOS/65.
It drops the record padding above $B1FF, but refuses a file that goes a
page beyond it, which was built for a higher table top (the $B7FF of
COBC before milestone 5, or the $B3FF before its step 7). The program must be compiled
(`PH_STATUS` = 2). Then it does what `MAIN_INIT` and CORD's entry do, but
without the "RETURN to abort" question, and jumps to `X_INIT` / `X_RUN`.
`COBR PROG D` starts the debugger instead (milestone 4): `DEBUG_MODE` = 1,
then `X_DEBUG_START`. Without `D`, `DEBUG_MODE` is 0 and CORD never enters
it.

### 5.4 Testing on the PC

```
py -3 tools/cobc.py PROG.COB -o DISK/PROG              # compile for $B1FF
py -3 tools/dos65sim.py --disk DISK --input "line|line" dos65/cobr.com PROG
py -3 tools/cobrtest.py [-v]                           # the samples, as a test
```

`cobrtest.py` checks:
* BUILD-DATA1 writes five records (two DOS/65 records);
* LIST-DATA1 reads them back to the list device;
* ADDING shows the right totals;
* the error cases (no name, missing file, C64 build refused);
* relative files: `tests/samples/RELW.COB` writes records 1-3 in
  sequential access and 300 and 5 in random access (100-byte records, so
  into a second extent). `RELR.COB` reads them back at random, including
  an empty record (23) and one past the end (24), then in sequential
  access, which skips the empty records.

`tools/cobctest.py [-v]` checks the compiler `COBC.COM` (milestone 3) the
same way, against `cobc.py`:
* the five samples: the same `.C1`/`.C2` bytes (apart from the `$1A`
  padding of the last DOS/65 record), messages and summary;
* ADDING without sequence numbers, in lower case, with tabs, CR LF and
  `$1A` padding; with CR-only line ends, no end on the last line and an
  86-column comment; and numbered with its lines in reverse order;
* a program with compiler errors (the same listing) and one with a line
  the tokeniser rejects (shown with its number); nothing is written;
* no name, a missing source, a missing overlay, an overlay of another
  build;
* ADDING, RELW and RELR compiled by COBC run with `COBR.COM` exactly as
  the ones compiled by `cobc.py` (console output and `REL1.DAT`).

`dos65sim.py` keeps extents as DOS/65 does: open and make take the
extent in the FCB, and reads and writes move on to the next extent after
record 127. A write that would leave a hole in the file stops the run as
an error.

Program names on DOS/65 have at most 8 characters, so the samples run
as `BUILDD1` and `LISTD1`.

# The tokeniser and line store (COEDIT)

This is the part of COEDIT that the DOS/65 compiler needs. It turns one text
line into a tokenised line record (see `PROGRAM_FORMAT.md`) and links that
record into the program at `$6500`. Everything else in COEDIT is editor UI.

Labels refer to `src/coedit.s` and `src/cobol64.s`. `tools/reach.py` produced
the reachability data in section 4:

```
py -3 tools/reach.py src/coedit.s LN_STORE
```

## 1. Call interface

```
          INBUF ($0ED9), 80 columns:  1-6 = ASCII line number, 7-80 = text
               |
           LN_STORE ($2554)
               |-- PACK_BCD3        LINE_NUM = BCD of columns 1-6
               |-- TK_LINE_START    INBUF -> LINE_HDR / LINE_BODY / LINE_BODY_LEN
               |-- LN_FIND          locate the position by line number
               |-- LN_MARK_DELETED  only if the line number already exists
               `-- LN_APPEND        copy the record to PH_SRC_END and link it in
```

**Precondition:** an initialised program. `ED_NEW_PROGRAM` ($21CB) sets it up:
the header, list head record at `$6514`, end record at `$651A`,
`PH_SRC_END=$6520`, `$CFFF=$FF`, `PH_TAB_START=$CFFF`. `END_REC_TYPE`
($1F5A) must be 3, which `MAIN_INIT` sets.

**What LN_STORE does:**

1. If `PH_ERRORS` = 1 (memory was full before), it prints the message again
   and returns.
2. Sets `LINE_NUM` from INBUF columns 1-6, `LINE_HDR` = 02, `PH_STATE` = 2
   and `PH_STATUS` = 0 (the program must be compiled again).
3. Calls `TK_LINE_START`. If `LINE_HDR` comes back as 06 (error, and
   `**INVALID ENTRY` has been printed), nothing is stored. A comment line
   comes back as `LINE_HDR` = 01 with the raw text and a CR.
4. Calls `LN_FIND`. It walks the link chain from `$6514` and compares 3-byte
   BCD numbers. The end record's number is FFFFFF, so the walk always stops.
   It returns `RESULT` = 1 with `PTR1` = the record if the number exists,
   else `RESULT` = 0. In both cases `WORK_1698+3/4` holds the address of the
   predecessor's link field.
5. **If the line number exists:** calls `LN_MARK_DELETED`, which sets the old
   record's type to 07. If the old line defined a paragraph (body starts
   `$10 $0A <entry>`) and the new line does not define the same entry
   (`TK_PARA_ENTRY`), the old entry's type changes from $25 to $35, so that
   paragraph no longer exists. The new record takes over the old record's
   link.
   **If the line number is new:** the new record takes over the
   predecessor's link.
6. Calls `LN_APPEND`:
   * sets the predecessor's link to `PH_SRC_END`;
   * copies `LINE_HDR` plus 6+`LINE_BODY_LEN` bytes to `PH_SRC_END`;
   * advances `PH_SRC_END`;
   * writes 03 at the new `PH_SRC_END`, which ends the body of the last
     record for the runtime's "byte < $08" test;
   * if `PH_SRC_END + 200 >= PH_TAB_START`, sets `PH_ERRORS` = 1 and prints
     `**MEMORY SIZE EXCEEDED`.

Records never move. Memory order is the order of entry, and the links give
the line order. A record that has been replaced stays in memory as type 07
until the program is saved and reloaded (SAVE writes it out too).

**For a batch compiler** reading lines in ascending order:
* `LN_FIND` always ends at the end record, and the predecessor is the
  previous line.
* `LN_MARK_DELETED` never runs.
* Keep `LN_STORE` as it is. Or, as a simplification, keep a "last link
  field" pointer instead of calling `LN_FIND`. The image is identical.

Line numbers must strictly increase if the file is to be taken in order. A
repeated number replaces the earlier line, as in the editor.

## 2. How the editor and CRIP import feed it

* **`ED_PROCESS_INPUT` ($23FE):** if INBUF columns 1-6 are all digits
  (`CHECK_6_DIGITS`, resident $1FAE), the line is a source line. It saves the
  number for AUTO and calls `LN_STORE`. Otherwise the line is an editor
  command.
* **`ED_IMPORT_NEXT` ($22C3)**, the hidden CRIP command:
  * reads the next 74-byte record of the SEQ file `CS<name>` into `M3932`
    and copies it to INBUF columns 7-80;
  * adds 100 to a 6-digit ASCII counter kept in the first bytes of
    `ED_SIGNATURE`, and puts the result in columns 1-6;
  * echoes the line and continues as above.
  At end of file it closes the file and leaves the editor.

**How a line ends.** A typed line arrives through the keyboard FCB (81
bytes) and ends in a CR, at `$0F29` at the latest. The scanner stops at
the first CR and never reads past it. A comment line is stored up to and
including the CR, and an unterminated literal is padded with spaces to
column 80 whether the line ends in a CR or in spaces. CRIP import copies 74
bytes into columns 7-80 and adds **no** CR, so an imported comment line runs
on past INBUF into whatever follows (`$0F29`, then OUTBUF). That is a bug in
the import path.

So the DOS/65 line reader should produce a typed line, not an imported one:
the ASCII line number in columns 1-6, the text of columns 7-80, then a CR,
followed by `LN_STORE`. `tools/cobsrc.py` (`inbuf()`) does exactly this.

## 3. Tokeniser state

All of this is reset per line by `TK_LINE_START`, or per word by
`TK_NEXT_WORD`, except where noted.

| Address | Name | Meaning |
|---|---|---|
| $0ED9 | `INBUF` | input line (read only) |
| $169D | `LINE_HDR` | type: 02, 01 for a comment line, 06 for an error |
| $169E | `LINE_NUM` | 3-byte BCD |
| $16A1 | `LINE_LINK` | set by `LN_STORE` |
| $16A3 | `LINE_BODY` | tokens; `LINE_BODY_LEN` ($1707) = byte count |
| $1718 | `SCAN_PTR` | position in INBUF after the last word |
| $1F5D | `TK_ENTRY` | $51 bytes: symbol entry being built; cleared per word, and the last byte is `TK_AREA_A` ($1FAD) |
| $1FE5 | `TK_COLUMN` | scan column, starts at 7 |
| $1FE6 | `NAME_LEN`, `NAME_TEXT` | the scanned word ($59 bytes cleared per word) |
| $2037 | `TK_CLASS` | word class 0-8 (+1: second byte, used by `TK_EMIT_BYTE` checks) |
| $2039-$203F | `TK_WORD_COL`, `TK_EOL`, `TK_INT_DIGITS`, `TK_FRAC_DIGITS`, `TK_LIT_FLAG`, `TK_LIT_LEN`, `TK_PIC_NEXT` | per-word scanner results; `TK_PIC_NEXT` = 1 after PIC [IS] |
| $1698 | `WORK_1698` | +1/+2 scratch pointer, +3/+4 predecessor link field (`LN_FIND`) |
| $2D94 | `TK_NOT_FIRST` | 1 after the first token of the line (77/01 must come first) |
| $36F5 | `TK_PARA_ENTRY` | paragraph entry defined by this line, or $0000 |
| $36F7-$36FA | | `LN_MARK_DELETED` scratch |
| $4108-$41B4 | `PIC_LEN`, `PIC_TEXT`, … | `PIC_PARSE` work area |
| $28-$2A, $FB-$FE | `RESULT`, `TMP29`, `TMP2A`, `PTR1`, `PTR2` | zero page |

Program memory is read and written through `PH_SRC_END`, `PH_TAB_START`,
`PH_ERRORS`, `PH_STATE`, `PH_STATUS` and the link at `$6518`.

A new paragraph entry's address field is set to `PH_SRC_END`, the place
where `LN_APPEND` is about to put the line. **So a line must be stored right
after it is tokenised.** Tokenising ahead, or storing the line somewhere
else, leaves the paragraph pointers wrong.

## 4. Code and dependencies

**COEDIT code reachable from `LN_STORE`** (about 5.5 KB):

| Range | Contents |
|---|---|
| $24F7-$26F5 | `ED_INVALID_ENTRY`, `LN_STORE`, `LN_FIND` |
| $2835-$333A | `TK_SCAN_WORD`, `TK_SCAN`, the class handlers, `TK_CLASSIFY`, `TK_FIND_RESERVED` |
| $34B0-$36FA | `SYM_ADD`, `TK_EMIT_REF`, `SYM_FIND`, `LN_MARK_DELETED`, data |
| $3867-$3925 | `TK_C3_COMMENT` and a helper at $38B9 |
| $41B5-$4935 | `PIC_PARSE` and its helpers |
| $4E41-$4F17 | picture helper |

**Resident routines called:**

| Routine | Use |
|---|---|
| `PACK_BCD3` | line number; also the picture repeat count |
| `RJUST_DIGITS`, `BCD_TO_BIN` | picture repeat count `x(n)`: right-justify the digits, pack them to BCD, then convert to binary (in `PIC_PARSE`) |
| `CHECK_6_DIGITS` | via `ED_PROCESS_INPUT` only |
| `PRINT_LINE` | the only output, for the two error messages |

**Resident data read:**
* `RESERVED_WORDS`, including the fixed addresses `RW_ELSE`, `RW_END`,
  `RW_ERROR`, `RW_FILE_70`, `RW_FILE_FD`, `RW_GO`, `RW_IF`, `RW_INVALID`,
  `RW_IS`, `RW_IS_TEXT`, `RW_PIC` and `RW_TABLE_END`. These are the
  addresses of particular words' token bytes; COSYN, COSYNP and CORD use
  them too. **If the table changes, these equates must follow.**
* the character constants `K_*`
* `K_WORD_0` and `K_WORD_1`

**No KERNAL calls, no editor-UI calls.** Errors are reported by printing
`**INVALID ENTRY` or `**MEMORY SIZE EXCEEDED` and setting `LINE_HDR` = 06 or
`PH_ERRORS` = 1. A compiler should also print the line number. `LINE_NUM`
still holds it when `LN_STORE` returns.

## 5. Extraction plan

1. Cut COEDIT down to the ranges above plus their data. The routines are
   all reached by `jsr`/`jmp`, and the only jump table is
   `TK_CLASS_TABLE`. Re-run `reach.py` after cutting: anything it still
   reaches must be included.
2. Keep the resident pieces listed in section 4 at their addresses (layout
   option 1 in `PORTING.md`), or move the whole lot together.
3. Driver loop:

   ```
   ED_NEW_PROGRAM
   for each text line: build INBUF (line number + columns 7-80); LN_STORE
   COSYN; COSYNP; write the image
   ```

4. Check: compile the samples exported by `progdump.py`, then compare the
   images with `progdump.py --hex`.

## 6. Known disassembly quirks here

`lda #<L091F` at $41E6 is really `lda #>NAME_TEXT`. The two immediates form
the pointer $1FE7, but the high byte was paired wrongly. The bytes are
correct, but a build that moves the resident part (DOS/65) must use the
real symbol, so `n_coedit.py` gives it with `IMMSYM`, as for `#>LINE_NUM`
at $53E4 (written `#<L2A16`) and `#>D4133` at $42D1 (written
`#<M3941`). See `PORTING.md` milestone 3, step 1.

`ERR_MEMORY_FULL` ($2674, reached from `LN_STORE`) loads the address of
"**MEMORY SIZE EXCEEDED" as two plain numbers, `#$D6` / `#$10`: the
pointer goes 2 bytes into `MSG_MEM_EXCEEDED`, past a "C=" prefix, so the
disassembler did not see a label there. It is now written
`#<(MSG_MEM_EXCEEDED+2)` / `#>(...)` (`IMMSYM`), as are the copies in
COSYN ($42EF) and COSYNP ($39A7) and the editor's `#<(MSG_START_EDIT+6)`
at $227F. See `PORTING.md` milestone 3, step 2.

`lda $00` at $46C0 (`PIC_COUNT_FROM`) is a real bug in the original, almost
certainly meant as `lda #$00`. It seeds the "a character was counted"
flag from the 6510 port direction register, which is `$2F` after reset.
It only matters when a picture string starts with `(`: the original then
adds the repeat count through a stale pointer (`D4153`), which on the
first picture after loading points at `$0000`. The DOS/65 port should fix
the instruction; `cobtok.py` rejects such a picture.

## 7. PIC_PARSE

The word after `PIC`/`PICTURE` (an `IS` in between is kept as a token and
keeps `TK_PIC_NEXT` set). While `TK_PIC_NEXT` is set, `+ - ( )` are part of
the word, so `PIC 9(4)` is one word.

1. **Copy** (`PIC_TEXT`, at most 30 characters in, `PIC_LEN` bytes out): `(n)`
   becomes `(` followed by n as a binary word. n must be 1-4 digits and 1-9999.
   An unclosed `(`, `()` or a non-digit is an error. `$FF` ends the text.
2. **Classify** (`PIC_CLASSIFY`): count the characters against
   `PIC_SYMBOLS` ($4161, 28 entries of {char, count word}). Each test uses
   one slice of the table. `(n)` adds n-1 to the character before it, and
   two `(n)` in a row fail the test. `CR` or `DB` anywhere fails every test.
   The tests are tried in this order; the first that accepts every character
   decides:

   | Characters | Type | Entry header | Further checks |
   |---|---|---|---|
   | A | `$A4` | size word, 0 | at least one A |
   | 9 S V | `$B5` | size (= number of 9s), integer digits, fraction digits, 1 if S | 1-18 nines; S at most once and only first; V at most once (digits before / after it counted by `PIC_COUNT_INT` / `PIC_COUNT_FRAC`) |
   | A X 9 | `$D3` | size word | not all A and not all 9 |
   | A X 9 B 0 / | `$E3` | size word | at least one A or X, otherwise `$C5` |
   | anything else | `$C5` | 0 0 0 0 | none: COSYN's `PIC_EDIT_CHECK` validates and fills it |

   A failed check after a test has accepted the picture is an error
   (`TK_CLASS` = 1). A `(n)` problem found by the first test is an error too.
3. `TK_C5_PICTURE` looks the encoded text up with `SYM_FIND`; if it is not
   found, it adds an entry with the header above. Identical pictures share
   one entry.

A 30-character picture without `(n)` encodes to 31 bytes. Only 30 are
copied, and the 31st byte of the entry is `$00` instead of `$FF`.

## 8. Host tokeniser and tests (porting milestone 1)

| Tool | Purpose |
|---|---|
| `tools/cobtok.py` | Python re-implementation of `LN_STORE` and everything it calls. Text file in, `C1`/`C2` out |
| `tools/cobsrc.py` | text-file front end and image writer, shared by the tools below |
| `tools/mos6502.py` | NMOS 6502 emulator core |
| `tools/coedit_ref.py` | runs the original `LN_STORE` on the emulator (the reference); `--export` turns a saved program into a text file with the original `DT_LINE` |
| `tools/cobcomp_ref.py` | runs the original COSYN + COSYNP on an image |
| `tools/tokcheck.py` | compares `cobtok.py` with the reference (see below) |
| `tools/coedit_port.py` | runs the `LN_STORE` of `dos65/cobc.com` + `coedit.ovl` on the emulator: the reference for the DOS/65 dialect |
| `tools/cobc.py` | host cross-compiler: `cobtok.py` + the original COSYN/COSYNP, writes the compiled `C1`/`C2` (default table top $B1FF, the PC6502) |

```
py -3 tools/cobtok.py PROG.COB -o PROG        # writes PROG.C1, PROG.C2
py -3 tools/cobcomp_ref.py PROG.C1 PROG.C2    # compile with the original passes
py -3 tools/tokcheck.py [--fuzz N] [--big]    # all checks, about 1 s per program
```

All three take `--top $B1FF` to build for a moved table top (the PC6502
layout, `PORTING.md` section 2.1); the default is the C64's $CFFF.

**The DOS/65 dialect** (`cobtok.py --dialect dos65`, and the COEDIT in
`COBC.COM`; `PORTING.md` milestone 5, step 2) differs in two places:
* `, ` (a comma followed by a space or the end of the line) is a
  separator, like a space, except where a picture string comes next; it
  may follow a word or a literal directly (`X, "A", 1`). A comma is never
  stored (the byte $2C is the token of DEBUG-BREAK), so the
  listing shows a space in its place. `A,B` without a space is still an
  error.
* `ESCAPE` is a reserved word, token $5D, with a 4-byte slot like ERROR
  (for `ON ESCAPE`). It is added at the end of `RESERVED_WORDS`.

`cobc.py` uses it for every DOS65 program.

`tokcheck.py` checks that:
* the sample sources in `tests/samples/` (exported from `orig/`) give
  byte-identical images in `cobtok.py` and in the original code;
* every re-tokenised line has the same tokens as the line in the C64 file;
* the original compiler accepts all three images, and the compiled ADDING
  is byte-identical to `orig/C1ADDING.prg` + `C2ADDING.prg`;
* N random programs give identical images and the same rejected lines.
  These include invalid words, pictures and literals, continuations,
  comments, odd columns, trailing spaces, replaced line numbers and
  running out of memory;
* in the DOS/65 dialect, `cobtok.py` and the COEDIT of `COBC.COM`
  (`coedit_port.py`) build identical images from the samples, from lines
  with the new syntax, and from N random programs that also use commas
  and ESCAPE.

**Source file format** (`cobsrc.py`): text in COBOL reference format, LF or
CR/LF. Columns 1-6 are used as line numbers if every line has 6 digits
there; otherwise lines are numbered 000100, 000200, … like CRIP. Tabs
expand to 8 columns, lines are cut at column 80, and lower case outside
quoted literals becomes upper case.

**Where `cobtok.py` deliberately differs** (input the original mishandles):
a picture string that starts with `(` (see section 6), a line whose
tokens would exceed the 100-byte `LINE_BODY`, and control characters in
the source. The original stores none of these correctly; `cobtok.py`
rejects the line with `**INVALID ENTRY`.

# COBOL 64 program format: tokenised source, symbol table, run-time layout

This is the data that flows between the editor, the two compiler passes and
the run-time system. It is also exactly what is saved to disk as `C1<name>`
and `C2<name>`. A DOS/65 text-file compiler has to produce this format (or a
relocated version of it), and a DOS/65 runtime has to execute it.

`tools/progdump.py` implements everything in this document. It decodes the
three sample programs in `orig/` back to COBOL text:

```
py -3 tools/progdump.py orig/C1ADDING.prg --table --slots [--hex]
```

Status markers used below: **[verified]** means checked against the code and
the sample programs. **[inferred]** means consistent with the samples but the
code that produces or consumes it has not been read in detail yet.

---

## 1. The key idea: there is no separate object code

COBOL 64 does not generate a separate bytecode. The pipeline is:

```
 text line --COEDIT tokeniser--> tokenised line record ($6500 up)
                                 + symbol/literal/picture entries ($CFFF down)
           --COSYN-------------> fills data-name entries: storage address, size, PIC;
                                 allocates file FCBs + WORKING-STORAGE after the source
           --COSYNP------------> checks PROCEDURE DIVISION statements, fills the
                                 branch-operand slots the tokeniser reserved
           --CORD--------------> interprets the tokenised lines directly
```

CORD is a token-threaded interpreter that runs over the same tokenised lines
the editor lists. The only things the compiler adds to the lines are the
2- or 4-byte operand slots after IF/ELSE/GO/ERROR/END/INVALID. Everything else
is resolved through pointers into the symbol table. **[verified]**

Consequences for the port:

* The tokeniser is part of the compiler front end, and it lives in **COEDIT**
  (`TK_*`, `SYM_*` routines). The editor's user interface can be dropped, but
  the tokeniser cannot.
* COEDIT already contains a text import path (`ED_IMPORT`, the hidden `CRIP`
  menu command). It reads a SEQ file `CS<name>` and feeds every record
  through the tokeniser. `ED_CRUNCH` (menu 7) writes the reverse. This is the
  existing text ↔ program round trip.

---

## 2. Memory map of a program

```
$6500-$6513  program header (PH_*)
$6514        list-head record  04 000000 <link>
$651A        initial end record (03 FF ...), left in place when lines are added
...          line records (linked list, not necessarily in physical order)
PH_SRC_END   the final 03 byte (end-of-program record)
             --- C1<name> is saved from $6500 to PH_CODE_END-1 (source-only: PH_SRC_END) ---
PH_SRC_END+1 49-byte FCB for each file, in SELECT order (COSYN)
PH_CODE_END  FD record buffers (one per file, as long as its longest record),
             then WORKING-STORAGE in source order (COSYN)
PH_ALLOC     end of data
   ...       free
PH_TAB_PTR   COSYN's cells, allocated downward in the order they are met:
             10-byte OCCURS descriptors, 6-byte INDEXED BY cells,
             4-byte cells of items inside an OCCURS     <- C2<name> starts here
PH_TAB_START symbol / literal / picture entries (allocated downward by the tokeniser)
$CFFF        $FF = end-of-table sentinel
```

The data area is not saved. CORD initialises it at run time, starting from
`PH_DATA_DIV` (VALUE clauses). **[inferred]**

## 3. Program header ($6500)

| Addr | Name | Meaning |
|---|---|---|
| $6500 | `PH`+0 | decimal-point character, `.` (`,` with `DECIMAL-POINT IS COMMA`) **[verified]** |
| $6501 | `PH`+1 | currency sign, `$` (`CURRENCY SIGN IS x`) **[verified]** |
| $6502 | `PH`+2 | thousands separator, `,` (`.` with `DECIMAL-POINT IS COMMA`) **[verified]** |
| $6503 | `PH_STATUS` | 0 = source only, 1 = compiled with errors, 2 = compiled OK |
| $6504 | `PH_CODE_END` | end of source + FCBs = start of the data area |
| $6506 | `PH_TAB_START` | lowest symbol-table entry |
| $6508 | `PH_TAB_PTR` | lowest byte of the table area including OCCURS descriptors (= C2 load address) |
| $650A | `PH_PROC_START` | first line record after `PROCEDURE DIVISION.`, where CORD starts |
| $650C | `PH_SRC_END` | address of the final `03` end record |
| $650E | `PH_STATE` | 0 none, 1 saved, 2 renamed, 3 new/modified (editor bookkeeping) |
| $650F | `PH_ERRORS` | set to 1 by COSYN/COSYNP on an error or memory overflow |
| $6510 | `PH_ALLOC` | allocation pointer; after compiling = end of the data area |
| $6512 | `PH_DATA_DIV` | line record of `DATA DIVISION.` |
| $6514 | `PH_FIRST_REC` | list head: `04 00 00 00 <link to first line>` |

Example (ADDING, compiled): `2E 24 2C | 02 | 6A54 | CD93 | CD89 | 66A0 | 6A53 | 01 | 00 | 6A9D | 6560`.

## 4. Line records

Every source line is one record:

```
+0  type        01 comment/free text   02 tokenised line   03 end of program
                04 list head          07 deleted (superseded) line
+1  line number 3 bytes packed BCD, e.g. 00 36 00 = line 003600
+4  link        address of the next record in line-number order
+6  body
```

* A type `02` body is a token stream. It ends at the first byte below $08,
  which is the type byte of the next physical record. It does **not** end at
  the link address, because after editing, deleted `07` records and new
  records are interleaved in memory. **[verified]** (BUILD-DATA1, LIST-DATA1)
* A type `01` body is raw text ending in CR ($0D). These are lines with `*` or
  `/` in column 7.
* The list is walked from the head record at $6514 via the links until a type
  `03` record. CORD skips type `01` records while executing.
* Line numbers come from the editor (or from import, which numbers in steps
  of 100: 000100, 000200, …). The runtime uses them only for the debugger
  (BREAK/TRACE compare the BCD number).

## 5. Token encoding inside a line body

| Byte(s) | Meaning |
|---|---|
| `$00-$07` | never inside a body: start of the next record = end of line |
| `$08` | level number `77` (only in Area A) |
| `$09` | level number `01` (only in Area A) |
| `$0A lo hi` | reference to a symbol-table entry (user name, literal, picture string, other level numbers such as `02`) |
| `$10` | paragraph-name marker: the line defines a paragraph (followed by `$0A` ref and `$11`) |
| `$11` | period (sentence end) |
| `$12-$80`, `$E0-$FE` | reserved-word tokens (table below) |
| `$D0-$DF` | `$Dn`: layout only, n columns of extra indentation. Skipped by the compiler and the runtime |
| anything else | the character itself: `(` `)` `+` `-` `=` `>` `<` … (stored as ASCII) |

Reserved-word tokens (from `RESERVED_WORDS`, $1B8D in the resident module).
Tokens `$10-$2F` are statement verbs and index the dispatch tables in COSYNP
(`G_VERB_TABLE`) and CORD (`X_VERB_TABLE`). Tokens `$E0-$FF` are division
and section words, which must start in Area A.

```
12 ACCEPT        13 ADD           14 FILTER-NUMERIC 15 CLOSE         16 DISPLAY
17 DIVIDE        18 ELSE          19 EXIT           1A GO            1B IF
1C NEXT          1D MOVE          1E MULTIPLY       1F OPEN          20 PERFORM
21 READ          22 STOP          23 SUBTRACT       24 WRITE         26 ACCEPT-1-KEY
27 SET           2A KEY           2C DEBUG-BREAK    2E DEBUG-TRACE-OFF 2F DEBUG-TRACE-ON
40 THRU          41 TO            42 PIC/PICTURE    43 NOT           44 IS
45 NUMERIC       46 THAN          47 GREATER        48 EQUAL         49 LESS
4A SENTENCE      4B ALPHABETIC    4C GIVING         4D FROM          4E ON
4F SIZE          50 ERROR         51 ROUNDED        52 DEPENDING     53 BY
54 INTO          55 ADVANCING     56 AFTER          57 AT            58 BEFORE
59 END           5A INPUT         5B INVALID        5C I-O           5E LINE
5F LINES         60 OUTPUT        61 RECORD         62 DIVISION      63 SECTION
64 CURRENCY      65 SIGN          66 DECIMAL-POINT  67 COMMA         68 SELECT
69 ASSIGN        6A ORGANIZATION  6B SEQUENTIAL     6C ACCESS        6D MODE
6E RELATIVE      6F RANDOM        70 FILE           71 STATUS        72 VALUE
73 OF            74 LABEL         75 RECORDS        76 ARE           77 STANDARD
78 OMITTED       79 FILLER        7A OCCURS         7B TIMES         7C INDEXED
7D USAGE         7E INDEX         7F RUN            80 THROUGH
E0 WORKING-STORAGE  E1 PROCEDURE  E2 FD
F0 AUTHOR  F1 IDENTIFICATION  F2 SOURCE-COMPUTER  F3 PROGRAM-ID  F4 INSTALLATION
F5 DATE-WRITTEN  F6 SECURITY  F7 ENVIRONMENT  F8 CONFIGURATION  F9 OBJECT-COMPUTER
FA SPECIAL-NAMES  FB INPUT-OUTPUT  FC FILE-CONTROL  FD FILE (FILE SECTION)  FE DATA
```

`FILE` appears twice in the table, as $70 and $FD. The tokeniser uses $FD when
the word starts in Area A (`FILE SECTION`) and $70 otherwise
(`FILE STATUS`). There is no `COMPUTE`, `ZERO`/`SPACE` figurative constant,
`REDEFINES` or `INSPECT`. `CHR`, `DISK-1541`, `PRINTER-1525`, `DRIVE-8` and
`FILE-ID` are ordinary user names that COSYN recognises by text.

### 5.1 Operand slots

When the tokeniser emits one of the following tokens, it reserves bytes
after it, filled with `$FF`. COSYNP fills them in. **[verified]**

| Token | Slot | Contents after compiling |
|---|---|---|
| `1B` IF | 4 bytes | `<record of the line holding the ELSE / period> <address of that ELSE token / period>` |
| `18` ELSE | 4 bytes | `<record of the line holding the period> <address of the period>` |
| `50` ERROR (`ON SIZE ERROR`, `ON ERROR`) | 4 bytes | same form, the end of the imperative statement |
| `59` END (`AT END`) | 4 bytes | same form |
| `5B` INVALID (`INVALID KEY`) | 4 bytes | same form |
| `1A` GO | 2 bytes | stays `FF FF`. CORD takes the target from the paragraph entry that follows `TO` |

So a false IF jumps by loading the line record (for the line-number and link
bookkeeping) and then continuing at the exact byte. Example from ADDING:

```
$6725: 02 003600 3967 | 1B 4867 5667 | 0A 35CF | 44 | 48 | 41 | 0A 37CE
        IF -> false branch continues in line $6748 at $6756 (the period of line 3800)
        KEY-IN IS EQUAL TO "+"
$6748: 02 003800 5767 | D7 | 1A FFFF | 41 | 0A 61CE | 11
        (7 cols) GO TO START-ENTRY .
```

## 6. Symbol table ($CFFF downward)

Entries are allocated downward from `$CFFF` (which holds `$FF`, the
end sentinel) by `SYM_ADD`, and searched linearly by name (`SYM_FIND`). The
**low nibble of the type byte is the offset of the name-length byte**. The
high nibble is the kind. Entry size = `(type & 15) + 1 + len`.

```
+0          type
+1..off-1   attributes (depend on kind)
+off        len
+off+1      len bytes of text
```

Identical text is shared. Every `"E"` in a program is one literal entry, and
a name used twice is one entry. The editor never deletes entries, so edited
programs carry stale names (misspellings and so on).

| Type | Kind | Attributes | Set by |
|---|---|---|---|
| `$25` | paragraph name | +1 address of its line record, +3 `00 00` | tokeniser; COSYN clears +1 (`SYM_RESET`) and COSYNP sets it again **[verified]** |
| `$35` | data name / other user word | +1 storage address. +3 elementary item: address of its PIC entry; group item: group length. All zero for names that are not data (`C64`, `CHR`, `DISK-1541`, the PROGRAM-ID) | tokeniser creates, COSYN fills **[verified]**. How CORD tells a length from a PIC pointer: PIC entries always lie at or above `PH_TAB_START` **[inferred]** |
| `$45` | OCCURS item | +1 address of its OCCURS descriptor, +3 element length | COSYN (`OCCURS_SIZE`, `$3D36`) **[verified]**. For an elementary OCCURS item the PIC pointer is replaced by the element length; how CORD then finds the picture is open |
| `$55` | item inside an OCCURS group | +1 address of a 4-byte cell `{offset in the element, descriptor address}`, +3 PIC pointer or group length | COSYN **[verified in code]** |
| `$65` | file name (SELECT) | +1 address of the file's 49-byte FCB, +3 `01 00` once its FD has been seen | COSYN **[verified]** |
| `$75` | 01 record under an FD | +1 **FCB address** (not the record address; the record is at the FCB's buffer address), +3 PIC pointer or group length | COSYN **[verified in code]** |
| `$85` | INDEXED BY name | +1 address of a 6-byte cell (initially `FF`), +3 the OCCURS descriptor it indexes | COSYN **[verified in code]** |
| `$95` | `USAGE IS INDEX` item | +1 storage address (6 bytes), +3 `00 00` | COSYN **[verified in code]** |
| `$03` | alphanumeric literal | +1 flag: 1 = complete literal; 0 / 2 / 3 = first / middle / last part of a literal continued over several lines. +2 content length; text includes the quotes | tokeniser **[verified]**; the flag meanings are from COSYN's VALUE check **[inferred]** |
| `$13` | numeric literal | +1 integer digits, +2 fraction digits; text as typed | tokeniser **[verified]** |
| `$A4` | picture, alphabetic (A only) | +1 size (16-bit), +3 `00` | `PIC_PARSE` **[verified]** |
| `$B5` | picture, numeric display (9 S V) | +1 size (bytes), +2 integer digits, +3 decimals, +4 1 = signed (`S`) | `PIC_PARSE` **[verified]** |
| `$C5` | picture, numeric edited (anything the other four reject) | +1 size, +2 integer digits, +3 decimals, +4 the flag byte of section 7.2 | the tokeniser stores `00 00 00 00`; COSYN validates and fills it **[verified]** |
| `$D3` | picture, alphanumeric (A X 9) | +1 size (16-bit) | `PIC_PARSE` **[verified]** |
| `$E3` | picture, alphanumeric edited (A X 9 B 0 /, at least one A or X) | +1 size (16-bit) | `PIC_PARSE` **[verified]** |

The rules `PIC_PARSE` uses to choose the type are in `TOKENISER.md` section 7.

While SELECT is being parsed, COSYN marks the FILE STATUS item with +3 = 1
and the RELATIVE KEY item with +3 = 2. When those items are declared later,
the marks are checked (FILE STATUS must be `PIC XX`, RELATIVE KEY an
unsigned integer `$B5` picture) and replaced by the PIC pointer.

The text of a picture entry stores `(n)` as `(` followed by n as a 2-byte
binary value, with no `)`, and ends with `$FF`. For example, `S9(8)V99` is
stored as `S 9 ( 08 00 V 9 9 FF`.

### 6.1 OCCURS descriptor (10 bytes, below the table)

```
+0  base address of the table (for a table nested in another OCCURS:
    offset inside the enclosing element [inferred])
+2  address of the enclosing OCCURS descriptor, 0 if none
+4  occurs count as 4 ASCII digits ("0012")
+8  element length
```

ADDING, `02 ENTRY-TABLE PIC X OCCURS 12 TIMES`: `76 6A | 00 00 | "0012" |
01 00`. The count comes from a numeric literal with no fraction and at most
4 digits. It may not be 0. OCCURS is not allowed at level 01 or 77.
**[verified in code and on ADDING]**

### 6.2 File control block (49 bytes, after the source)

COSYN builds the FCB in the resident `SEQ_FCB` and copies it to the file's
FCB. The first 12 bytes use the layout of the resident I/O layer (see `IOB`
in `src/cobol64.s`), so CORD can pass the FCB straight to `IO_OPEN` and the
other I/O routines.

| Offset | Contents | Set from |
|---|---|---|
| +0 | device: 8 disk, 4 printer | `ASSIGN TO DISK-1541` / `PRINTER-1525` |
| +1 | logical file number: disk 8, 9, … 14 in SELECT order; printer 4 | COSYN (`NEXT_DISK_LFN`, at most 7 disk files) |
| +2 | record buffer address | FD |
| +4 | record length = longest 01 record of the FD | FD |
| +6 | file-name pointer (to +24) | OPEN |
| +8 | relative record number, 1 after OPEN | OPEN, READ, WRITE |
| +10 | organisation: `S` sequential, `L` relative | `ORGANIZATION IS …` |
| +11 | drive (IEC device) 8-11; 0 for the printer | `DRIVE-8` … `DRIVE-11`, required after `DISK-1541` |
| +12…+15 | ? (zero after COSYN; OPEN copies 4 bytes from `$535D`) | OPEN |
| +16 | FILE STATUS item entry, or 0 | `FILE STATUS IS` |
| +18 | RELATIVE KEY item entry, or 0 | `RELATIVE KEY IS` |
| +20 | open mode: 0 closed, INPUT/OUTPUT/I-O token when open, 4 after end of file. +21: relative read state | OPEN, CLOSE, READ |
| +22 | access: 0 sequential, 1 sequential with a key, 2 random (key required) | `ACCESS MODE IS …` |
| +23 | FILE-ID length (at most 19) | `VALUE OF FILE-ID IS "…"` |
| +24 | FILE-ID text, without quotes | |

Rules COSYN checks: ASSIGN is required, and each clause may appear once.
Sequential files may not have a RELATIVE KEY. Relative files may not go to
the printer, and their record length must be at most 254. Every FD needs
LABEL RECORD(S), and disk files also need VALUE OF FILE-ID. **[verified in code]**

### 6.3 Storage allocation

* `PH_ALLOC` starts at `PH_SRC_END+1`. Each SELECT takes 49 bytes, then
  `PH_CODE_END = PH_ALLOC`.
* Each FD: every 01 record starts at `PH_ALLOC` (the records share the
  buffer, like an implicit REDEFINES). `PH_ALLOC` then moves past the
  longest one.
* WORKING-STORAGE: 01 records and 77 items in source order, each item
  directly after the previous one, with no alignment. A group starts where
  its first child starts, and its length is the sum of its children.
* Level numbers: only 01, 02-10 and 77 are accepted (`LEVEL_TABLE`).
* `USAGE IS INDEX` items take 6 bytes. INDEXED BY names take a 6-byte cell
  below the table, not working storage.
* Memory runs out when `PH_ALLOC` reaches `PH_TAB_PTR`, which sets
  `PH_ERRORS`.

ADDING: DISPLAY-LINE $6A54 (34 bytes: DISP-SPACE $6A54 20 bytes, DISP-NUMBER
$6A68 14 bytes), ENTRY $6A76 (12), ENTRY-SUB $6A82, KEY-IN $6A84, TOTAL $6A85,
NUMERIC-ENTRY $6A8F, the four `CHR` codes $6A99-$6A9C, `PH_ALLOC` $6A9D.

## 7. Data representation

* **Everything is USAGE DISPLAY, one byte per character or digit.** `PIC 99`
  takes 2 bytes and `PIC S9(8)V99` takes 10. There is no separate sign byte
  and no implied-point byte. **[verified on ADDING]**
* **Sign:** carried in the high nibble of the **first (leftmost) digit**:
  `$3x` = no sign (unsigned), `$4x` = positive, `$5x` = negative. So -123 in
  `S999` is `$51 $32 $33` ("Q23"). Literals get the same classes: no sign
  $30, `+` $40, `-` $50. **[verified in code]** (`X_UNPACK_A/B`, the trace
  printer `X_TRACE_VALUE`, and `X_OPD_SIGNED_LIT`)
* **Uninitialised data:** at the start of every run the whole data area
  `PH_CODE_END..PH_ALLOC` is filled with `9` ($39). VALUE clauses are then
  applied by interpreting the DATA DIVISION tokens again (`X_INIT_DATA`).
  The image therefore contains no initial data, and C1 stops at
  `PH_CODE_END`. **[verified in code]**
* **Arithmetic** unpacks each operand into a 37-byte work area
  (`NUM_A`/`NUM_B`): 18 integer digits right-aligned at offset 18, then 18
  fraction digits (ASCII `0`-`9`), then the sign class. It also keeps the
  start offset and the integer and fraction counts. Calculation is done in
  BCD decimal mode.
* **Index items and INDEXED BY cells** (6 bytes) hold the byte offset as a
  binary word at +0 and the occurrence number as 4 ASCII digits at +2.
  `X_SUBSCRIPT` adds the offset, and IF compares the digits. They start as
  `FF`. **[verified in code; how SET updates them not traced]**

### 7.1 Operand resolution (`X_OPERAND`)

Every statement handler resolves a `$0A` operand into the descriptor `OPD`
($2D62): kind, address, size, sign class and a copy of the 5-byte PIC header
(0 = none). The first operand of a two-operand verb is saved in `OPD_A`
($2D55).

* `+3 > 9999` means a PIC pointer. `+3 <= 9999` means a group or element
  length, with no PIC, so the item is alphanumeric. **This is how CORD tells
  a group from an elementary item.** It also means that an **elementary
  OCCURS item is handled as alphanumeric**: its +3 is the element length.
  For numeric tables, put the numeric item under an OCCURS group (`$55`
  items keep their PIC). **[verified in code]**
* Subscripts: a numeric literal, a data name, or an INDEXED BY name. They
  are checked against the descriptor's count. A value out of range prints
  `**SUBSCRIPT OUT OF RANGE` and ends the program.
* A file or record operand (`$65`/`$75`) copies the FCB into `SEQ_FCB` and
  resolves to the record buffer.

### 7.2 MOVE, numeric storing and editing

MOVE resolves the source once (`OPD_A`), then handles each receiver by its
PIC type (`X_MOVE_ONE`):

* **no PIC (group) or `$D3`:** byte copy, left-aligned, padded with spaces.
* **`$B5` / `$C5`:** the source is unpacked into `NUM_A`. An alphanumeric
  source counts as an unsigned integer made of its last 18 characters.
  Then `X_STORE_NUM` stores it:
  * **`$B5`:** the digits are aligned on the decimal point. High-order
    digits and extra decimals are **cut off without rounding**. A signed
    PIC gets the sign in its first digit ($4x/$5x); an unsigned PIC keeps
    the absolute value.
  * **`$C5`:** edited by `X_EDIT`.
* **`$A4` / `$E3`:** separate path (`X_MOVE_ALPHA_EDIT`, not traced).

**Edited pictures.** COSYN's `PIC_EDIT_CHECK` validates a `$C5` picture and
stores a flag byte in PIC header +4:

| Bit | Meaning |
|---|---|
| $01 | the picture starts with `+`, `-` or `$` |
| $02 | it starts with two *different* symbols of these (e.g. `+$`) |
| $04 | contains `9` |
| $08 | contains `*` (check protection) |
| $10 | contains `Z` |
| $20 / $40 / $80 | floating `$` / `-` / `+` (the symbol appears more than once) |

ADDING's `ZZ,ZZZ,ZZZ.99+` has $14. The character set is `V 0 9 B / Z * +
- , . $`, plus the currency sign from SPECIAL-NAMES. There is no `CR`/`DB`.

How CORD edits (`X_EDIT`):
1. A zero value, in a picture with no `9` and any of bits $08-$80, gives
   all spaces, or for a `*` picture `*` in every position except the
   decimal point.
2. Otherwise the expanded picture is written into the field as a template
   (`X_EDIT_TEMPLATE`), and the digits replace the digit positions
   (`X_EDIT_DIGITS`).
3. Leading zeros and thousands separators become spaces, or `*` with a `*`
   picture. A floating symbol goes just before the first significant
   character.
4. For a negative value, a `+` insertion character becomes `-`
   (`X_EDIT_SIGN`).

The decimal point, currency sign and separator are taken from `PH+0..2`.
**[verified in code; steps 2-4 summarised from reading the routines, not
traced byte by byte]**

**Arithmetic** (ADD, SUBTRACT, MULTIPLY, DIVIDE) all end in `X_ARITH_TAIL`:
* `ROUNDED` adds 1 to the last kept digit if the first dropped one is 5 or
  more (half up, on the absolute value).
* `ON SIZE ERROR` is taken when a non-zero integer digit does not fit in
  the receiver, or when a DIVIDE has a zero divisor (`X_DIV_ZERO`). The
  receiver is then left unchanged.
* Without `SIZE ERROR` the result is truncated like a MOVE.

SUBTRACT works by flipping the sign class ($40 and $50) and adding.

### 7.3 Console statements

* **DISPLAY item …:** each item's bytes are written exactly as stored, through
  a private screen FCB (`X_SCREEN_FCB`: device 3, LFN 3, buffer = the item,
  length = its size). There are **no separators and no automatic newline**.
  Programs display a `VALUE CHR 13` item to end a line, and use `CHR 147`
  (clear screen) and `CHR 18`/`146` (reverse on/off) for screen control.
  Those are PETSCII control codes, which a DOS/65 port must map or
  document. **[verified in code and in ADDING]**
* After each DISPLAY item, `PLOT` reads the cursor position. The debugger
  and trace output use it to start a fresh line (`X_END_DISPLAY_LINE`) and
  then put the cursor back (`X_RESTORE_COLUMN`, 40-column arithmetic).
  **A runtime without the debugger does not need `PLOT`.**
* **ACCEPT item:** the item is filled with spaces, a line is read with
  `INPUT_LINE`, and the characters up to the CR are copied, cut off at the
  item size. There is no numeric conversion.
* **ACCEPT-1-KEY item** (extension): the item is filled with spaces, one key
  is read with `IO_GETKEY` and stored in its first byte.
* **FILTER-NUMERIC src TO dest [ON] ERROR imperative** (extension): parses
  the text of `src` as a number (spaces, digits, the decimal-point
  character) and stores it in `dest`. If the text is not valid, or has too
  many integer digits, the ERROR branch is taken. ADDING uses this to turn
  typed keys into a value. **[details inferred]**

### 7.4 File status codes (`X_SET_STATUS`)

After OPEN, CLOSE, READ and WRITE, two ASCII characters are stored in the
FILE STATUS item and the FCB is written back:

| Code | Meaning |
|---|---|
| `00` | OK |
| `10` | end of file (READ). The FCB's open mode becomes 4 and the AT END branch is taken |
| `23`, `24` | relative-file key errors (READ) **[conditions not traced]** |
| `30` | other I/O error |
| `91` | OPEN of a file that is already open, or CLOSE of one that is not |
| `92` | device not present (`IO_ERR_ST` = $80) |
| `93` | file not open for this operation |
| `94` | READ after end of file |

OPEN builds the CBM DOS file name in the FCB name buffer: FILE-ID followed by
`,S,R` or `,S,W` for sequential files, or `,L,` and the 2-byte record length
for relative files, then `"`. That string is what a DOS/65 I/O layer
receives, and it has to translate it. After OPEN, FCB+20 holds the open-mode
token (INPUT / OUTPUT / I-O), FCB+21 = 0 and FCB+8 holds the relative record
number (starting at 1).

## 8. How CORD runs it

* `IP` ($65/$66) points at the next token byte. `X_FETCH` copies 3 bytes
  from `(IP)` to `VERB`/`OPND`/`OPNDH` ($67-$69), so a `$0A` reference
  arrives with its pointer already in `OPND`. It then advances IP by 1 and
  skips `$Dn` bytes. A byte below $08 means end of line, so it follows
  `LINE_LINK` (`X_NEXT_LINE`), skipping comment records.
* `X_DISPATCH` sends `VERB` ($10-$2F) through `X_VERB_TABLE`. Each handler
  parses its own operands with `X_FETCH` and returns through
  `JMP X_STMT_DONE`.
* **Run start:** `X_RUN` calls `X_INIT_DATA` (fill the data area with `9`,
  apply VALUE clauses, mark every file closed), then starts at
  `PH_PROC_START`.
* **Machine interface:** CORD's only calls outside itself are:
  * the resident I/O layer (`IO_OPEN`, `IO_READ`, `IO_WRITE`, `IO_CLOSE`,
    `IO_GETKEY`, `IO_RESET`, always with `SEQ_FCB`, plus `IO_ERR_A`,
    `IO_ERR_ST` and `DOS_STATUS_TXT`);
  * console routines (`PRINT_LINE`, `PRINT_OUTBUF`, `INPUT_LINE`), the
    BCD/number helpers, `MUL16`, `PARSE_QUOTED` and `KEY_LOOKUP` (debugger
    menu);
  * three `PLOT` calls, used only for debugger/trace output (section 7.3);
  * `MAIN_MENU` / `MENU_PROMPT` when the program ends.
* **PERFORM para [THRU para]** is the only form. There is no `UNTIL`, and
  no `n TIMES`. A 12-byte frame is pushed on `X_PERF_STACK` ($25AC, growing
  upward, about 11 levels before `**PERFORM STACK ERROR`):

  ```
  +0  last paragraph of the range (symbol entry)
  +2  return IP (just after the PERFORM statement)
  +4  paragraph that was executing (X_CUR_PARA)
  +6  LINE_HDR of the PERFORM line (type, BCD number, link)
  ```

  Execution then continues at the paragraph's line (entry +1). Every `$10`
  paragraph marker (`X_PARAGRAPH`) compares the paragraph that just ended
  with frame +0. If they match, it pops the frame and returns. Otherwise the
  new paragraph becomes `X_CUR_PARA`. **[verified in code]**
* **IF condition:** `operand [IS] [NOT] NUMERIC | ALPHABETIC |
  GREATER|LESS|EQUAL [THAN|TO] operand`. **One condition only:** there is no
  AND/OR and no `<` `>` `=`. **[verified in code and reserved-word table]**
  * Two numeric operands (`$B5` or numeric literal) are compared
    algebraically (sign, then 36 digits).
  * An index operand is compared by its occurrence digits.
  * Anything else is compared **byte by byte over the second operand's
    length, without space padding**.
  * `NUMERIC`: every byte is `0`-`9`. `ALPHABETIC`: every byte is a space or
    `A`-`Z`.
  * If false, execution continues at the ELSE or period recorded in the IF
    slot. When ELSE is reached after the true branch, it jumps to its own
    slot target. AT END, INVALID KEY, ON SIZE ERROR and FILTER-NUMERIC ON
    ERROR use the same two exits (`X_TAKE_IMPERATIVE` / `X_SKIP_TO_SLOT`).
* **WRITE … [BEFORE|AFTER [ADVANCING] n LINE(S)]:** on the printer,
  `X_ADVANCE` sends n line feeds before or after the record, with 1 line
  before as the default. A disk file must be open OUTPUT or I-O (else
  status `93`).
* Reaching the `03` end record with an empty PERFORM stack ends the program.
  Otherwise it is `**LAST LINE ERROR`.
* The line header of the current line is kept in `LINE_HDR` ($169D, resident),
  and the debugger compares `LINE_NUM` with the BREAK/TRACE line numbers.

## 9. Text source format (`CS<name>` files)

`ED_CRUNCH` writes, and `ED_IMPORT` reads, a SEQ file of **fixed 74-byte
records with no CR**. Each record is columns 7-80 of a COBOL reference-format
line. **[verified]**

* column 7 (record byte 0): `*` or `/` = comment line, `-` = continuation of
  a quoted literal
* columns 8-11: Area A (division and section headers, paragraph names, `01`,
  `77`, `FD`)
* columns 12-80: Area B
* no sequence numbers. Import numbers the lines 000100, 000200, …

A DOS/65 front end can read ordinary CR/LF text files and pad each line to
this layout before handing it to the tokeniser.

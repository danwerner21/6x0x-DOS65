# names + comments for COSYN (compiler pass 1)
LABELS = {
    # --- constants / state ---------------------------------------------------
    0x20DB: 'NEXT_DISK_LFN',     # next LFN/secondary address for a disk file (8..14)
    0x20DC: 'K_DISK_1541',       # {len,text} device names compared with ASSIGN TO
    0x20E6: 'K_PRINTER_1525',
    0x20F3: 'K_DRIVE_8',
    0x20FB: 'K_DRIVE_9',
    0x2103: 'K_DRIVE_10',
    0x210C: 'K_DRIVE_11',
    0x2115: 'FD_SEEN_VALUE',     # FD: VALUE OF FILE-ID clauses seen
    0x2116: 'FD_SEEN_LABEL',     # FD: LABEL RECORD clauses seen
    0x2118: 'K_FILE_ID',
    0x2120: 'SEL_SEEN_ASSIGN',   # SELECT clause counters (each allowed once)
    0x2121: 'SEL_SEEN_ORG',
    0x2122: 'SEL_SEEN_ACCESS',
    0x2123: 'SEL_SEEN_STATUS',
    0x2124: 'SEL_RANDOM',        # 1 = ACCESS MODE IS RANDOM
    0x35AC: 'VAL_SIGN',          # VALUE: +/- seen
    0x35AD: 'VAL_CHR',           # VALUE CHR n
    0x35AE: 'VAL_TYPE',          # VALUE literal entry type ($03 / $13)
    0x35AF: 'VAL_INT',           # numeric VALUE: integer digits
    0x35B0: 'VAL_FRAC',          # numeric VALUE: fraction digits
    0x35B1: 'VAL_PTR',           # numeric VALUE: literal entry
    0x35B3: 'CUR_LEVEL',         # level of the entry being parsed (1..10, $77)
    0x35B4: 'CUR_PIC',           # PIC entry of the entry being parsed
    0x35B6: 'LVL_TOP',           # current frame in LVL_STACK
    0x35B8: 'REC_SIZE',          # size of the record just parsed (SYN_RECORD)
    0x35BA: 'IN_FILE_SECTION',   # 1 while parsing FD records
    0x360C: 'ENTRY_FRAME',       # 26-byte frame of the entry being parsed
    0x360E: 'EF_VALUE',          # +2 VALUE clauses
    0x360F: 'EF_PIC',            # +3 PIC clauses
    0x3610: 'EF_INDEX',          # +4 USAGE INDEX
    0x3612: 'EF_OCCURS',         # +6 OCCURS
    0x3614: 'EF_SIZE',           # +8 size (word)
    0x3616: 'EF_DESC',           # +10 OCCURS descriptor address
    0x3618: 'EF_ENTRY',          # +12 symbol entry address
    0x361C: 'EF_OCC_COPY',       # +16 copy of the 10-byte OCCURS descriptor
    0x3626: 'LVL_STACK',         # 11 frames x 26 bytes, frame i = level i
    0x3792: 'LEVEL_TABLE',       # "02",2 ... "10",10
    0x3EE8: 'CUR_LINE',          # record of the line being parsed
    0x408B: 'ENT',               # 6-byte copy of the current symbol entry
    0x408C: 'ENT_ADDR',
    0x408E: 'ENT_INFO',
    0x4091: 'PIC_ENT',           # 5-byte copy of a PIC entry: type, size/int, ...
    0x4096: 'LIT_ENT',           # 5-byte copy of a literal entry header
    0x41ED: 'OCC_DESC',          # OCCURS descriptor being built (10 bytes)
    0x427A: 'FCB_ADDR',          # FCB of the file being parsed
    0x42B0: 'SELECT_COUNT',
    0x44E5: 'EDIT_CHAR_COUNTS',  # {char, count} for V ? 0 9 B / Z * + - , . $
    0x4CC1: 'PIC_EDIT_CHECK',
    # --- control flow --------------------------------------------------------
    0x2125: 'COSYN_MAIN',
    0x2203: 'SYN_INIT',
    0x22A0: 'SYM_RESET',
    0x233D: 'FCB_STORE',
    0x2354: 'SYN_PROGRAM_ID',
    0x238E: 'ERR_INVALID',
    0x239A: 'SYN_AUTHOR',
    0x23AF: 'SKIP_LINE',
    0x23B3: 'SYN_INSTALLATION',
    0x23BE: 'SYN_DATE_WRITTEN',
    0x23C9: 'SYN_SECURITY',
    0x23D4: 'SYN_ENVIRONMENT',
    0x23E7: 'SYN_CONFIGURATION',
    0x23F2: 'EXPECT_SECTION',
    0x2404: 'SYN_SOURCE_COMPUTER',
    0x244F: 'SYN_OBJECT_COMPUTER',
    0x245E: 'SYN_SPECIAL_NAMES',
    0x258C: 'SYN_FILE_CONTROL',
    0x25BA: 'SYN_SELECT',
    0x2628: 'ALLOC_FILE_FCB',
    0x29AD: 'SELECT_CHECK',
    0x2A39: 'SYN_FD',
    0x2C93: 'SYN_DATA_DIVISION',
    0x2CB2: 'SYN_FILE_SECTION',
    0x2D56: 'SYN_DATA_ENTRY',
    0x2E10: 'DE_NEXT_CLAUSE',
    0x2EC3: 'DE_INVALID',
    0x2EDD: 'ERR_DUPLICATE',
    0x2EEB: 'DE_USAGE',
    0x2F2E: 'DE_OCCURS',
    0x30DA: 'ALLOC_INDEX',
    0x310B: 'DE_VALUE',
    0x3263: 'DE_PIC',
    0x32F1: 'DE_CHECK',
    0x3562: 'LVL_INIT',
    0x37B7: 'SYN_RECORD',
    0x3898: 'OCCURS_SIZE',
    0x3929: 'ERR_MEMORY',
    0x3934: 'LVL_PUSH',
    0x3DBC: 'ADVANCE_ADDR',
    0x3DEB: 'ASSIGN_ADDRS',
    0x3E48: 'SYN_WORKING_STORAGE',
    0x3EED: 'NEXT_TOKEN',
    0x3F50: 'NEXT_LINE',
    0x42DA: 'GET_ENTRY',
    0x4306: 'SYN_ERROR',
    0x430B: 'SYN_REPORT',
    0x435B: 'SYN_IDENTIFICATION',
    0x4366: 'EXPECT_DIVISION',
    0x4374: 'SKIP_EXPECT_PERIOD',
    0x4377: 'EXPECT_PERIOD',
    0x4385: 'ERR_MISSING_WORD',
    0x4391: 'ERR_MISSING_PERIOD',
    0x439D: 'COSYN_DONE',
    0x43C6: 'HIST_CLEAR',
    0x43D3: 'HIST_PUSH',
    0x440C: 'LIST_RECENT_LINES',
}
BLOCK = {
    0x20D8: """======================================================================
 COSYN - compiler pass 1 (overlay, loaded at $20D8)
 Checks the IDENTIFICATION, ENVIRONMENT and DATA DIVISIONs of the
 tokenised program and completes their symbol-table entries:
   - SELECT: a 49-byte FCB per file, allocated after the source
     (PH_CODE_END follows it); the file name becomes a $65 entry.
   - FD: record entries ($75) share the FCB's record buffer; the FCB's
     record length is the longest record.
   - WORKING-STORAGE: storage allocated in source order from PH_ALLOC.
   - Data entries get address + PIC pointer or group length; OCCURS
     descriptors and INDEXED BY cells are allocated below the table
     (PH_TAB_PTR).
 Also sets PH+0..2 (SPECIAL-NAMES) and PH_DATA_DIV.  Sets PH_STATUS
 and continues with COMPILE_NEXT (COSYNP).
 See docs/PROGRAM_FORMAT.md section 6.
======================================================================""",
    0x2125: """----------------------------------------------------------------------
 COSYN_MAIN: run the phases in order; after each, CMP_ABORT = 1 ends
 the pass.  IDENTIFICATION, PROGRAM-ID, AUTHOR, INSTALLATION,
 DATE-WRITTEN, SECURITY, ENVIRONMENT, CONFIGURATION, SOURCE-COMPUTER,
 OBJECT-COMPUTER, SPECIAL-NAMES, INPUT-OUTPUT/FILE-CONTROL, DATA,
 FILE SECTION, WORKING-STORAGE.  The procedure division is not looked
 at (COSYNP).
----------------------------------------------------------------------""",
    0x2203: """SYN_INIT: print **START SYNTAX, PH_ALLOC = PH_SRC_END+1, start at the
first line, SYM_RESET, PH_TAB_PTR = PH_TAB_START, defaults
PH = '.' '$' ',', NEXT_DISK_LFN = 8, clear error state.""",
    0x22A0: """SYM_RESET: walk the symbol table and clear the results of an earlier
compile: paragraph entries ($25) keep their type, every other name
($35..$95) becomes $35; address and info fields are set to 0.
Literal and PIC entries are left alone.""",
    0x233D: "FCB_STORE: copy SEQ_FCB (49 bytes) to the file's FCB at FCB_ADDR",
    0x23AF: "SKIP_LINE: ignore the rest of the line (AUTHOR etc. paragraphs)",
    0x258C: """SYN_FILE_CONTROL: PH_CODE_END = PH_ALLOC, then optional
INPUT-OUTPUT SECTION. FILE-CONTROL. and its SELECT entries.""",
    0x25BA: """----------------------------------------------------------------------
 SYN_SELECT:  SELECT file
                ASSIGN TO DISK-1541 DRIVE-8|9|10|11 | PRINTER-1525
                [ORGANIZATION IS SEQUENTIAL|RELATIVE]
                [ACCESS MODE IS SEQUENTIAL|RANDOM [RELATIVE KEY IS name]]
                [FILE STATUS IS name]
 The device names are ordinary user words compared as text.  The
 file name ($35, unused) becomes {$65, FCB address, 0}; the FCB is
 built in SEQ_FCB and copied out by FCB_STORE.  Disk files get LFN
 8..14 from NEXT_DISK_LFN (max 7); the printer gets LFN 4.
----------------------------------------------------------------------""",
    0x29AD: """SELECT_CHECK: ASSIGN is required; sequential files may not have a
RELATIVE KEY; relative files may not go to the printer.  FCB+22 =
2 (random, key required), 1 (sequential with key) or 0.""",
    0x2A39: """----------------------------------------------------------------------
 SYN_FD:  FD file  [VALUE OF FILE-ID IS "name"]  [LABEL RECORD(S)
          IS|ARE STANDARD|OMITTED] .   01 records...
 Loads the file's FCB into SEQ_FCB.  FILE-ID: single literal of at most
 19 characters, copied without quotes to FCB+24, length in FCB+23.
 LABEL is required; disk files also need FILE-ID.  Every 01 record starts at the same
 address (FCB+2 = record buffer = PH_ALLOC); FCB+4 = longest record.
----------------------------------------------------------------------""",
    0x2C93: "SYN_DATA_DIVISION: PH_DATA_DIV = the DATA DIVISION line record",
    0x2CB2: """SYN_FILE_SECTION: FD entries; PH_ALLOC moves past each record buffer.
Relative files: record length at most 254 (**RELATIVE FILE SIZE ERROR).""",
    0x2D56: """----------------------------------------------------------------------
 SYN_DATA_ENTRY: one data description entry (level already read):
   name|FILLER [USAGE IS INDEX] [OCCURS n TIMES [INDEXED BY i...]]
   [VALUE IS [+|-] literal | CHR n] [PIC IS picture] .   (any order)
 The name must be an unused $35 entry (else **DUPLICATE IDENTIFIER).
 It is stored as {$35, PH_ALLOC, 0} (01 under an FD: {$75, FCB, 0});
 DE_CHECK validates the combination and adds the size to EF_SIZE.
----------------------------------------------------------------------""",
    0x2EEB: "DE_USAGE: USAGE IS INDEX -> type $95, info 0, size 6",
    0x2F2E: """DE_OCCURS: OCCURS n [TIMES]: n = numeric literal, no fraction, max 4
digits, not 0.  Allocates a 10-byte descriptor below the table:
  +0 base address   +2 enclosing descriptor (0)   +4 n as 4 ASCII digits
  +8 element size (filled in later)
INDEXED BY: each name must be unused; ALLOC_INDEX gives it 6 bytes
(FF..) below the table and it becomes {$85, cell, descriptor}.""",
    0x310B: """DE_VALUE: VALUE IS [+|-] literal, or VALUE CHR n.  Not allowed in the
FILE SECTION.  A long alphanumeric literal may continue as several
$03 literals (flag 0/2/3), total at most 120 characters.""",
    0x3263: """DE_PIC: PIC IS <picture entry>; C5 (edited) pictures are checked.
The 5-byte PIC entry header is copied to PIC_ENT.""",
    0x32F1: """----------------------------------------------------------------------
 DE_CHECK: validate an entry and add its size to EF_SIZE.
   FILLER: needs PIC, no VALUE, not at level 77.
   VALUE needs PIC and no OCCURS/INDEX.  OCCURS not allowed at 01/77.
   VALUE CHR n: n <= 255, PIC X.  Numeric VALUE: PIC $B5, sign only if
   PIC is signed, digits must fit.  Alphanumeric VALUE: not with $B5;
   $C5 needs exactly the picture size, others at most the size.
   INDEX items: no PIC/OCCURS, size 6.
   Elementary: entry+3 = PIC entry; size = PIC size (byte for B5/C5,
   word otherwise).
 Also checks FILE STATUS (PIC XX) and RELATIVE KEY (unsigned integer
 $B5) items marked during SELECT.
----------------------------------------------------------------------""",
    0x3562: "LVL_INIT: clear LVL_STACK; frame i gets level number i",
    0x37B7: """----------------------------------------------------------------------
 SYN_RECORD: an 01 entry and all its subordinate entries (levels
 02-10, read through LEVEL_TABLE), using LVL_STACK to close groups.
 When a group closes its size is the sum of its children and is stored
 in entry+3; OCCURS multiplies the element size (OCCURS_SIZE).
 Items under an OCCURS become $55 with a 4-byte cell {offset in
 element, descriptor} below the table.  Out: REC_SIZE; PH_ALLOC moves
 past the record.
----------------------------------------------------------------------""",
    0x3898: "OCCURS_SIZE: element size -> descriptor+8, size = element * n",
    0x3929: "ERR_MEMORY: PH_ERRORS = 1, CMP_ABORT = 1",
    0x3DEB: "ASSIGN_ADDRS: give the entries of the closing frames consecutive addresses from PH_ALLOC",
    0x3E48: """SYN_WORKING_STORAGE: 01 records (SYN_RECORD) and 77 items (SYN_DATA_ENTRY)
in any order, allocated from PH_ALLOC; stops at the first other line
start.  PH_ALLOC must stay below PH_TAB_PTR.""",
    0x3EED: """----------------------------------------------------------------------
 NEXT_TOKEN: like CORD's X_FETCH: copy 3 bytes from IP to VERB/OPND,
 advance IP by 1 (3 for $0A), skip $Dn spacing.  A byte < $08 ends the
 line: NEXT_LINE follows LINE_LINK, skips comment records and stops at
 the end record (**LAST LINE ERROR unless CMP_FLAG4).  Every new line
 is pushed on LINE_HIST.
----------------------------------------------------------------------""",
    0x42DA: "GET_ENTRY: PTR1 = OPND, copy its 6 bytes to ENT",
    0x4306: """SYN_ERROR: CMP_ABORT = 1, then SYN_REPORT: list the recent lines
(LIST_RECENT_LINES), print '******' + the message, count the error;
the 50th error prints **TOO MANY ERRORS and ends the pass.""",
    0x439D: """COSYN_DONE: PH_STATUS = 1 if PH_ERRORS (memory full) or CMP_ABORT is set,
else 2; continue with COMPILE_NEXT (which runs COSYNP).""",
    0x4CC1: """PIC_EDIT_CHECK: validate a $C5 picture (character counts in
EDIT_CHAR_COUNTS, positions of + - $ . ,) and compute its flag byte
(PIC header +4): $01 leading symbol, $02 two different leading symbols,
$04 has 9, $08 has *, $10 has Z, $20/$40/$80 floating $ / - / +.
RESULT = 0: invalid picture.""",
}

# SOURCE-COMPUTER / OBJECT-COMPUTER accept only this name: length byte + text,
# compared over 4 bytes.  A port can change it to another name of 3 letters.
LABELS[0x4276] = 'K_COMPUTER_NAME'

# Milestone 5 (DOS/65 port only): the listing of a line skips the 4-byte
# slot of ESCAPE as it does ERROR's (DT_ESCAPE_SLOT in dos65/cobc.s).
LABELS.update({0x5C73: 'DT_SKIP_SLOT', 0x5C81: 'DT_SKIP_ONE'})
PORT_REPLACE = {
    0x5C6F: (4, ['        jmp  DT_ESCAPE_SLOT', '        nop']),    # not INVALID: ESCAPE?
}
COMMENTS = {0x2435: 'name must be COMPUTER_NAME (C64: 3,"C64")'}
# The name and the length compared (length byte + text) are build settings:
# the DOS/65 port (dos65/cobc.s) sets them to 5,"DOS65" and 6.
OPSYM = {0x2435: 'COMPUTER_NAME'}
DEFAULTS = {'COMPUTER_NAME': 'K_COMPUTER_NAME', 'COMPUTER_NAME_SIZE': '4'}

# High byte the disassembler paired with an unrelated label that has the
# same low byte; it must follow LINE_NUM when the resident part moves (DOS/65).
IMMSYM = {0x5768: '>LINE_NUM', 0x2441: 'COMPUTER_NAME_SIZE',
          # "**MEMORY SIZE EXCEEDED": a pointer past the message's prefix, which
          # the disassembler leaves as plain numbers
          0x42EF: '<(MSG_MEM_EXCEEDED+2)', 0x42F3: '>(MSG_MEM_EXCEEDED+2)'}

# Two pointers kept as data in the listing printer: OUTBUF+11 and OUTBUF+6 (where the
# de-tokenised text goes).  As .word they follow OUTBUF when the resident
# part moves (DOS/65); as plain bytes they wrote into COBC itself.
WORDS = [(0x57A5, 0x57A9)]

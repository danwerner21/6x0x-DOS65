LABELS = {
    0x2680: 'EC_EXIT',
    0x26FA: 'EC_DELETE',
    0x281C: 'EC_LIST_L',
    0x3714: 'EC_RESEQUENCE',
    0x37B6: 'EC_AUTO',
    0x3B15: 'EC_PDESC',
    0x3BB9: 'EC_PSYM',
    0x3E1F: 'EC_DIRECTORY_DIR',
    0x39BE: 'ED_KEYWORDS',
    0x20D8: 'ED_SIGNATURE',
    0x20DF: 'ED_CRUNCH',
    0x2171: 'ED_IMPORT',
    0x21CB: 'ED_NEW_PROGRAM',
    0x226C: 'ED_ENTRY',
    0x228A: 'ED_RESUME',
    0x3CA1: 'ED_SWAP_PROMPT',
    # --- input line -> stored line record -------------------------------
    0x22C3: 'ED_IMPORT_NEXT',
    0x23FE: 'ED_PROCESS_INPUT',
    0x24F7: 'ED_INVALID_ENTRY',
    0x2554: 'LN_STORE',
    0x2594: 'LN_LINK_IN',
    0x25ED: 'LN_APPEND',
    0x266F: 'ERR_MEMORY_FULL',
    0x2686: 'LN_FIND',
    0x3666: 'LN_MARK_DELETED',
    0x36F5: 'TK_PARA_ENTRY',
    # --- tokeniser (text line -> line record) -----------------------------
    0x2D94: 'TK_NOT_FIRST',
    0x41B5: 'PIC_PARSE',
    0x4108: 'PIC_LEN',
    0x4109: 'PIC_TEXT',
    0x434D: 'PIC_CLASSIFY',
    0x46B8: 'PIC_COUNT',
    0x46C0: 'PIC_COUNT_FROM',
    0x48A5: 'PIC_COUNT_INT',
    0x48B2: 'PIC_COUNT_FRAC',
    0x48C0: 'PIC_RESET',
    0x4906: 'PIC_NO_CR_DB',
    0x4E41: 'PIC_COUNT_P',
    0x4161: 'PIC_SYMBOLS',
    0x2BFC: 'TK_SCAN_STRING',
    0x38B9: 'TK_INDENT',
    0x2835: 'TK_SCAN_WORD',
    0x28C1: 'TK_SCAN',
    0x2D28: 'TK_LINE_START',
    0x2D48: 'TK_NEXT_WORD',
    0x2D82: 'TK_CLASS_TABLE',
    0x2D95: 'TK_C0_EOL',
    0x2DA1: 'TK_C1_ERROR',
    0x2DAF: 'TK_C2_NUMBER',
    0x2E7A: 'TK_C4_STRING',
    0x2ECC: 'TK_C6_PERIOD',
    0x2EEA: 'TK_C7_SPECIAL',
    0x2EF8: 'TK_EMIT_BYTE',
    0x2FC2: 'TK_C8_WORD',
    0x30F6: 'TK_C5_PICTURE',
    0x312A: 'TK_CLASSIFY',
    0x32AC: 'TK_FIND_RESERVED',
    0x34B0: 'SYM_ADD',
    0x3514: 'TK_EMIT_REF',
    0x355F: 'SYM_FIND',
    0x3867: 'TK_C3_COMMENT',
    # --- de-tokeniser (line record -> text) -------------------------------
    0x53D3: 'DT_LINE',
    0x5585: 'DT_SYMREF',
    0x5570: 'DT_SPACES',
    0x5874: 'DT_SKIP_TOKEN',
    0x5930: 'DT_WORD',
    0x5A7B: 'DT_PERIOD',
}
BLOCK = {
    0x20D8: """======================================================================
 COEDIT - line-numbered source editor (overlay, loaded at $20D8)
 Entered from the resident module at:
   ED_ENTRY ($226C)   edit (returns via JMP (EDIT_RETVEC))
   ED_RESUME ($228A)  continue after a compile started from the editor
   ED_CRUNCH ($20DF)  menu 7 CRUNCH: write the source as text to CS<name>
   ED_IMPORT ($2171)  undocumented CRIP: read source from SEQ file CS<name>
   ED_SWAP_PROMPT ($3CA1)  "REMOVE VS64COBOL DISK AND INSERT YOUR DISK"
 The first seven bytes are a signature string, not code.

 PORT NOTE: the editor UI is not needed for a text-file compiler, but
 this overlay also holds the TOKENISER (TK_*, SYM_*) that turns a text
 line into the tokenised line record COSYN/COSYNP/CORD work on, and the
 DE-TOKENISER (DT_*).  See docs/PROGRAM_FORMAT.md and docs/PORTING.md.
======================================================================""",
    0x20DF: """ED_CRUNCH: de-tokenise every line (DT_LINE) and write columns 7-80 of
it (74 bytes, OUTBUF+6) as one record of the SEQ file CS<name>.""",
    0x2171: """ED_IMPORT: open CS<name> for reading, set IMPORT_ACTIVE and enter the
editor, which then takes its input lines from the file instead of the
keyboard and tokenises them like typed lines.""",
    0x21CB: """----------------------------------------------------------------------
 ED_NEW_PROGRAM: initialise an empty program:
   PH_STATUS=0, PH_STATE=1, list head record at $6514 = 04 000000 <$651A>,
   end record at $651A = 03 FF .., PH_SRC_END=$6520, $CFFF=$FF (empty
   symbol table), PH_TAB_START=$CFFF.
----------------------------------------------------------------------""",
    0x2835: """----------------------------------------------------------------------
 TK_SCAN_WORD: scan the next word of INBUF from column TK_COLUMN into
 NAME_LEN/NAME_TEXT and set TK_CLASS:
   0 end of line          1 error             2 numeric literal
   3 comment line (* or / in column 7)        4 quoted literal
   5 picture string (word after PIC)          6 period
   7 single + - ( )       8 word (reserved word or user name)
 TK_AREA_A=1 if the word starts in columns 8-11.
----------------------------------------------------------------------""",
    0x2D48: """----------------------------------------------------------------------
 TK_NEXT_WORD: tokeniser main loop.  Scan one word and dispatch on its
 class through TK_CLASS_TABLE; each handler appends to LINE_BODY and
 jumps back here.
----------------------------------------------------------------------""",
    0x2D82: """Tokeniser word-class dispatch table, indexed by TK_CLASS (0..8).
(Not the editor command table - that is ED_KEYWORDS.)""",
    0x2DAF: """TK_C2_NUMBER: numeric literal.  In Area A "77" -> token $08 and
"01" -> token $09.  Anything else becomes a $13 literal entry
{13, int digits, frac digits, len, text} referenced as $0A <ptr>.""",
    0x2E7A: """TK_C4_STRING: quoted literal -> $03 entry {03, flag, content len, len,
"text"} (quotes included), referenced as $0A <ptr>.""",
    0x2ECC: "TK_C6_PERIOD: emit $11",
    0x2EEA: "TK_C7_SPECIAL: emit the character itself ( + - ( ) )",
    0x2EF8: """TK_EMIT_BYTE: append NAME_TEXT[0] to LINE_BODY, then reserve operand
slots that COSYNP fills in later:
   IF, ELSE, ERROR, END, INVALID: 4 bytes FF     GO: 2 bytes FF
A word after IS sets/clears TK_PIC_NEXT handling; PIC sets TK_PIC_NEXT.""",
    0x2FC2: """----------------------------------------------------------------------
 TK_C8_WORD: reserved word -> its token (tokens >= $E0 are division /
 section words and must start in Area A).  Otherwise a user name: find or
 add a symbol entry ($25 paragraph if it is in Area A in the PROCEDURE
 DIVISION - the line then gets a $10 marker; $35 for any other name) and
 emit $0A <ptr>.  A paragraph entry holds the address of its line.
----------------------------------------------------------------------""",
    0x30F6: """TK_C5_PICTURE: picture string -> entry {class<<4|off, size...,len,
chars with '(' n ')' stored as '(' + 2-byte binary n, $FF}.""",
    0x312A: """TK_CLASSIFY: decide between a user word (TK_CLASS 8, max 30 chars of
A-Z 0-9 -, not ending in '-') and a numeric literal (class 2, at most
18 digits), else 1 = error.""",
    0x32AC: "TK_FIND_RESERVED: look NAME_TEXT up in RESERVED_WORDS; TK_CLASS = token",
    0x34B0: """----------------------------------------------------------------------
 SYM_ADD: append NAME_LEN/NAME_TEXT to the entry being built in TK_ENTRY
 (at (PTR1)), then move PH_TAB_START down by its size and copy it there.
 Out: PTR1 = new entry.  The low nibble of the entry's type byte is the
 offset of its length byte.
----------------------------------------------------------------------""",
    0x3514: "TK_EMIT_REF: append $0A + PTR1 (symbol entry address) to LINE_BODY",
    0x355F: """SYM_FIND: linear search from PH_TAB_START for an entry whose name equals
NAME_LEN/NAME_TEXT ($FF at $CFFF ends the table).  RESULT=1, PTR1 = entry
if found.""",
    0x3867: "TK_C3_COMMENT: store the whole line as a type-01 text record (ends in CR)",
    0x53D3: """----------------------------------------------------------------------
 DT_LINE: de-tokenise one line record into OUTBUF (used by LIST and CRUNCH).
 Byte < $08 ends the line, $0A = symbol reference, $11 = period,
 $Dn = n extra blank columns, a reserved-word token prints its word,
 anything else is printed as the character itself.
----------------------------------------------------------------------""",
    0x5874: "DT_SKIP_TOKEN: advance past a token: $0A +3, GO +3, IF/ELSE/ERROR/END/INVALID +5, else +1",
    0x22C3: """----------------------------------------------------------------------
 ED_IMPORT_NEXT (CRIP import active): read the next 74-byte record of
 CS<name> into M3932, copy it to INBUF+6 (columns 7-80), add 100 to the
 6-digit ASCII line counter kept in ED_SIGNATURE, put it in INBUF columns
 1-6, echo the line and process it like a typed line.  End of file closes
 the file and leaves the editor.
----------------------------------------------------------------------""",
    0x23FE: """ED_PROCESS_INPUT: INBUF holds one input line.  If columns 1-6 are digits
(CHECK_6_DIGITS) it is a source line: remember it for AUTO and LN_STORE
it.  Otherwise it is an editor command (ED_KEYWORDS).""",
    0x2554: """----------------------------------------------------------------------
 LN_STORE: tokenise INBUF and store it in the program.
   In : INBUF = 80 columns, 1-6 = ASCII line number, 7-80 = source text
   Refused (message only) when PH_ERRORS = 1 (memory full earlier).
   1. LINE_NUM = PACK_BCD3(INBUF[0..5]), LINE_HDR = 02,
      PH_STATE = 2 (edited), PH_STATUS = 0 (must recompile).
   2. TK_LINE_START builds LINE_HDR/LINE_BODY (LINE_BODY_LEN bytes);
      a comment line sets LINE_HDR = 01; an error sets LINE_HDR = 06
      and nothing is stored.
   3. LN_FIND looks up LINE_NUM.  Existing line: LN_MARK_DELETED the old
      record and take over its link.  New line: take over the link of
      the predecessor.  Either way the predecessor's link is set to the
      new record, so the list stays sorted by line number.
   4. LN_APPEND: copy LINE_HDR + 6+LINE_BODY_LEN bytes to PH_SRC_END,
      advance PH_SRC_END, write END_REC_TYPE (03) there, and fail with
      "**MEMORY SIZE EXCEEDED" (PH_ERRORS = 1) if fewer than 200 bytes
      remain below PH_TAB_START.
 Records are never moved: the memory order is the order of entry, the
 link chain gives the line order.  For a batch compiler that reads lines
 in ascending order, step 3 reduces to "link after the last record".
----------------------------------------------------------------------""",
    0x2686: """LN_FIND: walk the line list from $6514 comparing LINE_NUM (3-byte BCD)
with each record's number.  Out: RESULT=1, PTR1 = record if equal;
RESULT=0 if not present.  WORK_1698+3/4 = address of the link field
that points to that position (the predecessor's link).  The end record
has number FFFFFF, so the search always stops.""",
    0x3666: """LN_MARK_DELETED (PTR2 = record): set its type to 07.  If the line
started a paragraph ($10 $0A <entry>) and the new line does not define
the same paragraph (TK_PARA_ENTRY), turn that entry into a plain
name ($35), so the paragraph no longer exists.""",
    0x36F5: "Paragraph entry defined by the line being tokenised ($0000 = none)",
    0x2D94: "1 once the line has produced a token (77/01 must come first)",
    0x2D28: """----------------------------------------------------------------------
 TK_LINE_START: tokenise INBUF into LINE_BODY.
   In : INBUF (columns 1-80), LINE_HDR = 02, LINE_NUM set.
        Program header ($6500-$651F) and symbol table (PH_TAB_START).
   Out: LINE_BODY / LINE_BODY_LEN; LINE_HDR = 01 (comment) or 06 (error,
        "**INVALID ENTRY" already printed); new symbol entries below
        PH_TAB_START; TK_PARA_ENTRY.  A paragraph entry is given the
        address PH_SRC_END, i.e. where LN_APPEND will put this line.
   Returns with RTS from TK_C0_EOL / TK_C1_ERROR / TK_C3_COMMENT.
----------------------------------------------------------------------""",
    0x41B5: """----------------------------------------------------------------------
 PIC_PARSE: the word after PIC [IS] (TK_PIC_NEXT = 1).  1-30 chars,
 else TK_CLASS = 1.  Copies it to PIC_TEXT/PIC_LEN, storing (n) as '('
 plus n as a binary word (n = 1-9999, at most 4 digits) and ending with
 $FF.  PIC_CLASSIFY then counts the characters (PIC_COUNT, with (n)
 adding n-1 to the character before it) against PIC_SYMBOLS:
   only A           -> $A4 {size word, 0}
   only 9 S V       -> $B5 {size, int digits, frac digits, 1 if S}:
                       1-18 9s, S only first, at most one S and one V
   only A X 9       -> $D3 {size word}, not all A and not all 9
   only A X 9 B 0 / -> $E3 {size word}, with at least one A or X
   anything else    -> $C5 {0,0,0,0}: COSYN's PIC_EDIT_CHECK validates it
 'CR' or 'DB' makes every test fail.  Other errors -> TK_CLASS = 1.
 docs/TOKENISER.md section 7; tools/cobtok.py pic_parse().
----------------------------------------------------------------------""",
    0x46B8: """PIC_COUNT (PTR2 = first PIC_SYMBOLS entry, RESULT = entries): count
PIC_TEXT against the entries.  RESULT = 1 at the $FF end, 0 at a
character not in the list.  PIC_COUNT_INT stops at V or '.'.""",
    0x38B9: """TK_INDENT: a word in Area B after 2+ spaces gets $Dn bytes (n = spaces,
$DF per 15), so the listing keeps the indentation""",
}

COMMENTS = {
    0x46C0: "should be lda #$00: reads the 6510 port ($2F), see TOKENISER.md 6",
}

# Top of the table area (C2). $CFFF on the C64; a DOS/65 build moves it below
# the OS (PC6502: ca65 -D TABLE_TOP=$B7FF).  Used by ED_NEW_PROGRAM.
CONFIG = {0xCFFF: 'TABLE_TOP'}
IMMSYM = {0x225B: '<TABLE_TOP', 0x2260: '>TABLE_TOP',
          # high bytes the disassembler paired with an unrelated label that
          # has the same low byte; they must follow the real symbol when the
          # resident part moves (DOS/65)
          0x41E6: '>NAME_TEXT', 0x53E4: '>LINE_NUM', 0x42D1: '>D4133',
          # pointers into the middle of a resident message (past its prefix),
          # which the disassembler leaves as plain numbers
          0x227F: '<(MSG_START_EDIT+6)', 0x2283: '>(MSG_START_EDIT+6)',
          0x2674: '<(MSG_MEM_EXCEEDED+2)', 0x2678: '>(MSG_MEM_EXCEEDED+2)'}

# Two pointers kept as data in DT_LINE: OUTBUF+11 and OUTBUF+6 (where the
# de-tokenised text goes).  As .word they follow OUTBUF when the resident
# part moves (DOS/65); as plain bytes they wrote into COBC itself.
WORDS = [(0x5421, 0x5425)]

# Milestone 5 (DOS/65 port only): the DOS/65 dialect of the tokeniser.
# ", " (a comma followed by a space or the end of the line) is a separator,
# like a space, except in a picture string; and ESCAPE (token $5D, added to
# RESERVED_WORDS by mkres.py) gets a 4-byte slot like ERROR, for ON ESCAPE.
# Each hook replaces two branches (4 bytes) by a jump of the same size into
# code that dos65/cobc.s appends to the overlay.
LABELS.update({0x29C9: 'TK_SKIP_NOT_SPACE', 0x29DD: 'TK_SKIP_SPACE',
               0x2B9C: 'TK_WORD_PERIOD', 0x2BF6: 'TK_WORD_END',
               0x2F61: 'TK_EMIT_SLOT4', 0x2FBF: 'TK_EMIT_DONE',
               0x2CC6: 'TK_STRING_BAD', 0x2CCC: 'TK_STRING_END'})
LABELS.update({0x58EF: 'DT_SKIP_SLOT', 0x58FD: 'DT_SKIP_ONE'})
PORT_REPLACE = {
    0x29BE: (4, ['        jmp  TK_SKIP_COMMA', '        nop']),     # not a space: a ", "?
    0x2B91: (4, ['        jmp  TK_WORD_COMMA', '        nop']),     # not ( or ): a ", " ends the word
    0x2FBB: (4, ['        jmp  TK_ESCAPE_SLOT', '        nop']),    # not INVALID: ESCAPE?
    0x58EB: (4, ['        jmp  DT_ESCAPE_SLOT', '        nop']),    # DT_SKIP_TOKEN: the same
    0x2CBB: (4, ['        jmp  TK_STRING_COMMA', '        nop']),   # after a literal: not space . CR
}

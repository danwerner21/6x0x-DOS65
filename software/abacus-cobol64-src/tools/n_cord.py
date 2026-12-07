# generated + hand-edited names for CORD
LABELS = {
    0x2638: 'X_VERB_TABLE',
    0x2678: 'X_BAD_VERB',
    0x2679: 'X_PARAGRAPH',
    0x2740: 'X_EXIT',
    0x2743: 'X_GO',
    0x28F8: 'X_PERFORM',
    0x2A19: 'X_STOP',
    0x2F21: 'X_MOVE',
    0x43D0: 'X_V25',
    0x43DF: 'X_IF',
    0x4863: 'X_ELSE',
    0x48AD: 'X_NEXT',
    0x48B6: 'X_ADD_SUBTRACT',
    0x4B25: 'X_MULTIPLY',
    0x4DA2: 'X_DIVIDE',
    0x50AC: 'X_ACCEPT',
    0x510A: 'X_ACCEPT_1_KEY',
    0x513F: 'X_DISPLAY',
    0x5185: 'X_SET',
    0x5369: 'X_OPEN',
    0x550D: 'X_CLOSE',
    0x5573: 'X_READ',
    0x584B: 'X_WRITE',
    0x5B31: 'X_DEBUG_BREAK',
    0x5B51: 'X_DEBUG_TRACE_OFF',
    0x5B59: 'X_DEBUG_TRACE_ON',
    0x6244: 'X_FILTER_NUMERIC',
    # --- interpreter core ---------------------------------------------
    0x214E: 'X_INIT',
    0x21A6: 'X_RUN',
    0x21C9: 'X_FETCH',
    0x21D3: 'X_FETCH_LOOP',
    0x220C: 'X_NEXT_LINE',
    0x2216: 'X_GOTO_LINE',
    0x2267: 'X_END_OF_CODE',
    0x22A1: 'X_CHECK_LINE',
    0x235D: 'X_DISPATCH',
    0x241A: 'X_STMT_DONE',
    0x24DB: 'X_PROGRAM_END',
    0x25AA: 'X_PERF_SP',
    0x25AC: 'X_PERF_STACK',     # 12-byte frames, growing upward
    0x2632: 'X_PERF_LIMIT',
    0x2634: 'X_CUR_PARA',       # paragraph entry being executed
    0x29C3: 'X_PERF_FRAME',
    0x5A3D: 'X_ADVANCE',
    # --- operands ---------------------------------------------------------
    0x2C9D: 'X_TRACE_TOKEN',
    0x2D55: 'OPD_A',            # saved first operand (same layout as OPD)
    0x2D62: 'OPD',              # current operand: kind, address, size, sign, PIC header
    0x2D63: 'OPD_ADDR',
    0x2D65: 'OPD_SIZE',
    0x2D67: 'OPD_SIGN',         # $30 none, $40 +, $50 -
    0x2D68: 'OPD_PIC',          # 5-byte PIC header (type, size/int, ...) or 0
    0x2D7E: 'LIT_BUF',          # literal text / digits without the point
    0x2E7A: 'NUM_A',            # 37-byte numeric work areas
    0x2EA2: 'NUM_B',
    0x2F5B: 'X_OPERAND',
    0x2FC3: 'X_OPERAND_TABLE',
    0x2FE1: 'X_OPD_TABLE_ITEM',
    0x2FFB: 'X_OPD_SIGNED_LIT',
    0x302F: 'X_OPD_NUM_LIT',
    0x30E6: 'X_OPD_ALNUM_LIT',
    0x31A0: 'X_OPD_DATA',
    0x31A4: 'X_OPD_FILE',
    0x31FB: 'X_OPD_INDEX',
    0x3201: 'X_PIC_INFO',
    0x327E: 'X_SUBSCRIPT',
    0x348D: 'X_SUBSCRIPT_ERROR',
    0x3A21: 'X_UNPACK_A',
    0x3AF6: 'X_UNPACK_B',
    0x4230: 'X_TRACE_VALUE',
    # --- files / init -----------------------------------------------------
    0x535B: 'X_FSTAT',          # 2 ASCII chars for the FILE STATUS item
    0x54B2: 'X_SET_STATUS',
    0x54F6: 'X_FCB_STORE',
    0x5EE1: 'X_INIT_COLUMN',
    # --- MOVE / numeric store / editing ------------------------------------
    0x35AF: 'X_MOVE_ONE',
    0x36E0: 'X_MOVE_ALPHA_EDIT',
    0x395F: 'X_MOVE_NUMERIC',
    0x3BD7: 'X_STORE_NUM',
    0x3C62: 'X_EDIT',
    0x3791: 'X_EDIT_TEMPLATE',
    0x3D4B: 'X_EDIT_FILL',
    0x3F63: 'X_EDIT_DIGITS',
    0x409C: 'X_EDIT_SIGN',
    0x4960: 'X_ARITH_TAIL',
    0x43D4: 'X_IF_NOT',         # $4E when NOT was given
    0x43D5: 'X_IF_REL',         # relation token: GREATER / LESS / EQUAL
    0x43D6: 'X_IF_SLOT',        # copy of the IF operand slot (record, address)
    0x43DA: 'X_COND',           # 1 = condition true (also read by ELSE)
    0x4528: 'X_CMP_ALNUM',
    0x4605: 'X_CMP_NUMERIC',
    0x4743: 'X_TEST_NUMERIC',
    0x480C: 'X_TEST_ALPHABETIC',
    0x486E: 'X_TAKE_IMPERATIVE',
    0x487C: 'X_SKIP_TO_SLOT',
    # --- console -----------------------------------------------------------
    0x2A22: 'X_END_DISPLAY_LINE',
    0x2AFB: 'X_RESTORE_COLUMN',
    0x505E: 'X_ACCEPT_TARGET',
    0x5133: 'X_SCREEN_FCB',
    0x513C: 'X_DISP_COL',
    0x513D: 'X_DISP_ROW',
    0x513E: 'X_DISP_OPEN',
    0x628D: 'X_PARSE_NUMBER',
    0x4990: 'X_ROUND',
    0x4A01: 'X_SIZE_ERROR',
    0x4DA1: 'X_DIV_ZERO',
    0x60CC: 'X_INIT_DATA',
}
BLOCK = {
    0x2638: """Verb dispatch table: one handler per token $10-$2F
($10 = paragraph marker, $11 = period, then the verb tokens of RESERVED_WORDS)""",
    0x20D8: """======================================================================
 CORD - run-time system and debugger (overlay, loaded at $20D8)
 A token-threaded interpreter that runs the tokenised source lines at
 $6500 directly (COSYNP has filled the IF/ELSE/GO/... operand slots).
 Execution starts at the line in PH_PROC_START.  The statement token in
 VERB ($10-$2F) is dispatched through X_VERB_TABLE; each handler fetches
 its operands with X_FETCH and returns with JMP X_STMT_DONE.
 Also provides the debugger menu (START/RESUME/SINGLE-STEP/BREAK1-3/
 TRACE...).  See docs/PROGRAM_FORMAT.md for the code format.
======================================================================""",
    0x214E: """X_INIT: reset the PERFORM stack and debugger state, start at
PH_PROC_START, and initialise WORKING-STORAGE (VALUE clauses).""",
    0x21A6: "X_RUN: print START OF PROGRAM, go to the first procedure line, run",
    0x21C9: """----------------------------------------------------------------------
 X_FETCH: fetch the next token.  Copies 3 bytes from (IP) to VERB, OPND,
 OPNDH (so a $0A reference arrives with its pointer in OPND) and advances
 IP by one; $Dn spacing bytes are skipped.  A byte < $08 is the start of
 the next record, i.e. end of line: continue with X_NEXT_LINE.
 Operand-carrying tokens advance IP past their operands themselves.
----------------------------------------------------------------------""",
    0x220C: """X_NEXT_LINE: follow LINE_LINK.  X_GOTO_LINE (PTR1 = record): copy its
header to LINE_HDR, skip comment records (type 01), stop at the end
record (type 03), set IP = record+6 and fetch the first token.""",
    0x2267: """X_END_OF_CODE: ran into the end record.  Normal end if the PERFORM
stack is empty, else "**LAST LINE ERROR".""",
    0x22A1: """X_CHECK_LINE (debug mode): compare the BCD number of the new line with
the BREAK1-3 / TRACE-ON / TRACE-OFF line numbers.""",
    0x235D: """----------------------------------------------------------------------
 X_DISPATCH: main loop.  Debugger hooks, then JMP (X_VERB_TABLE[VERB-$10]);
 a token outside $10-$2F is a BRK.
----------------------------------------------------------------------""",
    0x241A: """X_STMT_DONE: common return of every statement handler: trace output,
GO TO / end-of-PERFORM line changes, then back to X_DISPATCH.""",
    0x2679: """X_PARAGRAPH (token $10, paragraph-name marker): if this paragraph is the
end of the active PERFORM range, pop the 12-byte PERFORM frame and return
to the caller; otherwise just continue.""",
    0x2743: """X_GO: GO TO.  The 2-byte slot after the token is $FFFF in compiled code;
the target is taken from the paragraph entry that follows TO (entry+1 =
address of the paragraph's line), and the next line is set to it.""",
    0x25AA: """PERFORM stack pointer.  Frame (12 bytes):
  +0 last paragraph of the range (entry)   +2 return IP
  +4 X_CUR_PARA at the time of the PERFORM +6 the 6-byte LINE_HDR
     (type, number, link) of the PERFORM line""",
    0x2F5B: """----------------------------------------------------------------------
 X_OPERAND: resolve the operand in VERB/OPND into OPD:
   +0 kind (entry type; literals become $35/$13)   +1 address
   +3 size   +5 sign class   +6 5-byte PIC header (0 = none)
 Dispatch on the entry type's high nibble (X_OPERAND_TABLE):
   $03 literal  -> LIT_BUF (continued parts joined), kind $35
   $13 literal  -> digits without '.', in LIT_BUF; '+'/'-' before a
                   literal gives sign $40/$50 (X_OPD_SIGNED_LIT)
   $35          -> X_PIC_INFO
   $45/$55      -> X_PIC_INFO + X_SUBSCRIPT, kind becomes $35
   $65/$75      -> the file's FCB is copied to SEQ_FCB; address = its
                   record buffer, size = record length (or the
                   record's PIC/group size)
   $85/$95      -> index (no PIC)
----------------------------------------------------------------------""",
    0x3201: """X_PIC_INFO: entry info (+3) > 9999 is a PIC pointer: copy its 5-byte
header to OPD_PIC, size = PIC size (byte for $B5/$C5, else word).
Info <= 9999 is a group / table-element length: no PIC (alphanumeric).
So an elementary OCCURS item ($45, info = element length) is treated
as alphanumeric; items inside an OCCURS group ($55) keep their PIC.""",
    0x327E: """----------------------------------------------------------------------
 X_SUBSCRIPT: '(' sub [sub...] ')'.  Each subscript is a numeric
 literal, a data name or an INDEXED BY name ($85: its cell holds the
 byte offset).  Values are checked against the descriptor's ASCII count
 (4 digits); a negative or too large value prints **SUBSCRIPT OUT OF
 RANGE and ends the program.  The address is base + (n-1) * element
 size, walking enclosing descriptors for nested tables.
----------------------------------------------------------------------""",
    0x3A21: """X_UNPACK_A / X_UNPACK_B: unpack the numeric operand OPD_A / OPD into
NUM_A / NUM_B: 18 integer digits (right aligned at offset 18) + 18
fraction digits, ASCII '0'-'9', followed by the sign class ($30/$40/$50,
taken from the high nibble of the field's first byte), start offset,
integer and fraction digit counts.""",
    0x4230: """X_TRACE_VALUE (debug trace): print a numeric field; first byte $4x
shows '+', $5x shows '-', $3x no sign.""",
    0x54B2: """X_SET_STATUS: store X_FSTAT in the file's FILE STATUS item (if any) and
copy SEQ_FCB back to the file's FCB (X_FCB_STORE).
Codes: 00 ok, 10 end of file, 23/24 relative key errors, 30 I/O error,
90 initial value, 91 OPEN of an open file, 92 device not present,
93 file not open for this operation, 94 READ after end of file.""",
    0x5369: """----------------------------------------------------------------------
 X_OPEN: OPEN INPUT|OUTPUT|I-O|... file.  Builds the DOS name in the
 FCB name buffer: FILE-ID + ",S,R" / ",S,W" (sequential) or ",L," +
 2-byte record length (relative), terminated by '"'.  Calls IO_OPEN
 (not for the printer when PRINT-ON already has it open), then
 FCB+20 = open-mode token, FCB+21 = 0, FCB+8 = record number 1.
----------------------------------------------------------------------""",
    0x5573: """X_READ: READ file [AT] END ...  Sequential: IO_READ; end of file
(IO_ERR_A = $FF) gives status 10, FCB+20 = 4 and takes the AT END
branch.  Relative: records whose first byte is $FF (empty) are
skipped; with a RELATIVE KEY the record number is moved into it.""",
    0x60CC: """----------------------------------------------------------------------
 X_INIT_DATA (start of a run): fill the data area PH_CODE_END..PH_ALLOC
 with '9', then interpret the DATA DIVISION tokens from PH_DATA_DIV up
 to PROCEDURE: every FD marks its file closed (FCB+20/21 = 0), every
 data name becomes the current target and every VALUE clause is moved
 into it.
----------------------------------------------------------------------""",
    0x35AF: """X_MOVE_ONE: MOVE OPD_A to OPD by the receiver's PIC: none (group) or
$D3 -> byte copy, left aligned, space filled; $B5/$C5 -> X_MOVE_NUMERIC;
$A4/$E3 -> X_MOVE_ALPHA_EDIT.""",
    0x395F: """X_MOVE_NUMERIC: unpack the source into NUM_A once per MOVE (an
alphanumeric source counts as an unsigned integer: its last 18
characters), then X_STORE_NUM.""",
    0x3BD7: """----------------------------------------------------------------------
 X_STORE_NUM: store NUM_A into OPD.  $B5: copy int+frac digits aligned
 on the decimal point (high-order digits and extra decimals are cut
 off, no rounding); a signed PIC gets the sign in the first digit's
 high nibble ($4x / $5x), an unsigned PIC drops it.  $C5: X_EDIT.
----------------------------------------------------------------------""",
    0x3C62: """----------------------------------------------------------------------
 X_EDIT: numeric editing.  Flags = PIC header +4 (set by COSYN):
   $01 one leading + - $   $02 two different leading symbols
   $04 has 9   $08 has *   $10 has Z
   $20 floating $   $40 floating -   $80 floating +
 A zero value with no 9 and any of $F8 set gives all spaces, or for a
 '*' picture '*' everywhere except the decimal point.  Otherwise:
 X_EDIT_TEMPLATE writes the expanded picture into the field, digits
 replace 9/Z/*/floating positions (X_EDIT_DIGITS), leading zeros and
 separators become space or '*', a floating symbol goes just before
 the first significant digit, and X_EDIT_SIGN turns '+' into '-' for a
 negative value.  Uses PH+0..2 (point, currency, separator).
----------------------------------------------------------------------""",
    0x4960: """----------------------------------------------------------------------
 X_ARITH_TAIL: common end of ADD/SUBTRACT/MULTIPLY/DIVIDE, result in
 NUM_A, receiver in OPD.  [ROUNDED]: if the first dropped decimal is
 >= 5, add 1 to the last kept digit (on the absolute value).
 [ON] SIZE ERROR: if a non-zero integer digit does not fit, or
 X_DIV_ZERO, the receiver is left unchanged and the imperative runs;
 otherwise store and skip it.  Without SIZE ERROR the result is just
 truncated by X_STORE_NUM.
----------------------------------------------------------------------""",
    0x513F: """----------------------------------------------------------------------
 X_DISPLAY: DISPLAY item item ...  Each item's bytes are written as-is
 (IO_WRITE through X_SCREEN_FCB: device 3, LFN 3) with no separator
 and NO newline - programs DISPLAY a CHR 13 item themselves.  After
 each item the cursor position is read with PLOT into X_DISP_COL/ROW
 and X_DISP_OPEN = 1; these are only used by the debugger/trace
 (X_END_DISPLAY_LINE, X_RESTORE_COLUMN).
----------------------------------------------------------------------""",
    0x50AC: """X_ACCEPT: fill the item with spaces, INPUT_LINE, copy INBUF up to the CR
or the item size (no numeric conversion; see FILTER-NUMERIC).""",
    0x510A: """X_ACCEPT_1_KEY (extension): fill the item with spaces, wait for one key
(IO_GETKEY on FCB_KBD) and store it in the first byte.""",
    0x2A22: "X_END_DISPLAY_LINE: if a DISPLAY left the line open, print CR (debugger/trace only)",
    0x2AFB: """X_RESTORE_COLUMN: after debugger output, PLOT the cursor back to the
DISPLAY column (mod 40) on the current row.""",
    0x6244: """----------------------------------------------------------------------
 X_FILTER_NUMERIC (extension): FILTER-NUMERIC src TO dest [ON] ERROR
 imperative.  Parse the text of src as a number (spaces skipped, digits,
 the PH decimal-point character) into NUM_A and store it in dest; the
 ERROR branch is taken (dest unchanged) when the text is not a valid
 number or has more integer digits than dest.  [details inferred]
----------------------------------------------------------------------""",
    0x28F8: """----------------------------------------------------------------------
 X_PERFORM: PERFORM para [THRU|THROUGH para].  Push a frame (overflow
 at X_PERF_LIMIT: **PERFORM STACK ERROR, end), then continue at the
 paragraph's line (entry+1).  There is no PERFORM UNTIL / TIMES.
 The range ends when execution reaches the next paragraph marker
 after the last paragraph (X_PARAGRAPH).
----------------------------------------------------------------------""",
    0x584B: """----------------------------------------------------------------------
 X_WRITE: WRITE record [BEFORE|AFTER [ADVANCING] n [LINE|LINES]].
 Printer: X_ADVANCE sends n line feeds before (AFTER) or after
 (BEFORE) the record; without ADVANCING it advances 1 line first.
 Disk: the file must be open OUTPUT or I-O (else 93); IO_WRITE;
 relative files write at the record number (24 = out of range).
----------------------------------------------------------------------""",
    0x43DF: """----------------------------------------------------------------------
 X_IF: IF operand [IS] [NOT] NUMERIC | ALPHABETIC
                             | GREATER|LESS|EQUAL [THAN|TO] operand
 One condition only (no AND/OR, no < > = symbols).  Comparison:
   numeric ($B5 or numeric literal) on both sides: algebraic, via
     NUM_A/NUM_B (sign first, then 36 digits);
   index items: their 4 ASCII occurrence digits (cell +2);
   otherwise byte by byte over the SECOND operand's length, no
     space padding.
 X_COND = result (NOT inverts).  False: continue at the ELSE/period
 recorded in the slot.
----------------------------------------------------------------------""",
    0x4863: """X_ELSE: reached after the true branch -> X_SKIP_TO_SLOT (jump past the
ELSE part).  X_TAKE_IMPERATIVE / X_SKIP_TO_SLOT are also the two exits of
AT END, INVALID KEY, ON SIZE ERROR and FILTER-NUMERIC ON ERROR.""",
}

# The debugger (docs/PORTING.md milestone 4).  CORD enters it when
# DEBUG_MODE = 1 ($0EB0): X_DEBUG_START clears the breakpoints, runs X_INIT
# and shows the menu; DBG_PROMPT reads a choice and KEY_LOOKUP dispatches it
# through DBG_KEYWORDS.  BREAK1-3 and TRACE-ON/OFF-LINE are BCD line numbers
# ($FFFFFF = none), compared with LINE_NUM by X_CHECK_LINE.
LABELS.update({
    0x2122: 'X_DEBUG_START', 0x5B6C: 'DBG_MENU', 0x5B7C: 'DBG_PROMPT',
    0x5BBB: 'DBG_START_PROG', 0x5BC4: 'DBG_RESUME', 0x5C03: 'DBG_SINGLE_ON',
    0x5C1B: 'DBG_SINGLE_OFF', 0x5C30: 'DBG_EXIT', 0x5C3E: 'DBG_BREAK1',
    0x5C59: 'DBG_BREAK2', 0x5C6E: 'DBG_BREAK3', 0x5C83: 'DBG_OPTIONS',
    0x5D5C: 'DBG_TRACE_ON_LINE', 0x5D71: 'DBG_TRACE_OFF_LINE',
    0x5D86: 'DBG_TRACE_FAST', 0x5D99: 'DBG_TRACE_SLOW', 0x5DAC: 'DBG_TRACE_ON',
    0x5DBF: 'DBG_TRACE_OFF', 0x5DD2: 'DBG_RESET', 0x5DFB: 'DBG_ASK_LINE',
    0x6084: 'DBG_KEYWORDS',
    0x5EFE: 'MSG_DBG_MENU1', 0x5F47: 'MSG_DBG_MENU2', 0x5F92: 'MSG_DBG_MENU3',
    0x2532: 'X_TRACE_ACTIVE',       # 1 = print each statement (TRACE-ON)
    0x2537: 'X_BREAK_REQ',          # 1 = stop at the next statement (DEBUG-BREAK, breakpoint)
    0x2539: 'X_SINGLE_STEP',        # 1 = wait for a key after each statement
    0x253D: 'X_BREAK1_LINE', 0x2540: 'X_BREAK2_LINE', 0x2543: 'X_BREAK3_LINE',
    0x2546: 'X_TRACE_ON_LINE', 0x2549: 'X_TRACE_OFF_LINE',
    0x5EF9: 'DBG_NOT_STARTED',      # why the menu is shown: before START-PROG,
    0x5EFA: 'DBG_AT_BREAK',         #   at a breakpoint,
    0x5EFB: 'DBG_AT_STEP',          #   a key other than RETURN in single step,
    0x5EFC: 'DBG_AT_END',           #   after the end of the program
    0x5EFD: 'DBG_SLOW',             # 1 = TRACE-SLOW
})

# Milestone 5 (DOS/65 port only): screen positions, ERASE and the field
# editor of ACCEPT.  Each hook replaces code of the same size by a jump into
# the screen code of dos65/cobr.s (R_*, at $B200).
LABELS.update({
    0x23E1: 'X_UNFETCH_DONE',       # IP back over the token in VERB, then X_STMT_DONE
    0x5064: 'X_ACCEPT_FILL',        # (in X_ACCEPT_TARGET) fill the item in OPD with spaces
    0x50AF: 'X_ACCEPT_LINE',        # X_ACCEPT after the target: read a line into the item
    0x5104: 'X_ACCEPT_DONE',        # trace the value, X_STMT_DONE
    0x510D: 'X_ACCEPT_1_KEY_GET',   # X_ACCEPT_1_KEY after the target: wait for the key
    0x5142: 'X_DISPLAY_ITEM',       # VERB = an item: write it, then the next token
    0x5182: 'X_DISPLAY_END',        # VERB = the token after the statement
})
PORT_REPLACE = {
    0x50AC: (3, ['        jmp  R_ACCEPT']),                      # jsr X_ACCEPT_TARGET
    0x510A: (3, ['        jmp  R_ACCEPT_1_KEY']),                # jsr X_ACCEPT_TARGET
    0x513F: (3, ['        jmp  R_DISPLAY']),                     # jsr X_FETCH
    0x5178: (10, ['        jmp  R_DISPLAY_NEXT', '        .res 7, $EA']),   # another item?
}

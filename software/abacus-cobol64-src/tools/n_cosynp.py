# generated + hand-edited names for COSYNP
LABELS = {
    0x27C2: 'G_V10',
    0x2818: 'G_V11',
    0x2887: 'G_NEXT',
    0x288A: 'G_ELSE',
    0x2906: 'G_IF',
    0x2B86: 'G_ACCEPT_1_KEY',
    0x2B89: 'G_V25',
    0x2B8C: 'G_ACCEPT',
    0x2BD6: 'G_STOP',
    0x2BE4: 'G_DISPLAY',
    0x2C3B: 'G_MOVE',
    0x2D8B: 'G_ADD',
    0x2E26: 'G_SUBTRACT',
    0x2EA4: 'G_MULTIPLY',
    0x2EDC: 'G_DIVIDE',
    0x2FAE: 'G_PERFORM',
    0x3017: 'G_GO',
    0x3258: 'G_SET',
    0x3309: 'G_OPEN',
    0x336D: 'G_CLOSE',
    0x338F: 'G_READ',
    0x3436: 'G_WRITE',
    0x350E: 'G_FILTER_NUMERIC',
    0x36E1: 'G_DEBUG_STMT',
    0x36E7: 'G_VERB_TABLE',
    0x3727: 'G_BAD_VERB',
}
BLOCK = {
    0x36E7: """Verb dispatch table: one handler per statement code $10-$2F""",
    0x20D8: """======================================================================
 COSYNP - compiler pass 2: PROCEDURE DIVISION (overlay, at $20D8)
 Checks each statement, dispatching on its verb token ($10-$2F, from the
 reserved-word table) through G_VERB_TABLE.  There is no separate object
 code: CORD runs the tokenised source, and COSYNP fills in the operand
 slots the editor reserved (IF/ELSE/ON ERROR/AT END/INVALID KEY: the line
 and address where the branch continues) and sets PH_PROC_START.
 When finished it calls COMPILE_NEXT in the resident module.
======================================================================""",
}

# High byte the disassembler paired with an unrelated label that has the
# same low byte; it must follow LINE_NUM when the resident part moves (DOS/65).
IMMSYM = {0x3B55: '>LINE_NUM',
          # "**MEMORY SIZE EXCEEDED": a pointer past the message's prefix, which
          # the disassembler leaves as plain numbers
          0x39A7: '<(MSG_MEM_EXCEEDED+2)', 0x39AB: '>(MSG_MEM_EXCEEDED+2)'}

# Two pointers kept as data in the listing printer (L3B96): OUTBUF+11 and OUTBUF+6 (where the
# de-tokenised text goes).  As .word they follow OUTBUF when the resident
# part moves (DOS/65); as plain bytes they wrote into COBC itself.
WORDS = [(0x3B92, 0x3B96)]

# Statement-checking machinery (milestone 5 named what the hooks use).
LABELS.update({
    0x35A5: 'P_NEXT_TOKEN',      # VERB/OPND = the 3 bytes at IP; IP past them ($0A ref:
                                 # 3, else 1); skips $Dn layout bytes and goes on to the
                                 # next line record at a line end
    0x23DF: 'PARSE_OPERAND',     # the operand at VERB: OPND_TYPE = its entry type,
                                 # OPND_ERROR = 1 if a message was printed; reads a
                                 # subscript of an OCCURS item, nothing else ahead
    0x238F: 'IS_INTEGER_OPND',   # RESULT = 1: numeric display, no decimals
    0x22A3: 'PRINT_INVALID',     # print **INVALID ENTRY under the line
    0x229D: 'SKIP_STATEMENT',    # after an error: skip to the next verb or period
    0x28EA: 'CHECK_NOT_NESTED',  # an imperative statement inside another is an error
    0x22AF: 'TAKE_SLOT',         # remember IP as the slot to fill, skip its 4 bytes
    0x36DE: 'NEXT_STATEMENT',    # dispatch VERB (the token after the statement)
    0x2B8F: 'G_ACCEPT_OPND',
    0x2BE7: 'G_DISPLAY_ITEM',
    0x2168: 'OPND_ERROR',
    0x3743: 'OPND_TYPE',
})

# Milestone 5 (DOS/65 port only): screen positions, ERASE and the ACCEPT
# options.  Each hook replaces code of the same size by a jump into what
# dos65/cobc.s appends to the overlay (P_* routines there).
PORT_REPLACE = {
    0x2B8C: (3, ['        jmp  ACCEPT_HEAD']),                   # jsr P_NEXT_TOKEN
    0x2BCF: (4, ['        jmp  ACCEPT_TAIL', '        nop']),    # -> G_DEBUG_STMT
    0x2BE4: (3, ['        jmp  DISPLAY_HEAD']),                  # jsr P_NEXT_TOKEN
    0x2C2E: (10, ['        jmp  DISPLAY_NEXT', '        .res 7, $EA']),   # another item?
    # the 4-byte slot of ESCAPE is skipped as ERROR's is: by SKIP_STATEMENT
    # and by the listing of a line (DT_*: as in COEDIT)
    0x2352: (4, ['        jmp  SKIP_ESCAPE_SLOT', '        nop']),  # not INVALID: ESCAPE?
    0x405C: (4, ['        jmp  DT_ESCAPE_SLOT', '        nop']),    # the same
    # ACCEPT of an item with decimals: allowed with a position or an option
    0x2BC6: (3, ['        jsr  ACCEPT_DECIMALS']),               # jsr IS_DECIMAL_OPND
}
LABELS.update({0x2356: 'IS_DECIMAL_OPND',   # RESULT = 1: numeric with decimals
               0x231C: 'SKIP_SLOT', 0x230C: 'SKIP_NEXT_TOKEN',
               0x4060: 'DT_SKIP_SLOT', 0x406E: 'DT_SKIP_ONE'})

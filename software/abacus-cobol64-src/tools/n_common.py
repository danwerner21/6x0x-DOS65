# names shared by every module
ZP = {
    0x01: 'CPU_PORT',
    0x28: 'RESULT', 0x29: 'TMP29', 0x2A: 'TMP2A',
    0x62: 'W62', 0x63: 'W63', 0x64: 'W64',
    # CORD interpreter registers: IP = next byte of tokenised code,
    # a fetch copies 3 bytes from (IP) to VERB/OPND (token + 2 possible operand bytes)
    0x65: 'IP', 0x66: 'IPH',
    0x67: 'VERB',
    0x68: 'OPND', 0x69: 'OPNDH',
    0xFB: 'PTR1', 0xFC: 'PTR1H', 0xFD: 'PTR2', 0xFE: 'PTR2H',
}
EQU = {
    # program header at $6500 (saved with the program in C1<name>)
    # see docs/PROGRAM_FORMAT.md
    0x6500: 'PH',            # PH+0 decimal-point char  '.' (',' if DECIMAL-POINT IS COMMA)
                             # PH+1 currency sign       '$' (CURRENCY SIGN IS x)
                             # PH+2 thousands separator ',' ('.' if DECIMAL-POINT IS COMMA)
    0x6503: 'PH_STATUS',     # 0 = source only, 1 = compiled with errors, 2 = compiled OK
    0x6504: 'PH_CODE_END',   # end of source + file FCBs = start of WORKING-STORAGE
    0x6506: 'PH_TAB_START',  # lowest symbol-table entry (table grows down to here from $CFFF)
    0x6508: 'PH_TAB_PTR',    # lowest byte used by the table incl. OCCURS descriptors (C2 start)
    0x650A: 'PH_PROC_START', # first line after PROCEDURE DIVISION (set by COSYNP, CORD starts here)
    0x650C: 'PH_SRC_END',    # end of the tokenised source (the final $03 record byte)
    0x650E: 'PH_STATE',      # 0 none, 1 saved, 2 renamed, 3 new/modified
    0x650F: 'PH_ERRORS',     # set to 1 by the compiler on any error / memory overflow
    0x6510: 'PH_ALLOC',      # data allocation pointer: after compile = end of WORKING-STORAGE
    0x6512: 'PH_DATA_DIV',   # line record of DATA DIVISION (CORD initialises VALUEs from here)
    0x6514: 'PH_FIRST_REC',  # list-head record: 04 000000 <link to first source line>
    0x0302: 'IMAIN',
}
EXTRANGE = [(0x6500, 0x6520)]

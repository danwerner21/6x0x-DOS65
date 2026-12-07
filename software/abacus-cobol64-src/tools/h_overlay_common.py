# hints shared by all overlays (they load at $20D8 and call into the resident module)
KEYTAB_FN = [0x17E9]
CRSTR_FN = [0x1B0B, 0x0B8D]
VECTORS = [0x1340, 0x18EF, 0x1699]
INCLUDE = ('cobol64.inc', 'resident_syms.py')
EXTRANGE = [(0x0803, 0x20D8)]
# Fixed addresses inside RESERVED_WORDS ($1B8D-$1F59) used by the overlays.
# Each entry is {len, token, text}; RW_x is the address of the TOKEN byte of
# word x (generated from orig/COBOL_64.prg).  The overlays compare tokens
# against these bytes instead of using immediates, so a port must keep the
# table byte-identical or move these addresses with it.
EQU = {
    0x1B8E: 'RW_ACCEPT',           # token $12
    0x1B96: 'RW_ACCEPT_1_KEY',     # token $26
    0x1BA4: 'RW_ACCESS',           # token $6C
    0x1BAC: 'RW_ADD',              # token $13
    0x1BB1: 'RW_ADVANCING',        # token $55
    0x1BBC: 'RW_AFTER',            # token $56
    0x1BC3: 'RW_ALPHABETIC',       # token $4B
    0x1BCF: 'RW_ARE',              # token $76
    0x1BD4: 'RW_ASSIGN',           # token $69
    0x1BDC: 'RW_AT',               # token $57
    0x1BE0: 'RW_AUTHOR',           # token $F0
    0x1BE8: 'RW_BEFORE',           # token $58
    0x1BF0: 'RW_BY',               # token $53
    0x1BF4: 'RW_CLOSE',            # token $15
    0x1BFB: 'RW_COMMA',            # token $67
    0x1C02: 'RW_CONFIGURATION',    # token $F8
    0x1C11: 'RW_CURRENCY',         # token $64
    0x1C1B: 'RW_DATA',             # token $FE
    0x1C21: 'RW_DATE_WRITTEN',     # token $F5
    0x1C2F: 'RW_DEBUG_BREAK_2C',   # token $2C
    0x1C3C: 'RW_DEBUG_TRACE_OFF_2E', # token $2E
    0x1C4D: 'RW_DEBUG_TRACE_ON_2F', # token $2F
    0x1C5D: 'RW_DECIMAL_POINT',    # token $66
    0x1C6C: 'RW_DEPENDING',        # token $52
    0x1C77: 'RW_DISPLAY',          # token $16
    0x1C80: 'RW_DIVIDE',           # token $17
    0x1C88: 'RW_DIVISION',         # token $62
    0x1C92: 'RW_ELSE',             # token $18
    0x1C98: 'RW_END',              # token $59
    0x1C9D: 'RW_ENVIRONMENT',      # token $F7
    0x1CAA: 'RW_EQUAL',            # token $48
    0x1CB1: 'RW_ERROR',            # token $50
    0x1CB8: 'RW_EXIT',             # token $19
    0x1CBE: 'RW_FD',               # token $E2
    0x1CC2: 'RW_FILE_70',          # token $70
    0x1CC8: 'RW_FILE_FD',          # token $FD
    0x1CCE: 'RW_FILE_CONTROL',     # token $FC
    0x1CDC: 'RW_FILLER',           # token $79
    0x1CE4: 'RW_FILTER_NUMERIC',   # token $14
    0x1CF4: 'RW_FROM',             # token $4D
    0x1CFA: 'RW_GO',               # token $1A
    0x1CFE: 'RW_DEBUG_BREAK_2C',   # token $2C
    0x1D0B: 'RW_DEBUG_TRACE_OFF_2E', # token $2E
    0x1D1C: 'RW_DEBUG_TRACE_ON_2F', # token $2F
    0x1D2C: 'RW_GIVING',           # token $4C
    0x1D34: 'RW_GREATER',          # token $47
    0x1D3D: 'RW_IDENTIFICATION',   # token $F1
    0x1D4D: 'RW_IF',               # token $1B
    0x1D51: 'RW_INDEX',            # token $7E
    0x1D58: 'RW_INDEXED',          # token $7C
    0x1D61: 'RW_INPUT',            # token $5A
    0x1D68: 'RW_INPUT_OUTPUT',     # token $FB
    0x1D76: 'RW_INSTALLATION',     # token $F4
    0x1D84: 'RW_INTO',             # token $54
    0x1D8A: 'RW_INVALID',          # token $5B
    0x1D93: 'RW_IS',               # token $44
    0x1D97: 'RW_I_O',              # token $5C
    0x1D9C: 'RW_KEY',              # token $2A
    0x1DA1: 'RW_LABEL',            # token $74
    0x1DA8: 'RW_LESS',             # token $49
    0x1DAE: 'RW_LINE',             # token $5E
    0x1DB4: 'RW_LINES',            # token $5F
    0x1DBB: 'RW_MODE',             # token $6D
    0x1DC1: 'RW_MOVE',             # token $1D
    0x1DC7: 'RW_MULTIPLY',         # token $1E
    0x1DD1: 'RW_NEXT',             # token $1C
    0x1DD7: 'RW_NOT',              # token $43
    0x1DDC: 'RW_NUMERIC',          # token $45
    0x1DE5: 'RW_OBJECT_COMPUTER',  # token $F9
    0x1DF6: 'RW_OCCURS',           # token $7A
    0x1DFE: 'RW_OF',               # token $73
    0x1E02: 'RW_OMITTED',          # token $78
    0x1E0B: 'RW_ON',               # token $4E
    0x1E0F: 'RW_OPEN',             # token $1F
    0x1E15: 'RW_ORGANIZATION',     # token $6A
    0x1E23: 'RW_OUTPUT',           # token $60
    0x1E2B: 'RW_PERFORM',          # token $20
    0x1E34: 'RW_PIC',              # token $42
    0x1E39: 'RW_PICTURE',          # token $42
    0x1E42: 'RW_PROCEDURE',        # token $E1
    0x1E4D: 'RW_PROGRAM_ID',       # token $F3
    0x1E59: 'RW_RANDOM',           # token $6F
    0x1E61: 'RW_READ',             # token $21
    0x1E67: 'RW_RECORD',           # token $61
    0x1E6F: 'RW_RECORDS',          # token $75
    0x1E78: 'RW_RELATIVE',         # token $6E
    0x1E82: 'RW_ROUNDED',          # token $51
    0x1E8B: 'RW_RUN',              # token $7F
    0x1E90: 'RW_SECTION',          # token $63
    0x1E99: 'RW_SECURITY',         # token $F6
    0x1EA3: 'RW_SELECT',           # token $68
    0x1EAB: 'RW_SENTENCE',         # token $4A
    0x1EB5: 'RW_SEQUENTIAL',       # token $6B
    0x1EC1: 'RW_SET',              # token $27
    0x1EC6: 'RW_SIGN',             # token $65
    0x1ECC: 'RW_SIZE',             # token $4F
    0x1ED2: 'RW_SOURCE_COMPUTER',  # token $F2
    0x1EE3: 'RW_SPECIAL_NAMES',    # token $FA
    0x1EF2: 'RW_STANDARD',         # token $77
    0x1EFC: 'RW_STATUS',           # token $71
    0x1F04: 'RW_STOP',             # token $22
    0x1F0A: 'RW_SUBTRACT',         # token $23
    0x1F14: 'RW_THAN',             # token $46
    0x1F1A: 'RW_THROUGH',          # token $80
    0x1F23: 'RW_THRU',             # token $40
    0x1F29: 'RW_TIMES',            # token $7B
    0x1F30: 'RW_TO',               # token $41
    0x1F34: 'RW_USAGE',            # token $7D
    0x1F3B: 'RW_VALUE',            # token $72
    0x1F42: 'RW_WORKING_STORAGE',  # token $E0
    0x1F53: 'RW_WRITE',            # token $24
    0x1D94: 'RW_IS_TEXT',            # the text "IS"
    0x1F59: 'RW_TABLE_END',          # $FF terminator
}

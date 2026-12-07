# overlay entry points as seen from the resident module
EQU = {
    0x20D8: 'OVL_ENTRY',        # COSYN / COSYNP / CORD start here
    0x20DF: 'ED_CRUNCH',        # COEDIT entries
    0x2171: 'ED_IMPORT',
    0x226C: 'ED_ENTRY',
    0x228A: 'ED_RESUME',
    0x3CA1: 'ED_SWAP_PROMPT',
}

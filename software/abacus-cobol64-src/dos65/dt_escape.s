; dt_escape.s - included by cobc.s in each compiler overlay (COEDIT, COSYN,
; COSYNP), which each have their own copy of the routine that lists a
; tokenised line: DT_ESCAPE_SLOT makes it skip the 4-byte slot after
; ESCAPE as it does after ERROR (hook in its DT_SKIP_TOKEN, n_coedit.py,
; n_cosyn.py, n_cosynp.py).  Without it the slot (once filled, an address)
; was listed as words: "ON ESCAPE OPEN DECIMAL-POINT ..." for "ON ESCAPE
; GO TO ...".
DT_ESCAPE_SLOT:
        lda  RW_ESCAPE
        cmp  RESULT
        bne  @no
        jmp  DT_SKIP_SLOT
@no:    jmp  DT_SKIP_ONE

; ----------------------------------------------------------------------
; pemcon.s - console output through PEM, shared by cobr.s and cobc.s.
; The including file supplies CON_COL, CO_X and CO_Y (one byte each).
; ----------------------------------------------------------------------

; CON_RAW: A to the console through PEM.  Keeps X and Y.  A file that
; sets WITH_LISTING (cobc.s) can send it elsewhere: bit 7 of its
; CON_SINK also to LST_PUT, bit 6 not to the console.
CON_RAW:
.ifdef WITH_LISTING
        bit  CON_SINK
        bpl  @con
        jsr  LST_PUT                    ; keeps A, X and Y
        bit  CON_SINK
        bvc  @con
        rts
@con:
.endif
        stx  CO_X
        sty  CO_Y
        ldx  #P_CONOUT
        jsr  PEM
        ldx  CO_X
        ldy  CO_Y
        rts

CRLF:
        lda  #CR
        jsr  CON_RAW
        lda  #LF
        jsr  CON_RAW
        lda  #0
        sta  CON_COL
        rts

FRESH_LINE:
        lda  CON_COL
        bne  CRLF
        rts

; SCR_OUT: one byte of C64 screen output.  CR (13) is a new line, CLR
; (147) starts a fresh line, other PETSCII control codes (RVS ON 18 /
; OFF 146, colours, cursor keys) are dropped.  Keeps X and Y.
SCR_OUT:
        cmp  #CR
        beq  CRLF
        cmp  #147
        beq  FRESH_LINE
        cmp  #$20
        bcc  @drop
        cmp  #$7F
        bcs  @drop
        inc  CON_COL
        jmp  CON_RAW
@drop:  rts

; CON_STR: print the zero-terminated string at A/Y with SCR_OUT.
CON_STR:
        sta  PTR2
        sty  PTR2H
        ldy  #0
@l:     lda  (PTR2),y
        beq  @x
        jsr  SCR_OUT
        iny
        bne  @l
@x:     rts

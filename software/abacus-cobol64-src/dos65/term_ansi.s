; ----------------------------------------------------------------------
; term_ansi.s - the terminal for screen.s: ANSI / VT100 (a serial
; terminal, or the ESP console).  Included by cobr.s in segment HIGH.
; Another terminal needs a file with the same four routines (term_video.s).
;
; T_GOTO:  cursor to row R_ROW, column R_COL (1-based; 0 counts as 1).
; T_ERASE: clear from the cursor to the end of the screen.
; T_LEFT:  cursor X places left (X may be 0), without erasing.
; T_BELL:  a beep.
; Its variables T_DIV and T_DIG are in cobr.s.
; All keep CON_COL (the column the next character goes to, 0-based) right.
; ----------------------------------------------------------------------

T_GOTO:
        jsr  T_CSI
        lda  R_ROW
        jsr  T_NUM
        lda  #';'
        jsr  CON_RAW
        lda  R_COL
        jsr  T_NUM
        lda  #'H'
        jsr  CON_RAW
        ldx  R_COL
        beq  @c
        dex
@c:     stx  CON_COL
        rts

T_ERASE:
        jsr  T_CSI
        lda  #'J'
        jmp  CON_RAW

T_LEFT: txa
        beq  @x
@b:     lda  #BS
        jsr  CON_RAW
        dec  CON_COL
        dex
        bne  @b
@x:     rts

T_BELL: lda  #BEL
        jmp  CON_RAW

T_CSI:  lda  #ESC
        jsr  CON_RAW
        lda  #'['
        jmp  CON_RAW

; T_NUM: A (0 = 1) in decimal, without leading zeros.
T_NUM:
        cmp  #0
        bne  @n
        lda  #1
@n:     ldx  #0                         ; X = 1 once a digit has been written
        stx  T_DIG
        ldy  #100
        jsr  @digit
        ldy  #10
        jsr  @digit
        ora  #'0'
        jmp  CON_RAW
@digit: sty  T_DIV                      ; A / Y: write the quotient, A = rest
        ldy  #0
@sub:   cmp  T_DIV
        bcc  @put
        sbc  T_DIV
        iny
        bne  @sub
@put:   pha
        tya
        ora  T_DIG
        beq  @skip                      ; a leading zero
        sty  T_DIG                      ; (non-zero from here on)
        inc  T_DIG
        tya
        ora  #'0'
        jsr  CON_RAW
@skip:  pla
        rts

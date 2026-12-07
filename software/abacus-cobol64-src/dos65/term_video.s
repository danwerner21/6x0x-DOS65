; ----------------------------------------------------------------------
; term_video.s - the terminal for screen.s: the PC6502's memory-mapped
; video card, through its BIOS driver (6x0x-DOS65 6502PC_firmware,
; bios_video.asm).  Included by cobr.s in segment HIGH instead of
; term_ansi.s when assembled with -D VIDEO (COBRV.COM).
;
; T_GOTO:  cursor to row R_ROW, column R_COL (1-based; 0 counts as 1;
;          past the screen counts as its last row or column).
; T_ERASE: clear from the cursor to the end of the screen.
; T_LEFT:  cursor X places left (X may be 0), without erasing.
; T_BELL:  nothing: the card has no bell (RTC_BEEP is empty).
; All keep CON_COL (the column the next character goes to, 0-based) right.
;
; The driver is reached with a far call: function number in FARFUNCT, JSR
; DO_FARCALL; X and Y are passed through.  The console (PEM) writes to the
; card with WRVID, which does not know escape sequences: CR, LF and BS
; (which erases) are its only control codes, and any other byte is a
; character.  Hence this file:
;   * the cursor is a colour cell.  WRVID takes it off before it writes
;     (restoring the colour saved under it) and paints it after; SETXY
;     only sets the position.  So the cursor is taken off (UNPAINT) before
;     it is moved and painted (PAINT, which saves the colour under it) at
;     the new place.
;   * WRVID scrolls when it writes the last cell of the screen, so T_ERASE
;     clears up to the last cell but one; from the top left corner it
;     clears the whole screen with CLEARSCREEN.
; The cursor position is in DOS/65's page 6 (dosdefn.asm), 0-based.
; ----------------------------------------------------------------------

DO_FARCALL      = $FFF0
FARFUNCT        = $32
V_CURX          = $0647
V_CURY          = $0648
V_MODE          = $064C                 ; 0: 40 columns, 1: 80
V_ROWS          = 24
F_WRVID         = 19
F_SETXY         = 37
F_CLEAR         = 38
F_PAINT         = 58                    ; FPAINTCURSOR
F_UNPAINT       = 59

T_GOTO:
        jsr  T_HIDE
        jsr  T_WIDTH
        sta  T_DIV
        ldx  R_COL
        beq  @c
        dex
@c:     cpx  T_DIV
        bcc  @c2
        ldx  T_DIV
        dex
@c2:    stx  CON_COL
        ldy  R_ROW
        beq  @r
        dey
@r:     cpy  #V_ROWS
        bcc  T_SETXY
        ldy  #V_ROWS-1
T_SETXY:                                ; cursor to column X, row Y, painted
        lda  #F_SETXY
        jsr  T_CALL
T_SHOW: lda  #F_PAINT
        bne  T_CALL
T_HIDE: lda  #F_UNPAINT
T_CALL: sta  FARFUNCT
        jmp  DO_FARCALL

T_ERASE:
        lda  V_CURX
        ora  V_CURY
        bne  @part
        lda  #F_CLEAR                   ; the BIOS's clear screen (cursor home)
        bne  T_CALL
@part:  lda  V_CURX                     ; where it is now
        sta  R_COL
        ldy  V_CURY
        sty  R_ROW
        jsr  T_WIDTH                    ; spaces up to the last cell but one
        sta  T_DIV
        dec  T_DIV
@sp:    lda  V_CURY
        cmp  #V_ROWS-1
        bne  @w
        lda  V_CURX
        cmp  T_DIV
        beq  @back
@w:     lda  #F_WRVID
        sta  FARFUNCT
        lda  #' '
        jsr  DO_FARCALL
        jmp  @sp
@back:  jsr  T_HIDE                     ; and back where it was
        ldx  R_COL
        ldy  R_ROW
        jmp  T_SETXY

T_LEFT: txa                             ; (stops at column 0, as BS does on
        beq  T_BELL                     ; a terminal)
        stx  T_DIG
        jsr  T_HIDE
        lda  CON_COL
        sec
        sbc  T_DIG
        sta  CON_COL
        lda  V_CURX
        sec
        sbc  T_DIG
        bcs  @x
        lda  #0
@x:     sta  V_CURX
        jmp  T_SHOW

; T_WIDTH: A = the screen's width.  Keeps Y.
T_WIDTH:
        lda  #40
        ldx  V_MODE
        beq  @w
        asl  a
@w:
T_BELL: rts

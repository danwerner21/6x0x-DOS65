; ----------------------------------------------------------------------
; screen.s - screen handling for COBR (milestone 5), included by cobr.s.
;
;   DISPLAY [(row, col)] item|ERASE [(row, col)] item|ERASE ...
;   ACCEPT [(row, col)] item [WITH] [PROMPT] [UPDATE] [AUTO-SKIP]
;          [[ON] ESCAPE imperative-statement]
;   ACCEPT-1-KEY [(row, col)] item
;
; COBC.COM checked the syntax (cobc.s, COSYNP); CORD's DISPLAY, ACCEPT and
; ACCEPT-1-KEY jump here through hooks (tools/n_cord.py PORT_REPLACE).  The
; code runs at $B200-$B7FF, between the tables (TABLE_TOP $B1FF) and
; DOS/65: segment HIGH, copied there by R_INIT at start-up.  The terminal
; itself is driven by T_GOTO, T_ERASE, T_LEFT and T_BELL (term_ansi.s for
; an ANSI terminal, term_video.s for the PC6502's video card).
;
; A row or column is a number or a numeric item, + or - a number; 0 or
; less counts as 1, more than 255 as 255.  The cursor goes there before
; the item.  ERASE clears from the cursor to the end of the screen.
;
; ACCEPT without a position or options is the C64's: a line read with
; INPUT_LINE.  With any of them, the item is edited in a field of its size
; (at most 80) at the cursor:
;   * typed characters fill the field from the left (in upper case, as
;     every ACCEPT); a full field takes no more (BEL);
;   * BS or DEL deletes the last character; RETURN ends the field;
;   * ESC ends it too: with ON ESCAPE the imperative statement runs,
;     without it ESC is the same as RETURN;
;   * PROMPT shows the empty places of the field as '_' while typing;
;   * UPDATE starts with the item's value instead of spaces, so RETURN
;     alone keeps it;
;   * AUTO-SKIP ends the field when it is full.
; An alphanumeric item (or group) is edited in place and gets the field as
; shown.  A numeric item (PIC 9..., or numeric edited) is edited as text in
; INBUF, in a field as wide as the item shows (digits, plus a decimal point
; and a sign place where the picture has them).  UPDATE starts from its
; value as text.  RETURN converts the text (R_CONVERT): spaces and
; $ * + , / are dropped, a '-' makes it negative, and CORD's FILTER-NUMERIC
; parser (X_PARSE_NUMBER) stores the number, aligned on the decimal point;
; the field then shows the value stored.  Text that is not a number, has
; too many integer digits, or is negative for an unsigned item beeps and
; stays in the field.  ESC converts too; with text that is not a number it
; leaves the item as it was.
; ----------------------------------------------------------------------

ZIP             = $65                   ; CORD's IP, VERB, OPND (cord.s)
ZIPH            = $66
ZVERB           = $67
ZOPND           = $68
ZOPNDH          = $69
ESC             = $1B
BS              = $08
DEL             = $7F
BEL             = $07

F_PROMPT        = $01                   ; R_FLAGS
F_UPDATE        = $02
F_AUTO          = $04
F_ESC           = $08

; ----------------------------------------------------------------------
; R_INIT: copy the HIGH segment from where the .COM file put it to $B200.
; Runs from the INIT segment, which the program's image overwrites later.
; ----------------------------------------------------------------------
        .segment "INIT"
        .reloc                          ; placed by the linker (cobr.s is .org)
R_INIT:
        lda  #<__HIGH_LOAD__
        sta  PTR1
        lda  #>__HIGH_LOAD__
        sta  PTR1H
        lda  #<__HIGH_RUN__
        sta  PTR2
        lda  #>__HIGH_RUN__
        sta  PTR2H
        ldx  #>(__HIGH_SIZE__ + 255)    ; whole pages (a little more is harmless)
        ldy  #0
@c:     lda  (PTR1),y
        sta  (PTR2),y
        iny
        bne  @c
        inc  PTR1H
        inc  PTR2H
        dex
        bne  @c
        rts

        .segment "HIGH"
        .reloc
; ----------------------------------------------------------------------
; DISPLAY (hooks at CORD's X_DISPLAY and its loop over the items)
; ----------------------------------------------------------------------
R_DISPLAY:
        jsr  C_X_FETCH
R_DISPLAY_ITEM:                         ; VERB = the first token of an item
        lda  ZVERB
        cmp  #'('
        bne  @erase
        jsr  R_POSITION
        jsr  T_GOTO
@erase: ldx  #<R_W_ERASE
        ldy  #>R_W_ERASE
        jsr  R_IS_WORD
        bne  @item
        jsr  R_SKIP_REF
        jsr  T_ERASE
        jsr  C_X_FETCH
        jmp  R_DISPLAY_NEXT
@item:  jmp  C_X_DISPLAY_ITEM           ; CORD writes it and fetches the next token

R_DISPLAY_NEXT:                         ; VERB = the token after an item
        lda  ZVERB
        cmp  #'('
        beq  R_DISPLAY_ITEM
        cmp  #$0A
        beq  R_DISPLAY_ITEM
        jmp  C_X_DISPLAY_END

; ----------------------------------------------------------------------
; ACCEPT-1-KEY [(pos)] item
; ----------------------------------------------------------------------
R_ACCEPT_1_KEY:
        jsr  C_X_FETCH
        lda  ZVERB
        cmp  #'('
        bne  @opnd
        jsr  R_POSITION
        jsr  T_GOTO
@opnd:  jsr  C_X_OPERAND
        jsr  C_X_ACCEPT_FILL
        jmp  C_X_ACCEPT_1_KEY_GET

; ----------------------------------------------------------------------
; ACCEPT [(pos)] item [options] [[ON] ESCAPE imperative]
; ----------------------------------------------------------------------
R_ACCEPT:
        lda  #0
        sta  R_FLAGS
        sta  R_POSD
        jsr  C_X_FETCH
        lda  ZVERB
        cmp  #'('
        bne  @opnd
        jsr  R_POSITION
        inc  R_POSD
@opnd:  jsr  C_X_OPERAND                ; OPD = the item; IP past it
@opt:   jsr  R_PEEK                     ; the options: look at the next token
        cmp  #$0A
        bne  @on
        ldx  #0                         ; R_OPT_WORDS: address, flag
@try:   stx  R_X
        lda  R_OPT_WORDS+1,x
        tay
        lda  R_OPT_WORDS,x
        tax
        jsr  R_IS_WORD
        php
        ldx  R_X
        plp
        beq  @flag
        inx
        inx
        inx
        cpx  #R_OPT_END-R_OPT_WORDS
        bne  @try
        beq  @go                        ; another name: the next statement's
@flag:  lda  R_OPT_WORDS+2,x
        ora  R_FLAGS
        sta  R_FLAGS
        jsr  C_X_FETCH                  ; take it
        jsr  R_SKIP_REF
        jmp  @opt
@on:    cmp  RW_ON
        bne  @esc
        jsr  C_X_FETCH
        jmp  @opt
@esc:   cmp  RW_ESCAPE
        bne  @go
        jsr  C_X_FETCH
        lda  #F_ESC                     ; VERB = the token, IP at its slot, OPND
        ora  R_FLAGS                    ; = the slot's first bytes, as for
        sta  R_FLAGS                    ; FILTER-NUMERIC's ON ERROR.  Nothing
                                        ; below changes them.
@go:    lda  R_FLAGS
        ora  R_POSD
        bne  @field
        jsr  C_X_ACCEPT_FILL            ; the C64's ACCEPT
        jmp  C_X_ACCEPT_LINE
@field: lda  R_POSD
        beq  @edit
        jsr  T_GOTO
@edit:  jsr  R_FIELD                    ; (R_KEY = the key that ended it)
        jsr  C_X_TRACE_VALUE
        lda  R_FLAGS
        and  #F_ESC
        beq  @done
        lda  R_KEY
        cmp  #ESC
        beq  @take
        jmp  C_X_SKIP_TO_SLOT           ; RETURN: past the imperative statement
@take:  jmp  C_X_TAKE_IMPERATIVE        ; ESC: run it
@done:  jmp  C_X_STMT_DONE

R_OPT_WORDS:
        .word R_W_WITH
        .byte 0
        .word R_W_PROMPT
        .byte F_PROMPT
        .word R_W_UPDATE
        .byte F_UPDATE
        .word R_W_AUTO_SKIP
        .byte F_AUTO
R_OPT_END:

; ----------------------------------------------------------------------
; R_FIELD: edit the item in OPD (address, size) at the cursor.
; -> A = the key that ended it: CR or ESC.
; ----------------------------------------------------------------------
R_FIELD:
        lda  C_OPD_PIC                  ; numeric ($B5) or numeric edited ($C5)?
        cmp  #$B5
        beq  @num
        cmp  #$C5
        beq  @num
        lda  #0
        sta  R_NUM
        lda  R_FLAGS
        and  #F_UPDATE
        bne  @upd
        jsr  C_X_ACCEPT_FILL            ; not UPDATE: start with spaces
@upd:   lda  C_OPD+1                    ; the item's address and size
        sta  PTR2
        lda  C_OPD+2
        sta  PTR2H
        lda  C_OPD+4
        bne  @wide
        lda  C_OPD+3
        cmp  #81
        bcc  @w
@wide:  lda  #80
@w:     sta  R_W
        bne  @show
@num:   sta  R_NUM
        jsr  R_RENDER                   ; R_W, and the value as text in INBUF
        lda  R_FLAGS
        and  #F_UPDATE
        bne  @show
        ldy  R_W                        ; not UPDATE: spaces
        lda  #' '
@sp:    dey
        sta  INBUF,y
        bne  @sp
@show:  ldy  #0                         ; show the field, cursor back to its start
@s:     cpy  R_W
        beq  @s2
        jsr  R_SHOW
        iny
        bne  @s
@s2:    ldx  R_W
        jsr  T_LEFT
        lda  #0
        sta  R_POS
@key:   jsr  R_GETKEY
        cmp  #CR
        beq  @end
        cmp  #ESC
        beq  @end
        cmp  #BS
        beq  @bs
        cmp  #DEL
        beq  @bs
        cmp  #' '
        bcc  @key
        cmp  #DEL
        bcs  @key
        ldy  R_POS                      ; a character
        cpy  R_W
        bcs  @full
        sta  (PTR2),y
        jsr  R_OUT
        inc  R_POS
        lda  R_FLAGS
        and  #F_AUTO
        beq  @key
        lda  R_POS
        cmp  R_W
        bne  @key
        lda  #CR                        ; AUTO-SKIP: full is RETURN
        bne  @end
@full:  jsr  T_BELL
        jmp  @key
@bs:    ldy  R_POS
        beq  @key
        dey
        sty  R_POS
        lda  #' '
        sta  (PTR2),y
        ldx  #1
        jsr  T_LEFT
        jsr  R_SHOW
        ldx  #1
        jsr  T_LEFT
        jmp  @key
@end:   sta  R_KEY
        lda  R_NUM
        beq  @drawn
        jsr  R_CONVERT                  ; numeric: the text to the item
        bcc  @conv
        lda  R_KEY
        cmp  #ESC
        beq  @conv                      ; ESC: the item as it was
        jsr  T_BELL                     ; not a number: stay in the field
        jmp  @key
@conv:  jsr  R_RENDER                   ; show the value stored
@drawn: ldx  R_POS                      ; show the field as the item has it
        jsr  T_LEFT                     ; (no prompt marks), cursor after it
        lda  R_FLAGS
        and  #<~F_PROMPT
        sta  R_FLAGS
        ldy  #0
@e:     cpy  R_W
        beq  @x
        jsr  R_SHOW
        iny
        bne  @e
@x:     lda  R_KEY
        rts

; ----------------------------------------------------------------------
; R_RENDER: a numeric item's value as text in INBUF, R_W characters (its
; width), and PTR2 = INBUF.  Numeric edited ($C5): its characters.
; Numeric ($B5): a sign place if signed ('-' or space), the digits, and the
; decimal point (PH) before the decimals.
; ----------------------------------------------------------------------
R_RENDER:
        lda  C_OPD+1
        sta  PTR1
        lda  C_OPD+2
        sta  PTR1H
        ldx  #0                         ; X: the next character of INBUF
        ldy  #0                         ; Y: the next byte of the item
        lda  R_NUM
        cmp  #$B5
        beq  @b5
@c5:    cpy  C_OPD+3                    ; edited: as it is
        beq  @end
        lda  (PTR1),y
        sta  INBUF,y
        iny
        bne  @c5
@b5:    lda  C_OPD_SIGNED
        cmp  #1
        bne  @dig
        lda  (PTR1),y                   ; the sign is in the first digit
        and  #$F0
        cmp  #$50
        lda  #' '
        bcc  @s
        lda  #'-'
@s:     sta  INBUF,x
        inx
@dig:   cpy  C_OPD_DIGITS
        beq  @endx
        cpy  C_OPD_INT
        bne  @d
        lda  C_PH                       ; the decimal point before the decimals
        sta  INBUF,x
        inx
@d:     lda  (PTR1),y
        and  #$0F
        ora  #'0'
        sta  INBUF,x
        inx
        iny
        bne  @dig
@endx:  txa
        tay
@end:   sty  R_W
; R_INBUF: PTR2 = INBUF.
R_INBUF:
        lda  #<INBUF
        sta  PTR2
        lda  #>INBUF
        sta  PTR2H
        rts

; ----------------------------------------------------------------------
; R_CONVERT: the text in INBUF (R_W characters) to the numeric item in
; OPD.  C=1 (item unchanged) if it is not a number for it.  The text is
; compacted into OUTBUF without spaces and $ * + , / (anything below '0'
; but '-' and the decimal point); a '-' gives the sign.  X_PARSE_NUMBER
; does the rest, with OPD_A describing OUTBUF and trace off (R_ACCEPT
; traces the item); a negative value is stored again with its sign.
; Keeps PTR2 = INBUF.
; ----------------------------------------------------------------------
R_CONVERT:
        lda  #$30                       ; no sign
        sta  R_SGN
        ldx  #0
        ldy  #0
@c:     cpy  R_W
        beq  @pad
        lda  INBUF,y
        iny
        cmp  #'-'
        bne  @p
        lda  #$50
        sta  R_SGN
        bne  @c
@p:     cmp  C_PH
        beq  @keep
        cmp  #'0'
        bcc  @c                         ; dropped
@keep:  sta  OUTBUF,x
        inx
        bne  @c
@pad:   lda  #' '
@p2:    cpx  R_W
        beq  @parse
        sta  OUTBUF,x
        inx
        bne  @p2
@parse: lda  R_SGN                      ; negative for an unsigned numeric?
        cmp  #$50
        bne  @go
        lda  R_NUM
        cmp  #$B5
        bne  @go
        lda  C_OPD_SIGNED
        cmp  #1
        bne  @bad
@go:    lda  #<OUTBUF
        sta  C_OPD_A+1
        lda  #>OUTBUF
        sta  C_OPD_A+2
        stx  C_OPD_A+3
        lda  #0
        sta  C_OPD_A+4
        lda  C_TRACE_ACTIVE
        pha
        lda  #0
        sta  C_TRACE_ACTIVE
        jsr  C_X_PARSE_NUMBER           ; RESULT = 1: not a number
        pla
        sta  C_TRACE_ACTIVE
        lda  RESULT
        bne  @bad
        lda  R_SGN
        cmp  #$50
        bne  @ok
        sta  C_NUM_A_SIGN               ; NUM_A still holds the value
        jsr  C_X_STORE_NUM
@ok:    clc
        bcc  @x
@bad:   sec
@x:     php
        jsr  R_INBUF
        plp
        rts

; R_SHOW: show the item's byte Y (a space as '_' with PROMPT).  Keeps Y.
R_SHOW:
        lda  (PTR2),y
        cmp  #' '
        bne  @p
        lda  R_FLAGS
        and  #F_PROMPT
        beq  @sp
        lda  #'_'
        bne  R_OUT
@p:     cmp  #' '
        bcc  @sp
        cmp  #DEL
        bcc  R_OUT
@sp:    lda  #' '
        ; fall through
; R_OUT: a printable character to the console.  Keeps X and Y.
R_OUT:  inc  CON_COL
        jmp  CON_RAW

; R_GETKEY: wait for a key (PEM 6, no echo), in upper case.
R_GETKEY:
        ldx  #P_GETKEY
        jsr  PEM
        jmp  UPCASE

; ----------------------------------------------------------------------
; R_POSITION: VERB = '('.  Evaluates "(value, value)" into R_ROW / R_COL;
; VERB = the token after the ')'.
; R_VALUE: VERB = a number or item, maybe + or - a number -> A (0-255);
; VERB = the token after it.
; ----------------------------------------------------------------------
R_POSITION:
        jsr  C_X_FETCH
        jsr  R_VALUE
        sta  R_ROW
        jsr  R_VALUE
        sta  R_COL
        jmp  C_X_FETCH                  ; past the ')'

R_VALUE:
        jsr  R_NUMBER
        sta  R_ACC
        jsr  C_X_FETCH
        lda  ZVERB
        cmp  #'+'
        beq  @plus
        cmp  #'-'
        beq  @minus
        lda  R_ACC
        rts
@plus:  jsr  C_X_FETCH
        jsr  R_NUMBER
        clc
        adc  R_ACC
        bcc  @set
        lda  #255
        bne  @set
@minus: jsr  C_X_FETCH
        jsr  R_NUMBER
        sta  R_V
        lda  R_ACC
        sec
        sbc  R_V
        bcs  @set
        lda  #0
@set:   sta  R_ACC
        jsr  C_X_FETCH
        lda  R_ACC
        rts

; R_NUMBER: VERB = a number or numeric item -> A = its value (0-255; a
; negative one is 0, a larger one 255).  Every byte is a digit in its low
; nibble; a sign is in the high nibble of the first ($5x = negative).
R_NUMBER:
        jsr  C_X_OPERAND
        lda  C_OPD+1
        sta  PTR2
        lda  C_OPD+2
        sta  PTR2H
        ldy  #0
        sty  R_V
        lda  (PTR2),y
        and  #$F0
        cmp  #$50
        beq  @zero
@d:     cpy  C_OPD+3
        beq  @done
        lda  R_V                        ; R_V = R_V * 10 + digit
        cmp  #26
        bcs  @big                       ; over 255 already
        asl  a                          ; (C = 0 from here on)
        asl  a
        adc  R_V
        asl  a
        sta  R_V
        lda  (PTR2),y
        and  #$0F
        adc  R_V
        bcs  @big
        sta  R_V
        iny
        bne  @d
@done:  lda  R_V
        rts
@big:   lda  #255
        rts
@zero:  lda  #0
        rts

; ----------------------------------------------------------------------
; R_IS_WORD: Z=1 if VERB is a name ($0A ref) whose text is the string at
; X/Y (length, text).  R_SKIP_REF: IP past the 2 address bytes of the ref
; in VERB (X_FETCH moved it over the $0A only).
; ----------------------------------------------------------------------
R_IS_WORD:
        stx  PTR2
        sty  PTR2H
        lda  ZVERB
        cmp  #$0A
        bne  @x
        lda  ZOPND
        sta  PTR1
        lda  ZOPNDH
        sta  PTR1H
        ldy  #0
        lda  (PTR1),y                   ; type: the low nibble is the offset
        and  #$0F                       ; of the length byte
        clc
        adc  PTR1
        sta  PTR1
        bcc  @c0
        inc  PTR1H
@c0:    lda  (PTR2),y
        sta  R_LEN
@c:     lda  (PTR1),y                   ; length, then the text
        cmp  (PTR2),y
        bne  @x
        cpy  R_LEN
        beq  @x                         ; all equal: Z=1
        iny
        bne  @c
@x:     rts

; R_PEEK: VERB/OPND = the next token, as X_FETCH would get it, but IP and
; the line state stay: an option may be on the next line, and X_FETCH would
; go there (X_NEXT_LINE: the line header, breakpoints, trace, or the end of
; the program).  -> A = VERB (0 at the end of the program).
R_PEEK:
        lda  ZIP
        sta  PTR1
        lda  ZIPH
        sta  PTR1H
        lda  LINE_LINK
        sta  R_LINK
        lda  LINE_LINK+1
        sta  R_LINK+1
@tok:   ldy  #0
        lda  (PTR1),y
        cmp  #$08
        bcc  @line                      ; the end of this line
        and  #$F0
        cmp  #$D0
        bne  @got
        inc  PTR1                       ; spacing
        bne  @tok
        inc  PTR1H
        bne  @tok
@line:  lda  R_LINK                     ; the next record
        sta  PTR1
        lda  R_LINK+1
        sta  PTR1H
        ldy  #4
        lda  (PTR1),y
        sta  R_LINK
        iny
        lda  (PTR1),y
        sta  R_LINK+1
        ldy  #0
        lda  (PTR1),y                   ; its type
        cmp  #3
        beq  @none                      ; the end record
        cmp  #1
        beq  @line                      ; a comment
        clc
        lda  PTR1                       ; the tokens follow the 6-byte header
        adc  #6
        sta  PTR1
        bcc  @tok
        inc  PTR1H
        bcs  @tok
@got:   ldy  #2
@c:     lda  (PTR1),y
        sta  ZVERB,y
        dey
        bpl  @c
        lda  ZVERB
        rts
@none:  lda  #0
        sta  ZVERB
        rts

R_SKIP_REF:
        clc
        lda  ZIP
        adc  #2
        sta  ZIP
        bcc  @x
        inc  ZIPH
@x:     rts

R_W_ERASE:      .byte 5, "ERASE"
R_W_WITH:       .byte 4, "WITH"
R_W_PROMPT:     .byte 6, "PROMPT"
R_W_UPDATE:     .byte 6, "UPDATE"
R_W_AUTO_SKIP:  .byte 9, "AUTO-SKIP"

; The variables (R_ROW ... R_SGN, T_DIV, T_DIG) are in cobr.s, after CORD,
; so that this area does not change while a program runs.

        .segment "CODE"

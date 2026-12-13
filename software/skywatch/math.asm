;______________________________________________________________________________
;  math.asm - multiply (quarter squares), divide, absolute value (from
;  Vanguard)
;______________________________________________________________________________

; umul8 - ma x mb (unsigned) -> mr (16 bits), by quarter squares:
; ab = (a + b)^2 / 4 - (a - b)^2 / 4, two table looks each byte (the
; tables' low address bytes are set to a).  Keeps X and Y.
umul8:
        LDA     ma
        STA     @s1+1
        STA     @s3+1
        EOR     #$FF
        STA     @s2+1
        STA     @s4+1
        PHX
        LDX     mb
        SEC
@s1:
        LDA     SQ1_LO,X
@s2:
        SBC     SQ2_LO,X
        STA     mr
@s3:
        LDA     SQ1_HI,X
@s4:
        SBC     SQ2_HI,X
        STA     mr+1
        PLX
        RTS
        .ASSERT <SQ1_LO = 0 && <SQ1_HI = 0 && <SQ2_LO = 0 && <SQ2_HI = 0, error, "square tables page aligned"

; qs_init - the quarter-square tables (once, at the start)
qs_init:
        STZ     tmp0            ; x x x, 24 bits
        STZ     tmp1
        STZ     tmp2
        STZ     t16             ; x
        STZ     t16+1
        SETW16  ptr, SQ1_LO
        SETW16  vptr, SQ1_HI
@l:
        LDA     tmp2            ; SQ1 = x x x / 4
        STA     u16+1
        LDA     tmp1
        STA     u16
        LDA     tmp0
        LSR     u16+1
        ROR     u16
        ROR     A
        LSR     u16+1
        ROR     u16
        ROR     A
        STA     (ptr)
        LDA     u16
        STA     (vptr)
        LDA     t16             ; + 2x + 1
        ASL     A
        STA     u16
        LDA     t16+1
        ROL     A
        STA     u16+1
        SEC
        LDA     tmp0
        ADC     u16
        STA     tmp0
        LDA     tmp1
        ADC     u16+1
        STA     tmp1
        LDA     tmp2
        ADC     #0
        STA     tmp2
        INC     ptr             ; (both tables page aligned: same low byte)
        INC     vptr
        BNE     @n
        INC     ptr+1
        INC     vptr+1
@n:
        INC     t16
        BNE     @c
        INC     t16+1
@c:
        LDA     t16+1
        CMP     #2
        BNE     @l
; SQ2[x] = SQ1[|x - 255|]: x 0-254 from SQ1[255-x], x 255-511 from SQ1[x-255]
        LDX     #0
@a:
        TXA
        EOR     #$FF            ; 255 - x
        TAY
        LDA     SQ1_LO,Y
        STA     SQ2_LO,X
        LDA     SQ1_HI,Y
        STA     SQ2_HI,X
        INX
        CPX     #255
        BNE     @a
        LDX     #0
@b:
        LDA     SQ1_LO,X
        STA     SQ2_LO+255,X
        LDA     SQ1_HI,X
        STA     SQ2_HI+255,X
        INX
        BNE     @b
        LDA     SQ1_LO+256      ; and x = 511
        STA     SQ2_LO+511
        LDA     SQ1_HI+256
        STA     SQ2_HI+511
        RTS

; smul - A x mb (both signed) -> mr (signed 16 bits).  Trashes ma, mb.
smul:
        STA     ma
        EOR     mb
        STA     msign
        LDA     ma
        BPL     @a
        EOR     #$FF
        INC     A
        STA     ma
@a:
        LDA     mb
        BPL     @b
        EOR     #$FF
        INC     A
        STA     mb
@b:
        JSR     umul8
        BIT     msign
        BMI     neg_mr
        RTS
; neg_mr - mr = -mr
neg_mr:
        SEC
        LDA     #0
        SBC     mr
        STA     mr
        LDA     #0
        SBC     mr+1
        STA     mr+1
        RTS

; udiv8 - mr / mb -> quotient mr (low byte), remainder A.  The quotient
; must fit a byte: mr+1 < mb.
udiv8:
        LDA     #8
        STA     mcnt
        LDA     mr+1
@l:
        ASL     mr
        ROL     A
        BCS     @s
        CMP     mb
        BCC     @n
@s:
        SBC     mb
        INC     mr
@n:
        DEC     mcnt
        BNE     @l
        RTS

; abs8 - |A| (signed in, 0-128 out)
abs8:
        CMP     #$80
        BCC     @r
        EOR     #$FF
        INC     A
@r:
        RTS


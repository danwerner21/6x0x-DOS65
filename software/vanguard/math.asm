;______________________________________________________________________________
;  math.asm - multiply, divide, bearings and the forward view's projection
;
;  All of these keep X and Y (loops over the objects use both).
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

;----------------------------------------------------------------
; bearing - the direction of (at_dx, at_dy) (signed; y grows south) in
; 256ths of a turn, 0 north, clockwise -> A
;----------------------------------------------------------------
bearing:
        PHX
        LDA     at_dx
        JSR     abs8
        STA     at_ax
        LDA     at_dy
        JSR     abs8
        STA     at_ay
        ORA     at_ax
        BEQ     @done           ; on top of it: 0
        LDA     at_ax
        CMP     at_ay
        BEQ     @steep
        BCS     @flat
@steep:                         ; |dx| <= |dy|: atan(|dx| / |dy|) from the y axis
        LDX     at_ax
        LDA     at_ay
        JSR     @ratio
        LDA     atan_tab,X
        BRA     @quad
@flat:
        LDX     at_ay
        LDA     at_ax
        JSR     @ratio
        SEC
        LDA     #64
        SBC     atan_tab,X
@quad:
        STA     at_t            ; the angle from north or south toward east or west
        LDA     at_dy
        BMI     @north
        LDA     #128            ; south: 128 - t (east), 128 + t (west)
        BIT     at_dx
        BMI     @sw
        SEC
        SBC     at_t
        BRA     @done
@sw:
        CLC
        ADC     at_t
        BRA     @done
@north:
        LDA     at_t            ; north: t (east), -t (west)
        BIT     at_dx
        BPL     @done
        EOR     #$FF
        INC     A
@done:
        PLX
        RTS
; X = small, A = large -> X = small x 32 / large (0-32)
@ratio:
        STA     mb
        STZ     mr+1
        TXA
        LDX     #5
@sh:
        ASL     A
        ROL     mr+1
        DEX
        BNE     @sh
        STA     mr
        JSR     udiv8
        LDX     mr
        RTS

;----------------------------------------------------------------
; project - a point ahead of the Vanguard onto the forward view.
; In: pdx, pdy (signed bytes: east, south of the Vanguard), pz (16 bits,
; signed, up = +, on the scale of pdx x 128), hsin / hcos of the heading.
; Out: C = 1 if it is in front (256 or more of the products) and inside
;   the view's 90 x 90 degrees: pq (signed byte, steps right of the
;   middle: -127..127), pqy (steps above it), fu (the distance ahead in
;   pdx units, near enough: forward products / 128).  Keeps X and Y.
;   forward = pdx sin - pdy cos, right = pdx cos + pdy sin;
;   screen offset = 128 x right / forward.
;----------------------------------------------------------------
project:
        PHX
        LDA     hsin
        STA     mb
        LDA     pdx
        JSR     smul
        LDA     mr
        STA     p_fwd
        LDA     mr+1
        STA     p_fwd+1
        LDA     hcos
        STA     mb
        LDA     pdy
        JSR     smul
        SEC
        LDA     p_fwd
        SBC     mr
        STA     p_fwd
        LDA     p_fwd+1
        SBC     mr+1
        STA     p_fwd+1
        BMI     @far            ; behind
        BNE     @ahead          ; (or too close: under 256)
@far:
        JMP     @no
@ahead:
        LDA     p_fwd              ; fu = p_fwd / 128
        ASL     A
        LDA     p_fwd+1
        ROL     A
        STA     fu
        LDA     hcos
        STA     mb
        LDA     pdx
        JSR     smul
        LDA     mr
        STA     p_lat
        LDA     mr+1
        STA     p_lat+1
        LDA     hsin
        STA     mb
        LDA     pdy
        JSR     smul
        CLC
        LDA     p_lat
        ADC     mr
        STA     p_lat
        LDA     p_lat+1
        ADC     mr+1
        STA     p_lat+1
; scale all three down together until forward fits a byte (128-255)
@norm:
        LSR     p_fwd+1
        ROR     p_fwd
        LDA     p_lat+1
        CMP     #$80
        ROR     p_lat+1
        ROR     p_lat
        LDA     pz+1
        CMP     #$80
        ROR     pz+1
        ROR     pz
        LDA     p_fwd+1
        BNE     @norm
        LDX     p_fwd           ; 128-255
        STX     p_f8
        LDA     rec_tab-128,X
        STA     p_rec
        LDA     p_lat
        LDX     p_lat+1
        JSR     @off
        BCC     @no
        STA     pq
        LDA     pz
        LDX     pz+1
        JSR     @off
        BCC     @no
        STA     pqy
        PLX
        SEC
        RTS
@no:
        PLX
        CLC
        RTS
; A/X = a signed 16-bit offset -> A = 128 x it / p_f8 (signed), C = 1;
; or C = 0 when it is p_f8 or more either way (outside the view).
; 128 v / f = v (rec - 128) / 256 + v / 2, rec = 32768 / f (rec_tab).
@off:
        STA     mq
        STX     msign
        TXA
        BPL     @pos
        SEC                     ; negate
        LDA     #0
        SBC     mq
        STA     mq
        LDA     #0
        SBC     msign
        TAX
@pos:
        TXA
        BNE     @out            ; 256 or more
        LDA     mq
        CMP     p_f8
        BCS     @out
        STA     ma
        LDA     p_rec
        STA     mb
        JSR     umul8
        LDA     mq
        LSR     A
        CLC
        ADC     mr+1
        BIT     msign
        BPL     @p
        EOR     #$FF
        INC     A
@p:
        SEC
        RTS
@out:
        CLC
        RTS

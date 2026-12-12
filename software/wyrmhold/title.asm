;______________________________________________________________________________
;  title.asm - the title screen (AV_OVERHAUL.md Phase 6)
;
;  The real overworld around Wyrmhold Castle (render_view at TTL_PX,
;  TTL_PY), the WYRMHOLD logo as eight double-size sprites (art/
;  sprites.txt LOGO_W .. LOGO_D, drawn only in GOLD, BONE and NIGHT so
;  it stays bright while the world fades in under it), and the dragon
;  (double size, sprites 8-11) stalking across in front of the river.
;  Rows 20-23 carry the text.  title_screen (wyrmhold.asm) drives it:
;  ttl_scene once, then ttl_frame every frame.
;______________________________________________________________________________

TTL_PX          = 31            ; the castle, just below the logo
TTL_PY          = 13
TTL_LOGO_Y      = 12            ; below the hidden top cell row
TTL_DRAGON_N    = 8             ; sprites 8-11 (the logo is 0-7)
TTL_DRAGON_Y    = 92            ; over the road and the river
TTL_DRAGON_X0   = -200          ; starts off the left edge (a pause)
TTL_DRAGON_X1   = 336           ; gone past the right edge: again
SPF_TTL         = $09           ; shown, double size
        .assert SP_LOGO_D = SP_LOGO_W+7, error, "logo letters W Y R M H O L D in order"
        .assert SP_DRAGON2_TL = SP_DRAGON_TL+4, error, "dragon frames: 4 quarters each"

;----------------------------------------------------------------
; ttl_scene - draw the title with the map colors black (the caller
; fades them in): the overworld, the text, the logo and the dragon.
;----------------------------------------------------------------
ttl_scene:
        LDA     #0              ; fade level 0: map colors black, the
        JSR     pal_look        ; UI colors (logo, text) already bright
        LDA     #LOC_WORLD
        STA     loc
        LDA     #TTL_PX
        STA     px
        LDA     #TTL_PY
        STA     py
        JSR     map_mode_on     ; (blank: map colors are black)
        JSR     render_view     ; (the hero's sprite is replaced below)
        JSR     ttl_text
        LDA     #<TTL_DRAGON_X0
        STA     ttl_x
        LDA     #>TTL_DRAGON_X0
        STA     ttl_x+1
        STZ     ttl_t
        JSR     cg_enter
        LDA     #$01
        STA     VRAM_TEXT+VREG_SPRHOLD
        JSR     ttl_logo
        JSR     ttl_dragon
        LDA     #$02
        STA     VRAM_TEXT+VREG_SPRHOLD
        JMP     cg_exit

; ttl_logo - the eight letters on sprites 0-7, double size, across the
; top.                                 Inside cg_enter.  trashes A,X,Y
ttl_logo:
        LDA     #TTL_LOGO_Y
        STA     ttl_py
        LDX     #0
@logo:
        TXA                     ; x = 32 * (letter + 1)
        INC     A
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        STA     ttl_px
        LDA     #0
        ROL     A
        STA     ttl_px+1
        TXA
        CLC
        ADC     #SP_LOGO_W
        JSR     ttl_put
        INX
        CPX     #8
        BNE     @logo
        RTS

;----------------------------------------------------------------
; ttl_frame - one title frame: the sound (frame_wait), the water
; (every IDLE_FLOW frames), and the dragon's next step (every other
; frame, wings and step every 16).                   trashes A,X,Y
;----------------------------------------------------------------
ttl_frame:
        JSR     frame_wait
        INC     ttl_t
        LDA     ttl_t
        AND     #IDLE_FLOW-1
        BNE     @walk
        JSR     anim_tick
@walk:
        LDA     ttl_t
        AND     #$01
        BNE     @done
        INC     ttl_x
        BNE     @edge
        INC     ttl_x+1
@edge:
        LDA     ttl_x+1         ; past the right edge: from the left again
        CMP     #>TTL_DRAGON_X1
        BNE     @show
        LDA     ttl_x
        CMP     #<TTL_DRAGON_X1
        BCC     @show
        LDA     #<TTL_DRAGON_X0
        STA     ttl_x
        LDA     #>TTL_DRAGON_X0
        STA     ttl_x+1
@show:
        JSR     cg_enter
        LDA     #$01
        STA     VRAM_TEXT+VREG_SPRHOLD
        JSR     ttl_dragon
        LDA     #$02
        STA     VRAM_TEXT+VREG_SPRHOLD
        JMP     cg_exit
@done:
        RTS

;----------------------------------------------------------------
; ttl_dragon - the dragon's four quarters at ttl_x (16-bit), its
; wings and step from ttl_t.               Inside cg_enter.  trashes A,X,Y
;----------------------------------------------------------------
ttl_dragon:
        LDA     ttl_t           ; frame 0 / 1, every 16 frames
        LSR     A
        LSR     A
        LSR     A
        LSR     A
        AND     #$01
        STA     ttl_q           ; (the step: one unit down on frame 1)
        CLC
        ADC     #TTL_DRAGON_Y
        STA     ttl_y
        LDA     ttl_q
        ASL     A
        ASL     A
        CLC
        ADC     #SP_DRAGON_TL
        STA     ttl_pat
        LDX     #0
@q:
        STX     ttl_q
        LDA     ttl_qx,X
        CLC
        ADC     ttl_x
        STA     ttl_px
        LDA     #0
        ADC     ttl_x+1
        STA     ttl_px+1
        LDA     ttl_qy,X
        CLC
        ADC     ttl_y
        STA     ttl_py
        TXA
        CLC
        ADC     #TTL_DRAGON_N
        TAX
        LDA     ttl_q
        CLC
        ADC     ttl_pat
        JSR     ttl_put
        LDX     ttl_q
        INX
        CPX     #4
        BNE     @q
        RTS
ttl_qx:                         ; quarters TL TR BL BR, 32 steps each
        .BYTE   0, 32, 0, 32    ; (double size)
ttl_qy:
        .BYTE   0, 0, 32, 32

;----------------------------------------------------------------
; ttl_put - sprite X shows pattern A at (ttl_px, ttl_py), double
; size.  ttl_putf - the same with the flags in ttl_fl.
;                                      Inside cg_enter.  trashes A,Y; keeps X
;----------------------------------------------------------------
ttl_put:
        PHA
        LDA     #SPF_TTL
        STA     ttl_fl
        PLA
ttl_putf:
        PHA
        TXA
        ASL     A
        ASL     A
        ASL     A
        TAY
        LDA     ttl_px
        STA     SPR_TABLE+0,Y
        LDA     ttl_px+1
        STA     SPR_TABLE+1,Y
        LDA     ttl_py
        STA     SPR_TABLE+2,Y
        LDA     #0
        STA     SPR_TABLE+3,Y
        STA     SPR_TABLE+6,Y
        STA     SPR_TABLE+7,Y
        PLA
        STA     SPR_TABLE+4,Y
        LDA     ttl_fl
        STA     SPR_TABLE+5,Y
        RTS

;----------------------------------------------------------------
; ttl_text - the text rows under the picture (never column 79 of
; the bottom row: the firmware would scroll).
;----------------------------------------------------------------
ttl_text:
        LDX     #21
        LDY     #20
        JSR     locate
        LDA     #COLOR(P_GOLD, P_INK)
        STA     CURCOLOR
        PRINTMSG ttl_by
        LDX     #8              ; (47 letters, clear of the version)
        LDY     #21
        JSR     locate
        LDA     #C_PANEL
        STA     CURCOLOR
        LDA     sv_ok
        BEQ     @new
        LDX     #4              ; (57 letters, clear of the version)
        LDY     #21
        JSR     locate
        PRINTMSG ttl_cont
        BRA     @ver
@new:
        PRINTMSG ttl_prompt
@ver:
        LDX     #64
        LDY     #21
        JSR     locate
        PRINTMSG ttl_version
        LDX     #14
        LDY     #22
        JSR     locate
        PRINTMSG ttl_keys1
        LDX     #9
        LDY     #23
        JSR     locate
        PRINTMSG ttl_keys2
        RTS

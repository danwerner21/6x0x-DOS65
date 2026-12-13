;______________________________________________________________________________
;  hazards.asm - what each moon throws at the lander: wind gusts, survey
;  drones and meteor showers
;
;  Wind: the moon's wind_max (0-9) is the strongest gust.  Every two
;  seconds a new gust strength is picked between -wind_max and wind_max;
;  the wind moves toward it one step every 8 frames and pushes a flying
;  lander sideways by WIND_UNIT for each step.
;  Drones fly back and forth over their stretch at a steady 1 step a frame.
;  Touching one in flight is a crash.
;  Meteor showers come every shower_gap seconds (5 s sooner each time
;  round the moons, never closer than 15 s): a warning, then for
;  SHOWER_FRAMES a meteor every METEOR_EVERY frames, falling at a slant
;  near the lander.  A hit in flight is a crash; a lander on a pad is safe.
;______________________________________________________________________________

;----------------------------------------------------------------
; hazards_start - a fresh moon: drones at their starting ends, no
; meteors, still air, the first shower a full gap away
;----------------------------------------------------------------
hazards_start:
        LDX     #MAX_DRONES-1
@d:
        LDA     dr_x0lo,X
        STA     drx_lo,X
        LDA     dr_x0hi,X
        STA     drx_hi,X
        LDA     #1
        STA     dr_dir,X
        DEX
        BPL     @d
        LDX     #NMET-1
@m:
        STZ     m_st,X
        DEX
        BPL     @m
        STZ     wind
        STZ     wind_tgt
        LDA     #1
        STA     wind_t
; shower_reset - the next shower: shower_gap x 60 frames, less 300 a
; level, at least 900; no warning, none falling
shower_reset:
        STZ     warn_t
        STZ     shw_t
        STZ     shw_t+1
        LDA     shower_gap
        STA     t16
        STZ     t16+1
        ASL     t16             ; x 4
        ROL     t16+1
        ASL     t16
        ROL     t16+1
        LDA     t16
        STA     u16
        LDA     t16+1
        STA     u16+1
        LDX     #4              ; x 64
@x:
        ASL     t16
        ROL     t16+1
        DEX
        BNE     @x
        SEC                     ; x 60
        LDA     t16
        SBC     u16
        STA     t16
        LDA     t16+1
        SBC     u16+1
        STA     t16+1
        LDX     level
@l:
        BEQ     @min
        SEC
        LDA     t16
        SBC     #<300
        STA     t16
        LDA     t16+1
        SBC     #>300
        STA     t16+1
        BCC     @at
        DEX
        BRA     @l
@min:
        LDA     t16
        CMP     #<900
        LDA     t16+1
        SBC     #>900
        BCS     @set
@at:
        SETW16  t16, 900
@set:
        LDA     t16
        STA     shw_w
        LDA     t16+1
        STA     shw_w+1
        RTS

;----------------------------------------------------------------
; hazards_tick - once a frame in a game
;----------------------------------------------------------------
hazards_tick:
        JSR     wind_tick
        JSR     drones_step
        JSR     shower_tick
        JMP     meteors_step

;----------------------------------------------------------------
; Wind
;----------------------------------------------------------------
wind_tick:
        LDA     wind_max
        BNE     @go
        STZ     wind
        RTS
@go:
        DEC     wind_t
        BNE     @step
        LDA     #120
        STA     wind_t
        LDA     wind_max        ; tmp0 = 2 wind_max + 1 strengths
        ASL     A
        INC     A
        STA     tmp0
        JSR     rand
        AND     #$1F
@mod:
        CMP     tmp0
        BCC     @pick
        SBC     tmp0
        BRA     @mod
@pick:
        SEC
        SBC     wind_max
        STA     wind_tgt
@step:
        LDA     frame_ctr
        AND     #7
        BNE     @r
        LDA     wind
        CMP     wind_tgt
        BEQ     @r
        SEC
        SBC     wind_tgt
        BMI     @inc
        DEC     wind
        RTS
@inc:
        INC     wind
@r:
        RTS

; apply_wind - a flying lander: vx += wind x WIND_UNIT (1/65536 a frame)
apply_wind:
        LDA     wind
        BEQ     @r
        BMI     @neg
        JSR     @mul
        CLC
        ADC     vx_s
        STA     vx_s
        LDA     vx_f
        ADC     #0
        STA     vx_f
        LDA     vx_i
        ADC     #0
        STA     vx_i
@r:
        RTS
@neg:
        EOR     #$FF
        INC     A
        JSR     @mul
        STA     tmp0
        SEC
        LDA     vx_s
        SBC     tmp0
        STA     vx_s
        LDA     vx_f
        SBC     #0
        STA     vx_f
        LDA     vx_i
        SBC     #0
        STA     vx_i
        RTS
@mul:
        TAX                     ; A = |wind| x WIND_UNIT (at most 9 x 10)
        LDA     #0
@m:
        CLC
        ADC     #WIND_UNIT
        DEX
        BNE     @m
        RTS

;----------------------------------------------------------------
; Drones.  A drone that touches the lander ends the loop with a crash.
;----------------------------------------------------------------
drones_step:
        STZ     h_hit
        LDX     ndrones
@d:
        DEX
        BMI     @r
        JSR     drone_one
        LDA     h_hit
        BEQ     @d
        LDA     #<s_drone
        LDY     #>s_drone
        JMP     crash
@r:
        RTS

; drone_one - drone X along its stretch; h_hit set if it meets the lander
drone_one:
        LDA     dr_dir,X
        BMI     @left
        INC     drx_lo,X        ; right until x1
        BNE     @r1
        INC     drx_hi,X
@r1:
        LDA     drx_lo,X
        CMP     dr_x1lo,X
        LDA     drx_hi,X
        SBC     dr_x1hi,X
        BCC     @hit
        LDA     #$FF
        STA     dr_dir,X
        BRA     @hit
@left:
        LDA     drx_lo,X        ; left until x0
        BNE     @l1
        DEC     drx_hi,X
@l1:
        DEC     drx_lo,X
        LDA     dr_x0lo,X
        CMP     drx_lo,X
        LDA     dr_x0hi,X
        SBC     drx_hi,X
        BCC     @hit
        LDA     #1
        STA     dr_dir,X
; a flying lander within 12 across and 10 up or down: a crash
@hit:
        LDA     ls_state
        CMP     #LS_FLYING
        BNE     @n
        SEC
        LDA     drx_lo,X
        SBC     lx_lo
        STA     t16
        LDA     drx_hi,X
        SBC     lx_hi
        JSR     near12
        BCC     @n
        SEC
        LDA     dr_y,X
        SBC     ly_lo
        STA     t16
        LDA     #0
        SBC     ly_hi
        JSR     near10
        BCC     @n
        INC     h_hit
@n:
        RTS

; near12 / near10 - C set if the 16-bit difference A:t16 (high:low) is
; within -11..11 / -9..9
near12:
        LDY     #12
        BRA     near
near10:
        LDY     #10
near:
        STY     tmp0
        CMP     #0
        BEQ     @pos
        CMP     #$FF
        BNE     @no
        LDA     t16             ; negative: -tmp0 < t16
        EOR     #$FF
        INC     A
        BEQ     @no             ; (-256)
        CMP     tmp0
        BCS     @no
        SEC
        RTS
@pos:
        LDA     t16
        CMP     tmp0
        BCS     @no
        SEC
        RTS
@no:
        CLC
        RTS

;----------------------------------------------------------------
; Meteor showers
;----------------------------------------------------------------
shower_tick:
        LDA     shower_gap
        BNE     @on
        RTS
@on:
        LDA     shw_t           ; falling now?
        ORA     shw_t+1
        BEQ     @warn
        LDA     shw_t
        BNE     @t1
        DEC     shw_t+1
@t1:
        DEC     shw_t
        LDA     shw_t
        ORA     shw_t+1
        BNE     @more
        JMP     shower_reset    ; over: the next one
@more:
        DEC     met_t
        BNE     @r
        LDA     #METEOR_EVERY
        STA     met_t
        JMP     meteor_new
@warn:
        LDA     warn_t          ; warned: when it runs out they come
        BEQ     @wait
        DEC     warn_t
        BNE     @r
        SETW16  shw_t, SHOWER_FRAMES
        LDA     #1
        STA     met_t
        JSR     rand
        AND     #1
        STA     shw_dir
        RTS
@wait:
        LDA     ls_state        ; (the wait holds while a lander is lost)
        CMP     #LS_WRECKED
        BEQ     @r
        LDA     shw_w
        BNE     @w1
        DEC     shw_w+1
@w1:
        DEC     shw_w
        LDA     shw_w
        ORA     shw_w+1
        BNE     @r
        LDA     #WARN_FRAMES
        STA     warn_t
        LDA     #SFX_ALARM
        JSR     sfx_play
        LDA     #TC_BAD
        STA     msg_color
        LDA     #<s_shower
        LDY     #>s_shower
        LDX     #21
        JMP     message
@r:
        RTS

; meteor_new - one more meteor, from above the screen, falling at the
; shower's slant into the view
meteor_new:
        LDX     #NMET-1
@f:
        LDA     m_st,X
        BEQ     @got
        DEX
        BPL     @f
        RTS
@got:
        JSR     rand            ; x = cam_x + 16 + 0-255, less 64 if
        STA     t16             ; it drifts right
        STZ     t16+1
        CLC
        LDA     t16
        ADC     #16
        STA     t16
        BCC     @c
        INC     t16+1
@c:
        LDA     shw_dir
        BEQ     @dl
        SEC
        LDA     t16
        SBC     #64
        STA     t16
        LDA     t16+1
        SBC     #0
        STA     t16+1
@dl:
        CLC
        LDA     t16
        ADC     cam_x
        STA     m_xlo,X
        LDA     t16+1
        ADC     cam_x+1
        STA     m_xhi,X
        BMI     @no             ; off the world's left
        LDA     m_xlo,X
        CMP     #<(WORLD_W-16)
        LDA     m_xhi,X
        SBC     #>(WORLD_W-16)
        BCS     @no
        STZ     m_xf,X
        STZ     m_yf,X
        LDA     #<-16
        STA     m_ylo,X
        LDA     #$FF
        STA     m_yhi,X
        LDA     #1              ; down 1.5-2
        STA     m_vyi,X
        JSR     rand
        LSR     A
        ORA     #$80
        STA     m_vyf,X
        JSR     rand            ; across 0.5-1, the shower's way
        LSR     A
        ORA     #$80
        LDY     shw_dir
        BNE     @right
        EOR     #$FF
        INC     A
        STA     m_vxf,X
        LDA     #$FF
        STA     m_vxi,X
        BRA     @go
@right:
        STA     m_vxf,X
        STZ     m_vxi,X
@go:
        LDA     #1
        STA     m_st,X
@no:
        RTS

; meteors_step - fall, hit the ground (a puff), or hit the lander (a
; crash, after the loop)
meteors_step:
        STZ     h_hit
        LDX     #NMET-1
@m:
        JSR     meteor_one
        DEX
        BPL     @m
        LDA     h_hit
        BEQ     @r
        LDA     #<s_meteor
        LDY     #>s_meteor
        JMP     crash
@r:
        RTS

; meteor_one - meteor X: one frame
meteor_one:
        LDA     m_st,X
        BEQ     @n
        CMP     #1
        BEQ     @fall
        DEC     m_st,X          ; the puff: counting down to 1, then gone
        LDA     m_st,X
        CMP     #1
        BNE     @n
        STZ     m_st,X
@n:
        RTS
@fall:
        CLC
        LDA     m_xf,X
        ADC     m_vxf,X
        STA     m_xf,X
        LDA     m_xlo,X
        ADC     m_vxi,X
        STA     m_xlo,X
        LDY     #0
        LDA     m_vxi,X
        BPL     :+
        DEY
:
        TYA
        ADC     m_xhi,X
        STA     m_xhi,X
        CLC
        LDA     m_yf,X
        ADC     m_vyf,X
        STA     m_yf,X
        LDA     m_ylo,X
        ADC     m_vyi,X
        STA     m_ylo,X
        LDA     m_yhi,X
        ADC     #0
        STA     m_yhi,X
; off the sides of the world: gone
        LDA     m_xhi,X
        BMI     @gone
        LDA     m_xlo,X
        CMP     #<(WORLD_W-16)
        LDA     m_xhi,X
        SBC     #>(WORLD_W-16)
        BCS     @gone
; the lander, in flight
        LDA     ls_state
        CMP     #LS_FLYING
        BNE     @gnd
        SEC
        LDA     m_xlo,X
        SBC     lx_lo
        STA     t16
        LDA     m_xhi,X
        SBC     lx_hi
        JSR     near10
        BCC     @gnd
        SEC
        LDA     m_ylo,X
        SBC     ly_lo
        STA     t16
        LDA     m_yhi,X
        SBC     ly_hi
        JSR     near10
        BCC     @gnd
        LDA     #PUFF_FRAMES
        STA     m_st,X
        INC     h_hit
        RTS
; the ground under its middle (rock at rows 6-11 of the sprite)
@gnd:
        LDA     m_yhi,X
        BNE     @out
        CLC
        LDA     m_xlo,X
        ADC     #<(ground+8)
        STA     ptr
        LDA     m_xhi,X
        ADC     #>(ground+8)
        STA     ptr+1
        CLC
        LDA     m_ylo,X
        ADC     #11
        CMP     (ptr)
        BCC     @out
        LDA     (ptr)           ; a puff where it struck
        SEC
        SBC     #12
        STA     m_ylo,X
        LDA     #PUFF_FRAMES
        STA     m_st,X
        LDA     #SFX_IMPACT
        JMP     sfx_play        ; (keeps X)
@gone:
        STZ     m_st,X
@out:
        RTS

; meteors_write / drones_write - their sprites (registers mapped)
meteors_write:
        LDX     #NMET-1
@m:
        TXA
        ASL     A
        ASL     A
        ASL     A
        TAY
        LDA     m_st,X
        BEQ     @hide
        SEC
        LDA     m_xlo,X
        SBC     cam_x
        STA     SPRTAB+SPR_METEOR*8,Y
        LDA     m_xhi,X
        SBC     cam_x+1
        STA     SPRTAB+SPR_METEOR*8+1,Y
        LDA     m_ylo,X
        STA     SPRTAB+SPR_METEOR*8+2,Y
        LDA     m_yhi,X
        STA     SPRTAB+SPR_METEOR*8+3,Y
        LDA     m_st,X
        CMP     #1
        BNE     @puff
        LDA     #SP_METEOR
        STA     SPRTAB+SPR_METEOR*8+4,Y
        LDA     m_vxi,X         ; drifting left: flipped
        BPL     @rt
        LDA     #SPF_SHOWN|SPF_FLIPH
        BRA     @sh
@rt:
        LDA     #SPF_SHOWN
        BRA     @sh
@puff:
        CMP     #PUFF_FRAMES/2
        LDA     #SP_BURST2
        BCS     @p
        LDA     #SP_BURST1
@p:
        STA     SPRTAB+SPR_METEOR*8+4,Y
        LDA     #SPF_SHOWN
        BRA     @sh
@hide:
        LDA     #0
@sh:
        STA     SPRTAB+SPR_METEOR*8+5,Y
        DEX
        BPL     @m
        RTS

drones_write:
        LDX     #MAX_DRONES-1
@d:
        TXA
        ASL     A
        ASL     A
        ASL     A
        TAY
        LDA     #0
        CPX     ndrones
        BCS     @sh
        SEC
        LDA     drx_lo,X
        SBC     cam_x
        STA     SPRTAB+SPR_DRONE*8,Y
        LDA     drx_hi,X
        SBC     cam_x+1
        STA     SPRTAB+SPR_DRONE*8+1,Y
        LDA     dr_y,X
        STA     SPRTAB+SPR_DRONE*8+2,Y
        LDA     #0
        STA     SPRTAB+SPR_DRONE*8+3,Y
        LDA     frame_ctr
        AND     #8
        BEQ     @f1
        LDA     #SP_DRONE2-SP_DRONE1
@f1:
        CLC
        ADC     #SP_DRONE1
        STA     SPRTAB+SPR_DRONE*8+4,Y
        LDA     dr_dir,X
        BMI     @fl
        LDA     #SPF_SHOWN
        BRA     @sh
@fl:
        LDA     #SPF_SHOWN|SPF_FLIPH
@sh:
        STA     SPRTAB+SPR_DRONE*8+5,Y
        DEX
        BPL     @d
        RTS

s_shower:
        .BYTE   "METEOR SHOWER COMING - A PAD IS SAFE",0
s_meteor:
        .BYTE   "CRASHED - HIT BY A METEOR",0
s_drone:
        .BYTE   "CRASHED - HIT A SURVEY DRONE",0

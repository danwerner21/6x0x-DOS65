;______________________________________________________________________________
;  title.asm - the title: intro page, attract demo, high scores, in turn
;
;  The intro: the first moon with the lander on the depot pad, the
;  WAYPOINT logo (one double-size sprite a letter) bobbing in the sky, and
;  what to do in the text rows.  Then a demo: the autopilot (demo_ai)
;  flies a delivery, to each pad in turn, until it lands, crashes or
;  DEMO_FRAMES pass; effects are silent and the hazards stay away.  Then
;  the high score table on a text page (scores.asm).  The title tune plays
;  throughout.  Space / fire starts a game from any page; ESC quits.
;______________________________________________________________________________

TITLE_FRAMES    = 600           ; the intro: 10 s
DEMO_FRAMES     = 1800          ; the demo: 30 s at most
SPR_LOGO        = 17            ; 17-24: the logo's letters
CRUISE_Y        = 16            ; the autopilot flies across this high

;----------------------------------------------------------------
; title_screen - C clear = start a game, C set = quit to DOS/65
;----------------------------------------------------------------
title_screen:
        LDA     #1
        STA     attract         ; effects silent
        STZ     in_game
        LDA     #30             ; ignore a key or button still held
        STA     ready_t
        LDA     #SONG_TITLE
        JSR     mus_start
@intro:
        JSR     intro_show
@il:
        JSR     title_input
        BCS     @quit
        BNE     @play
        JSR     drones_step
        JSR     frame_end
        JSR     title_tick
        BNE     @il
        JSR     demo_show
@dl:
        JSR     title_input
        BCS     @quit
        BNE     @play
        JSR     demo_ai
        JSR     flight_step
        JSR     debris_step
        JSR     drones_step
        JSR     timers
        JSR     frame_end
        JSR     demo_over
        BNE     @dl
        JSR     scores_show
@hl:
        JSR     title_input
        BCS     @quit
        BNE     @play
        JSR     frame_end
        JSR     title_tick
        BNE     @hl
        BRA     @intro
@play:
        STZ     attract
        STZ     logo_on
        CLC
        RTS
@quit:
        STZ     logo_on
        SEC
        RTS

; title_input - C set: quit.  Otherwise A <> 0 (Z clear): start.
title_input:
        JSR     read_input
        LDA     k_quit
        BNE     @q
        LDA     ready_t
        BEQ     @k
        DEC     ready_t
        LDA     #0
        CLC
        RTS
@k:
        LDA     k_start
        CLC
        RTS
@q:
        SEC
        RTS

; title_tick - count title_t down; Z set when it reaches 0
title_tick:
        LDA     title_t
        BNE     @d
        DEC     title_t+1
@d:
        DEC     title_t
        LDA     title_t
        ORA     title_t+1
        RTS

; title_moon - the first moon, the lander on its depot pad, nothing
; flying, the camera there, text rows clear
title_moon:
        JSR     mode_game
        STZ     hud_on
        JSR     quiet_all
        LDA     #0
        JSR     load_moon
        STZ     ls_pad
        JSR     park
        JSR     cam_place
        JMP     clear_text

;----------------------------------------------------------------
; The intro page
;----------------------------------------------------------------
intro_show:
        SETW16  title_t, TITLE_FRAMES
        JSR     title_moon
        LDA     #1              ; the beacon over the MESA
        STA     target
        STA     logo_on
        JSR     txt_on
        TEXTAT  11, ROW_SCORE, s_intro1, TC_DIGIT
        TEXTAT  7, ROW_INFO, s_intro2, TC_DIGIT
        TEXTAT  20, ROW_MSG, s_press, TC_MSG
        TEXTAT  5, ROW_HELP, s_help, TC_HELP
        JSR     vid_off
        JMP     pace_reset

; logo_write - the logo's sprites (registers mapped): WAYPOINT across the
; sky, each letter bobbing a little after the one before
logo_write:
        LDX     #7
@l:
        TXA
        ASL     A
        ASL     A
        ASL     A
        TAY
        LDA     logo_on
        BEQ     @h
        TXA                     ; x = 32 + 32 per letter
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        CLC
        ADC     #32
        STA     SPRTAB+SPR_LOGO*8,Y
        LDA     #0
        ADC     #0
        STA     SPRTAB+SPR_LOGO*8+1,Y
        LDA     frame_ctr
        LSR     A
        LSR     A
        STA     tmp0
        TXA
        ASL     A
        CLC
        ADC     tmp0
        AND     #7
        PHX
        TAX
        LDA     logo_wave,X
        PLX
        STA     SPRTAB+SPR_LOGO*8+2,Y
        LDA     #0
        STA     SPRTAB+SPR_LOGO*8+3,Y
        TXA
        CLC
        ADC     #SP_LOGOW
        STA     SPRTAB+SPR_LOGO*8+4,Y
        LDA     #SPF_SHOWN|SPF_DOUBLE
        BRA     @s
@h:
        LDA     #0
@s:
        STA     SPRTAB+SPR_LOGO*8+5,Y
        DEX
        BPL     @l
        RTS

logo_wave:
        .BYTE   10, 11, 12, 13, 14, 13, 12, 11
        .ASSERT SP_LOGOT = SP_LOGOW+7, error, "the logo's letters in a row"

;----------------------------------------------------------------
; The demo: the autopilot flies from the depot to the next pad in turn
;----------------------------------------------------------------
demo_show:
        SETW16  title_t, DEMO_FRAMES
        JSR     title_moon
        STZ     logo_on
        LDA     demo_n          ; pads 1 .. npads-1 in turn
        INC     A
        CMP     npads
        BCC     @t
        LDA     #1
@t:
        STA     demo_n
        STA     target
        SETW16  fuel, FUEL_FULL
        STZ     fuel_msg
        STZ     demo_flown
        STZ     demo_wait
        STZ     demo_tt
        STZ     jobs
        STZ     score
        STZ     score+1
        STZ     score+2
        LDA     #START_LANDERS
        STA     lives
        LDA     #1
        STA     hud_on
        STA     hud_dirty
        JSR     txt_on
        TEXTAT  13, ROW_HELP, s_demo, TC_LABEL
        JSR     vid_off
        JMP     pace_reset

; demo_over - Z set when the demo is done: landed (and a moment to see
; it), the wreck settled, or time up
demo_over:
        LDA     ls_state
        CMP     #LS_WRECKED
        BNE     @p
        LDA     crash_t
        BEQ     @done
        BRA     @t
@p:
        CMP     #LS_PARKED
        BNE     @t
        LDA     demo_flown
        BEQ     @t
        INC     demo_wait
        LDA     demo_wait
        CMP     #150
        BCS     @done
@t:
        JMP     title_tick
@done:
        LDA     #0
        RTS

;----------------------------------------------------------------
; demo_ai - the autopilot: sets tilt and thr directly.
;   Across: wants a speed toward the pad of dx / 64 steps a frame (at
;   most 1.5), but only once up near CRUISE_Y; tilts toward the speed it
;   lacks, one step every 6 frames, less near the ground.
;   Up and down: away from the pad it holds CRUISE_Y; over the pad it
;   comes down at $90 (1/256 steps a frame), $50 for the last 40 steps.
;   Throttle: about hovering, plus what the vertical speed lacks.
;----------------------------------------------------------------
demo_ai:
        LDA     ls_state
        CMP     #LS_PARKED
        BNE     @f
        LDA     demo_flown      ; on the depot pad: lift off
        BNE     @r
        LDA     #8
        STA     thr
@r:
        RTS
@f:
        CMP     #LS_FLYING
        BNE     @r
        LDA     #1
        STA     demo_flown
        JSR     altitude
        STA     demo_alt
; dx = the pad's middle - the lander's, clipped to -96 .. 96
        LDX     target
        CLC
        LDA     pad_x0lo,X
        ADC     pad_x1lo,X
        STA     t16
        LDA     pad_x0hi,X
        ADC     pad_x1hi,X
        LSR     A
        ROR     t16
        STA     t16+1
        SEC
        LDA     t16
        SBC     lx_lo
        STA     t16
        LDA     t16+1
        SBC     lx_hi
        STA     t16+1
        SEC
        LDA     t16
        SBC     #8
        STA     t16
        LDA     t16+1
        SBC     #0
        BMI     @dn
        BNE     @dmax
        LDA     t16
        CMP     #96
        BCC     @dok
@dmax:
        LDA     #96
        BRA     @dok
@dn:
        CMP     #$FF
        BNE     @dmin
        LDA     t16
        CMP     #<-96
        BCS     @dok
@dmin:
        LDA     #<-96
@dok:
        STA     demo_dx
; across: u16 = the speed wanted (dx x 4, once high enough), t16 = what
; it lacks / 64 = the tilt wanted
        STZ     u16
        STZ     u16+1
        LDA     ly_hi
        BMI     @hi
        LDA     ly_lo
        CMP     #CRUISE_Y+24
        BCS     @vw
@hi:
        LDA     demo_dx
        STA     u16
        BPL     @vp
        DEC     u16+1
@vp:
        ASL     u16
        ROL     u16+1
        ASL     u16
        ROL     u16+1
@vw:
        SEC
        LDA     u16
        SBC     vx_f
        STA     t16
        LDA     u16+1
        SBC     vx_i
        STA     t16+1
        LDX     #6
        JSR     asr16
        LDY     #2              ; at most 2 steps of tilt, 1 low down,
        LDA     demo_alt        ; none at the last
        CMP     #30
        BCS     @lim
        DEY
        CMP     #12
        BCS     @lim
        DEY
@lim:
        STY     tmp1
        JSR     clamp_t16       ; A = t16 within -tmp1 .. tmp1
        STA     demo_want
        DEC     demo_tt         ; one step every 6 frames
        BPL     @vert
        LDA     #5
        STA     demo_tt
        LDA     tilt
        CMP     demo_want
        BEQ     @vert
        SEC
        SBC     demo_want
        BMI     @tinc
        DEC     tilt
        BRA     @vert
@tinc:
        INC     tilt
; up and down: u16 = the vertical speed wanted (+ = down)
@vert:
        LDA     demo_dx
        BPL     @ax
        EOR     #$FF
        INC     A
@ax:
        CMP     #6
        BCC     @down
        SEC                     ; hold CRUISE_Y: 4 x (CRUISE_Y - y),
        LDA     #CRUISE_Y       ; within -256 .. 256
        SBC     ly_lo
        STA     u16
        LDA     #0
        SBC     ly_hi
        STA     u16+1
        ASL     u16
        ROL     u16+1
        ASL     u16
        ROL     u16+1
        LDA     u16+1
        BMI     @un
        BEQ     @thr
        SETW16  u16, $0100
        BRA     @thr
@un:
        CMP     #$FF
        BEQ     @thr
        SETW16  u16, $FF00
        BRA     @thr
@down:
        LDX     #$90
        LDA     demo_alt
        CMP     #40
        BCS     @dd
        LDX     #$50
@dd:
        STX     u16
        STZ     u16+1
; throttle: base (5 upright, 6 tilted) + (vy - wanted) / 16
@thr:
        SEC
        LDA     vy_f
        SBC     u16
        STA     t16
        LDA     vy_i
        SBC     u16+1
        STA     t16+1
        LDX     #4
        JSR     asr16
        LDA     #11
        STA     tmp1
        JSR     clamp_t16
        STA     tmp0
        LDA     #5
        LDX     tilt
        BEQ     @b
        LDA     #6
@b:
        CLC
        ADC     tmp0
        BMI     @z
        CMP     #THR_MAX+1
        BCC     @s
        LDA     #THR_MAX
        BRA     @s
@z:
        LDA     #0
@s:
        STA     thr
        RTS

; asr16 - t16 >>= X (signed)
asr16:
        LDA     t16+1
        CMP     #$80
        ROR     t16+1
        ROR     t16
        DEX
        BNE     asr16
        RTS

; clamp_t16 - A = t16 (signed) within -tmp1 .. tmp1
clamp_t16:
        LDA     t16+1
        BMI     @n
        BNE     @max
        LDA     t16
        CMP     tmp1
        BCC     @r
@max:
        LDA     tmp1
@r:
        RTS
@n:
        CMP     #$FF
        BNE     @min
        LDA     t16             ; -tmp1 <= t16?
        EOR     #$FF
        INC     A
        CMP     tmp1
        BEQ     @in
        BCS     @min
@in:
        LDA     t16
        RTS
@min:
        LDA     tmp1
        EOR     #$FF
        INC     A
        RTS

s_intro1:
        .BYTE   "FLY SUPPLIES BETWEEN THE OUTPOSTS OF THREE FRONTIER MOONS",0
s_intro2:
        .BYTE   "LAND UNDER THE GREEN BEACON: UPRIGHT, SLOWLY, BOTH FEET ON THE PAD",0
s_press:
        .BYTE   "PRESS SPACE OR FIRE TO FLY  -  ESC QUITS",0
s_demo:
        .BYTE   "- DEMO -   PRESS SPACE OR FIRE TO FLY   -   ESC QUITS",0

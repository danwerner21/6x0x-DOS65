;______________________________________________________________________________
;  title.asm - the title: intro page, attract demo, high scores, in turn
;
;  The intro: the valley under the night sky, the SKYWATCH logo (one
;  double-size sprite a letter) bobbing across the top, the aim point
;  wandering the sky and the gun firing at it on its own, and what to do
;  in the text rows.  Then a demo of a real game from wave 3, silent,
;  under the autopilot (demo_ai).  It ends when the valley falls or
;  DEMO_FRAMES pass.  Then the high score table on a text page
;  (scores.asm).  The title tune plays throughout.  Space / fire starts a
;  game from any page; ESC quits.
;______________________________________________________________________________

TITLE_FRAMES    = 12*FPS        ; the intro
DEMO_FRAMES     = 40*FPS        ; the demo, at most
DEMO_WAVE       = 3             ; the demo starts here: all three kinds
SPR_LOGO        = NSPR          ; the logo's eight letters, after the game's sprites
        .ASSERT SPR_LOGO + 8 <= 32, error, "the logo needs eight sprites"
INTRO_FIRE      = 45            ; frames between the intro's shots
INTRO_YTOP      = 30            ; the intro's aim point wanders between these
INTRO_YBOT      = 100

;----------------------------------------------------------------
; title_screen - C clear = start a game, C set = quit to DOS/65
;----------------------------------------------------------------
title_screen:
        LDA     #1
        STA     attract         ; effects silent
        LDA     #30             ; ignore a key or button still held
        STA     guard
        LDA     #SONG_TITLE
        JSR     mus_start
@intro:
        JSR     intro_show
@il:
        JSR     title_input
        BCS     @quit
        BNE     @play
        JSR     intro_step
        JSR     frame_end
        JSR     title_tick
        BNE     @il
        JSR     demo_show
@dl:
        JSR     title_input
        BCS     @quit
        BNE     @play
        JSR     demo_ai
        JSR     game_step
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
        LDA     guard
        BEQ     @k
        DEC     guard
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

;----------------------------------------------------------------
; The intro page
;----------------------------------------------------------------
intro_show:
        SETW16  title_t, TITLE_FRAMES
        STZ     hud_on
        JSR     towns_reset
        JSR     clear_objs
        STZ     dawn_d
        STZ     over_t
        STZ     gun_hurt
        STZ     reloading
        STZ     msg_t
        STZ     glow_t
        JSR     screen_init
        JSR     mode_game
        JSR     clear_text
        JSR     aim_reset
        LDA     #1
        STA     logo_on
        STA     ix_dir          ; the aim point sets off right and down
        STA     iy_dir
        LDA     #20             ; the first shot
        STA     fire_tmr
        JSR     txt_on
        TEXTAT  21, ROW_SCORE, s_tag, TC_INFO
        TEXTAT  9, ROW_INFO, s_intro, TC_DIGIT
        TEXTAT  16, ROW_MSG, s_press, TC_MSG
        TEXTAT  14, ROW_HELP, s_keys, TC_HELP
        JSR     vid_off
        JMP     pace_reset

; intro_step - the aim point wanders slowly (bouncing off the sides and
; between INTRO_YTOP and INTRO_YBOT), the gun follows it and fires every
; INTRO_FIRE frames, the magazine kept full
intro_step:
        LDA     aim_xh          ; across: turn at the sides
        BEQ     @xl
        LDA     aim_xl
        CMP     #<AIM_XMAX
        BCC     @xs
        LDA     #$FF
        STA     ix_dir
        BRA     @xs
@xl:
        LDA     aim_xl
        CMP     #AIM_XMIN+1
        BCS     @xs
        LDA     #1
        STA     ix_dir
@xs:
        LDA     ix_dir
        STA     turn_dir
        LDA     #1
        STA     turn_t
        LDA     aim_y           ; up and down, every other frame
        CMP     #INTRO_YBOT
        BCC     @y1
        LDA     #$FF
        STA     iy_dir
        BRA     @y2
@y1:
        CMP     #INTRO_YTOP+1
        BCS     @y2
        LDA     #1
        STA     iy_dir
@y2:
        LDA     frame_ctr
        AND     #1
        BNE     @ny
        LDA     iy_dir
        STA     v_dir
        LDA     #1
        STA     v_t
@ny:
        LDA     #TURN_GAP       ; always the slowest speed
        STA     aim_idle
        LDA     #MAG_SIZE
        STA     ammo
        STZ     reloading
        DEC     fire_tmr
        BNE     @g
        LDA     #INTRO_FIRE
        STA     fire_tmr
        LDA     #1
        STA     k_fire
@g:
        JSR     gun_step
        JSR     obj_step
        JSR     aim
        JMP     barrel

; logo_write - the logo's sprites (registers mapped, from video_frame):
; SKYWATCH across the top, each letter bobbing a little after the one
; before; hidden unless logo_on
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
        LDA     logo_pat,X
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

logo_wave:      .BYTE   10, 11, 12, 13, 14, 13, 12, 11
logo_pat:       .BYTE   SP_LOGOS, SP_LOGOK, SP_LOGOY, SP_LOGOW
                .BYTE   SP_LOGOA, SP_LOGOT, SP_LOGOC, SP_LOGOH

;----------------------------------------------------------------
; The demo: a real game from wave DEMO_WAVE, silent, played by demo_ai
;----------------------------------------------------------------
demo_show:
        SETW16  title_t, DEMO_FRAMES
        STZ     logo_on
        JSR     game_init
        LDA     #DEMO_WAVE-1    ; (wave_start counts it on)
        STA     wave
        JSR     txt_on          ; the demo line in place of the keys
        TEXTAT  15, ROW_HELP, s_demo, TC_HELP
        JMP     vid_off

; demo_over - Z set when the demo is done: the valley fallen (and a
; while to see it), or time up
demo_over:
        LDA     over_t
        BEQ     @t
        DEC     over_t
        BEQ     @done
@t:
        JMP     title_tick
@done:
        LDA     #0
        RTS

;----------------------------------------------------------------
; demo_ai - the autopilot, before game_step each frame (after
; read_input): it sets what the keys would.
;   The target: the lowest bomber, drone or warhead on the screen.
;   Where it will be when a shell laid as the gun is now bursts (g_fuse
;   frames on, at its present speed) is where the aim point goes: fast
;   while far off, at the slowest speed once near.  Fire when the aim
;   point is on it, with at most two shells up.
;----------------------------------------------------------------
DEMO_NEAR       = 16            ; steps: from here the aim point slows
DEMO_ON         = 3             ; steps: close enough to stop
DEMO_FIRE       = 8             ; steps: close enough to fire

demo_ai:
        STZ     da_best         ; the lowest raider -> da_slot
        LDA     #$FF
        STA     da_slot
        LDX     #NOBJ-1
@l:
        LDA     o_type,X
        CMP     #OT_BOMBER
        BEQ     @c
        CMP     #OT_DRONE
        BEQ     @c
        CMP     #OT_HEAD
        BNE     @n
@c:
        LDA     o_yh,X          ; above the top: not yet
        BNE     @n
        LDA     o_xh,X          ; off the sides: not yet
        BEQ     @in
        CMP     #1
        BNE     @n
        LDA     o_xl,X
        CMP     #<320
        BCS     @n
@in:
        LDA     o_yl,X
        CMP     da_best
        BCC     @n
        STA     da_best
        STX     da_slot
@n:
        DEX
        BPL     @l
        LDX     da_slot
        BPL     @go
        RTS
; where it will be in g_fuse frames
@go:
        LDA     o_xf,X
        STA     da_x
        LDA     o_xl,X
        STA     da_x+1
        LDA     o_xh,X
        STA     da_x+2
        LDA     o_yf,X
        STA     da_y
        LDA     o_yl,X
        STA     da_y+1
        LDA     o_yh,X
        STA     da_y+2
        LDY     #0              ; the velocities' sign bytes
        LDA     o_vxh,X
        BPL     @sx
        DEY
@sx:
        STY     da_ex
        LDY     #0
        LDA     o_vyh,X
        BPL     @sy
        DEY
@sy:
        STY     da_ey
        LDY     g_fuse
@p:
        CLC
        LDA     da_x
        ADC     o_vxl,X
        STA     da_x
        LDA     da_x+1
        ADC     o_vxh,X
        STA     da_x+1
        LDA     da_x+2
        ADC     da_ex
        STA     da_x+2
        CLC
        LDA     da_y
        ADC     o_vyl,X
        STA     da_y
        LDA     da_y+1
        ADC     o_vyh,X
        STA     da_y+1
        LDA     da_y+2
        ADC     da_ey
        STA     da_y+2
        DEY
        BNE     @p
        JSR     da_clamp
; steer
        STZ     da_far
        SEC                     ; across: da_x - aim_x
        LDA     da_x+1
        SBC     aim_xl
        STA     tmp0
        LDA     da_x+2
        SBC     aim_xh
        STA     tmp1
        LDY     #1
        LDA     tmp1
        BPL     @xp
        LDY     #$FF            ; to the left: |dx|
        SEC
        LDA     #0
        SBC     tmp0
        STA     tmp0
        LDA     #0
        SBC     tmp1
@xp:
        STA     tmp1            ; |dx| = tmp1:tmp0
        STA     da_dx           ; (the high byte: nonzero is far)
        BNE     @xf
        LDA     tmp0
        STA     da_dx
        CMP     #DEMO_ON
        BCC     @y
        CMP     #DEMO_NEAR
        BCC     @xm
@xf:
        INC     da_far
@xm:
        STY     turn_dir
        LDA     #1
        STA     turn_t
@y:
        LDA     da_y+1          ; up and down: da_y - aim_y (both < 128)
        SEC
        SBC     aim_y
        STA     da_dy
        LDY     #1
        LDA     da_dy
        BPL     @yp
        LDY     #$FF
        EOR     #$FF
        INC     A
@yp:
        STA     da_dy
        CMP     #DEMO_ON
        BCC     @sp
        CMP     #DEMO_NEAR
        BCC     @ym
        INC     da_far
@ym:
        STY     v_dir
        LDA     #1
        STA     v_t
@sp:
        LDA     da_far          ; near: the slowest speed, no overshoot
        BNE     @fire
        LDA     #TURN_GAP
        STA     aim_idle
@fire:
        LDA     da_far
        BNE     @r
        LDA     da_dx
        CMP     #DEMO_FIRE
        BCS     @r
        LDA     da_dy
        CMP     #DEMO_FIRE
        BCS     @r
        LDA     n_shells
        CMP     #2
        BCS     @r
        LDA     #1
        STA     k_fire
@r:
        RTS

; da_clamp - the target (da_x+1/+2, da_y+1/+2) kept to where the aim
; point can go
da_clamp:
        LDA     da_x+2
        BMI     @xlo
        BEQ     @x0
        CMP     #1
        BNE     @xhi
        LDA     da_x+1
        CMP     #<(AIM_XMAX+1)
        BCC     @y
@xhi:
        LDA     #<AIM_XMAX
        STA     da_x+1
        LDA     #>AIM_XMAX
        STA     da_x+2
        BRA     @y
@x0:
        LDA     da_x+1
        CMP     #AIM_XMIN
        BCS     @y
@xlo:
        LDA     #AIM_XMIN
        STA     da_x+1
        STZ     da_x+2
@y:
        LDA     da_y+2
        BNE     @ylo            ; (above the top)
        LDA     da_y+1
        CMP     #AIM_YMIN
        BCC     @ylo
        CMP     #AIM_YMAX+1
        BCC     @r
        LDA     #AIM_YMAX
        STA     da_y+1
        RTS
@ylo:
        LDA     #AIM_YMIN
        STA     da_y+1
@r:
        RTS
        .ASSERT AIM_XMAX >= 256 && AIM_XMAX < 512, error, "da_clamp: AIM_XMAX's high byte is 1"
        .ASSERT AIM_YMAX < 128, error, "demo_ai: y differences fit a signed byte"

s_intro:        .BYTE   "THE SHELL BURSTS AT THE MARKER - CATCH THE RAIDERS IN ITS FLAK",0
s_press:        .BYTE   "PRESS SPACE OR FIRE TO MAN THE GUN  -  ESC QUITS",0
s_demo:         .BYTE   "- DEMO -   PRESS SPACE OR FIRE TO MAN THE GUN   -   ESC QUITS    ",0

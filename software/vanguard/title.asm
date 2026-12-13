;______________________________________________________________________________
;  title.asm - the title: intro page, attract demo, high scores, in turn
;
;  The intro: both panels, the Vanguard circling slowly by the depot with
;  the stars swinging past, the VANGUARD logo (one double-size sprite a
;  letter) bobbing across the top, and what to do in the text rows.
;  Then a demo of a real game, silent, under the autopilot (demo_ai): the
;  frontier map opens, the cursor moves up to B3 and the Vanguard jumps
;  there, then it hunts the raiders.  It ends when the sector is clear,
;  the Vanguard is lost or DEMO_FRAMES pass.  Then the high score table on
;  a text page (scores.asm).  The title tune plays throughout.  Space /
;  T / fire starts a game from any page; ESC quits.
;______________________________________________________________________________

TITLE_FRAMES    = 12*FPS        ; the intro
DEMO_FRAMES     = 45*FPS        ; the demo, at most
SPR_LOGO        = NSPR          ; the logo's eight letters, after the game's sprites
        .ASSERT SPR_LOGO + 8 <= 32, error, "the logo needs eight sprites"
DEMO_SECT       = 9             ; B3: the demo jumps here
DEMO_RAIDERS    = 3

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
        STZ     demo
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

; title_scene - the card in its game mode, the panels drawn, nothing in
; the sector, the Vanguard in the middle heading north, text rows clear
title_scene:
        STZ     hud_on
        STZ     demo
        JSR     screen_init
        JSR     mode_game
        JSR     clear_objs
        STZ     p_dead
        STZ     p_spd
        STZ     jump_t
        STZ     beam_t
        STZ     hit_t
        RTS

;----------------------------------------------------------------
; The intro page
;----------------------------------------------------------------
intro_show:
        SETW16  title_t, TITLE_FRAMES
        JSR     title_scene
        LDA     #OT_DEPOT       ; the depot, ahead as the Vanguard comes round
        JSR     place_station
        LDA     #1
        STA     logo_on
        JSR     txt_on
        TEXTAT  11, ROW_SCORE, s_intro1, TC_DIGIT
        TEXTAT  2, ROW_INFO, s_intro2, TC_DIGIT
        TEXTAT  18, ROW_MSG, s_press, TC_MSG
        TEXTAT  3, ROW_HELP, s_help, TC_HELP
        JSR     vid_off
        JMP     pace_reset

; intro_step - the Vanguard turns slowly and drifts ahead
intro_step:
        INC     o_h+PL
        LDX     #PL
        LDA     #2
        STA     mk
        LDA     o_h+PL
        JSR     set_vel
        JSR     move
        JMP     view

; logo_write - the logo's sprites (registers mapped, from video_frame):
; VANGUARD across the top, each letter bobbing a little after the one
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
logo_pat:       .BYTE   SP_LOGOV, SP_LOGOA, SP_LOGON, SP_LOGOG
                .BYTE   SP_LOGOU, SP_LOGOA, SP_LOGOR, SP_LOGOD

;----------------------------------------------------------------
; The demo: a real game, silent, flown by demo_ai
;----------------------------------------------------------------
demo_show:
        SETW16  title_t, DEMO_FRAMES
        JSR     title_scene
        LDA     #1
        STA     demo
        STZ     logo_on
        STZ     score
        STZ     score+1
        STZ     score+2
        STZ     p_mode
        LDA     #START_SHIPS
        STA     ships
        LDA     #TORP_START
        STA     torps
        JSR     ship_reset
        JSR     frontier_start
        LDA     #DEMO_RAIDERS   ; something to fight in B3
        STA     sec_raid+DEMO_SECT
        JSR     hud_static      ; (attract: the demo line on row 23)
        LDA     #1              ; the map open
        STA     map_on
        STA     map_redraw
        JSR     map_say
        STZ     demo_t
        STZ     demo_wait
        JMP     pace_reset

; demo_over - Z set when the demo is done: the Vanguard lost, the sector
; clear (and a moment to see it), or time up
demo_over:
        LDA     p_dead
        BEQ     @alive
        DEC     p_dead          ; the wreck, then done
        BEQ     @done
        BRA     @t
@alive:
        LDA     demo_t
        CMP     #DEMO_JUMP+40
        BCC     @t
        LDA     n_darts
        ORA     jump_t
        BNE     @t
        INC     demo_wait
        LDA     demo_wait
        CMP     #3*FPS
        BCS     @done
@t:
        JMP     title_tick
@done:
        LDA     #0
        RTS

;----------------------------------------------------------------
; demo_ai - the autopilot, before game_step each frame (after
; read_input): it sets what the keys would.
;   The first seconds: the map is open; the cursor moves up a sector
;   (DEMO_UP) and J is pressed (DEMO_JUMP).
;   Then: the nearest raider.  Turn toward it, gently once nearly on it;
;   speed by how far it is; the beam when it is on the crosshair and in
;   range (with energy to spare), a torpedo at a Wedge.
;----------------------------------------------------------------
DEMO_UP         = 40            ; frames
DEMO_JUMP       = 80
        .ASSERT DEMO_JUMP+40 < 256, error, "demo_t is a byte"

demo_ai:
        LDA     demo_t          ; frames, up to 255
        CMP     #255
        BEQ     @t
        INC     demo_t
@t:
        LDA     demo_t
        CMP     #DEMO_UP
        BNE     @a1
        DEC     cur_dy
        RTS
@a1:
        CMP     #DEMO_JUMP
        BNE     @a2
        LDA     #1
        STA     k_jump
        RTS
@a2:
        BCC     @r              ; (still on the map)
        LDA     jump_t
        ORA     p_dead
        BNE     @r
; the nearest raider -> da_slot
        LDA     #$FF
        STA     da_best
        STA     da_slot
        LDX     #NOBJ-1
@l:
        LDY     o_type,X
        LDA     t_flags,Y
        AND     #TF_RAIDER
        BEQ     @n
        JSR     rel_p
        JSR     rel4
        JSR     cheb4
        CMP     da_best
        BCS     @n
        STA     da_best
        STX     da_slot
@n:
        DEX
        BPL     @l
        LDX     da_slot
        BPL     @go
        LDA     #$81            ; none: cruise at speed 1
        STA     in_spd
@r:
        RTS
; turn toward it
@go:
        JSR     rel_p
        JSR     rel4
        LDA     pdx
        STA     at_dx
        LDA     pdy
        STA     at_dy
        JSR     bearing
        SEC
        SBC     o_h+PL
        STA     da_d            ; signed: + to the right
        JSR     abs8
        STA     da_ad
        CMP     #3
        BCC     @spd            ; on it
        LDY     #1
        LDA     da_d
        BPL     @tr
        LDY     #$FF
@tr:
        STY     turn_dir
        LDA     #1
        STA     turn_t
        LDA     da_ad
        CMP     #20
        BCS     @spd
        LDA     #TURN_GAP       ; nearly on it: start slowly each frame
        STA     turn_idle
; speed: 3 far off, 2 nearer, 1 close
@spd:
        LDY     #$83
        LDA     da_best
        CMP     #40
        BCS     @s
        DEY
        CMP     #15
        BCS     @s
        DEY
@s:
        STY     in_spd
; weapons: on the crosshair and in range
        LDA     o_vis,X
        BEQ     @x
        LDA     o_fu,X
        CMP     #BEAM_RANGE
        BCS     @x
        LDA     o_qx,X
        JSR     abs8
        CMP     #BEAM_WIDTH
        BCS     @x
        LDA     energy
        CMP     #60
        BCC     @tp
        LDA     #1
        STA     k_beam
@tp:
        LDA     o_type,X
        CMP     #OT_WEDGE
        BNE     @x
        LDA     #1
        STA     k_torp
@x:
        RTS

s_intro1:       .BYTE   "COMMAND THE PATROL CRUISER VANGUARD AND HOLD THE FRONTIER",0
s_intro2:       .BYTE   "GUARD FOUR OUTPOSTS - JUMP TO MEET THE RAIDERS - DOCK AT THE DEPOT TO REPAIR",0
s_press:        .BYTE   "PRESS SPACE OR FIRE TO LAUNCH  -  ESC QUITS",0
s_demo:         .BYTE   "- DEMO -   PRESS SPACE OR FIRE TO LAUNCH   -   ESC QUITS",0

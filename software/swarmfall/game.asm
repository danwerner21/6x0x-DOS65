;______________________________________________________________________________
;  game.asm - title, game flow, the ship, input, scoring, frame pacing
;______________________________________________________________________________

;----------------------------------------------------------------
; play_game - one game, back to the title at the end or on ESC
;----------------------------------------------------------------
play_game:
        STZ     attract
        LDA     #SONG_START     ; (replaces the title tune)
        JSR     mus_start
        LDA     #1
        STA     in_game
        STZ     score
        STZ     score+1
        STZ     score+2
        LDA     #3
        STA     lives
        LDA     #$01            ; first extra ship at 10000
        STA     next_life
        STZ     lvl
        LDA     #1
        STA     wave_bcd
        STZ     wave_type
        STZ     stars_hold
        STZ     hive_on
        STZ     kb_t
        JSR     draw_stars      ; (the intro may be on screen)
        JSR     clear_text
        JSR     txt_on
        TEXTAT  4, ROW_HELP, s_help, TC_HELP
        JSR     vid_off
        JSR     wave_setup
        JSR     ship_spawn
@loop:
        JSR     read_input
        LDA     k_quit
        BNE     @abort
        LDA     k_pause
        BEQ     @run
        JSR     pause_game
        LDA     k_quit
        BNE     @abort
@run:
        JSR     world_step
        JSR     frame_end
; the wave is cleared (once any lost ship has been dealt with)
        LDA     ship_dead
        BNE     @dead
        LDA     hive_on         ; (the hive wave ends when the hive goes)
        BNE     @loop
        LDA     bugs_left
        BNE     @loop
        JSR     wave_next
        BRA     @loop
; lost ship: when the explosion is over and the air is clear, next ship
@dead:
        LDA     death_t
        BNE     @loop
        LDA     divers
        BNE     @loop
        LDX     #NSTING-1
@st:
        LDA     ostate+O_STING,X
        BNE     @loop
        DEX
        BPL     @st
        LDA     lives
        BEQ     @over
        JSR     ship_spawn
        BRA     @loop
@over:
        JMP     game_over
@abort:
        JSR     snd_stop
        JMP     keep_high

; world_step - one frame of play
world_step:
        LDA     ready_t
        BEQ     @go
        DEC     ready_t
        BNE     @go
        JSR     clear_message
@go:
        JSR     ship_update
        JSR     shot_update
        JSR     form_update
        JSR     bugs_update
        JSR     dive_sched
        JSR     hive_update
        JSR     stings_update
        JSR     shards_update
        JSR     collide
        JMP     timers

; timers - explosions, shield, the lost ship, falling stars
timers:
        JSR     bursts_update
; shield: up, then recharging
        LDA     shield_t
        BEQ     @cd
        DEC     shield_t
        BNE     @disp
        SETW16  shield_cd, SHIELD_RECHARGE
        BRA     @disp
@cd:
        LDA     shield_cd
        ORA     shield_cd+1
        BEQ     @disp
        LDA     shield_cd
        BNE     @c1
        DEC     shield_cd+1
@c1:
        DEC     shield_cd
@disp:
        LDX     #1              ; 1 active, 2 recharging, 0 ready
        LDA     shield_t
        BNE     @d
        INX
        LDA     shield_cd
        ORA     shield_cd+1
        BNE     @d
        LDX     #0
@d:
        CPX     sh_disp
        BEQ     @death
        STX     sh_disp
        LDA     #1
        STA     hud_dirty
@death:
        LDA     death_t
        BEQ     @stars
        DEC     death_t
; stars: one step down every STAR_DIV frames; they stall after a big blast
@stars:
        LDA     hive_on         ; the hive moves the picture itself
        BEQ     @nh
        JMP     hive_scroll
@nh:
        LDA     stars_hold      ; the intro page: still stars
        BNE     @r
        LDA     stutter_t
        BEQ     @fall
        DEC     stutter_t
        RTS
@fall:
        DEC     star_div
        BPL     @r
        LDA     #STAR_DIV-1
        STA     star_div
        LDA     scroll_y        ; picture down = scroll Y down
        BNE     @dn
        LDA     #SCROLL_ROWS
@dn:
        DEC     A
        STA     scroll_y
@r:
        RTS

;----------------------------------------------------------------
; Waves
;----------------------------------------------------------------
wave_next:
        STZ     drone_on
        LDA     #SFX_CLEAR
        JSR     sfx_play
        LDA     #<s_clear
        LDY     #>s_clear
        LDX     #34
        JSR     message
        LDA     #120            ; let the last explosions finish
        STA     wf_n
@w:
        JSR     read_input
        JSR     world_step
        JSR     frame_end
        DEC     wf_n
        BNE     @w
        SED
        CLC
        LDA     wave_bcd
        ADC     #1
        STA     wave_bcd
        CLD
        LDA     lvl
        CMP     #NUM_LEVELS-1
        BCS     @top
        INC     lvl
@top:
        LDA     wave_type       ; the next kind of wave
        INC     A
        CMP     #NWAVETYPES
        BCC     @wt
        LDA     #0
@wt:
        STA     wave_type
        JSR     wave_setup
        LDA     #1
        STA     hud_dirty
        STA     drone_on
        LDA     #90
        STA     ready_t
        LDX     wave_type       ; announce it
        LDA     wname_lo,X
        LDY     wname_hi,X
        PHA
        LDA     wname_col,X
        TAX
        PLA
        JMP     message

wname_lo:       .BYTE   <s_wswarm, <s_wstorm, <s_wqueens, <s_whive
wname_hi:       .BYTE   >s_wswarm, >s_wstorm, >s_wqueens, >s_whive
wname_col:      .BYTE   35, 34, 33, 36

; game_over - the swarm carries on a moment, then back to the title
game_over:
        STZ     drone_on
        LDA     #SONG_OVER
        JSR     mus_start
        LDA     #<s_over
        LDY     #>s_over
        LDX     #35
        JSR     message
        LDA     #180
        STA     wf_n
@w:
        JSR     read_input
        JSR     world_step
        JSR     frame_end
        DEC     wf_n
        BNE     @w
        JSR     snd_stop
        JMP     keep_high       ; (scores.asm: a place in the table?)

; pause_game - P again goes on, ESC quits (k_quit stays set)
pause_game:
        LDA     drone_on
        PHA
        STZ     drone_on
        STZ     sfx_on
        STZ     boom_on
        STZ     mus_on
        LDA     #<s_paused
        LDY     #>s_paused
        LDX     #27
        JSR     message
@w:
        JSR     frame_end
        JSR     read_input
        LDA     k_quit
        BNE     @out
        LDA     k_pause
        BEQ     @w
@out:
        JSR     clear_message
        PLA
        STA     drone_on
        JMP     pace_reset

;----------------------------------------------------------------
; The ship
;----------------------------------------------------------------
ship_spawn:
        SETW16  ship_x, SHIP_X0
        STZ     ship_dead
        LDA     #1
        STA     ship_vis
        STA     drone_on
        STA     hud_dirty
        STZ     shot_on
        STZ     shield_t
        STZ     shield_cd
        STZ     shield_cd+1
        STZ     mv_dir
        LDA     #90
        STA     ready_t
        LDA     #SFX_READY
        JSR     sfx_play
        LDA     #<s_ready
        LDY     #>s_ready
        LDX     #37
        JMP     message

ship_update:
        LDA     ship_dead
        BEQ     @go
        RTS
@go:
        LDA     mv_dir
        BEQ     @shield
        BMI     @left
        CLC
        LDA     ship_x
        ADC     #SHIP_SPD
        STA     ship_x
        LDA     ship_x+1
        ADC     #0
        STA     ship_x+1
        LDA     ship_x          ; past the right edge?
        CMP     #<(SHIP_XMAX+1)
        LDA     ship_x+1
        SBC     #>(SHIP_XMAX+1)
        BCC     @shield
        SETW16  ship_x, SHIP_XMAX
        BRA     @shield
@left:
        SEC
        LDA     ship_x
        SBC     #SHIP_SPD
        STA     ship_x
        LDA     ship_x+1
        SBC     #0
        STA     ship_x+1
        BMI     @lclamp
        BNE     @shield
        LDA     ship_x
        CMP     #SHIP_XMIN
        BCS     @shield
@lclamp:
        SETW16  ship_x, SHIP_XMIN
@shield:
        LDA     k_shield
        BEQ     @fire
        LDA     shield_t
        ORA     shield_cd
        ORA     shield_cd+1
        BNE     @fire
        LDA     #SHIELD_FRAMES
        STA     shield_t
        LDA     #SFX_SHIELD
        JSR     sfx_play
@fire:
        LDA     k_fire
        BEQ     @r
        LDA     shot_on         ; one shot at a time, none behind the shield
        ORA     shield_t
        ORA     ready_t
        BNE     @r
        LDA     #1
        STA     shot_on
        LDA     ship_x
        STA     shot_x
        LDA     ship_x+1
        STA     shot_x+1
        LDA     #SHIP_Y-6
        STA     shot_y
        LDA     #SFX_SHOT
        JMP     sfx_play
@r:
        RTS

shot_update:
        LDA     shot_on
        BEQ     @r
        LDA     shot_y
        CMP     #SHOT_SPD
        BCC     @off
        SBC     #SHOT_SPD
        STA     shot_y
        JSR     shot_hits
        BCS     @off
        LDA     hive_on
        BEQ     @r
        JSR     shot_hive
        BCC     @r
@off:
        STZ     shot_on
@r:
        RTS

; ship_hit - the ship is lost
ship_hit:
        LDA     #1
        STA     ship_dead
        STA     hud_dirty
        STZ     ship_vis
        STZ     shot_on
        STZ     shield_t
        STZ     drone_on
        DEC     lives
        LDA     #DEATH_FRAMES
        STA     death_t
        LDA     #8
        STA     flash_t
        LDA     #45
        STA     stutter_t
        LDA     ship_x
        STA     t16
        LDA     ship_x+1
        STA     t16+1
        LDA     #SHIP_Y
        STA     u16
        STZ     u16+1
        LDA     #1
        JMP     explode_at

;----------------------------------------------------------------
; Scoring.  add_score: Y = entry of sc_tab (3-byte BCD, low first).
; Extra ships at 10000, then every 20000 (LIFE_STEP, BCD ten thousands),
; up to LIVES_MAX ships in all.
;----------------------------------------------------------------
LIFE_STEP       = $02
LIVES_MAX       = 7

SC_MITE         = 0             ; 30, diving 60
SC_HORNET       = 2             ; 50, diving 100
SC_QUEEN        = 4             ; 150, diving 400
SC_COMB         = 6             ; 10 a hive comb cell
SC_ARMOR        = 7             ; 30 an armour cell
SC_CORE         = 8             ; 2000 the hive's core

sc_tab:
        .BYTE   $30,$00,$00, $60,$00,$00, $50,$00,$00, $00,$01,$00
        .BYTE   $50,$01,$00, $00,$04,$00
        .BYTE   $10,$00,$00, $30,$00,$00, $00,$20,$00

add_score:
        LDA     attract
        BNE     @r
        TYA
        STA     tmp0
        ASL     A
        ADC     tmp0
        TAX
        SED
        CLC
        LDA     score
        ADC     sc_tab,X
        STA     score
        LDA     score+1
        ADC     sc_tab+1,X
        STA     score+1
        LDA     score+2
        ADC     sc_tab+2,X
        STA     score+2
        CLD
        LDA     #1
        STA     hud_dirty
        LDA     score+2         ; ten thousands (BCD) at the next extra ship?
        CMP     next_life
        BCC     @r
        SED                     ; the one after: 20000 on
        CLC
        LDA     next_life
        ADC     #LIFE_STEP
        CLD
        BCS     @r              ; (past 990000: no more)
        STA     next_life
        LDA     lives
        CMP     #LIVES_MAX
        BCS     @r              ; full up (the HUD shows 6 spares)
        INC     lives
        LDA     #SFX_LIFE
        JMP     sfx_play
@r:
        RTS

;----------------------------------------------------------------
; Input.  The keyboard gives no key-up, only key presses and their
; autorepeat, so a left / right key moves the ship for KB_HOLD frames
; and each repeat of it keeps it going: hold the key and the ship
; moves, let go and it stops a moment later.  A joystick steers
; directly while the stick is pushed.  Up or fire 2 raises the shield.
;----------------------------------------------------------------
KB_HOLD         = 9             ; frames a key press (or repeat) moves the ship

read_input:
        STZ     k_fire
        STZ     k_shield
        STZ     k_start
        STZ     k_pause
        STZ     k_quit
        FARCALL FC_CHRIN
        CMP     #$FF
        BEQ     @joy
        JSR     key_map
@joy:
        LDA     #$0E
        JSR     psgrd
        TYA
        EOR     #$FF            ; 1 = pressed
        AND     #$3F
        STA     tmp0
        AND     #$10
        BEQ     @f2
        LDA     #1
        STA     k_fire
@f2:
        LDA     tmp0
        AND     #$21            ; fire 2 or up
        BEQ     @lr
        LDA     #1
        STA     k_shield
@lr:
        LDA     tmp0            ; stick pushed left or right: it steers
        AND     #$04
        BEQ     @rt
        LDA     #$FF
        BRA     @stick
@rt:
        LDA     tmp0
        AND     #$08
        BEQ     @keys
        LDA     #$01
@stick:
        STA     mv_dir
        STZ     kb_t
        RTS
@keys:
        LDA     kb_t            ; else the keyboard, while its time lasts
        BEQ     @still
        DEC     kb_t
        LDA     kb_dir
        STA     mv_dir
        RTS
@still:
        STZ     mv_dir
        RTS

key_map:
        LDX     #KEYS_N-1
@l:
        CMP     keys_code,X
        BEQ     @hit
        DEX
        BPL     @l
        RTS
@hit:
        LDA     keys_act,X
        BEQ     @stop
        CMP     #$FF            ; $FF is left, not a flag ($80-$84)
        BEQ     @move
        CMP     #$80
        BCS     @flag
@move:
        STA     kb_dir          ; $FF left, $01 right: move for a while
        LDA     #KB_HOLD
        STA     kb_t
        RTS
@stop:
        STZ     kb_t            ; down: stop now
        RTS
@flag:
        AND     #$7F
        TAX
        LDA     #1
        STA     k_fire,X        ; k_fire k_shield k_start k_pause k_quit
        RTS

keys_code:
        .BYTE   $F8, 'A', 'a', $F9, 'D', 'd', $F7, 'S', 's'
        .BYTE   $F6, 'W', 'w', ' ', $0D, 'P', 'p', $1B
KEYS_N = * - keys_code
keys_act:
        .BYTE   $FF, $FF, $FF, $01, $01, $01, $00, $00, $00
        .BYTE   $81, $81, $81, $80, $82, $83, $83, $84

;----------------------------------------------------------------
; Frames.  frame_end: looks -> card, sound, then pace to 60 Hz.
;----------------------------------------------------------------
frame_end:
        JSR     objs_look
        JSR     video_frame
        JSR     snd_tick
        INC     frame_ctr
        JMP     pace

;----------------------------------------------------------------
; Pacing (from Bit Sweeper).  There is no frame interrupt, so each frame
; ends with a busy wait of wait16 units (~73 cycles each).  The RTC's
; seconds tick tells how many frames really fit in a second; wait16 is
; nudged until that is 60.  pace_reset skips the next measurement.
;----------------------------------------------------------------
WAIT_START      = 300
WAIT_MAX        = 600

pace:
        JSR     pace_wait
        LDX     #0
        FARCALL FC_RTCREAD      ; -> Y seconds
        INC     pace_frames
        CPY     pace_sec
        BEQ     @r
        STY     pace_sec
        LDA     pace_ok
        BEQ     @first
        LDA     pace_frames
        CMP     #40
        BCC     @first          ; a hiccup, not a real second
        CMP     #91
        BCS     @first
        SEC
        SBC     #60             ; frames too many (+) or too few (-)
        STA     tmp0
        LDA     #0
        BIT     tmp0
        BPL     @pos
        LDA     #$FF
@pos:
        STA     tmp1
        ASL     tmp0            ; x4
        ROL     tmp1
        ASL     tmp0
        ROL     tmp1
        CLC
        LDA     wait16
        ADC     tmp0
        STA     wait16
        LDA     wait16+1
        ADC     tmp1
        STA     wait16+1
        BPL     @max
        STZ     wait16          ; below 0
        STZ     wait16+1
        BRA     @first
@max:
        CMP     #>WAIT_MAX
        BCC     @first
        BNE     @clamp
        LDA     wait16
        CMP     #<WAIT_MAX
        BCC     @first
@clamp:
        SETW16  wait16, WAIT_MAX
@first:
        LDA     #1
        STA     pace_ok
        STZ     pace_frames
@r:
        RTS

pace_reset:
        STZ     pace_ok
        RTS

pace_wait:
        LDA     wait16
        STA     cnt
        LDA     wait16+1
        STA     cnt+1
@w:
        LDA     cnt
        ORA     cnt+1
        BEQ     @r
        LDY     #10
@d:
        DEY
        BNE     @d
        LDA     cnt
        BNE     @n
        DEC     cnt+1
@n:
        DEC     cnt
        BRA     @w
@r:
        RTS

;----------------------------------------------------------------
; Difficulty by wave (index lvl 0-7; later waves repeat the last)
;----------------------------------------------------------------
lv_gap:         .BYTE   110, 95, 85, 75, 66, 58, 50, 44         ; frames between dives
lv_maxd:        .BYTE   2,   2,  3,  3,  3,  4,  4,  5          ; bugs out at once
lv_dvi:         .BYTE   1,   1,  1,  1,  2,  2,  2,  2          ; top dive speed
lv_dvf:         .BYTE   $80, $A0, $C0, $E0, $00, $20, $40, $80
lv_svi:         .BYTE   2,   2,  2,  2,  2,  2,  2,  3          ; stinger speed
lv_svf:         .BYTE   $00, $20, $40, $60, $80, $A0, $C0, $00
lv_fire:        .BYTE   50,  45, 40, 35, 30, 26, 22, 18         ; stinger gap (+0-63)

;----------------------------------------------------------------
; Strings
;----------------------------------------------------------------
s_press:        .BYTE   "PRESS SPACE OR FIRE TO START",0
s_help:         .BYTE   "HOLD LEFT/RIGHT TO MOVE   UP SHIELD   SPACE FIRE   P PAUSE   ESC QUIT",0
s_ready:        .BYTE   "READY",0
s_clear:        .BYTE   "WAVE CLEARED",0
s_wswarm:       .BYTE   "THE SWARM",0
s_wstorm:       .BYTE   "HORNET STORM",0
s_wqueens:      .BYTE   "QUEEN'S GUARD",0
s_whive:        .BYTE   "THE HIVE",0
s_over:         .BYTE   "GAME  OVER",0
s_paused:       .BYTE   "PAUSED - PRESS P TO GO ON",0

;______________________________________________________________________________
;  game.asm - title, game flow, input, timers, scoring, frame pacing
;______________________________________________________________________________

;----------------------------------------------------------------
; play_game - one game, back to the title at the end or on ESC
;----------------------------------------------------------------
play_game:
        STZ     score
        STZ     score+1
        STZ     score+2
        LDA     #3
        STA     lives
        STZ     life_given
        STZ     lvl
        STZ     board
        LDA     #1
        STA     level_bcd
        STA     first_life
        STZ     hist_n
@level:
        JSR     maze_reset
@life:
        JSR     reset_actors
        JSR     ready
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
        JSR     robot_update
        JSR     bonus_check
        JSR     targets_prep
        JSR     viruses_update
        JSR     check_hits
        BNE     @lost
        LDA     bits_left
        ORA     bits_left+1
        BEQ     @clear
        JSR     game_timers
        JSR     frame_end
        BRA     @loop
@lost:
        JSR     lose_life
        LDA     lives
        BNE     @life
        JMP     game_over
@clear:
        JSR     level_clear
        BRA     @level
@abort:
        JMP     snd_stop

; ready - cast shown, "READY", the jingle on a new game
ready:
        STZ     hide_all
        STZ     hide_robot
        STZ     robot_dying
        STZ     hum_on
        LDA     #<s_ready
        LDY     #>s_ready
        LDX     #37
        JSR     message
        LDA     #100
        LDY     first_life
        BEQ     @w
        STZ     first_life
        LDA     #SONG_START
        JSR     mus_start
        LDA     #170
@w:
        JSR     wait_frames
        JSR     clear_message
        LDA     #HUM_NORMAL
        JSR     hum_set
        LDA     #1
        STA     hum_on
        JMP     pace_reset

; lose_life - freeze, the viruses vanish, the robot shorts out
lose_life:
        STZ     hum_on
        STZ     bonus_t
        STZ     bonus_t+1
        LDA     #40
        JSR     wait_frames
        LDA     #1
        STA     hide_all
        STZ     pop_t
        LDA     #SFX_DIE
        JSR     sfx_play
        LDX     #0
@frame:
        PHX
        LDA     die_pats,X
        STA     robot_dying
        LDA     #14
        JSR     wait_frames
        PLX
        INX
        CPX     #4
        BNE     @frame
        STZ     robot_dying
        LDA     #1
        STA     hide_robot
        LDA     #40
        JSR     wait_frames
        DEC     lives
        LDA     #1
        STA     hud_dirty
        RTS

die_pats:
        .BYTE   SP_DIE1, SP_DIE2, SP_DIE3, SP_DIE4

game_over:
        JSR     snd_stop
        LDA     #SONG_OVER
        JSR     mus_start
        LDA     #<s_over
        LDY     #>s_over
        LDX     #35
        JSR     message
        LDA     #180
        JSR     wait_frames
        JMP     clear_message

; level_clear - freeze, the traces flash, on to the next level
level_clear:
        STZ     hum_on
        STZ     bonus_t
        STZ     bonus_t+1
        LDA     #50
        JSR     wait_frames
        LDA     #1
        STA     hide_all
        LDA     #SONG_CLEAR
        JSR     mus_start
        LDA     #4
        STA     flash_n         ; (not tmp3: the music driver uses it)
@flash:
        LDA     #1
        STA     pal_flash
        LDA     #8
        JSR     wait_frames
        LDA     #2
        STA     pal_flash
        LDA     #8
        JSR     wait_frames
        DEC     flash_n
        BNE     @flash
        LDA     #1
        STA     hide_robot
@tune:
        LDA     #1              ; let the fanfare finish
        JSR     wait_frames
        LDA     mus_on
        BNE     @tune
        LDA     #20
        JSR     wait_frames
        LDA     lvl
        CMP     #NUM_LEVELS-1
        BCS     @top
        INC     lvl
@top:
        SED
        CLC
        LDA     level_bcd
        ADC     #1
        STA     level_bcd
        CLD
; a new board every two levels (3, 5, 7...: odd in BCD = odd), then round again
        AND     #1
        BEQ     @same
        LDA     board
        INC     A
        CMP     #NBOARDS
        BCC     @nb
        LDA     #0
@nb:
        STA     board
@same:
        LDA     #1
        STA     hud_dirty
        RTS

; pause_game - P again goes on, ESC quits (k_quit stays set)
pause_game:
        LDA     hum_on
        PHA
        STZ     hum_on
        STZ     sfx_on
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
        STA     hum_on
        JMP     pace_reset

;----------------------------------------------------------------
; Board and cast set-up
;----------------------------------------------------------------
; maze_reset - the current board (board) afresh, in its trace colours
maze_reset:
        LDX     board
        LDA     board_lo,X
        STA     strp
        LDA     board_hi,X
        STA     strp+1
        LDA     brd_dots_lo,X
        STA     bits_left
        LDA     brd_dots_hi,X
        STA     bits_left+1
        SETW16  ptr, maze
        SETW16  cnt, MAZE_SIZE
        JSR     memcpy
        STZ     dq_n
        STZ     rush
        LDA     #2              ; the board's trace colours
        STA     pal_flash
        JSR     draw_maze
        LDA     #1
        STA     hud_dirty
        JMP     pace_reset

reset_actors:
        LDX     #ACT_ROBOT
@a:
        LDA     st_xlo,X
        STA     ax_lo,X
        LDA     st_xhi,X
        STA     ax_hi,X
        LDA     st_y,X
        STA     ay,X
        LDA     st_dir,X
        STA     adir,X
        STZ     aacc,X
        DEX
        BPL     @a
        LDX     #NVIRUS-1
@v:
        LDA     st_state,X
        STA     vstate,X
        STZ     vfright,X
        STZ     vrev,X
        STZ     vhide,X
        DEX
        BPL     @v
; release timers for this level (4-frame units)
        LDY     lvl
        STZ     vrel
        LDA     lv_rel1,Y
        STA     vrel+1
        LDA     lv_rel2,Y
        STA     vrel+2
        LDA     lv_rel3,Y
        STA     vrel+3
; speeds
        LDA     lv_rspd,Y
        STA     robot_spd
        LDA     lv_vspd,Y
        STA     vspd
        LDA     lv_vspd_fr,Y
        STA     vspd_fr
        LDA     lv_vspd_tun,Y
        STA     vspd_tun
        LDA     #DIR_LEFT
        STA     want
        STZ     robot_anim
        STZ     robot_moving
        STZ     robot_dying
        STZ     fright_t
        STZ     fright_t+1
        STZ     eat_chain
        STZ     pop_t
        STZ     bonus_t
        STZ     bonus_t+1
        STZ     mode_idx
        STZ     mode_sub
        JSR     load_mode
        JMP     actors_look

;                 virus 0   1      2       3      robot
st_xlo:
        .BYTE   <BAY_X, <136,  <BAY_X, <176,  <ROBOT_X
st_xhi:
        .BYTE   >BAY_X, >136,  >BAY_X, >176,  >ROBOT_X
st_y:
        .BYTE   DOOR_Y, BAY_Y, BAY_Y,  BAY_Y, ROBOT_Y
st_dir:
        .BYTE   DIR_LEFT, DIR_UP, DIR_DOWN, DIR_UP, DIR_LEFT
st_state:
        .BYTE   VS_ACTIVE, VS_BAY, VS_BAY, VS_BAY

; load_mode - mode_left / mode_inf from the schedule entry mode_idx
load_mode:
        LDY     mode_idx
        LDA     lvl
        BNE     @b
        LDA     mode_tab1,Y
        BRA     @s
@b:
        LDA     mode_tab2,Y
@s:
        STA     mode_left
        STZ     mode_inf
        BNE     @r
        INC     mode_inf        ; 0 = chase from now on
@r:
        RTS

; scatter / chase seconds, alternating, scatter first; 0 = for ever
mode_tab1:
        .BYTE   6, 18, 6, 18, 4, 24, 4, 0
mode_tab2:
        .BYTE   5, 20, 5, 20, 3, 30, 1, 0

;----------------------------------------------------------------
; Level tables (index lvl 0-7; later levels repeat the last)
;----------------------------------------------------------------
lv_rspd:
        .BYTE   64, 70, 70, 72, 76, 76, 78, 80
lv_rspd_fr:
        .BYTE   72, 76, 76, 78, 80, 80, 82, 82
lv_vspd:
        .BYTE   58, 64, 66, 68, 72, 74, 76, 78
lv_vspd_fr:
        .BYTE   36, 40, 40, 42, 44, 44, 46, 46
lv_vspd_tun:
        .BYTE   30, 32, 32, 34, 36, 36, 38, 40
lv_fright:
        .BYTE   6,  5,  4,  4,  3,  2,  2,  1
lv_rel1:
        .BYTE   15, 10, 8,  5,  5,  4,  4,  3
lv_rel2:
        .BYTE   60, 45, 35, 25, 25, 20, 20, 15
lv_rel3:
        .BYTE   105,80, 60, 45, 45, 35, 35, 25
; bonus item: 0 resistor, 1 diode, 2 chip, 3 memory stick, 4 gold CPU
lv_item:
        .BYTE   0,  1,  2,  2,  3,  3,  4,  4

;----------------------------------------------------------------
; game_timers - once per playing frame
;----------------------------------------------------------------
game_timers:
; score pop-up and bonus item time out
        LDA     pop_t
        BEQ     @np
        DEC     pop_t
@np:
        LDA     bonus_t
        ORA     bonus_t+1
        BEQ     @nb
        LDA     bonus_t
        BNE     @b1
        DEC     bonus_t+1
@b1:
        DEC     bonus_t
@nb:
; quarantine count-down (the scatter/chase clock stops meanwhile)
        LDA     fright_t
        ORA     fright_t+1
        BEQ     @mode
        LDA     fright_t
        BNE     @f1
        DEC     fright_t+1
@f1:
        DEC     fright_t
        LDA     fright_t
        ORA     fright_t+1
        BNE     @rel
        LDX     #NVIRUS-1
@cure:
        STZ     vfright,X
        DEX
        BPL     @cure
        BRA     @rel
@mode:
        LDA     mode_inf
        BNE     @rel
        INC     mode_sub
        LDA     mode_sub
        CMP     #60
        BCC     @rel
        STZ     mode_sub
        DEC     mode_left
        BNE     @rel
        INC     mode_idx
        JSR     load_mode
        LDX     #NVIRUS-1
@turn:
        LDA     vstate,X
        CMP     #VS_ACTIVE
        BNE     @t
        LDA     #1
        STA     vrev,X
@t:
        DEX
        BPL     @turn
; release from the bay every 4th frame
@rel:
        LDA     frame_ctr
        AND     #3
        BNE     @spd
        LDX     #NVIRUS-1
@r:
        LDA     vstate,X
        CMP     #VS_BAY
        BNE     @rn
        LDA     vrel,X
        BEQ     @go
        DEC     vrel,X
        BNE     @rn
@go:
        LDA     #VS_LEAVE
        STA     vstate,X
@rn:
        DEX
        BPL     @r
; robot speed and the hum follow the quarantine
@spd:
        LDY     lvl
        LDA     lv_rspd,Y
        LDX     fright_t
        BNE     @fr
        LDX     fright_t+1
        BEQ     @sp
@fr:
        LDA     lv_rspd_fr,Y
@sp:
        STA     robot_spd
; the end-of-board rush (virus_speed adds to the chase speed)
        STZ     rush
        LDA     bits_left+1
        BNE     @rz
        LDA     bits_left
        CMP     #RUSH1_BITS+1
        BCS     @rz
        INC     rush
        CMP     #RUSH2_BITS+1
        BCS     @rz
        INC     rush
@rz:
        LDA     #HUM_EYES
        LDX     #NVIRUS-1
@eyes:
        LDY     vstate,X
        CPY     #VS_EATEN
        BCS     @hum
        DEX
        BPL     @eyes
        LDA     #HUM_SCARED
        LDX     fright_t
        BNE     @hum
        LDX     fright_t+1
        BNE     @hum
        LDA     #HUM_NORMAL
        LDX     rush
        BEQ     @hum
        TXA
        CLC
        ADC     #HUM_RUSH1-1
@hum:
        JSR     hum_set
; capacitors blink
        LDA     frame_ctr
        AND     #15
        BNE     @done
        LDA     blink
        EOR     #1
        STA     blink
        LDA     board           ; this board's 4 capacitors: board*4+3 .. board*4
        ASL     A
        ASL     A
        ORA     #3
        TAX
@cap:
        PHX
        LDA     pow_cx,X
        LDY     pow_cy,X
        JSR     cell_at
        CMP     #C_POWER
        BNE     @cn
        LDA     #C_POWER
        LDY     blink
        BEQ     @q
        LDA     #C_EMPTY
@q:
        JSR     queue_cell
@cn:
        PLX
        TXA
        AND     #3
        BEQ     @done
        DEX
        BRA     @cap
@done:
        RTS

;----------------------------------------------------------------
; Scoring.  add_score: Y = entry of sc_tab (3-byte BCD, low first).
; One extra robot at 10000.
;----------------------------------------------------------------
SC_BIT          = 0
SC_POWER        = 1
SC_CATCH        = 2             ; 2-5: 250, 500, 1000, 2000
SC_BONUS        = 6             ; 6-10: 100, 300, 500, 1000, 2000

sc_tab:
        .BYTE   $10, $00, $00   ; 10
        .BYTE   $50, $00, $00   ; 50
        .BYTE   $50, $02, $00   ; 250
        .BYTE   $00, $05, $00   ; 500
        .BYTE   $00, $10, $00   ; 1000
        .BYTE   $00, $20, $00   ; 2000
        .BYTE   $00, $01, $00   ; 100   bonus items
        .BYTE   $00, $03, $00   ; 300
        .BYTE   $00, $05, $00   ; 500
        .BYTE   $00, $10, $00   ; 1000
        .BYTE   $00, $20, $00   ; 2000

add_score:
        LDA     demo_mode       ; the demo scores nothing
        BEQ     @go
        RTS
@go:
        STY     tmp0
        TYA
        ASL     A
        ADC     tmp0
        TAY
        SED
        CLC
        LDA     score
        ADC     sc_tab,Y
        STA     score
        LDA     score+1
        ADC     sc_tab+1,Y
        STA     score+1
        LDA     score+2
        ADC     sc_tab+2,Y
        STA     score+2
        CLD
        LDA     #1
        STA     hud_dirty
; extra robot
        LDA     life_given
        BNE     @hi
        LDA     score+2
        BEQ     @hi
        INC     life_given
        INC     lives
        LDA     #SFX_LIFE
        JSR     sfx_play
; high score
@hi:
        LDA     score+2
        CMP     hiscore+2
        BCC     @r
        BNE     @new
        LDA     score+1
        CMP     hiscore+1
        BCC     @r
        BNE     @new
        LDA     score
        CMP     hiscore
        BCC     @r
@new:
        LDA     score
        STA     hiscore
        LDA     score+1
        STA     hiscore+1
        LDA     score+2
        STA     hiscore+2
@r:
        RTS

;----------------------------------------------------------------
; Input.  Arrow keys ($F6-$F9 from the video keyboard), WASD or
; joystick 1 set "want"; the robot keeps going until told otherwise.
; Space / Enter / fire = start, P = pause, ESC = quit.
;----------------------------------------------------------------
read_input:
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
        AND     #$30
        BEQ     @nf
        LDA     #1
        STA     k_start
@nf:
        LDA     tmp0
        AND     #$03
        STA     tmp1            ; up / down
        LDA     tmp0
        AND     #$0C
        STA     tmp2            ; left / right
        ORA     tmp1
        BEQ     @r
        LDA     tmp1
        BEQ     @horiz
        LDA     tmp2
        BEQ     @vert
; diagonal: take the axis the robot is not moving on (helps cornering)
        LDA     adir+ACT_ROBOT
        AND     #1
        BEQ     @horiz          ; moving up/down: turn sideways
@vert:
        LDA     #DIR_UP
        LDX     tmp1
        CPX     #1
        BEQ     @set
        LDA     #DIR_DOWN
        BRA     @set
@horiz:
        LDA     #DIR_LEFT
        LDX     tmp2
        CPX     #4
        BEQ     @set
        LDA     #DIR_RIGHT
@set:
        STA     want
@r:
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
        BMI     @flag
        STA     want
        RTS
@flag:
        AND     #$7F
        TAX
        LDA     #1
        STA     k_start,X       ; k_start, k_pause, k_quit in that order
        RTS

keys_code:
        .BYTE   $F6, $F8, $F7, $F9
        .BYTE   'W', 'A', 'S', 'D', 'w', 'a', 's', 'd'
        .BYTE   ' ', $0D, 'P', 'p', $1B
KEYS_N          = * - keys_code
keys_act:
        .BYTE   DIR_UP, DIR_LEFT, DIR_DOWN, DIR_RIGHT
        .BYTE   DIR_UP, DIR_LEFT, DIR_DOWN, DIR_RIGHT
        .BYTE   DIR_UP, DIR_LEFT, DIR_DOWN, DIR_RIGHT
        .BYTE   $80, $80, $81, $81, $82

;----------------------------------------------------------------
; Frames.  frame_end: looks -> card, sound, then pace to 60 Hz.
;----------------------------------------------------------------
frame_end:
        JSR     actors_look
        JSR     video_frame
        JSR     snd_tick
        INC     frame_ctr
        JMP     pace

; wait_frames - A frames with nothing moving
wait_frames:
        STA     wf_n
@l:
        JSR     frame_end
        DEC     wf_n
        BNE     @l
        RTS

;----------------------------------------------------------------
; Pacing.  There is no frame interrupt, so each frame ends with a busy
; wait of wait16 units (~73 cycles each).  The RTC's seconds tick
; tells how many frames really fit in a second; wait16 is nudged until
; that is 60.  pace_reset skips the next measurement (after slow work
; such as drawing the whole board).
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
; Strings
;----------------------------------------------------------------
s_press:
        .BYTE   "PRESS SPACE OR FIRE TO START",0
s_help:
        .BYTE   "ARROWS, WASD OR JOYSTICK TO STEER     P PAUSE     ESC QUIT",0
s_ready:
        .BYTE   "READY!",0
s_over:
        .BYTE   "GAME  OVER",0
s_paused:
        .BYTE   "PAUSED - PRESS P TO GO ON",0

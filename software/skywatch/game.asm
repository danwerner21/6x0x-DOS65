;______________________________________________________________________________
;  game.asm - a game, waves and nights, input, pacing
;______________________________________________________________________________

; aim_reset - the aim point in the middle of the sky, the gun laid on it
aim_reset:
        SETW16  aim_xl, AIM_X0
        .ASSERT aim_xh = aim_xl+1, error, "aim_xl, aim_xh in a row"
        STZ     aim_xf
        LDA     #AIM_YSTART
        STA     aim_y
        STZ     aim_yf
        STZ     turn_t
        STZ     v_t
        LDA     #$FF
        STA     aim_idle
        JMP     lay

; towns_reset - the battery's towns whole
towns_reset:
        LDX     #NTOWNS-1
@l:
        LDA     #TOWN_HP
        STA     town_hp,X
        STZ     town_dirty,X
        DEX
        BPL     @l
        LDA     #NTOWNS
        STA     towns_up
        RTS

;----------------------------------------------------------------
; play_game - one game: waves until every town is ruined (or ESC), then
; the high score table
;----------------------------------------------------------------
play_game:
        JSR     game_init
        LDA     #SONG_START
        JSR     mus_start
@l:
        JSR     read_input
        LDA     k_quit
        BNE     @end
        LDA     k_pause
        BEQ     @s
        JSR     pause_game
        LDA     k_quit
        BNE     @end
@s:
        JSR     game_step
        JSR     frame_end
        LDA     over_t          ; the valley has fallen: a while, then out
        BEQ     @l
        DEC     over_t
        BNE     @l
@end:
        JSR     snd_stop
        STZ     hud_on
        JMP     keep_high

; game_init - a new game (and the demo's): score, gun, towns, the
; screen, the instruments; the first wave soon
game_init:
        STZ     score
        STZ     score+1
        STZ     score+2
        STZ     wave
        STZ     level
        STZ     w_bomb
        STZ     w_drone
        STZ     w_head
        STZ     gun_hurt
        STZ     reloading
        STZ     hum_vol
        LDA     #MAG_SIZE
        STA     ammo
        STZ     fire_cd
        JSR     aim_reset
        STZ     glow_t
        STZ     msg_t
        STZ     over_t
        STZ     dawn_d
        LDA     #45             ; the first wave soon
        STA     gap_t
        JSR     towns_reset
        JSR     clear_objs
        JSR     screen_init
        JSR     mode_game
        JSR     clear_text
        JSR     hud_static
        LDA     #1
        STA     hud_on
        JMP     pace_reset

; game_step - one frame of play
game_step:
        LDA     over_t
        BNE     @sky            ; (over: no more aiming or raids)
        JSR     gun_step
        JSR     wave_tick
@sky:
        JSR     obj_step
        JSR     aim
        JSR     barrel
        JSR     towns_tick
        JMP     msg_tick

;----------------------------------------------------------------
; towns_tick - draw any town hit since the last frame; count those
; standing; none: the game is over
;----------------------------------------------------------------
towns_tick:
        STZ     towns_up
        LDX     #NTOWNS-1
@l:
        LDA     town_dirty,X
        BEQ     @c
        STZ     town_dirty,X
        PHX
        JSR     town_draw
        PLX
@c:
        LDA     town_hp,X
        BEQ     @n
        INC     towns_up
@n:
        DEX
        BPL     @l
        LDA     towns_up
        BNE     @r
        LDA     over_t
        BNE     @r
        LDA     #4*FPS
        STA     over_t
        LDA     #TC_BAD
        STA     msg_color
        LDA     #<s_fallen
        LDY     #>s_fallen
        JSR     say
        STZ     msg_t           ; (it stays)
        LDA     attract
        BNE     @r
        LDA     #SONG_OVER
        JMP     mus_start
@r:
        RTS

;----------------------------------------------------------------
; Waves.  Wave n: 3 + n bombers (at most 15); from wave 2, n - 1 drones
; (at most 8); from wave 3, 2(n - 2) warheads (at most 10).  No more than
; 2 + n/2 bombers and drones (at most 5) in the sky at once, and
; MAX_HEADS warheads; one every 90 - 5n frames (at least 30), of a kind
; picked at random.  A wave is beaten when the last is gone and every
; bomb has fallen: 200 for each town standing.  Every WAVES_NIGHT waves
; the night ends: dawn, 500 for each town standing, damaged towns mended
; a step, and the next night begins dark.
;----------------------------------------------------------------
wave_tick:
        LDA     gap_t           ; between waves
        BEQ     @on
        DEC     gap_t
        BNE     @r
        JMP     wave_start
@on:
        LDA     w_bomb
        ORA     w_drone
        ORA     w_head
        BEQ     @idle
        DEC     spawn_t
        BNE     @r
        LDA     #10             ; (full: try again soon)
        STA     spawn_t
@pick:
        JSR     rand            ; 1 a bomber, 2 a drone, 3 a warhead
        AND     #3
        BEQ     @pick
        TAX
        LDA     w_bomb-1,X
        BEQ     @pick
        STX     w_kind
        CPX     #3
        BEQ     @hd
        CLC
        LDA     n_bombers
        ADC     n_drones
        CMP     w_max
        BCS     @r
        CPX     #2
        BEQ     @dr
        JSR     spawn_bomber
        BRA     @sp
@dr:
        JSR     spawn_drone
        BRA     @sp
@hd:
        LDA     n_heads
        CMP     #MAX_HEADS
        BCS     @r
        JSR     spawn_head
@sp:
        BCS     @r
        LDX     w_kind
        DEC     w_bomb-1,X
        LDA     w_gap
        STA     spawn_t
@r:
        RTS
@idle:
        LDA     n_bombers
        ORA     n_drones
        ORA     n_bombs
        ORA     n_heads
        BNE     @r
        JMP     wave_end

wave_start:
        INC     wave
        LDA     wave            ; how hard (objects.asm): the wave, at most 24
        CMP     #24
        BCC     @lv
        LDA     #24
@lv:
        STA     level
        JSR     night_pos       ; a new night: dark again
        BNE     @sky
        STZ     dawn_d
        LDA     #1
        STA     pal_dirty
@sky:
        LDA     wave            ; bombers: 3 + n, at most 15
        CMP     #12
        BCC     @n
        LDA     #12
@n:
        CLC
        ADC     #3
        STA     w_bomb
        LDA     wave            ; drones: n - 1, at most 8
        DEC     A
        CMP     #8
        BCC     @d
        LDA     #8
@d:
        STA     w_drone
        LDA     wave            ; warheads: 2(n - 2), at most 10
        SEC
        SBC     #2
        BCS     @h
        LDA     #0
@h:
        ASL     A
        CMP     #10
        BCC     @h1
        LDA     #10
@h1:
        STA     w_head
        LDA     wave            ; 2 + n/2, at most 5
        LSR     A
        CLC
        ADC     #2
        CMP     #5
        BCC     @m
        LDA     #5
@m:
        STA     w_max
        LDA     wave            ; 90 - 5n, at least 30
        CMP     #12
        BCC     @g
        LDA     #12
@g:
        STA     tmp0
        ASL     A
        ASL     A
        ADC     tmp0
        STA     tmp0
        SEC
        LDA     #90
        SBC     tmp0
        STA     w_gap
        LDA     #FPS            ; the first a second after the warning
        STA     spawn_t
        LDA     #SFX_ALERT
        JSR     sfx_play
; "NIGHT n - WAVE n - RAIDERS INBOUND" (the night's first) or "WAVE n - ..."
        JSR     mb_start
        JSR     night_pos
        BNE     @wv
        LDA     #<s_night
        LDY     #>s_night
        JSR     mb_str
        JSR     night_num
        JSR     mb_dec
        LDA     #<s_dash
        LDY     #>s_dash
        JSR     mb_str
@wv:
        LDA     #<s_wave
        LDY     #>s_wave
        JSR     mb_str
        LDA     wave
        JSR     mb_dec
        LDA     #<s_inbound
        LDY     #>s_inbound
        JSR     mb_str
        JMP     mb_say

; wave_end - 200 for each town standing; at the night's end, dawn
wave_end:
        JSR     night_pos       ; the night's last wave?
        CMP     #WAVES_NIGHT-1
        BEQ     dawn
        LDA     #SFX_WAVE
        JSR     sfx_play
        LDX     #NTOWNS-1
@l:
        LDA     town_hp,X
        BEQ     @n
        LDA     #$02            ; 200 a town standing
        JSR     add_score
@n:
        DEX
        BPL     @l
        JSR     night_sky       ; the sky lightens toward the dawn
        LDA     #TC_GOOD
        STA     msg_color
        LDA     #<s_clear
        LDY     #>s_clear
        JSR     say
        LDA     #WAVE_GAP
        STA     gap_t
        RTS

; dawn - the night survived: 500 for each town standing, damaged ones
; mended a step, the sky light; a longer gap before the next night
dawn:
        LDA     #SFX_WAVE
        JSR     sfx_play
        LDX     #NTOWNS-1
@l:
        LDA     town_hp,X
        BEQ     @n
        LDA     #$05            ; 500 a town standing
        JSR     add_score
        LDA     town_hp,X
        CMP     #TOWN_HP
        BCS     @n
        INC     town_hp,X
        LDA     #1
        STA     town_dirty,X
@n:
        DEX
        BPL     @l
        LDA     #8
        STA     dawn_d
        LDA     #1
        STA     pal_dirty
        LDA     #TC_GOOD
        STA     msg_color
        JSR     mb_start
        LDA     #<s_dawn
        LDY     #>s_dawn
        JSR     mb_str
        JSR     night_num
        JSR     mb_dec
        LDA     #<s_held
        LDY     #>s_held
        JSR     mb_str
        JSR     mb_say
        LDA     #3*FPS
        STA     msg_t
        LDA     #WAVE_GAP*2
        STA     gap_t
        LDA     attract         ; (the demo keeps the title's tune)
        BNE     @r
        LDA     #SONG_DAWN
        JMP     mus_start
@r:
        RTS

; night_pos - the wave's place in its night (0 .. WAVES_NIGHT-1) -> A,
; flags set
night_pos:
        LDA     wave
        DEC     A
@l:
        CMP     #WAVES_NIGHT
        BCC     @r
        SBC     #WAVES_NIGHT
        BRA     @l
@r:
        CMP     #0
        RTS

; night_num - the night (from 1) -> A
night_num:
        LDA     wave
        DEC     A
        LDX     #1
@l:
        CMP     #WAVES_NIGHT
        BCC     @r
        SBC     #WAVES_NIGHT
        INX
        BRA     @l
@r:
        TXA
        RTS

; night_sky - after wave k of a night the sky is dawn_sky(k) light
night_sky:
        JSR     night_pos
        TAX
        LDA     dawn_sky,X
        STA     dawn_d
        LDA     #1
        STA     pal_dirty
        RTS
dawn_sky:
        .BYTE   1, 3, 5, 8
        .ASSERT WAVES_NIGHT = 4, error, "dawn_sky: one a wave"

;----------------------------------------------------------------
; Messages built in msg_buf
;----------------------------------------------------------------
mb_start:
        STZ     mb_len
        STZ     msg_buf
        RTS

; mb_str - string A/Y (lo/hi) onto the message
mb_str:
        STA     strp
        STY     strp+1
        LDY     #0
        LDX     mb_len
@l:
        LDA     (strp),Y
        STA     msg_buf,X
        BEQ     @e
        INX
        INY
        BRA     @l
@e:
        STX     mb_len
        RTS

; mb_dec - A (0-99) onto the message
mb_dec:
        LDX     mb_len
        JSR     dec_buf
        STZ     msg_buf,X
        STX     mb_len
        RTS

mb_say:
        LDA     #<msg_buf
        LDY     #>msg_buf
        JMP     say

; dec_buf - A (0-99) as decimal into msg_buf at X (no leading zero);
; X moves past it
dec_buf:
        LDY     #0
@t:
        CMP     #10
        BCC     @u
        SBC     #10
        INY
        BRA     @t
@u:
        PHA
        TYA
        BEQ     @o
        ORA     #'0'
        STA     msg_buf,X
        INX
@o:
        PLA
        ORA     #'0'
        STA     msg_buf,X
        INX
        RTS

;----------------------------------------------------------------
; say - message A/Y (lo/hi) centred on the message row; it goes away
; after MSG_FRAMES (msg_t)
;----------------------------------------------------------------
say:
        STA     strp
        STY     strp+1
        LDY     #0
@n:
        LDA     (strp),Y
        BEQ     @e
        INY
        BRA     @n
@e:
        STY     tmp0
        SEC
        LDA     #80
        SBC     tmp0
        LSR     A
        TAX
        LDA     strp
        LDY     strp+1
        JSR     message
        LDA     #MSG_FRAMES
        STA     msg_t
        RTS

msg_tick:
        LDA     msg_t
        BEQ     @r
        DEC     msg_t
        BNE     @r
        JMP     clear_message
@r:
        RTS

; pause_game - P again goes on, ESC quits (k_quit stays set)
pause_game:
        LDA     #1
        STA     paused
        JSR     snd_stop
        LDA     #<s_paused
        LDY     #>s_paused
        JSR     say
        STZ     msg_t
@w:
        JSR     frame_end
        JSR     read_input
        LDA     k_quit
        BNE     @out
        LDA     k_pause
        BEQ     @w
@out:
        STZ     paused
        JSR     clear_message
        JMP     pace_reset

;----------------------------------------------------------------
; read_input - the keys found since the last frame, and the joystick
; (PSG port A).  The keyboard sends no key-up, only repeats: an arrow
; moves the aim point for KEY_TURN frames; the stick moves it while held.
; Button 1 fires while held; button 2 (or R) reloads.
;----------------------------------------------------------------
read_input:
        STZ     k_fire
        STZ     k_reload
        STZ     k_start
        STZ     k_pause
        STZ     k_quit
        JSR     poll_key        ; anything still waiting
        JSR     poll_key
        STZ     kq_i            ; every key since the last frame
@kq:
        LDX     kq_i
        CPX     kq_n
        BCS     @kqd
        LDA     kq,X
        JSR     key_map
        INC     kq_i
        BRA     @kq
@kqd:
        STZ     kq_n
        LDA     #$0E
        JSR     psgrd
        TYA
        EOR     #$FF            ; 1 = pressed
        AND     #$3F
        STA     jy
        AND     #$10            ; button 1: fire while held
        BEQ     @b2
        LDA     #1
        STA     k_fire
        LDA     joy_prev
        AND     #$10
        BNE     @b2
        LDA     #1
        STA     k_start
@b2:
        LDA     jy              ; button 2: reload as it goes down
        AND     #$20
        BEQ     @lr
        LDA     joy_prev
        AND     #$20
        BNE     @lr
        LDA     #1
        STA     k_reload
        STA     k_start
@lr:
        LDA     jy
        AND     #$0C
        BEQ     @ud
        LDX     #$FF
        AND     #$04
        BNE     @td
        LDX     #1
@td:
        STX     turn_dir
        LDA     turn_t
        BNE     @ud
        LDA     #1
        STA     turn_t
@ud:
        LDA     jy              ; up / down: the aim point while held
        AND     #$03
        BEQ     @done
        LDX     #$FF            ; (bit 0: up)
        LSR     A
        BCS     @vd
        LDX     #1
@vd:
        STX     v_dir
        LDA     v_t
        BNE     @done
        LDA     #1
        STA     v_t
@done:
        LDA     jy
        STA     joy_prev
        RTS

; key_map - one key: A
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
        ASL     A
        TAX
        JMP     (key_jmp,X)

key_jmp:
        .WORD   @left, @right, @up, @down, @fire, @pause, @quit, @reload
@reload:
        LDA     #1
        STA     k_reload
        RTS
@left:
        LDA     #$FF
        BRA     @turn
@right:
        LDA     #1
@turn:
        STA     turn_dir
        LDA     #KEY_TURN
        STA     turn_t
        LDA     #1              ; (any arrow starts from the title)
        STA     k_start
        RTS
@up:
        LDA     #$FF
        BRA     @vert
@down:
        LDA     #1
@vert:
        STA     v_dir
        LDA     #KEY_TURN
        STA     v_t
        RTS
@fire:
        LDA     #1
        STA     k_fire
        STA     k_start
        RTS
@pause:
        LDA     #1
        STA     k_pause
        RTS
@quit:
        LDA     #1
        STA     k_quit
        RTS

keys_code:
        .BYTE   $F8, 'A', 'a', $F9, 'D', 'd', $F6, 'W', 'w', $F7, 'S', 's'
        .BYTE   ' ', $0D, 'P', 'p', $1B, 'R', 'r'
KEYS_N          = * - keys_code
keys_act:
        .BYTE   0, 0, 0, 1, 1, 1, 2, 2, 2, 3, 3, 3
        .BYTE   4, 4, 5, 5, 6, 7, 7

;----------------------------------------------------------------
; Frames.  frame_end: card, sound, then pace to FPS.
;----------------------------------------------------------------
frame_end:
        JSR     video_frame
        JSR     snd_tick
        INC     frame_ctr
        JMP     pace

;----------------------------------------------------------------
; Pacing (from Swarmfall).  There is no frame interrupt, so each frame
; ends with a busy wait of wait16 units (~73 cycles each).  The RTC's
; seconds tick tells how many frames really fit in a second; wait16 is
; nudged until that is FPS.  pace_reset skips the next measurement.
;----------------------------------------------------------------
WAIT_START      = 500
WAIT_MAX        = 1200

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
        CMP     #FPS*2/3
        BCC     @first          ; a hiccup, not a real second
        CMP     #FPS*3/2+1
        BCS     @first
        SEC
        SBC     #FPS            ; frames too many (+) or too few (-)
        STA     tmp0
        LDA     #0
        BIT     tmp0
        BPL     @pos
        LDA     #$FF
@pos:
        STA     tmp1
        ASL     tmp0            ; x8
        ROL     tmp1
        ASL     tmp0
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
        STA     pw_cnt
        LDA     wait16+1
        STA     pw_cnt+1
@w:
        LDA     pw_cnt
        ORA     pw_cnt+1
        BEQ     @r
        LDA     pw_cnt          ; every 8th unit: the keyboard
        AND     #7
        BNE     @dl
        JSR     poll_key
@dl:
        LDY     #10
@d:
        DEY
        BNE     @d
        LDA     pw_cnt
        BNE     @n
        DEC     pw_cnt+1
@n:
        DEC     pw_cnt
        BRA     @w
@r:
        RTS

;----------------------------------------------------------------
; The keyboard.  The firmware has no buffer: FARCALL 20 decodes one
; byte from the keyboard controller each call, and an arrow key is two
; bytes (three to let go), so poll_key is called all through the
; frame's idle wait (and by read_input), keeping what it finds in kq.
;----------------------------------------------------------------
KQ_SIZE         = 8

poll_key:
        PHX
        PHY
        FARCALL FC_CHRIN
        CMP     #$FF
        BEQ     @r
        LDX     kq_n
        CPX     #KQ_SIZE
        BCS     @r              ; (full: dropped)
        STA     kq,X
        INC     kq_n
@r:
        PLY
        PLX
        RTS

; rand - xorshift16 -> A (and seed).  Keeps X and Y.
rand:
        LDA     seed+1
        LSR     A
        LDA     seed
        ROR     A
        EOR     seed+1
        STA     seed+1
        ROR     A
        EOR     seed
        STA     seed
        EOR     seed+1
        STA     seed+1
        RTS

;----------------------------------------------------------------
; Strings
;----------------------------------------------------------------
s_tag:
        .BYTE   "ONE GUN, FOUR TOWNS, AND A LONG NIGHT",0
s_night:
        .BYTE   "NIGHT ",0
s_dash:
        .BYTE   " - ",0
s_wave:
        .BYTE   "WAVE ",0
s_inbound:
        .BYTE   " - RAIDERS INBOUND",0
s_clear:
        .BYTE   "WAVE BEATEN - 200 FOR EACH TOWN STANDING",0
s_dawn:
        .BYTE   "DAWN - NIGHT ",0
s_held:
        .BYTE   " HELD - 500 A TOWN, DAMAGE MENDED",0
s_gunhit:
        .BYTE   "THE GUN IS HIT - REPAIRING",0
s_ready:
        .BYTE   "THE GUN IS READY",0
s_fallen:
        .BYTE   "THE VALLEY HAS FALLEN - GAME OVER",0
s_paused:
        .BYTE   "PAUSED - PRESS P TO GO ON",0

;______________________________________________________________________________
;  game.asm - the play loop, the Vanguard, input, pacing
;______________________________________________________________________________

;----------------------------------------------------------------
; play_game - one game, until the last ship or the last outpost is
; lost, or ESC; then a score that makes the table is entered
;----------------------------------------------------------------
play_game:
        STZ     attract
        STZ     demo
        STZ     logo_on
        JSR     screen_init
        JSR     mode_game
        JSR     clear_objs
        STZ     p_mode
        STZ     score
        STZ     score+1
        STZ     score+2
        LDA     #START_SHIPS
        STA     ships
        LDA     #TORP_START
        STA     torps
        JSR     ship_reset
        JSR     frontier_start
        JSR     hud_static
        LDA     #SONG_START
        JSR     mus_start
        JSR     pace_reset
@loop:
        JSR     read_input
        LDA     k_quit
        BNE     @quitj
        LDA     k_pause
        BEQ     @g
        JSR     pause_game
        LDA     k_quit
        BEQ     @g
@quitj:
        JMP     @quit
@g:
        JSR     game_step
        JSR     frame_end
        LDA     fallen
        BNE     @fall
        LDA     p_dead
        BEQ     @loop
        DEC     p_dead
        BNE     @loop
        DEC     ships           ; the wreck is gone: the next ship, if any
        BEQ     @over
        JSR     ship_reset
        LDA     #<s_ready
        LDY     #>s_ready
        JSR     say
        LDA     #SFX_READY
        JSR     sfx_play
        BRA     @loop
@fall:
        LDA     #<s_fallen
        LDY     #>s_fallen
        BRA     @end
@over:
        LDA     #<s_over
        LDY     #>s_over
@end:
        PHA
        LDA     #TC_BAD
        STA     msg_color
        PLA
        JSR     say
        LDA     #SONG_OVER
        JSR     mus_start
        LDA     #4*FPS
        STA     guard
@w:
        JSR     read_input
        JSR     objects_step
        JSR     view
        JSR     frame_end
        DEC     guard
        BNE     @w
@quit:
        JSR     snd_stop
        JMP     keep_high

; game_step - one frame of play (the game and the demo): the map and
; jumps (alive, not mid-jump), the Vanguard, everything else, the view,
; the frontier, the message row
game_step:
        LDA     p_dead
        ORA     jump_t
        BNE     @ps
        JSR     map_step
@ps:
        JSR     player_step
        JSR     objects_step
        JSR     view
        JSR     beam_check
        JSR     dock_check
        JSR     sector_check
        JSR     jump_tick
        JSR     frontier_tick
        JMP     msg_tick

; clear_objs - no raiders or shots; the Vanguard in the middle, north
clear_objs:
        LDX     #NOBJ-1
@c:
        STZ     o_type,X
        DEX
        BPL     @c
        STZ     n_darts
        LDX     #PL
        JSR     stop_obj
        STZ     o_xf+PL
        STZ     o_yf+PL
        STZ     o_xl+PL
        STZ     o_yl+PL
        LDA     #2
        STA     o_xh+PL
        STA     o_yh+PL
        STZ     o_h+PL
        RTS

; ship_reset - a fresh ship: shields, hull and energy full, stopped, and
; the raiders' bolts gone
ship_reset:
        LDA     #SHIELD_FULL
        STA     shields
        LDA     #HULL_FULL
        STA     hull
        LDA     #ENERGY_FULL
        STA     energy
        STZ     p_spd
        STZ     p_dead
        STZ     beam_cd
        STZ     torp_cd
        STZ     turn_t
        STZ     turn_last
        STZ     beam_fire
        STZ     sh_wait
        LDX     #NOBJ-1
@b:
        LDA     o_type,X
        CMP     #OT_BOLT
        BNE     @n
        STZ     o_type,X
@n:
        DEX
        BPL     @b
        RTS

;----------------------------------------------------------------
; player_step - one frame of the Vanguard: turn, speed, weapons, drive,
; energy into the shields
;----------------------------------------------------------------
player_step:
        LDA     p_dead
        BEQ     @live
        LDX     #PL
        JMP     stop_obj
@live:
        LDA     turn_t          ; turning: slowly at first, faster as it
        BNE     @turning        ; is held (a tap is a few degrees)
        LDA     turn_idle
        CMP     #TURN_GAP
        BCS     @spd
        INC     turn_idle
        BRA     @spd
@turning:
        DEC     turn_t
        LDA     turn_dir
        CMP     turn_last
        BNE     @slow           ; the other way: start slowly
        LDA     turn_idle
        CMP     #TURN_GAP
        BCC     @ramp           ; still the same turn
@slow:
        LDA     turn_dir
        STA     turn_last
        SETW16  turn_v, TURN_MIN
        BRA     @apply
@ramp:
        CLC
        LDA     turn_v
        ADC     #<TURN_ACC
        STA     turn_v
        LDA     turn_v+1
        ADC     #>TURN_ACC
        STA     turn_v+1
        CMP     #>TURN_MAX
        BCC     @apply
        SETW16  turn_v, TURN_MAX
@apply:
        STZ     turn_idle
        LDA     turn_dir
        BMI     @tl
        CLC
        LDA     p_hf
        ADC     turn_v
        STA     p_hf
        LDA     o_h+PL
        ADC     turn_v+1
        STA     o_h+PL
        BRA     @spd
@tl:
        SEC
        LDA     p_hf
        SBC     turn_v
        STA     p_hf
        LDA     o_h+PL
        SBC     turn_v+1
        STA     o_h+PL
@spd:
        LDA     in_spd
        BEQ     @wpn
        CMP     #1
        BEQ     @up
        CMP     #$FF
        BEQ     @dn
        AND     #$0F            ; $80-$84: keys 0-4
        BRA     @set
@up:
        LDA     p_spd
        CMP     #SPEED_MAX
        BCS     @wpn
        INC     A
        BRA     @set
@dn:
        LDA     p_spd
        BEQ     @wpn
        DEC     A
@set:
        CMP     p_spd
        BEQ     @wpn
        STA     p_spd
        LDA     #SFX_CLICK
        JSR     sfx_play
@wpn:
        LDA     beam_cd
        BEQ     @b0
        DEC     beam_cd
@b0:
        LDA     torp_cd
        BEQ     @t0
        DEC     torp_cd
@t0:
        LDA     k_beam
        BEQ     @nb
        JSR     fire_beam
@nb:
        LDA     k_power
        BEQ     @np
        JSR     power_next
@np:
        LDA     k_torp
        BEQ     @mv
        JSR     fire_torp
@mv:
        LDX     #PL
        LDY     p_spd
        LDA     spd_k,Y
        STA     mk
        LDA     o_h+PL
        JSR     set_vel
        JSR     move
        LDA     frame_ctr       ; energy: +1 every other frame
        LSR     A
        BCS     @sh
        LDA     energy
        CMP     #ENERGY_FULL
        BCS     @sh
        INC     energy
@sh:
        LDA     sh_wait         ; no shield recharge for a while after a hit
        BEQ     @sr
        DEC     sh_wait
        RTS
@sr:
        LDY     p_mode          ; shields: +1 for 2 energy, every 8th frame
        LDA     frame_ctr       ; (power to the shields: every 4th;
        AND     pm_mask,Y       ; to the weapons: hardly ever)
        BNE     @r
        LDA     shields
        CMP     #SHIELD_FULL
        BCS     @r
        LDA     energy
        CMP     #40
        BCC     @r
        SBC     #2
        STA     energy
        INC     shields
@r:
        RTS

spd_k:          .BYTE   0, 2, 3, 5, 6
        .ASSERT SPEED_MAX = 4, error, "spd_k has five speeds"

fire_beam:
        LDA     beam_cd
        BNE     @r
        LDY     p_mode
        LDA     pm_wait,Y
        STA     beam_cd
        LDA     pm_dmg,Y
        STA     beam_dmg
        LDA     energy
        CMP     pm_cost,Y
        BCC     @low
        SBC     pm_cost,Y
        STA     energy
        LDA     #BEAM_FRAMES
        STA     beam_t
        LDA     #1
        STA     beam_fire
        LDA     #SFX_BEAM
        JMP     sfx_play
@low:
        LDA     #SFX_EMPTY
        JMP     sfx_play
@r:
        RTS

; power_next - E: balanced -> shields -> weapons -> balanced
power_next:
        LDA     p_mode
        INC     A
        CMP     #NMODES
        BCC     @s
        LDA     #0
@s:
        STA     p_mode
        TAY
        LDA     pm_say_lo,Y
        PHA
        LDA     pm_say_hi,Y
        TAY
        PLA
        JSR     say
        LDA     #SFX_POWER
        JMP     sfx_play

; by power mode:  balanced, shields, weapons
pm_cost:        .BYTE   BEAM_COST, BEAM_COST+8, BEAM_COST-6     ; beam energy
pm_wait:        .BYTE   BEAM_WAIT, BEAM_WAIT+3, BEAM_WAIT-2     ; frames between
pm_dmg:         .BYTE   1, 1, 2                                 ; beam hits
pm_mask:        .BYTE   7, 3, $FF                               ; shield refill (step 5: was 3, 1)
pm_say_lo:      .BYTE   <s_pbal, <s_pshl, <s_pwpn
pm_say_hi:      .BYTE   >s_pbal, >s_pshl, >s_pwpn
        .ASSERT NMODES = 3, error, "pm_* have three modes"

fire_torp:
        LDA     torp_cd
        BNE     @r
        LDA     #TORP_WAIT
        STA     torp_cd
        LDA     torps
        BEQ     @empty
        JSR     obj_free
        BCC     @r
        LDY     #PL
        JSR     copy_pos
        LDA     #OT_TORP
        STA     o_type,X
        LDA     #TORP_LIFE
        STA     o_t,X
        LDA     o_h+PL
        STA     o_h,X
        LDA     #TORP_SPEED
        STA     mk
        LDA     o_h,X
        JSR     set_vel
        DEC     torps
        LDA     #SFX_TORP
        JMP     sfx_play
@empty:
        LDA     #SFX_EMPTY
        JMP     sfx_play
@r:
        RTS

; player_damage - A hits the Vanguard: the shields take it while they
; last, then the hull (half as much).  Keeps X.
player_damage:
        STA     dmg
        LDA     p_dead
        BNE     @r
        LDA     #SHIELD_DELAY
        STA     sh_wait
        LDA     #6
        STA     hit_t
        SEC
        LDA     shields
        SBC     dmg
        BCC     @through
        STA     shields
        LDA     #SFX_HIT
        JMP     sfx_play
@through:
        EOR     #$FF            ; what the shields did not stop
        INC     A
        LSR     A
        INC     A
        STA     dmg
        STZ     shields
        SEC
        LDA     hull
        SBC     dmg
        BEQ     @die
        BCC     @die
        STA     hull
        LDA     #SFX_DAMAGE
        JMP     sfx_play
@die:
        STZ     hull
        JMP     player_die
@r:
        RTS

; player_die - the Vanguard is destroyed.  Keeps X.
player_die:
        PHX
        LDA     #LOST_FRAMES
        STA     p_dead
        STZ     p_spd
        LDA     #12
        STA     hit_t
        STZ     sfx_on
        LDA     #$40
        JSR     boom_play
        LDA     #TC_BAD
        STA     msg_color
        LDA     #<s_lost
        LDY     #>s_lost
        JSR     say
        PLX
        RTS

;----------------------------------------------------------------
; Messages: say - string A/Y in the middle of the message row, cleared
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
; read_input - one key (FARCALL 20) and the joystick (PSG port A).
; The keyboard sends no key-up, only repeats: a turn key turns for
; KEY_TURN frames; the stick turns while held.
;----------------------------------------------------------------
read_input:
        STZ     k_beam
        STZ     k_torp
        STZ     k_start
        STZ     k_pause
        STZ     k_quit
        STZ     k_power
        STZ     k_map
        STZ     k_jump
        STZ     in_spd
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
@joy:
        LDA     #$0E
        JSR     psgrd
        TYA
        EOR     #$FF            ; 1 = pressed
        AND     #$3F
        STA     jy
        AND     #$10            ; fire 1: the beam while held
        BEQ     @f2
        LDA     #1
        STA     k_beam
        LDA     joy_prev
        AND     #$10
        BNE     @f2
        LDA     #1
        STA     k_start
@f2:
        LDA     jy              ; fire 2: a torpedo as it goes down
        AND     #$20
        BEQ     @lr
        LDA     joy_prev
        AND     #$20
        BNE     @lr
        LDA     #1
        STA     k_torp
        STA     k_start
@lr:
        LDA     map_on          ; the map open: the stick moves its cursor
        BEQ     @lr0
        JMP     map_joy
@lr0:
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
        LDA     jy              ; up / down: now, then every 8 frames
        AND     #$03
        BEQ     @done
        STA     tmp0
        LDA     joy_prev
        AND     #$03
        CMP     tmp0
        BEQ     @held
        LDA     #12
        STA     joy_t
        BRA     @act
@held:
        DEC     joy_t
        BNE     @done
        LDA     #8
        STA     joy_t
@act:
        LDA     #1
        LSR     tmp0
        BCS     @sp
        LDA     #$FF
@sp:
        STA     in_spd
@done:
        LDA     jy
        STA     joy_prev
        RTS

; key_map - one key: A
key_map:
        CMP     #'0'
        BCC     @t
        CMP     #'0'+SPEED_MAX+1
        BCS     @t
        AND     #$0F            ; 0-4: set the speed ($80-$84)
        ORA     #$80
        STA     in_spd
        RTS
@t:
        LDX     #KEYS_N-1
@l:
        CMP     keys_code,X
        BEQ     @hit
        DEX
        BPL     @l
        RTS
@hit:
        LDA     keys_act,X
        CMP     #4
        BCS     @go
        LDY     map_on          ; the map open: the arrows move its cursor
        BEQ     @go
        ADC     #11             ; (C = 0)
@go:
        ASL     A
        TAX
        JMP     (key_jmp,X)

key_jmp:
        .WORD   @left, @right, @up, @down, @beam, @torp, @pause, @quit, @power
        .WORD   @map, @jump, @cl, @cr, @cu, @cd
@map:
        LDA     #1
        STA     k_map
        RTS
@jump:
        LDA     #1
        STA     k_jump
        RTS
@cl:
        DEC     cur_dx
        RTS
@cr:
        INC     cur_dx
        RTS
@cu:
        DEC     cur_dy
        RTS
@cd:
        INC     cur_dy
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
        RTS
@up:
        LDA     #1
        STA     in_spd
        RTS
@down:
        LDA     #$FF
        STA     in_spd
        RTS
@beam:
        LDA     #1
        STA     k_beam
        STA     k_start
        RTS
@torp:
        LDA     #1
        STA     k_torp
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
@power:
        LDA     #1
        STA     k_power
        RTS

keys_code:
        .BYTE   $F8, 'A', 'a', $F9, 'D', 'd', $F6, 'W', 'w', $F7, 'S', 's'
        .BYTE   ' ', 'T', 't', $0D, 'P', 'p', $1B, 'E', 'e'
        .BYTE   'M', 'm', 'J', 'j'
KEYS_N = * - keys_code
keys_act:
        .BYTE   0, 0, 0, 1, 1, 1, 2, 2, 2, 3, 3, 3
        .BYTE   4, 5, 5, 5, 6, 6, 7, 8, 8
        .BYTE   9, 9, 10, 10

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
; bytes (three to let go), so reading once a frame falls behind the
; 30-a-second repeats and the turns come late and in bursts.  poll_key
; is called all through the frame's idle wait (and by read_input), and
; keeps what it finds in kq for read_input to act on.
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
s_pbal:         .BYTE   "POWER BALANCED",0
s_pshl:         .BYTE   "POWER TO SHIELDS - FASTER REFILL, COSTLIER BEAM",0
s_pwpn:         .BYTE   "POWER TO WEAPONS - DOUBLE BEAM, NO SHIELD REFILL",0
s_clear:        .BYTE   "SECTOR CLEAR   +500",0
s_lost:         .BYTE   "THE VANGUARD IS LOST",0
s_ready:        .BYTE   "SPARE SHIP READY",0
s_over:         .BYTE   "GAME  OVER",0
s_fallen:       .BYTE   "THE FRONTIER HAS FALLEN - GAME OVER",0
s_paused:       .BYTE   "PAUSED - PRESS P TO GO ON",0

;______________________________________________________________________________
;  game.asm - game flow, flight, touchdown and crashes, input, scoring,
;  frame pacing
;
;  A run: the lander waits on the depot pad with cargo for another pad
;  along the route.  Throttle up to lift off, fly to the pad under the
;  green beacon (an arrow at the screen's edge points the way) and set
;  down there: upright, both feet on the pad, slowly.  A delivery scores
;  by how soft and how central the touchdown was, plus the time bonus
;  still left, refuels the lander and brings the next job.  Any other pad
;  is a fuel stop.  Anything else that touches the ground is a crash, and
;  so is a survey drone or a meteor (hazards.asm).  Five deliveries clear
;  a moon: a bonus, a spare lander, and the next moon.
;______________________________________________________________________________

;----------------------------------------------------------------
; play_game - one game, back to the front page at the end or on ESC
;----------------------------------------------------------------
play_game:
        JSR     mode_game
        LDA     #1
        STA     in_game
        STA     hud_on
        STZ     attract
        STZ     level
        STZ     jobs
        STZ     next_moon
        STZ     score
        STZ     score+1
        STZ     score+2
        LDA     #START_LANDERS
        STA     lives
        JSR     quiet_all
        LDA     #0              ; the first moon, its first pad
        JSR     load_moon
        JSR     clear_text
        STZ     ls_pad
        JSR     new_mission
        JSR     spawn
        LDA     #SONG_START
        JSR     mus_start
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
        JSR     controls
        JSR     flight_step
        JSR     debris_step
        JSR     hazards_tick
        JSR     timers
        JSR     frame_end
        LDA     next_moon       ; five delivered: on to the next moon
        BEQ     @st
        JSR     moon_next
@st:
        LDA     ls_state
        CMP     #LS_WRECKED
        BNE     @loop
        LDA     crash_t         ; wrecked: when the dust settles,
        BNE     @loop           ; the next lander or the end
        LDA     lives
        BEQ     @over
        JSR     spawn
        BRA     @loop
@over:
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
        JSR     debris_step
        JSR     drones_step
        JSR     meteors_step
        JSR     timers
        JSR     frame_end
        DEC     wf_n
        BNE     @w
@abort:
        STZ     in_game
        JMP     snd_stop

; quiet_all - no explosion, no debris, the sky's flash ending
quiet_all:
        STZ     burst_t
        LDA     #1
        STA     flash_t
        LDX     #NDEBRIS-1
@d:
        STZ     d_life,X
        DEX
        BPL     @d
        RTS

; moon_next - this moon is cleared: a bonus and a spare lander, then the
; next moon (after the last, round again: level + 1, showers sooner)
moon_next:
        STZ     next_moon
        LDA     #120            ; the delivery's message stays a moment
        JSR     wait_frames
        SED                     ; +1000
        CLC
        LDA     score+1
        ADC     #$10
        STA     score+1
        LDA     score+2
        ADC     #0
        STA     score+2
        CLD
        LDA     lives
        CMP     #LIVES_MAX
        BCS     @nl
        INC     lives
@nl:
        LDA     #1
        STA     hud_dirty
        LDA     #SONG_START
        JSR     mus_start
        LDA     #TC_GOOD
        STA     msg_color
        SETW16  strp, s_cleared
        JSR     msg_start
        JSR     msg_show
        LDA     #180
        JSR     wait_frames
        LDA     moon
        INC     A
        CMP     #NMOONS
        BCC     @m
        INC     level
        LDA     #0
@m:
        JSR     load_moon
        STZ     jobs
        STZ     ls_pad
        JSR     new_mission
        JMP     spawn

; wait_frames - A frames with the lander standing still (keys read and
; dropped; drones and meteors carry on)
wait_frames:
        STA     wf_n
@w:
        JSR     read_input
        JSR     drones_step
        JSR     meteors_step
        JSR     frame_end
        DEC     wf_n
        BNE     @w
        RTS

; pause_game - P again goes on, ESC quits (k_quit stays set)
pause_game:
        LDA     #1
        STA     paused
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
        STZ     paused
        JSR     clear_message
        JMP     pace_reset

; timers - the message row, low fuel warning, the wreck
timers:
        LDA     ls_state
        CMP     #LS_WRECKED
        BNE     @fuel
        LDA     crash_t
        BEQ     @r
        DEC     crash_t
@r:
        RTS
@fuel:
        CMP     #LS_FLYING      ; low fuel: a beep every 40 frames in flight
        BNE     @r
        JSR     bonus_tick
        LDA     fuel+1
        CMP     #>FUEL_LOW
        BCS     @r
        LDA     fuel
        ORA     fuel+1
        BEQ     @r
        DEC     beep_t
        BPL     @r
        LDA     #39
        STA     beep_t
        LDA     #SFX_LOWFUEL
        JMP     sfx_play

;----------------------------------------------------------------
; The lander on a pad
;----------------------------------------------------------------
; spawn - a fresh lander on pad ls_pad, full of fuel
spawn:
        JSR     park
        JSR     cam_place
        SETW16  fuel, FUEL_FULL
        STZ     fuel_msg
        LDA     #1
        STA     hud_dirty
        LDA     #SFX_READY
        JSR     sfx_play
        JMP     say_mission

; park - the lander standing on pad ls_pad, engine off
park:
        LDX     ls_pad
        CLC                     ; x = centre - 8
        LDA     pad_x0lo,X
        ADC     pad_x1lo,X
        STA     t16
        LDA     pad_x0hi,X
        ADC     pad_x1hi,X
        LSR     A
        ROR     t16
        STA     lx_hi
        SEC
        LDA     t16
        SBC     #8
        STA     lx_lo
        BCS     @x
        DEC     lx_hi
@x:
        STZ     lx_f
; set_down - feet on pad X: y, everything stopped (keeps X)
set_down:
        SEC
        LDA     pad_y,X
        SBC     #LEG_Y+1
        STA     ly_lo
        STZ     ly_hi
        STZ     ly_f
        STZ     vx_s
        STZ     vx_f
        STZ     vx_i
        STZ     vy_s
        STZ     vy_f
        STZ     vy_i
        STZ     tilt
        STZ     thr
        LDA     #LS_PARKED
        STA     ls_state
        RTS

; new_mission - a job from pad ls_pad to another: target, cargo, and a
; time bonus of 200 + 100 for each pad along the way
new_mission:
        JSR     rand
        AND     #7
        CMP     npads
        BCS     new_mission
        CMP     ls_pad
        BEQ     new_mission
        STA     target
        JSR     rand
        AND     #7
        STA     cargo
        LDA     target
        SEC
        SBC     ls_pad
        BCS     @p
        EOR     #$FF
        INC     A
@p:
        CLC
        ADC     #2
        STA     bonus+1         ; hundreds (a single BCD digit)
        STZ     bonus
        LDA     #BONUS_FRAMES
        STA     bonus_t
        LDA     #1
        STA     hud_dirty
        RTS
        .ASSERT MAX_PADS <= 8, error, "new_mission picks pads 0-7"

; bonus_tick - in flight the bonus runs down 5 every BONUS_FRAMES
bonus_tick:
        DEC     bonus_t
        BNE     @r
        LDA     #BONUS_FRAMES
        STA     bonus_t
        LDA     bonus
        ORA     bonus+1
        BEQ     @r
        SED
        SEC
        LDA     bonus
        SBC     #$05
        STA     bonus
        LDA     bonus+1
        SBC     #0
        STA     bonus+1
        CLD
        BCS     @r
        STZ     bonus
        STZ     bonus+1
@r:
        RTS

; say_mission - "CARRY <cargo> TO <pad>"
say_mission:
        SETW16  strp, s_carry
        JSR     msg_start
        LDX     cargo
        LDA     cargo_lo,X
        STA     strp
        LDA     cargo_hi,X
        STA     strp+1
        JSR     msg_add
        SETW16  strp, s_to_pad
        JSR     msg_add
        LDX     target
        LDA     pad_nlo,X
        STA     strp
        LDA     pad_nhi,X
        STA     strp+1
        JSR     msg_add
; msg_show - msg_buf (trailing spaces dropped) in the middle of the row
msg_show:
        LDX     msg_len
        BEQ     @c
        LDA     msg_buf-1,X
        CMP     #' '
        BNE     @c
        DEX
        STX     msg_len
        STZ     msg_buf,X
        BRA     msg_show
@c:
        SEC
        LDA     #80
        SBC     msg_len
        LSR     A
        TAX
        LDA     #<msg_buf
        LDY     #>msg_buf
        JMP     message

;----------------------------------------------------------------
; flight_step - one frame of flight
;----------------------------------------------------------------
flight_step:
        LDA     ls_state
        CMP     #LS_WRECKED
        BNE     @go
        RTS
@go:
        JSR     burning
        BCS     @burn
        JMP     @grav
; burn: fuel -= throttle, every 4th frame
@burn:
        LDA     frame_ctr
        AND     #3
        BNE     @f
        SEC
        LDA     fuel
        SBC     thr
        STA     fuel
        LDA     fuel+1
        SBC     #0
        STA     fuel+1
        BCS     @f
        STZ     fuel
        STZ     fuel+1
@f:
        LDA     fuel
        ORA     fuel+1
        BNE     @push
        LDA     fuel_msg        ; ran dry
        BNE     @push
        INC     fuel_msg
        LDA     #SFX_EMPTY
        JSR     sfx_play
        LDA     #TC_BAD
        STA     msg_color
        LDA     #<s_nofuel
        LDY     #>s_nofuel
        LDX     #34
        JSR     message
; push along the lander's axis: across sin, up cos (per throttle step)
@push:
        JSR     tilt_abs
        STA     tmp3            ; flip flag: tilted left
        LDA     th_xlo,X
        STA     t16
        LDA     th_xhi,X
        STA     t16+1
        JSR     times_thr
        LDA     tmp3
        BNE     @xl
        CLC                     ; tilted right: push right
        LDA     vx_s
        ADC     u16
        STA     vx_s
        LDA     vx_f
        ADC     u16+1
        STA     vx_f
        LDA     vx_i
        ADC     #0
        STA     vx_i
        BRA     @y
@xl:
        SEC
        LDA     vx_s
        SBC     u16
        STA     vx_s
        LDA     vx_f
        SBC     u16+1
        STA     vx_f
        LDA     vx_i
        SBC     #0
        STA     vx_i
@y:
        LDA     th_ylo,X
        STA     t16
        LDA     th_yhi,X
        STA     t16+1
        JSR     times_thr
        SEC                     ; up
        LDA     vy_s
        SBC     u16
        STA     vy_s
        LDA     vy_f
        SBC     u16+1
        STA     vy_f
        LDA     vy_i
        SBC     #0
        STA     vy_i
@grav:
        CLC
        LDA     vy_s
        ADC     gravity
        STA     vy_s
        LDA     vy_f
        ADC     gravity+1
        STA     vy_f
        LDA     vy_i
        ADC     #0
        STA     vy_i
        LDA     ls_state
        BNE     @fly
; on the pad: it only leaves if the engine out-pulls gravity
        LDA     vy_i
        BMI     @lift
        LDX     ls_pad
        JMP     set_down_keep
@lift:
        LDA     #LS_FLYING
        STA     ls_state
        JSR     say_mission
@fly:
        JSR     apply_wind
        JSR     speed_limit
        JSR     move
        JSR     bounds
        JSR     touch
        BCC     @r
        JMP     touchdown
@r:
        RTS

; set_down_keep - stay on pad X with the throttle as it is
set_down_keep:
        LDA     thr
        PHA
        JSR     set_down
        PLA
        STA     thr
        RTS

; times_thr - u16 = t16 x throttle (at most THRUST_UNIT x 8)
times_thr:
        STZ     u16
        STZ     u16+1
        LDY     thr
        BEQ     @r
@a:
        CLC
        LDA     u16
        ADC     t16
        STA     u16
        LDA     u16+1
        ADC     t16+1
        STA     u16+1
        DEY
        BNE     @a
@r:
        RTS

; thrust per throttle step (1/65536 steps a frame per frame) by |tilt|
; 0-4 (22.5 degrees each): across = 288 sin, up = 288 cos
; THRUST_UNIT x sin / cos of 0, 22.5, 45, 67.5, 90 degrees
th_xlo:
        .BYTE   <0,   <43,  <79,  <103, <112
th_xhi:
        .BYTE   >0,   >43,  >79,  >103, >112
th_ylo:
        .BYTE   <112, <103, <79,  <43,  <0
th_yhi:
        .BYTE   >112, >103, >79,  >43,  >0
        .ASSERT THRUST_UNIT = 112, error, "th_x / th_y are worked out for 112"

; burning - C set if the engine is lit (throttle open, fuel left)
burning:
        LDA     thr
        BEQ     @no
        LDA     fuel
        ORA     fuel+1
        BEQ     @no
        SEC
        RTS
@no:
        CLC
        RTS

; speed_limit - each way at most VMAX steps a frame
speed_limit:
        LDA     vx_i
        JSR     @lim
        STA     vx_i
        BCC     @y
        STX     vx_f
@y:
        LDA     vy_i
        JSR     @lim
        STA     vy_i
        BCC     @r
        STX     vy_f
@r:
        RTS
; A = whole part -> A clipped, C set (and X = the fraction to use) if so
@lim:
        BMI     @neg
        CMP     #VMAX
        BCC     @ok
        LDA     #VMAX-1
        LDX     #$FF
        SEC
        RTS
@neg:
        CMP     #<-VMAX
        BCS     @ok
        LDA     #<-VMAX
        LDX     #0
        SEC
        RTS
@ok:
        CLC
        RTS

; move - position += velocity (whole and 1/256 parts)
move:
        CLC
        LDA     lx_f
        ADC     vx_f
        STA     lx_f
        LDY     #0
        LDA     vx_i
        BPL     :+
        DEY
:
        ADC     lx_lo
        STA     lx_lo
        TYA
        ADC     lx_hi
        STA     lx_hi
        CLC
        LDA     ly_f
        ADC     vy_f
        STA     ly_f
        LDY     #0
        LDA     vy_i
        BPL     :+
        DEY
:
        ADC     ly_lo
        STA     ly_lo
        TYA
        ADC     ly_hi
        STA     ly_hi
        RTS

; bounds - the sides of the world stop it (on the left at 4: the screen's
; first 4 steps are hidden); it can't climb past TOP_Y
bounds:
        LDA     lx_hi
        BMI     @l0
        BNE     @r0
        LDA     lx_lo
        CMP     #4
        BCS     @r0
@l0:
        LDA     #4
        STA     lx_lo
        STZ     lx_hi
        BRA     @sx
@r0:
        LDA     lx_lo           ; past WORLD_W - 16?
        CMP     #<(WORLD_W-16+1)
        LDA     lx_hi
        SBC     #>(WORLD_W-16+1)
        BCC     @top
        SETW16  lx_lo, WORLD_W-16
@sx:
        STZ     lx_f
        STZ     vx_s
        STZ     vx_f
        STZ     vx_i
@top:
        LDA     ly_hi           ; above TOP_Y: held there
        BPL     @r
        LDA     ly_lo
        CMP     #<TOP_Y
        BCS     @r
        LDA     #<TOP_Y
        STA     ly_lo
        LDA     vy_i
        BPL     @r
        STZ     vy_s
        STZ     vy_f
        STZ     vy_i
@r:
        RTS

;----------------------------------------------------------------
; touch - does any column of the lander reach the ground?  C set if so.
; Each column's lowest pixel (lander_prof, mirrored when tilted left)
; against the ground's height there.
;----------------------------------------------------------------
touch:
        JSR     tilt_abs
        STA     tmp1            ; flip
        TXA
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        STA     tmp0            ; this tilt's profile
        CLC
        LDA     lx_lo
        ADC     #<ground
        STA     ptr
        LDA     lx_hi
        ADC     #>ground
        STA     ptr+1
        LDY     #0
@c:
        TYA
        LDX     tmp1
        BEQ     @nf
        EOR     #15
@nf:
        CLC
        ADC     tmp0
        TAX
        LDA     lander_prof,X
        CMP     #$FF
        BEQ     @n
        CLC
        ADC     ly_lo
        STA     t16
        LDA     ly_hi
        ADC     #0
        BMI     @n              ; above the screen
        BNE     @hit
        LDA     t16
        CMP     (ptr),Y
        BCS     @hit
@n:
        INY
        CPY     #16
        BNE     @c
        CLC
        RTS
@hit:
        SEC
        RTS

;----------------------------------------------------------------
; touchdown - the lander has met the ground: a landing or a crash
;----------------------------------------------------------------
touchdown:
        LDA     tilt            ; upright, or one step off (it settles)
        BEQ     @up
        CMP     #1
        BEQ     @up
        CMP     #$FF
        BEQ     @up
        LDA     #<s_tipped
        LDY     #>s_tipped
        JMP     crash
@up:
        LDX     npads           ; both feet on a pad?
        DEX
@p:
        CLC
        LDA     lx_lo
        ADC     #FOOT_L
        STA     t16
        LDA     lx_hi
        ADC     #0
        STA     t16+1
        LDA     t16
        CMP     pad_x0lo,X
        LDA     t16+1
        SBC     pad_x0hi,X
        BCC     @np             ; left foot left of the pad
        CLC
        LDA     lx_lo
        ADC     #FOOT_R
        STA     t16
        LDA     lx_hi
        ADC     #0
        STA     t16+1
        LDA     pad_x1lo,X
        CMP     t16
        LDA     pad_x1hi,X
        SBC     t16+1
        BCS     @on
@np:
        DEX
        BPL     @p
        LDA     #<s_missed
        LDY     #>s_missed
        JMP     crash
@on:
        LDA     vy_i            ; down: at most SAFE_DOWN
        BMI     @ok
        BNE     @fast
        LDA     vy_f
        CMP     #<SAFE_DOWN+1
        BCC     @ok
@fast:
        LDA     #<s_toofast
        LDY     #>s_toofast
        JMP     crash
@ok:
        LDA     vx_i            ; across: at most SAFE_ACROSS either way
        BEQ     @xr
        CMP     #$FF
        BNE     @slid
        LDA     vx_f
        CMP     #<(256-SAFE_ACROSS)
        BCS     landed
        BRA     @slid
@xr:
        LDA     vx_f
        CMP     #<SAFE_ACROSS+1
        BCC     landed
@slid:
        LDA     #<s_slid
        LDY     #>s_slid
        JMP     crash

; landed - safe on pad X
landed:
        STX     ls_pad
        LDA     vy_f            ; how soft (vy_i is 0 here, or climbing)
        LDY     vy_i
        BPL     @soft
        LDA     #0
@soft:
        STA     tmp3
        JSR     set_down
        SETW16  fuel, FUEL_FULL ; any pad fills the tanks
        STZ     fuel_msg
        CPX     target
        BEQ     @deliver
        LDA     #SFX_READY      ; a fuel stop
        JSR     sfx_play
        SETW16  strp, s_fuelstop
        JSR     msg_start
        JMP     msg_show
@deliver:
        LDY     #2              ; grade: soft 300, good 200, firm 100
        LDA     #<s_perfect
        STA     strp
        LDA     #>s_perfect
        STA     strp+1
        LDA     tmp3
        CMP     #$50
        BCC     @g
        DEY
        LDA     #<s_good
        STA     strp
        LDA     #>s_good
        STA     strp+1
        LDA     tmp3
        CMP     #$A0
        BCC     @g
        DEY
        LDA     #<s_firm
        STA     strp
        LDA     #>s_firm
        STA     strp+1
@g:
        JSR     add_score
        LDA     strp            ; msg_buf = "DELIVERED!" and the grade
        PHA
        LDA     strp+1
        PHA
        SETW16  strp, s_delivered
        JSR     msg_start
        PLA
        STA     strp+1
        PLA
        STA     strp
        JSR     msg_add
; centred: the lander's middle within 3 steps of the pad's
        LDX     ls_pad
        CLC
        LDA     pad_x0lo,X
        ADC     pad_x1lo,X
        STA     t16
        LDA     pad_x0hi,X
        ADC     pad_x1hi,X
        LSR     A
        ROR     t16
        STA     t16+1           ; pad centre
        SEC
        LDA     lx_lo
        ADC     #7              ; lander centre (lx + 8; carry set adds 1)
        STA     u16
        LDA     lx_hi
        ADC     #0
        STA     u16+1
        SEC
        LDA     u16
        SBC     t16
        STA     u16
        LDA     u16+1
        SBC     t16+1
        BPL     @pos
        CMP     #$FF
        BNE     @nc
        LDA     u16
        CMP     #<-3
        BCC     @nc
        BRA     @cen
@pos:
        BNE     @nc
        LDA     u16
        CMP     #4
        BCS     @nc
@cen:
        LDY     #0
        JSR     add_score
        SETW16  strp, s_centred
        JSR     msg_add
@nc:
        LDA     bonus           ; the time bonus left
        ORA     bonus+1
        BEQ     @nb
        SETW16  strp, s_timeb
        JSR     msg_add
        JSR     msg_bonus
        JSR     add_bonus
@nb:
        LDA     #SFX_LAND
        JSR     sfx_play
        INC     jobs            ; the moon's last job: the next moon
        LDA     jobs
        CMP     #JOBS_PER_MOON
        BCC     @more
        LDA     #1
        STA     next_moon
@more:
        JSR     new_mission     ; the next job, from here
        LDA     #TC_GOOD
        STA     msg_color
        JMP     msg_show

; msg_bonus - the bonus (3 BCD digits) onto msg_buf, no leading zeros
msg_bonus:
        LDX     msg_len
        LDA     #$80
        STA     tmp2
        LDA     bonus+1
        AND     #$0F
        JSR     @dig
        LDA     bonus
        LSR     A
        LSR     A
        LSR     A
        LSR     A
        JSR     @dig
        LDA     bonus
        AND     #$0F
        STZ     tmp2            ; (flags still from the AND)
        JSR     @dig
        STZ     msg_buf,X
        STX     msg_len
        RTS
@dig:
        BNE     @s
        BIT     tmp2
        BMI     @r              ; a leading zero
@s:
        STZ     tmp2
        ORA     #'0'
        STA     msg_buf,X
        INX
@r:
        RTS

; add_bonus - score += bonus
add_bonus:
        SED
        CLC
        LDA     score
        ADC     bonus
        STA     score
        LDA     score+1
        ADC     bonus+1
        STA     score+1
        LDA     score+2
        ADC     #0
        STA     score+2
        CLD
        LDA     #1
        STA     hud_dirty
        RTS

; msg_start / msg_add - build msg_buf from strings (strp)
msg_start:
        STZ     msg_len
msg_add:
        LDY     #0
        LDX     msg_len
@c:
        LDA     (strp),Y
        STA     msg_buf,X
        BEQ     @d
        INX
        INY
        BNE     @c
@d:
        STX     msg_len
        RTS

;----------------------------------------------------------------
; crash - the lander is lost; A/Y = why
;----------------------------------------------------------------
crash:
        PHA
        PHY
        LDA     #LS_WRECKED
        STA     ls_state
        DEC     lives
        STZ     thr
        LDA     #CRASH_FRAMES
        STA     crash_t
        LDA     #1
        STA     hud_dirty
        LDA     #8
        STA     flash_t
; a double-size burst centred on the lander (its corner 8 up and left)
        SEC
        LDA     lx_lo
        SBC     #8
        STA     burst_x
        LDA     lx_hi
        SBC     #0
        STA     burst_x+1
        SEC
        LDA     ly_lo
        SBC     #8
        STA     burst_y
        LDA     ly_hi
        SBC     #0
        STA     burst_y+1
        LDA     #BURST_FRAMES
        STA     burst_t
; the debris: up and out from the lander's middle
        LDX     #NDEBRIS-1
@d:
        LDA     lx_lo
        STA     d_xlo,X
        LDA     lx_hi
        STA     d_xhi,X
        LDA     ly_lo
        STA     d_ylo,X
        LDA     ly_hi
        STA     d_yhi,X
        STZ     d_xf,X
        STZ     d_yf,X
        LDA     db_vxi,X
        STA     d_vxi,X
        JSR     rand
        AND     #$7F
        STA     d_vxf,X
        LDA     db_vyi,X
        STA     d_vyi,X
        JSR     rand
        STA     d_vyf,X
        JSR     rand
        AND     #31
        CLC
        ADC     #60
        STA     d_life,X
        DEX
        BPL     @d
        JSR     boom_play
        LDA     #TC_BAD
        STA     msg_color
        PLY
        PLA
        LDX     #30
        JMP     message

BURST_FRAMES    = 40
; debris speeds (whole parts; fractions random): out both ways, up
db_vxi:
        .BYTE   $FE, $FF, $FF, $00, $00, $01
db_vyi:
        .BYTE   $FE, $FD, $FE, $FD, $FE, $FE

; debris_step - the burst's frames; the bits fly, fall and settle
debris_step:
        LDA     burst_t
        BEQ     @bits
        DEC     burst_t
        SEC
        LDA     #BURST_FRAMES
        SBC     burst_t
        LSR     A
        LSR     A
        LSR     A               ; 8 frames each
        CMP     #5
        BCC     @bp
        LDA     #4
@bp:
        CLC
        ADC     #SP_BURST1
        STA     burst_pat
@bits:
        LDX     #NDEBRIS-1
@d:
        LDA     d_life,X
        BNE     @live
        JMP     @n
@live:
        DEC     d_life,X
        CLC                     ; gravity, a little stronger than the lander's
        LDA     d_vyf,X
        ADC     #6
        STA     d_vyf,X
        LDA     d_vyi,X
        ADC     #0
        STA     d_vyi,X
        CLC                     ; x
        LDA     d_xf,X
        ADC     d_vxf,X
        STA     d_xf,X
        LDY     #0
        LDA     d_vxi,X
        BPL     :+
        DEY
:
        ADC     d_xlo,X
        STA     d_xlo,X
        TYA
        ADC     d_xhi,X
        STA     d_xhi,X
        CLC                     ; y
        LDA     d_yf,X
        ADC     d_vyf,X
        STA     d_yf,X
        LDY     #0
        LDA     d_vyi,X
        BPL     :+
        DEY
:
        ADC     d_ylo,X
        STA     d_ylo,X
        TYA
        ADC     d_yhi,X
        STA     d_yhi,X
; off the sides: gone.  Reached the ground: it stops there.
        LDA     d_xhi,X
        BMI     @gone
        LDA     d_xlo,X
        CMP     #<(WORLD_W-16)
        LDA     d_xhi,X
        SBC     #>(WORLD_W-16)
        BCS     @gone
        LDA     d_yhi,X
        BNE     @n              ; above the screen (or far below)
        CLC
        LDA     d_xlo,X         ; the ground under its middle
        ADC     #<(ground+8)
        STA     ptr
        LDA     d_xhi,X
        ADC     #>(ground+8)
        STA     ptr+1
        LDA     (ptr)
        SEC
        SBC     #9              ; (its pixels sit at rows 5-9)
        CMP     d_ylo,X
        BCS     @n
        STA     d_ylo,X         ; on the ground: still
        STZ     d_vxi,X
        STZ     d_vxf,X
        STZ     d_vyi,X
        STZ     d_vyf,X
        BRA     @n
@gone:
        STZ     d_life,X
@n:
        DEX
        BMI     @r
        JMP     @d
@r:
        RTS

;----------------------------------------------------------------
; Scoring.  add_score: Y = entry of sc_tab (3-byte BCD, low first).
;----------------------------------------------------------------
sc_tab:
        .BYTE   $00,$01,$00, $00,$02,$00, $00,$03,$00; 100 200 300

add_score:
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
        RTS

;----------------------------------------------------------------
; Input.  The keyboard gives key presses and their autorepeat, no
; key-up, so nothing waits on a key being held: each press of Left /
; Right tilts one step (hold it and the repeat keeps turning), Up / Down
; step the throttle, 0-8 set it, Space cuts it.  A joystick: left /
; right tilt and up / down throttle, repeating while held; fire cuts.
;----------------------------------------------------------------
read_input:
        STZ     k_start
        STZ     k_pause
        STZ     k_quit
        STZ     in_tilt
        STZ     in_thr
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
        AND     #$30            ; either button
        BEQ     @dirs
        LDA     joy_prev
        AND     #$30
        BNE     @dirs           ; (only as it goes down)
        LDA     #1
        STA     k_start
        LDA     #$80            ; cut
        STA     in_thr
@dirs:
        LDA     tmp0
        AND     #$0F
        BEQ     @none
        LDX     joy_prev        ; newly pushed: now, then every 6 frames
        STA     joy_prev
        TXA
        AND     #$0F
        CMP     joy_prev
        BEQ     @held
        LDA     #12
        STA     joy_t
        BRA     @act
@held:
        DEC     joy_t
        BNE     @r
        LDA     #6
        STA     joy_t
@act:
        LDA     tmp0
        LSR     A               ; up
        BCC     @dn
        LDA     #1
        STA     in_thr
@dn:
        LDA     tmp0
        AND     #$02
        BEQ     @lt
        LDA     #$FF
        STA     in_thr
@lt:
        LDA     tmp0
        AND     #$04
        BEQ     @rt
        LDA     #$FF
        STA     in_tilt
@rt:
        LDA     tmp0
        AND     #$08
        BEQ     @r
        LDA     #1
        STA     in_tilt
@r:
        LDA     tmp0
        STA     joy_prev
        RTS
@none:
        LDA     tmp0
        STA     joy_prev
        RTS

; key_map - one key: A
key_map:
        CMP     #'0'
        BCC     @t
        CMP     #'9'
        BCS     @t
        CLC                     ; 0-8: set the throttle to 0, 2 .. 16 ($81-$89)
        ADC     #$81-'0'
        STA     in_thr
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
        TAY
        AND     #$F0
        CMP     #$10
        BEQ     @tilt
        CMP     #$20
        BEQ     @thr
        TYA                     ; $3x: flags
        AND     #$0F
        TAX
        LDA     #1
        STA     k_start,X       ; k_start k_pause k_quit
        CPX     #0
        BNE     @r
        LDA     #$80            ; space / enter also cut the engine
        STA     in_thr
@r:
        RTS
@tilt:
        TYA
        AND     #$0F
        CMP     #1
        BEQ     @tr
        LDA     #$FF
@tr:
        STA     in_tilt
        RTS
@thr:
        TYA
        AND     #$0F
        CMP     #1
        BEQ     @up
        LDA     #$FF
@up:
        STA     in_thr
        RTS

        .ASSERT THR_MAX = 16, error, "keys 0-8 set the throttle in steps of 2"
; actions: $1x tilt (1 right, 2 left), $2x throttle (1 up, 2 down),
; $30 start (and cut), $31 pause, $32 quit
keys_code:
        .BYTE   $F8, 'A', 'a', $F9, 'D', 'd', $F6, 'W', 'w', $F7, 'S', 's'
        .BYTE   ' ', $0D, 'P', 'p', $1B
KEYS_N          = * - keys_code
keys_act:
        .BYTE   $12, $12, $12, $11, $11, $11, $21, $21, $21, $22, $22, $22
        .BYTE   $30, $30, $31, $31, $32

; controls - apply this frame's tilt and throttle input
controls:
        LDA     ls_state
        CMP     #LS_WRECKED
        BEQ     @r
        LDA     in_thr
        BEQ     @tilt
        CMP     #1
        BEQ     @inc
        CMP     #$FF
        BNE     @set            ; $80 cut, $81-$89 keys 0-8 (throttle 0-16)
        LDA     thr             ; $FF: one down
        BEQ     @tilt
        DEC     thr
        BRA     @click
@inc:
        LDA     thr
        CMP     #THR_MAX
        BCS     @tilt
        INC     thr
        BRA     @click
@set:
        AND     #$7F
        BEQ     @s0
        DEC     A
        ASL     A               ; key 0-8: throttle 0-16
@s0:
        CMP     thr
        BEQ     @tilt
        STA     thr
@click:
        LDA     #SFX_THROT
        JSR     sfx_play
@tilt:
        LDA     ls_state        ; no tilting on the pad
        CMP     #LS_FLYING
        BNE     @r
        LDA     in_tilt
        BEQ     @r
        CLC
        ADC     tilt
        CMP     #TILT_MAX+1
        BEQ     @r              ; past 4 right
        CMP     #<-(TILT_MAX+1)
        BEQ     @r              ; past 4 left
        STA     tilt
        LDA     #SFX_CLICK
        JMP     sfx_play
@r:
        RTS

;----------------------------------------------------------------
; Frames.  frame_end: card, sound, then pace to 60 Hz.
;----------------------------------------------------------------
frame_end:
        JSR     cam_step
        JSR     video_frame
        JSR     snd_tick
        INC     frame_ctr
        JMP     pace

;----------------------------------------------------------------
; Pacing (from Swarmfall).  There is no frame interrupt, so each frame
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

; rand - xorshift16 -> A (and seed)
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
s_help:
        .BYTE   "LEFT/RIGHT TILT   UP/DOWN THROTTLE   0-8 SET IT   SPACE CUT   P   ESC",0
s_over:
        .BYTE   "GAME  OVER",0
s_paused:
        .BYTE   "PAUSED - PRESS P TO GO ON",0
s_nofuel:
        .BYTE   "OUT OF FUEL!",0
s_tipped:
        .BYTE   "CRASHED - NOT UPRIGHT",0
s_missed:
        .BYTE   "CRASHED - MISSED THE PAD",0
s_toofast:
        .BYTE   "CRASHED - CAME DOWN TOO FAST",0
s_slid:
        .BYTE   "CRASHED - MOVING SIDEWAYS",0
s_cleared:
        .BYTE   "MOON CLEARED!  +1000 AND A SPARE LANDER",0
s_fuelstop:
        .BYTE   "FUEL STOP - TANKS FILLED",0
s_delivered:
        .BYTE   "DELIVERED!  ",0
s_perfect:
        .BYTE   "FEATHER LANDING +300",0
s_good:
        .BYTE   "GOOD LANDING +200",0
s_firm:
        .BYTE   "FIRM LANDING +100",0
s_centred:
        .BYTE   "  DEAD CENTRE +100",0
s_timeb:
        .BYTE   "  TIME +",0
s_carry:
        .BYTE   "CARRY ",0
s_to_pad:
        .BYTE   " TO ",0
; cargo (8)
cg_0:
        .BYTE   "WATER",0
cg_1:
        .BYTE   "OXYGEN",0
cg_2:
        .BYTE   "MEDICINE",0
cg_3:
        .BYTE   "SEEDS",0
cg_4:
        .BYTE   "SPARE PARTS",0
cg_5:
        .BYTE   "MAIL",0
cg_6:
        .BYTE   "TOOLS",0
cg_7:
        .BYTE   "ICE CORES",0
cargo_lo:
        .BYTE   <cg_0, <cg_1, <cg_2, <cg_3, <cg_4, <cg_5, <cg_6, <cg_7
cargo_hi:
        .BYTE   >cg_0, >cg_1, >cg_2, >cg_3, >cg_4, >cg_5, >cg_6, >cg_7

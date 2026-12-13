;______________________________________________________________________________
;  objects.asm - the swarm, stingers, explosions and collisions
;
;  Objects 0-17 are bugs, 18-20 stingers, 21-26 explosion shards.  Each has
;  a 16-bit position in whole steps plus a fraction byte, and a signed 8.8
;  velocity; obj_move adds one to the other.
;
;  The formation is 6 columns x 3 rows (hornets on top, then two rows of
;  mites).  Its centre sways left and right and its spacing "breathes".
;  A bug that peels off arcs up and out, then dives at the ship (mites
;  home straight in, hornets weave), drops stingers, leaves through the
;  bottom, comes back in from the top and settles into its place again.
;______________________________________________________________________________

;----------------------------------------------------------------
; obj_move - position += velocity for object X.  Keeps X.
;----------------------------------------------------------------
obj_move:
        CLC
        LDA     oxf,X
        ADC     ovxf,X
        STA     oxf,X
        LDY     #0
        LDA     ovxi,X
        BPL     :+
        DEY
:
        ADC     ox_lo,X
        STA     ox_lo,X
        TYA
        ADC     ox_hi,X
        STA     ox_hi,X
        CLC
        LDA     oyf,X
        ADC     ovyf,X
        STA     oyf,X
        LDY     #0
        LDA     ovyi,X
        BPL     :+
        DEY
:
        ADC     oy_lo,X
        STA     oy_lo,X
        TYA
        ADC     oy_hi,X
        STA     oy_hi,X
        RTS

; obj_stop - velocity and fractions 0 for object X
obj_stop:
        STZ     ovxf,X
        STZ     ovxi,X
        STZ     ovyf,X
        STZ     ovyi,X
        STZ     oxf,X
        STZ     oyf,X
        RTS

;----------------------------------------------------------------
; Formation
;----------------------------------------------------------------
; form_update - sway, breathe, then the column and row places
form_update:
        LDA     hive_on         ; the hive's guards do not sway
        BNE     form_calc
        LDA     frame_ctr
        AND     #1
        BNE     form_calc
        LDA     fx_c
        CLC
        ADC     fx_dir
        STA     fx_c
        CMP     #FX_MIN
        BEQ     @flip
        CMP     #FX_MAX
        BNE     form_calc
@flip:
        LDA     fx_dir
        EOR     #$FE            ; +1 <-> -1
        STA     fx_dir
; form_calc - col_x / row_y from fx_c and the breathing phase
form_calc:
        LDA     frame_ctr
        LSR     A
        LSR     A
        LSR     A
        AND     #7
        TAY
        LDA     br_h,Y          ; half the column spacing
        STA     tmp0
        ASL     A
        STA     tmp1            ; column spacing
; first column: fx_c - 8 - 5h
        LDA     tmp0
        ASL     A
        ASL     A
        ADC     tmp0            ; 5h (carry clear: h < 32)
        STA     tmp2
        SEC
        LDA     fx_c
        SBC     #8
        SEC
        SBC     tmp2
        LDX     #0
@c:
        STA     col_x,X
        CLC
        ADC     tmp1
        INX
        CPX     #FCOLS
        BNE     @c
; rows
        LDA     br_v,Y
        STA     tmp1
        LDA     #FORM_TOP
        LDX     #0
@r:
        STA     row_y,X
        CLC
        ADC     tmp1
        INX
        CPX     #3
        BNE     @r
        LDA     hive_on         ; the hive's guards hang below it
        BEQ     @x
        CLC
        LDA     hive_y
        ADC     #GUARD_DY
        STA     row_y
@x:
        RTS

br_h:
        .BYTE   11, 11, 12, 12, 13, 13, 12, 12
br_v:
        .BYTE   16, 16, 17, 17, 18, 18, 17, 17

; slot_xy - t16 = the formation place of bug X (16-bit x), tmp3 = its y
slot_xy:
        LDY     b_col,X
        LDA     col_x,Y
        STA     t16
        STZ     t16+1
        LDY     b_row,X
        LDA     row_y,Y
        STA     tmp3
        RTS

;----------------------------------------------------------------
; wave_setup - a fresh swarm flying in from above
;----------------------------------------------------------------
; wave_type 0 (the swarm): the bugs drop straight into place.  1 (hornet
; storm) and 2 (queen's guard): they stream in from the two top corners,
; each loop three-quarters round, then glide into place.
wave_setup:
        LDA     wave_type
        CMP     #WT_HIVE
        BNE     @sw
        JMP     hive_start
@sw:
        JSR     form_calc
        LDY     wave_type
        LDA     type_off,Y
        STA     tmp2            ; this type's layout in wave_kind
        LDX     #NBUGS-1
@b:
        JSR     obj_stop
        TXA
        CLC
        ADC     tmp2
        TAY
        LDA     wave_kind,Y
        STA     b_kind,X
        LDY     #1              ; hits to destroy: queens 2
        CMP     #K_QUEEN
        BNE     @hp
        INY
@hp:
        TYA
        STA     b_hp,X
        LDA     slot_col,X
        STA     b_col,X
        LDA     slot_row,X
        STA     b_row,X
        LDA     #$FF            ; everyone starts above the screen
        STA     oy_hi,X
        STZ     ox_hi,X
        LDA     wave_type
        BNE     @curve
        LDA     #BS_RETURN      ; straight down into place
        STA     ostate,X
        JSR     slot_xy
        LDA     t16
        STA     ox_lo,X
        LDA     slot_enter,X
        STA     oy_lo,X
        BRA     @nx
@curve:
        LDA     #BS_ENTER
        STA     ostate,X
        LDA     slot_delay,X
        STA     b_timer,X
        STZ     b_seg,X
        STZ     b_head,X        ; heading down
        LDA     #<-20
        STA     oy_lo,X
        LDA     b_col,X         ; left three columns from the left corner
        CMP     #FCOLS/2
        BCS     @rc
        LDA     #ENT_XL
        STA     ox_lo,X
        LDA     #1              ; turning toward the middle
        BRA     @turn
@rc:
        LDA     #<ENT_XR
        STA     ox_lo,X
        LDA     #>ENT_XR
        STA     ox_hi,X
        LDA     #$FF
@turn:
        STA     b_turn,X
        JSR     head_vel
@nx:
        DEX
        BMI     @bd
        JMP     @b
@bd:
        LDA     #NBUGS
        STA     bugs_left
        LDX     #NOBJ-1
@o:
        CPX     #O_STING
        BCC     @k
        STZ     ostate,X
        STZ     oflags,X
@k:
        DEX
        BPL     @o
        STZ     exp_t
        STZ     exp_t+1
        LDA     #150            ; first dive (later after a curving entry)
        LDY     wave_type
        BEQ     @dt
        LDA     #230
@dt:
        STA     dive_t
        RTS

ENT_XL          = 40            ; entry stream start x, left and right
ENT_XR          = 320-16-ENT_XL
ENT_STRAIGHT    = 44            ; frames straight down before the loop
ENT_TURN        = 96            ; frames of turning: 24 steps of 1/32, every 4

; layouts (slot = row*6 + col), one per wave type
H_              = K_HORNET
M_              = K_MITE
Q_              = K_QUEEN
wave_kind:
        .BYTE   H_, H_, H_, H_, H_, H_,  M_, M_, M_, M_, M_, M_,  M_, M_, M_, M_, M_, M_
        .BYTE   H_, H_, H_, H_, H_, H_,  H_, H_, H_, H_, H_, H_,  M_, M_, M_, M_, M_, M_
        .BYTE   H_, Q_, Q_, Q_, Q_, H_,  M_, M_, M_, M_, M_, M_,  M_, M_, M_, M_, M_, M_
type_off:
        .BYTE   0, NBUGS, 2*NBUGS
; curving entry: the order each stream comes in (10 frames apart)
slot_delay:
        .REPEAT NBUGS, I
            .BYTE   1 + 10 * ((I / FCOLS) * 3 + ((I .MOD FCOLS) .MOD 3))
            .ENDREP
slot_col:
            .REPEAT NBUGS, I
                .BYTE   I .MOD FCOLS
                .ENDREP
slot_row:
                .REPEAT NBUGS, I
                    .BYTE   I / FCOLS
                    .ENDREP
; entry heights (negative y, low byte): lower rows and outer columns
; arrive last, so the swarm pours in from the middle
slot_enter:
                    .REPEAT NBUGS, I
                        .BYTE   <(-20 - (I / FCOLS) * 26 - ((((I .MOD FCOLS) * 2) - 5) * (((I .MOD FCOLS) * 2) - 5)) * 2)
                        .ENDREP

;----------------------------------------------------------------
; bugs_update - move every bug by its state
;----------------------------------------------------------------
bugs_update:
                        STZ     divers
                        LDX     #NBUGS-1
bugs_update_loop:
                        STX     obj
                        LDA     ostate,X
                        ASL     A
                        TAY
                        LDA     bs_jump+1,Y
                        PHA
                        LDA     bs_jump,Y
                        PHA
                        RTS                     ; -> state routine (X = bug); each one ends
                                                ; with JMP bugs_update_next

bs_jump:
                        .WORD   bs_dead-1, bs_form-1, bs_pend-1, bs_peel-1, bs_dive-1, bs_return-1
                        .WORD   bs_enter-1

; enter: wait its turn, fall, then loop round (heading changes every 4
; frames) and glide into place
bs_enter:
                        LDA     b_timer,X
                        BEQ     @go
                        DEC     b_timer,X
                        JMP     bugs_update_next
@go:
                        INC     b_seg,X
                        LDA     b_seg,X
                        CMP     #ENT_STRAIGHT
                        BCC     @move
                        CMP     #ENT_STRAIGHT+ENT_TURN
                        BCS     @done
                        AND     #3
                        BNE     @move
                        LDA     b_head,X
                        CLC
                        ADC     b_turn,X
                        AND     #31
                        STA     b_head,X
                        JSR     head_vel
@move:
                        JSR     obj_move
                        JMP     bugs_update_next
@done:
                        JSR     obj_stop
                        LDA     #BS_RETURN
                        STA     ostate,X
                        JMP     bugs_update_next

; head_vel - velocity of bug X from its heading (0 down, 8 right, 16 up,
; 24 left), 2 steps a frame.  Keeps X.
head_vel:
                        LDY     b_head,X
                        LDA     sin32,Y
                        JSR     v_scale
                        LDA     tmp0
                        STA     ovxf,X
                        LDA     tmp1
                        STA     ovxi,X
                        LDA     b_head,X
                        CLC
                        ADC     #8              ; cos = sin a quarter turn on
                        AND     #31
                        TAY
                        LDA     sin32,Y
                        JSR     v_scale
                        LDA     tmp0
                        STA     ovyf,X
                        LDA     tmp1
                        STA     ovyi,X
                        RTS

; v_scale - signed A x 4 -> tmp1:tmp0 (8.8)
v_scale:
                        STA     tmp0
                        LDA     #0
                        LDY     tmp0
                        BPL     :+
                        LDA     #$FF
:
                        STA     tmp1
                        ASL     tmp0
                        ROL     tmp1
                        ASL     tmp0
                        ROL     tmp1
                        RTS

; 127 x sin(i x 360/32)
sin32:
                        .BYTE   0, 25, 49, 71, 90, 106, 117, 125, 127, 125, 117, 106, 90, 71, 49, 25
                        .BYTE   <0, <-25, <-49, <-71, <-90, <-106, <-117, <-125
                        .BYTE   <-127, <-125, <-117, <-106, <-90, <-71, <-49, <-25

bs_dead:
                        JMP     bugs_update_next

bs_form:
                        JSR     slot_xy
                        LDA     t16
                        STA     ox_lo,X
                        STZ     ox_hi,X
                        LDA     tmp3
                        STA     oy_lo,X
                        STZ     oy_hi,X
                        JMP     bugs_update_next

bs_pend:
                        INC     divers
                        JSR     slot_xy
                        LDA     t16
                        STA     ox_lo,X
                        STZ     ox_hi,X
                        LDA     tmp3
                        STA     oy_lo,X
                        STZ     oy_hi,X
                        DEC     b_timer,X
                        BNE     @r
                        JSR     start_peel
@r:
                        JMP     bugs_update_next

; peel: rise and curve outward under a steady pull down; dive once falling
bs_peel:
                        INC     divers
                        CLC
                        LDA     ovyf,X
                        ADC     #$10
                        STA     ovyf,X
                        LDA     ovyi,X
                        ADC     #0
                        STA     ovyi,X
                        BMI     @move
                        LDA     #BS_DIVE
                        STA     ostate,X
@move:
                        JSR     obj_move
                        JMP     bugs_update_next

bs_dive:
                        INC     divers
; fall faster up to the wave's dive speed
                        LDY     lvl             ; u16 = top speed; queens 3/8 slower
                        LDA     lv_dvf,Y
                        STA     u16
                        LDA     lv_dvi,Y
                        STA     u16+1
                        LDA     b_kind,X
                        CMP     #K_QUEEN
                        BNE     @acc
                        SEC
                        LDA     u16
                        SBC     #$60
                        STA     u16
                        BCS     @acc
                        DEC     u16+1
@acc:
                        CLC
                        LDA     ovyf,X
                        ADC     #$08
                        STA     ovyf,X
                        LDA     ovyi,X
                        ADC     #0
                        STA     ovyi,X
                        CMP     u16+1
                        BCC     @steer
                        BNE     @cap
                        LDA     ovyf,X
                        CMP     u16
                        BCC     @steer
@cap:
                        LDA     u16+1
                        STA     ovyi,X
                        LDA     u16
                        STA     ovyf,X
; steer: mites home on the ship, hornets weave either side of it
@steer:
                        LDA     ship_x
                        STA     t16
                        LDA     ship_x+1
                        STA     t16+1
                        LDA     b_kind,X
                        CMP     #K_HORNET
                        BNE     @aim
                        TXA                     ; hornet: aim 40 steps left or right,
                        ASL     A               ; changing sides every 64 frames
                        ASL     A
                        ASL     A
                        ASL     A
                        ADC     frame_ctr
                        AND     #$40
                        BEQ     @wl
                        CLC
                        LDA     t16
                        ADC     #40
                        STA     t16
                        BCC     @aim
                        INC     t16+1
                        BRA     @aim
@wl:
                        SEC
                        LDA     t16
                        SBC     #40
                        STA     t16
                        BCS     @aim
                        DEC     t16+1
@aim:
                        LDY     b_kind,X
                        LDA     steer_acc,Y
                        STA     tmp0
                        LDA     steer_max,Y
                        STA     tmp1
; right of the target? (x > t16)
                        LDA     t16
                        CMP     ox_lo,X
                        LDA     t16+1
                        SBC     ox_hi,X
                        BCC     @left           ; t16 < x
                        CLC
                        LDA     ovxf,X
                        ADC     tmp0
                        STA     ovxf,X
                        LDA     ovxi,X
                        ADC     #0
                        STA     ovxi,X
                        BMI     @move
                        BNE     @rcap           ; 1.x or more
                        LDA     ovxf,X
                        CMP     tmp1
                        BCC     @move
@rcap:
                        STZ     ovxi,X
                        LDA     tmp1
                        STA     ovxf,X
                        BRA     @move
@left:
                        SEC
                        LDA     ovxf,X
                        SBC     tmp0
                        STA     ovxf,X
                        LDA     ovxi,X
                        SBC     #0
                        STA     ovxi,X
                        BPL     @move
                        CMP     #$FF
                        BNE     @lcap           ; -2 or less
                        LDA     ovxf,X          ; -1 + f/256: too fast when 256 - f > max
                        BEQ     @lcap           ; (f = 0 is -1.0)
                        CLC
                        ADC     tmp1
                        BCS     @move
@lcap:
                        LDA     #$FF
                        STA     ovxi,X
                        SEC
                        LDA     #0
                        SBC     tmp1
                        STA     ovxf,X
@move:
                        JSR     obj_move
                        JSR     maybe_sting
; out through the bottom: back in from the top
                        LDA     oy_hi,X
                        BNE     @r
                        LDA     oy_lo,X
                        CMP     #168
                        BCC     @r
                        LDA     #<-24
                        STA     oy_lo,X
                        LDA     #$FF
                        STA     oy_hi,X
                        JSR     obj_stop
                        LDA     #BS_RETURN
                        STA     ostate,X
@r:
                        JMP     bugs_update_next

; sideways pull per frame (1/256) and top sideways speed (below 1.0)
steer_acc:
                        .BYTE   $0C, $10, $08   ; mite, hornet, queen
steer_max:
                        .BYTE   $E0, $F8, $A0

; return: glide straight to the place, 2 steps a frame each way
bs_return:
                        JSR     slot_xy
; x (bugs stay in 0-319, so 16-bit compare)
                        LDA     ox_lo,X
                        CMP     t16
                        LDA     ox_hi,X
                        SBC     t16+1
                        BCC     @right          ; x < place
                        SEC                     ; x >= place: d = x - place
                        LDA     ox_lo,X
                        SBC     t16
                        CMP     #3
                        BCC     @xset
                        LDA     ox_lo,X
                        SBC     #2
                        STA     ox_lo,X
                        BCS     @y
                        DEC     ox_hi,X
                        BRA     @y
@right:
                        SEC
                        LDA     t16
                        SBC     ox_lo,X
                        CMP     #3
                        BCC     @xset
                        CLC
                        LDA     ox_lo,X
                        ADC     #2
                        STA     ox_lo,X
                        BCC     @y
                        INC     ox_hi,X
                        BRA     @y
@xset:
                        LDA     t16
                        STA     ox_lo,X
                        STZ     ox_hi,X
; y: down from above the screen, or up or down on it
@y:
                        LDA     oy_hi,X
                        BMI     @down           ; still above the screen
                        LDA     oy_lo,X
                        CMP     tmp3
                        BEQ     @yset
                        BCS     @up             ; below the place
                        SEC
                        LDA     tmp3
                        SBC     oy_lo,X
                        CMP     #3
                        BCC     @yset
                        BRA     @down
@up:
                        SEC
                        SBC     tmp3
                        CMP     #3
                        BCC     @yset
                        SEC
                        LDA     oy_lo,X
                        SBC     #2
                        STA     oy_lo,X
                        BRA     @done
@down:
                        CLC
                        LDA     oy_lo,X
                        ADC     #2
                        STA     oy_lo,X
                        BCC     @done
                        INC     oy_hi,X
                        BRA     @done
@yset:
                        LDA     tmp3
                        STA     oy_lo,X
                        STZ     oy_hi,X
; home when both match
                        LDA     ox_lo,X
                        CMP     t16
                        BNE     @done
                        LDA     ox_hi,X
                        BNE     @done
                        JSR     obj_stop
                        LDA     #BS_FORM
                        STA     ostate,X
@done:
                        JMP     bugs_update_next

; the state routines return here (bugs_update's loop)
bugs_update_next:
                        LDX     obj
                        DEX
                        BMI     @r
                        JMP     bugs_update_loop
@r:
                        RTS

;----------------------------------------------------------------
; Dives
;----------------------------------------------------------------
; dive_sched - now and then send bugs down (not while the ship is out of
; play or before the wave has settled)
dive_sched:
                        LDA     ship_dead
                        ORA     ready_t
                        BNE     @r
                        DEC     dive_t
                        BNE     @r
                        LDY     lvl
                        LDA     lv_gap,Y
                        LDX     wave_type       ; hornet storm: a quarter sooner
                        CPX     #1
                        BNE     @s
                        STA     tmp0
                        LSR     A
                        LSR     A
                        EOR     #$FF
                        SEC
                        ADC     tmp0            ; gap - gap/4
@s:
                        LDX     hive_on         ; (the hive's six guards: no hurry-up)
                        BNE     @g
                        LDX     bugs_left       ; the last few attack twice as often
                        CPX     #6
                        BCS     @g
                        LSR     A
@g:
                        STA     dive_t
                        LDA     lv_maxd,Y       ; hornet storm: one more out at once
                        LDX     hive_on         ; the hive's guards: at most 2 out
                        BEQ     @hs
                        CMP     #2
                        BCC     @m
                        LDA     #2
                        BRA     @m
@hs:
                        LDX     wave_type
                        CPX     #1
                        BNE     @m
                        INC     A
@m:
                        CMP     divers
                        BEQ     @r
                        BCC     @r
; pick a bug that is in its place (a few tries)
                        LDA     #6
                        STA     tmp3
@try:
                        JSR     rand
                        AND     #31
                        CMP     #NBUGS
                        BCC     @i
                        SBC     #NBUGS
@i:
                        TAX
                        LDA     ostate,X
                        CMP     #BS_FORM
                        BEQ     @go
                        DEC     tmp3
                        BNE     @try
@r:
                        RTS
@go:
                        JSR     start_peel
                        PHX
                        LDA     #SFX_DIVE
                        JSR     sfx_play
                        PLX
; a hornet brings a hornet neighbour along a moment later; a queen
; brings the mites below either side of her
                        LDA     b_kind,X
                        BEQ     @r
                        CMP     #K_QUEEN
                        BEQ     @escort
                        STX     tmp3
                        LDA     b_col,X
                        CMP     #FCOLS-1
                        BCS     @lft
                        INX
                        LDA     #14
                        LDY     #K_HORNET
                        JSR     follow
                        BCS     @ed
@lft:
                        LDX     tmp3
                        LDA     b_col,X
                        BEQ     @ed
                        DEX
                        LDA     #14
                        LDY     #K_HORNET
                        JSR     follow
                        BRA     @ed
@escort:
                        STX     tmp3
                        LDA     b_col,X
                        BEQ     @er
                        TXA
                        CLC
                        ADC     #FCOLS-1        ; below left
                        TAX
                        LDA     #10
                        LDY     #K_MITE
                        JSR     follow
@er:
                        LDX     tmp3
                        LDA     b_col,X
                        CMP     #FCOLS-1
                        BCS     @ed
                        TXA
                        CLC
                        ADC     #FCOLS+1        ; below right
                        TAX
                        LDA     #20
                        LDY     #K_MITE
                        JSR     follow
@ed:
                        LDX     tmp3
                        RTS

; follow - bug X peels off after A frames if it is in its place and of
; kind Y.  C set if it does.  Keeps X.
follow:
                        STA     tmp0
                        STY     tmp1
                        LDA     ostate,X
                        CMP     #BS_FORM
                        BNE     @no
                        LDA     b_kind,X
                        CMP     tmp1
                        BNE     @no
                        LDA     #BS_PEND
                        STA     ostate,X
                        LDA     tmp0
                        STA     b_timer,X
                        SEC
                        RTS
@no:
                        CLC
                        RTS

; start_peel - bug X leaves the formation: up and outward.  Keeps X.
start_peel:
                        LDA     #BS_PEEL
                        STA     ostate,X
                        JSR     obj_stop
                        LDA     #$FE            ; vy = -1.25
                        STA     ovyi,X
                        LDA     #$C0
                        STA     ovyf,X
                        LDA     ox_lo,X         ; left half of the screen: peel left
                        CMP     #152
                        BCS     @r
                        LDA     #$FF            ; vx = -0.75
                        STA     ovxi,X
                        LDA     #$40
                        STA     ovxf,X
                        BRA     @f
@r:
                        STZ     ovxi,X          ; vx = +0.75
                        LDA     #$C0
                        STA     ovxf,X
@f:
                        JSR     rand            ; first stinger after 20-51 frames
                        AND     #31
                        CLC
                        ADC     #20
                        STA     b_fire,X
                        RTS

; maybe_sting - a diving bug X drops a stinger now and then.  Keeps X.
maybe_sting:
                        LDA     ship_dead
                        BNE     @r
                        DEC     b_fire,X
                        BNE     @r
                        LDY     lvl
                        JSR     rand
                        AND     #63
                        CLC
                        ADC     lv_fire,Y
                        STA     b_fire,X
                        LDA     oy_hi,X         ; only from the upper middle of the screen
                        BNE     @r
                        LDA     oy_lo,X
                        CMP     #16
                        BCC     @r
                        CMP     #112
                        BCS     @r
                        LDA     ox_lo,X
                        STA     t16
                        LDA     ox_hi,X
                        STA     t16+1
                        CLC
                        LDA     oy_lo,X
                        ADC     #8
                        JMP     sting_at
@r:
                        RTS

; sting_at - a stinger (if one is free) at x t16, y A (on screen).
; Keeps X.
sting_at:
                        STA     tmp2
                        LDY     #O_STING
@f:
                        LDA     ostate,Y
                        BEQ     @got
                        INY
                        CPY     #O_STING+NSTING
                        BNE     @f
                        RTS
@got:
                        STX     tmp3
                        TYA
                        TAX                     ; X = stinger
                        LDA     #1
                        STA     ostate,X
                        JSR     obj_stop
                        LDA     t16
                        STA     ox_lo,X
                        LDA     t16+1
                        STA     ox_hi,X
                        LDA     tmp2
                        STA     oy_lo,X
                        STZ     oy_hi,X
                        LDY     lvl
                        LDA     lv_svi,Y
                        STA     ovyi,X
                        LDA     lv_svf,Y
                        STA     ovyf,X
; lean a little toward the ship when it is well to one side
                        SEC
                        LDA     ship_x
                        SBC     ox_lo,X
                        STA     t16
                        LDA     ship_x+1
                        SBC     ox_hi,X
                        BMI     @sl
                        BNE     @sr
                        LDA     t16
                        CMP     #24
                        BCC     @done
@sr:
                        LDA     #$40
                        STA     ovxf,X
                        BRA     @done
@sl:
                        CMP     #$FF
                        BNE     @sl2
                        LDA     t16
                        CMP     #<-24
                        BCS     @done
@sl2:
                        LDA     #$FF
                        STA     ovxi,X
                        LDA     #$C0
                        STA     ovxf,X
@done:
                        LDX     tmp3
                        RTS

;----------------------------------------------------------------
; Stingers and shards
;----------------------------------------------------------------
stings_update:
                        LDX     #O_STING
@s:
                        LDA     ostate,X
                        BEQ     @n
                        JSR     obj_move
                        LDA     oy_hi,X
                        BNE     @off
                        LDA     oy_lo,X
                        CMP     #160
                        BCC     @n
@off:
                        STZ     ostate,X
@n:
                        INX
                        CPX     #O_STING+NSTING
                        BNE     @s
                        RTS

shards_update:
                        LDX     #O_SHARD
@s:
                        LDA     ostate,X
                        BEQ     @n
                        JSR     obj_move
                        CLC                     ; a little gravity
                        LDA     ovyf,X
                        ADC     #$06
                        STA     ovyf,X
                        LDA     ovyi,X
                        ADC     #0
                        STA     ovyi,X
@n:
                        INX
                        CPX     #O_SHARD+NSHARD
                        BNE     @s
                        RTS

;----------------------------------------------------------------
; Explosions: a burst sprite plus three shards
;----------------------------------------------------------------
; explode - burst at object X's place (its sprite position); A = 0
; small, 1 big, 2 shell pieces only (a queen's first hit).  Keeps X.
explode:
                        PHA
                        LDA     ox_lo,X
                        STA     t16
                        LDA     ox_hi,X
                        STA     t16+1
                        LDA     oy_lo,X
                        STA     u16
                        LDA     oy_hi,X
                        STA     u16+1
                        PLA
; explode_at - burst with its sprite at t16 (x), u16 (y); A = 0 small,
; 1 big (the ship: double size, longer).  Keeps X.
explode_at:
                        STA     tmp2
                        STX     tmp3
                        LDY     exp_next
                        LDA     exp_next
                        EOR     #1
                        STA     exp_next
                        LDA     tmp2            ; 2: shell pieces only, no burst
                        CMP     #2
                        BEQ     @sh
                        LDX     tmp2
                        LDA     ex_len,X
                        STA     exp_t,Y
                        STA     exp_len,Y
                        LDA     ex_div,X
                        STA     exp_div,Y
                        TXA
                        STA     exp_big,Y
                        LDA     t16
                        STA     exp_xlo,Y
                        LDA     t16+1
                        STA     exp_xhi,Y
                        LDA     u16
                        STA     exp_ylo,Y
                        LDA     u16+1
                        STA     exp_yhi,Y
                        LDA     tmp2
                        BEQ     @sh
; big: the double-size burst is centred, 8 steps up and left
                        SEC
                        LDA     exp_xlo,Y
                        SBC     #8
                        STA     exp_xlo,Y
                        LDA     exp_xhi,Y
                        SBC     #0
                        STA     exp_xhi,Y
                        SEC
                        LDA     exp_ylo,Y
                        SBC     #8
                        STA     exp_ylo,Y
                        LDA     exp_yhi,Y
                        SBC     #0
                        STA     exp_yhi,Y
; three shards from the same place (shard pixels are central)
@sh:
                        TYA
                        STA     tmp1            ; burst slot
                        ASL     A
                        ADC     tmp1            ; x3
                        CLC
                        ADC     #O_SHARD
                        TAX                     ; first shard object
                        LDY     #0
@k:
                        JSR     obj_stop
                        LDA     #1
                        STA     ostate,X
                        LDA     t16
                        STA     ox_lo,X
                        LDA     t16+1
                        STA     ox_hi,X
                        LDA     u16
                        STA     oy_lo,X
                        LDA     u16+1
                        STA     oy_hi,X
                        LDA     shv_xi,Y
                        STA     ovxi,X
                        JSR     rand            ; jitter the fractions
                        AND     #$7F
                        CLC
                        ADC     shv_xf,Y
                        STA     ovxf,X
                        BCC     @x
                        INC     ovxi,X
@x:
                        LDA     shv_yi,Y
                        STA     ovyi,X
                        JSR     rand
                        AND     #$7F
                        CLC
                        ADC     shv_yf,Y
                        STA     ovyf,X
                        BCC     @y
                        INC     ovyi,X
@y:
                        LDA     tmp2            ; life: 32 frames, 48 for a big one
                        CMP     #1
                        BNE     @ls
                        LDA     #48
                        BRA     @l
@ls:
                        LDA     #32
@l:
                        STA     sh_life-O_SHARD,X
                        INX
                        INY
                        CPY     #3
                        BNE     @k
                        LDA     tmp2
                        CMP     #2
                        BEQ     @q
                        JSR     boom_play
@q:
                        LDX     tmp3
                        RTS

;               SMALL  BIG
ex_len:
                        .BYTE   25,    45
ex_div:
                        .BYTE   5,     9

; shard velocities (before jitter of up to +0.5): up-left, up-right, up
shv_xi:
                        .BYTE   $FE, $01, $FF
shv_xf:
                        .BYTE   $80, $40, $C0   ; -1.5, +1.25, -0.25
shv_yi:
                        .BYTE   $FE, $FE, $FE
shv_yf:
                        .BYTE   $C0, $E0, $40   ; -1.25, -1.125, -1.75

; bursts_update - age the bursts, choose their frame and fade
bursts_update:
                        LDX     #1
@b:
                        LDA     exp_t,X
                        BEQ     @n
                        DEC     exp_t,X
                        SEC
                        LDA     exp_len,X
                        SBC     exp_t,X         ; frames so far
                        LDY     #0
@d:
                        CMP     exp_div,X
                        BCC     @f
                        SBC     exp_div,X
                        INY
                        BRA     @d
@f:
                        CPY     #5
                        BCC     @p
                        LDY     #4
@p:
                        TYA
                        CLC
                        ADC     #SP_BURST1
                        STA     exp_pat,X
                        LDA     burst_fade,Y
                        LDY     exp_big,X
                        BEQ     @s
                        ORA     #SPF_DOUBLE
@s:
                        STA     exp_flags,X
@n:
                        DEX
                        BPL     @b
                        RTS

; flags by frame: shown, color offset 0 (white core), then +1, +2 (redder)
burst_fade:
                        .BYTE   $01, $01, $11, $21, $21

;----------------------------------------------------------------
; objs_look - sprite patterns and flags for every object
;----------------------------------------------------------------
objs_look:
                        LDX     #NBUGS-1
@b:
                        LDA     ostate,X
                        BEQ     @hide
                        CMP     #BS_FORM
                        BEQ     @slow
                        CMP     #BS_PEND
                        BEQ     @slow
                        CMP     #BS_RETURN
                        BEQ     @slow
                        LDA     frame_ctr       ; flying: faster wings
                        LSR     A
                        LSR     A
                        BRA     @wing
@slow:
                        LDA     frame_ctr
                        LSR     A
                        LSR     A
                        LSR     A
@wing:
                        STX     tmp0
                        CLC
                        ADC     tmp0
                        AND     #1
                        LDY     b_kind,X
                        CLC
                        ADC     kind_pat,Y
                        CPY     #K_QUEEN
                        BNE     @pk
                        LDY     b_hp,X          ; a cracked shell
                        CPY     #2
                        BCS     @pk
                        CLC
                        ADC     #SP_QUEENX1-SP_QUEEN1
@pk:
                        STA     opat,X
                        LDA     #SPF_SHOWN
                        LDY     ostate,X        ; climbing out or looping up: upside down
                        CPY     #BS_PEEL
                        BEQ     @up
                        CPY     #BS_ENTER
                        BNE     @f
@up:
                        LDY     ovyi,X
                        BPL     @f
                        ORA     #SPF_FLIPV
@f:
                        STA     oflags,X
                        BRA     @n
@hide:
                        STZ     oflags,X
@n:
                        DEX
                        BPL     @b
; stingers
                        LDX     #O_STING
@s:
                        LDA     ostate,X
                        BEQ     @sh
                        LDA     #SP_STING
                        STA     opat,X
                        LDA     #SPF_SHOWN
@sh:
                        STA     oflags,X
                        INX
                        CPX     #O_STING+NSTING
                        BNE     @s
; shards: tumble, redden, vanish
                        LDX     #O_SHARD
@d:
                        LDA     ostate,X
                        BEQ     @dh
                        LDA     sh_life-O_SHARD,X
                        BEQ     @dead
                        DEC     sh_life-O_SHARD,X
                        LDA     frame_ctr
                        LSR     A
                        LSR     A
                        AND     #1
                        CLC
                        ADC     #SP_SHARD1
                        STA     opat,X
                        LDA     sh_life-O_SHARD,X
                        LDY     #$01
                        CMP     #20
                        BCS     @dl
                        LDY     #$11
                        CMP     #10
                        BCS     @dl
                        LDY     #$21
@dl:
                        TYA
                        BRA     @dh
@dead:
                        STZ     ostate,X
                        LDA     #0
@dh:
                        STA     oflags,X
                        INX
                        CPX     #O_SHARD+NSHARD
                        BNE     @d
                        RTS

kind_pat:
                        .BYTE   SP_MITE1, SP_HORNET1, SP_QUEEN1

;----------------------------------------------------------------
; Collisions
;----------------------------------------------------------------
; shot_hits - the shot against every bug; C set if it hit one
shot_hits:
                        LDX     #NBUGS-1
@b:
                        LDA     ostate,X
                        BEQ     @n
; x: shot_x - bx + 6 in 0..12
                        CLC
                        LDA     shot_x
                        ADC     #6
                        STA     t16
                        LDA     shot_x+1
                        ADC     #0
                        STA     t16+1
                        SEC
                        LDA     t16
                        SBC     ox_lo,X
                        STA     t16
                        LDA     t16+1
                        SBC     ox_hi,X
                        BNE     @n
                        LDA     t16
                        CMP     #13
                        BCS     @n
; y: shot_y - by + 5 in 0..18 (by may be negative)
                        CLC
                        LDA     shot_y
                        ADC     #5
                        STA     t16
                        LDA     #0
                        ADC     #0
                        STA     t16+1
                        SEC
                        LDA     t16
                        SBC     oy_lo,X
                        STA     t16
                        LDA     t16+1
                        SBC     oy_hi,X
                        BNE     @n
                        LDA     t16
                        CMP     #19
                        BCS     @n
                        JSR     kill_bug
                        SEC
                        RTS
@n:
                        DEX
                        BPL     @b
                        CLC
                        RTS

; kill_bug - bug X is destroyed: points, explosion.  Keeps X.
kill_bug:
                        LDA     b_hp,X
                        CMP     #2
                        BCC     @kill
                        DEC     b_hp,X          ; a queen's shell cracks
                        PHX
                        LDA     #SFX_CRACK
                        JSR     sfx_play
                        PLX
                        LDA     #2              ; shell pieces fly, no blast
                        JMP     explode
@kill:
                        LDA     ostate,X
                        LDY     #0              ; in place or gliding home: base points
                        CMP     #BS_PEEL
                        BCC     @p
                        CMP     #BS_RETURN
                        BEQ     @p
                        INY                     ; peeling, diving or looping in: double
@p:
                        TYA
                        LDY     b_kind,X
                        CLC
                        ADC     kind_sc,Y
                        TAY
                        PHX
                        JSR     add_score
                        PLX
                        LDA     #BS_DEAD
                        STA     ostate,X
                        STZ     oflags,X
                        DEC     bugs_left
                        LDA     b_kind,X        ; a queen goes up in a big blast
                        CMP     #K_QUEEN
                        BEQ     @big
                        LDA     #0
                        JMP     explode
@big:
                        LDA     #1
                        JMP     explode

kind_sc:
                        .BYTE   SC_MITE, SC_HORNET, SC_QUEEN

; near_ship - is object X within (dx, dy) of the ship?  Box: x - ship_x +
; tmp0 in 0..tmp1, y - SHIP_Y + tmp2 in 0..tmp3.  C set if so.  Keeps X.
near_ship:
                        CLC
                        LDA     ox_lo,X
                        ADC     tmp0
                        STA     t16
                        LDA     ox_hi,X
                        ADC     #0
                        STA     t16+1
                        SEC
                        LDA     t16
                        SBC     ship_x
                        STA     t16
                        LDA     t16+1
                        SBC     ship_x+1
                        BNE     @no
                        LDA     t16
                        CMP     tmp1
                        BEQ     @y
                        BCS     @no
@y:
                        CLC
                        LDA     oy_lo,X
                        ADC     tmp2
                        STA     t16
                        LDA     oy_hi,X
                        ADC     #0
                        STA     t16+1
                        SEC
                        LDA     t16
                        SBC     #SHIP_Y
                        STA     t16
                        LDA     t16+1
                        SBC     #0
                        BNE     @no
                        LDA     t16
                        CMP     tmp3
                        BEQ     @yes
                        BCS     @no
@yes:
                        SEC
                        RTS
@no:
                        CLC
                        RTS

; box sizes: plain ship, then with the shield up (dx, width, dy, height)
                        .MACRO  BOX dx, w, dy, h
                        LDA     #dx
                        STA     tmp0
                        LDA     #w
                        STA     tmp1
                        LDA     #dy
                        STA     tmp2
                        LDA     #h
                        STA     tmp3
                        .ENDMACRO

; collide - stingers and flying bugs against the ship (and its shield)
collide:
                        LDA     ship_dead
                        BEQ     @go
                        RTS
@go:
                        LDX     #O_STING
@s:
                        LDA     ostate,X
                        BEQ     @sn
                        LDA     shield_t
                        BEQ     @splain
                        BOX     16, 32, 24, 33
                        JSR     near_ship
                        BCC     @sn
                        STZ     ostate,X        ; the shield stops it
                        LDA     #SFX_BLOCK
                        JSR     sfx_play
                        BRA     @sn
@splain:
                        BOX     7, 14, 8, 17
                        JSR     near_ship
                        BCC     @sn
                        STZ     ostate,X
                        JMP     ship_hit
@sn:
                        INX
                        CPX     #O_STING+NSTING
                        BNE     @s
; bugs that are out of the formation
                        LDX     #NBUGS-1
@b:
                        LDA     ostate,X
                        CMP     #BS_PEEL
                        BCC     @bn
                        LDA     shield_t
                        BEQ     @bplain
                        BOX     20, 40, 26, 37
                        JSR     near_ship
                        BCC     @bn
                        JSR     kill_bug        ; flew into the shield
                        BRA     @bn
@bplain:
                        BOX     11, 22, 11, 22
                        JSR     near_ship
                        BCC     @bn
                        JSR     kill_bug        ; both go
                        JMP     ship_hit
@bn:
                        DEX
                        BPL     @b
                        RTS

;----------------------------------------------------------------
; rand - xorshift16 -> A (and seed)
;----------------------------------------------------------------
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

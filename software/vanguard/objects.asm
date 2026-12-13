;______________________________________________________________________________
;  objects.asm - raiders, their bolts, torpedoes, explosions; the view
;
;  Every moving thing is a slot of the o_* tables: 0-11 for raiders,
;  shots and explosions, PL (12) for the Vanguard.  Positions are whole
;  units (lo, hi 0-3: the sector wraps at 1024) and a fraction; velocities
;  8.8 signed, set from a heading by set_vel.
;______________________________________________________________________________

; obj_free - a free slot in X with C = 1, or C = 0 (Y kept)
obj_free:
        LDX     #NOBJ-1
@l:
        LDA     o_type,X
        BEQ     @y
        DEX
        BPL     @l
        CLC
        RTS
@y:
        SEC
        RTS

; copy_pos - slot X to where slot Y is
copy_pos:
        LDA     o_xf,Y
        STA     o_xf,X
        LDA     o_xl,Y
        STA     o_xl,X
        LDA     o_xh,Y
        STA     o_xh,X
        LDA     o_yf,Y
        STA     o_yf,X
        LDA     o_yl,Y
        STA     o_yl,X
        LDA     o_yh,Y
        STA     o_yh,X
        RTS

; stop_obj - slot X stands still
stop_obj:
        STZ     o_vxl,X
        STZ     o_vxh,X
        STZ     o_vyl,X
        STZ     o_vyh,X
        RTS

; set_vel - slot X moves along heading A at sine x mk / 256 units a
; frame (north is -y).  Keeps X and Y.
set_vel:
        PHY
        STA     sv_h
        TAY
        LDA     mk
        STA     mb
        LDA     sin_tab,Y
        JSR     smul
        LDA     mr
        STA     o_vxl,X
        LDA     mr+1
        STA     o_vxh,X
        LDA     sv_h
        CLC
        ADC     #64
        TAY
        LDA     mk
        STA     mb
        LDA     sin_tab,Y       ; cosine, then minus it
        EOR     #$FF
        INC     A
        JSR     smul
        LDA     mr
        STA     o_vyl,X
        LDA     mr+1
        STA     o_vyh,X
        PLY
        RTS

; move - slot X one frame along its velocity, wrapping.  Keeps X.
move:
        CLC
        LDA     o_xf,X
        ADC     o_vxl,X
        STA     o_xf,X
        LDA     o_xl,X
        ADC     o_vxh,X
        STA     o_xl,X
        LDA     #0
        LDY     o_vxh,X
        BPL     @x
        LDA     #$FF
@x:
        ADC     o_xh,X
        AND     #3
        STA     o_xh,X
        CLC
        LDA     o_yf,X
        ADC     o_vyl,X
        STA     o_yf,X
        LDA     o_yl,X
        ADC     o_vyh,X
        STA     o_yl,X
        LDA     #0
        LDY     o_vyh,X
        BPL     @y
        LDA     #$FF
@y:
        ADC     o_yh,X
        AND     #3
        STA     o_yh,X
        RTS

; rel_p - rx, ry = slot X less the Vanguard; rel_xy - slot X less slot
; Y.  Whole units, the shorter way round: -512..511.  Keeps X and Y.
rel_p:
        LDY     #PL
rel_xy:
        SEC
        LDA     o_xl,X
        SBC     o_xl,Y
        STA     rxl
        LDA     o_xh,X
        SBC     o_xh,Y
        JSR     wrap10
        STA     rxh
        SEC
        LDA     o_yl,X
        SBC     o_yl,Y
        STA     ryl
        LDA     o_yh,X
        SBC     o_yh,Y
        JSR     wrap10
        STA     ryh
        RTS
wrap10:
        AND     #3
        CMP     #2
        BCC     @r
        ORA     #$FC
@r:
        RTS

; rel4 - pdx, pdy = rx / 4, ry / 4 (signed bytes)
rel4:
        LDA     rxl
        STA     pdx
        LDA     rxh
        LSR     A
        ROR     pdx
        LSR     A
        ROR     pdx
        LDA     ryl
        STA     pdy
        LDA     ryh
        LSR     A
        ROR     pdy
        LSR     A
        ROR     pdy
        RTS

; near - C = 0 if |rx| and |ry| are both A or less (C = 1: not near).
; Keeps X and Y.
near:
        STA     nr_r
        PHY
        LDA     rxl
        LDY     rxh
        JSR     @one
        BCS     @r
        LDA     ryl
        LDY     ryh
        JSR     @one
@r:
        PLY
        RTS
@one:
        CPY     #0
        BEQ     @pos
        CPY     #$FF
        BNE     @no
        EOR     #$FF            ; |v| - 1
@pos:
        CMP     nr_r
        RTS
@no:
        SEC
        RTS

; cheb4 - the larger of |pdx|, |pdy|
cheb4:
        LDA     pdx
        JSR     abs8
        STA     nr_r
        LDA     pdy
        JSR     abs8
        CMP     nr_r
        BCS     @r
        LDA     nr_r
@r:
        RTS

; add_score - A hundreds (BCD) onto the score, and the high score
; follows it.  Keeps X and Y.
add_score:
        SED
        CLC
        ADC     score+1
        STA     score+1
        LDA     score+2
        ADC     #0
        STA     score+2
        CLD
        LDA     attract         ; (the demo's score is not a high score)
        BNE     @r
        LDA     score+2
        CMP     hiscore+2
        BCC     @r
        BNE     @hi
        LDA     score+1
        CMP     hiscore+1
        BCC     @r
@hi:
        LDA     score+1
        STA     hiscore+1
        LDA     score+2
        STA     hiscore+2
@r:
        RTS

;----------------------------------------------------------------
; The kinds of thing, by type (OT_*)
;----------------------------------------------------------------
;                 none  DART  BOLT  TORP  BURST WEDGE SHADE MINE  ROCK  POST  DEPOT
t_flags:  .BYTE   0, TF_RAIDER|TF_BEAM|TF_TORP, TF_BEAM, 0, 0
          .BYTE   TF_RAIDER|TF_BEAM|TF_TORP, TF_RAIDER|TF_BEAM|TF_TORP, TF_BEAM|TF_TORP, TF_BEAM|TF_TORP
          .BYTE   0, 0
t_speed:  .BYTE   0,    4,    0,    0,    0,    3,    5,    0,    0,    0,    0
t_fast:   .BYTE   0,    5,    0,    0,    0,    4,    6,    0,    0,    0,    0
t_turn:   .BYTE   0,    2,    0,    0,    0,    1,    3,    0,    0,    0,    0
t_hp:     .BYTE   0,    3,    1,    0,    0,    5,    1,    1,    3,    0,    0     ; beam hits (a torpedo always kills)
t_score:  .BYTE   0,    $01,  0,    0,    0,    $03,  $05,  $01,  0,    0,    0     ; hundreds, BCD
blip_col: .BYTE   0,    $09,  $05,  $0B,  $06,  $09,  $09,  $06,  $0C,  $0F,  $0B
t_pat:    .BYTE   0, SP_DART16, SP_BOLT1, SP_TORP1, SP_BURST1, SP_WEDGE16, SP_SHADE16, SP_MINE1, SP_ROCK16
          .BYTE   SP_POST16, SP_DEPOT16
t_kind:   .BYTE   0,    0,    1,    1,    2,    0,    0,    1,    3,    4,    4     ; pick_pat
        .ASSERT NTYPES = 11, error, "the type tables have eleven columns"
        .ASSERT OT_ROCK = 8 && OT_MINE = 7 && OT_SHADE = 6 && OT_WEDGE = 5, error, "type order"
        .ASSERT OT_POST = 9 && OT_DEPOT = 10, error, "type order"

;----------------------------------------------------------------
; objects_step - one frame for every slot
;----------------------------------------------------------------
objects_step:
        LDX     #NOBJ-1
@l:
        LDY     o_type,X
        BEQ     @n
        LDA     t_flags,Y
        AND     #TF_RAIDER
        BEQ     @b
        JSR     raider_step
        BRA     @n
@b:
        CPY     #OT_BOLT
        BNE     @t
        JSR     bolt_step
        BRA     @n
@t:
        CPY     #OT_TORP
        BNE     @m
        JSR     torp_step
        BRA     @n
@m:
        CPY     #OT_MINE
        BNE     @k
        JSR     mine_step
        BRA     @n
@k:
        CPY     #OT_ROCK
        BNE     @x
        JSR     rock_step
        BRA     @n
@x:
        CPY     #OT_BURST       ; (an outpost or the depot: nothing)
        BNE     @n
        DEC     o_t,X           ; an explosion: just its time
        BNE     @n
        STZ     o_type,X
@n:
        DEX
        BPL     @l
        RTS

;----------------------------------------------------------------
; raider_step - a raider (its type's speed, turn and weapons): close in
; on the Vanguard (each from its own slant), fire when lined up, break
; off when too near, come round again.  A Shade stays cloaked until it
; is in range, then shows itself to fire.
;----------------------------------------------------------------
raider_step:
        LDA     o_fl,X
        BEQ     @f0
        DEC     o_fl,X
@f0:
        LDA     o_cl,X
        BEQ     @c0
        DEC     o_cl,X
@c0:
        JSR     rel_p
        JSR     rel4
        LDA     pdx
        STA     at_dx
        LDA     pdy
        STA     at_dy
        JSR     bearing         ; the Vanguard to the raider
        EOR     #$80            ; the raider to the Vanguard
        STA     d_brg
        JSR     cheb4
        STA     d_dist
        LDA     o_st,X
        BNE     @evade
        LDA     d_dist          ; attacking
        CMP     #BREAK_RANGE
        BCS     @aim
        LDA     #1              ; too near: away for a while
        STA     o_st,X
        JSR     rand
        AND     #15
        CLC
        ADC     #24
        STA     o_t,X
        JSR     rand
        AND     #63
        SEC
        SBC     #32
        CLC
        ADC     d_brg
        EOR     #$80
        STA     o_eh,X
        BRA     @evade
@aim:
        LDA     d_brg
        CLC
        ADC     o_aux,X
        STA     d_want
        BRA     @turn
@evade:
        LDA     o_eh,X
        STA     d_want
        DEC     o_t,X
        BNE     @turn
        STZ     o_st,X
@turn:
        LDY     o_type,X
        LDA     t_turn,Y
        STA     d_rate
        SEC
        LDA     d_want
        SBC     o_h,X
        STA     d_diff
        BMI     @left
        CMP     d_rate
        BCC     @r1
        LDA     d_rate
@r1:
        CLC
        ADC     o_h,X
        STA     o_h,X
        BRA     @fly
@left:
        EOR     #$FF            ; |diff| - 1
        CMP     d_rate
        BCC     @l1
        LDA     d_rate
        DEC     A
@l1:
        EOR     #$FF            ; -(that + 1)
        CLC
        ADC     o_h,X
        STA     o_h,X
@fly:
        LDA     t_speed,Y
        PHA
        LDA     o_st,X
        BEQ     @sp
        PLA
        LDA     t_fast,Y
        PHA
@sp:
        PLA
        STA     mk
        LDA     o_h,X
        JSR     set_vel
        JSR     move
; a Shade: cloaked until it attacks in range
        LDA     o_type,X
        CMP     #OT_SHADE
        BNE     @fire0
        LDA     o_cl,X
        BNE     @fire0
        LDA     o_st,X
        BNE     @ram
        LDA     d_dist
        CMP     #FIRE_RANGE
        BCS     @ram
        LDA     #SHADE_SHOW
        STA     o_cl,X
        LDA     #SFX_DECLOAK
        JSR     sfx_soft
        BRA     @ram
; fire when lined up and in range
@fire0:
        LDA     o_cd,X
        BEQ     @fire
        DEC     o_cd,X
        BRA     @ram
@fire:
        LDA     p_dead
        ORA     o_st,X
        BNE     @ram
        LDA     d_dist
        CMP     #FIRE_RANGE
        BCS     @ram
        LDA     d_diff
        JSR     abs8
        CMP     #12
        BCS     @ram
        JSR     rand
        AND     #15
        CLC
        ADC     fire_wait
        STA     o_cd,X
        LDA     o_type,X
        CMP     #OT_WEDGE
        BEQ     @twin
        LDA     d_brg
        JSR     fire_bolt
        BRA     @ram
@twin:
        LDA     o_cd,X
        CLC
        ADC     #WEDGE_WAIT
        STA     o_cd,X
        LDA     d_brg
        SEC
        SBC     #WEDGE_SPREAD
        JSR     fire_bolt
        LDA     d_brg
        CLC
        ADC     #WEDGE_SPREAD
        JSR     fire_bolt
; ram the Vanguard
@ram:
        LDA     p_dead
        BNE     @r
        JSR     rel_p
        LDA     #RAM_DIST
        JSR     near
        BCS     @r
        JSR     kill_obj
        LDA     #RAM_DAMAGE
        JMP     player_damage
@r:
        RTS

; fire_bolt - raider X shoots along heading A (give or take).  Keeps X.
fire_bolt:
        STA     fb_h
        STX     fb_src
        LDY     #0              ; not too many at once
        LDX     #NOBJ-1
@c:
        LDA     o_type,X
        CMP     #OT_BOLT
        BNE     @c1
        INY
@c1:
        DEX
        BPL     @c
        CPY     #MAX_BOLTS
        BCS     @r
        JSR     obj_free
        BCC     @r
        LDY     fb_src
        JSR     copy_pos
        LDA     #OT_BOLT
        STA     o_type,X
        LDA     #BOLT_LIFE
        STA     o_t,X
        JSR     rand
        AND     #7
        SEC
        SBC     #3
        CLC
        ADC     fb_h
        STA     o_h,X
        LDA     #BOLT_SPEED
        STA     mk
        LDA     o_h,X
        JSR     set_vel
        LDA     #SFX_ENEMY
        JSR     sfx_soft
@r:
        LDX     fb_src
        RTS

; bolt_step - on until it runs out or reaches the Vanguard
bolt_step:
        JSR     move
        DEC     o_t,X
        BEQ     @gone
        LDA     p_dead
        BNE     @r
        JSR     rel_p
        LDA     #BOLT_DIST
        JSR     near
        BCS     @r
        STZ     o_type,X
        LDA     bolt_dmg        ; (grows with the shift)
        JMP     player_damage
@gone:
        STZ     o_type,X
@r:
        RTS

; torp_step - on until it runs out or meets something it can hit
torp_step:
        JSR     move
        DEC     o_t,X
        BEQ     @gone
        LDY     #NOBJ-1
@d:
        PHY
        LDA     o_type,Y
        TAY
        LDA     t_flags,Y
        PLY
        AND     #TF_TORP
        BEQ     @n
        JSR     rel_xy
        LDA     #TORP_DIST
        JSR     near
        BCS     @n
        PHX
        TYA
        TAX
        JSR     kill_obj
        PLX
        BRA     @gone
@n:
        DEY
        BPL     @d
        RTS
@gone:
        STZ     o_type,X
        RTS

; mine_step - a mine goes off when the Vanguard comes near
mine_step:
        LDA     p_dead
        BNE     @r
        JSR     rel_p
        LDA     #MINE_DIST
        JSR     near
        BCS     @r
        JSR     blow
        LDA     #MINE_DAMAGE
        JMP     player_damage
@r:
        RTS

; rock_step - an asteroid drifts; running into it hurts
rock_step:
        JSR     move
        LDA     p_dead
        BNE     @r
        JSR     rel_p
        LDA     #ROCK_DIST
        JSR     near
        BCS     @r
        JSR     blow
        LDA     #ROCK_DAMAGE
        JMP     player_damage
@r:
        RTS

; kill_obj - slot X destroyed by the Vanguard: its points, the raider
; count, and an explosion.  Keeps X.
kill_obj:
        LDY     o_type,X
        LDA     t_score,Y
        BEQ     @s
        JSR     add_score
@s:
        LDA     t_flags,Y
        AND     #TF_RAIDER
        BEQ     blow
        DEC     n_darts
; blow - slot X explodes.  Keeps X.
blow:
        JSR     to_burst
        LDA     #$90
        JMP     boom_play

; to_burst - slot X becomes an explosion where it is.  Keeps X.
to_burst:
        LDA     #OT_BURST
        STA     o_type,X
        LDA     #BURST_LIFE
        STA     o_t,X
        STZ     o_fl,X
        JMP     stop_obj

; spawn - a thing of type A: a raider somewhere on the far side of the
; sector, anything else at least 128 away.  C = 0 if no slot was free.
spawn:
        STA     sp_type
        JSR     obj_free
        BCS     @got
        RTS
@got:
        LDY     sp_type
        TYA
        STA     o_type,X
        LDA     t_hp,Y
        STA     o_hp,X
        STZ     o_st,X
        STZ     o_fl,X
        STZ     o_cl,X
        STZ     o_xf,X
        STZ     o_yf,X
        JSR     stop_obj
        LDA     t_flags,Y
        AND     #TF_RAIDER
        BEQ     @near
        LDA     #<384           ; x: 384-639 east of the Vanguard
        STA     sp_off
        LDA     #>384
        STA     sp_off+1
        JSR     rand
        BRA     @x
@near:
        LDA     #128            ; x: 128-638 east of the Vanguard
        STA     sp_off
        STZ     sp_off+1
        JSR     rand
        STA     tmp0
        JSR     rand
        CLC
        ADC     tmp0
        BCC     @x
        INC     sp_off+1
@x:
        CLC
        ADC     sp_off
        STA     sp_off
        BCC     @x1
        INC     sp_off+1
@x1:
        CLC
        LDA     o_xl+PL
        ADC     sp_off
        STA     o_xl,X
        LDA     o_xh+PL
        ADC     sp_off+1
        AND     #3
        STA     o_xh,X
        JSR     rand            ; y: anywhere
        STA     o_yl,X
        JSR     rand
        AND     #3
        STA     o_yh,X
        JSR     rand
        STA     o_h,X
        JSR     rand            ; a raider's slant on the attack: -8..7
        AND     #15
        SEC
        SBC     #8
        STA     o_aux,X
        JSR     rand
        AND     #63
        CLC
        ADC     #30
        STA     o_cd,X
        LDY     sp_type
        LDA     t_flags,Y
        AND     #TF_RAIDER
        BEQ     @rock
        INC     n_darts
        SEC
        RTS
@rock:
        CPY     #OT_ROCK
        BNE     @ok
        LDA     #1              ; an asteroid drifts half a unit a frame
        STA     mk
        LDA     o_h,X
        JSR     set_vel
@ok:
        SEC
@r:
        RTS

; count - how many of type A there are -> A
count:
        STA     sp_type
        LDY     #0
        LDX     #NOBJ-1
@l:
        LDA     o_type,X
        CMP     sp_type
        BNE     @n
        INY
@n:
        DEX
        BPL     @l
        TYA
        RTS

;----------------------------------------------------------------
; beam_check - the beam fired this frame: it strikes the nearest thing
; it can hit in range on the crosshair's line (as last drawn), for
; beam_dmg.  An asteroid in the way shields what is behind it.
;----------------------------------------------------------------
beam_check:
        LDA     beam_fire
        BNE     @go
        RTS
@go:
        STZ     beam_fire
        LDA     #$FF
        STA     bc_best
        STA     bc_slot
        LDX     #NOBJ-1
@l:
        LDA     o_vis,X
        BEQ     @n
        LDY     o_type,X
        LDA     t_flags,Y
        AND     #TF_BEAM
        BEQ     @n
        LDA     o_fu,X
        CMP     #BEAM_RANGE
        BCS     @n
        CMP     bc_best
        BCS     @n
        LDA     o_qx,X
        JSR     abs8
        CMP     #BEAM_WIDTH
        BCS     @n
        LDA     o_fu,X
        STA     bc_best
        STX     bc_slot
@n:
        DEX
        BPL     @l
        LDX     bc_slot
        BMI     @r
        LDA     o_type,X
        CMP     #OT_BOLT
        BNE     @hit
        JMP     to_burst        ; a bolt, gone
@hit:
        CMP     #OT_SHADE       ; a Shade hit while cloaked shows itself
        BNE     @hp
        LDA     #SHADE_SHOW
        STA     o_cl,X
@hp:
        SEC
        LDA     o_hp,X
        SBC     beam_dmg
        BEQ     @kill
        BCC     @kill
        STA     o_hp,X
        LDA     #8              ; damaged: it flickers
        STA     o_fl,X
        RTS
@kill:
        JMP     kill_obj
@r:
        RTS

;----------------------------------------------------------------
; view - the scanner's blips and the forward view, for this frame
;----------------------------------------------------------------
view:
        LDY     o_h+PL
        LDA     sin_tab,Y
        STA     hsin
        LDA     sin_tab+64,Y
        STA     hcos
        LDX     #NOBJ-1
@o:
        STZ     s_fl+SPR_OBJ,X
        STZ     o_vis,X
        LDA     o_type,X
        BEQ     @n
        JSR     view_obj
@n:
        DEX
        BPL     @o
        JSR     view_ship
        JSR     view_stars
        JMP     view_dust

; cloaked - Z = 0 if slot X is a cloaked Shade
cloaked:
        LDA     o_type,X
        CMP     #OT_SHADE
        BNE     @no
        LDA     o_cl,X
        BNE     @no
        LDA     #1
        RTS
@no:
        LDA     #0
        RTS

; view_obj - slot X: its blip, and its sprite if it is in view
view_obj:
        JSR     rel_p
        JSR     rel4
        LDA     map_on          ; no blips under the map
        BNE     @proj
        JSR     cloaked         ; no blip while cloaked
        BNE     @proj
        LDA     o_type,X        ; a mine's blip blinks
        CMP     #OT_MINE
        BNE     @blip
        LDA     frame_ctr
        AND     #16
        BEQ     @proj
@blip:
        LDA     pdx             ; blip: the sector at 1/8, the Vanguard
        CMP     #$80            ; in the middle
        ROR     A
        CLC
        ADC     #SC_X0+64
        STA     dot_x
        STZ     dot_x+1
        LDA     pdy
        CMP     #$80
        ROR     A
        CLC
        ADC     #SC_Y0+64
        STA     dot_y
        LDY     o_type,X
        LDA     blip_col,Y
        JSR     add_cell
@proj:
        STZ     pz              ; raiders weave a little up and down
        STZ     pz+1
        LDY     o_type,X
        LDA     t_flags,Y
        AND     #TF_RAIDER
        BEQ     @z
        TXA
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        STA     vo_t
        LDA     frame_ctr
        ASL     A
        ASL     A
        CLC
        ADC     vo_t
        TAY
        LDA     sin_tab,Y       ; +-127: z +-8 units, pz = z x 32
        STA     pz
        BPL     @zp
        DEC     pz+1
@zp:
        ASL     pz
        ROL     pz+1
@z:
        JSR     project
        BCS     @in
        RTS
@in:
        LDA     fu
        STA     o_fu,X
        LDA     pq
        STA     o_qx,X
        LDA     #1
        STA     o_vis,X
        JSR     pick_pat        ; -> vo_pat, vo_flag
; inside the panel?
        LDY     #0
        LDA     vo_flag
        AND     #SPF_DOUBLE
        BEQ     @sz
        INY
@sz:
        LDA     pq
        JSR     abs8
        CMP     lim_x,Y
        BCS     @hide
        LDA     pqy
        JSR     abs8
        CMP     lim_y,Y
        BCS     @hide
        LDA     o_fl,X          ; damaged: every other frame
        BEQ     @show
        LDA     frame_ctr
        LSR     A
        BCS     @hide
@show:
        LDA     pq
        JSR     set_cx
        SEC
        LDA     dot_x
        SBC     half,Y
        STA     s_xl+SPR_OBJ,X
        LDA     dot_x+1
        SBC     #0
        STA     s_xh+SPR_OBJ,X
        SEC
        LDA     #CY
        SBC     pqy
        SEC
        SBC     half,Y
        STA     s_yl+SPR_OBJ,X
        STZ     s_yh+SPR_OBJ,X
        LDA     vo_pat
        STA     s_pat+SPR_OBJ,X
        LDA     vo_flag
        STA     s_fl+SPR_OBJ,X
@hide:
        RTS

; sprites of 16 (single) or 32 (double) steps: half, and how far from
; the middle they may be and stay inside the forward view
half:           .BYTE   8, 16
lim_x:          .BYTE   83, 75
lim_y:          .BYTE   73, 65
        .ASSERT CX - 82 - 8 >= FV_X0, error, "a sprite would cross the panel's edge"
        .ASSERT CX + 82 + 8 <= 320, error, "a sprite would run off the right"

; pick_pat - slot X's pattern by kind and distance (fu, units of 4):
; ships and asteroids in four sizes (double when very near), shots and
; mines in three, explosions by age.  A cloaked Shade is its outline.
pick_pat:
        LDA     #SPF_SHOWN
        STA     vo_flag
        LDY     o_type,X
        LDA     t_pat,Y
        STA     vo_pat
        LDA     t_kind,Y
        BEQ     @ship
        CMP     #1
        BEQ     @small
        CMP     #2
        BNE     @k3
        JMP     @burst
@k3:
        CMP     #4              ; an outpost or the depot: sized like an
        BEQ     @big            ; asteroid, but it does not tumble
@rock:                          ; an asteroid: bigger, so nearer sizes reach further; it tumbles
        LDA     frame_ctr
        LSR     A
        LSR     A
        LSR     A
        STA     vo_t
        TXA
        CLC
        ADC     vo_t
        AND     #3
        TAY
        LDA     tumble,Y
        ORA     #SPF_SHOWN
        STA     vo_flag
@big:
        LDA     fu
        CMP     #24
        BCC     @dbl
        LDY     #0
        CMP     #50
        BCC     @add
        INY
        CMP     #90
        BCC     @add
        INY
        CMP     #130
        BCC     @add
        INY
        BRA     @add
@ship:
        JSR     cloaked
        BEQ     @s0
        LDA     #SP_GHOST16
        STA     vo_pat
@s0:
        LDA     fu
        CMP     #16
        BCC     @dbl
        LDY     #0
        CMP     #40
        BCC     @add
        INY
        CMP     #70
        BCC     @add
        INY
        CMP     #110
        BCC     @add
        INY
        BRA     @add
@dbl:
        LDA     vo_flag
        ORA     #SPF_DOUBLE
        STA     vo_flag
        RTS
@small:
        LDY     #0
        LDA     fu
        CMP     #30
        BCC     @add
        INY
        CMP     #70
        BCC     @add
        INY
@add:
        TYA
        CLC
        ADC     vo_pat
        STA     vo_pat
        RTS
@burst:
        LDA     fu
        CMP     #40
        BCS     @b1
        LDA     #SPF_SHOWN|SPF_DOUBLE
        STA     vo_flag
@b1:
        SEC                     ; BURST1-5 as it ages: (life - t) / 3
        LDA     #BURST_LIFE
        SBC     o_t,X
        LDY     #0
@b2:
        CMP     #3
        BCC     @add
        SBC     #3
        INY
        CPY     #4
        BNE     @b2
        BRA     @add
        .ASSERT SP_DART12 = SP_DART16+1 && SP_DART8 = SP_DART12+1 && SP_DART4 = SP_DART8+1, error, "dart sizes in a row"
        .ASSERT SP_WEDGE4 = SP_WEDGE16+3 && SP_SHADE4 = SP_SHADE16+3 && SP_GHOST4 = SP_GHOST16+3, error, "raider sizes in a row"
        .ASSERT SP_ROCK4 = SP_ROCK16+3 && SP_MINE3 = SP_MINE1+2, error, "sizes in a row"
        .ASSERT SP_POST4 = SP_POST16+3 && SP_DEPOT4 = SP_DEPOT16+3, error, "station sizes in a row"
        .ASSERT SP_BURST5 = SP_BURST1+4, error, "bursts in a row"

tumble:         .BYTE   0, SPF_FLIPH, SPF_FLIPH|SPF_FLIPV, SPF_FLIPV

; set_cx - dot_x = CX + A (signed).  Keeps X and Y.
set_cx:
        STA     dot_x
        LDA     #0
        BIT     dot_x
        BPL     @p
        LDA     #$FF
@p:
        STA     dot_x+1
        CLC
        LDA     dot_x
        ADC     #<CX
        STA     dot_x
        LDA     dot_x+1
        ADC     #>CX
        STA     dot_x+1
        RTS

; view_ship - the Vanguard on the scanner: the middle, turned to the
; heading (16 ways from five drawings and flips)
view_ship:
        STZ     s_fl+SPR_SCAN
        LDA     p_dead
        ORA     map_on          ; (not over the map)
        BNE     @r
        LDA     o_h+PL
        CLC
        ADC     #8
        LSR     A
        LSR     A
        LSR     A
        LSR     A
        TAY
        LDA     ship_pat,Y
        STA     s_pat+SPR_SCAN
        LDA     ship_flip,Y
        ORA     #SPF_SHOWN
        STA     s_fl+SPR_SCAN
        LDA     #SC_X0+64-8
        STA     s_xl+SPR_SCAN
        STZ     s_xh+SPR_SCAN
        LDA     #SC_Y0+64-8
        STA     s_yl+SPR_SCAN
        STZ     s_yh+SPR_SCAN
@r:
        RTS

ship_pat:
        .BYTE   SP_CRUISER0, SP_CRUISER1, SP_CRUISER2, SP_CRUISER3
        .BYTE   SP_CRUISER4, SP_CRUISER3, SP_CRUISER2, SP_CRUISER1
        .BYTE   SP_CRUISER0, SP_CRUISER1, SP_CRUISER2, SP_CRUISER3
        .BYTE   SP_CRUISER4, SP_CRUISER3, SP_CRUISER2, SP_CRUISER1
ship_flip:
        .BYTE   0, 0, 0, 0, 0
        .BYTE   SPF_FLIPV, SPF_FLIPV, SPF_FLIPV, SPF_FLIPV
        .BYTE   SPF_FLIPH|SPF_FLIPV, SPF_FLIPH|SPF_FLIPV, SPF_FLIPH|SPF_FLIPV, SPF_FLIPH|SPF_FLIPV
        .BYTE   SPF_FLIPH, SPF_FLIPH, SPF_FLIPH

; view_stars - far stars: fixed bearings, seen when within 25 of the
; heading (the view is about 50 wide): x = 3.5 x the difference
view_stars:
        LDX     #NFAR-1
@l:
        SEC
        LDA     fs_b,X
        SBC     o_h+PL
        STA     vo_t
        CLC
        ADC     #25
        CMP     #51
        BCS     @n
        LDA     vo_t            ; 4d - d/2
        CMP     #$80
        ROR     A
        STA     vo_t2
        LDA     vo_t
        ASL     A
        ASL     A
        SEC
        SBC     vo_t2
        JSR     set_cx
        LDA     fs_y,X
        STA     dot_y
        LDA     fs_c,X
        JSR     add_cell
@n:
        DEX
        BPL     @l
        RTS

; view_dust - near dust, a 256-unit pattern repeated over the sector, in
; full perspective (it shows the Vanguard's speed)
view_dust:
        LDX     #NDUST-1
@l:
        SEC
        LDA     ds_x,X
        SBC     o_xl+PL
        STA     pdx
        SEC
        LDA     ds_y,X
        SBC     o_yl+PL
        STA     pdy
        LDA     ds_z,X          ; pz = z x 128
        CMP     #$80
        ROR     A
        STA     pz+1
        LDA     #0
        ROR     A
        STA     pz
        JSR     project
        BCC     @n
        LDA     pq
        JSR     abs8
        CMP     #88
        BCS     @n
        LDA     pqy
        JSR     abs8
        CMP     #78
        BCS     @n
        LDA     pq
        JSR     set_cx
        SEC
        LDA     #CY
        SBC     pqy
        STA     dot_y
        LDA     fu              ; nearer is brighter
        LDY     #2
        CMP     #32
        BCC     @c
        DEY
        CMP     #72
        BCC     @c
        DEY
@c:
        LDA     dust_col,Y
        JSR     add_cell
@n:
        DEX
        BPL     @l
        RTS

; stars_init - the far stars and the dust, at random
stars_init:
        LDX     #NFAR-1
@f:
        JSR     rand
        STA     fs_b,X
        JSR     rand
        AND     #127
        STA     vo_t
        JSR     rand
        AND     #15
        CLC
        ADC     vo_t
        ADC     #8
        STA     fs_y,X
        JSR     rand
        AND     #3
        TAY
        LDA     star_col,Y
        STA     fs_c,X
        DEX
        BPL     @f
        LDX     #NDUST-1
@d:
        JSR     rand
        STA     ds_x,X
        JSR     rand
        STA     ds_y,X
        JSR     rand
        AND     #63
        SEC
        SBC     #32
        STA     ds_z,X
        DEX
        BPL     @d
        RTS

dust_col:       .BYTE   1, $0C, 3
star_col:       .BYTE   1, $0C, $0C, 3

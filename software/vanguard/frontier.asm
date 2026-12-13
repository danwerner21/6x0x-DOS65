;______________________________________________________________________________
;  frontier.asm - the frontier: sixteen sectors, outposts, the depot,
;  raider fleets, jumps, the patrol shift, and the map
;
;  The frontier is 4 x 4 sectors, A1 (top left) to D4; raiders come in
;  from the top edge.  Only the Vanguard's sector is flown in; the rest
;  are counts: sec_raid (raiders) and sec_post (an outpost's health).
;  Every FLEET_SECS the fleets move toward the nearest outpost, and an
;  outpost with raiders in its sector loses health.  The shift lasts
;  SHIFT_SECS; each outpost still standing then pays a bonus.  The game
;  is lost when the last outpost falls (or the last ship).
;
;  M swaps the scanner for the map; arrows pick a sector and J jumps
;  (energy by distance).  At the depot, stop beside it to dock: repairs,
;  energy and torpedoes.
;______________________________________________________________________________

post_secs:      .BYTE   6, 8, 11, 14            ; C2 A3 D3 C4
        .ASSERT NPOSTS = 4, error, "post_secs has four outposts"

;----------------------------------------------------------------
; frontier_start - a new game: the outposts built, raiders on the far
; side, the Vanguard at the depot
;----------------------------------------------------------------
frontier_start:
        LDX     #NSECT-1
@c:
        STZ     sec_raid,X
        STZ     sec_post,X
        DEX
        BPL     @c
        LDA     #1
        STA     shift
        LDA     #DEPOT_SEC
        STA     cur_sec
        STA     map_cur
        STZ     in_sector
        STZ     map_on
        STZ     map_redraw
        STZ     jump_t
        STZ     docked
        STZ     fallen
        STZ     cur_dx
        STZ     cur_dy
        LDA     #FLEET_SECS
        STA     fleet_t
        LDA     #3
        STA     reinf_t
        JSR     shift_setup
        LDA     #DEPOT_SEC
        JMP     enter_sector

; shift_setup - the outposts rebuilt, more raiders on the far side (rows
; 1-2), the clock set, the raiders' fire rate and bolt damage for this
; shift
shift_setup:
        LDX     #NPOSTS-1
@p:
        LDY     post_secs,X
        LDA     #POST_FULL
        STA     sec_post,Y
        DEX
        BPL     @p
        LDA     #NPOSTS
        STA     n_posts
        LDA     shift           ; raiders: 4 + 2 x shift, 16 at most
        CMP     #6
        BCC     @n
        LDA     #6
@n:
        ASL     A
        CLC
        ADC     #4
        STA     ss_n
@r:
        JSR     rand
        AND     #7
        CMP     cur_sec
        BNE     @r1
        EOR     #4              ; (not where the Vanguard is)
@r1:
        TAX
        LDA     sec_raid,X
        CMP     #SECT_MAX
        BCS     @r2
        INC     sec_raid,X
@r2:
        DEC     ss_n
        BNE     @r
        LDA     #SHIFT_SECS
        STA     shift_secs
        LDA     #FPS
        STA     sec_t
        LDA     shift           ; fire_wait = 50 - 6 x shift, 20 at least
        CMP     #5              ; (44, 38, 32, 26, 20)
        BCC     @f
        LDA     #5
@f:
        STA     tmp0
        ASL     A
        ADC     tmp0
        ASL     A
        STA     tmp0
        SEC
        LDA     #50
        SBC     tmp0
        STA     fire_wait
        LDA     shift           ; a bolt's damage: 8 + 2 x shift, 20 at
        CMP     #6              ; most (10, 12, ... 20)
        BCC     @d
        LDA     #6
@d:
        ASL     A
        ADC     #8
        STA     bolt_dmg
        RTS

;----------------------------------------------------------------
; enter_sector - into sector A: the raiders left behind are counted back
; into the old one; the new one's outpost or depot, raiders, asteroids
; and mines are set out round the Vanguard (in the middle, heading kept)
;----------------------------------------------------------------
enter_sector:
        STA     es_new
        LDA     in_sector
        BEQ     @first
        LDX     cur_sec
        LDA     n_darts
        STA     sec_raid,X
@first:
        LDA     #1
        STA     in_sector
        LDA     es_new
        STA     cur_sec
        STA     map_cur
        LDX     #NOBJ-1
@c:
        STZ     o_type,X
        DEX
        BPL     @c
        STZ     n_darts
        STZ     docked
        LDA     #$FF
        STA     depot_slot
        STZ     o_xf+PL
        STZ     o_yf+PL
        STZ     o_xl+PL
        STZ     o_yl+PL
        LDA     #2
        STA     o_xh+PL
        STA     o_yh+PL
; an outpost or the depot, 150 north of the middle
        LDX     cur_sec
        LDA     sec_post,X
        BEQ     @dp
        LDA     #OT_POST
        JSR     place_station
@dp:
        LDA     cur_sec
        CMP     #DEPOT_SEC
        BNE     @rd
        LDA     #OT_DEPOT
        JSR     place_station
        STX     depot_slot
; its raiders, now flown
@rd:
        LDX     cur_sec
        LDA     sec_raid,X
        STA     es_n
        STZ     sec_raid,X
@rl:
        LDA     es_n
        BEQ     @rocks
        JSR     spawn_raider
        DEC     es_n
        BRA     @rl
@rocks:
        JSR     rand            ; asteroids: 0-3
        AND     #3
        STA     es_n
@kl:
        LDA     es_n
        BEQ     @mines
        LDA     #OT_ROCK
        JSR     spawn
        DEC     es_n
        BRA     @kl
@mines:
        LDX     cur_sec         ; mines: none by an outpost or the depot;
        LDA     sec_post,X      ; else 0-3, at most the shift number
        BNE     @say
        CPX     #DEPOT_SEC
        BEQ     @say
        JSR     rand
        AND     #3
        CMP     shift
        BCC     @m0
        LDA     shift
@m0:
        STA     es_n
@ml:
        LDA     es_n
        BEQ     @say
        LDA     #OT_MINE
        JSR     spawn
        DEC     es_n
        BRA     @ml
; "SECTOR B3 - OUTPOST - 3 RAIDERS"
@say:
        LDA     n_darts
        STA     was_hostile
        JSR     mb_start
        LDA     #<s_sector
        LDY     #>s_sector
        JSR     mb_str
        LDA     cur_sec
        JSR     mb_name
        LDX     cur_sec
        LDA     sec_post,X
        BEQ     @s1
        LDA     #<s_dpost
        LDY     #>s_dpost
        JSR     mb_str
@s1:
        LDA     cur_sec
        CMP     #DEPOT_SEC
        BNE     @s2
        LDA     #<s_ddepot
        LDY     #>s_ddepot
        JSR     mb_str
@s2:
        LDA     n_darts
        BEQ     @quiet
        LDA     #<s_dash
        LDY     #>s_dash
        JSR     mb_str
        LDA     n_darts
        JSR     mb_dec
        LDA     #<s_raiders2
        LDY     #>s_raiders2
        JSR     mb_str
        LDA     #TC_BAD
        STA     msg_color
        JMP     mb_say
@quiet:
        LDA     #<s_quiet
        LDY     #>s_quiet
        JSR     mb_str
        JMP     mb_say

; place_station - an outpost or depot (type A) 150 north of the middle
; -> X
place_station:
        PHA
        JSR     obj_free
        PLA
        BCC     @r
        STA     o_type,X
        STZ     o_hp,X
        STZ     o_fl,X
        JSR     stop_obj
        STZ     o_xf,X
        STZ     o_yf,X
        STZ     o_xl,X
        LDA     #2
        STA     o_xh,X
        LDA     #<(512-150)
        STA     o_yl,X
        LDA     #>(512-150)
        STA     o_yh,X
@r:
        RTS

; spawn_raider - a raider of a kind picked by the shift: Wedges and
; Shades grow commoner (at most MAX_DARTS flown)
spawn_raider:
        LDA     n_darts
        CMP     #MAX_DARTS
        BCS     @r
        LDA     shift           ; Wedge: (shift + 1) in 16, 5 at most
        INC     A
        CMP     #6
        BCC     @w
        LDA     #5
@w:
        STA     sr_w
        LDA     shift           ; Shade: shift in 16, 4 at most
        CMP     #5
        BCC     @s
        LDA     #4
@s:
        CLC
        ADC     sr_w
        STA     sr_s
        JSR     rand
        AND     #15
        LDY     #OT_WEDGE
        CMP     sr_w
        BCC     @go
        LDY     #OT_SHADE
        CMP     sr_s
        BCC     @go
        LDY     #OT_DART
@go:
        TYA
        JMP     spawn
@r:
        RTS

;----------------------------------------------------------------
; sector_check - every frame: the last raider here gone
;----------------------------------------------------------------
sector_check:
        LDA     was_hostile
        BEQ     @r
        LDA     n_darts
        ORA     p_dead
        BNE     @r
        STZ     was_hostile
        LDA     #$05            ; 500
        JSR     add_score
        LDA     #TC_GOOD
        STA     msg_color
        LDA     #<s_clear
        LDY     #>s_clear
        JSR     say
        LDA     #SFX_CLEAR
        JMP     sfx_play
@r:
        RTS

;----------------------------------------------------------------
; frontier_tick - every frame: the shift clock and the fleets
;----------------------------------------------------------------
frontier_tick:
        DEC     sec_t
        BNE     @r
        LDA     #FPS
        STA     sec_t
        DEC     shift_secs
        BNE     @f
        JSR     shift_end
@f:
        DEC     fleet_t
        BNE     @r
        LDA     #FLEET_SECS
        STA     fleet_t
        JMP     fleet_tick
@r:
        RTS
        .ASSERT SHIFT_SECS < 256, error, "shift_secs is a byte"

; shift_end - the shift is over: 500 for each outpost standing, then a
; new shift (outposts rebuilt, more raiders, faster fire)
shift_end:
        LDX     n_posts
        BEQ     @nb
@b:
        LDA     #$05
        JSR     add_score
        DEX
        BNE     @b
@nb:
        JSR     mb_start
        LDA     #<s_shift
        LDY     #>s_shift
        JSR     mb_str
        LDA     shift
        JSR     mb_dec
        LDA     #<s_held
        LDY     #>s_held
        JSR     mb_str
        LDA     n_posts
        JSR     mb_dec
        LDA     #<s_of4
        LDY     #>s_of4
        JSR     mb_str
        LDA     #TC_GOOD
        STA     msg_color
        JSR     mb_say
        LDA     #SONG_START
        JSR     mus_start
        LDA     shift
        CMP     #99
        BCS     @s
        INC     shift
@s:
        JSR     shift_setup
        LDX     cur_sec         ; an outpost rebuilt here: put it back
        LDA     sec_post,X
        BEQ     @r
        LDA     #OT_POST
        JSR     count
        BNE     @r
        LDA     #OT_POST
        JMP     place_station
@r:
        RTS

;----------------------------------------------------------------
; fleet_tick - (every FLEET_SECS) outposts with raiders in their sector lose health; two
; fleets move a sector toward the nearest outpost; every third tick
; more raiders come in on the far edge
;----------------------------------------------------------------
fleet_tick:
        STZ     ft_said
        LDX     #NSECT-1
@p:
        LDA     sec_post,X
        BEQ     @pn
        LDA     sec_raid,X
        CPX     cur_sec
        BNE     @pr
        LDA     n_darts
@pr:
        CMP     #0
        BEQ     @pn
        DEC     sec_post,X
        BNE     @hit
        DEC     n_posts         ; destroyed
        PHX
        LDA     #<s_post
        LDY     #>s_post
        JSR     post_msg
        LDA     #<s_destroyed
        LDY     #>s_destroyed
        JSR     mb_str
        JSR     mb_say
        LDA     #SFX_DAMAGE
        JSR     sfx_play
        PLX
        LDA     #1
        STA     ft_said
        BRA     @pn
@hit:
        LDA     ft_said
        BNE     @pn
        INC     ft_said
        PHX
        LDA     #<s_post
        LDY     #>s_post
        JSR     post_msg
        LDA     #<s_attack
        LDY     #>s_attack
        JSR     mb_str
        JSR     mb_say
        LDA     #SFX_ALERT
        JSR     sfx_soft
        PLX
@pn:
        DEX
        BPL     @p
        LDA     n_posts
        BNE     @mv
        LDA     #1
        STA     fallen
        RTS
@mv:
        JSR     fleet_move
        JSR     fleet_move
        DEC     reinf_t
        BNE     @r
        LDA     #3
        STA     reinf_t
        JSR     rand            ; a top-row sector (not the Vanguard's)
        AND     #3
        CMP     cur_sec
        BEQ     @r
        TAX
        JSR     @one
        LDA     shift
        CMP     #3
        BCC     @r
@one:
        LDA     sec_raid,X
        CMP     #SECT_MAX
        BCS     @r
        INC     sec_raid,X
@r:
        RTS

; post_msg - msg_buf = string A/Y + sector X's name, in red (keeps X)
post_msg:
        PHA
        PHY
        JSR     mb_start
        PLY
        PLA
        JSR     mb_str
        TXA
        JSR     mb_name
        LDA     #TC_BAD
        STA     msg_color
        RTS

; fleet_move - the raiders of a random sector (not the Vanguard's, not
; already at an outpost) move up to two a sector toward the nearest
; outpost; into the Vanguard's sector, they jump in to fight
fleet_move:
        JSR     rand
        AND     #15
        TAX
        CPX     cur_sec
        BEQ     @x
        LDA     sec_raid,X
        BEQ     @x
        LDA     sec_post,X
        BNE     @x
        STX     fm_from
        JSR     nearest_post
        BPL     @go
@x:
        RTS
@go:
        STA     fm_to
        LDA     fm_from         ; a step across
        AND     #3
        STA     fm_x
        LDA     fm_to
        AND     #3
        CMP     fm_x
        BEQ     @y
        BCC     @xl
        INC     fm_x
        BRA     @y
@xl:
        DEC     fm_x
@y:
        LDA     fm_from         ; and down
        LSR     A
        LSR     A
        STA     fm_y
        LDA     fm_to
        LSR     A
        LSR     A
        CMP     fm_y
        BEQ     @d
        BCC     @yu
        INC     fm_y
        BRA     @d
@yu:
        DEC     fm_y
@d:
        LDA     fm_y
        ASL     A
        ASL     A
        ORA     fm_x
        STA     fm_d
        LDX     fm_from         ; up to two go
        LDA     sec_raid,X
        CMP     #3
        BCC     @n
        LDA     #2
@n:
        STA     fm_n
        SEC
        LDA     sec_raid,X
        SBC     fm_n
        STA     sec_raid,X
        LDA     fm_d
        CMP     cur_sec
        BEQ     @arrive
        TAX
        CLC
        LDA     sec_raid,X
        ADC     fm_n
        CMP     #SECT_MAX+1
        BCC     @ok
        SBC     #SECT_MAX       ; too many there: the rest stay
        LDY     fm_from
        CLC
        ADC     sec_raid,Y
        STA     sec_raid,Y
        LDA     #SECT_MAX
@ok:
        STA     sec_raid,X
@r:
        RTS
@arrive:
        LDA     n_darts
        CMP     #MAX_DARTS
        BCS     @back
        JSR     spawn_raider
        LDA     #1
        STA     was_hostile
        DEC     fm_n
        BNE     @arrive
        LDA     #TC_BAD
        STA     msg_color
        LDA     #<s_jumpin
        LDY     #>s_jumpin
        JSR     say
        LDA     #SFX_ALERT
        JMP     sfx_play
@back:
        LDX     fm_from         ; no room: they stay where they were
        CLC
        LDA     sec_raid,X
        ADC     fm_n
        STA     sec_raid,X
        RTS

; nearest_post - the outpost sector nearest fm_from (steps either way)
; -> A, or $FF (N set) if none stands.  Keeps X.
nearest_post:
        LDA     #$FF
        STA     np_best
        STA     np_d
        LDY     #NSECT-1
@l:
        LDA     sec_post,Y
        BEQ     @n
        TYA
        JSR     sect_dist
        CMP     np_d
        BCS     @n
        STA     np_d
        STY     np_best
@n:
        DEY
        BPL     @l
        LDA     np_best
        RTS

; sect_dist - steps from sector fm_from to sector A (the larger of
; across and down) -> A.  Keeps X and Y.
sect_dist:
        STA     sd_a
        AND     #3
        STA     sd_t
        LDA     fm_from
        AND     #3
        SEC
        SBC     sd_t
        JSR     abs8
        STA     sd_t
        LDA     sd_a
        LSR     A
        LSR     A
        STA     sd_u
        LDA     fm_from
        LSR     A
        LSR     A
        SEC
        SBC     sd_u
        JSR     abs8
        CMP     sd_t
        BCS     @r
        LDA     sd_t
@r:
        RTS

;----------------------------------------------------------------
; map_step - every frame (alive, not jumping): M opens and closes the
; map; on it, the arrows move the cursor and J (or fire 2) jumps
;----------------------------------------------------------------
map_step:
        LDA     k_jump          ; J with the map shut opens it
        BEQ     @m0
        LDA     map_on
        BNE     @m0
        STZ     k_jump
        LDA     #1
        STA     k_map
@m0:
        LDA     k_map
        BEQ     @c
        LDA     map_on
        EOR     #1
        STA     map_on
        LDA     #1
        STA     map_redraw
        LDA     map_on
        BEQ     @off
        LDA     cur_sec
        STA     map_cur
        JSR     map_say
        BRA     @c
@off:
        JSR     clear_message
@c:
        LDA     map_on
        BEQ     @r
        LDA     cur_dx
        ORA     cur_dy
        BEQ     @j
        LDA     map_cur         ; the cursor, kept on the map
        AND     #3
        CLC
        ADC     cur_dx
        CMP     #4
        BCS     @nx
        STA     fm_x
        LDA     map_cur
        AND     #$0C
        ORA     fm_x
        STA     map_cur
@nx:
        LDA     map_cur
        LSR     A
        LSR     A
        CLC
        ADC     cur_dy
        CMP     #4
        BCS     @ny
        ASL     A
        ASL     A
        STA     fm_y
        LDA     map_cur
        AND     #3
        ORA     fm_y
        STA     map_cur
@ny:
        STZ     cur_dx
        STZ     cur_dy
        JSR     map_say
@j:
        LDA     k_jump
        ORA     k_torp
        STZ     k_torp          ; (fire 2 jumps here, not a torpedo)
        CMP     #0
        BEQ     @r
        JMP     jump_start
@r:
        STZ     cur_dx
        STZ     cur_dy
        RTS

; map_say - the message row while the map is open
map_say:
        LDA     map_cur
        CMP     cur_sec
        BNE     @to
        LDA     #<s_maphelp
        LDY     #>s_maphelp
        JSR     say
        STZ     msg_t
        RTS
@to:
        JSR     mb_start
        LDA     #<s_jumpto
        LDY     #>s_jumpto
        JSR     mb_str
        LDA     map_cur
        JSR     mb_name
        LDA     #<s_cost
        LDY     #>s_cost
        JSR     mb_str
        JSR     jump_cost
        JSR     mb_dec
        LDA     #<s_energy2
        LDY     #>s_energy2
        JSR     mb_str
        LDA     #TC_INFO
        STA     msg_color
        JSR     mb_say
        STZ     msg_t
        RTS

; map_joy - the end of read_input with the map open: the stick moves
; the cursor a sector each time it is pushed
map_joy:
        LDA     joy_prev
        EOR     #$FF
        AND     jy
        STA     tmp0            ; newly pushed: up, down, left, right
        LSR     tmp0
        BCC     @1
        DEC     cur_dy
@1:
        LSR     tmp0
        BCC     @2
        INC     cur_dy
@2:
        LSR     tmp0
        BCC     @3
        DEC     cur_dx
@3:
        LSR     tmp0
        BCC     @4
        INC     cur_dx
@4:
        LDA     jy
        STA     joy_prev
        RTS

; jump_cost - energy to jump from here to the cursor -> A
jump_cost:
        LDA     cur_sec
        STA     fm_from
        LDA     map_cur
        JSR     sect_dist
        STA     tmp0            ; x JUMP_COST (40)
        ASL     A
        ASL     A
        ADC     tmp0
        ASL     A
        ASL     A
        ASL     A
        RTS
        .ASSERT JUMP_COST = 40, error, "jump_cost multiplies by 40"

; jump_start - jump to the cursor's sector if there is the energy
jump_start:
        LDA     map_cur
        CMP     cur_sec
        BEQ     @r
        JSR     jump_cost
        STA     tmp1
        LDA     energy
        CMP     tmp1
        BCC     @low
        SBC     tmp1
        STA     energy
        LDA     map_cur
        STA     jump_dest
        LDA     #JUMP_FRAMES
        STA     jump_t
        STZ     map_on
        LDA     #1
        STA     map_redraw
        STZ     docked
        JSR     mb_start
        LDA     #<s_jumping
        LDY     #>s_jumping
        JSR     mb_str
        LDA     jump_dest
        JSR     mb_name
        JSR     mb_say
        LDA     #SFX_JUMP
        JMP     sfx_play
@low:
        LDA     #TC_BAD
        STA     msg_color
        LDA     #<s_nojump
        LDY     #>s_nojump
        JSR     say
        LDA     #SFX_EMPTY
        JMP     sfx_play
@r:
        RTS

; jump_tick - every frame: a jump under way (the white flush); half way
; through, the new sector
jump_tick:
        LDA     jump_t
        BEQ     @r
        DEC     jump_t
        BNE     @m
        INC     pal_dirty       ; (the flush written dark)
        RTS
@m:
        LDA     jump_t
        CMP     #JUMP_FRAMES/2
        BNE     @r
        LDA     jump_dest
        JMP     enter_sector
@r:
        RTS

;----------------------------------------------------------------
; dock_check - every frame after the Vanguard moves: beside the depot
; at speed 0 or 1, it docks: shields, energy, hull and torpedoes refill
;----------------------------------------------------------------
dock_check:
        LDA     p_dead
        BNE     @no0
        LDX     depot_slot
        BMI     @no0
        LDA     o_type,X
        CMP     #OT_DEPOT
        BNE     @no0
        LDA     p_spd
        CMP     #2
        BCS     @no0
        JSR     rel_p
        LDA     #DOCK_DIST
        JSR     near
        BCC     @in
@no0:
        STZ     docked
        RTS
@in:
        LDA     docked
        BNE     @fill
        LDA     #1
        STA     docked
        LDA     #TC_GOOD
        STA     msg_color
        LDA     #<s_docked
        LDY     #>s_docked
        JSR     say
        LDA     #SFX_READY
        JSR     sfx_play
@fill:
        LDA     #0              ; a = something still filling
        STA     tmp3
        LDA     shields
        CMP     #SHIELD_FULL
        BCS     @e
        INC     shields
        INC     tmp3
@e:
        LDA     energy
        CMP     #ENERGY_FULL-3
        BCS     @e1
        ADC     #3
        STA     energy
        INC     tmp3
        BRA     @h
@e1:
        LDA     #ENERGY_FULL
        STA     energy
@h:
        LDA     frame_ctr
        AND     #3
        BNE     @t
        LDA     hull
        CMP     #HULL_FULL
        BCS     @t
        INC     hull
        INC     tmp3
@t:
        LDA     torps
        CMP     #TORP_START
        BCS     @done
        INC     tmp3
        LDA     frame_ctr
        AND     #7
        BNE     @done
        INC     torps
@done:
        LDA     tmp3
        BNE     @r
        LDA     docked
        CMP     #2
        BEQ     @r
        LDA     #2
        STA     docked
        LDA     #TC_GOOD
        STA     msg_color
        LDA     #<s_repaired
        LDY     #>s_repaired
        JSR     say
        LDA     #SFX_CLEAR
        JMP     sfx_play
@no:
        STZ     docked
@r:
        RTS

;----------------------------------------------------------------
; Message building: mb_start, then mb_str (A/Y), mb_ch (A), mb_name (a
; sector A: "B3"), mb_dec (A, 0-255); mb_say shows it
;----------------------------------------------------------------
mb_start:
        STZ     mb_len
        STZ     msg_buf
        RTS

mb_ch:
        PHX
        LDX     mb_len
        CPX     #MSG_MAX
        BCS     @r
        STA     msg_buf,X
        STZ     msg_buf+1,X
        INC     mb_len
@r:
        PLX
        RTS

mb_str:
        STA     strp
        STY     strp+1
        LDY     #0
@l:
        LDA     (strp),Y
        BEQ     @r
        JSR     mb_ch
        INY
        BRA     @l
@r:
        RTS

mb_name:
        PHA
        AND     #3
        CLC
        ADC     #'A'
        JSR     mb_ch
        PLA
        LSR     A
        LSR     A
        CLC
        ADC     #'1'
        JMP     mb_ch

mb_dec:
        LDY     #0              ; hundreds, tens: Y = shown a digit yet
        LDX     #100
        JSR     @d
        LDX     #10
        JSR     @d
        ORA     #'0'
        JMP     mb_ch
@d:
        STX     mq
        LDX     #0
@l:
        CMP     mq
        BCC     @e
        SBC     mq
        INX
        BRA     @l
@e:
        PHA
        TXA
        BNE     @show
        CPY     #0
        BEQ     @skip
@show:
        ORA     #'0'
        JSR     mb_ch
        LDY     #1
@skip:
        PLA
        RTS

mb_say:
        LDA     #<msg_buf
        LDY     #>msg_buf
        JMP     say

;----------------------------------------------------------------
; The map, drawn in the scanner's panel (cells_on mapped, from
; video_frame): panel_clear, map_lines once, map_contents every 4th
; frame.  Each sector is 8 x 4 tiles: a grid line on its top row and
; left column, its name, raiders (icon and count), outpost (icon,
; health) or depot, and the Vanguard if it is there.
;----------------------------------------------------------------
map_video:
        LDA     map_redraw
        BEQ     @m1
        STZ     map_redraw
        JSR     panel_clear
        LDA     map_on
        BEQ     @r
        JSR     map_lines
        JMP     map_contents
@m1:
        LDA     map_on
        BEQ     @r
        LDA     frame_ctr       ; every 4th frame (not the instruments')
        AND     #3
        CMP     #2
        BNE     @r
        JMP     map_contents
@r:
        RTS

; panel_row - vptr / cptr / c2ptr at the panel's row Y, column 0
panel_row:
        LDX     #SC_COL0
        JSR     txt_addr
        LDA     vptr
        STA     c2ptr
        LDA     vptr+1
        CLC
        ADC     #>(WINB-WIN)
        STA     c2ptr+1
        RTS

panel_clear:
        LDY     #SC_ROW0
@r:
        PHY
        JSR     panel_row
        LDY     #31
@c:
        LDA     #G_BLANK
        STA     (vptr),Y
        LDA     #0
        STA     (cptr),Y
        STA     (c2ptr),Y
        DEY
        BPL     @c
        PLY
        INY
        CPY     #SC_ROW0+16
        BNE     @r
        RTS

map_lines:
        LDY     #SC_ROW0
@r:
        PHY
        JSR     panel_row
        PLA
        PHA
        SEC
        SBC     #SC_ROW0
        AND     #3
        BEQ     @h              ; a sector's top row (not the first)
        LDY     #8
@v:
        LDA     #MG_GV
        STA     (vptr),Y
        LDA     #$08
        STA     (c2ptr),Y
        TYA
        CLC
        ADC     #8
        TAY
        CPY     #32
        BNE     @v
        BRA     @n
@h:
        PLA
        PHA
        CMP     #SC_ROW0
        BEQ     @n
        LDY     #31
@hl:
        LDA     #MG_GH
        STA     ln_g
        TYA
        AND     #7
        BNE     @hp
        CPY     #0
        BEQ     @hp
        LDA     #MG_GX
        STA     ln_g
@hp:
        LDA     ln_g
        STA     (vptr),Y
        LDA     #$08
        STA     (c2ptr),Y
        DEY
        BPL     @hl
@n:
        PLY
        INY
        CPY     #SC_ROW0+16
        BNE     @r
        RTS

map_contents:
        LDX     #NSECT-1
@s:
        STX     mc_s
        TXA                     ; the sector's tile column and row
        AND     #3
        ASL     A
        ASL     A
        ASL     A
        CLC
        ADC     #SC_COL0
        STA     mc_col
        TXA
        AND     #$0C
        CLC
        ADC     #SC_ROW0
        STA     mc_row
        LDA     sec_raid,X      ; raiders: counted, or flown here
        CPX     cur_sec
        BNE     @rc
        LDA     n_darts
@rc:
        STA     mc_raid
; row 1: the name (the cursor's blinks yellow)
        LDY     mc_row
        INY
        JSR     mc_at
        LDA     #$0C
        LDX     mc_s
        CPX     map_cur
        BNE     @nc
        LDA     frame_ctr
        AND     #8
        BEQ     @nc0
        LDA     #$05
        BRA     @nc
@nc0:
        LDA     #$0C
@nc:
        STA     mc_colr
        LDY     #1
        LDA     mc_s
        AND     #3
        CLC
        ADC     #MG_CH_A
        JSR     mput
        LDA     mc_s
        LSR     A
        LSR     A
        CLC
        ADC     #MG_CH_1
        JSR     mput
; row 2: raiders, then the outpost or depot
        LDY     mc_row
        INY
        INY
        JSR     mc_at
        LDA     #$09
        STA     mc_colr
        LDY     #1
        LDA     mc_raid
        BEQ     @nr
        LDA     #MG_RAID_L
        JSR     mput
        LDA     #MG_RAID_R
        JSR     mput
        LDA     mc_raid
        CLC
        ADC     #MG_CH_0
        JSR     mput
        BRA     @st
@nr:
        JSR     mblank
        JSR     mblank
        JSR     mblank
@st:
        LDY     #5
        LDX     mc_s
        LDA     sec_post,X
        BEQ     @dp
        JSR     post_col
        LDA     mc_raid         ; under attack: it blinks
        BEQ     @pi
        LDA     frame_ctr
        AND     #8
        BEQ     @pb
@pi:
        LDA     #MG_POST_L
        JSR     mput
        LDA     #MG_POST_R
        JSR     mput
        BRA     @r3
@pb:
        JSR     mblank
        JSR     mblank
        BRA     @r3
@dp:
        CPX     #DEPOT_SEC
        BNE     @nd
        LDA     #$0B
        STA     mc_colr
        LDA     #MG_DEPOT_L
        JSR     mput
        LDA     #MG_DEPOT_R
        JSR     mput
        BRA     @r3
@nd:
        JSR     mblank
        JSR     mblank
; row 3: the Vanguard, the outpost's health
@r3:
        LDY     mc_row
        INY
        INY
        INY
        JSR     mc_at
        LDA     #$0A
        STA     mc_colr
        LDY     #1
        LDA     mc_s
        CMP     cur_sec
        BNE     @ny
        LDA     #MG_YOU_L
        JSR     mput
        LDA     #MG_YOU_R
        JSR     mput
        BRA     @h
@ny:
        JSR     mblank
        JSR     mblank
@h:
        LDY     #5
        LDX     mc_s
        LDA     sec_post,X
        BEQ     @nh
        JSR     post_col
        LDA     sec_post,X
        CLC
        ADC     #MG_CH_0
        JSR     mput
        BRA     @next
@nh:
        JSR     mblank
@next:
        LDX     mc_s
        DEX
        BMI     @done
        JMP     @s
@done:
        RTS
        .ASSERT MG_CH_9 = MG_CH_0+9 && MG_CH_D = MG_CH_A+3, error, "map digits and letters in a row"
        .ASSERT POST_FULL <= 9, error, "an outpost's health is one digit"

; mc_at - vptr / cptr at row Y, the sector's column (mc_col)
mc_at:
        LDX     mc_col
        JMP     txt_addr

; mput - glyph A in mc_colr at (vptr),Y; Y + 1.  mblank - a blank.
mput:
        STA     (vptr),Y
        LDA     mc_colr
        STA     (cptr),Y
        INY
        RTS
mblank:
        LDA     #G_BLANK
        STA     (vptr),Y
        LDA     #0
        STA     (cptr),Y
        INY
        RTS

; post_col - mc_colr by the health of sector X's outpost: green, yellow
; (under 5), red (under 3)
post_col:
        LDA     sec_post,X
        PHY
        LDY     #$0F
        CMP     #5
        BCS     @c
        LDY     #$05
        CMP     #3
        BCS     @c
        LDY     #$07
@c:
        STY     mc_colr
        PLY
        RTS

;----------------------------------------------------------------
; Strings
;----------------------------------------------------------------
s_sector:       .BYTE   "SECTOR ",0
s_dpost:        .BYTE   " - OUTPOST",0
s_ddepot:       .BYTE   " - DEPOT",0
s_dash:         .BYTE   " - ",0
s_raiders2:     .BYTE   " RAIDERS",0
s_quiet:        .BYTE   " - ALL QUIET",0
s_post:         .BYTE   "OUTPOST ",0
s_attack:       .BYTE   " UNDER ATTACK",0
s_destroyed:    .BYTE   " DESTROYED",0
s_jumpin:       .BYTE   "RAIDERS JUMPING IN",0
s_shift:        .BYTE   "SHIFT ",0
s_held:         .BYTE   " OVER - OUTPOSTS HELD: ",0
s_of4:          .BYTE   " OF 4  +500 EACH",0
s_maphelp:      .BYTE   "FRONTIER MAP - ARROWS PICK A SECTOR, J JUMPS, M CLOSES",0
s_jumpto:       .BYTE   "JUMP TO ",0
s_cost:         .BYTE   ": ",0
s_energy2:      .BYTE   " ENERGY - J TO GO",0
s_jumping:      .BYTE   "JUMPING TO ",0
s_nojump:       .BYTE   "NOT ENOUGH ENERGY TO JUMP THAT FAR",0
s_docked:       .BYTE   "DOCKED AT THE DEPOT - REPAIRING",0
s_repaired:     .BYTE   "REPAIRS DONE - TORPEDOES LOADED",0

;______________________________________________________________________________
;  actors.asm - movement on the cell grid, the robot, the viruses
;
;  Speeds are in 1/64 pixel per frame.  Every frame an actor's speed is
;  added to its accumulator and it takes one 1-pixel step per 64.  Turns
;  are only decided when an actor is aligned on a cell.
;______________________________________________________________________________

; direction tables (0 up, 1 left, 2 down, 3 right)
ddx:
        .BYTE   0, $FF, 0, 1
ddy:
        .BYTE   $FF, 0, 1, 0
dd2x:
        .BYTE   0, $FE, 0, 2
dd2y:
        .BYTE   $FE, 0, 2, 0
dd3x:
        .BYTE   0, $FD, 0, 3
dd3y:
        .BYTE   $FD, 0, 3, 0

;----------------------------------------------------------------
; Grid helpers (all keep X)
;----------------------------------------------------------------
; is_aligned - Z set when actor X is exactly on a cell
is_aligned:
        LDA     ax_lo,X
        ORA     ay,X
        AND     #7
        RTS

; act_cell - cx, cy of actor X (exact; use when aligned)
act_cell:
        LDA     ax_hi,X
        LSR     A
        LDA     ax_lo,X
        ROR     A
        LSR     A
        LSR     A
        STA     cx
        LDA     ay,X
        LSR     A
        LSR     A
        LSR     A
        STA     cy
        RTS

; near_cell - cx, cy of the cell actor X mostly covers
near_cell:
        CLC
        LDA     ax_lo,X
        ADC     #4
        STA     tmp0
        LDA     ax_hi,X
        ADC     #0
        LSR     A
        LDA     tmp0
        ROR     A
        LSR     A
        LSR     A
        CMP     #MAZE_W
        BCC     @x
        SBC     #MAZE_W         ; x 316-319 belongs to cell 0 (tunnel)
@x:
        STA     cx
        LDA     ay,X
        CLC
        ADC     #4
        LSR     A
        LSR     A
        LSR     A
        STA     cy
        RTS

; cell_at - A = column, Y = row -> A = code, ptr -> the cell.  Keeps X.
cell_at:
        CLC
        ADC     mrow_lo,Y
        STA     ptr
        LDA     mrow_hi,Y
        ADC     #0
        STA     ptr+1
        LDA     (ptr)
        RTS

; next_cell - nx, ny = neighbour of cx, cy in direction A; A = its code.
; Columns wrap (tunnels).  Keeps X.
next_cell:
        TAY
        LDA     cx
        CLC
        ADC     ddx,Y
        BPL     @p
        LDA     #MAZE_W-1
@p:
        CMP     #MAZE_W
        BCC     @ok
        LDA     #0
@ok:
        STA     nx
        LDA     cy
        CLC
        ADC     ddy,Y
        STA     ny
        TAY
        LDA     nx
        JMP     cell_at

; move1 - actor X one pixel in its direction (x wraps 0..319).  Keeps X.
move1:
        LDA     adir,X
        BEQ     @up
        CMP     #DIR_DOWN
        BEQ     @down
        BCC     @left
; right
        INC     ax_lo,X
        BNE     @r1
        INC     ax_hi,X
@r1:
        LDA     ax_hi,X
        BEQ     @done
        LDA     ax_lo,X
        CMP     #<320
        BNE     @done
        STZ     ax_lo,X
        STZ     ax_hi,X
        RTS
@left:
        LDA     ax_lo,X
        BNE     @l1
        LDA     ax_hi,X
        BNE     @l0
        LDA     #<319
        STA     ax_lo,X
        LDA     #>319
        STA     ax_hi,X
        RTS
@l0:
        DEC     ax_hi,X
@l1:
        DEC     ax_lo,X
        RTS
@up:
        DEC     ay,X
        RTS
@down:
        INC     ay,X
@done:
        RTS

;----------------------------------------------------------------
; The robot
;----------------------------------------------------------------
robot_update:
        LDX     #ACT_ROBOT
        LDA     aacc,X
        CLC
        ADC     robot_spd
        STA     aacc,X
@loop:
        LDA     aacc+ACT_ROBOT
        CMP     #SPEED_ONE
        BCC     @done
        SBC     #SPEED_ONE
        STA     aacc+ACT_ROBOT
        JSR     robot_step
        BRA     @loop
@done:
        RTS

robot_step:
        LDX     #ACT_ROBOT
        JSR     is_aligned
        BNE     @mid
        JSR     act_cell
; anything to collect here?
        LDA     cx
        LDY     cy
        JSR     cell_at
        CMP     #C_BIT
        BNE     @np
        JSR     eat_bit
        BRA     @turn
@np:
        CMP     #C_POWER
        BNE     @turn
        JSR     eat_power
@turn:
        LDX     #ACT_ROBOT
        LDA     want
        CMP     adir,X
        BEQ     @fwd
        JSR     next_cell
        CMP     #C_OPEN_END
        BCS     @fwd
        LDA     want
        STA     adir+ACT_ROBOT
@fwd:
        LDA     adir+ACT_ROBOT
        JSR     next_cell
        CMP     #C_OPEN_END
        BCS     @blocked
        BRA     @move
@mid:
; between cells only a reversal is allowed
        LDA     adir,X
        EOR     #2
        CMP     want
        BNE     @move
        STA     adir,X
@move:
        LDX     #ACT_ROBOT
        JSR     move1
        INC     robot_anim
        LDA     #1
        STA     robot_moving
        RTS
@blocked:
        STZ     robot_moving
        RTS

; eat_bit / eat_power - ptr -> the cell the robot is on
eat_bit:
        LDA     #C_EMPTY
        STA     (ptr)
        JSR     queue_cell
        LDY     #SC_BIT
        JSR     add_score
        JSR     bit_gone
        LDA     bit_tone
        EOR     #1
        STA     bit_tone
        JMP     sfx_play        ; SFX_BIT1 / SFX_BIT2

eat_power:
        LDA     #C_EMPTY
        STA     (ptr)
        JSR     queue_cell
        LDY     #SC_POWER
        JSR     add_score
        JSR     bit_gone
        LDA     #SFX_POWER
        JSR     sfx_play
        JMP     start_fright

bit_gone:
        LDA     bits_left
        BNE     @l
        DEC     bits_left+1
@l:
        DEC     bits_left
; a bonus item comes out at two points on every board
        LDX     board
        LDA     bits_left+1
        CMP     brd_at1_hi,X
        BNE     @2
        LDA     bits_left
        CMP     brd_at1_lo,X
        BEQ     bonus_show
@2:
        LDA     bits_left+1
        CMP     brd_at2_hi,X
        BNE     @r
        LDA     bits_left
        CMP     brd_at2_lo,X
        BEQ     bonus_show
@r:
        RTS

bonus_show:
        LDY     lvl
        LDA     lv_item,Y
        STA     bonus_item
        SETW16  bonus_t, BONUS_FRAMES
        RTS

; bonus_check - the robot on the bonus item collects it
bonus_check:
        LDA     bonus_t
        ORA     bonus_t+1
        BEQ     @r
        LDA     ay+ACT_ROBOT
        CMP     #BONUS_Y
        BNE     @r
        LDA     ax_hi+ACT_ROBOT
        BNE     @r
        LDA     ax_lo+ACT_ROBOT
        SEC
        SBC     #BONUS_X-5
        CMP     #11             ; within 5 pixels either side
        BCS     @r
        STZ     bonus_t
        STZ     bonus_t+1
        LDX     bonus_item
        LDA     bonus_pops,X
        STA     pop_pat
        LDA     #BONUS_X
        STA     pop_x
        STZ     pop_x+1
        LDA     #BONUS_Y
        STA     pop_y
        LDA     #90
        STA     pop_t           ; counted down by game_timers
        TXA
        CLC
        ADC     #SC_BONUS
        TAY
        JSR     add_score
        LDA     #SFX_BONUS
        JSR     sfx_play
        LDA     demo_mode       ; the demo keeps no history
        BNE     @r
        LDA     hist_n
        CMP     #HIST_MAX
        BCC     @add
        LDX     #0              ; full: drop the oldest
@sh:
        LDA     hist+1,X
        STA     hist,X
        INX
        CPX     #HIST_MAX-1
        BNE     @sh
        DEC     hist_n
@add:
        LDX     hist_n
        LDA     bonus_item
        STA     hist,X
        INC     hist_n
        LDA     #1
        STA     hud_dirty
@r:
        RTS

bonus_pops:
        .BYTE   SP_PTS100, SP_PTS300, SP_PTS500, SP_PTS1000, SP_PTS2000

;----------------------------------------------------------------
; Quarantine (surge capacitor)
;----------------------------------------------------------------
start_fright:
        STZ     eat_chain
        LDY     lvl
        LDA     lv_fright,Y     ; seconds
        STA     m_secs
        JSR     secs_to_frames  ; -> tmp0/tmp1
        LDA     tmp0
        STA     fright_t
        LDA     tmp1
        STA     fright_t+1
        LDX     #0
@v:
        LDA     vstate,X
        CMP     #VS_ACTIVE
        BNE     @na
        LDA     #1
        STA     vrev,X          ; active ones turn round
@na:
        LDA     vstate,X
        CMP     #VS_EATEN
        BCS     @skip           ; eyes are not frightened
        LDA     fright_t
        ORA     fright_t+1
        BEQ     @skip
        LDA     #1
        STA     vfright,X
@skip:
        INX
        CPX     #NVIRUS
        BNE     @v
        RTS

; secs_to_frames - m_secs x 60 -> tmp0/tmp1
secs_to_frames:
        STZ     tmp0
        STZ     tmp1
        LDX     m_secs
        BEQ     @r
@l:
        CLC
        LDA     tmp0
        ADC     #60
        STA     tmp0
        BCC     @n
        INC     tmp1
@n:
        DEX
        BNE     @l
@r:
        RTS

;----------------------------------------------------------------
; The viruses
;----------------------------------------------------------------
viruses_update:
        LDX     #0
@v:
        STX     act
        JSR     virus_update
        LDX     act
        INX
        CPX     #NVIRUS
        BNE     @v
        RTS

virus_update:
; a pending turn-round (mode change, surge) happens at once
        LDA     vrev,X
        BEQ     @nr
        STZ     vrev,X
        LDA     vstate,X
        CMP     #VS_ACTIVE
        BNE     @nr
        LDA     adir,X
        EOR     #2
        STA     adir,X
@nr:
        JSR     virus_speed
        LDX     act
        CLC
        ADC     aacc,X
        STA     aacc,X
@loop:
        LDX     act
        LDA     aacc,X
        CMP     #SPEED_ONE
        BCC     @done
        SBC     #SPEED_ONE
        STA     aacc,X
        JSR     virus_step
        BRA     @loop
@done:
        RTS

; virus_speed - A = this frame's speed for virus act
virus_speed:
        LDA     vstate,X
        CMP     #VS_BAY
        BNE     @1
        LDA     #SPD_BAY
        RTS
@1:
        CMP     #VS_EATEN
        BNE     @2
        LDA     #SPD_EYES
        RTS
@2:
        CMP     #VS_ACTIVE
        BEQ     @maze
        CMP     #VS_ENTER
        BNE     @3
        LDA     #SPD_ENTER
        RTS
@3:
        LDA     #SPD_DOOR
        RTS
@maze:
        LDA     vfright,X
        BEQ     @tun
        LDA     vspd_fr
        RTS
@tun:
        JSR     near_cell
        LDA     cx
        LDY     cy
        JSR     cell_at
        CMP     #C_TUNNEL
        BNE     @norm
        LDA     vspd_tun
        RTS
@norm:
        LDY     rush            ; a little faster near the end of a board
        LDA     vspd
        CLC
        ADC     rush_add,Y
        RTS

rush_add:
        .BYTE   0, 3, 6         ; 1/64 px per frame, by rush

virus_step:
        LDX     act
        LDA     vstate,X
        CMP     #VS_BAY
        BEQ     bay_step
        CMP     #VS_LEAVE
        BEQ     leave_step
        CMP     #VS_ENTER
        BEQ     enter_step
        JMP     maze_step

; bob up and down in the bay; the release timer is counted in game_timers
bay_step:
        LDA     adir,X
        BNE     @down
        DEC     ay,X
        LDA     ay,X
        CMP     #BAY_Y-2
        BNE     @r
        LDA     #DIR_DOWN
        STA     adir,X
@r:
        RTS
@down:
        INC     ay,X
        LDA     ay,X
        CMP     #BAY_Y+2
        BNE     @r
        LDA     #DIR_UP
        STA     adir,X
        RTS

; to the door's x, then up and out; then into the maze going left
leave_step:
        JSR     toward_door_x
        BCC     @r
        LDA     #DIR_UP
        STA     adir,X
        DEC     ay,X
        LDA     ay,X
        CMP     #DOOR_Y
        BNE     @r
        LDA     #VS_ACTIVE
        STA     vstate,X
        LDA     #DIR_LEFT
        STA     adir,X
@r:
        RTS

; eyes: to the door's x, then down into the bay; then leave again, cured
enter_step:
        JSR     toward_door_x
        BCC     @r
        LDA     #DIR_DOWN
        STA     adir,X
        INC     ay,X
        LDA     ay,X
        CMP     #BAY_Y
        BNE     @r
        LDA     #VS_LEAVE
        STA     vstate,X
        STZ     vfright,X
@r:
        RTS

; toward_door_x - one pixel toward x = BAY_X; C set if already there
; (the bay and door are left of x 256, so only the low byte matters)
toward_door_x:
        LDA     ax_lo,X
        CMP     #BAY_X
        BEQ     @there
        BCS     @left
        INC     ax_lo,X
        LDA     #DIR_RIGHT
        STA     adir,X
        CLC
        RTS
@left:
        DEC     ax_lo,X
        LDA     #DIR_LEFT
        STA     adir,X
        CLC
        RTS
@there:
        SEC
        RTS

maze_step:
        JSR     is_aligned
        BNE     @move
        JSR     act_cell
        LDA     vstate,X
        CMP     #VS_EATEN
        BNE     @choose
; eyes at the door?
        LDA     cy
        CMP     #DOOR_ROW
        BNE     @choose
        LDA     cx
        CMP     #DOOR_C1
        BEQ     @enter
        CMP     #DOOR_C2
        BNE     @choose
@enter:
        LDA     #VS_ENTER
        STA     vstate,X
        RTS
@choose:
        JSR     virus_choose
@move:
        LDX     act
        JMP     move1

;----------------------------------------------------------------
; virus_choose - new direction for virus act at cell cx, cy.  Never
; straight back; quarantined viruses pick at random, the others take
; the neighbour nearest their target (ties: up, left, down, right).
;----------------------------------------------------------------
virus_choose:
        LDX     act
        LDA     vfright,X
        BEQ     @aim
        JSR     rand
        AND     #3
        STA     tmp2
        LDA     #4
        STA     tmp3
@try:
        LDA     tmp2
        JSR     dir_ok
        BCC     @take
        LDA     tmp2
        INC     A
        AND     #3
        STA     tmp2
        DEC     tmp3
        BNE     @try
        BRA     @back
@take:
        LDX     act
        LDA     tmp2
        STA     adir,X
        RTS
@aim:
        JSR     virus_target
        LDA     #$FF
        STA     bestd
        STA     bestd+1
        STA     bestdir
        STZ     tmp2            ; direction being tried
@d:
        LDA     tmp2
        JSR     dir_ok          ; nx, ny = that neighbour
        BCS     @nextd
        JSR     target_dist
        LDA     dist+1
        CMP     bestd+1
        BCC     @better
        BNE     @nextd
        LDA     dist
        CMP     bestd
        BCS     @nextd
@better:
        LDA     dist
        STA     bestd
        LDA     dist+1
        STA     bestd+1
        LDA     tmp2
        STA     bestdir
@nextd:
        INC     tmp2
        LDA     tmp2
        CMP     #4
        BNE     @d
        LDA     bestdir
        BMI     @back
        LDX     act
        STA     adir,X
        RTS
@back:
        LDX     act
        LDA     adir,X
        EOR     #2
        STA     adir,X
        RTS

; dir_ok - may virus act turn to direction A from cx, cy?  C clear = yes
; (and nx, ny = the neighbour).
dir_ok:
        LDX     act
        STA     tmp0
        LDA     adir,X
        EOR     #2
        CMP     tmp0
        BEQ     @no             ; no turning straight back
        LDA     tmp0
        JSR     next_cell
        CMP     #C_OPEN_END
        RTS                     ; C set = wall, bay or door
@no:
        SEC
        RTS

; target_dist - dist = (nx-tx)^2 + (ny-ty)^2
target_dist:
        LDA     nx
        SEC
        SBC     tx
        JSR     absq
        STA     dist
        STY     dist+1
        LDA     ny
        SEC
        SBC     ty
        JSR     absq
        CLC
        ADC     dist
        STA     dist
        TYA
        ADC     dist+1
        STA     dist+1
        RTS

; absq - A (signed) -> A/Y = A squared
absq:
        BPL     @p
        EOR     #$FF
        CLC
        ADC     #1
@p:
        AND     #$7F
        TAY
        LDA     sq_lo,Y
        PHA
        LDA     sq_hi,Y
        TAY
        PLA
        RTS

;----------------------------------------------------------------
; virus_target - tx, ty for virus act (cx, cy = its cell)
;   eyes        the cell above the bay door
;   scatter     its own corner, outside the maze
;   chase  0 (red)     straight at the robot
;          1 (lime)    3 cells ahead of the robot
;          2 (violet)  2 cells ahead of the robot, then doubled away
;                      from the red one: they close in from two sides
;          3 (orange)  the robot when 6+ cells away, else its corner
;----------------------------------------------------------------
virus_target:
        LDX     act
        LDA     vstate,X
        CMP     #VS_EATEN
        BNE     @live
        LDA     #DOOR_C1
        STA     tx
        LDA     #DOOR_ROW
        STA     ty
        RTS
@live:
        LDA     mode_idx
        AND     #1
        BNE     @chase
        JMP     @corner         ; even entries are scatter
@chase:
        CPX     #1
        BEQ     @ahead
        CPX     #2
        BEQ     @pincer
        CPX     #3
        BEQ     @shy
; red: the robot
        LDA     rcx
        STA     tx
        LDA     rcy
        STA     ty
        RTS
@ahead:
        LDY     adir+ACT_ROBOT
        LDA     rcx
        CLC
        ADC     dd3x,Y
        STA     tx
        LDA     rcy
        CLC
        ADC     dd3y,Y
        STA     ty
        RTS
@pincer:
        LDY     adir+ACT_ROBOT
        LDA     rcx
        CLC
        ADC     dd2x,Y
        ASL     A
        SEC
        SBC     v0cx
        STA     tx
        LDA     rcy
        CLC
        ADC     dd2y,Y
        ASL     A
        SEC
        SBC     v0cy
        STA     ty
        RTS
@shy:
        LDA     cx
        SEC
        SBC     rcx
        JSR     absq
        STA     dist
        STY     dist+1
        LDA     cy
        SEC
        SBC     rcy
        JSR     absq
        CLC
        ADC     dist
        STA     dist
        TYA
        ADC     dist+1
        BNE     @far            ; >= 256
        LDA     dist
        CMP     #36
        BCC     @corner
@far:
        LDA     rcx
        STA     tx
        LDA     rcy
        STA     ty
        RTS
@corner:
        LDX     act
        LDA     corner_x,X
        STA     tx
        LDA     corner_y,X
        STA     ty
        RTS

corner_x:
        .BYTE   37, 2, 37, 2
corner_y:
        .BYTE   <-3, <-3, 21, 21

;----------------------------------------------------------------
; Collisions: same cell as the robot.  Out: A = 1 if the robot is lost.
;----------------------------------------------------------------
check_hits:
        LDX     #ACT_ROBOT
        JSR     near_cell
        LDA     cx
        STA     hit_cx
        LDA     cy
        STA     hit_cy
        LDX     #0
@v:
        STX     act
        LDA     vstate,X
        CMP     #VS_ACTIVE
        BNE     @next
        JSR     near_cell
        LDA     cx
        CMP     hit_cx
        BNE     @next
        LDA     cy
        CMP     hit_cy
        BNE     @next
        LDA     vfright,X
        BEQ     @lost
        JSR     catch_virus
@next:
        LDX     act
        INX
        CPX     #NVIRUS
        BNE     @v
        LDA     #0
        RTS
@lost:
        LDA     #1
        RTS

; catch_virus - the robot catches quarantined virus act: points, a
; pause with the score shown where it was, then its eyes go home.
catch_virus:
        LDX     act
        LDA     #VS_EATEN
        STA     vstate,X
        STZ     vfright,X
        LDA     ax_lo,X
        STA     pop_x
        LDA     ax_hi,X
        STA     pop_x+1
        LDA     ay,X
        STA     pop_y
        LDY     eat_chain
        LDA     pop_pats,Y
        STA     pop_pat
        TYA
        CLC
        ADC     #SC_CATCH
        TAY
        JSR     add_score
        LDA     eat_chain
        CMP     #3
        BCS     @max
        INC     eat_chain
@max:
        LDA     #SFX_EAT
        JSR     sfx_play
; freeze: robot and this virus hidden, score shown
        LDA     #1
        STA     pop_t
        STA     hide_robot
        LDX     act
        LDA     #1
        STA     vhide,X
        LDA     #40
        JSR     wait_frames
        STZ     pop_t
        STZ     hide_robot
        LDX     act
        STZ     vhide,X
        RTS

pop_pats:
        .BYTE   SP_PTS250, SP_PTS500, SP_PTS1000, SP_PTS2000

;----------------------------------------------------------------
; Per-frame bookkeeping: robot cell for targeting, look of every actor
;----------------------------------------------------------------
; targets_prep - rcx, rcy (robot) and v0cx, v0cy (red) for virus_target
targets_prep:
        LDX     #0
        JSR     near_cell
        LDA     cx
        STA     v0cx
        LDA     cy
        STA     v0cy
        LDX     #ACT_ROBOT
        JSR     near_cell
        LDA     cx
        STA     rcx
        LDA     cy
        STA     rcy
        RTS

; actors_look - sprite pattern and flags for every actor
actors_look:
; robot
        LDA     hide_robot
        BEQ     @rs
        STZ     robot_flags
        BRA     @virus
@rs:
        LDA     robot_dying
        BEQ     @walk
        STA     robot_pat       ; dying: robot_pat set by the death scene
        LDA     #SPF_SHOWN
        STA     robot_flags
        BRA     @virus
@walk:
        LDA     robot_anim
        LSR     A
        LSR     A
        LSR     A
        AND     #1              ; frame 0/1, every 8 pixels
        LDY     robot_moving
        BNE     @f
        LDA     #0
@f:
        STA     tmp0
        LDY     adir+ACT_ROBOT
        LDA     robot_base,Y
        CLC
        ADC     tmp0
        STA     robot_pat
        LDA     robot_flip,Y
        STA     robot_flags
@virus:
        LDX     #0
@v:
        LDA     vhide,X
        ORA     hide_all
        BEQ     @show
        STZ     vbody_flags,X
        STZ     vface_flags,X
        JMP     @nx
@show:
; body: pulse frame, color offset by state
        LDA     vstate,X
        CMP     #VS_EATEN
        BCC     @body
        STZ     vbody_flags,X   ; eyes only
        BRA     @face
@body:
        LDA     frame_ctr
        LSR     A
        LSR     A
        LSR     A
        AND     #1
        CLC
        ADC     #SP_VIRUS1
        STA     vbody_pat,X
        LDA     vfright,X
        BEQ     @own
        LDA     #OFF_SCARED
        LDY     fright_t+1
        BNE     @col
        LDY     fright_t
        CPY     #FLASH_FRAMES
        BCS     @col
        PHA
        LDA     frame_ctr
        AND     #8
        TAY
        PLA
        CPY     #0
        BEQ     @col
        LDA     #OFF_FLASH
        BRA     @col
@own:
        TXA
        CLC
        ADC     #OFF_VIRUS
@col:
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        ORA     #SPF_SHOWN
        STA     vbody_flags,X
@face:
        LDA     vfright,X
        BEQ     @eyes
        LDA     #SP_FACE_SCARED
        STA     vface_pat,X
        LDA     #SPF_SHOWN
        STA     vface_flags,X
        BRA     @nx
@eyes:
        LDY     adir,X
        LDA     face_pat,Y
        STA     vface_pat,X
        LDA     face_flip,Y
        STA     vface_flags,X
@nx:
        INX
        CPX     #NVIRUS
        BEQ     @r
        JMP     @v
@r:
        RTS

;                 up           left         down         right
robot_base:
        .BYTE   SP_ROBOT_U1, SP_ROBOT_R1, SP_ROBOT_D1, SP_ROBOT_R1
robot_flip:
        .BYTE   SPF_SHOWN, SPF_SHOWN|SPF_FLIPH, SPF_SHOWN, SPF_SHOWN
face_pat:
        .BYTE   SP_FACE_U, SP_FACE_R, SP_FACE_D, SP_FACE_R
face_flip:
        .BYTE   SPF_SHOWN, SPF_SHOWN|SPF_FLIPH, SPF_SHOWN, SPF_SHOWN

;----------------------------------------------------------------
; rand - xorshift16 (7,9,8).  A = random byte.  Keeps X, Y.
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

sq_lo:
        .REPEAT 128, I
            .BYTE   <(I*I)
            .ENDREP
sq_hi:
            .REPEAT 128, I
                .BYTE   >(I*I)
                .ENDREP

;______________________________________________________________________________
;  sprites.asm - hardware sprites: the hero, monsters, people, effects
;
;  The card draws up to 32 16x16 sprites over the multicolor map
;  (VIDEO_PROGRAMMERS_REFERENCE.md 7.8).  One sprite covers exactly one
;  map tile, so a tile at viewport column c, row r is at sprite X = c*16,
;  Y = r*16 - minus the half-step offsets of a glide (scroll.asm), which
;  sprites_update adds through tw_x / tw_y and turns into scroll register
;  writes, all under the table hold.  Sprites aren't drawn over the Mixed-mode text rows or in
;  Text mode, so the HUD, page 2 panels and end screens hide them.
;
;  The sprite table ($0200 on the registers page $F8) is mapped at
;  $A200 with cg_enter.  It can't be read back, so spr_fl keeps a copy
;  of every sprite's flags byte.  Patterns come from WYRMHOLD.GFX at
;  $4000 (pages $FC-$FD), numbered SP_* in assets.inc.
;
;  Sprite numbers (lower numbers are drawn in front):
;     0     effects: the sword stroke
;     2     hero
;     3-14  monsters, one per monster slot (MAXMON); the dragon's slot
;           sprite is its top-left quarter
;     15    King Aldren
;     16-22 in towns: townsfolk.  Elsewhere: 16-18 the dragon's other
;           three quarters, 19-22 glints over unopened chests
;     23-31 the dragon's warned fire lane
;______________________________________________________________________________

SPR_TABLE       = VRAM_TEXT+$0200
SPR_SHOWN       = $01
SPR_FLIPH       = $02
SPR_FLIPV       = $04
SPR_DOUBLE      = $08           ; 32x32 on screen
SPN_FX          = 0
SPN_HERO        = 2
SPN_MON0        = 3
SPN_RULER       = 15
SPN_FOLK0       = 16
SPN_DRAG1       = 16            ; dragon quarters TR, BL, BR
SPN_SPARK0      = 19
SPN_LANE0       = 23
SPN_COUNT       = 32
FOLK_MAX        = 6
SPARK_MAX       = SPN_LANE0-SPN_SPARK0

FRAME_UNITS     = 25            ; MCTEST: 1512 delay units/s = 25 per 60 Hz frame
FX_FLASH        = $70           ; hit flash: color offset 7 (flags bits 7-4)

        .assert SPN_MON0+MAXMON <= SPN_RULER, error, "monster sprites overlap the king"
        .assert SPN_FOLK0+FOLK_MAX < SPN_LANE0, error, "townsfolk overlap the fire lane"
        .assert SP_HERO_D2 = SP_HERO_D1+1 && SP_HERO_U1 = SP_HERO_D1+2 && SP_HERO_S1 = SP_HERO_D1+4, error, "hero patterns out of order"
        .assert SP_BREATH2 = SP_BREATH+1 && SP_SLASH2 = SP_SLASH+1 && SP_SPARKLE2 = SP_SPARKLE+1, error, "effect frame 2 must follow frame 1"
        .assert SP_DRAGON2_TL = SP_DRAGON_TL+4 && SP_DRAGON_BR = SP_DRAGON_TL+3, error, "dragon quarters out of order"
        .assert SP_FOLK_WOMAN = SP_FOLK_MAN+3 && SP_FOLK_GUARD = SP_FOLK_MAN+6, error, "townsfolk patterns out of order"
        .assert SP_ORC_U = SP_ORC+1 && SP_ORC_S = SP_ORC+2 && SP_SNAKE_S = SP_SNAKE+2, error, "monster views: front, back, side"
        .assert SP_SKELETON_S = SP_SKELETON+2 && SP_THIEF_S = SP_THIEF+2, error, "monster views: front, back, side"
        .assert SP_TROLL_S = SP_TROLL+2 && SP_WARDEN_S = SP_WARDEN+2, error, "monster views: front, back, side"
        .assert SP_FOLK_MAN_S = SP_FOLK_MAN+2 && SP_FOLK_WOMAN_S = SP_FOLK_WOMAN+2 && SP_FOLK_GUARD_S = SP_FOLK_GUARD+2, error, "townsfolk views: front, back, side"
        .assert FACE_DOWN = 0 && FACE_UP = 1 && FACE_RIGHT = 2 && FACE_LEFT = 3, error, "face_off / face_flip order"

;----------------------------------------------------------------
; spr_init - after gfx_load: clear the sprite table, pattern base
; $4000, sprites on.
; spr_off - sprites off (back to DOS).
;----------------------------------------------------------------
spr_init:
        JSR     cg_enter
        LDX     #0
        TXA
@clr:
        STA     SPR_TABLE,X
        INX
        BNE     @clr
        LDX     #SPN_COUNT-1
@fl:
        STA     spr_fl,X
        DEX
        BPL     @fl
        STA     spr_dx
        STA     spr_dy
        STA     tw_x
        STA     tw_y
        STA     tw_r
        STA     scr_c
        STA     scr_r2
        STA     cam_ok
        LDA     #$40            ; patterns at $4000
        STA     VRAM_TEXT+VREG_SPRBASE
        LDA     #$01
        STA     VRAM_TEXT+VREG_SPRITES
        JMP     cg_exit
spr_off:
        JSR     cg_enter
        LDA     #$02
        STA     VRAM_TEXT+VREG_SPRITES
        STZ     VRAM_TEXT+VREG_SCXL     ; scroll home, no mask
        STZ     VRAM_TEXT+VREG_SCXH
        STZ     VRAM_TEXT+VREG_SCY
        STZ     VRAM_TEXT+VREG_SCMASK
        JMP     cg_exit

;----------------------------------------------------------------
; sprites_update - place every sprite for the current view, moved by
; the glide tween (tw_r, scroll.asm), and set the scroll registers.
; Called by render_view / glide after the terrain.  All moves are made
; under the table hold, so they show in the same frame as the scroll.
;----------------------------------------------------------------
sprites_update:
        JSR     cg_enter
        LDA     #$01
        STA     VRAM_TEXT+VREG_SPRHOLD
; sprites 16-22 change job with the place: start them hidden
        LDX     #SPN_FOLK0
@clr:
        JSR     spr_hide
        INX
        CPX     #SPN_LANE0
        BNE     @clr
; the hero: facing picks the pattern pair, pwalk the frame; the view
; follows him, so he never tweens
        STZ     tw_x
        STZ     tw_y
        LDA     px
        STA     tgtx
        LDA     py
        STA     tgty
        LDX     pfacing
        LDA     hero_flags,X
        STA     spr_flags
        LDA     hero_pats,X
        CLC
        ADC     pwalk
        LDX     #SPN_HERO
        JSR     spr_at
; monsters, one sprite per slot; each turns to face the hero (front,
; back or side view) and bobs a pixel, out of step slot by slot
        LDA     #0
        STA     monidx
@mon:
        LDX     monidx
        LDA     mon_type,X
        CMP     #M_NONE
        BNE     @live
        JMP     @monhide        ; (too far for BEQ)
@live:
        JSR     tw_mon          ; its tween (keeps X)
        LDA     mon_x,X
        STA     tgtx
        LDA     mon_y,X
        STA     tgty
        LDY     mon_type,X
        CPY     #M_BOSS
        BNE     @one
        LDA     mon_x,X         ; the dragon only mirrors
        CMP     px
        BEQ     @dright
        BCC     @dright         ; hero at or right of it: art faces right
        LDA     #SPR_FLIPH
        BRA     @dface
@dright:
        LDA     #0
@dface:
        STA     spr_flags
        TXA
        CLC
        ADC     #SPN_MON0
        TAX
        JSR     dragon_place    ; the 32x32 dragon
        BRA     @monnext
@one:
        JSR     mon_face        ; A = FACE_* towards the hero
        PHX
        TAX
        LDA     face_flip,X
        STA     spr_flags
        LDA     face_off,X
        CLC
        ADC     mtype_spr,Y
        STA     spr_q           ; pattern
        PLX
        JSR     bob_x           ; spr_dy = 0 or -1
        CPY     #M_BARROW_KING  ; (Y = type still)
        BNE     @put
        LDA     spr_flags       ; 32x32: half a tile out each side,
        ORA     #SPR_DOUBLE     ; a tile up, feet on his tile
        STA     spr_flags
        LDA     #<-8
        STA     spr_dx
        LDA     spr_dy
        SEC
        SBC     #16
        STA     spr_dy
@put:
        TXA
        CLC
        ADC     #SPN_MON0
        TAX
        LDA     spr_q
        JSR     spr_at
        STZ     spr_dy
        STZ     spr_dx
        BRA     @monnext
@monhide:
        TXA
        CLC
        ADC     #SPN_MON0
        TAX
        JSR     spr_hide
@monnext:
        INC     monidx
        LDA     monidx
        CMP     #MAXMON
        BEQ     @mondone
        JMP     @mon            ; (the loop is too long for BNE)
@mondone:
        JSR     tw_still        ; the rest stand still in the world
; King Aldren on his throne
        LDX     #SPN_RULER
        LDA     loc
        CMP     #LOC_CASTLE
        BNE     @noking
        LDA     #CASTLE_RULER_X
        STA     tgtx
        LDA     #CASTLE_RULER_Y
        STA     tgty
        LDA     #0
        STA     spr_flags
        LDA     #SP_RULER
        JSR     spr_at
        BRA     @people
@noking:
        JSR     spr_hide
@people:
        LDA     loc
        CMP     #LOC_TOWN
        BNE     @chests
        JSR     folk_place
        JSR     tw_still
        BRA     @lane
@chests:
        JSR     chest_place
@lane:
        JSR     lane_update
; the scroll position (low byte of X first; the high byte applies it)
        LDA     scr_c           ; X = scr_c*4 (0-316)
        ASL     A
        ASL     A
        STA     VRAM_TEXT+VREG_SCXL
        LDA     #0
        ROL     A
        STA     VRAM_TEXT+VREG_SCXH
        LDA     scr_r2          ; Y = scr_r2*4 (0-156)
        ASL     A
        ASL     A
        STA     VRAM_TEXT+VREG_SCY
        STZ     tw_x            ; effects place sprites without a tween
        STZ     tw_y
        LDA     #$02            ; release: the new table shows next frame
        STA     VRAM_TEXT+VREG_SPRHOLD
        JMP     cg_exit

;----------------------------------------------------------------
; dragon_place - the dragon as four sprites: X = its slot sprite (the
; quarter drawn top-left), tgtx/tgty = its tile, spr_flags = facing.
; It stands on its tile and spreads half a tile to each side and one
; tile up.  Mirrored, the left and right quarters swap patterns.
;----------------------------------------------------------------
dragon_place:
        STX     spr_q0
        LDA     anim_ph         ; wings up / down
        AND     #$01
        ASL     A
        ASL     A
        CLC
        ADC     #SP_DRAGON_TL
        STA     spr_base
        LDA     #0
        STA     spr_q
@q:
        LDX     spr_q
        LDA     drag_dx,X
        STA     spr_dx
        LDA     drag_dy,X
        STA     spr_dy
        TXA
        LDY     spr_flags       ; mirrored: the other side's pattern
        BEQ     @pat
        EOR     #$01
@pat:
        CLC
        ADC     spr_base
        PHA
        LDA     drag_spr,X
        BNE     @num
        LDA     spr_q0
@num:
        TAX
        PLA
        JSR     spr_at
        INC     spr_q
        LDA     spr_q
        CMP     #4
        BNE     @q
        LDA     #0
        STA     spr_dx
        STA     spr_dy
        RTS

drag_dx:
        .BYTE   <-8, 8, <-8, 8
drag_dy:
        .BYTE   <-16, <-16, 0, 0
drag_spr:                       ; 0 = the slot sprite
        .BYTE   0, SPN_DRAG1, SPN_DRAG1+1, SPN_DRAG1+2

;----------------------------------------------------------------
; chest_scan - list the unopened chests of the interior (up to
; SPARK_MAX) in chest_x / chest_y, chest_n.  render_view calls it on a
; full draw and after a tile changes, so glide frames needn't rescan.
; chest_place - a glint over each listed chest, alternating frames
; turn by turn.
;----------------------------------------------------------------
chest_scan:
        STZ     chest_n
        LDA     loc
        BEQ     @done           ; the overworld has no chests
        LDA     #<locmap
        STA     ptr
        LDA     #>locmap
        STA     ptr+1
        STZ     tgty
@row:
        STZ     tgtx
@col:
        LDA     (ptr)
        CMP     #T_TREAS
        BNE     @next
        LDX     chest_n
        CPX     #SPARK_MAX
        BCS     @done
        LDA     tgtx
        STA     chest_x,X
        LDA     tgty
        STA     chest_y,X
        INC     chest_n
@next:
        INC     ptr
        BNE     @np
        INC     ptr+1
@np:
        INC     tgtx
        LDA     tgtx
        CMP     locw
        BNE     @col
        INC     tgty
        LDA     tgty
        CMP     loch
        BNE     @row
@done:
        RTS

chest_place:
        LDA     loc
        BEQ     @done
        STZ     spr_flags
        LDX     #0
@c:
        CPX     chest_n
        BCS     @done
        LDA     chest_x,X
        STA     tgtx
        LDA     chest_y,X
        STA     tgty
        PHX
        TXA
        CLC
        ADC     #SPN_SPARK0
        TAX
        LDA     anim_ph
        AND     #$01
        CLC
        ADC     #SP_SPARKLE
        JSR     spr_at
        PLX
        INX
        BRA     @c
@done:
        RTS

;----------------------------------------------------------------
; lane_update - the dragon's warned fire lane: one flame sprite per
; passable tile from the dragon in its breath direction, up to the
; lane sprites available; the rest hidden.
;----------------------------------------------------------------
lane_update:
        LDA     #SPN_LANE0
        STA     spr_n
        LDA     loc
        CMP     #LOC_DUNG
        BNE     @rest
        LDA     boss_breath_dir
        BEQ     @rest
        LDX     #0              ; find the live dragon
@find:
        LDA     mon_type,X
        CMP     #M_BOSS
        BEQ     @found
        INX
        CPX     #MAXMON
        BNE     @find
        BRA     @rest
@found:
        LDA     mon_x,X
        STA     tgtx
        LDA     mon_y,X
        STA     tgty
@step:
        LDA     spr_n
        CMP     #SPN_COUNT
        BCS     @done
        JSR     dragon_advance_target
        JSR     tileat
        LDX     tgttile
        LDA     tile_prop,X
        AND     #P_PASS
        BEQ     @rest
        LDA     #0
        STA     spr_flags
        LDA     anim_ph
        AND     #$01
        CLC
        ADC     #SP_BREATH
        LDX     spr_n
        JSR     spr_at
        INC     spr_n
        BRA     @step
@rest:
        LDX     spr_n           ; hide the unused lane sprites
        CPX     #SPN_COUNT
        BCS     @done
        JSR     spr_hide
        INC     spr_n
        BRA     @rest
@done:
        RTS

;----------------------------------------------------------------
; spr_at - show sprite X with pattern A and flags spr_flags at world
; tile (tgtx,tgty), moved by (spr_dx, spr_dy) pixels (signed; leave
; them 0 otherwise), or hide it if that tile is outside the view.
; spr_hide - hide sprite X.
;   Inside cg_enter.  Trashes A,Y; keeps X.
;----------------------------------------------------------------
spr_at:
        STA     spr_pat
        TXA
        ASL     A
        ASL     A
        ASL     A
        TAY                     ; Y = sprite*8
; view column + 1 = tgtx - px + VPCX + 1: 0 .. VPTW+1, so a sprite one
; tile past either edge can still slide in during a glide
        SEC
        LDA     tgtx
        SBC     px
        CLC
        ADC     #VPCX+1
        CMP     #VPTW+2
        BCS     @off            ; (spr_hidey is out of branch range)
        PHA                     ; X = (column+1)*16 - 16 + spr_dx + tw_x
        LSR     A
        LSR     A
        LSR     A
        LSR     A
        STA     spr_hi
        PLA
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        STA     spr_lo
        LDA     spr_dx          ; offset, -56..24: fits a signed byte
        CLC
        ADC     tw_x
        SEC
        SBC     #16
        STA     spr_ofs
        CLC
        ADC     spr_lo
        STA     SPR_TABLE+0,Y
        LDA     spr_hi          ; LDA and BIT keep the carry
        BIT     spr_ofs
        BPL     @xpos
        ADC     #$FF            ; negative offset: add sign extension
        BRA     @xhi
@xpos:
        ADC     #0
@xhi:
        STA     SPR_TABLE+1,Y
; view row + 1 = tgty - py + VPCY + 1: 0 .. VPTH+1
        SEC
        LDA     tgty
        SBC     py
        CLC
        ADC     #VPCY+1
        CMP     #VPTH+2
@off:
        BCS     spr_hidey
        ASL     A               ; Y = (row+1)*16 - 16 + spr_dy + tw_y
        ASL     A
        ASL     A
        ASL     A
        STA     spr_lo
        LDA     spr_dy
        CLC
        ADC     tw_y
        SEC
        SBC     #16
        STA     spr_ofs
        CLC
        ADC     spr_lo
        STA     SPR_TABLE+2,Y
        LDA     #0
        BIT     spr_ofs
        BPL     @ypos
        LDA     #$FF
@ypos:
        ADC     #0
        STA     SPR_TABLE+3,Y
        LDA     #0
        STA     SPR_TABLE+6,Y
        STA     SPR_TABLE+7,Y
        LDA     spr_pat
        STA     SPR_TABLE+4,Y
        LDA     spr_flags
        ORA     #SPR_SHOWN
        STA     spr_fl,X
        STA     SPR_TABLE+5,Y
        RTS
spr_hide:
        TXA
        ASL     A
        ASL     A
        ASL     A
        TAY
spr_hidey:
        LDA     #0
        STA     spr_fl,X
        STA     SPR_TABLE+5,Y
        RTS

;----------------------------------------------------------------
; mon_face - which way monster slot X looks: at the hero, along the
; longer of the two distances (sideways on a tie).  A = FACE_*.
;   Keeps X, Y.
; bob_x - spr_dy = -1 on every other slot (X) and idle phase, else 0.
;   Keeps X, Y.
;----------------------------------------------------------------
mon_face:
        SEC
        LDA     px
        SBC     mon_x,X
        STA     gl_t            ; hero dx
        SEC
        LDA     py
        SBC     mon_y,X
        STA     gl_d            ; hero dy
        JSR     abs8
        STA     gl_y            ; |dy|
        LDA     gl_t
        JSR     abs8
        CMP     gl_y
        BCS     @side           ; |dx| >= |dy|
        LDA     gl_d
        BMI     @up
        LDA     #FACE_DOWN
        RTS
@up:
        LDA     #FACE_UP
        RTS
@side:
        LDA     gl_t
        BMI     @left
        LDA     #FACE_RIGHT
        RTS
@left:
        LDA     #FACE_LEFT
        RTS
abs8:                           ; A = |A| (flags from the last load)
        BPL     @p
        EOR     #$FF
        INC     A
@p:
        RTS
bob_x:
        TXA
        CLC
        ADC     anim_ph
        AND     #$01
        BEQ     @s              ; A = 0
        LDA     #$FF
@s:
        STA     spr_dy
        RTS

; monster and townsfolk views by facing (FACE_DOWN, UP, RIGHT, LEFT):
; pattern offset from the front view, and mirror
face_off:
        .BYTE   0, 1, 2, 2
face_flip:
        .BYTE   0, 0, 0, SPR_FLIPH

; hero pattern and flip by facing (FACE_DOWN, UP, RIGHT, LEFT)
hero_pats:
        .BYTE   SP_HERO_D1, SP_HERO_U1, SP_HERO_S1, SP_HERO_S1
hero_flags:
        .BYTE   0, 0, 0, SPR_FLIPH

;==============================================================================
; Townsfolk: FOLK_MAX people per town who wander the streets.  They
; live only while the player is in a town (folk_init on entry) and
; step aside, swapping places, when the player walks into them.
;==============================================================================

;----------------------------------------------------------------
; folk_init - place the town's people (town_id).
;----------------------------------------------------------------
folk_init:
        LDY     #0
        LDA     town_id
        BEQ     @base
        LDY     #FOLK_MAX
@base:
        LDX     #0
@i:
        LDA     folk_start_x,Y
        STA     folk_x,X
        LDA     folk_start_y,Y
        STA     folk_y,X
        LDA     folk_start_pat,Y
        STA     folk_pat,X
        STZ     folk_face,X     ; FACE_DOWN
        TXA                     ; start out of step, each heading its own way
        INC     A
        STA     folk_wait,X
        AND     #3
        STA     folk_hd,X
        INY
        INX
        CPX     #FOLK_MAX
        BNE     @i
        RTS

;----------------------------------------------------------------
; folk_at - is a townsperson at (tgtx,tgty)?  C=1 yes, X = which.
; Always C=0 outside towns.
;----------------------------------------------------------------
folk_at:
        LDA     loc
        CMP     #LOC_TOWN
        BNE     @no
        LDX     #0
@a:
        LDA     folk_x,X
        CMP     tgtx
        BNE     @n
        LDA     folk_y,X
        CMP     tgty
        BNE     @n
        SEC
        RTS
@n:
        INX
        CPX     #FOLK_MAX
        BNE     @a
@no:
        CLC
        RTS

;----------------------------------------------------------------
; folk_act - the townsfolk's clock: called on every town turn and
; every IDLE_STEP frames while the game waits.  Each person counts
; down their own folk_wait, so they move one at a time, not in step.
; When it runs out they usually walk on the way they were heading,
; sometimes turn (1 in 8) or stand a while (1 in 8); a person who
; is blocked turns and tries one other way.
;----------------------------------------------------------------
folk_act:
        LDX     #0
@f:
        STX     folk_i
        DEC     folk_wait,X
        BNE     @next
        LDA     #8
        JSR     rng_d           ; 1-8
        CMP     #2
        BCC     @rest           ; 1: stand a while
        BNE     @go             ; 3-8: keep going
        JSR     folk_newdir     ; 2: turn
@go:
        JSR     folk_try
        BCS     @walk
        JSR     folk_newdir     ; blocked: turn, try once more
        JSR     folk_try
@walk:
        LDA     #6              ; next step in 3-8 ticks
        JSR     rng_d
        CLC
        ADC     #2
        BRA     @set
@rest:
        LDA     #8              ; standing: 8-15 ticks
        JSR     rng_d
        CLC
        ADC     #7
@set:
        LDX     folk_i
        STA     folk_wait,X
@next:
        LDX     folk_i
        INX
        CPX     #FOLK_MAX
        BNE     @f
        RTS

; folk_newdir - person folk_i heads a random way (0-3: up, down,
; left, right).
folk_newdir:
        LDA     #4
        JSR     rng_d
        DEC     A
        LDX     folk_i
        STA     folk_hd,X
        RTS

; folk_try - person folk_i turns to their heading and steps that way
; if they can.  C=1 moved.
folk_try:
        LDX     folk_i
        LDY     folk_hd,X
        LDA     folk_dirface,Y  ; face it even when blocked
        STA     folk_face,X
        LDA     folk_x,X
        CLC
        ADC     folk_ddx,Y
        STA     tgtx
        LDA     folk_y,X
        CLC
        ADC     folk_ddy,Y
        STA     tgty
        JSR     folk_can_step
        BCC     @no
        LDX     folk_i
        LDA     tgtx
        STA     folk_x,X
        LDA     tgty
        STA     folk_y,X
        SEC
@no:
        RTS

; folk_can_step - may a person step onto (tgtx,tgty)?  C=1 yes.
folk_can_step:
        LDA     tgtx
        CMP     px
        BNE     @notp
        LDA     tgty
        CMP     py
        BEQ     @no
@notp:
        JSR     folk_at
        BCS     @no
        JSR     tileat
        LDA     tgttile
        CMP     #T_FLOOR
        BEQ     @yes
        CMP     #T_ROAD
        BEQ     @yes
@no:
        CLC
        RTS
@yes:
        SEC
        RTS

;----------------------------------------------------------------
; folk_place - sprites 16-21 for the townspeople (inside sprites_update).
;----------------------------------------------------------------
folk_place:
        LDX     #0
@f:
        STX     folk_i
        LDA     folk_x,X
        STA     tgtx
        LDA     folk_y,X
        STA     tgty
        SEC                     ; tween: how far this one walked
        LDA     folk_y,X
        SBC     ofolk_y,X
        TAY
        SEC
        LDA     folk_x,X
        SBC     ofolk_x,X
        JSR     tw_ent
        LDX     folk_i
        LDY     folk_face,X     ; view and mirror by facing
        LDA     face_flip,Y
        STA     spr_flags
        LDA     face_off,Y
        CLC
        ADC     folk_pat,X
        STA     spr_q
        JSR     bob_x           ; out of step person to person
        TXA
        CLC
        ADC     #SPN_FOLK0
        TAX
        LDA     spr_q
        JSR     spr_at
        STZ     spr_dy
        LDX     folk_i
        INX
        CPX     #FOLK_MAX
        BNE     @f
        RTS

folk_ddx:
        .BYTE   0, 0, <-1, 1    ; up, down, left, right
folk_ddy:
        .BYTE   <-1, 1, 0, 0
folk_dirface:
        .BYTE   FACE_UP, FACE_DOWN, FACE_LEFT, FACE_RIGHT
; a person stepping aside for the hero faces back past him
face_back:
        .BYTE   FACE_UP, FACE_DOWN, FACE_LEFT, FACE_RIGHT

; Starting places, Eastmere then Valehaven, on floor or road tiles
; (tools/validate.py checks them against the maps).
folk_start_x:
        .BYTE   5, 21, 10, 27, 8, 22
        .BYTE   12, 16, 25, 7, 24, 11
folk_start_y:
        .BYTE   4, 8, 10, 10, 15, 16
        .BYTE   1, 4, 7, 13, 14, 16
folk_start_pat:
        .BYTE   SP_FOLK_MAN, SP_FOLK_WOMAN, SP_FOLK_GUARD, SP_FOLK_MAN, SP_FOLK_WOMAN, SP_FOLK_GUARD
        .BYTE   SP_FOLK_WOMAN, SP_FOLK_MAN, SP_FOLK_MAN, SP_FOLK_GUARD, SP_FOLK_WOMAN, SP_FOLK_MAN

;==============================================================================
; Effects.  These run in the middle of a turn, over the picture the
; last render_view left (the hero is always at the centre tile, the
; monsters where they were shown).
;==============================================================================

;----------------------------------------------------------------
; fx_slash - the sword stroke over the target tile (tgtx,tgty), two
; frames, turned with the hero's facing.
;----------------------------------------------------------------
fx_slash:
        LDX     pfacing
        LDA     slash_flags,X
        STA     spr_flags
        LDA     #SP_SLASH
        JSR     fx_show
        LDA     #3
        JSR     frames_wait
        LDA     #SP_SLASH2
        JSR     fx_show
        LDA     #4
        JSR     frames_wait
        JSR     cg_enter
        LDX     #SPN_FX
        JSR     spr_hide
        JMP     cg_exit
fx_show:
        PHA
        JSR     cg_enter
        PLA
        LDX     #SPN_FX
        JSR     spr_at
        JMP     cg_exit

; stroke flips by facing (down, up, right, left)
slash_flags:
        .BYTE   SPR_FLIPV|SPR_FLIPH, 0, 0, SPR_FLIPH

;----------------------------------------------------------------
; fx_hit_mon - flash monster slot monidx (all four dragon sprites).
; fx_hit_hero - flash the hero.
; fx_flash - flicker the fx_cnt sprites in fx_list: color offset on,
; off, on, off, three frames each.             Keep tmp0-tmp3.
;----------------------------------------------------------------
fx_hit_mon:
        LDX     monidx
        TXA
        CLC
        ADC     #SPN_MON0
        STA     fx_list
        LDA     #1
        STA     fx_cnt
        LDA     mon_type,X
        CMP     #M_BOSS
        BNE     fx_flash
        LDA     #SPN_DRAG1
        STA     fx_list+1
        LDA     #SPN_DRAG1+1
        STA     fx_list+2
        LDA     #SPN_DRAG1+2
        STA     fx_list+3
        LDA     #4
        STA     fx_cnt
        BRA     fx_flash
fx_hit_hero:
        LDA     #SPN_HERO
        STA     fx_list
        LDA     #1
        STA     fx_cnt
fx_flash:
        LDA     #4
        STA     fx_t
@t:
        JSR     cg_enter
        LDX     fx_cnt
@s:
        DEX
        LDY     fx_list,X
        LDA     spr_fl,Y
        BEQ     @skip           ; hidden: leave it hidden
        EOR     #FX_FLASH
        STA     spr_fl,Y
        PHA
        TYA
        ASL     A
        ASL     A
        ASL     A
        TAY
        PLA
        STA     SPR_TABLE+5,Y
@skip:
        TXA
        BNE     @s
        JSR     cg_exit
        LDA     #3
        JSR     frames_wait
        DEC     fx_t
        BNE     @t
        RTS

;----------------------------------------------------------------
; fx_shake - a heavy blow: the map jolts a step left/up and back for
; six frames.  Only the map moves (sprites can't be read back to move
; with it, and mid-turn they must stay where the last picture put
; them).  Offsets only ever move the view back by 2 steps, so the
; edges show cells that are already right (scroll.asm keeps the hidden
; column and row valid).                       Keeps tmp0-tmp3.
;----------------------------------------------------------------
fx_shake:
        LDX     #0
@f:
        STX     shk_i
        JSR     cg_enter
        LDX     shk_i
        LDA     scr_c           ; X = scr_c*4 - dx, wrapped to 0-319
        ASL     A
        ASL     A
        STA     shk_lo
        LDA     #0
        ROL     A
        STA     shk_hi
        SEC
        LDA     shk_lo
        SBC     shk_dx,X
        STA     shk_lo
        LDA     shk_hi
        SBC     #0
        STA     shk_hi
        BPL     @xok
        CLC                     ; below 0: + 320
        LDA     shk_lo
        ADC     #<320
        STA     shk_lo
        LDA     shk_hi
        ADC     #>320
        STA     shk_hi
@xok:
        LDA     shk_lo
        STA     VRAM_TEXT+VREG_SCXL
        LDA     shk_hi
        STA     VRAM_TEXT+VREG_SCXH
        LDA     scr_r2          ; Y = scr_r2*4 - dy, wrapped to 0-159
        ASL     A
        ASL     A
        SEC
        SBC     shk_dy,X
        BCS     @yok
        ADC     #VPH*8          ; C=0: + 160
@yok:
        STA     VRAM_TEXT+VREG_SCY
        JSR     cg_exit
        JSR     frame_wait
        LDX     shk_i
        INX
        CPX     #SHAKE_N
        BNE     @f
        RTS
SHAKE_N         = 6
shk_dx:
        .BYTE   2, 0, 2, 0, 2, 0        ; ends at 0,0: back in place
shk_dy:
        .BYTE   0, 2, 2, 0, 2, 0

;----------------------------------------------------------------
; frame_wait - one 60 Hz frame of busy wait (FRAME_UNITS delay
; units of about 1290 cycles, calibrated by MCTEST), after the sound
; driver's tick (sound.asm snd_tick).               Trashes A,X,Y.
; frames_wait - A frames.                          Trashes A,X,Y.
;----------------------------------------------------------------
frames_wait:
        STA     fx_wait
@f:
        JSR     frame_wait
        DEC     fx_wait
        BNE     @f
        RTS
;----------------------------------------------------------------
; idle_tick - one frame of the game loop while no key is pressed.
; Time doesn't pass for the game (it is turn-based), but the world
; stirs: every IDLE_FLOW frames the water moves on, every IDLE_BOB the
; monsters, people, wings, glints and fire lane swap frames, and every
; IDLE_STEP in a town the townsfolk's clock ticks (folk_act; whoever
; steps glides there through render_view).
;----------------------------------------------------------------
IDLE_FLOW       = 16            ; water: 2 pixels every quarter second
IDLE_BOB        = 32            ; about half a second
IDLE_STEP       = 8             ; townsfolk clock: 3-8 ticks a step
        .assert (IDLE_STEP & (IDLE_STEP-1)) = 0 && (IDLE_BOB & (IDLE_BOB-1)) = 0, error, "idle masks"
idle_tick:
        JSR     frame_wait
        INC     idle_t
        LDA     idle_t          ; the water flows on
        AND     #IDLE_FLOW-1
        BNE     @wander
        JSR     anim_tick
@wander:
        STZ     idle_upd
        LDA     idle_t          ; bob
        AND     #IDLE_BOB-1
        BNE     @nobob
        LDA     anim_ph
        EOR     #$01
        STA     anim_ph
        INC     idle_upd
@nobob:
        LDA     loc
        CMP     #LOC_TOWN
        BNE     @show
        LDA     idle_t
        AND     #IDLE_STEP-1
        BNE     @show
        JSR     folk_act        ; townsfolk clock
        JMP     render_view     ; glides whoever stepped, shows the bob
@show:
        LDA     idle_upd
        BEQ     @done
        JMP     sprites_update
@done:
        RTS

frame_wait:
        JSR     snd_tick        ; the sound driver runs once a frame
        LDX     #FRAME_UNITS
@u:
        LDY     #0
@d:
        DEY
        BNE     @d
        DEX
        BNE     @u
        RTS

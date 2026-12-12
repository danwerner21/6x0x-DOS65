;______________________________________________________________________________
;  hive.asm - the boss wave: a hive that comes down over the ship
;
;  The hive (art/hive.txt) is 32 x 8 cells of 8x8 steps, each two tiles,
;  drawn into the tile map.  The card's Y scroll brings it down.  While it
;  enters, the picture scrolls one step a frame, and each time a tile row
;  lines up with the top of the screen the next hive row (bottom first) is
;  drawn into it.  (The map is exactly the screen's height, so a row can
;  only be drawn safely once it is fully at the top.)  Then the hive sinks
;  one step every HIVE_DIV frames to HIVE_FLOOR and holds there.  The stars
;  move with it, and stand still while it holds.
;
;  Comb takes one shot and grows back.  Armour cracks, then breaks.  The
;  hull stops shots.  A shot that reaches the core destroys the hive.  Six
;  guards hang below it and dive like any swarm; when all of them are down,
;  more come out of it.  The hive drops stingers of its own.
;______________________________________________________________________________

HV_ENTER        = 1
HV_DESCEND      = 2
HV_HOLD         = 3
HV_BLOW         = 4

C_EMPTY         = 0             ; cell codes (art/hive.txt, data.inc)
C_COMB          = 1
C_ARMOR         = 2
C_CRACKED       = 3
C_HULL          = 4
C_CORE          = 5

HIVE_X          = 32            ; screen x of the left column of cells
HIVE_TCOL       = HIVE_X/4      ; its tile column
HIVE_FLOOR      = 8             ; lowest y of the hive's top (guards then
                                ; hang ~67 steps above the ship)
HIVE_DIV        = 20            ; frames per step down
GUARD_DY        = 67            ; the guards' y below the hive's top
GUARD_WAIT      = 240           ; frames before new guards come out
GROW_FIRST      = 45            ; frames per comb cell grown back: the
GROW_LATER      = 36            ; first hive (lvl < 4), every later one
BLOW_FRAMES     = 150

        .ASSERT HIVE_W*HIVE_H = 256, error, "the hive must be 256 cells"
        .ASSERT HIVE_W = 32, error, "hive.asm assumes 32 cells a row"

;----------------------------------------------------------------
; hive_start - the hive wave (from wave_setup): no swarm, the hive
; starts to come in from above
;----------------------------------------------------------------
hive_start:
        LDX     #NOBJ-1
@o:
        JSR     obj_stop
        STZ     ostate,X
        STZ     oflags,X
        DEX
        BPL     @o
        STZ     exp_t
        STZ     exp_t+1
        LDX     #0
@c:
        LDA     hive_init,X
        STA     hive_cells,X
        INX
        BNE     @c
        LDA     #1
        STA     hive_on
        STZ     hv_go
        LDA     #FCOLS          ; (the wave ends with the hive, not by count)
        STA     bugs_left
        LDA     #HV_ENTER
        STA     hv_state
        LDA     #HIVE_H-1
        STA     hv_row
        LDA     #<-64
        STA     hive_y
        LDA     #160            ; the guards hang centred, no sway
        STA     fx_c
        JSR     grow_frames
        STA     hv_grow
        LDA     #120
        STA     hv_sting
        LDA     #30             ; first guards soon after it is in
        STA     hv_gt
        LDA     #200
        STA     dive_t
        LDA     #SFX_HIVE
        JSR     sfx_play
        JMP     form_calc

;----------------------------------------------------------------
; hive_scroll - in place of the falling stars while the hive is on
;----------------------------------------------------------------
hive_scroll:
        LDA     hv_state
        CMP     #HV_ENTER
        BEQ     @enter
        CMP     #HV_DESCEND
        BNE     @r
        DEC     hv_div
        BNE     @r
        LDA     #HIVE_DIV
        STA     hv_div
        JSR     scroll_step
        INC     hive_y
        LDA     hive_y
        CMP     #HIVE_FLOOR
        BNE     @r
        LDA     #HV_HOLD
        STA     hv_state
@r:
        RTS
; entering: a row is drawn while the card already shows the scroll that
; puts its tile row exactly at the top (drawn a frame early, its top
; pixel line would show at the bottom), then the picture moves on
@enter:
        LDA     scroll_y        ; a tile row exactly at the top?
        AND     #7
        BNE     @mv
        JSR     @row
@mv:
        JSR     scroll_step
        LDA     hv_go
        BEQ     @r2
        INC     hive_y
@r2:
        RTS
@row:
        LDA     #1
        STA     hv_go
        LDA     hv_row          ; the hive's top is row*8 above the screen
        ASL     A
        ASL     A
        ASL     A
        EOR     #$FF
        INC     A
        STA     hive_y
        LDA     scroll_y        ; the tile row at the top...
        LSR     A
        LSR     A
        LSR     A
        SEC
        SBC     hv_row          ; ...less row: the map row of hive row 0
        BCS     @m
        ADC     #20
@m:
        STA     hive_m0
        LDA     hv_row
        JSR     hive_row_draw
        DEC     hv_row
        BPL     @r
        LDA     #HV_DESCEND     ; all in
        STA     hv_state
        LDA     #HIVE_DIV
        STA     hv_div
        RTS

; scroll_step - the picture one step down
scroll_step:
        LDA     scroll_y
        BNE     @d
        LDA     #SCROLL_ROWS
@d:
        DEC     A
        STA     scroll_y
        RTS

;----------------------------------------------------------------
; Drawing cells.  A cell is two tiles at tile row (hive_m0 + row) mod 20,
; tile column HIVE_TCOL + 2*col.
;----------------------------------------------------------------
; hive_row_draw - the cells of hive row A (empty ones leave the stars)
hive_row_draw:
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        STA     hv_cell
        JSR     cells_on
        LDA     #HIVE_W
        STA     cnt
@c:
        LDX     hv_cell
        LDA     hive_cells,X
        BEQ     @n
        JSR     cell_put
@n:
        INC     hv_cell
        DEC     cnt
        BNE     @c
        JMP     vid_off

; cell_draw - draw cell X as it is now.  Keeps X.
cell_draw:
        STX     hv_cell
        JSR     cells_on
        LDX     hv_cell
        JSR     cell_put
        JMP     vid_off

; cell_put - cell X into the map (banks mapped by cells_on).  Keeps X.
cell_put:
        TXA
        LSR     A
        LSR     A
        LSR     A
        LSR     A
        LSR     A               ; row
        CLC
        ADC     hive_m0
        CMP     #20
        BCC     @t
        SBC     #20
@t:
        TAY                     ; tile row
        TXA
        AND     #HIVE_W-1
        ASL     A
        ADC     #HIVE_TCOL      ; (carry clear)
        CLC
        ADC     row80_lo,Y
        STA     vptr
        STA     cptr
        STA     c2ptr
        LDA     row80_hi,Y
        ADC     #>WIN
        STA     vptr+1
        CLC
        ADC     #>(WIN_COLOR-WIN)
        STA     cptr+1
        CLC
        ADC     #>(WINB-WIN_COLOR)
        STA     c2ptr+1
        LDY     hive_cells,X
        LDA     hv_c1,Y
        STA     tmp1
        LDA     hv_c2,Y
        STA     tmp2
        CPY     #C_CORE         ; the core glows hot and cool in turn
        BNE     @g
        LDA     frame_ctr
        AND     #16
        BEQ     @g
        LDA     #HV_CORE_C1B
        STA     tmp1
        LDA     #HV_CORE_C2B
        STA     tmp2
@g:
        LDA     hv_gl,Y
        STA     (vptr)
        LDA     hv_gr,Y
        LDY     #1
        STA     (vptr),Y
        LDA     tmp1
        STA     (cptr)
        STA     (cptr),Y
        LDA     tmp2
        STA     (c2ptr)
        STA     (c2ptr),Y
        RTS

; cell_xy - t16 / u16 = the place of a 16x16 sprite centred on cell X.
; Keeps X.
cell_xy:
        TXA
        AND     #HIVE_W-1
        ASL     A
        ASL     A
        ASL     A
        CLC
        ADC     #HIVE_X-4
        STA     t16
        LDA     #0
        ADC     #0
        STA     t16+1
        TXA
        AND     #$E0
        LSR     A
        LSR     A               ; row*8
        CLC
        ADC     hive_y          ; signed: -56..80
        SEC
        SBC     #4
        STA     u16
        LDA     #0
        BIT     u16
        BPL     @p
        LDA     #$FF
@p:
        STA     u16+1
        RTS

;----------------------------------------------------------------
; hive_update - once a frame of play while the hive is on
;----------------------------------------------------------------
hive_update:
        LDA     hive_on
        BNE     @on
        RTS
@on:
        LDA     hv_state
        CMP     #HV_BLOW
        BNE     @live
        JMP     hive_blow
@live:
        CMP     #HV_ENTER
        BNE     @go
        RTS
@go:
        LDA     frame_ctr       ; the core: hot / cool every 16 frames
        AND     #15
        BNE     @grow
        JSR     cells_on
        LDY     #NCORE-1
@k:
        LDX     core_cells,Y
        PHY
        JSR     cell_put
        PLY
        DEY
        BPL     @k
        JSR     vid_off
@grow:
        DEC     hv_grow
        BNE     @st
        JSR     grow_frames
        STA     hv_grow
        JSR     comb_grow
@st:
        JSR     hive_sting
        JMP     guards_check

; grow_frames - A = frames between regrowths for this hive
grow_frames:
        LDA     #GROW_FIRST
        LDY     lvl
        CPY     #4
        BCC     @r
        LDA     #GROW_LATER
@r:
        RTS

; comb_grow - one broken comb cell grows back (searching from a random
; cell onward)
comb_grow:
        JSR     rand
        TAX
        LDY     #0
@t:
        LDA     hive_init,X
        CMP     #C_COMB
        BNE     @n
        LDA     hive_cells,X
        BEQ     @g
@n:
        INX
        DEY
        BNE     @t
        RTS
@g:
        LDA     #C_COMB
        STA     hive_cells,X
        JMP     cell_draw

; hive_sting - now and then a stinger drops from the hive's underside
; (every 2 x lv_fire + 0-63 frames): a quarter of the time above the
; ship, else anywhere
hive_sting:
        LDA     ship_dead
        ORA     ready_t
        BNE     @r
        DEC     hv_sting
        BNE     @r
        LDY     lvl
        JSR     rand
        AND     #63
        CLC
        ADC     lv_fire,Y
        CLC
        ADC     lv_fire,Y       ; (at most 50+50+63)
        STA     hv_sting
        JSR     rand
        CMP     #$C0
        BCS     @aim
        AND     #HIVE_W-1
        BRA     @col
@aim:
        SEC                     ; column = (ship_x + 8 - HIVE_X) / 8
        LDA     ship_x
        SBC     #HIVE_X-8
        STA     tmp0
        LDA     ship_x+1
        SBC     #0
        BMI     @c0             ; left of the hive
        LSR     A
        ROR     tmp0
        LSR     A
        ROR     tmp0
        LSR     A
        ROR     tmp0
        LDA     tmp0
        CMP     #HIVE_W
        BCC     @col
        LDA     #HIVE_W-1
        BRA     @col
@c0:
        LDA     #0
@col:
        CLC                     ; the lowest cell in that column
        ADC     #(HIVE_H-1)*HIVE_W
        TAX
        LDY     #HIVE_H-1
@f:
        LDA     hive_cells,X
        BNE     @got
        TXA
        SEC
        SBC     #HIVE_W
        TAX
        DEY
        BPL     @f
@r:
        RTS
@got:
        JSR     cell_xy
        CLC                     ; the stinger's body (4 rows into its
        LDA     u16             ; sprite) at the cell's underside
        ADC     #8
        JMP     sting_at

; guards_check - when every guard is down, new ones come out of the hive
; after a while
guards_check:
        LDX     #FCOLS-1
@l:
        LDA     ostate,X
        BNE     @r              ; one is still about
        DEX
        BPL     @l
        DEC     hv_gt
        BNE     @r
        LDA     #GUARD_WAIT
        STA     hv_gt
        LDA     #FCOLS
        STA     bugs_left
        JSR     form_calc
        LDX     #FCOLS-1
@g:
        JSR     obj_stop
        LDA     #BS_RETURN      ; out of the underside and down into place
        STA     ostate,X
        TXA
        STA     b_col,X
        AND     #1              ; mites and hornets in turn
        STA     b_kind,X
        STZ     b_row,X
        LDA     #1
        STA     b_hp,X
        LDA     col_x,X
        STA     ox_lo,X
        STZ     ox_hi,X
        CLC
        LDA     hive_y
        ADC     #HIVE_H*8-16
        STA     oy_lo,X
        STZ     oy_hi,X
        DEX
        BPL     @g
@r:
        RTS

;----------------------------------------------------------------
; shot_hive - the shot against the hive.  C set if it struck a cell.
;----------------------------------------------------------------
shot_hive:
        LDA     hv_state
        CMP     #HV_BLOW
        BCS     @no
        LDA     hive_y          ; dy = shot_y - hive_y, both + 64 (hive_y
        CLC                     ; may be negative while it enters)
        ADC     #64
        STA     tmp0
        LDA     shot_y
        CLC
        ADC     #64
        SEC
        SBC     tmp0
        BCC     @no             ; above the hive
        CMP     #HIVE_H*8
        BCS     @no             ; below it
        AND     #$38            ; row*8
        ASL     A
        ASL     A
        STA     tmp1            ; row*32
        CLC                     ; dx = shot tip (x+7) - HIVE_X in 0..255
        LDA     shot_x
        ADC     #7
        STA     t16
        LDA     shot_x+1
        ADC     #0
        STA     t16+1
        SEC
        LDA     t16
        SBC     #HIVE_X
        STA     t16
        LDA     t16+1
        SBC     #0
        BNE     @no             ; to the left or right of it
        LDA     t16
        LSR     A
        LSR     A
        LSR     A
        ORA     tmp1
        TAX
        LDA     hive_cells,X
        BNE     @hit
@no:
        CLC
        RTS
@hit:
        CMP     #C_HULL
        BEQ     @hull
        CMP     #C_CORE
        BEQ     @core
        CMP     #C_ARMOR
        BEQ     @crack
        LDY     #SC_COMB        ; comb, or cracked armour: broken away
        CMP     #C_COMB
        BEQ     @gone
        LDY     #SC_ARMOR
@gone:
        STZ     hive_cells,X
        PHX
        JSR     add_score
        PLX
        JSR     cell_draw
        JSR     cell_xy
        LDA     #2              ; bits fly, no blast
        JSR     explode_at
        LDA     #SFX_COMB
        BRA     @snd
@crack:
        LDA     #C_CRACKED
        STA     hive_cells,X
        JSR     cell_draw
        LDA     #SFX_CRACK
        BRA     @snd
@hull:
        LDA     #SFX_BLOCK
@snd:
        JSR     sfx_play
        SEC
        RTS
@core:
        JSR     blow_start
        SEC
        RTS

;----------------------------------------------------------------
; The hive blows up: guards and stingers go at once, then the hive
; breaks up piece by piece, and at the end the last of it vanishes in a
; flash and the stars are back.
;----------------------------------------------------------------
blow_start:
        LDA     #HV_BLOW
        STA     hv_state
        LDA     #BLOW_FRAMES
        STA     hv_t
        STZ     drone_on
        LDA     #8
        STA     flash_t
        LDY     #SC_CORE
        JSR     add_score
        LDX     #O_STING+NSTING-1
@s:
        STZ     ostate,X
        DEX
        CPX     #O_STING
        BCS     @s
        LDX     #FCOLS-1
@g:
        LDA     ostate,X
        BEQ     @n
        STZ     ostate,X
        STZ     oflags,X
        LDA     #0
        JSR     explode
@n:
        DEX
        BPL     @g
        LDX     core_cells      ; the big blast at the core
        JSR     cell_xy
        LDA     #1
        JMP     explode_at

hive_blow:
        DEC     hv_t
        BEQ     @end
        LDA     hv_t
        AND     #3
        BNE     @r
        JSR     blow_cell       ; three pieces every 4 frames
        JSR     blow_cell
        JSR     blow_cell
        BCC     @r
        JSR     cell_xy         ; a blast at the last of them
        LDA     hv_t
        AND     #31
        BNE     @sm
        LDA     #6
        STA     flash_t
        LDA     #1
        JMP     explode_at
@sm:
        LDA     #0
        JMP     explode_at
@r:
        RTS
@end:
        JSR     draw_field
        LDA     #8
        STA     flash_t
        STZ     hive_on
        STZ     bugs_left       ; the wave is over
        RTS

; blow_cell - a piece of the hive (searching from a random cell) breaks
; away: C set and X = it, or C clear if none is left
blow_cell:
        JSR     rand
        TAX
        LDY     #0
@f:
        LDA     hive_cells,X
        BNE     @got
        INX
        DEY
        BNE     @f
        CLC
        RTS
@got:
        STZ     hive_cells,X
        JSR     cell_draw
        SEC
        RTS

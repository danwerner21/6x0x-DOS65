;______________________________________________________________________________
;  scroll.asm - the map view: full draws, hardware-scroll glides, tweens
;
;  The map rows 0-19 are a ring (VIDEO_PROGRAMMERS_REFERENCE.md 7.7):
;  screen cell column 0 shows ring column scr_c, screen cell row 0
;  shows ring row scr_r2/2, so
;     ring column (scr_c + c) mod 80 holds the view's cell column c
;     ring row (scr_r2/2 + r) mod 20 holds the view's cell row r
;  whenever the view is tile-aligned (scr_c a multiple of 4, scr_r2 of
;  4).  Scroll X = scr_c*4, Y = scr_r2*4 (sprites_update writes them
;  under the sprite hold, so map and sprites move in the same frame).
;  The scroll mask (map_mode_on) hides the leftmost cell column and the
;  top cell row; the cells that come into view are rewritten there.
;
;  render_view decides per turn:
;   - full draw: first draw, new place, a jump of more than one tile;
;   - glide: the hero stepped one tile (or stood still): 4 frames, each
;     scrolling one cell sideways or half a cell row up/down, writing
;     the hidden edge, and moving every sprite a quarter of the way
;     from where it was shown to where it is now (the "tween").
;  The positions shown last are kept in opx/opy, omon_*, ofolk_*.
;______________________________________________________________________________

        .assert MT_MAX = 64, error, "mt_cell: 8 metatile fields = $200 bytes"
        .assert VPW = SCRW && VPH = 20, error, "the ring is the full 80x20 map area"

;----------------------------------------------------------------
; render_view - draw the map for the current state (see above), place
; every sprite, and remember what was shown.
; On the first draw after moving between the overworld and an
; interior it blanks the map and swaps in the other glyph set.
;----------------------------------------------------------------
render_view:
; going to another place: fade the old one out first (and in at the end)
        STZ     rv_fade
        LDA     cam_ok
        BEQ     @look
        LDA     loc
        CMP     cam_loc
        BEQ     @look
        INC     rv_fade
        JSR     fade_out
@look:
        JSR     mus_region      ; the place's song (or the dragon's)
        LDA     loc             ; LOC_WORLD (0) -> GS_WORLD (0)
        BEQ     @set
        LDA     #GS_INSIDE
@set:
        CMP     cur_set
        BEQ     @draw
        PHA
        LDA     #VPH
        JSR     blank_rows
        PLA
        JSR     gfx_use_set
@draw:
        LDA     map_dirty       ; a tile changed (chest taken)
        BEQ     @clean
        JSR     chest_scan
@clean:
        LDA     cam_ok
        BEQ     @full
        LDA     loc
        CMP     cam_loc
        BNE     @full
        SEC
        LDA     px
        SBC     opx
        STA     cam_dx
        SEC
        LDA     py
        SBC     opy
        STA     cam_dy
        BEQ     @flat
        LDA     cam_dx          ; a vertical step: no sideways part
        BNE     @full
        LDA     cam_dy
@one:
        CMP     #1
        BEQ     @glide
        CMP     #$FF
        BEQ     @glide
        BRA     @full
@flat:
        LDA     cam_dx
        BEQ     @glide          ; stood still: monsters may still move
        BRA     @one
@glide:
        JSR     glide
        LDA     map_dirty
        BEQ     view_snap
        JSR     draw_ring       ; same cells again, plus the changed tile
        BRA     view_snap
@full:
        STZ     cam_dx
        STZ     cam_dy
        STZ     tw_r
        JSR     chest_scan
        JSR     draw_ring
        JSR     sprites_update
; fall through
;----------------------------------------------------------------
; view_snap - remember what is on screen now, for the next glide.
;----------------------------------------------------------------
view_snap:
        LDA     px
        STA     opx
        LDA     py
        STA     opy
        LDX     #MAXMON-1
@m:
        LDA     mon_type,X
        STA     omon_t,X
        LDA     mon_x,X
        STA     omon_x,X
        LDA     mon_y,X
        STA     omon_y,X
        DEX
        BPL     @m
        LDX     #FOLK_MAX-1
@f:
        LDA     folk_x,X
        STA     ofolk_x,X
        LDA     folk_y,X
        STA     ofolk_y,X
        DEX
        BPL     @f
        LDA     loc
        STA     cam_loc
        LDA     #1
        STA     cam_ok
        STZ     map_dirty
; the palette: fade in after a change of place, else follow the time of day
        LDA     rv_fade
        BEQ     @tod
        JMP     fade_in
@tod:
        JSR     pal_tint
        CMP     pal_tod
        BEQ     @same
        LDA     #8
        JMP     pal_look
@same:
        RTS

;----------------------------------------------------------------
; draw_ring - draw the whole view (VPTW x VPTH world tiles centred on
; the player) into the ring at the current scroll position.
;----------------------------------------------------------------
draw_ring:
        JSR     vid_enter
        STZ     rowidx
@vrow:
; world y for this row = py - VPCY + rowidx
        SEC
        LDA     py
        SBC     #VPCY
        CLC
        ADC     rowidx
        STA     tgty
        LDA     rowidx          ; ring row = rowidx*2 + scr_r2/2
        ASL     A
        JSR     ring_rowbase
        STZ     colidx
@vcol:
; world x = px - VPCX + colidx
        SEC
        LDA     px
        SBC     #VPCX
        CLC
        ADC     colidx
        STA     tgtx
        JSR     tileat          ; -> tgttile
        JSR     terrain_mt      ; -> A = metatile
        TAX
        LDA     colidx          ; ring column = colidx*4 + scr_c
        ASL     A
        ASL     A
        JSR     ring_col_n
        TAY
        JSR     blit_mt
        INC     colidx
        LDA     colidx
        CMP     #VPTW
        BNE     @vcol
        INC     rowidx
        LDA     rowidx
        CMP     #VPTH
        BNE     @vrow
        JMP     vid_exit

;----------------------------------------------------------------
; ring_rowbase - rowbase for view cell row A (0-19): ring row
;   (A + scr_r2/2) mod 20.
; ring_col_n - A = (A + scr_c) mod 80, the ring column of view cell
;   column A (0-79).                           both keep X
;----------------------------------------------------------------
ring_rowbase:
        STA     gl_t
        LDA     scr_r2
        LSR     A
        CLC
        ADC     gl_t
        CMP     #VPH
        BCC     @ok
        SBC     #VPH
@ok:
        JMP     rowbase
ring_col_n:
        CLC
        ADC     scr_c
        CMP     #VPW
        BCC     @ok
        SBC     #VPW
@ok:
        RTS

;----------------------------------------------------------------
; glide - the turn's motion over 4 frames.  cam_dx/cam_dy (one of
; them 0, the other -1..1) is the hero's step, which the view follows.
;   Right: write the hidden ring column scr_c with the next world
;     column on the right, then scroll one cell.
;   Left:  scroll one cell back, wait for it to show, then write the
;     ring column now hidden at the left with the new world column.
;   Down/up: the same with half cell rows; a ring row is written on
;     every other frame, when one is wholly under the top mask.
; tw_r is how far (pixels) the sprites still are from their new
; places: 12, 8, 4, 0.
;----------------------------------------------------------------
glide:
        LDA     cam_dx
        ORA     cam_dy
        BNE     @go
        JSR     tw_scan         ; nothing moved at all: just place them
        BCS     @go
        STZ     tw_r
        JMP     sprites_update
@go:
        LDA     #1
        STA     gl_k
        LDA     #12
        STA     tw_r
@frame:
; --- sideways: before the frame ---
        LDA     cam_dx
        CMP     #1
        BNE     @nr
        LDA     gl_k            ; right: sub-column k-1 of world tile
        DEC     A               ; px - VPCX + VPTW-1
        STA     gl_q
        LDA     px
        CLC
        ADC     #VPTW-1-VPCX
        JSR     ring_col
        LDA     scr_c
        INC     A
        CMP     #VPW
        BCC     @rc
        LDA     #0
@rc:
        STA     scr_c
        BRA     @vert
@nr:
        CMP     #$FF
        BNE     @vert
        LDA     scr_c           ; left: scroll first, write after
        BNE     @lc
        LDA     #VPW
@lc:
        DEC     A
        STA     scr_c
; --- up/down: before the frame ---
@vert:
        LDA     cam_dy
        CMP     #1
        BNE     @nd
        LDA     gl_k            ; down: on frames 1 and 3 the top ring
        LSR     A               ; row is hidden; it gets half (k>>1)
        BCC     @dstep          ; of world tile row py - VPCY + VPTH-1
        STA     gl_q
        LDA     py
        CLC
        ADC     #VPTH-1-VPCY
        JSR     ring_row
@dstep:
        LDA     scr_r2
        INC     A
        CMP     #VPH*2
        BCC     @rd
        LDA     #0
@rd:
        STA     scr_r2
        BRA     @show
@nd:
        CMP     #$FF
        BNE     @show
        LDA     scr_r2
        BNE     @ru
        LDA     #VPH*2
@ru:
        DEC     A
        STA     scr_r2
; --- show this frame: sprites, then the scroll registers ---
@show:
        JSR     sprites_update
        JSR     frame_wait
; --- after the frame: the left / up edge, now hidden ---
        LDA     cam_dx
        CMP     #$FF
        BNE     @nl
        LDA     #4              ; left: sub-column 4-k of world tile
        SEC                     ; px - VPCX
        SBC     gl_k
        STA     gl_q
        LDA     px
        SEC
        SBC     #VPCX
        JSR     ring_col
@nl:
        LDA     cam_dy
        CMP     #$FF
        BNE     @nu
        LDA     gl_k            ; up: on frames 2 and 4 a whole ring row
        LSR     A               ; is under the top mask; frame 2 gets
        BCS     @nu             ; the lower half (1), frame 4 the upper
        STA     gl_q            ; (0) of world tile row py - VPCY
        LDA     #2
        SEC
        SBC     gl_q
        STA     gl_q
        LDA     py
        SEC
        SBC     #VPCY
        JSR     ring_row
@nu:
        SEC
        LDA     tw_r
        SBC     #4
        STA     tw_r
        INC     gl_k
        LDA     gl_k
        CMP     #5
        BEQ     @done
        JMP     @frame
@done:
        STZ     tw_r
        RTS

;----------------------------------------------------------------
; ring_col - write ring column scr_c with cell column gl_q (0-3) of
; world tile column A, for the VPTH tile rows of the view.
;----------------------------------------------------------------
ring_col:
        STA     tgtx
        JSR     vid_enter
        STZ     rowidx
@r:
        SEC
        LDA     py
        SBC     #VPCY
        CLC
        ADC     rowidx
        STA     tgty
        JSR     tileat
        JSR     terrain_mt
        STA     gl_mt
        LDA     rowidx
        ASL     A
        JSR     ring_rowbase
        LDA     gl_q            ; upper cell: field q
        LDX     gl_mt
        LDY     scr_c
        JSR     mt_cell
        LDA     scr_c           ; lower cell: field 4+q, next row
        CLC
        ADC     #SCRW
        TAY
        LDA     gl_q
        ORA     #4
        LDX     gl_mt
        JSR     mt_cell
        INC     rowidx
        LDA     rowidx
        CMP     #VPTH
        BNE     @r
        JMP     vid_exit

;----------------------------------------------------------------
; ring_row - write ring row scr_r2/2 with cell row gl_q (0-1) of
; world tile row A, for the VPTW tile columns of the view.
;----------------------------------------------------------------
ring_row:
        STA     tgty
        JSR     vid_enter
        LDA     #0
        JSR     ring_rowbase
        STZ     colidx
@c:
        SEC
        LDA     px
        SBC     #VPCX
        CLC
        ADC     colidx
        STA     tgtx
        JSR     tileat
        JSR     terrain_mt
        STA     gl_mt
        LDA     colidx
        ASL     A
        ASL     A
        JSR     ring_col_n
        STA     gl_col
        STZ     gl_t            ; the 4 cells: fields q*4 + 0..3
@cell:
        LDA     gl_q
        ASL     A
        ASL     A
        ORA     gl_t
        LDX     gl_mt
        LDY     gl_col
        JSR     mt_cell
        INC     gl_col
        INC     gl_t
        LDA     gl_t
        CMP     #4
        BNE     @cell
        INC     colidx
        LDA     colidx
        CMP     #VPTW
        BNE     @c
        JMP     vid_exit

;----------------------------------------------------------------
; mt_cell - write cell field A (0-7) of metatile X at column Y of the
; row set up by rowbase (Y >= 80 is the next row).  Inside vid_enter.
;   Trashes A,Y, ptr2; keeps X.
;----------------------------------------------------------------
mt_cell:
        STY     gl_y
        PHA                     ; ptr2 = mt_data + A*MT_MAX
        LSR     A
        LSR     A
        STA     ptr2+1
        PLA
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        CLC
        ADC     #<mt_data
        STA     ptr2
        LDA     ptr2+1
        ADC     #>mt_data
        STA     ptr2+1
        TXA                     ; glyph
        TAY
        LDA     (ptr2),Y
        LDY     gl_y
        STA     (vptr),Y
        INC     ptr2+1          ; +8 fields: color
        INC     ptr2+1
        TXA
        TAY
        LDA     (ptr2),Y
        LDY     gl_y
        STA     (cptr),Y
        INC     ptr2+1          ; +8 fields: second color
        INC     ptr2+1
        TXA
        TAY
        LDA     (ptr2),Y
        LDY     gl_y
        STA     (c2ptr),Y
        RTS

;----------------------------------------------------------------
; tw_scan - did any monster or townsperson move since the last
; picture?  C=1 yes.
;----------------------------------------------------------------
tw_scan:
        LDX     #MAXMON-1
@m:
        LDA     mon_type,X
        CMP     #M_NONE
        BEQ     @mn
        CMP     omon_t,X
        BNE     @mn             ; new in this slot: it just appears
        LDA     mon_x,X
        CMP     omon_x,X
        BNE     @yes
        LDA     mon_y,X
        CMP     omon_y,X
        BNE     @yes
@mn:
        DEX
        BPL     @m
        LDA     loc
        CMP     #LOC_TOWN
        BNE     @no
        LDX     #FOLK_MAX-1
@f:
        LDA     folk_x,X
        CMP     ofolk_x,X
        BNE     @yes
        LDA     folk_y,X
        CMP     ofolk_y,X
        BNE     @yes
        DEX
        BPL     @f
@no:
        CLC
        RTS
@yes:
        SEC
        RTS

;----------------------------------------------------------------
; Sprite tweens.  A sprite drawn at its tile for the current state
; is moved by (cam_d - its_d) * tw_r pixels on each axis, where its_d
; is how far it moved since the last picture (-1..1; anything else,
; or a new monster, counts as 0 and just appears).
;   tw_ent  - A = its x move, Y = its y move  -> tw_x, tw_y
;   tw_still - a thing that doesn't move (king, chests, fire lane)
;   tw_mon  - monster slot X                  all keep X
;----------------------------------------------------------------
tw_mon:
        LDA     mon_type,X
        CMP     omon_t,X
        BNE     tw_still
        SEC
        LDA     mon_y,X
        SBC     omon_y,X
        TAY
        SEC
        LDA     mon_x,X
        SBC     omon_x,X
        BRA     tw_ent
tw_still:
        LDA     #0
        TAY
tw_ent:
        STY     gl_t
        JSR     tw_axis
        LDA     cam_dx
        SEC
        SBC     gl_d
        JSR     tw_mul
        STA     tw_x
        LDA     gl_t
        JSR     tw_axis
        LDA     cam_dy
        SEC
        SBC     gl_d
        JSR     tw_mul
        STA     tw_y
        RTS
; tw_axis - gl_d = A if it is -1, 0 or 1, else 0
tw_axis:
        CMP     #1
        BEQ     @ok
        CMP     #$FF
        BEQ     @ok
        LDA     #0
@ok:
        STA     gl_d
        RTS
; tw_mul - A = A * tw_r, for A = -2..2
tw_mul:
        CMP     #0
        BEQ     @z
        PHP                     ; N = the sign
        BPL     @p
        EOR     #$FF
        INC     A
@p:
        CMP     #2              ; C = |A| is 2
        LDA     tw_r
        BCC     @one
        ASL     A
@one:
        PLP
        BPL     @z
        EOR     #$FF
        INC     A
@z:
        RTS

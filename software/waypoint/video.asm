;______________________________________________________________________________
;  video.asm - card set-up, the moon's surface, sprites, palette, text rows
;
;  The card is reached through task 1: bank A ($A000) and bank B ($B000)
;  are mapped onto video pages and task 1 is made active.  vid_off puts
;  bank B back on text page 1 (the firmware console writes through it)
;  and returns to task 0.  Program code and data stay below $A000, so
;  they are visible in both tasks.
;______________________________________________________________________________

; map_a / map_b - physical page Y into bank A / B of task 1, task 1 active.
; Trashes A, X.
map_a:
        LDA     #1
        LDX     #$0A
        JSR     SETPAGE
        LDA     #1
        STA     PC6502_ACT_TASK
        RTS
map_b:
        LDA     #1
        LDX     #$0B
        JSR     SETPAGE
        LDA     #1
        STA     PC6502_ACT_TASK
        RTS

; regs - register / palette / sprite table page into bank A
regs:
        LDY     #PG_REGS
        JMP     map_a

; cells_on - bank A = text page 1 (glyphs, colors), bank B = second colors
cells_on:
        LDY     #PG_TEXT1
        JSR     map_a
        LDY     #PG_MC2
        JMP     map_b

; vid_off - bank B back to text page 1, back to task 0.  Keeps X, Y.
vid_off:
        PHX
        PHY
        LDA     #1
        LDX     #$0B
        LDY     #PG_TEXT1
        JSR     SETPAGE
        PLY
        PLX
        LDA     #0
        STA     PC6502_ACT_TASK
        RTS

; memcpy - copy cnt bytes from strp to ptr
memcpy:
        LDY     #0
        LDX     cnt+1
        BEQ     @tail
@page:
        LDA     (strp),Y
        STA     (ptr),Y
        INY
        BNE     @page
        INC     strp+1
        INC     ptr+1
        DEX
        BNE     @page
@tail:
        LDX     cnt
        BEQ     @done
@t:
        LDA     (strp),Y
        STA     (ptr),Y
        INY
        DEX
        BNE     @t
@done:
        RTS

;----------------------------------------------------------------
; vid_init - palette, glyphs, sprite patterns, then Multicolor 80 +
; Mixed with sprites on (the surface is drawn by draw_world)
;----------------------------------------------------------------
vid_init:
        JSR     regs
        SETREG  R_SPRON, OFF
        SETREG  R_HOLD, OFF
        LDX     #47
@pal:
        LDA     pal_data,X
        STA     PALTAB,X
        DEX
        BPL     @pal
; (the ground's glyphs come with each moon: load_moon)
; sprite table: all hidden
        LDX     #0
@st:
        STZ     SPRTAB,X
        INX
        BNE     @st
        SETREG  R_SPRBASE, $40
; patterns -> VRAM $4000: 32 to a 4K page
        .IF     NPATTERNS > 32
PAT_FIRST           = 32
        .ELSE
PAT_FIRST           = NPATTERNS
        .ENDIF
        SETW16  strp, pattern_data
        LDY     #PG_PAT
        JSR     map_a
        SETW16  ptr, WIN
        SETW16  cnt, PAT_FIRST*128
        JSR     memcpy
        .IF     NPATTERNS > 32
            LDY     #PG_PAT+1
            JSR     map_a
            SETW16  ptr, WIN
            SETW16  cnt, (NPATTERNS-32)*128
            JSR     memcpy
        .ENDIF
; modes
        JSR     regs
        SETREG  R_TEXT, OFF
        SETREG  R_LORES, OFF
        SETREG  R_HIRES, OFF
        LDA     #0
        STA     WIN+R_SCXL
        STA     WIN+R_SCXH
        STA     WIN+R_SCY
        SETREG  R_MASK, $01     ; hide the left tile column (filled black)
        SETREG  R_80COL, ON
        SETREG  R_MIXED, ON
        SETREG  R_PAGE, ON
        SETREG  R_PALSEL, ON
        SETREG  R_MULTI, ON
        SETREG  R_SPRON, ON
        JMP     vid_off
        .ASSERT NPATTERNS <= 64, error, "patterns fill two 4K pages at most"

;----------------------------------------------------------------
; The surface and the camera.  The world is WORLD_COLS tile columns; the
; card's map is 80, and world column w lives in map column w mod 80.
; The map holds world columns map_lo .. map_lo+79, which is right for a
; camera anywhere from 4 map_lo - 4 to 4 map_lo.  The left tile column of
; the screen is hidden (R_MASK), so at either end of that range one map
; column is out of sight and can be loaded with the next world column:
; the camera stops on each tile boundary for that (one column a frame,
; up to 4 steps a frame).
;----------------------------------------------------------------
CAM_MAX         = WORLD_W - 320
CAM_L           = 120           ; the lander's middle is kept between these
CAM_R           = 200

; load_moon - moon A: its block into moon_work, its glyphs into the
; character generator (from GLYPH_FIRST; the text font below is left
; alone), its rock colours, and its hazards reset.  The tiles go black
; first, so the glyphs can change out of sight: cam_place draws next.
load_moon:
        STA     moon
        JSR     cells_on        ; every tile black (both colour bytes 0)
        SETW16  ptr, WIN_COLOR
        SETW16  vptr, WINB
        LDX     #>TILE_CELLS    ; whole pages, then the rest (not the text
        LDY     #0              ; rows' colours after the tiles)
@bk:
        LDA     #0
        STA     (ptr),Y
        STA     (vptr),Y
        INY
        BNE     @bk
        INC     ptr+1
        INC     vptr+1
        DEX
        BNE     @bk
@bt:
        LDA     #0
        STA     (ptr),Y
        STA     (vptr),Y
        INY
        CPY     #<TILE_CELLS
        BNE     @bt
        LDX     moon
        LDA     moon_blo,X
        STA     strp
        LDA     moon_bhi,X
        STA     strp+1
        SETW16  ptr, moon_work
        SETW16  cnt, MOON_SIZE
        JSR     memcpy
        JSR     regs
        LDX     moon
        LDA     moon_glo,X
        STA     strp
        LDA     moon_ghi,X
        STA     strp+1
        LDA     moon_gnlo,X
        STA     cnt
        LDA     moon_gnhi,X
        STA     cnt+1
        LDA     #GLYPH_FIRST
        STA     WIN+R_CGADDR
@gl:
        LDA     (strp)
        STA     WIN+R_CGDATA
        INC     strp
        BNE     @g1
        INC     strp+1
@g1:
        LDA     cnt
        BNE     @g2
        DEC     cnt+1
@g2:
        DEC     cnt
        LDA     cnt
        ORA     cnt+1
        BNE     @gl
        LDX     #11             ; rock: palette entries 8-B
@rp:
        LDA     rock_pal,X
        STA     PALTAB+8*3,X
        DEX
        BPL     @rp
        JSR     vid_off
        JMP     hazards_start
        .ASSERT <TILE_CELLS <> 0, error, "load_moon's tail loop needs a part page"
        .ASSERT JOBS_PER_MOON = 5, error, "s_of5 says OF 5"

; cam_place - camera on the lander (on a tile boundary), whole map drawn
cam_place:
        LDA     #160
        JSR     cam_want
        LDA     t16
        AND     #$FC
        STA     cam_x
        LDA     t16+1
        STA     cam_x+1
        STA     tmp0            ; map_lo = cam_x / 4
        LDA     cam_x
        LSR     tmp0
        ROR     A
        LSR     tmp0
        ROR     A
        STA     map_lo
        JSR     draw_world
        JMP     set_scx

; cam_want - t16 = the camera that puts the lander's middle at screen
; x A, kept within the world
cam_want:
        STA     tmp0
        CLC
        LDA     lx_lo
        ADC     #8
        STA     t16
        LDA     lx_hi
        ADC     #0
        STA     t16+1
        SEC
        LDA     t16
        SBC     tmp0
        STA     t16
        LDA     t16+1
        SBC     #0
        STA     t16+1
        BPL     @hi
        STZ     t16
        STZ     t16+1
        RTS
@hi:
        LDA     t16
        CMP     #<(CAM_MAX+1)
        LDA     t16+1
        SBC     #>(CAM_MAX+1)
        BCC     @r
        SETW16  t16, CAM_MAX
@r:
        RTS

; cam_step - once a frame: follow the lander when it leaves the middle
cam_step:
        LDA     hud_on          ; (only in play or the demo: the score pages
        BEQ     @r              ; are text, on the same memory as the tiles)
        LDA     ls_state
        CMP     #LS_WRECKED
        BEQ     @r
        SEC                     ; u16 = the lander's left edge on screen
        LDA     lx_lo
        SBC     cam_x
        STA     u16
        LDA     lx_hi
        SBC     cam_x+1
        STA     u16+1
        BMI     @left
        BNE     @right
        LDA     u16
        CMP     #CAM_L-8
        BCC     @left
        CMP     #CAM_R-8+1
        BCS     @right
@r:
        RTS
@left:
        LDA     #CAM_L
        BRA     @want
@right:
        LDA     #CAM_R
@want:
        JSR     cam_want        ; t16 = where it would like to be
        LDA     t16
        CMP     cam_x
        LDA     t16+1
        SBC     cam_x+1
        BCC     @goleft
        LDA     t16
        CMP     cam_x
        BNE     @goright
        LDA     t16+1
        CMP     cam_x+1
        BEQ     @r
; right: at 4 map_lo the column map_lo is hidden: load map_lo + 80
@goright:
        JSR     lo4
        LDA     cam_x
        CMP     u16
        BNE     @rc
        LDA     cam_x+1
        CMP     u16+1
        BNE     @rc
        LDA     map_lo
        CMP     #WORLD_COLS-80
        BCS     @rc
        JSR     mod80
        STA     dc_map
        LDA     map_lo
        CLC
        ADC     #80
        TAY
        JSR     draw_one
        INC     map_lo
        JSR     lo4
@rc:
        LDA     t16             ; no further than 4 map_lo
        CMP     u16
        LDA     t16+1
        SBC     u16+1
        BCC     @take_t
        BRA     @take_u
; left: at 4 map_lo - 4 the column map_lo - 1 is hidden: load it
@goleft:
        JSR     lo4m
        LDA     map_lo
        BEQ     @lc
        LDA     cam_x
        CMP     u16
        BNE     @lc
        LDA     cam_x+1
        CMP     u16+1
        BNE     @lc
        DEC     map_lo
        LDA     map_lo
        JSR     mod80
        STA     dc_map
        LDY     map_lo
        JSR     draw_one
        JSR     lo4m
@lc:
        LDA     u16+1           ; no further than 4 map_lo - 4
        BMI     @take_t
        LDA     t16
        CMP     u16
        LDA     t16+1
        SBC     u16+1
        BCS     @take_t
@take_u:
        LDA     u16
        STA     cam_x
        LDA     u16+1
        STA     cam_x+1
        JMP     set_scx
@take_t:
        LDA     t16
        STA     cam_x
        LDA     t16+1
        STA     cam_x+1
; set_scx - scx = cam_x mod 320 (written to the card in video_frame)
set_scx:
        LDA     cam_x
        STA     scx
        LDA     cam_x+1
        STA     scx+1
@l:
        SEC
        LDA     scx
        SBC     #<320
        TAX
        LDA     scx+1
        SBC     #>320
        BCC     @r
        STA     scx+1
        STX     scx
        BRA     @l
@r:
        RTS

; lo4 - u16 = 4 map_lo; lo4m - u16 = 4 map_lo - 4
lo4:
        STZ     u16+1
        LDA     map_lo
        ASL     A
        ROL     u16+1
        ASL     A
        ROL     u16+1
        STA     u16
        RTS
lo4m:
        JSR     lo4
        SEC
        LDA     u16
        SBC     #4
        STA     u16
        LDA     u16+1
        SBC     #0
        STA     u16+1
        RTS

; mod80 - A = A mod 80
mod80:
        SEC
@l:
        CMP     #80
        BCC     @r
        SBC     #80
        BRA     @l
@r:
        RTS

; draw_one - world column Y into map column dc_map
draw_one:
        PHY
        JSR     cells_on
        PLY
        JSR     draw_col
        JMP     vid_off

; draw_world - world columns map_lo .. map_lo+79, each into its map column
draw_world:
        JSR     cells_on
        LDA     map_lo
        JSR     mod80
        STA     dc_map
        LDY     map_lo
        LDX     #80
@c:
        PHX
        PHY
        JSR     draw_col
        PLY
        PLX
        INY
        INC     dc_map
        LDA     dc_map
        CMP     #80
        BNE     @n
        STZ     dc_map
@n:
        DEX
        BNE     @c
        JMP     vid_off

; draw_col - world column Y into map column dc_map (cells mapped)
draw_col:
        STY     dc_world
        LDA     dc_map
        STA     vptr
        STA     cptr
        STA     c2ptr
        LDA     #>WIN
        STA     vptr+1
        LDA     #>WIN_COLOR
        STA     cptr+1
        LDA     #>WINB
        STA     c2ptr+1
        LDA     col_srow,Y
        AND     #$7F
        STA     dc_srow
        LDA     col_srow,Y
        AND     #$80
        STA     dc_pad
        LDA     #$FF            ; first solid row: found on the way down
        STA     dc_solid
        STZ     dc_row
@r:
        LDY     dc_world
        LDA     dc_row
        CMP     col_star,Y
        BEQ     @star
        CMP     dc_srow
        BCC     @space
        LDA     dc_solid
        CMP     #$FF
        BNE     @rock           ; already in the rock below
        SEC                     ; surface tile k = row - srow (0-3)
        LDA     dc_row
        SBC     dc_srow
        CMP     #4
        BCS     @below
        TAX
        LDA     col_gtab_lo,X
        STA     strp
        LDA     col_gtab_hi,X
        STA     strp+1
        LDA     (strp),Y        ; col_g<k>,Y
        BEQ     @below
        STA     tmp0
        LDA     #C_SURF1
        LDX     #C_SURF2
        BIT     dc_pad
        BPL     @put
        LDA     #C_PAD1
        LDX     #C_PAD2
        BRA     @put
@below:
        LDA     dc_row
        STA     dc_solid
@rock:
        LDA     dc_row          ; solid rock, four kinds in turn
        ASL     A
        ADC     dc_row
        ADC     dc_map
        AND     #3
        CLC
        ADC     #G_SOLID
        STA     tmp0
        SEC
        LDA     dc_row
        SBC     dc_solid
        CMP     #2
        LDA     #C_SOLID1       ; just under the surface, then deeper
        BCC     @sx
        LDA     #C_DEEP1
@sx:
        LDX     #0
        BRA     @put
@star:
        LDA     col_sgl,Y
        STA     tmp0
        LDA     col_sc2,Y
        TAX
        LDA     col_sc1,Y
        BRA     @put
@space:
        LDA     #G_BLANK
        STA     tmp0
        LDA     #0
        LDX     #0
@put:
        STA     (cptr)
        TXA
        STA     (c2ptr)
        LDA     tmp0
        STA     (vptr)
; next row: 80 on
        CLC
        LDA     vptr
        ADC     #80
        STA     vptr
        STA     cptr
        STA     c2ptr
        BCC     @n
        INC     vptr+1
        INC     cptr+1
        INC     c2ptr+1
@n:
        INC     dc_row
        LDA     dc_row
        CMP     #20
        BEQ     @end
        JMP     @r
@end:
        RTS

col_gtab_lo:
        .BYTE   <col_g0, <col_g1, <col_g2, <col_g3
col_gtab_hi:
        .BYTE   >col_g0, >col_g1, >col_g2, >col_g3
        .ASSERT WORLD_COLS <= 256, error, "column tables are indexed by Y"

;----------------------------------------------------------------
; video_frame - once a frame: sprite table, palette, instruments
;----------------------------------------------------------------
video_frame:
        JSR     regs
        SETREG  R_HOLD, ON
        JSR     sprites_write
        LDA     scx             ; scroll and sprites change together
        STA     WIN+R_SCXL
        LDA     scx+1
        STA     WIN+R_SCXH
        SETREG  R_HOLD, OFF
        JSR     pal_twinkle
        JSR     pal_pads
        JSR     pal_flash
        JSR     txt_on
        LDA     hud_on          ; (not on the title's pages)
        BEQ     @off
        LDA     hud_dirty
        BEQ     @i
        JSR     hud_top
@i:
        LDA     frame_ctr       ; the readouts: every 4th frame
        AND     #3
        BNE     @off
        JSR     hud_readouts
@off:
        JMP     vid_off

; pal_twinkle - every 6 frames entries 1-3 step along the twinkle ramp,
; each a different distance along it (registers mapped)
pal_twinkle:
        DEC     tw_wait
        BPL     @r
        LDA     #5
        STA     tw_wait
        LDA     tw_phase
        INC     A
        CMP     #6
        BCC     @p
        LDA     #0
@p:
        STA     tw_phase
        LDY     #0
        STA     tmp0
@e:
        LDA     tmp0
        ASL     A
        ADC     tmp0
        TAX
        LDA     tw_data,X
        STA     PALTAB+3,Y
        LDA     tw_data+1,X
        STA     PALTAB+4,Y
        LDA     tw_data+2,X
        STA     PALTAB+5,Y
        LDA     tmp0
        CLC
        ADC     #2
        CMP     #6
        BCC     @n
        SBC     #6
@n:
        STA     tmp0
        INY
        INY
        INY
        CPY     #9
        BNE     @e
@r:
        RTS

; pal_pads - the pad lights pulse amber (registers mapped)
pal_pads:
        LDA     frame_ctr
        AND     #7
        BNE     @r
        LDA     frame_ctr
        LSR     A
        LSR     A
        LSR     A
        AND     #7
        TAX
        LDA     padlight,X
        STA     PALTAB+PE_PADLIGHT*3
        LSR     A
        STA     PALTAB+PE_PADLIGHT*3+1
        STZ     PALTAB+PE_PADLIGHT*3+2
@r:
        RTS
padlight:
        .BYTE   $FF, $E0, $B0, $80, $60, $80, $B0, $E0

; pal_flash - flash_t > 0: the sky lights up, dimming as flash_t runs
; down (registers mapped)
pal_flash:
        LDA     flash_t
        BEQ     @r
        DEC     flash_t
        BEQ     @black
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        STA     PALTAB
        LSR     A
        STA     PALTAB+1
        LSR     A
        STA     PALTAB+2
        RTS
@black:
        STZ     PALTAB
        STZ     PALTAB+1
        STZ     PALTAB+2
@r:
        RTS

;----------------------------------------------------------------
; sprites_write - the whole sprite table (registers mapped).  Sprite x
; on screen = world x - cam_x.
;----------------------------------------------------------------
sprites_write:
; the lander and its flame
        LDA     ls_state
        CMP     #LS_WRECKED
        BNE     @lv
        STZ     SPRTAB+SPR_LANDER*8+5
        STZ     SPRTAB+SPR_FLAME*8+5
        JMP     @bur
@lv:
        SEC
        LDA     lx_lo
        SBC     cam_x
        STA     SPRTAB+SPR_LANDER*8
        STA     SPRTAB+SPR_FLAME*8
        LDA     lx_hi
        SBC     cam_x+1
        STA     SPRTAB+SPR_LANDER*8+1
        STA     SPRTAB+SPR_FLAME*8+1
        LDA     ly_lo
        STA     SPRTAB+SPR_LANDER*8+2
        STA     SPRTAB+SPR_FLAME*8+2
        LDA     ly_hi
        STA     SPRTAB+SPR_LANDER*8+3
        STA     SPRTAB+SPR_FLAME*8+3
        JSR     tilt_abs        ; X = |tilt|, A = flip flag
        STA     tmp1
        TXA
        CLC
        ADC     #SP_LANDER0
        STA     SPRTAB+SPR_LANDER*8+4
        LDA     tmp1
        ORA     #SPF_SHOWN
        STA     SPRTAB+SPR_LANDER*8+5
; flame: by throttle (1-6 small, 7-12 medium, 13-16 large), two flickers
        TXA
        ASL     A
        STA     tmp0
        ASL     A
        ADC     tmp0            ; |tilt| x 6
        STA     tmp0
        LDY     thr
        LDA     flame_sz,Y
        CLC
        ADC     tmp0
        STA     tmp0
        LDA     frame_ctr
        LSR     A
        LSR     A
        AND     #1
        CLC
        ADC     tmp0
        ADC     #SP_FLAME0S1
        STA     SPRTAB+SPR_FLAME*8+4
        JSR     burning
        LDA     #0
        BCC     @nofl
        LDA     tmp1
        ORA     #SPF_SHOWN
@nofl:
        STA     SPRTAB+SPR_FLAME*8+5
; burst (double size)
@bur:
        LDA     burst_t
        BEQ     @nob
        SEC
        LDA     burst_x
        SBC     cam_x
        STA     SPRTAB+SPR_BURST*8
        LDA     burst_x+1
        SBC     cam_x+1
        STA     SPRTAB+SPR_BURST*8+1
        LDA     burst_y
        STA     SPRTAB+SPR_BURST*8+2
        LDA     burst_y+1
        STA     SPRTAB+SPR_BURST*8+3
        LDA     burst_pat
        STA     SPRTAB+SPR_BURST*8+4
        LDA     #SPF_SHOWN|SPF_DOUBLE
@nob:
        STA     SPRTAB+SPR_BURST*8+5
; debris
        LDX     #NDEBRIS-1
@d:
        LDA     d_life,X
        BEQ     @dh
        TXA                     ; two kinds; in the last third a small bit
        AND     #1
        CLC
        ADC     #SP_DEBRIS1
        LDY     d_life,X
        CPY     #20
        BCS     @dp
        LDA     #SP_DEBRIS3
@dp:
        STA     tmp0
        TXA
        ASL     A
        ASL     A
        ASL     A
        TAY
        SEC
        LDA     d_xlo,X
        SBC     cam_x
        STA     SPRTAB,Y
        LDA     d_xhi,X
        SBC     cam_x+1
        STA     SPRTAB+1,Y
        LDA     d_ylo,X
        STA     SPRTAB+2,Y
        LDA     d_yhi,X
        STA     SPRTAB+3,Y
        LDA     tmp0
        STA     SPRTAB+4,Y
        LDA     #SPF_SHOWN
        STA     SPRTAB+5,Y
        BRA     @dn
@dh:
        TXA
        ASL     A
        ASL     A
        ASL     A
        TAY
        LDA     #0
        STA     SPRTAB+5,Y
@dn:
        DEX
        BPL     @d
; the beacon over the pad to land on (bobbing), or at the screen's edge
; an arrow pointing the way to it
        LDA     ls_state
        CMP     #LS_WRECKED
        BNE     @bc
        LDA     #0
        JMP     @nobc
@bc:
        LDX     target
        CLC
        LDA     pad_x0lo,X      ; centre: (x0 + x1) / 2 - 8
        ADC     pad_x1lo,X
        STA     t16
        LDA     pad_x0hi,X
        ADC     pad_x1hi,X
        LSR     A
        ROR     t16
        STA     t16+1
        SEC
        LDA     t16
        SBC     #8
        STA     t16
        BCS     @bx
        DEC     t16+1
@bx:
        SEC                     ; on screen
        LDA     t16
        SBC     cam_x
        STA     t16
        LDA     t16+1
        SBC     cam_x+1
        STA     t16+1
        LDA     frame_ctr
        LSR     A
        LSR     A
        LSR     A
        AND     #3
        TAY
        LDA     pad_y,X
        SEC
        SBC     #30
        CLC
        ADC     bob,Y
        STA     SPRTAB+SPR_BEACON*8+2
        STZ     SPRTAB+SPR_BEACON*8+3
        LDA     #SP_BEACON
        STA     tmp0
        LDA     #SPF_SHOWN
        STA     tmp1
        LDA     t16+1
        BMI     @bl
        BEQ     @bput
        CMP     #2
        BCS     @br
        LDA     t16
        CMP     #<(320-4)
        BCC     @bput
@br:
        SETW16  t16, 320-16     ; off to the right
        LDA     #SPF_SHOWN
        BRA     @arw
@bl:
        LDA     t16+1           ; a little way off the left: still the beacon
        CMP     #$FF
        BNE     @fl
        LDA     t16
        CMP     #<-12
        BCS     @bput
@fl:
        SETW16  t16, 4          ; off to the left
        LDA     #SPF_SHOWN|SPF_FLIPH
@arw:
        STA     tmp1
        LDA     #SP_ARROW
        STA     tmp0
        LDA     pad_y,X         ; at the pad's height, blinking
        SEC
        SBC     #20
        STA     SPRTAB+SPR_BEACON*8+2
        LDA     frame_ctr
        AND     #$10
        BEQ     @bput
        STZ     tmp1
@bput:
        LDA     t16
        STA     SPRTAB+SPR_BEACON*8
        LDA     t16+1
        STA     SPRTAB+SPR_BEACON*8+1
        LDA     tmp0
        STA     SPRTAB+SPR_BEACON*8+4
        LDA     tmp1
@nobc:
        STA     SPRTAB+SPR_BEACON*8+5
; the mark at the top of the screen over a lander flying above it
        LDA     #0
        LDX     ls_state
        CPX     #LS_WRECKED
        BEQ     @nm
        LDX     ly_hi
        BPL     @nm
        LDX     ly_lo
        CPX     #<-12
        BCS     @nm             ; only its top is off: no mark yet
        SEC
        LDA     lx_lo
        SBC     cam_x
        STA     SPRTAB+SPR_MARK*8
        LDA     lx_hi
        SBC     cam_x+1
        STA     SPRTAB+SPR_MARK*8+1
        STZ     SPRTAB+SPR_MARK*8+2
        STZ     SPRTAB+SPR_MARK*8+3
        LDA     #SP_UPMARK
        STA     SPRTAB+SPR_MARK*8+4
        LDA     #SPF_SHOWN
@nm:
        STA     SPRTAB+SPR_MARK*8+5
        JSR     meteors_write
        JSR     drones_write
        JMP     logo_write

flame_sz:
        .BYTE   0, 0, 0, 0, 0, 0, 0, 2, 2, 2, 2, 2, 2, 4, 4, 4, 4; by throttle
        .ASSERT THR_MAX = 16, error, "flame_sz has a size for each throttle step"
bob:
        .BYTE   0, 1, 2, 1

; tilt_abs - X = |tilt|, A = SPF_FLIPH if tilted left, else 0
tilt_abs:
        LDA     tilt
        BPL     @p
        EOR     #$FF
        INC     A
        TAX
        LDA     #SPF_FLIPH
        RTS
@p:
        TAX
        LDA     #0
        RTS

;----------------------------------------------------------------
; Text rows (Mixed mode).  txt_on maps text page 1 into bank A.
;----------------------------------------------------------------
txt_on:
        LDY     #PG_TEXT1
        JMP     map_a

; put_text - string strp at col X, row Y, color txt_color.  Bank A mapped.
put_text:
        JSR     txt_addr
        LDY     #0
@l:
        LDA     (strp),Y
        BEQ     @d
        STA     (vptr),Y
        LDA     txt_color
        STA     (cptr),Y
        INY
        BNE     @l
@d:
        RTS

; txt_addr - vptr / cptr for col X, row Y
txt_addr:
        CLC
        TXA
        ADC     row80_lo,Y
        STA     vptr
        STA     cptr
        LDA     row80_hi,Y
        ADC     #>WIN
        STA     vptr+1
        CLC
        ADC     #>(WIN_COLOR-WIN)
        STA     cptr+1
        RTS

; clear_row - text row Y to spaces
clear_row:
        LDX     #0
        JSR     txt_addr
        LDY     #79
@l:
        LDA     #' '
        STA     (vptr),Y
        LDA     #TC_DIGIT
        STA     (cptr),Y
        DEY
        BPL     @l
        RTS

; put_ch - character A at (vptr),Y in txt_color; Y += 1
put_ch:
        STA     (vptr),Y
        LDA     txt_color
        STA     (cptr),Y
        INY
        RTS

; put_bcd - A = BCD byte as two digits at (vptr),Y; tmp2 bit 7 set while
; still blanking leading zeros.  Advances Y by 2.
put_bcd:
        PHA
        LSR     A
        LSR     A
        LSR     A
        LSR     A
        JSR     @dig
        PLA
        AND     #$0F
@dig:
        BNE     @show
        BIT     tmp2
        BPL     @show
        LDA     #' '
        BRA     @put
@show:
        STZ     tmp2
        ORA     #'0'
@put:
        STA     (vptr),Y
        LDA     txt_color
        STA     (cptr),Y
        INY
        RTS

; put_score6 - 3-byte BCD at (strp) (low byte first), col X, row Y
put_score6:
        JSR     txt_addr
        LDA     #TC_DIGIT
        STA     txt_color
        LDA     #$80
        STA     tmp2
        LDY     #2
        LDA     (strp),Y
        LDY     #0
        JSR     put_bcd
        PHY
        LDY     #1
        LDA     (strp),Y
        PLY
        JSR     put_bcd
        PHY
        LDY     #0
        LDA     (strp),Y
        PLY
        JSR     put_bcd
        LDA     tmp2            ; all zero: a single 0
        BPL     @r
        DEY
        LDA     #'0'
        STA     (vptr),Y
@r:
        RTS

; put_dec3 - A (0-255) as 3 digits, leading spaces, at (vptr),Y in
; txt_color; Y += 3
put_dec3:
        LDX     #0              ; hundreds
@h:
        CMP     #100
        BCC     @h1
        SBC     #100
        INX
        BRA     @h
@h1:
        STA     tmp0
        LDA     #$80
        STA     tmp2
        TXA
        JSR     @dig
        LDA     tmp0
        LDX     #0              ; tens
@t:
        CMP     #10
        BCC     @t1
        SBC     #10
        INX
        BRA     @t
@t1:
        STA     tmp0
        TXA
        JSR     @dig
        LDA     tmp0
        STZ     tmp2            ; the units always show
@dig:
        BNE     @s
        BIT     tmp2
        BPL     @s
        LDA     #' '
        JMP     put_ch
@s:
        STZ     tmp2
        ORA     #'0'
        JMP     put_ch

;----------------------------------------------------------------
; The instruments
;   row 20: SCORE  HIGH  LANDERS ^^  FUEL ################  TO MESA
;   row 21: ALT 123  ACROSS > 12  VERT v 12  TILT R2  THRUST ||||||||........  TIME 300
; hud_top when hud_dirty; hud_readouts every 4th frame (text mapped).
;----------------------------------------------------------------
hud_top:
        STZ     hud_dirty
        TEXTAT  0, ROW_SCORE, s_score, TC_LABEL
        SETW16  strp, score
        LDX     #6
        LDY     #ROW_SCORE
        JSR     put_score6
        TEXTAT  15, ROW_SCORE, s_high, TC_LABEL
        SETW16  strp, hiscore
        LDX     #20
        LDY     #ROW_SCORE
        JSR     put_score6
        TEXTAT  29, ROW_SCORE, s_landers, TC_LABEL
        LDX     #37
        LDY     #ROW_SCORE
        JSR     txt_addr
        LDA     #TC_SHIP
        STA     txt_color
        LDA     lives           ; spares = lives - 1 (none while wrecked:
        BEQ     @z              ; that one is already counted off)
        LDX     ls_state
        CPX     #LS_WRECKED
        BEQ     @z
        DEC     A
@z:
        STA     tmp0
        LDY     #0
@sp:
        LDA     #' '
        CPY     tmp0
        BCS     @pc
        LDA     #'^'
@pc:
        JSR     put_ch
        CPY     #6
        BNE     @sp
; where to: the target pad's name
        TEXTAT  69, ROW_SCORE, s_to, TC_LABEL
        LDX     target
        LDA     pad_nlo,X
        STA     strp
        LDA     pad_nhi,X
        STA     strp+1
        LDA     #TC_GOOD
        STA     txt_color
        LDX     #72
        LDY     #ROW_SCORE
        JSR     put_text
; in a game, row 23: the moon and the job
        LDA     in_game
        BEQ     @r
        SETW16  strp, moon_name
        LDA     #TC_GOOD
        STA     txt_color
        LDX     #1
        LDY     #ROW_HELP
        JSR     put_text
        TEXTAT  10, ROW_HELP, s_job, TC_LABEL
        LDX     #14
        LDY     #ROW_HELP
        JSR     txt_addr
        LDA     #TC_DIGIT
        STA     txt_color
        LDY     #0
        LDA     jobs
        INC     A
        CMP     #JOBS_PER_MOON+1
        BCC     @j
        LDA     #JOBS_PER_MOON
@j:
        ORA     #'0'
        JSR     put_ch
        TEXTAT  16, ROW_HELP, s_of5, TC_LABEL
@r:
        RTS

hud_readouts:
; fuel bar: 16 marks, one per 256
        TEXTAT  46, ROW_SCORE, s_fuel, TC_LABEL
        LDX     #51
        LDY     #ROW_SCORE
        JSR     txt_addr
        LDX     #TC_GOOD
        LDA     fuel+1
        CMP     #>FUEL_LOW
        BCS     @fc
        LDX     #TC_BAD
@fc:
        STX     txt_color
        LDA     fuel+1
        LDX     fuel            ; any part of a mark shows it
        BEQ     @fm
        INC     A
@fm:
        STA     tmp1
        LDY     #0
@fb:
        LDA     #'#'
        CPY     tmp1
        BCC     @fp
        LDA     #'.'
@fp:
        JSR     put_ch
        CPY     #16
        BNE     @fb
; altitude
        LDX     #0
        LDY     #ROW_INFO
        JSR     txt_addr
        LDA     #TC_LABEL
        STA     txt_color
        LDY     #0
        LDX     #0
@la:
        LDA     s_alt,X
        JSR     put_ch
        INX
        CPX     #4
        BNE     @la
        LDA     #TC_DIGIT
        STA     txt_color
        JSR     altitude
        JSR     put_dec3
; across: arrow and speed (green if a landing would hold)
        TEXTAT  10, ROW_INFO, s_across, TC_LABEL
        LDX     #17
        LDY     #ROW_INFO
        JSR     txt_addr
        LDA     vx_i            ; |vx| (8.8)
        STA     t16+1
        LDA     vx_f
        STA     t16
        LDA     #'>'
        STA     tmp3
        BIT     t16+1
        BPL     @xp
        LDA     #'<'
        STA     tmp3
        SEC
        LDA     #0
        SBC     t16
        STA     t16
        LDA     #0
        SBC     t16+1
        STA     t16+1
@xp:
        LDA     t16
        ORA     t16+1
        BNE     @xa
        LDA     #' '
        STA     tmp3
@xa:
        LDX     #TC_GOOD
        LDA     t16+1
        BNE     @xbad
        LDA     t16
        CMP     #<SAFE_ACROSS+1
        BCC     @xc
@xbad:
        LDX     #TC_BAD
@xc:
        STX     txt_color
        LDY     #0
        LDA     tmp3
        JSR     put_ch
        JSR     speed16
        JSR     put_dec3
; down / up
        TEXTAT  23, ROW_INFO, s_down, TC_LABEL
        LDX     #28
        LDY     #ROW_INFO
        JSR     txt_addr
        LDA     vy_i
        STA     t16+1
        LDA     vy_f
        STA     t16
        LDA     #'v'
        STA     tmp3
        LDX     #TC_GOOD
        BIT     t16+1
        BPL     @yp
        LDA     #'^'            ; climbing: always fine
        STA     tmp3
        SEC
        LDA     #0
        SBC     t16
        STA     t16
        LDA     #0
        SBC     t16+1
        STA     t16+1
        BRA     @yc
@yp:
        LDA     t16+1
        BNE     @ybad
        LDA     t16
        CMP     #<SAFE_DOWN+1
        BCC     @yc
@ybad:
        LDX     #TC_BAD
@yc:
        STX     txt_color
        LDA     t16
        ORA     t16+1
        BNE     @ya
        LDA     #' '
        STA     tmp3
@ya:
        LDY     #0
        LDA     tmp3
        JSR     put_ch
        JSR     speed16
        JSR     put_dec3
; tilt: L4 .. 0 .. R4 (green upright)
        TEXTAT  35, ROW_INFO, s_tilt, TC_LABEL
        LDX     #40
        LDY     #ROW_INFO
        JSR     txt_addr
        JSR     tilt_abs
        STX     tmp0
        LDX     #TC_GOOD
        LDA     tmp0
        BEQ     @tc
        LDX     #TC_DIGIT
@tc:
        STX     txt_color
        LDY     #0
        LDA     #' '
        LDX     tilt
        BEQ     @tl
        LDA     #'R'
        BIT     tilt
        BPL     @tl
        LDA     #'L'
@tl:
        JSR     put_ch
        LDA     tmp0
        ORA     #'0'
        JSR     put_ch
; throttle
        TEXTAT  45, ROW_INFO, s_thrust, TC_LABEL
        LDX     #52
        LDY     #ROW_INFO
        JSR     txt_addr
        LDA     #TC_LABEL
        STA     txt_color
        LDY     #0
@th:
        LDA     #'|'
        CPY     thr
        BCC     @tp
        LDA     #'.'
@tp:
        JSR     put_ch
        CPY     #THR_MAX
        BNE     @th
; in a game, the wind: an arrow the way it blows and its strength
        LDA     in_game
        BEQ     @nw
        TEXTAT  24, ROW_HELP, s_wind, TC_LABEL
        LDX     #29
        LDY     #ROW_HELP
        JSR     txt_addr
        LDA     #TC_DIGIT
        STA     txt_color
        LDY     #0
        LDA     wind
        BEQ     @w0
        BMI     @wl
        LDA     #'>'
        JSR     put_ch
        LDA     wind
        BRA     @wd
@wl:
        LDA     #'<'
        JSR     put_ch
        LDA     wind
        EOR     #$FF
        INC     A
        BRA     @wd
@w0:
        LDA     #' '
        JSR     put_ch
        LDA     #0
@wd:
        ORA     #'0'
        JSR     put_ch
@nw:
; the time bonus still to be had
        TEXTAT  70, ROW_INFO, s_time, TC_LABEL
        LDX     #75
        LDY     #ROW_INFO
        JSR     txt_addr
        LDA     #TC_DIGIT
        STA     txt_color
        LDA     #$80
        STA     tmp2
        LDY     #0
        LDA     bonus+1
        JSR     put_bcd
        LDA     bonus
        JSR     put_bcd
        LDA     tmp2            ; all zero: a single 0
        BPL     @tr
        DEY
        LDA     #'0'
        STA     (vptr),Y
@tr:
        RTS

; speed16 - A = t16 (8.8 steps a frame) / 16, at most 255
speed16:
        LDA     t16+1
        CMP     #16
        BCS     @max
        LDA     t16+1
        STA     tmp0
        LDA     t16
        LSR     tmp0
        ROR     A
        LSR     tmp0
        ROR     A
        LSR     tmp0
        ROR     A
        LSR     tmp0
        ROR     A
        RTS
@max:
        LDA     #255
        RTS

; altitude - A = steps from the feet down to the ground under the
; lander's middle (0-255)
altitude:
        LDA     ls_state
        BNE     @fly
        LDA     #0
        RTS
@fly:
        CLC                     ; ptr = ground + lx + 8
        LDA     lx_lo
        ADC     #<(ground+8)
        STA     ptr
        LDA     lx_hi
        ADC     #>(ground+8)
        STA     ptr+1
        LDA     (ptr)
        STA     t16             ; t16 = ground y - (ly + LEG_Y + 1)
        STZ     t16+1
        CLC
        LDA     ly_lo
        ADC     #LEG_Y+1
        STA     u16
        LDA     ly_hi
        ADC     #0
        STA     u16+1
        SEC
        LDA     t16
        SBC     u16
        STA     t16
        LDA     t16+1
        SBC     u16+1
        BMI     @z
        BNE     @max
        LDA     t16
        RTS
@z:
        LDA     #0
        RTS
@max:
        LDA     #255
        RTS

; message - string A/Y at column X of the message row (cleared first),
; for msg_t frames (0: stays).  Maps and unmaps the text page itself.
message:
        STA     strp
        STY     strp+1
        STX     tmp1
        JSR     txt_on
        LDY     #ROW_MSG
        JSR     clear_row
        LDA     msg_color
        STA     txt_color
        LDX     tmp1
        LDY     #ROW_MSG
        JSR     put_text
        LDA     #TC_MSG         ; (the next one is yellow unless set)
        STA     msg_color
        JMP     vid_off

clear_message:
        JSR     txt_on
        LDY     #ROW_MSG
        JSR     clear_row
        JMP     vid_off

; clear_text - all four text rows blank
clear_text:
        JSR     txt_on
        LDY     #ROW_SCORE
@r:
        PHY
        JSR     clear_row
        PLY
        INY
        CPY     #24
        BNE     @r
        JMP     vid_off

;----------------------------------------------------------------
; mode_text - plain 80-column text, all 24 rows clear (the score pages);
; mode_game - back to Multicolor + Mixed with sprites (the caller
; redraws the moon: the text page is the tile map)
;----------------------------------------------------------------
mode_text:
        STZ     hud_on
        JSR     regs
        SETREG  R_SPRON, OFF
        SETREG  R_MULTI, OFF
        SETREG  R_MIXED, OFF
        SETREG  R_TEXT, ON
        JSR     txt_on
        LDY     #0
@c:
        PHY
        JSR     clear_row
        PLY
        INY
        CPY     #24
        BNE     @c
        JMP     vid_off

mode_game:
        JSR     regs
        SETREG  R_TEXT, OFF
        SETREG  R_MIXED, ON
        SETREG  R_MULTI, ON
        SETREG  R_SPRON, ON
        JMP     vid_off

;----------------------------------------------------------------
; restore_all - leave the card the way DOS/65 expects it
;----------------------------------------------------------------
restore_all:
        JSR     psg_silence
        JSR     regs
        SETREG  R_SPRON, OFF
        SETREG  R_HOLD, OFF
        SETREG  R_PALSEL, OFF
        SETREG  R_MULTI, OFF
        SETREG  R_MIXED, OFF
        SETREG  R_LORES, OFF
        SETREG  R_HIRES, OFF
        LDA     #0
        STA     WIN+R_SCXL
        STA     WIN+R_SCXH
        STA     WIN+R_SCY
        STA     WIN+R_MASK
        SETREG  R_80COL, ON
        SETREG  R_PAGE, ON
        SETREG  R_TEXT, ON
        SETREG  R_DEVCMD, $01   ; reload the saved font and scanline setting
        JSR     vid_off
        LDX     #30
@w:
        PHX
        JSR     pace_wait
        PLX
        DEX
        BNE     @w
        LDA     #1
        STA     SHOWCRSR
        LDA     #FC_SETMODE
        STA     farfunct
        LDA     #1
        JMP     DO_FARCALL

row80_lo:
        .REPEAT 24, I
            .BYTE   <(I*80)
            .ENDREP
row80_hi:
            .REPEAT 24, I
                .BYTE   >(I*80)
                .ENDREP

s_score:
                .BYTE   "SCORE",0
s_high:
                .BYTE   "HIGH",0
s_landers:
                .BYTE   "LANDERS",0
s_fuel:
                .BYTE   "FUEL",0
s_alt:
                .BYTE   "ALT "
s_across:
                .BYTE   "ACROSS",0
s_down:
                .BYTE   "VERT",0
s_tilt:
                .BYTE   "TILT",0
s_thrust:
                .BYTE   "THRUST",0
s_to:
                .BYTE   "TO",0
s_job:
                .BYTE   "JOB",0
s_of5:
                .BYTE   "OF 5",0
s_wind:
                .BYTE   "WIND",0
s_time:
                .BYTE   "TIME",0

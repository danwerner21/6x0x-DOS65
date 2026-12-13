;______________________________________________________________________________
;  video.asm - card set-up, the valley, sprites, towns, the instruments
;
;  The card is reached through task 1: bank A ($A000) and bank B ($B000)
;  are mapped onto video pages and task 1 is made active.  vid_off puts
;  bank B back on text page 1 (the firmware console writes through it)
;  and returns to task 0.  Program code and data stay below $A000, so
;  they are visible in both tasks.  (From Vanguard.)
;
;  The tile area (rows 0-19) is the battery's view: blank sky tiles in a
;  colour that deepens upward, a few star tiles, and the valley (ridge,
;  floor, the gun's mound, four towns) cut into tiles by tools/pack.py.
;  A town's tiles are swapped for its damaged or ruined ones when it is
;  hit.  Everything that moves is a sprite.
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
; vid_init - palette, the character set (the instruments' font and the
; valley's tiles), sprite patterns, then Multicolor 80 + Mixed with
; sprites on (screen_init draws the screen)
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
        LDX     #0              ; sprite table: all hidden
@st:
        STZ     SPRTAB,X
        INX
        BNE     @st
        SETREG  R_SPRBASE, $40
; the character set: runs of first, count, glyphs
        SETW16  strp, cg_runs
@fr:
        LDY     #1
        LDA     (strp),Y
        BEQ     @fd
        STZ     cnt+1           ; bytes = count x 8
        ASL     A
        ROL     cnt+1
        ASL     A
        ROL     cnt+1
        ASL     A
        ROL     cnt+1
        STA     cnt
        LDA     (strp)
        STA     WIN+R_CGADDR
        CLC
        LDA     strp
        ADC     #2
        STA     strp
        BCC     @fb
        INC     strp+1
@fb:
        LDA     (strp)
        STA     WIN+R_CGDATA
        INC     strp
        BNE     @f1
        INC     strp+1
@f1:
        LDA     cnt
        BNE     @f2
        DEC     cnt+1
@f2:
        DEC     cnt
        LDA     cnt
        ORA     cnt+1
        BNE     @fb
        BRA     @fr
@fd:
; patterns -> VRAM $4000 (one 4K page holds 32)
        SETW16  strp, pattern_data
        LDY     #PG_PAT
        JSR     map_a
        SETW16  ptr, WIN
        SETW16  cnt, NPATTERNS*128
        JSR     memcpy
; modes
        JSR     regs
        SETREG  R_TEXT, OFF
        SETREG  R_LORES, OFF
        SETREG  R_HIRES, OFF
        LDA     #0
        STA     WIN+R_SCXL
        STA     WIN+R_SCXH
        STA     WIN+R_SCY
        STA     WIN+R_MASK      ; nothing scrolls: every column shows
        SETREG  R_80COL, ON
        SETREG  R_MIXED, ON
        SETREG  R_PAGE, ON
        SETREG  R_PALSEL, ON
        SETREG  R_MULTI, ON
        SETREG  R_SPRON, ON
        JMP     vid_off
        .ASSERT NPATTERNS <= 32, error, "the patterns fill one 4K page"

;----------------------------------------------------------------
; screen_init - the sky (blank tiles, deepening upward), the stars, the
; valley with every town as it stands (town_hp), every sprite hidden
;----------------------------------------------------------------
screen_init:
        JSR     cells_on
        SETW16  ptr, WIN        ; the sky: rows 0 .. SCENE_ROW0-1
        SETW16  vptr, WIN_COLOR
        SETW16  cptr, WINB
        LDX     #0              ; X = tile row
@sr:
        LDY     #79
@sc:
        LDA     #G_BLANK
        STA     (ptr),Y
        LDA     #0
        STA     (vptr),Y
        LDA     sky_c2,X
        STA     (cptr),Y
        DEY
        BPL     @sc
        JSR     @next
        INX
        CPX     #SCENE_ROW0
        BNE     @sr
; the valley: three copies (glyphs, first and second colours)
        SETW16  strp, sc_gl
        SETW16  ptr, WIN+SCENE_ROW0*80
        SETW16  cnt, SCENE_CELLS
        JSR     memcpy
        SETW16  strp, sc_c1
        SETW16  ptr, WIN_COLOR+SCENE_ROW0*80
        SETW16  cnt, SCENE_CELLS
        JSR     memcpy
        SETW16  strp, sc_c2
        SETW16  ptr, WINB+SCENE_ROW0*80
        SETW16  cnt, SCENE_CELLS
        JSR     memcpy
        .ASSERT SCENE_ROW0*80 + SCENE_CELLS = TILE_CELLS, error, "the valley runs to the last tile row"
; the stars
        LDX     #NSTARS-1
@s:
        LDA     st_lo,X
        STA     ptr
        STA     vptr
        STA     cptr
        LDA     st_hi,X
        ORA     #>WIN
        STA     ptr+1
        LDA     st_hi,X
        ORA     #>WIN_COLOR
        STA     vptr+1
        LDA     st_hi,X
        ORA     #>WINB
        STA     cptr+1
        LDA     st_gl,X
        STA     (ptr)
        LDA     st_c1,X
        STA     (vptr)
        LDA     st_c2,X
        STA     (cptr)
        DEX
        BPL     @s
        JSR     vid_off
; the towns as they stand
        LDX     #NTOWNS-1
@t:
        PHX
        JSR     town_draw
        PLX
        DEX
        BPL     @t
        LDX     #NSPR-1
@sp:
        STZ     s_fl,X
        DEX
        BPL     @sp
        LDX     #NTOWNS-1       ; (all drawn)
@td:
        STZ     town_dirty,X
        DEX
        BPL     @td
        LDA     #$FF            ; the palette effects: written once now
        STA     pal_dirty
        RTS
; the next row's pointers
@next:
        CLC
        LDA     ptr
        ADC     #80
        STA     ptr
        STA     vptr
        STA     cptr
        BCC     @n1
        INC     ptr+1
        INC     vptr+1
        INC     cptr+1
@n1:
        RTS
        .ASSERT TILE_CELLS < $800, error, "cell offsets are ORed into the window"

;----------------------------------------------------------------
; town_draw - town X's tiles for its state (town_hp: TOWN_HP intact, 0
; ruined, between damaged).  Maps the card itself.
;----------------------------------------------------------------
town_draw:
        LDY     #1              ; the state
        LDA     town_hp,X
        BEQ     @ru
        CMP     #TOWN_HP
        BCC     @st
        LDY     #0
        BRA     @st
@ru:
        LDY     #2
@st:
        STY     tmp0
        STX     tmp1            ; the block: town x 3 + state
        TXA
        ASL     A
        ADC     tmp1
        ADC     tmp0
        STA     ma
        LDA     #TOWN_CELLS
        STA     mb
        JSR     umul8           ; mr = its offset
        LDA     town_col,X
        STA     td_col
        LDA     #TOWN_ROW0
        STA     td_row
        CLC                     ; the block's three parts
        LDA     #<tw_gl
        ADC     mr
        STA     strp
        LDA     #>tw_gl
        ADC     mr+1
        STA     strp+1
        CLC
        LDA     #<tw_c1
        ADC     mr
        STA     ptr
        LDA     #>tw_c1
        ADC     mr+1
        STA     ptr+1
        CLC
        LDA     #<tw_c2
        ADC     mr
        STA     u16
        LDA     #>tw_c2
        ADC     mr+1
        STA     u16+1
        JSR     cells_on
@row:
        LDX     td_col
        LDY     td_row
        JSR     txt_addr
        LDA     vptr
        STA     c2ptr
        LDA     vptr+1
        CLC
        ADC     #>(WINB-WIN)
        STA     c2ptr+1
        LDY     #TOWN_TCOLS-1
@c:
        LDA     (strp),Y
        STA     (vptr),Y
        LDA     (ptr),Y
        STA     (cptr),Y
        LDA     (u16),Y
        STA     (c2ptr),Y
        DEY
        BPL     @c
        LDX     #strp           ; on a row in each part
        JSR     @adv
        LDX     #ptr
        JSR     @adv
        LDX     #u16
        JSR     @adv
        INC     td_row
        LDA     td_row
        CMP     #TOWN_ROW0+TOWN_TROWS
        BNE     @row
        JMP     vid_off
@adv:
        CLC
        LDA     0,X
        ADC     #TOWN_TCOLS
        STA     0,X
        BCC     @a1
        INC     1,X
@a1:
        RTS

;----------------------------------------------------------------
; video_frame - once a frame: sprites (together, at the next frame), the
; palette's glow (a town hit lights the horizon), the instruments
;----------------------------------------------------------------
video_frame:
        JSR     regs
        SETREG  R_HOLD, ON
        LDX     #0
        LDY     #0
@s:
        LDA     s_xl,X
        STA     SPRTAB,Y
        LDA     s_xh,X
        STA     SPRTAB+1,Y
        LDA     s_yl,X
        STA     SPRTAB+2,Y
        LDA     s_yh,X
        STA     SPRTAB+3,Y
        LDA     s_pat,X
        STA     SPRTAB+4,Y
        LDA     s_fl,X
        STA     SPRTAB+5,Y
        TYA
        CLC
        ADC     #8
        TAY
        INX
        CPX     #NSPR
        BNE     @s
        JSR     logo_write      ; (the title's logo, or hidden)
        SETREG  R_HOLD, OFF
        JSR     pal_fx
        LDA     hud_on
        BEQ     @off
        LDA     frame_ctr       ; the readouts: every 4th frame
        AND     #3
        BNE     @off
        JSR     txt_on
        JSR     hud_readouts
@off:
        JMP     vid_off

; pal_fx - the sky's three colours (palette 0-2) for the night so far
; (dawn_d, dawn_pal), and while glow_t counts down the horizon (2) lit red-orange:
; a town burning (registers mapped)
pal_fx:
        LDA     glow_t
        ORA     pal_dirty
        BEQ     @r
        STZ     pal_dirty
        LDA     dawn_d          ; the row: dawn_d x 9
        ASL     A
        ASL     A
        ASL     A
        ADC     dawn_d
        TAX
        LDY     #0
@c:
        LDA     dawn_pal,X
        STA     PALTAB,Y
        INX
        INY
        CPY     #9
        BNE     @c
        LDA     glow_t
        CMP     #12
        BCC     @g
        LDA     #12
@g:
        ASL     A               ; green + 4 g
        ASL     A
        STA     tmp1
        ASL     A               ; red + 16 g
        ASL     A
        CLC
        ADC     PALTAB+2*3
        BCC     @rr
        LDA     #$FF
@rr:
        STA     PALTAB+2*3
        LDA     tmp1
        CLC
        ADC     PALTAB+2*3+1
        BCC     @gg
        LDA     #$FF
@gg:
        STA     PALTAB+2*3+1
        LDA     glow_t
        BEQ     @r
        DEC     glow_t
        BNE     @r
        INC     pal_dirty       ; once more, to put it back
@r:
        RTS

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
; The instruments, in the game's own font (art/hud.txt): labels on grey
; plates, gauges that fill a pixel at a time, icons for counts.
;   row 20: [SCORE] 001200  [ELEV] R45o  [FUSE] (=====)  [WAVE] 3
;   row 21: [TOWNS] iiii  [RAIDERS] 12  [AMMO] iiiiiiiiiiii  RELOADING
;   row 22: messages
;   row 23: [HIGH] 005000   the keys
; hud_static once; hud_readouts every 4th frame (text mapped).
;----------------------------------------------------------------
TC_PLATE        = $C0           ; black on grey
TC_PLATE_END    = $0C           ; the plate's rounded ends
TC_OFF          = $0D           ; a ruined town (gunmetal)
GAUGE_W         = 14            ; cells inside a gauge's ends
GAUGE_PX        = GAUGE_W*7

; PLATE col, row, str - a label on a plate
        .MACRO  PLATE col, row, str
        LDX     #col
        LDY     #row
        LDA     #<str
        STA     strp
        LDA     #>str
        STA     strp+1
        JSR     plate
        .ENDMACRO

; hud_static - the plates and the keys (once, text mapped by itself)
hud_static:
        JSR     txt_on
        PLATE   0, ROW_SCORE, l_score
        PLATE   16, ROW_SCORE, l_elev
        PLATE   31, ROW_SCORE, l_fuse
        PLATE   56, ROW_SCORE, l_wave
        PLATE   0, ROW_INFO, l_towns
        PLATE   14, ROW_INFO, l_raids
        PLATE   28, ROW_INFO, l_ammo
        PLATE   0, ROW_HELP, l_high
        TEXTAT  15, ROW_HELP, s_keys, TC_HELP
        JSR     hud_readouts
        JMP     vid_off

; hud_readouts - every figure (text mapped)
hud_readouts:
        SETW16  strp, score
        LDX     #8
        LDY     #ROW_SCORE
        JSR     put_score6
        SETW16  strp, hiscore
        LDX     #7
        LDY     #ROW_HELP
        JSR     put_score6
; the elevation: 90 - |angle| x 45 / 32 degrees, and which way
        LDX     #23
        LDY     #ROW_SCORE
        JSR     txt_addr
        LDA     #TC_DIGIT
        STA     txt_color
        LDA     #' '
        LDX     g_ang
        BEQ     @dir
        LDA     #'R'
        BIT     g_ang
        BPL     @dir
        LDA     #'L'
@dir:
        LDY     #0
        JSR     put_ch
        LDA     g_ang
        JSR     abs8
        STA     ma
        LDA     #45
        STA     mb
        JSR     umul8
        LDA     mr+1            ; / 32
        STA     tmp0
        LDA     mr
        LSR     tmp0
        ROR     A
        LSR     tmp0
        ROR     A
        LSR     tmp0
        ROR     A
        LSR     tmp0
        ROR     A
        LSR     tmp0
        ROR     A
        STA     tmp0
        SEC
        LDA     #90
        SBC     tmp0
        JSR     put_dec3
        LDA     #HG_DEG
        JSR     put_ch
; the fuse: a gauge from FUSE_MIN, in cyan
        SEC
        LDA     g_fuse
        SBC     #FUSE_MIN-1
        STA     g_val
        LDA     #FUSE_MAX-FUSE_MIN+1
        STA     g_max
        LDA     #TC_SHIP
        STA     g_col
        LDX     #38
        LDY     #ROW_SCORE
        JSR     gauge
        STZ     g_col
        LDX     #63
        LDY     #ROW_SCORE
        JSR     txt_addr
        LDA     #TC_DIGIT
        STA     txt_color
        LDY     #0
        LDA     wave
        JSR     put_dec3
; the towns: an icon each, green standing, yellow damaged, dark ruined
        LDX     #8
        LDY     #ROW_INFO
        JSR     txt_addr
        LDX     #0
        LDY     #0
@tw:
        LDA     #TC_GOOD
        PHA
        LDA     town_hp,X
        CMP     #TOWN_HP
        BCS     @tc
        PLA
        LDA     #TC_MSG
        PHA
        LDA     town_hp,X
        BNE     @tc
        PLA
        LDA     #TC_OFF
        PHA
@tc:
        PLA
        STA     txt_color
        LDA     #HG_TOWN
        JSR     put_ch
        INX
        CPX     #NTOWNS
        BNE     @tw
; the raiders of this wave still to come or in the sky
        LDX     #24
        LDY     #ROW_INFO
        JSR     txt_addr
        LDA     #TC_DIGIT
        STA     txt_color
        CLC
        LDA     w_bomb
        ADC     w_drone
        ADC     w_head
        ADC     n_bombers
        ADC     n_drones
        ADC     n_heads
        LDY     #0
        JSR     put_dec3
; the magazine: a shell for each round (yellow while reloading)
        LDX     #35
        LDY     #ROW_INFO
        JSR     txt_addr
        LDA     ammo
        STA     ic_n
        LDA     #MAG_SIZE
        STA     ic_cells
        LDA     #HG_SHELL
        STA     ic_gl
        LDA     #TC_OFF
        STA     ic_off
        LDX     #TC_DIGIT
        LDA     reloading
        BEQ     @ic
        LDX     #TC_MSG
@ic:
        STX     ic_on
        JSR     icons
; the gun's state
        LDA     #TC_MSG
        STA     txt_color
        SETW16  strp, s_loading
        LDA     reloading
        BNE     @gs
        SETW16  strp, s_blank
@gs:
        LDA     gun_hurt
        BEQ     @gp
        LDA     #TC_BAD
        STA     txt_color
        SETW16  strp, s_out
@gp:
        LDX     #50
        LDY     #ROW_INFO
        JMP     put_text

; plate - string strp on a plate at col X, row Y (text mapped)
plate:
        JSR     txt_addr
        LDA     #TC_PLATE_END
        STA     txt_color
        LDY     #0
        LDA     #HG_PL_L
        JSR     put_ch
        LDA     #TC_PLATE
        STA     txt_color
@l:
        DEY                     ; (strp),Y-1: the string from 0
        LDA     (strp),Y
        INY
        CMP     #0
        BEQ     @e
        JSR     put_ch
        BRA     @l
@e:
        LDA     #TC_PLATE_END
        STA     txt_color
        LDA     #HG_PL_R
        JMP     put_ch


; gauge - g_val of g_max (g_val <= g_max) as a gauge at col X, row Y:
; green, yellow under half, red under a quarter (or g_col if not 0)
gauge:
        JSR     txt_addr
        LDA     g_val
        STA     ma
        LDA     #GAUGE_PX
        STA     mb
        JSR     umul8
        LDA     g_max
        STA     mb
        JSR     udiv8
        LDA     mr
        BNE     @nz
        LDA     g_val           ; any at all shows a pixel
        BEQ     @nz
        INC     mr
@nz:
        LDA     mr
        STA     g_px
        LDX     #TC_GOOD
        CMP     #GAUGE_PX/2
        BCS     @c
        LDX     #TC_MSG
        CMP     #GAUGE_PX/4
        BCS     @c
        LDX     #TC_BAD
@c:
        LDA     g_col           ; (a fixed color if one is set)
        BEQ     @c1
        TAX
@c1:
        STX     txt_color
        LDY     #0
        LDA     #HG_GL
        JSR     put_ch
@cell:
        LDA     g_px
        CMP     #7
        BCC     @p
        LDA     #7
@p:
        STA     tmp0
        CLC
        ADC     #HG_GAUGE0
        JSR     put_ch
        SEC
        LDA     g_px
        SBC     tmp0
        STA     g_px
        CPY     #GAUGE_W+1
        BNE     @cell
        LDA     #HG_GR
        JMP     put_ch
        .ASSERT HG_GAUGE7 = HG_GAUGE0+7, error, "gauge glyphs in a row"

; icons - at (vptr): ic_cells of glyph ic_gl, the first ic_n in color
; ic_on, the rest in ic_off
icons:
        LDY     #0
@l:
        LDA     ic_on
        CPY     ic_n
        BCC     @c
        LDA     ic_off
@c:
        STA     txt_color
        LDA     ic_gl
        JSR     put_ch
        CPY     ic_cells
        BNE     @l
        RTS

;----------------------------------------------------------------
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

; mode_text - the card as plain 80 x 24 text (in the game's font), all
; rows blank, no sprites: the high score pages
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

; mode_game - back to Multicolor 80 + Mixed with sprites (screen_init
; redraws the valley)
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

; the instruments' labels and the keys
l_score:
                .BYTE   "SCORE",0
l_elev:
                .BYTE   "ELEV",0
l_fuse:
                .BYTE   "FUSE",0
l_wave:
                .BYTE   "WAVE",0
l_towns:
                .BYTE   "TOWNS",0
l_raids:
                .BYTE   "RAIDERS",0
l_ammo:
                .BYTE   "AMMO",0
s_loading:
                .BYTE   "RELOADING  ",0
s_out:
                .BYTE   "GUN HIT    ",0
s_blank:
                .BYTE   "           ",0
l_high:
                .BYTE   "HIGH",0
s_keys:
                .BYTE   "ARROWS AIM  SPACE FIRE  R RELOAD  P PAUSE  ESC QUIT              ",0

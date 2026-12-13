;______________________________________________________________________________
;  video.asm - card set-up, starfield, sprite table, palette effects, text
;
;  The card is reached through task 1: bank A ($A000) and bank B ($B000)
;  are mapped onto video pages and task 1 is made active.  vid_off puts
;  bank B back on text page 1 (the firmware console writes through it)
;  and returns to task 0.  Program code and data stay below $A000, so they
;  are visible in both tasks.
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

; memfill - fill cnt bytes from ptr with A
memfill:
        LDY     #0
        LDX     cnt+1
        BEQ     @tail
@page:
        STA     (ptr),Y
        INY
        BNE     @page
        INC     ptr+1
        DEX
        BNE     @page
@tail:
        LDX     cnt
        BEQ     @done
@t:
        STA     (ptr),Y
        INY
        DEX
        BNE     @t
@done:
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
; vid_init - palette, glyphs, sprite patterns, starfield, then
; Multicolor 80 + Mixed with sprites on.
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
; glyphs GLYPH_FIRST.. (the text font below $80 is left alone)
        LDA     #GLYPH_FIRST
        STA     WIN+R_CGADDR
        SETW16  strp, glyph_data
        SETW16  cnt, NGLYPHS*8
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
; sprite table: all hidden
        LDX     #0
@st:
        STZ     SPRTAB,X
        INX
        BNE     @st
        SETREG  R_SPRBASE, $40
; patterns -> VRAM $4000 (one 4K page holds 32)
        LDY     #PG_PAT
        JSR     map_a
        SETW16  strp, pattern_data
        SETW16  ptr, WIN
        SETW16  cnt, NPATTERNS*128
        JSR     memcpy
        JSR     draw_stars
; modes
        JSR     regs
        SETREG  R_TEXT, OFF
        SETREG  R_LORES, OFF
        SETREG  R_HIRES, OFF
        LDA     #0
        STA     WIN+R_SCXL
        STA     WIN+R_SCXH
        STA     WIN+R_SCY
        STA     WIN+R_MASK
        SETREG  R_80COL, ON
        SETREG  R_MIXED, ON
        SETREG  R_PAGE, ON
        SETREG  R_PALSEL, ON
        SETREG  R_MULTI, ON
        SETREG  R_SPRON, ON
        JMP     vid_off

;----------------------------------------------------------------
; draw_stars - empty space with the stars from data.inc; text rows blank.
; draw_field - the same but leaves the text rows alone.
;----------------------------------------------------------------
draw_stars:
        JSR     cells_on
        SETW16  ptr, WIN+TILE_CELLS
        SETW16  cnt, 4*80
        LDA     #' '
        JSR     memfill
        SETW16  ptr, WIN_COLOR+TILE_CELLS
        SETW16  cnt, 4*80
        LDA     #TC_DIGIT
        JSR     memfill
        BRA     df_tiles
draw_field:
        JSR     cells_on
df_tiles:
        SETW16  ptr, WIN
        SETW16  cnt, TILE_CELLS
        LDA     #G_BLANK
        JSR     memfill
        SETW16  ptr, WIN_COLOR
        SETW16  cnt, TILE_CELLS
        LDA     #$00
        JSR     memfill
        SETW16  ptr, WINB
        SETW16  cnt, TILE_CELLS
        LDA     #$00
        JSR     memfill
        LDX     #0
@s:
        LDA     star_lo,X
        STA     vptr
        STA     cptr
        STA     c2ptr
        LDA     star_hi,X
        CLC
        ADC     #>WIN
        STA     vptr+1
        ADC     #>(WIN_COLOR-WIN)
        STA     cptr+1
        LDA     star_hi,X
        CLC
        ADC     #>WINB
        STA     c2ptr+1
        LDA     star_gl,X
        STA     (vptr)
        LDA     star_c1,X
        STA     (cptr)
        LDA     star_c2,X
        STA     (c2ptr)
        INX
        CPX     #NSTARS
        BNE     @s
        JMP     vid_off

;----------------------------------------------------------------
; video_frame - once a frame: sprite table, scroll, palette, HUD
;----------------------------------------------------------------
video_frame:
        JSR     regs
        SETREG  R_HOLD, ON
        JSR     sprites_write
        SETREG  R_HOLD, OFF
        LDA     scroll_y
        STA     WIN+R_SCY
        JSR     pal_twinkle
        JSR     pal_flash
        LDA     hud_dirty
        BEQ     @off
        JSR     txt_on
        JSR     hud_draw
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
        LDY     #0              ; palette byte (entry 1 = PALTAB+3)
        STA     tmp0            ; ramp step for this entry
@e:
        LDA     tmp0
        ASL     A
        ADC     tmp0            ; x3
        TAX
        LDA     tw_data,X
        STA     PALTAB+3,Y
        LDA     tw_data+1,X
        STA     PALTAB+4,Y
        LDA     tw_data+2,X
        STA     PALTAB+5,Y
        LDA     tmp0            ; next entry: 2 steps further on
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

; pal_flash - flash_t > 0: the background (entry 0) lights up, dimming
; as flash_t runs down; back to black at 0 (registers mapped)
pal_flash:
        LDA     flash_t
        BEQ     @r
        DEC     flash_t
        BEQ     @black
        ASL     A
        ASL     A
        ASL     A
        ASL     A               ; flash_t * 16 (flash_t <= 8)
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
; sprites_write - the whole sprite table (registers mapped)
;----------------------------------------------------------------
sprites_write:
; objects: bugs, stingers, shards
        LDX     #NOBJ-1
@o:
        LDA     obj_spr,X
        ASL     A
        ASL     A
        ASL     A
        TAY
        LDA     oflags,X
        STA     SPRTAB+5,Y
        BEQ     @on
        LDA     ox_lo,X
        STA     SPRTAB,Y
        LDA     ox_hi,X
        STA     SPRTAB+1,Y
        LDA     oy_lo,X
        STA     SPRTAB+2,Y
        LDA     oy_hi,X
        STA     SPRTAB+3,Y
        LDA     opat,X
        STA     SPRTAB+4,Y
@on:
        DEX
        BPL     @o
; bursts
        LDX     #1
@b:
        TXA
        CLC
        ADC     #SPR_BURST
        ASL     A
        ASL     A
        ASL     A
        TAY
        LDA     exp_t,X
        BNE     @bon
        LDA     #0
        STA     SPRTAB+5,Y
        BRA     @bn
@bon:
        LDA     exp_xlo,X
        STA     SPRTAB,Y
        LDA     exp_xhi,X
        STA     SPRTAB+1,Y
        LDA     exp_ylo,X
        STA     SPRTAB+2,Y
        LDA     exp_yhi,X
        STA     SPRTAB+3,Y
        LDA     exp_pat,X
        STA     SPRTAB+4,Y
        LDA     exp_flags,X
        STA     SPRTAB+5,Y
@bn:
        DEX
        BPL     @b
; ship
        LDA     ship_vis
        BEQ     @noship
        LDA     ship_x
        STA     SPRTAB+SPR_SHIP*8
        LDA     ship_x+1
        STA     SPRTAB+SPR_SHIP*8+1
        LDA     #SHIP_Y
        STA     SPRTAB+SPR_SHIP*8+2
        STZ     SPRTAB+SPR_SHIP*8+3
        LDA     frame_ctr
        LSR     A
        LSR     A
        AND     #1
        CLC
        ADC     #SP_SHIP1
        STA     SPRTAB+SPR_SHIP*8+4
        LDA     #SPF_SHOWN
@noship:
        STA     SPRTAB+SPR_SHIP*8+5
; shield: a double-size dome centred on the ship; flickers as it runs out
        LDA     shield_t
        BEQ     @nosh
        CMP     #30
        BCS     @shon
        LDA     frame_ctr
        AND     #4
        BEQ     @nosh
@shon:
        SEC
        LDA     ship_x
        SBC     #8
        STA     SPRTAB+SPR_SHIELD*8
        LDA     ship_x+1
        SBC     #0
        STA     SPRTAB+SPR_SHIELD*8+1
        LDA     #SHIP_Y-12
        STA     SPRTAB+SPR_SHIELD*8+2
        STZ     SPRTAB+SPR_SHIELD*8+3
        LDA     #SP_SHIELD
        STA     SPRTAB+SPR_SHIELD*8+4
        LDA     #SPF_SHOWN|SPF_DOUBLE
        BRA     @shf
@nosh:
        LDA     #0
@shf:
        STA     SPRTAB+SPR_SHIELD*8+5
; shot
        LDA     shot_on
        BEQ     @noshot
        LDA     shot_x
        STA     SPRTAB+SPR_SHOT*8
        LDA     shot_x+1
        STA     SPRTAB+SPR_SHOT*8+1
        LDA     shot_y
        STA     SPRTAB+SPR_SHOT*8+2
        STZ     SPRTAB+SPR_SHOT*8+3
        LDA     #SP_SHOT
        STA     SPRTAB+SPR_SHOT*8+4
        LDA     #SPF_SHOWN
@noshot:
        STA     SPRTAB+SPR_SHOT*8+5
        RTS

; object -> sprite number
obj_spr:
        .REPEAT NBUGS, I
            .BYTE   SPR_BUG+I
            .ENDREP
            .REPEAT NSTING, I
                .BYTE   SPR_STING+I
                .ENDREP
                .REPEAT NSHARD, I
                    .BYTE   SPR_SHARD+I
                    .ENDREP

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
                    LDA     #TC_DIGIT
                    STA     (cptr),Y
                    INY
                    RTS

; put_score6 - 3-byte BCD at (strp) (low byte first), col X, row Y
put_score6:
                    JSR     txt_addr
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
                    LDA     tmp2            ; all zero: show a single 0
                    BPL     @r
                    DEY
                    LDA     #'0'
                    STA     (vptr),Y
@r:
                    RTS

;----------------------------------------------------------------
; hud_draw - score line; in a game also spare ships and the shield
; (text page mapped)
;----------------------------------------------------------------
hud_draw:
                    STZ     hud_dirty
                    TEXTAT  2, ROW_SCORE, s_score, TC_LABEL
                    SETW16  strp, score
                    LDX     #8
                    LDY     #ROW_SCORE
                    JSR     put_score6
                    TEXTAT  32, ROW_SCORE, s_high, TC_LABEL
                    SETW16  strp, hiscore
                    LDX     #37
                    LDY     #ROW_SCORE
                    JSR     put_score6
                    LDA     in_game
                    BNE     @game
                    RTS
@game:
                    TEXTAT  66, ROW_SCORE, s_wave, TC_LABEL
                    LDX     #71
                    LDY     #ROW_SCORE
                    JSR     txt_addr
                    LDA     #$80
                    STA     tmp2
                    LDY     #0
                    LDA     wave_bcd
                    JSR     put_bcd
; spare ships as '^', up to 6
                    TEXTAT  2, ROW_INFO, s_ships, TC_LABEL
                    LDX     #8
                    LDY     #ROW_INFO
                    JSR     txt_addr
                    LDA     lives
                    BEQ     @z
                    LDX     ship_dead
                    BNE     @z              ; the lost ship is already counted off
                    DEC     A               ; spares = lives - 1
@z:
                    STA     tmp0
                    LDY     #0
@sp:
                    LDA     #' '
                    CPY     tmp0
                    BCS     @put
                    LDA     #'^'
@put:
                    STA     (vptr),Y
                    LDA     #TC_SHIP
                    STA     (cptr),Y
                    INY
                    CPY     #6
                    BNE     @sp
; shield state
                    TEXTAT  60, ROW_INFO, s_shield, TC_LABEL
                    LDX     sh_disp
                    LDA     sh_str_lo,X
                    STA     strp
                    LDA     sh_str_hi,X
                    STA     strp+1
                    LDA     sh_str_c,X
                    STA     txt_color
                    LDX     #67
                    LDY     #ROW_INFO
                    JMP     put_text

sh_str_lo:
                    .BYTE   <s_sh_ready, <s_sh_active, <s_sh_charge
sh_str_hi:
                    .BYTE   >s_sh_ready, >s_sh_active, >s_sh_charge
sh_str_c:
                    .BYTE   TC_MSG, TC_LABEL, TC_HELP

; message - string A/Y at column X of the message row (cleared first).
; Maps and unmaps the text page itself.
message:
                    STA     strp
                    STY     strp+1
                    STX     tmp1
                    JSR     txt_on
                    LDY     #ROW_MSG
                    JSR     clear_row
                    LDA     #TC_MSG
                    STA     txt_color
                    LDX     tmp1
                    LDY     #ROW_MSG
                    JSR     put_text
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
s_wave:
                            .BYTE   "WAVE",0
s_ships:
                            .BYTE   "SHIPS",0
s_shield:
                            .BYTE   "SHIELD",0
s_sh_ready:
                            .BYTE   "READY ",0
s_sh_active:
                            .BYTE   "ACTIVE",0
s_sh_charge:
                            .BYTE   "CHARGE",0

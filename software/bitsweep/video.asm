;______________________________________________________________________________
;  video.asm - card set-up, maze drawing, sprites, text rows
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
; vid_init - palette, glyphs, sprite patterns, blank screen, then
; Multicolor 80 + Mixed with sprites on.
;----------------------------------------------------------------
vid_init:
        JSR     regs
        SETREG  R_SPRON, OFF
        SETREG  R_HOLD, OFF
; palette table (selected below, once everything is drawn)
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
; patterns -> VRAM $4000
        LDY     #PG_PAT
        JSR     map_a
        SETW16  strp, pattern_data
        SETW16  ptr, WIN
        SETW16  cnt, NPATTERNS*128
        JSR     memcpy
        JSR     clear_screen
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
; clear_screen - maze rows blank board, row 19 black, text rows blank
;----------------------------------------------------------------
clear_screen:
        JSR     cells_on
        SETW16  ptr, WIN
        SETW16  cnt, 20*80
        LDA     #G_BLANK
        JSR     memfill
        SETW16  ptr, WIN_COLOR
        SETW16  cnt, MAZE_H*80
        LDA     #$11
        JSR     memfill
        SETW16  ptr, WINB
        SETW16  cnt, MAZE_H*80
        LDA     #$11
        JSR     memfill
        SETW16  ptr, WIN_COLOR+ROW_LIVES*80
        SETW16  cnt, 80
        LDA     #$00
        JSR     memfill
        SETW16  ptr, WINB+ROW_LIVES*80
        SETW16  cnt, 80
        LDA     #$00
        JSR     memfill
        SETW16  ptr, WIN+ROW_SCORE*80
        SETW16  cnt, 4*80
        LDA     #' '
        JSR     memfill
        SETW16  ptr, WIN_COLOR+ROW_SCORE*80
        SETW16  cnt, 4*80
        LDA     #TC_DIGIT
        JSR     memfill
        JMP     vid_off

;----------------------------------------------------------------
; draw_maze - every cell from the maze array
;----------------------------------------------------------------
draw_maze:
        JSR     cells_on
        SETW16  strp, maze
        SETW16  vptr, WIN
        SETW16  cptr, WIN_COLOR
        SETW16  c2ptr, WINB
        SETW16  cnt, MAZE_SIZE
@cell:
        LDA     (strp)
        TAX
        LDY     #0
        LDA     cell_gl,X
        STA     (vptr),Y
        LDA     cell_c1,X
        STA     (cptr),Y
        LDA     cell_c2,X
        STA     (c2ptr),Y
        INY
        LDA     cell_gr,X
        STA     (vptr),Y
        LDA     cell_c1,X
        STA     (cptr),Y
        LDA     cell_c2,X
        STA     (c2ptr),Y
        INC     strp
        BNE     @s
        INC     strp+1
@s:
        CLC
        LDA     vptr
        ADC     #2
        STA     vptr
        STA     cptr
        STA     c2ptr
        BCC     @n
        INC     vptr+1
        INC     cptr+1
        INC     c2ptr+1
@n:
        LDA     cnt
        BNE     @d
        DEC     cnt+1
@d:
        DEC     cnt
        LDA     cnt
        ORA     cnt+1
        BNE     @cell
        JMP     vid_off

;----------------------------------------------------------------
; Dirty cells: logic queues a maze index and the code to draw there;
; video_frame draws them while the cells are mapped.
;----------------------------------------------------------------
DQ_MAX          = 8

; queue_cell - ptr points into maze[]; draw code A there.  Keeps X.
queue_cell:
        LDY     dq_n
        CPY     #DQ_MAX
        BCS     @full
        STA     dq_code,Y
        SEC
        LDA     ptr
        SBC     #<maze
        STA     dq_lo,Y
        LDA     ptr+1
        SBC     #>maze
        STA     dq_hi,Y
        INC     dq_n
@full:
        RTS

; flush_cells - draw the queue in order (cells must be mapped).  Trashes A, X, Y.
flush_cells:
        LDY     #0
        CPY     dq_n
        BEQ     @done
@next:
        STY     tmp3
; offset = index * 2
        LDA     dq_lo,Y
        ASL     A
        STA     vptr
        STA     cptr
        STA     c2ptr
        LDA     dq_hi,Y
        ROL     A
        PHA
        CLC
        ADC     #>WIN
        STA     vptr+1
        PLA
        PHA
        CLC
        ADC     #>WIN_COLOR
        STA     cptr+1
        PLA
        CLC
        ADC     #>WINB
        STA     c2ptr+1
        LDX     dq_code,Y
        LDY     #0
        LDA     cell_gl,X
        STA     (vptr),Y
        LDA     cell_c1,X
        STA     (cptr),Y
        LDA     cell_c2,X
        STA     (c2ptr),Y
        INY
        LDA     cell_gr,X
        STA     (vptr),Y
        LDA     cell_c1,X
        STA     (cptr),Y
        LDA     cell_c2,X
        STA     (c2ptr),Y
        LDY     tmp3
        INY
        CPY     dq_n
        BNE     @next
        STZ     dq_n
@done:
        RTS

;----------------------------------------------------------------
; video_frame - once a frame: the sprite table, queued cells, HUD
;----------------------------------------------------------------
video_frame:
        JSR     regs
        SETREG  R_HOLD, ON
        JSR     sprites_write
        SETREG  R_HOLD, OFF
        LDA     glow_on
        BEQ     @flash
        JSR     pal_write_glow
@flash:
        LDA     pal_flash
        BEQ     @cells
        JSR     pal_write_flash
@cells:
        LDA     dq_n
        ORA     hud_dirty
        BEQ     @off
        JSR     cells_on
        JSR     flush_cells
        LDA     hud_dirty
        BEQ     @off
        JSR     hud_draw
@off:
        JMP     vid_off

; pal_write_glow - copper highlight (entry 3) pulses on the title
pal_write_glow:
        LDA     frame_ctr
        LSR     A
        LSR     A
        LSR     A
        AND     #7
        STA     tmp0
        ASL     A
        ADC     tmp0            ; x3 (carry clear: A < 16)
        TAX
        LDA     glow_ramp,X
        STA     PALTAB+9
        LDA     glow_ramp+1,X
        STA     PALTAB+10
        LDA     glow_ramp+2,X
        STA     PALTAB+11
        RTS

glow_ramp:
        .BYTE   $F0,$A0,$50, $F8,$B8,$60, $FF,$D0,$70, $FF,$E8,$90
        .BYTE   $FF,$FF,$B0, $FF,$E8,$90, $FF,$D0,$70, $F8,$B8,$60

; pal_write_flash - palette entries 2 and 3 (the traces) white or normal.
; pal_flash: 1 = white, 2 = the current board's colours (then 0).
; Registers mapped.
pal_write_flash:
        LDX     #5
        LDA     pal_flash
        CMP     #1
        BNE     @norm
@w:
        LDA     #$FF
        STA     PALTAB+6,X
        DEX
        BPL     @w
        RTS
@norm:
        LDA     board           ; trace_rgb + board*6 + 5, down
        ASL     A
        ADC     board           ; x3 (carry clear: board < 8)
        ASL     A
        ADC     #5
        TAX
        LDY     #5
@n:
        LDA     trace_rgb,X
        STA     PALTAB+6,Y
        DEX
        DEY
        BPL     @n
        STZ     pal_flash
        RTS

;----------------------------------------------------------------
; sprites_write - all game sprites from the actor state (registers mapped)
;----------------------------------------------------------------
sprites_write:
; robot
        LDX     #ACT_ROBOT
        LDA     robot_pat
        STA     sp_pat
        LDA     robot_flags
        STA     sp_flags
        LDY     #SPR_ROBOT
        JSR     spr_actor
; viruses: body then face
        LDX     #0
@v:
        LDA     vbody_pat,X
        STA     sp_pat
        LDA     vbody_flags,X
        STA     sp_flags
        TXA
        CLC
        ADC     #SPR_BODY
        TAY
        JSR     spr_actor
        LDA     vface_pat,X
        STA     sp_pat
        LDA     vface_flags,X
        STA     sp_flags
        TXA
        CLC
        ADC     #SPR_FACE
        TAY
        JSR     spr_actor
        INX
        CPX     #NVIRUS
        BNE     @v
; bonus item
        LDA     bonus_t
        ORA     bonus_t+1
        BEQ     @nob
        LDA     #<(BONUS_X-4)
        STA     SPRTAB+SPR_BONUS*8
        STZ     SPRTAB+SPR_BONUS*8+1
        LDA     #BONUS_Y-4
        STA     SPRTAB+SPR_BONUS*8+2
        STZ     SPRTAB+SPR_BONUS*8+3
        LDA     bonus_item
        CLC
        ADC     #SP_RESISTOR
        STA     SPRTAB+SPR_BONUS*8+4
        LDA     #SPF_SHOWN
        STA     SPRTAB+SPR_BONUS*8+5
        BRA     @pop
@nob:
        STZ     SPRTAB+SPR_BONUS*8+5
; score pop-up
@pop:
        LDA     pop_t
        BEQ     @nopop
        LDA     pop_x
        SEC
        SBC     #4
        STA     SPRTAB+SPR_POP*8
        LDA     pop_x+1
        SBC     #0
        STA     SPRTAB+SPR_POP*8+1
        LDA     pop_y
        SEC
        SBC     #4
        STA     SPRTAB+SPR_POP*8+2
        STZ     SPRTAB+SPR_POP*8+3
        LDA     pop_pat
        STA     SPRTAB+SPR_POP*8+4
        LDA     #SPF_SHOWN
        STA     SPRTAB+SPR_POP*8+5
        RTS
@nopop:
        STZ     SPRTAB+SPR_POP*8+5
        RTS

; spr_actor - sprite Y at actor X's place with sp_pat / sp_flags.  Keeps X.
spr_actor:
        TYA
        ASL     A
        ASL     A
        ASL     A
        TAY
        LDA     sp_flags
        STA     SPRTAB+5,Y
        BEQ     @r              ; hidden: position does not matter
        SEC
        LDA     ax_lo,X
        SBC     #4
        STA     SPRTAB,Y
        LDA     ax_hi,X
        SBC     #0
        STA     SPRTAB+1,Y
        SEC
        LDA     ay,X
        SBC     #4
        STA     SPRTAB+2,Y
        LDA     #0
        STA     SPRTAB+3,Y
        LDA     sp_pat
        STA     SPRTAB+4,Y
@r:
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
; hud_draw - score line and spare-life icons (cells mapped)
;----------------------------------------------------------------
hud_draw:
        STZ     hud_dirty
        TEXTAT  2, ROW_SCORE, s_score, TC_LABEL
        SETW16  strp, score
        LDX     #8
        LDY     #ROW_SCORE
        JSR     put_score6
        TEXTAT  33, ROW_SCORE, s_high, TC_LABEL
        SETW16  strp, hiscore
        LDX     #38
        LDY     #ROW_SCORE
        JSR     put_score6
        TEXTAT  66, ROW_SCORE, s_level, TC_LABEL
        LDX     #72
        LDY     #ROW_SCORE
        JSR     txt_addr
        LDA     #$80
        STA     tmp2
        LDY     #0
        LDA     level_bcd
        JSR     put_bcd
; spare lives: icons in tile row 19, cells 1, 3, 5 ...
        SETW16  vptr, WIN+ROW_LIVES*80+2
        SETW16  cptr, WIN_COLOR+ROW_LIVES*80+2
        SETW16  c2ptr, WINB+ROW_LIVES*80+2
        LDA     lives
        BEQ     @z
        SEC
        SBC     #1              ; spares = lives - 1
@z:
        STA     tmp0
        LDX     #0
        LDY     #0
@icon:
        CPX     tmp0
        BCS     @blank
        LDA     #G_LIFE
        STA     (vptr),Y
        LDA     #$BD
        STA     (cptr),Y
        LDA     #$0E
        STA     (c2ptr),Y
        INY
        LDA     #G_LIFE+1
        STA     (vptr),Y
        LDA     #$BD
        STA     (cptr),Y
        LDA     #$0E
        STA     (c2ptr),Y
        BRA     @nx
@blank:
        LDA     #G_BLANK
        STA     (vptr),Y
        LDA     #$00
        STA     (cptr),Y
        STA     (c2ptr),Y
        INY
        LDA     #G_BLANK
        STA     (vptr),Y
        LDA     #$00
        STA     (cptr),Y
        STA     (c2ptr),Y
@nx:
        INY
        INY
        INY
        INX
        CPX     #MAX_ICONS
        BNE     @icon
; bonus items collected, oldest first, in every other cell from HIST_CELL0
        SETW16  vptr, WIN+ROW_LIVES*80+HIST_CELL0*2
        SETW16  cptr, WIN_COLOR+ROW_LIVES*80+HIST_CELL0*2
        SETW16  c2ptr, WINB+ROW_LIVES*80+HIST_CELL0*2
        LDX     #0
        LDY     #0
@h:
        STX     tmp1
        CPX     hist_n
        BCS     @hb
        LDA     hist,X
        TAX                     ; item
        ASL     A
        ADC     #G_ICON0        ; carry clear: item < 128
        STA     tmp0
        STA     (vptr),Y
        LDA     icon_c1,X
        STA     (cptr),Y
        LDA     icon_c2,X
        STA     (c2ptr),Y
        INY
        LDA     tmp0
        INC     A
        STA     (vptr),Y
        LDA     icon_c1,X
        STA     (cptr),Y
        LDA     icon_c2,X
        STA     (c2ptr),Y
        BRA     @hn
@hb:
        LDA     #G_BLANK
        STA     (vptr),Y
        LDA     #0
        STA     (cptr),Y
        STA     (c2ptr),Y
        INY
        LDA     #G_BLANK
        STA     (vptr),Y
        LDA     #0
        STA     (cptr),Y
        STA     (c2ptr),Y
@hn:
        INY
        INY
        INY
        LDX     tmp1
        INX
        CPX     #HIST_MAX
        BNE     @h
        RTS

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
s_level:
                .BYTE   "LEVEL",0

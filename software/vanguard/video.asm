;______________________________________________________________________________
;  video.asm - card set-up, the panels, dots, sprites, palette, text rows
;
;  The card is reached through task 1: bank A ($A000) and bank B ($B000)
;  are mapped onto video pages and task 1 is made active.  vid_off puts
;  bank B back on text page 1 (the firmware console writes through it)
;  and returns to task 0.  Program code and data stay below $A000, so
;  they are visible in both tasks.
;
;  The tile area (rows 0-19) holds two panels: the scanner on the left
;  and the forward view on the right.  Their fixed lines are an overlay
;  drawn once; stars and scanner blips are single-dot glyphs, written
;  each frame and wiped the next; ships and shots in the forward view
;  and the Vanguard on the scanner are sprites.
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
; Mixed with sprites on (screen_init draws the panels)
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
; sprite table: all hidden
        LDX     #0
@st:
        STZ     SPRTAB,X
        INX
        BNE     @st
        SETREG  R_SPRBASE, $40
; glyphs from GLYPH_FIRST (the text font below is left alone)
        SETW16  strp, glyph_data
        SETW16  cnt, NGLYPHS*8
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
; the instruments' font and symbols: runs of first, count, glyphs
        SETW16  strp, font_data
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
; patterns -> VRAM $4000: 32 to a 4K page
        .IF NPATTERNS > 32
PAT_FIRST = 32
        .ELSE
PAT_FIRST = NPATTERNS
        .ENDIF
        SETW16  strp, pattern_data
        LDY     #PG_PAT
        JSR     map_a
        SETW16  ptr, WIN
        SETW16  cnt, PAT_FIRST*128
        JSR     memcpy
        .IF NPATTERNS > 32
        LDY     #PG_PAT+1       ; (memcpy left strp at pattern 32)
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
        STA     WIN+R_MASK      ; nothing scrolls: every column shows
        SETREG  R_80COL, ON
        SETREG  R_MIXED, ON
        SETREG  R_PAGE, ON
        SETREG  R_PALSEL, ON
        SETREG  R_MULTI, ON
        SETREG  R_SPRON, ON
        JMP     vid_off
        .ASSERT NPATTERNS <= 64, error, "patterns fill two 4K pages at most"
        .ASSERT GLYPH_FIRST + NGLYPHS <= 256, error, "too many glyphs"

;----------------------------------------------------------------
; screen_init - every tile blank, the fixed overlay (frames, crosshair,
; the beam's lines) drawn and marked in ov_map, the text rows cleared,
; no dots, every sprite hidden
;----------------------------------------------------------------
screen_init:
        JSR     cells_on
        SETW16  ptr, WIN
        SETW16  vptr, WIN_COLOR
        SETW16  cptr, WINB
        LDX     #>TILE_CELLS
        LDY     #0
@pg:
        JSR     @blank
        INY
        BNE     @pg
        INC     ptr+1
        INC     vptr+1
        INC     cptr+1
        DEX
        BNE     @pg
@tl:
        JSR     @blank
        INY
        CPY     #<TILE_CELLS
        BNE     @tl
        LDX     #OV_BYTES-1
@oc:
        STZ     ov_map,X
        DEX
        BPL     @oc
        LDX     #0
@ov:
        LDA     ov_lo,X
        STA     ptr
        STA     vptr
        STA     cptr
        LDA     ov_hi,X
        ORA     #>WIN
        STA     ptr+1
        LDA     ov_hi,X
        ORA     #>WIN_COLOR
        STA     vptr+1
        LDA     ov_hi,X
        ORA     #>WINB
        STA     cptr+1
        LDA     ov_gl,X
        STA     (ptr)
        LDA     #OV_C1
        STA     (vptr)
        LDA     #OV_C2
        STA     (cptr)
        LDA     ov_lo,X         ; ov_map bit (cell / 8, bit cell & 7)
        STA     ac_lo
        AND     #7
        TAY
        LDA     bitmask,Y
        STA     ac_t
        LDA     ov_hi,X
        STA     ac_hi
        JSR     cell_byte
        LDA     ov_map,Y
        ORA     ac_t
        STA     ov_map,Y
        INX
        CPX     #NOVERLAY
        BNE     @ov
        JSR     vid_off
        STZ     n_old
        STZ     n_new
        LDX     #NSPR-1
@sp:
        STZ     s_fl,X
        DEX
        BPL     @sp
        STZ     map_on          ; (the panel is the scanner again)
        STZ     map_redraw
        LDA     #$FF            ; the palette effects: written once now
        STA     pal_dirty
        JMP     clear_text
@blank:
        LDA     #G_BLANK
        STA     (ptr),Y
        LDA     #0
        STA     (vptr),Y
        STA     (cptr),Y
        RTS
        .ASSERT <TILE_CELLS <> 0, error, "screen_init's tail loop needs a part page"
        .ASSERT TILE_CELLS < $800, error, "cell offsets are ORed into the window"

; cell_byte - Y = ov_map byte of the cell ac_lo / ac_hi (cell / 8)
cell_byte:
        LDA     ac_hi
        STA     ac_t2
        LDA     ac_lo
        LSR     ac_t2
        ROR     A
        LSR     ac_t2
        ROR     A
        LSR     ac_t2
        ROR     A
        TAY
        RTS

bitmask:        .BYTE   $01, $02, $04, $08, $10, $20, $40, $80

;----------------------------------------------------------------
; add_cell - a dot at step dot_x (16 bits, 0-319), dot_y (0-159) in color A
; (the cell's FG: c1 low nibble), for this frame.  Not on an overlay
; cell, and at most MAXCELLS a frame.  Keeps X and Y.
;----------------------------------------------------------------
MAXCELLS        = 48

add_cell:
        STA     ac_col
        PHX
        PHY
        LDX     n_new
        CPX     #MAXCELLS
        BCS     @r
        LDA     dot_x+1            ; tile column: dot_x / 4
        LSR     A
        LDA     dot_x
        ROR     A
        LSR     A
        STA     ac_t
        LDA     dot_y              ; tile row: dot_y / 8
        LSR     A
        LSR     A
        LSR     A
        TAY
        CLC
        LDA     ac_t
        ADC     row80_lo,Y
        STA     ac_lo
        LDA     row80_hi,Y
        ADC     #0
        STA     ac_hi
        LDA     ac_lo           ; an overlay cell?
        AND     #7
        TAY
        LDA     bitmask,Y
        STA     ac_t
        JSR     cell_byte
        LDA     ov_map,Y
        AND     ac_t
        BNE     @r
        LDA     dot_y              ; the dot's glyph: G_DOT + 4 (dot_y & 7) + (dot_x & 3)
        AND     #7
        ASL     A
        ASL     A
        STA     ac_t
        LDA     dot_x
        AND     #3
        ORA     ac_t
        CLC
        ADC     #G_DOT
        STA     new_gl,X
        LDA     ac_lo
        STA     new_lo,X
        LDA     ac_hi
        STA     new_hi,X
        LDA     ac_col
        STA     new_col,X
        INC     n_new
@r:
        PLY
        PLX
        RTS

; cells_write - last frame's dots off, this frame's on (cells_on mapped)
cells_write:
        LDX     n_old
        BEQ     @new
@e:
        DEX
        LDA     old_lo,X
        STA     ptr
        LDA     old_hi,X
        ORA     #>WIN
        STA     ptr+1
        LDA     #G_BLANK
        STA     (ptr)
        TXA
        BNE     @e
@new:
        LDX     n_new
        STX     n_old
        BEQ     @r
@w:
        DEX
        LDA     new_lo,X
        STA     ptr
        STA     vptr
        STA     old_lo,X
        LDA     new_hi,X
        STA     old_hi,X
        ORA     #>WIN
        STA     ptr+1
        LDA     new_hi,X
        ORA     #>WIN_COLOR
        STA     vptr+1
        LDA     new_gl,X
        STA     (ptr)
        LDA     new_col,X
        STA     (vptr)
        TXA
        BNE     @w
@r:
        STZ     n_new
        RTS

;----------------------------------------------------------------
; video_frame - once a frame: sprites (together, at the next frame),
; palette effects, the dots, the instruments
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
        JSR     cells_on
        JSR     cells_write
        JSR     map_video
        LDA     hud_on
        BEQ     @off
        LDA     frame_ctr       ; the readouts: every 4th frame
        AND     #3
        BNE     @off
        JSR     hud_readouts
@off:
        JMP     vid_off

; pal_fx - the beam's lines (entry E) glow while beam_t counts down; the
; space (entry 0) flushes red while hit_t does, white through a jump
; (registers mapped)
pal_fx:
        LDA     beam_t
        ORA     hit_t
        ORA     jump_t
        ORA     pal_dirty
        BNE     @go
        RTS                     ; all dark and written so
@go:
        STZ     pal_dirty
        LDA     beam_t
        CMP     #BEAM_FRAMES+1
        BCC     @b
        LDA     #BEAM_FRAMES
@b:
        STA     tmp0
        ASL     A
        ADC     tmp0
        TAX
        LDA     beam_rgb,X
        STA     PALTAB+PE_BEAM*3
        LDA     beam_rgb+1,X
        STA     PALTAB+PE_BEAM*3+1
        LDA     beam_rgb+2,X
        STA     PALTAB+PE_BEAM*3+2
        LDA     beam_t
        BEQ     @h
        DEC     beam_t
        BNE     @h
        INC     pal_dirty       ; once more, to write it dark
@h:
        LDA     jump_t          ; a jump: white, brightest half way
        BEQ     @hr
        SEC
        SBC     #JUMP_FRAMES/2
        JSR     abs8
        STA     tmp0
        SEC
        LDA     #JUMP_FRAMES/2
        SBC     tmp0
        STA     tmp0            ; x 20
        ASL     A
        ASL     A
        ADC     tmp0
        ASL     A
        ASL     A
        STA     PALTAB
        STA     PALTAB+1
        STA     PALTAB+2
        RTS
        .ASSERT JUMP_FRAMES/2 <= 12, error, "the jump flash x 20 fits a byte"
@hr:
        LDA     hit_t
        CMP     #12
        BCC     @hc
        LDA     #12
@hc:
        STA     tmp0            ; red = 20 x hit_t
        ASL     A
        ASL     A
        ADC     tmp0
        ASL     A
        ASL     A
        STA     PALTAB
        STZ     PALTAB+1
        STZ     PALTAB+2
        LDA     hit_t
        BEQ     @r
        DEC     hit_t
        BNE     @r
        INC     pal_dirty
@r:
        RTS

beam_rgb:
        .BYTE   $00,$00,$00, $10,$30,$50, $20,$60,$A0, $40,$A0,$E0
        .BYTE   $80,$E0,$FF, $C0,$FF,$FF, $FF,$FF,$FF
        .ASSERT BEAM_FRAMES = 6, error, "beam_rgb has 7 steps"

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
; The instruments, in the game's own font (art/hud.txt): labels on
; grey plates, gauges that fill a pixel at a time, icons for counts.
; The plates are staggered so none sits on another.
;   row 20: [SCORE] 001200  [SHIELDS] (=====)  [HULL] (=====)  [TIME] 3:45
;   row 21:        [ENERGY] (=====)  [TORPS] !!!!!!!!!!  [SPEED] ####  [HEADING] 045o
;   row 22: messages
;   row 23: [HIGH] 005000  [SECTOR] B4  [RAIDERS] xxx  [SHIPS] AAA  [POWER] BALANCE
;           (on the front page: the keys)
; hud_static once; hud_readouts every 4th frame (text mapped).
;----------------------------------------------------------------
TC_PLATE        = $C0           ; black on grey
TC_PLATE_END    = $0C           ; the plate's rounded ends
TC_OFF          = $01           ; spent torpedoes, unused speed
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

hud_static:
        JSR     txt_on
        PLATE   0, ROW_SCORE, s_score
        PLATE   16, ROW_SCORE, s_shields
        PLATE   44, ROW_SCORE, s_hull
        PLATE   7, ROW_INFO, s_energy
        PLATE   33, ROW_INFO, s_torps
        PLATE   52, ROW_INFO, s_speed
        PLATE   65, ROW_INFO, s_heading
        LDA     attract         ; (the demo)
        BEQ     @game
        TEXTAT  12, ROW_HELP, s_demo, TC_LABEL
        BRA     @done
@game:
        PLATE   68, ROW_SCORE, s_time
        PLATE   0, ROW_HELP, s_high
        PLATE   15, ROW_HELP, s_sect
        PLATE   28, ROW_HELP, s_raiders
        PLATE   46, ROW_HELP, s_ships
        PLATE   61, ROW_HELP, s_power
@done:
        LDA     #1
        STA     hud_on
        JSR     hud_readouts
        JMP     vid_off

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

hud_readouts:
        SETW16  strp, score
        LDX     #8
        LDY     #ROW_SCORE
        JSR     put_score6
        LDA     shields
        STA     g_val
        LDA     #SHIELD_FULL
        STA     g_max
        LDX     #26
        LDY     #ROW_SCORE
        JSR     gauge
        LDA     hull
        STA     g_val
        LDA     #HULL_FULL
        STA     g_max
        LDX     #51
        LDY     #ROW_SCORE
        JSR     gauge
        LDA     energy
        STA     g_val
        LDA     #ENERGY_FULL
        STA     g_max
        LDX     #16
        LDY     #ROW_INFO
        JSR     gauge
; torpedoes: ten, the spent ones dim
        LDX     #41
        LDY     #ROW_INFO
        JSR     txt_addr
        LDA     torps
        STA     ic_n
        LDA     #TORP_START
        STA     ic_cells
        LDA     #HG_TORP
        STA     ic_gl
        LDA     #TC_INFO
        STA     ic_on
        LDA     #TC_OFF
        STA     ic_off
        JSR     icons
; speed: four pips
        LDX     #60
        LDY     #ROW_INFO
        JSR     txt_addr
        LDA     p_spd
        STA     ic_n
        LDA     #SPEED_MAX
        STA     ic_cells
        LDA     #HG_PIP
        STA     ic_gl
        LDA     #TC_SHIP
        STA     ic_on
        JSR     icons
; heading in degrees: h x 45 / 32
        LDX     #75
        LDY     #ROW_INFO
        JSR     txt_addr
        LDA     #TC_DIGIT
        STA     txt_color
        LDA     o_h+PL
        STA     ma
        LDA     #45
        STA     mb
        JSR     umul8
        LDX     #5
@d32:
        LSR     mr+1
        ROR     mr
        DEX
        BNE     @d32
        LDX     #0              ; hundreds
@hd:
        LDA     mr+1
        BNE     @sub
        LDA     mr
        CMP     #100
        BCC     @hdd
@sub:
        SEC
        LDA     mr
        SBC     #100
        STA     mr
        LDA     mr+1
        SBC     #0
        STA     mr+1
        INX
        BRA     @hd
@hdd:
        TXA
        ORA     #'0'
        LDY     #0
        JSR     put_ch
        LDA     mr              ; tens, units
        LDX     #0
@t:
        CMP     #10
        BCC     @t1
        SBC     #10
        INX
        BRA     @t
@t1:
        PHA
        TXA
        ORA     #'0'
        JSR     put_ch
        PLA
        ORA     #'0'
        JSR     put_ch
        LDA     #HG_DEG
        JSR     put_ch
; the bottom row (not on the front page)
        LDA     attract
        BEQ     @bot
        RTS
@bot:
        SETW16  strp, hiscore
        LDX     #7
        LDY     #ROW_HELP
        JSR     put_score6
        LDX     #75             ; the shift's time left, m:ss (red in
        LDY     #ROW_SCORE      ; the last half minute)
        JSR     txt_addr
        LDX     #TC_DIGIT
        LDA     shift_secs
        CMP     #30
        BCS     @tc
        LDX     #TC_BAD
@tc:
        STX     txt_color
        LDX     #0
@mn:
        CMP     #60
        BCC     @mn1
        SBC     #60
        INX
        BRA     @mn
@mn1:
        PHA
        TXA
        ORA     #'0'
        LDY     #0
        JSR     put_ch
        LDA     #':'
        JSR     put_ch
        PLA
        LDX     #0
@sc:
        CMP     #10
        BCC     @sc1
        SBC     #10
        INX
        BRA     @sc
@sc1:
        PHA
        TXA
        ORA     #'0'
        JSR     put_ch
        PLA
        ORA     #'0'
        JSR     put_ch
        LDX     #24             ; the sector
        LDY     #ROW_HELP
        JSR     txt_addr
        LDA     #TC_INFO
        STA     txt_color
        LDA     cur_sec
        AND     #3
        CLC
        ADC     #'A'
        LDY     #0
        JSR     put_ch
        LDA     cur_sec
        LSR     A
        LSR     A
        CLC
        ADC     #'1'
        JSR     put_ch
        LDX     #38
        LDY     #ROW_HELP
        JSR     txt_addr
        LDA     n_darts
        STA     ic_n
        LDA     #MAX_DARTS
        STA     ic_cells
        LDA     #HG_RAIDER
        STA     ic_gl
        LDA     #$09
        STA     ic_on
        STZ     ic_off          ; (black on black: gone)
        JSR     icons
        LDX     #54
        LDY     #ROW_HELP
        JSR     txt_addr
        LDA     ships
        STA     ic_n
        LDA     #MAX_SHIPS
        STA     ic_cells
        LDA     #HG_SHIP
        STA     ic_gl
        LDA     #TC_SHIP
        STA     ic_on
        JSR     icons
        LDX     #69             ; the power: BALANCE / SHIELDS / WEAPONS
        LDY     #ROW_HELP
        LDA     p_mode
        ASL     A
        ASL     A
        ASL     A
        CLC
        ADC     #<s_modes
        STA     strp
        LDA     #>s_modes
        ADC     #0
        STA     strp+1
        LDA     p_mode
        TAY
        LDA     mode_col,Y
        STA     txt_color
        LDY     #ROW_HELP
        JMP     put_text
@r:
        RTS

mode_col:       .BYTE   TC_DIGIT, TC_INFO, TC_MSG

; gauge - g_val of g_max (g_val <= g_max) as a gauge at col X, row Y:
; green, yellow under half, red under a quarter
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
        STZ     map_on          ; (nothing draws in the panels)
        STZ     map_redraw
        STZ     n_old           ; (no dots to wipe)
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
; redraws the panels)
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

;----------------------------------------------------------------
; Strings
;----------------------------------------------------------------
s_score:        .BYTE   "SCORE",0
s_high:         .BYTE   "HIGH",0
s_ships:        .BYTE   "SHIPS",0
s_shields:      .BYTE   "SHIELDS",0
s_hull:         .BYTE   "HULL",0
s_energy:       .BYTE   "ENERGY",0
s_torps:        .BYTE   "TORPS",0
s_speed:        .BYTE   "SPEED",0
s_heading:      .BYTE   "HEADING",0
s_raiders:      .BYTE   "RAIDERS",0
s_time:         .BYTE   "TIME",0
s_sect:         .BYTE   "SECTOR",0
s_help:         .BYTE   "ARROWS TURN/SPEED  SPACE BEAM  T TORPEDO  E POWER  M MAP  J JUMP  P PAUSE",0
s_power:        .BYTE   "POWER",0
s_modes:        .BYTE   "BALANCE",0, "SHIELDS",0, "WEAPONS",0      ; 8 apart

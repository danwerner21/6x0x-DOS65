;______________________________________________________________________________
;  video.asm - memory-mapped video: paging, framing, viewport, UI text
;
;  Direct VRAM access (the fast path used by SpeedScript): map video
;  sub-page $F9 into CPU bank $A.  Then:
;     text  char at  $A000 + row*80 + col
;     color cell at  $A800 + row*80 + col
;  Color byte = (bg<<4)|fg.
;
;  All direct-write routines must be bracketed by vid_enter / vid_exit.
;  UI text via the firmware (prmsg) does NOT page; it uses
;  FARCALL chrout/locate and must be used while in task 0.  The HUD
;  and message log write VRAM directly (ui.asm).
;______________________________________________________________________________

;----------------------------------------------------------------
; vid_enter - map video into task 1 and make it active:
;   bank A ($A000) = text page 1 chars ($A000) and colors ($A800)
;   bank B ($B000) = multicolor second color pair (Phase 2 renderer)
; The firmware's console code (FARCALL 19, cursor paint, scroll)
; writes through task 1 bank B and assumes it holds text page 1, so
; vid_exit puts it back.  Never FARCALL between vid_enter and
; vid_exit.                                   trashes A,X,Y
;----------------------------------------------------------------
vid_enter:
        LDA     #$01            ; configure task 01
        LDX     #$0A            ; CPU bank $A ($A000-$AFFF)
        LDY     #VIDTEXT_PAGE   ; physical video page $F9
        JSR     SETPAGE
        LDA     #$01
        LDX     #$0B            ; CPU bank $B ($B000-$BFFF)
        LDY     #VIDMC2_PAGE    ; physical video page $FB
        JSR     SETPAGE
        LDA     #$01
        STA     PC6502_ACT_TASK ; activate task 01
        RTS

;----------------------------------------------------------------
; vid_exit - give task 1 bank B back to the firmware (text page 1)
; and return to task 0.                  trashes A; keeps X,Y
;----------------------------------------------------------------
vid_exit:
        PHX
        PHY
        LDA     #$01
        LDX     #$0B
        LDY     #VIDTEXT_PAGE
        JSR     SETPAGE
        LDA     #$00
        STA     PC6502_ACT_TASK
        PLY
        PLX
        RTS

;----------------------------------------------------------------
; rowbase - compute VRAM pointers for the start of a screen row.
;   IN : A = row (0..23)
;   OUT: vptr  -> $A000 + row*80   (glyph / text)
;        cptr  -> $A800 + row*80   (color)
;        c2ptr -> $B000 + row*80   (multicolor second color)
;   row*80 = row*64 + row*16 = (row<<6)+(row<<4)
;----------------------------------------------------------------
rowbase:
        STA     tmp0            ; row
; row*16 -> ptr2
        LDA     #0
        STA     ptr2+1
        LDA     tmp0
        ASL     A               ; *2
        ASL     A               ; *4
        ASL     A               ; *8
        ASL     A               ; *16 (row<=23 so <=368, may set carry)
        STA     ptr2
        LDA     #0
        ROL     A
        STA     ptr2+1          ; high bits of row*16
; row*64 -> ptr
        LDA     tmp0
        STA     ptr
        LDA     #0
        STA     ptr+1
        ASL     ptr
        ROL     ptr+1           ; *2
        ASL     ptr
        ROL     ptr+1           ; *4
        ASL     ptr
        ROL     ptr+1           ; *8
        ASL     ptr
        ROL     ptr+1           ; *16
        ASL     ptr
        ROL     ptr+1           ; *32
        ASL     ptr
        ROL     ptr+1           ; *64
; ptr = ptr + ptr2 = row*80
        CLC
        LDA     ptr
        ADC     ptr2
        STA     ptr
        LDA     ptr+1
        ADC     ptr2+1
        STA     ptr+1
; vptr = $A000 + ptr
        CLC
        LDA     ptr
        STA     vptr
        LDA     ptr+1
        ADC     #>VRAM_TEXT
        STA     vptr+1
; cptr = $A800 + ptr
        CLC
        LDA     ptr
        STA     cptr
        STA     c2ptr
        LDA     ptr+1
        ADC     #>VRAM_COLOR
        STA     cptr+1
; c2ptr = $B000 + ptr
        CLC
        LDA     ptr+1
        ADC     #>VRAM_MC2
        STA     c2ptr+1
        RTS

;----------------------------------------------------------------
; cg_enter / cg_exit - map video page $F8 (registers, palette,
; sprite table, character generator) into bank $A and select task 1.
;----------------------------------------------------------------
cg_enter:
        LDA     #$01            ; task 01 (driver)
        LDX     #$0A            ; CPU bank $A
        LDY     #VIDEOBANK      ; physical page $F8
        JSR     SETPAGE
        LDA     #$01
        STA     PC6502_ACT_TASK
        RTS
cg_exit:
        LDA     #$00
        STA     PC6502_ACT_TASK
        RTS

;----------------------------------------------------------------
; cls_vram - blank the whole screen (spaces in C_BLANK, second
; colors 0) and switch to plain text mode, page 1.
; blank_rows - blank rows 0 to A-1 the same way, leaving the mode
; alone (in Multicolor a blank cell shows as INK).
;----------------------------------------------------------------
cls_vram:
        LDA     #SCRH
        JSR     blank_rows
        JMP     text_mode_on
blank_rows:
        STA     cnt0            ; rows to clear, from row 0
        STZ     cam_ok          ; the map must be drawn whole again
        JSR     vid_enter
        LDA     #0
        STA     rowidx
@row:
        LDA     rowidx
        JSR     rowbase
        LDY     #0
@col:
        LDA     #space
        STA     (vptr),Y
        LDA     #C_BLANK
        STA     (cptr),Y
        LDA     #0
        STA     (c2ptr),Y
        INY
        CPY     #SCRW
        BNE     @col
        INC     rowidx
        LDA     rowidx
        CMP     cnt0
        BNE     @row
        JMP     vid_exit

;----------------------------------------------------------------
; text_mode_on - plain 80-column text, page 1: title, end screens.
; map_mode_on - Multicolor 80 + Mixed: rows 0-19 are map tiles,
; rows 20-23 stay text (HUD and messages).  The scroll mask hides the
; left cell column and top cell row, where scroll.asm writes the map
; edge that comes into view (filled with palette entry 0, ink).
;----------------------------------------------------------------
text_mode_on:
        JSR     cg_enter        ; bank A = video registers
        LDA     #$02
        STA     VRAM_TEXT+VREG_MULTI
        STA     VRAM_TEXT+VREG_MIXED
        LDA     #$01
        STA     VRAM_TEXT+VREG_TEXT
        STA     VRAM_TEXT+VREG_PAGE
        JMP     cg_exit
map_mode_on:
        JSR     cg_enter
        LDA     #$02
        STA     VRAM_TEXT+VREG_TEXT
        LDA     #$01
        STA     VRAM_TEXT+VREG_MIXED
        STA     VRAM_TEXT+VREG_MULTI
        LDA     #$03            ; hide left column + top row, ink
        STA     VRAM_TEXT+VREG_SCMASK
        JMP     cg_exit

;----------------------------------------------------------------
; draw_frame - clear the screen for gameplay.  The map (rows 0-19),
; HUD (rows 20-21) and messages (rows 22-23) are all repainted by
; full_redraw and msg_redraw, so there is no static frame any more.
;----------------------------------------------------------------
draw_frame:
        JMP     cls_vram

;----------------------------------------------------------------
; page2_show - clear text page 2 and show it in place of the game
; screen (plain text mode, page 2): the shop and the help panel.
; While it is up, locate and putc (so prmsg and displaynum too)
; print to page 2 directly; the firmware only prints to page 1.
; page2_hide - back to the map and HUD on page 1, which were never
; touched, so nothing needs redrawing.
;----------------------------------------------------------------
page2_show:
        JSR     vid_enter2
        LDA     #0
        STA     rowidx
@row:
        LDA     rowidx
        JSR     rowbase
        LDY     #0
@col:
        LDA     #space
        STA     (vptr),Y
        LDA     #C_BLANK
        STA     (cptr),Y
        INY
        CPY     #SCRW
        BNE     @col
        INC     rowidx
        LDA     rowidx
        CMP     #SCRH
        BNE     @row
        LDA     #1
        STA     pg2
        JSR     cg_enter        ; bank A = video registers
        LDA     #$02
        STA     VRAM_TEXT+VREG_MULTI
        STA     VRAM_TEXT+VREG_MIXED
        STA     VRAM_TEXT+VREG_PAGE; 2 = page 2
        LDA     #$01
        STA     VRAM_TEXT+VREG_TEXT
        JMP     cg_exit
page2_hide:
        LDA     #0
        STA     pg2
        JSR     cg_enter
        LDA     #$01
        STA     VRAM_TEXT+VREG_PAGE; 1 = page 1
        JMP     map_mode_on

;----------------------------------------------------------------
; p2_box - paint all of text page 2 (shown or not): a stipple around
; a gold double-framed box, divider rules across it, the inside in
; C_SHOPBG.  X = the box's entry in p2_frames (x0, y0, x1, y1, then
; up to four rule rows, 0 = none).                trashes A,X,Y
;----------------------------------------------------------------
P2F_SHOP        = 0
P2F_HELP        = 8
p2_box:
        LDY     #0
@cp:
        LDA     p2_frames,X
        STA     fr_x0,Y
        INX
        INY
        CPY     #8
        BNE     @cp
        JSR     vid_enter2
        STZ     rowidx
@row:
        LDA     rowidx
        JSR     rowbase
        LDY     #0
@col:
        JSR     p2_cell
        STA     (vptr),Y
        TXA
        STA     (cptr),Y
        INY
        CPY     #SCRW
        BNE     @col
        INC     rowidx
        LDA     rowidx
        CMP     #SCRH
        BNE     @row
        JMP     cg_exit

; p2_cell - the glyph (A) and color (X) of page 2 cell (Y, rowidx).
; Keeps Y.
p2_cell:
        LDA     rowidx
        CMP     fr_y0
        BCC     @out
        CMP     fr_y1
        BEQ     @inrow
        BCS     @out
@inrow:
        CPY     fr_x0
        BCC     @out
        BEQ     @left
        CPY     fr_x1
        BEQ     @right
        BCS     @out
        CMP     fr_y0           ; (A = rowidx) inside the columns
        BEQ     @rule
        CMP     fr_y1
        BEQ     @rule
        JSR     p2_isrule
        BEQ     @rule
        LDA     #space
        LDX     #C_SHOPBG
        RTS
@rule:
        LDA     #HG_FR_H
        BRA     @frame
@out:
        LDA     #HG_FILL
        LDX     #C_P2BG
        RTS
@left:
        LDA     rowidx
        LDX     #0              ; corner, edge, join: column 0 of p2_edges
        BRA     @edge
@right:
        LDA     rowidx
        LDX     #1
@edge:
        CMP     fr_y0
        BEQ     @pick           ; X+0: top corner
        INX
        INX
        CMP     fr_y1
        BEQ     @pick           ; X+2: bottom corner
        INX
        INX
        JSR     p2_isrule
        BEQ     @pick           ; X+4: a rule's join
        INX
        INX                     ; X+6: the plain edge
@pick:
        LDA     p2_edges,X
@frame:
        LDX     #C_FRAME
        RTS
p2_edges:                       ; left, right
        .BYTE   HG_FR_TL, HG_FR_TR
        .BYTE   HG_FR_BL, HG_FR_BR
        .BYTE   HG_FR_ML, HG_FR_MR
        .BYTE   HG_FR_V,  HG_FR_V

; p2_isrule - Z=1 if row A is one of the box's rules.  Keeps A,X,Y.
p2_isrule:
        CMP     fr_rule
        BEQ     @y
        CMP     fr_rule+1
        BEQ     @y
        CMP     fr_rule+2
        BEQ     @y
        CMP     fr_rule+3
@y:
        RTS

p2_frames:
        .BYTE   SHOP_X0, SHOP_Y0, SHOP_X1, SHOP_Y1, SHOP_Y0+2, SHOP_Y0+11, SHOP_Y0+16, 0
        .BYTE   HELP_X0, HELP_Y0, HELP_X1, HELP_Y1, HELP_Y0+2, HELP_Y0+8, HELP_Y0+13, HELP_Y0+16

;----------------------------------------------------------------
; vid_enter2 - task 1 bank A = text page 2 ($A000 glyphs, $A800
; colors, the same layout as page 1), task 1 active.  Leave with
; cg_exit.                                    trashes A,X,Y
;----------------------------------------------------------------
vid_enter2:
        LDA     #$01
        LDX     #$0A
        LDY     #VIDTEXT2_PAGE
        JSR     SETPAGE
        LDA     #$01
        STA     PC6502_ACT_TASK
        RTS

;----------------------------------------------------------------
; locate - position the text cursor.  X=col, Y=row.
;----------------------------------------------------------------
locate:
        LDA     pg2
        BNE     @p2
        FARCALL FC_LOCATE
        RTS
@p2:
        STX     p2col
        STY     p2row
        RTS

;----------------------------------------------------------------
; putc - output one char (A=char) in CURCOLOR: through the firmware,
; or straight into text page 2 while it is up.  Keeps X,Y.
;        (Cannot use the FARCALL macro - it would clobber the char
;         in A.  Set farfunct, then restore A before the call.)
;----------------------------------------------------------------
putc:
        PHA
        LDA     pg2
        BNE     @p2
        LDA     #FC_CHROUT
        STA     farfunct
        PLA
        JSR     DO_FARCALL
        RTS
@p2:
        PHX
        PHY
        LDA     p2row           ; cell = row*80 + col
        ASL     A
        TAX
        LDA     row80,X
        CLC
        ADC     p2col
        STA     @t+1
        STA     @c+1
        LDA     row80+1,X
        ADC     #>VRAM_TEXT
        STA     @t+2
        ADC     #>(VRAM_COLOR-VRAM_TEXT); C=0: no overflow
        STA     @c+2
        JSR     vid_enter2
        TSX
        LDA     $0103,X         ; the character (pushed first)
@t:
        STA     $FFFF
        LDA     CURCOLOR
@c:
        STA     $FFFF
        JSR     cg_exit
        INC     p2col
        PLY
        PLX
        PLA
        RTS

row80:  ; row * 80 for each screen row
        .REPEAT SCRH, I
            .WORD   I*SCRW
            .ENDREP

;----------------------------------------------------------------
; prmsg - print a 0-terminated string via firmware chrout.
;   IN: A=lo, Y=hi of string address.  Uses CURCOLOR for color.
;----------------------------------------------------------------
prmsg:
            STA     strp
            STY     strp+1
            LDY     #0
@pl:
            LDA     (strp),Y
            BEQ     @done
            PHY
            JSR     putc
            PLY
            INY
            BNE     @pl
@done:
            RTS

;----------------------------------------------------------------
; terrain_mt - metatile for tile tgttile at (tgtx,tgty).  Indoors:
; the place's row of interior_tile_mt (style = town_id in a town,
; else loc).  Outdoors: the tile itself or, on half the cells
; (checkerboard; water: alternate rows), its variant.
;   OUT: A = metatile.  Trashes X, tmp1.
;----------------------------------------------------------------
            .ASSERT LOC_WORLD = 0, error, "terrain_mt tests loc with BEQ"
            .ASSERT TOWN_EASTMERE = 0 && TOWN_VALEHAVEN = 1, error, "town styles are 0-1"
            .ASSERT LOC_DUNG = 2 && LOC_CASTLE = 3 && LOC_SHRINE = 4 && LOC_BARROW = 5, error, "interior styles 2-5 are loc"
            .ASSERT INT_STYLES*17 <= 256, error, "interior_tile_mt is indexed by X"
terrain_mt:
            LDX     tgttile
            LDA     loc
            BEQ     @outside
            CMP     #LOC_TOWN
            BNE     @style          ; dungeon, castle, shrine, barrow: style = loc
            LDA     town_id
@style:
            STA     tmp1            ; X = style*17 + tile
            ASL     A
            ASL     A
            ASL     A
            ASL     A               ; style <= 5: C=0 after
            ADC     tmp1
            STA     tmp1
            TXA
            CLC
            ADC     tmp1
            TAX
            LDA     interior_tile_mt,X
            RTS
@outside:
            LDA     tile_variant,X
            BEQ     @base           ; this terrain has no variant
            PHA
            LDA     tgty
            CPX     #T_WATER        ; flowing water: by row only, so each row is
            BEQ     @rowonly        ; one art and its waves drift on across the
            EOR     tgtx            ; tiles (a checkerboard cut them at every edge)
@rowonly:
            AND     #$01
            BEQ     @basep          ; hash keeps the base art
            PLA
            RTS
@basep:
            PLA
@base:
            TXA                     ; terrain code = its metatile
            RTS

;----------------------------------------------------------------
; blit_mt - draw terrain metatile X with its top-left cell at column
; Y of the row set up by rowbase (the second row is Y+80).
;   MUST be called inside vid_enter/vid_exit.  Trashes A,Y.
;----------------------------------------------------------------
            .MACRO  MTCELL k
            LDA     mt_data+(k)*MT_MAX,X
            STA     (vptr),Y
            LDA     mt_data+(8+k)*MT_MAX,X
            STA     (cptr),Y
            LDA     mt_data+(16+k)*MT_MAX,X
            STA     (c2ptr),Y
            .ENDMACRO

blit_mt:
            MTCELL  0
            INY
            MTCELL  1
            INY
            MTCELL  2
            INY
            MTCELL  3
            TYA
            CLC
            ADC     #SCRW-3
            TAY
            MTCELL  4
            INY
            MTCELL  5
            INY
            MTCELL  6
            INY
            MTCELL  7
            RTS

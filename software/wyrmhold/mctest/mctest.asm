;______________________________________________________________________________
;  MCTEST - hardware check for the Wyrmhold audio-visual overhaul
;
;  Runs the checks listed in AV_OVERHAUL.md section 12 on the real 6502PC:
;  multicolor tile mode, 256 glyphs, two-bank MMU mapping, custom palette,
;  sprites, hardware scroll, glyph animation, text page 2, scanlines,
;  frame-timing calibration (via the RTC), PSG stereo / envelope / clock,
;  and the joysticks.  Each group starts with a text-mode explanation; you
;  answer Y (looks right), N (wrong) or S (skip).  ESC jumps to the summary.
;  The summary screen lists every result and the measured numbers.
;
;  Standalone: does not include any Wyrmhold source.  ca65, loads at $0800.
;______________________________________________________________________________
        .PSC02

        .SEGMENT "TEA"
        .ORG    $0800

;----------------------------------------------------------------
; System
;----------------------------------------------------------------
BOOT            = $0100
DO_FARCALL      = $FFF0
farfunct        = $32
SETPAGE         = $FFF6         ; A=task, X=CPU bank, Y=physical page
PC6502_ACT_TASK = $EFE0         ; write 0=normal task, 1=driver task
SHOWCRSR        = $0649
CURCOLOR        = $064A

FC_CHROUT       = 19
FC_CHRIN        = 20            ; non-blocking, $FF = no key
FC_LOCATE       = 37            ; X=col, Y=row
FC_SCNCLR       = 38
FC_RTCREAD      = 51            ; X=register, returns Y
FC_SETMODE      = 57            ; A=0 40 col, 1 80 col (text mode, clears)

PPI_BASE        = $E230
ppiPortB        = PPI_BASE+1
ppiPortC        = PPI_BASE+2
ppiControl      = PPI_BASE+3

;----------------------------------------------------------------
; Video card (VIDEO_PROGRAMMERS_REFERENCE.md).  Physical pages:
;   $F8 registers/palette/sprite table  $F9 text page 1 chars+colors
;   $FA text page 2   $FB multicolor 2nd color pair   $FC sprite patterns
;----------------------------------------------------------------
PG_REGS         = $F8
PG_TEXT1        = $F9
PG_TEXT2        = $FA
PG_MC2          = $FB
PG_PAT          = $FC
WIN             = $A000         ; CPU bank A window
WINB            = $B000         ; CPU bank B window
WIN_COLOR       = $A800         ; color bytes when bank A = text page

R_SCAN          = $00
R_PAGE          = $01
R_CGADDR        = $02
R_CGDATA        = $03
R_DEVCMD        = $04
R_TEXT          = $05
R_LORES         = $06
R_HIRES         = $08
R_80COL         = $0A
R_MIXED         = $0B
R_MULTI         = $0E
R_PALSEL        = $10
R_SCXL          = $11
R_SCXH          = $12
R_SCY           = $13
R_MASK          = $14
R_SPRBASE       = $15
R_SPRON         = $16
R_HOLD          = $17
PALTAB          = WIN+$100
SPRTAB          = WIN+$200
ON              = $01
OFF             = $02

; test glyphs (multicolor format)
G_STRIPE        = $01           ; FG,FG2,BG,BG2 left to right
G_SOLID         = $80           ; all FG
G_CHECK         = $81           ; 2x2 FG / BG2 checker
G_WATER         = $90           ; $90-$97 water metatile cells

DEFAULT_FU      = 30            ; frame_wait units if the RTC can't be read

;----------------------------------------------------------------
; Zero page ($32 = farfunct is the system's)
;----------------------------------------------------------------
ptr             = $10
vptr            = $12
cptr            = $14
c2ptr           = $16
srcp            = $18
strp            = $1A
cbptr           = $1C
cnt             = $1E
tmp0            = $20
tmp1            = $21
tmp2            = $22
tmp3            = $23
rr              = $24
cc              = $25
nn              = $26
gg              = $27
ginc            = $28
col1            = $29
col2            = $2A
frm             = $2B
prow            = $2C
pcol            = $2D
keyv            = $2E

;----------------------------------------------------------------
; Results.  0 = not run, 1 = pass, 2 = fail, 3 = skipped
;----------------------------------------------------------------
T_TIMING        = 0
T_BLINK         = 1
T_MIXED         = 2
T_GLYPHS        = 3
T_MMU           = 4
T_PAL           = 5
T_FADE          = 6
T_SPRITES       = 7
T_SPRFLIP       = 8
T_SPRCOL        = 9
T_SCROLL        = 10
T_MASK          = 11
T_TEXTFIX       = 12
T_ANIM          = 13
T_PAGE2         = 14
T_SCANL         = 15
T_STEREO        = 16
T_ENV           = 17
T_CLOCK         = 18
T_JOY           = 19
NRES            = 20

RES_PASS        = 1
RES_FAIL        = 2
RES_SKIP        = 3

;----------------------------------------------------------------
; Macros
;----------------------------------------------------------------
        .MACRO  FARCALL func
        LDA     #func
        STA     farfunct
        JSR     DO_FARCALL
        .ENDMACRO

        .MACRO  SETW16  dst, value
        LDA     #<(value)
        STA     dst
        LDA     #>(value)
        STA     dst+1
        .ENDMACRO

; print a 0-terminated string at col,row in color.  '|' starts a new
; line at the same column.
        .MACRO  PRINTAT col, row, str, colr
        LDA     #colr
        STA     CURCOLOR
        LDX     #col
        LDY     #row
        JSR     locate_p
        LDA     #<str
        LDY     #>str
        JSR     print
        .ENDMACRO

; set a video register (the register page must be mapped: JSR regs)
        .MACRO  SETREG  reg, value
        LDA     #value
        STA     WIN+reg
        .ENDMACRO

;==============================================================================
; Entry
;==============================================================================
start:
        CLD
        LDA     #0
        STA     SHOWCRSR
        STA     abort
        LDX     #NRES-1
@clr:
        STA     res,X
        DEX
        BPL     @clr
        SETW16  frame_units, DEFAULT_FU
        JSR     psg_init
        LDA     #FC_SETMODE
        STA     farfunct
        LDA     #1
        JSR     DO_FARCALL      ; 80-column text, clear

        JSR     text_begin
        PRINTAT 2, 1, s_title, $0E
        PRINTAT 2, 3, s_welcome, $0F
        JSR     getkey_block

        JSR     group_timing
        JSR     group_glyphs
        JSR     group_palette
        JSR     group_sprites
        JSR     group_scroll
        JSR     group_anim
        JSR     group_sound
        JSR     group_joy

        JSR     summary
        JSR     restore_all
        JMP     BOOT

;==============================================================================
; Group 1: frame timing (RTC) and one-second blink
;==============================================================================
group_timing:
        LDX     #T_TIMING
        LDA     #2
        STA     nn
        LDA     #<s_i_timing
        LDY     #>s_i_timing
        JSR     group_intro
        BCC     @run
        RTS
@run:
        PRINTAT 2, 12, s_measuring, $0E
        JSR     calibrate
        BCS     @nortc
        LDA     #RES_PASS
        STA     res+T_TIMING
        BRA     @show
@nortc:
        LDA     #RES_FAIL
        STA     res+T_TIMING
@show:
        JSR     text_begin
        PRINTAT 2, 2, s_timing_hdr, $0E
        JSR     print_timing_info
        PRINTAT 2, 8, s_blink_q, $0F
        SETW16  cbptr, blink_cb
        LDA     #0
        STA     frm
        STA     tmp3            ; blink state
        JSR     ask
        STA     res+T_BLINK
        RTS

; print "units/frame N  units/s N  CPU ~N kHz" (or the no-RTC note) at the
; current cursor position
print_timing_info:
        LDA     #$0F
        STA     CURCOLOR
        LDX     #2
        LDY     #4
        JSR     locate_p
        LDA     res+T_TIMING
        CMP     #RES_PASS
        BEQ     @ok
        LDA     #<s_nortc
        LDY     #>s_nortc
        JMP     print
@ok:
        LDA     #<s_ufr
        LDY     #>s_ufr
        JSR     print
        LDA     frame_units
        LDY     frame_units+1
        JSR     print_u16
        LDA     #<s_ups
        LDY     #>s_ups
        JSR     print
        LDA     units_sec
        LDY     units_sec+1
        JSR     print_u16
        LDA     #<s_cpu
        LDY     #>s_cpu
        JSR     print
        LDA     cpu_khz
        LDY     cpu_khz+1
        JSR     print_u16
        LDA     #<s_khz
        LDY     #>s_khz
        JMP     print

; toggles a white block every 60 frames
blink_cb:
        INC     frm
        LDA     frm
        CMP     #60
        BNE     @done
        LDA     #0
        STA     frm
        LDA     tmp3
        EOR     #$F0
        STA     tmp3
        STA     CURCOLOR
        LDX     #38
        LDY     #14
        JSR     locate_p
        LDA     #<s_block
        LDY     #>s_block
        JSR     print
@done:
        RTS

;----------------------------------------------------------------
; calibrate - count dly_unit calls per RTC second, over 4 seconds.
;   OUT: C=0 ok: frame_units, units_sec, cpu_khz set.  C=1 no RTC.
;----------------------------------------------------------------
calibrate:
        JSR     rtc_sec
        STA     tmp0
        SETW16  cnt, 3000       ; timeout in blocks while finding an edge
@edge:
        JSR     block16
        JSR     rtc_sec
        CMP     tmp0
        BNE     @go
        LDA     cnt
        BNE     @dl
        DEC     cnt+1
@dl:
        DEC     cnt
        LDA     cnt
        ORA     cnt+1
        BNE     @edge
        SEC                     ; never ticked
        RTS
@go:
        STA     tmp0
        LDA     #0
        STA     n32
        STA     n32+1
        STA     n32+2
        STA     n32+3
        LDA     #4
        STA     tmp1            ; seconds to measure
@meas:
        JSR     block16
        CLC
        LDA     n32
        ADC     #16
        STA     n32
        BCC     @nc
        INC     n32+1
        BNE     @nc
        INC     n32+2
@nc:
        JSR     rtc_sec
        CMP     tmp0
        BEQ     @meas
        STA     tmp0
        DEC     tmp1
        BNE     @meas
; n32 = units in 4 seconds.  Keep a copy.
        LDX     #3
@cp:
        LDA     n32,X
        STA     u4s,X
        DEX
        BPL     @cp
; frame_units = units / 240 (4 s x 60 frames)
        SETW16  d16, 240
        JSR     div32_16
        LDA     n32
        STA     frame_units
        LDA     n32+1
        STA     frame_units+1
        ORA     frame_units
        BNE     @fu
        INC     frame_units     ; never 0
@fu:
; units_sec = units / 4
        LDX     #3
@cp2:
        LDA     u4s,X
        STA     n32,X
        DEX
        BPL     @cp2
        SETW16  d16, 4
        JSR     div32_16
        LDA     n32
        STA     units_sec
        STA     m1
        LDA     n32+1
        STA     units_sec+1
        STA     m1+1
; cpu_khz ~= units_sec * 1298 cycles / 1000
        SETW16  m2, 1298
        JSR     mul16
        SETW16  d16, 1000
        JSR     div32_16
        LDA     n32
        STA     cpu_khz
        LDA     n32+1
        STA     cpu_khz+1
        CLC
        RTS

; rtc_sec - RTC seconds register, read until two reads agree
rtc_sec:
        LDA     #8
        STA     rtry
@again:
        LDX     #0
        FARCALL FC_RTCREAD
        STY     tmp2
        LDX     #0
        FARCALL FC_RTCREAD
        CPY     tmp2
        BEQ     @ok
        DEC     rtry
        BNE     @again
@ok:
        TYA
        RTS

;==============================================================================
; Group 2: mixed text rows, 256 glyphs + four-color cells, two-bank MMU
;==============================================================================
group_glyphs:
        LDX     #T_MIXED
        LDA     #3
        STA     nn
        LDA     #<s_i_glyphs
        LDY     #>s_i_glyphs
        JSR     group_intro
        BCC     @run
        RTS
@run:
; --- automatic MMU test first (needs nothing on screen) ---
        JSR     mmu_test
; --- glyph definitions ---
        JSR     regs
        LDA     #2              ; barcodes for 2..31
@g1:
        PHA
        JSR     barcode_glyph
        PLA
        INC     A
        CMP     #32
        BNE     @g1
        LDA     #128            ; and 128..255
@g2:
        PHA
        JSR     barcode_glyph
        PLA
        INC     A
        BNE     @g2
        SETW16  srcp, gl_stripe
        LDA     #G_STRIPE
        JSR     defglyph
        JSR     vid_off
; --- screen ---
        JSR     mc_begin
        JSR     cells_on
; row 2: glyphs 128..207, row 4: 208..255, row 6: 2..31
        LDA     #1
        STA     ginc
        LDA     #$0F            ; FG white
        STA     col1
        LDA     #$10            ; BG2 blue
        STA     col2
        LDA     #2
        STA     rr
        LDA     #0
        STA     cc
        LDA     #80
        STA     nn
        LDA     #128
        STA     gg
        JSR     run_cells
        LDA     #4
        STA     rr
        LDA     #48
        STA     nn
        LDA     #208
        STA     gg
        JSR     run_cells
        LDA     #6
        STA     rr
        LDA     #30
        STA     nn
        LDA     #2
        STA     gg
        JSR     run_cells
; row 9-10: four-color stripes (yellow, red, green, blue)
        LDA     #0
        STA     ginc
        LDA     #$AE            ; BG bright green, FG yellow
        STA     col1
        LDA     #$9C            ; BG2 bright blue, FG2 bright red
        STA     col2
        LDA     #G_STRIPE
        STA     gg
        LDA     #20
        STA     nn
        LDA     #9
        STA     rr
        JSR     run_cells
        LDA     #10
        STA     rr
        JSR     run_cells
        JSR     vid_off
; --- questions ---
        JSR     qclear
        PRINTAT 1, 20, s_q_mixed, $0F
        LDA     #0
        STA     cbptr+1
        JSR     ask
        STA     res+T_MIXED
        JSR     qclear
        PRINTAT 1, 20, s_q_glyphs, $0F
        JSR     ask
        STA     res+T_GLYPHS
        RTS

;----------------------------------------------------------------
; mmu_test - map bank A = $F9 and bank B = $FB together, write the
; multicolor color2 row 0 through bank B, read it back through bank A
; = $FB.  Then make a FARCALL, note whether bank B is still mapped,
; re-map, and repeat on row 1.  Sets res+T_MMU and mmu_kept.
;----------------------------------------------------------------
mmu_test:
        LDA     #0
        STA     tmp3            ; error count
        JSR     cells_on
        LDY     #79
@w0:
        TYA
        EOR     #$5A
        STA     WINB,Y
        DEY
        BPL     @w0
        LDY     #PG_MC2         ; verify through the other bank
        JSR     map_a
        LDY     #79
@r0:
        TYA
        EOR     #$5A
        CMP     WIN,Y
        BEQ     @k0
        INC     tmp3
@k0:
        DEY
        BPL     @r0
        LDA     #0              ; task 0 WITHOUT restoring bank B (that is
        STA     PC6502_ACT_TASK ; what this test is about)
; a FARCALL (cursor positioning only; nothing visible)
        LDX     #0
        LDY     #0
        JSR     locate_p
; is bank B still $FB in task 1?  (read only - safe either way)
        LDA     #1
        STA     PC6502_ACT_TASK
        LDA     #1
        STA     mmu_kept
        LDY     #79
@r1:
        TYA
        EOR     #$5A
        CMP     WINB,Y
        BEQ     @k1
        LDA     #0
        STA     mmu_kept
@k1:
        DEY
        BPL     @r1
        JSR     vid_off
; re-map both banks and repeat on row 1 (offset 80)
        JSR     cells_on
        LDY     #79
@w2:
        TYA
        EOR     #$A5
        STA     WINB+80,Y
        DEY
        BPL     @w2
        LDY     #PG_MC2
        JSR     map_a
        LDY     #79
@r2:
        TYA
        EOR     #$A5
        CMP     WIN+80,Y
        BEQ     @k2
        INC     tmp3
@k2:
        DEY
        BPL     @r2
        JSR     vid_off
        LDA     #RES_PASS
        LDX     tmp3
        BEQ     @set
        LDA     #RES_FAIL
@set:
        STA     res+T_MMU
        RTS

; barcode_glyph - glyph A: row r is all FG if bit r of A is set, else BG2.
; register page must be mapped.
barcode_glyph:
        STA     WIN+R_CGADDR
        STA     tmp0
        LDX     #8
@r:
        LSR     tmp0
        LDA     #$00
        BCC     @z
        LDA     #$FF
@z:
        STA     WIN+R_CGDATA
        DEX
        BNE     @r
        RTS

;==============================================================================
; Group 3: custom palette and fade
;==============================================================================
group_palette:
        LDX     #T_PAL
        LDA     #2
        STA     nn
        LDA     #<s_i_palette
        LDY     #>s_i_palette
        JSR     group_intro
        BCC     @run
        RTS
@run:
        JSR     regs
        SETW16  srcp, gl_solid
        LDA     #G_SOLID
        JSR     defglyph
        JSR     vid_off
        JSR     mc_begin
; 16 bars, 5 cells wide, rows 2..15.  color byte = palette index (FG)
        JSR     cells_on
        LDA     #0
        STA     ginc
        LDA     #0
        STA     col2
        LDA     #G_SOLID
        STA     gg
        LDA     #5
        STA     nn
        LDA     #2
        STA     tmp1            ; row
@row:
        LDA     #0
        STA     tmp2            ; color index
@bar:
        LDA     tmp1
        STA     rr
        LDA     tmp2
        STA     col1
        ASL     A
        ASL     A
        CLC
        ADC     tmp2            ; index*5
        STA     cc
        JSR     run_cells
        INC     tmp2
        LDA     tmp2
        CMP     #16
        BNE     @bar
        INC     tmp1
        LDA     tmp1
        CMP     #16
        BNE     @row
        JSR     vid_off
; load the Wyrmhold palette while the built-in one is showing,
; check it reads back, then wait for a key and switch.
        LDA     #8
        STA     tmp3
        JSR     pal_scaled
        JSR     pal_check
        STA     pal_ok
        JSR     qclear
        PRINTAT 1, 20, s_q_pal1, $0F
        JSR     getkey_block
        JSR     regs
        SETREG  R_PALSEL, ON
        JSR     vid_off
        JSR     qclear
        PRINTAT 1, 20, s_q_pal2, $0F
        LDA     #0
        STA     cbptr+1
        JSR     ask
        STA     res+T_PAL
        LDA     pal_ok
        BNE     @fade
        LDA     #RES_FAIL       ; readback failed overrides
        STA     res+T_PAL
@fade:
        JSR     qclear
        PRINTAT 1, 20, s_q_fade, $0F
        LDA     #0
        STA     frm
        SETW16  cbptr, fade_cb
        JSR     ask
        STA     res+T_FADE
        LDA     #8
        STA     tmp3
        JSR     pal_scaled
        JSR     regs
        SETREG  R_PALSEL, OFF
        JMP     vid_off

; fade_cb - every 4 frames step a 32-phase cycle: fade out, hold black,
; fade in, hold.
fade_cb:
        INC     frm
        LDA     frm
        AND     #3
        BNE     @done
        LDA     frm
        LSR     A
        LSR     A
        AND     #31
        CMP     #8
        BCS     @a
        EOR     #$FF            ; 0..7 -> 8..1
        CLC
        ADC     #9
        BRA     @set
@a:
        CMP     #12
        BCS     @b
        LDA     #0
        BRA     @set
@b:
        CMP     #20
        BCS     @c
        SEC
        SBC     #11             ; 12..19 -> 1..8
        BRA     @set
@c:
        LDA     #8
@set:
        STA     tmp3
        JSR     pal_scaled
@done:
        RTS

; pal_scaled - write pal_wyrm * tmp3/8 to the palette table (tmp3 = 0..8)
pal_scaled:
        JSR     regs
        LDX     #0
@l:
        LDA     pal_wyrm,X
        STA     tmp0
        LDA     #0
        STA     tmp1
        STA     tmp2
        LDY     tmp3
        BEQ     @sh
@m:
        CLC
        LDA     tmp1
        ADC     tmp0
        STA     tmp1
        BCC     @nc
        INC     tmp2
@nc:
        DEY
        BNE     @m
@sh:
        LSR     tmp2
        ROR     tmp1
        LSR     tmp2
        ROR     tmp1
        LSR     tmp2
        ROR     tmp1
        LDA     tmp1
        STA     PALTAB,X
        INX
        CPX     #48
        BNE     @l
        JMP     vid_off

; pal_check - A=1 if the palette table reads back as pal_wyrm
pal_check:
        JSR     regs
        LDX     #47
@l:
        LDA     PALTAB,X
        CMP     pal_wyrm,X
        BNE     @bad
        DEX
        BPL     @l
        JSR     vid_off
        LDA     #1
        RTS
@bad:
        JSR     vid_off
        LDA     #0
        RTS

;==============================================================================
; Group 4: sprites
;==============================================================================
group_sprites:
        LDX     #T_SPRITES
        LDA     #3
        STA     nn
        LDA     #<s_i_sprites
        LDY     #>s_i_sprites
        JSR     group_intro
        BCC     @run
        RTS
@run:
        JSR     regs
        SETW16  srcp, gl_check
        LDA     #G_CHECK
        JSR     defglyph
        JSR     vid_off
        LDA     #8
        STA     tmp3
        JSR     pal_scaled
        JSR     mc_begin
; grass checker background: FG 9 grass, BG2 2 pine
        LDA     #$09
        STA     col1
        LDA     #$20
        STA     col2
        JSR     fill_tiles
; sprite patterns 0,1 -> VRAM $4000
        LDY     #PG_PAT
        JSR     map_a
        LDX     #0
@cp:
        LDA     spr_data,X
        STA     WIN,X
        INX
        BNE     @cp
        JSR     vid_off
; registers: palette, clear table, base, static sprites
        JSR     regs
        SETREG  R_PALSEL, ON
        LDX     #0
        LDA     #0
@z:
        STA     SPRTAB,X
        INX
        BNE     @z
        SETREG  R_SPRBASE, $40
        SETREG  R_HOLD, ON
; 1: orc mirrored     2: orc, color offset cycles     3: hero double
; 4: hero upside down 5: orc plain (reference)
        LDX     #1
        SETW16  sx, 100
        SETW16  sy, 24
        LDA     #1
        STA     spat
        LDA     #$03
        STA     sflags
        JSR     spr_set
        LDX     #2
        SETW16  sx, 140
        LDA     #$01
        STA     sflags
        JSR     spr_set
        LDX     #5
        SETW16  sx, 60
        JSR     spr_set
        LDX     #3
        SETW16  sx, 200
        SETW16  sy, 90
        LDA     #0
        STA     spat
        LDA     #$09
        STA     sflags
        JSR     spr_set
        LDX     #4
        SETW16  sx, 260
        SETW16  sy, 100
        LDA     #$05
        STA     sflags
        JSR     spr_set
        SETREG  R_HOLD, OFF
        SETREG  R_SPRON, ON
        JSR     vid_off
        SETW16  herox, $FFF0    ; -16
        LDA     #0
        STA     frm
        SETW16  cbptr, sprite_cb
        JSR     qclear
        PRINTAT 1, 20, s_q_spr1, $0F
        JSR     ask
        STA     res+T_SPRITES
        JSR     qclear
        PRINTAT 1, 20, s_q_spr2, $0F
        JSR     ask
        STA     res+T_SPRFLIP
        JSR     qclear
        PRINTAT 1, 20, s_q_spr3, $0F
        JSR     ask
        STA     res+T_SPRCOL
        JSR     regs
        SETREG  R_SPRON, OFF
        SETREG  R_PALSEL, OFF
        JMP     vid_off

; sprite_cb - hero (sprite 0) walks right; sprite 2 cycles color offset
sprite_cb:
        JSR     regs
        SETREG  R_HOLD, ON
        INC     herox
        BNE     @n
        INC     herox+1
@n:
        LDA     herox+1
        CMP     #>320
        BNE     @ok
        LDA     herox
        CMP     #<320
        BNE     @ok
        SETW16  herox, $FFF0
@ok:
        LDA     herox
        STA     sx
        LDA     herox+1
        STA     sx+1
        SETW16  sy, 64
        LDA     #0
        STA     spat
        LDA     #$01
        STA     sflags
        LDX     #0
        JSR     spr_set
; sprite 2 flags = (offset << 4) | shown, offset = frm / 16
        INC     frm
        LDA     frm
        AND     #$F0
        ORA     #$01
        STA     SPRTAB+2*8+5
        SETREG  R_HOLD, OFF
        JMP     vid_off

; spr_set - write sprite X from sx, sy, spat, sflags.  Registers mapped.
spr_set:
        TXA
        ASL     A
        ASL     A
        ASL     A
        TAX
        LDA     sx
        STA     SPRTAB,X
        LDA     sx+1
        STA     SPRTAB+1,X
        LDA     sy
        STA     SPRTAB+2,X
        LDA     sy+1
        STA     SPRTAB+3,X
        LDA     spat
        STA     SPRTAB+4,X
        LDA     sflags
        STA     SPRTAB+5,X
        LDA     #0
        STA     SPRTAB+6,X
        STA     SPRTAB+7,X
        RTS

;==============================================================================
; Group 5: hardware scroll and edge mask
;==============================================================================
group_scroll:
        LDX     #T_SCROLL
        LDA     #3
        STA     nn
        LDA     #<s_i_scroll
        LDY     #>s_i_scroll
        JSR     group_intro
        BCC     @run
        RTS
@run:
        JSR     regs
        SETW16  srcp, gl_check
        LDA     #G_CHECK
        JSR     defglyph
        SETW16  srcp, gl_solid
        LDA     #G_SOLID
        JSR     defglyph
        JSR     vid_off
        JSR     mc_begin
; diagonal color bands, white row 0 and white column 0 as wrap markers
        JSR     cells_on
        LDA     #0
        STA     rr
@row:
        LDX     rr
        LDA     row80lo,X
        STA     vptr
        STA     cptr
        STA     c2ptr
        LDA     row80hi,X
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
        LDY     #0
@col:
        LDA     rr
        BEQ     @white
        CPY     #0
        BEQ     @white
        LDA     #G_CHECK
        STA     (vptr),Y
        TYA
        LSR     A
        LSR     A
        STA     tmp0
        LDA     rr
        LSR     A
        CLC
        ADC     tmp0
        AND     #7
        ORA     #8              ; bright colors 8..15
        STA     (cptr),Y
        LDA     #0
        STA     (c2ptr),Y
        BRA     @next
@white:
        LDA     #G_SOLID
        STA     (vptr),Y
        LDA     #$0F
        STA     (cptr),Y
        LDA     #0
        STA     (c2ptr),Y
@next:
        INY
        CPY     #80
        BNE     @col
        INC     rr
        LDA     rr
        CMP     #20
        BEQ     @rowd
        JMP     @row
@rowd:
        JSR     vid_off
; mask: hide left column and top row, fill with palette 4 (red)
        JSR     regs
        SETREG  R_MASK, $43
        JSR     vid_off
        LDA     #0
        STA     smode
        STA     scy
        STA     scx
        STA     scx+1
        SETW16  cbptr, scroll_cb
        JSR     qclear
        PRINTAT 1, 20, s_q_scr1, $0F
        JSR     ask
        STA     res+T_SCROLL
        JSR     qclear
        PRINTAT 1, 20, s_q_scr2, $0F
        JSR     ask
        STA     res+T_MASK
        JSR     qclear
        PRINTAT 1, 20, s_q_scr3, $0F
        JSR     ask
        STA     res+T_TEXTFIX
        JSR     regs
        LDA     #0
        STA     WIN+R_SCXL
        STA     WIN+R_SCXH
        STA     WIN+R_SCY
        STA     WIN+R_MASK
        JMP     vid_off

; scroll_cb - 320 frames of X scroll (one full wrap), then 160 frames of Y
scroll_cb:
        JSR     regs
        LDA     smode
        BNE     @y
        INC     scx
        BNE     @n
        INC     scx+1
@n:
        LDA     scx+1
        CMP     #>320
        BNE     @wx
        LDA     scx
        CMP     #<320
        BNE     @wx
        LDA     #0
        STA     scx
        STA     scx+1
        LDA     #1
        STA     smode
@wx:
        LDA     scx
        STA     WIN+R_SCXL
        LDA     scx+1
        STA     WIN+R_SCXH
        JMP     vid_off
@y:
        INC     scy
        LDA     scy
        CMP     #160
        BNE     @wy
        LDA     #0
        STA     scy
        STA     smode
@wy:
        LDA     scy
        STA     WIN+R_SCY
        JMP     vid_off

;==============================================================================
; Group 6: glyph animation, text page 2 flip, scanlines
;==============================================================================
group_anim:
        LDX     #T_ANIM
        LDA     #3
        STA     nn
        LDA     #<s_i_anim
        LDY     #>s_i_anim
        JSR     group_intro
        BCC     @run
        RTS
@run:
        LDA     #8
        STA     tmp3
        JSR     pal_scaled
        LDA     #0
        STA     wf
        JSR     water_upload
        JSR     mc_begin
; water metatile everywhere: cell (r,c) -> G_WATER + (r&1)*4 + (c&3)
; FG 11 foam, BG2 1 deep sea, FG2 3 shallows
        JSR     cells_on
        LDA     #0
        STA     rr
@row:
        LDX     rr
        LDA     row80lo,X
        STA     vptr
        STA     cptr
        STA     c2ptr
        LDA     row80hi,X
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
        LDA     rr
        AND     #1
        ASL     A
        ASL     A
        ORA     #G_WATER
        STA     tmp0
        LDY     #0
@col:
        TYA
        AND     #3
        ORA     tmp0
        STA     (vptr),Y
        LDA     #$0B
        STA     (cptr),Y
        LDA     #$13
        STA     (c2ptr),Y
        INY
        CPY     #80
        BNE     @col
        INC     rr
        LDA     rr
        CMP     #20
        BEQ     @rowd
        JMP     @row
@rowd:
        JSR     regs
        SETREG  R_PALSEL, ON
        JSR     vid_off
        LDA     #0
        STA     frm
        SETW16  cbptr, water_cb
        JSR     qclear
        PRINTAT 1, 20, s_q_anim, $0F
        JSR     ask
        STA     res+T_ANIM
; --- text page 2: fill white-on-blue, write a message, flip to it ---
        LDY     #PG_TEXT2
        JSR     map_a
        SETW16  ptr, WIN
        SETW16  cnt, 1920
        LDA     #' '
        JSR     memfill
        SETW16  ptr, WIN_COLOR
        SETW16  cnt, 1920
        LDA     #$1F
        JSR     memfill
        LDX     #0
@msg:
        LDA     s_page2,X
        BEQ     @msgd
        STA     WIN+10*80+20,X
        LDA     #$1E            ; yellow on blue
        STA     WIN_COLOR+10*80+20,X
        INX
        BNE     @msg
@msgd:
        JSR     regs
        SETREG  R_MULTI, OFF
        SETREG  R_MIXED, OFF
        SETREG  R_TEXT, ON
        LDA     #2
        STA     WIN+R_PAGE
        JSR     vid_off
        JSR     getkey_block
        JSR     regs
        SETREG  R_TEXT, OFF
        SETREG  R_MIXED, ON
        SETREG  R_MULTI, ON
        SETREG  R_PAGE, ON
        JSR     vid_off
        JSR     qclear
        PRINTAT 1, 20, s_q_page2, $0F
        JSR     ask
        STA     res+T_PAGE2
; --- scanline emulation on while asking, off after ---
        JSR     regs
        SETREG  R_SCAN, ON
        JSR     vid_off
        JSR     qclear
        PRINTAT 1, 20, s_q_scan, $0F
        JSR     ask
        STA     res+T_SCANL
        JSR     regs
        SETREG  R_SCAN, OFF
        SETREG  R_PALSEL, OFF
        JMP     vid_off

; water_cb - advance the ripple one pixel every 6 frames
water_cb:
        INC     frm
        LDA     frm
        CMP     #6
        BNE     @done
        LDA     #0
        STA     frm
        LDA     wf
        INC     A
        AND     #15
        STA     wf
        JMP     water_upload
@done:
        RTS

; water_upload - load frame wf (64 bytes) into glyphs G_WATER..G_WATER+7
water_upload:
        LDA     wf
        STA     srcp            ; srcp = water_frames + wf*64
        LDA     #0
        STA     srcp+1
        LDX     #6
@sh:
        ASL     srcp
        ROL     srcp+1
        DEX
        BNE     @sh
        CLC
        LDA     srcp
        ADC     #<water_frames
        STA     srcp
        LDA     srcp+1
        ADC     #>water_frames
        STA     srcp+1
        JSR     regs
        LDA     #G_WATER
        STA     WIN+R_CGADDR
        LDY     #0
@l:
        LDA     (srcp),Y
        STA     WIN+R_CGDATA
        INY
        CPY     #64
        BNE     @l
        JMP     vid_off

;==============================================================================
; Group 7: PSG stereo, envelope + noise, clock (tuner)
;==============================================================================
group_sound:
        LDX     #T_STEREO
        LDA     #3
        STA     nn
        LDA     #<s_i_sound
        LDY     #>s_i_sound
        JSR     group_intro
        BCC     @run
        RTS
@run:
; --- stereo: cycle A, C, B every 90 frames ---
        JSR     text_begin
        PRINTAT 2, 2, s_q_stereo, $0F
        LDA     #89
        STA     frm
        LDA     #$FF
        STA     sndph
        SETW16  cbptr, stereo_cb
        JSR     ask
        STA     res+T_STEREO
        JSR     psg_silence
; --- envelope pluck, then noise burst ---
        JSR     text_begin
        PRINTAT 2, 2, s_q_env, $0F
        LDA     #89
        STA     frm
        LDA     #0
        STA     sndph
        SETW16  cbptr, env_cb
        JSR     ask
        STA     res+T_ENV
        JSR     psg_silence
        LDA     abort
        BNE     @skipclk
; --- clock: tune channel B to 440 Hz with a tuner ---
        JSR     tune_test
        JSR     psg_silence
        RTS
@skipclk:
        LDA     #RES_SKIP
        STA     res+T_CLOCK
        RTS

; stereo_cb - every 90 frames: next of A (right), C (left), B (center)
stereo_cb:
        INC     frm
        LDA     frm
        CMP     #90
        BEQ     @go
        RTS
@go:
        LDA     #0
        STA     frm
        INC     sndph
        LDA     sndph
        CMP     #3
        BCC     @ph
        LDA     #0
        STA     sndph
@ph:
        JSR     psg_silence
        LDX     sndph
        LDA     st_chan,X       ; 0=A 2=C 1=B
        STA     tmp3
        ASL     A               ; tone period registers
        STA     tmp2
        LDY     #<300
        JSR     psgwr_a2        ; reg tmp2, value Y
        INC     tmp2
        LDY     #>300
        JSR     psgwr_a2
        LDX     tmp3
        LDA     #7
        LDY     st_mix,X
        JSR     psgwr
        LDA     tmp3
        CLC
        ADC     #8
        LDY     #12
        JSR     psgwr
        LDX     sndph
        LDA     st_lbl_lo,X
        LDY     st_lbl_hi,X
        PHA
        PHY
        LDA     #$0E
        STA     CURCOLOR
        LDX     #2
        LDY     #8
        JSR     locate_p
        PLY
        PLA
        JSR     print
@done:
        RTS

psgwr_a2:
        LDA     tmp2
        JMP     psgwr

st_chan:
        .BYTE   0, 2, 1
st_mix:                         ; tone on only that channel (index = channel)
        .BYTE   %00111110, %00111101, %00111011
st_lbl_lo:
        .BYTE   <s_chA, <s_chC, <s_chB
st_lbl_hi:
        .BYTE   >s_chA, >s_chC, >s_chB

; env_cb - every 90 frames alternate an envelope pluck on B and a noise
; burst on C (both use the one hardware envelope)
env_cb:
        INC     frm
        LDA     frm
        CMP     #90
        BEQ     @go
        RTS
@go:
        LDA     #0
        STA     frm
        LDA     sndph
        EOR     #1
        STA     sndph
        LDA     #11             ; envelope period ~0.5 s at 2.1 MHz
        LDY     #$04
        JSR     psgwr
        LDA     #12
        LDY     #$10
        JSR     psgwr
        LDA     sndph
        BEQ     @noise
; pluck: B at period 300, follows the envelope
        LDA     #2
        LDY     #<300
        JSR     psgwr
        LDA     #3
        LDY     #>300
        JSR     psgwr
        LDA     #10
        LDY     #0
        JSR     psgwr
        LDA     #7
        LDY     #%00111101      ; tone B only
        JSR     psgwr
        LDA     #9
        LDY     #$10
        JSR     psgwr
        BRA     @trig
@noise:
        LDA     #6
        LDY     #15
        JSR     psgwr
        LDA     #9
        LDY     #0
        JSR     psgwr
        LDA     #7
        LDY     #%00011111      ; noise C only
        JSR     psgwr
        LDA     #10
        LDY     #$10
        JSR     psgwr
@trig:
        LDA     #13
        LDY     #$09            ; decay once (writing restarts it)
        JSR     psgwr
@done:
        RTS

;----------------------------------------------------------------
; tune_test - hold a tone on B; + / - change the period by 1, > / < by
; 10.  Enter accepts (the clock is 16 * 440 * period), S skips.
;----------------------------------------------------------------
tune_test:
        JSR     text_begin
        PRINTAT 2, 2, s_q_tune, $0F
        SETW16  period, 300
        LDA     #7
        LDY     #%00111101
        JSR     psgwr
        LDA     #9
        LDY     #12
        JSR     psgwr
@show:
        LDA     #2
        LDY     period
        JSR     psgwr
        LDA     #3
        LDY     period+1
        JSR     psgwr
        LDA     #$0E
        STA     CURCOLOR
        LDX     #2
        LDY     #12
        JSR     locate_p
        LDA     #<s_period
        LDY     #>s_period
        JSR     print
        LDA     period
        LDY     period+1
        JSR     print_u16
        LDA     #<s_clockis
        LDY     #>s_clockis
        JSR     print
        JSR     calc_clock
        JSR     print_u32
        LDA     #<s_hz
        LDY     #>s_hz
        JSR     print
@key:
        JSR     getkey_block
        JSR     upcase
        CMP     #'+'
        BEQ     @up1
        CMP     #'='
        BEQ     @up1
        CMP     #'-'
        BEQ     @dn1
        CMP     #'>'
        BEQ     @up10
        CMP     #'.'
        BEQ     @up10
        CMP     #'<'
        BEQ     @dn10
        CMP     #','
        BEQ     @dn10
        CMP     #13
        BEQ     @accept
        CMP     #'S'
        BEQ     @skip
        CMP     #27
        BEQ     @esc
        JMP     @key
; "+" raises the pitch, which means a SMALLER period
@up1:
        LDA     #1
        BRA     @sub
@up10:
        LDA     #10
@sub:
        STA     tmp0
        SEC
        LDA     period
        SBC     tmp0
        TAX
        LDA     period+1
        SBC     #0
        BCC     @again          ; would underflow
        STA     period+1
        STX     period
@again:
        JMP     @show
@dn1:
        LDA     #1
        BRA     @add
@dn10:
        LDA     #10
@add:
        STA     tmp0
        CLC
        ADC     period
        STA     period
        LDA     period+1
        ADC     #0
        CMP     #$10            ; keep within 12 bits
        BCS     @undo
        STA     period+1
        JMP     @show
@undo:
        SEC                     ; restore the low byte
        LDA     period
        SBC     tmp0
        STA     period
        JMP     @show
@accept:
        LDA     #RES_PASS
        STA     res+T_CLOCK
        LDA     #1
        STA     clk_done
        RTS
@skip:
        LDA     #RES_SKIP
        STA     res+T_CLOCK
        RTS
@esc:
        LDA     #1
        STA     abort
        BRA     @skip

; calc_clock - n32 = 7040 * period (16 * 440 Hz * period)
calc_clock:
        LDA     period
        STA     m1
        LDA     period+1
        STA     m1+1
        SETW16  m2, 7040
        JMP     mul16

;==============================================================================
; Group 8: joysticks
;==============================================================================
group_joy:
        LDX     #T_JOY
        LDA     #1
        STA     nn
        LDA     #<s_i_joy
        LDY     #>s_i_joy
        JSR     group_intro
        BCC     @run
        RTS
@run:
        JSR     text_begin
        PRINTAT 2, 2, s_q_joy, $0F
        LDA     #14
        JSR     psgrd
        STY     joy_idle
        LDA     #15
        JSR     psgrd
        STY     joy_idle+1
        PRINTAT 2, 8, s_joyidle, $07
        LDA     joy_idle
        JSR     print_hex
        LDA     #' '
        JSR     putc
        LDA     joy_idle+1
        JSR     print_hex
        SETW16  cbptr, joy_cb
        JSR     ask
        STA     res+T_JOY
        RTS

; joy_cb - show both sticks: raw hex then U D L R A B lit when pressed
joy_cb:
        LDA     #0
        STA     tmp3            ; stick 0
@stick:
        LDA     tmp3
        CLC
        ADC     #14
        JSR     psgrd
        STY     tmp1
        LDA     #$0F
        STA     CURCOLOR
        LDX     #2
        LDA     tmp3
        CLC
        ADC     #10
        TAY
        JSR     locate_p
        LDA     tmp3
        BNE     @s2
        LDA     #<s_joy1
        LDY     #>s_joy1
        BRA     @p
@s2:
        LDA     #<s_joy2
        LDY     #>s_joy2
@p:
        JSR     print
        LDA     tmp1
        JSR     print_hex
        LDA     #' '
        JSR     putc
        LDA     tmp1
        EOR     #$FF            ; 1 = pressed
        STA     tmp1
        LDX     #0
@bit:
        PHX
        LSR     tmp1
        LDA     #$08            ; dark grey = not pressed
        BCC     @c
        LDA     #$0A            ; bright green = pressed
@c:
        STA     CURCOLOR
        LDA     #' '
        JSR     putc
        PLX
        PHX
        LDA     joy_letters,X
        JSR     putc
        PLX
        INX
        CPX     #6
        BNE     @bit
        INC     tmp3
        LDA     tmp3
        CMP     #2
        BEQ     @end
        JMP     @stick
@end:
        RTS

joy_letters:
        .BYTE   "UDLRAB"

;==============================================================================
; Summary
;==============================================================================
summary:
        JSR     text_begin
        PRINTAT 2, 0, s_sum_hdr, $0E
        LDA     #0
        STA     tmp3            ; result index
@line:
        LDA     #$0F
        STA     CURCOLOR
        LDX     #2
        LDA     tmp3
        CLC
        ADC     #2
        TAY
        JSR     locate_p
        LDX     tmp3
        LDA     name_lo,X
        LDY     name_hi,X
        JSR     print
; result word
        LDX     tmp3
        LDA     res,X
        TAX
        LDA     res_col,X
        STA     CURCOLOR
        LDA     res_lo,X
        LDY     res_hi,X
        JSR     print
        LDA     #$07
        STA     CURCOLOR
        JSR     extra_info
        INC     tmp3
        LDA     tmp3
        CMP     #NRES
        BEQ     @foot
        JMP     @line
@foot:
        PRINTAT 2, 23, s_sum_foot, $0E
        JMP     getkey_block

; extra_info - measured values after selected results (index in tmp3)
extra_info:
        LDA     tmp3
        CMP     #T_TIMING
        BNE     :+
        JMP     ex_timing
:       CMP     #T_MMU
        BNE     :+
        JMP     ex_mmu
:       CMP     #T_PAL
        BNE     :+
        JMP     ex_pal
:       CMP     #T_CLOCK
        BNE     :+
        JMP     ex_clock
:       CMP     #T_JOY
        BNE     :+
        JMP     ex_joy
:       RTS

ex_timing:
        LDA     res+T_TIMING
        CMP     #RES_PASS
        BNE     @ret
        LDA     #<s_ufr
        LDY     #>s_ufr
        JSR     print
        LDA     frame_units
        LDY     frame_units+1
        JSR     print_u16
        LDA     #<s_ups
        LDY     #>s_ups
        JSR     print
        LDA     units_sec
        LDY     units_sec+1
        JSR     print_u16
        LDA     #<s_cpu
        LDY     #>s_cpu
        JSR     print
        LDA     cpu_khz
        LDY     cpu_khz+1
        JSR     print_u16
        LDA     #<s_khz
        LDY     #>s_khz
        JMP     print
@ret:
        RTS

ex_mmu:
        LDA     res+T_MMU
        BEQ     @ret
        CMP     #RES_SKIP
        BEQ     @ret
        LDA     #<s_bkept
        LDY     #>s_bkept
        LDX     mmu_kept
        BNE     @p
        LDA     #<s_bchg
        LDY     #>s_bchg
@p:
        JMP     print
@ret:
        RTS

ex_pal:
        LDA     res+T_PAL
        BEQ     @ret
        CMP     #RES_SKIP
        BEQ     @ret
        LDA     #<s_rbok
        LDY     #>s_rbok
        LDX     pal_ok
        BNE     @p
        LDA     #<s_rbbad
        LDY     #>s_rbbad
@p:
        JMP     print
@ret:
        RTS

ex_clock:
        LDA     clk_done
        BEQ     @ret
        LDA     #<s_period
        LDY     #>s_period
        JSR     print
        LDA     period
        LDY     period+1
        JSR     print_u16
        LDA     #<s_clockis
        LDY     #>s_clockis
        JSR     print
        JSR     calc_clock
        JSR     print_u32
        LDA     #<s_hz
        LDY     #>s_hz
        JMP     print
@ret:
        RTS

ex_joy:
        LDA     res+T_JOY
        BEQ     @ret
        CMP     #RES_SKIP
        BEQ     @ret
        LDA     #<s_idle
        LDY     #>s_idle
        JSR     print
        LDA     joy_idle
        JSR     print_hex
        LDA     #' '
        JSR     putc
        LDA     joy_idle+1
        JMP     print_hex
@ret:
        RTS

;==============================================================================
; Framework
;==============================================================================

;----------------------------------------------------------------
; group_intro - text-mode explanation page for a group.
;   IN : A/Y = intro string, X = first result slot, nn = slot count
;   OUT: C=0 run the group.  C=1 skipped (slots marked skip).
;   ESC sets abort; once aborted every later group skips silently.
;----------------------------------------------------------------
group_intro:
        STX     tmp3
        PHA
        PHY
        LDA     #0
        STA     cbptr+1         ; no callback unless the group sets one
        LDA     abort
        BNE     @skipp
        JSR     text_begin
        PLY
        PLA
        STA     strp
        STY     strp+1
        LDA     #$0F
        STA     CURCOLOR
        LDX     #2
        LDY     #2
        JSR     locate_p
        LDA     strp
        LDY     strp+1
        JSR     print
        PRINTAT 2, 21, s_intro_keys, $0E
@k:
        JSR     getkey_block
        JSR     upcase
        CMP     #27
        BEQ     @esc
        CMP     #'S'
        BEQ     @skip
        CLC
        RTS
@esc:
        LDA     #1
        STA     abort
        BRA     @skip
@skipp:
        PLY
        PLA
@skip:
        LDX     tmp3
        LDY     nn
        LDA     #RES_SKIP
@m:
        STA     res,X
        INX
        DEY
        BNE     @m
        JSR     psg_silence
        SEC
        RTS

;----------------------------------------------------------------
; ask - run the frame callback (cbptr, if its high byte is non-zero)
; once per frame until Y, N, S or ESC.  Returns A = RES_*.
;----------------------------------------------------------------
ask:
        LDA     abort
        BEQ     @loop
        LDA     #RES_SKIP
        RTS
@loop:
        LDA     cbptr+1
        BEQ     @nocb
        JSR     callcb
@nocb:
        JSR     frame_wait
        JSR     getkey
        BEQ     @loop
        JSR     upcase
        CMP     #'Y'
        BEQ     @y
        CMP     #'N'
        BEQ     @n
        CMP     #'S'
        BEQ     @s
        CMP     #27
        BNE     @loop
        LDA     #1
        STA     abort
@s:
        LDA     #RES_SKIP
        RTS
@y:
        LDA     #RES_PASS
        RTS
@n:
        LDA     #RES_FAIL
        RTS

callcb:
        JMP     (cbptr)

;----------------------------------------------------------------
; Timing
;----------------------------------------------------------------
; dly_unit - about 1293 cycles.  Trashes Y.
dly_unit:
        LDY     #0
@u:
        DEY
        BNE     @u
        RTS

; block16 - 16 units.  Trashes X, Y.
block16:
        LDX     #16
@b:
        JSR     dly_unit
        DEX
        BNE     @b
        RTS

; frame_wait - frame_units units (one 60 Hz frame once calibrated)
frame_wait:
        LDA     frame_units
        STA     cnt
        LDA     frame_units+1
        STA     cnt+1
@l:
        JSR     dly_unit
        LDA     cnt
        BNE     @d
        DEC     cnt+1
@d:
        DEC     cnt
        LDA     cnt
        ORA     cnt+1
        BNE     @l
        RTS

;----------------------------------------------------------------
; MMU / video helpers
;----------------------------------------------------------------
; map_a / map_b - map physical page Y into CPU bank A / B of task 1 and
; make task 1 active.  Trashes A, X.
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

; regs - register / palette / sprite-table page into bank A
regs:
        PHY
        LDY     #PG_REGS
        JSR     map_a
        PLY
        RTS

; cells_on - bank A = text page 1 (glyphs, colors), bank B = color2
cells_on:
        LDY     #PG_TEXT1
        JSR     map_a
        LDY     #PG_MC2
        JMP     map_b

; vid_off - put task 1 bank B back on text page 1 and return to task 0.
; The firmware's console output (FARCALL 19, cursor paint, scroll) writes
; through task 1 bank B and assumes it maps text page 1; only SETMODE and
; SCNCLR set it.  Leaving bank B on $FB sends all FARCALL text into the
; multicolor second-color bytes (invisible).  Keeps X and Y.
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

; defglyph - glyph A from 8 bytes at srcp.  Registers mapped.
defglyph:
        STA     WIN+R_CGADDR
        LDY     #0
@l:
        LDA     (srcp),Y
        STA     WIN+R_CGDATA
        INY
        CPY     #8
        BNE     @l
        RTS

; memfill - fill cnt bytes from ptr with A (cnt may be > 256)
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

;----------------------------------------------------------------
; run_cells - nn cells on row rr from column cc: glyph gg (+ginc per
; cell), color col1, second color col2.  Banks via cells_on.
;----------------------------------------------------------------
run_cells:
        LDX     rr
        CLC
        LDA     row80lo,X
        ADC     cc
        STA     vptr
        STA     cptr
        STA     c2ptr
        LDA     row80hi,X
        ADC     #0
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
        LDA     gg
        STA     tmp0
        LDY     #0
@l:
        LDA     tmp0
        STA     (vptr),Y
        LDA     col1
        STA     (cptr),Y
        LDA     col2
        STA     (c2ptr),Y
        CLC
        LDA     tmp0
        ADC     ginc
        STA     tmp0
        INY
        CPY     nn
        BNE     @l
        RTS

; fill_tiles - rows 0..19 with G_CHECK, col1, col2
fill_tiles:
        JSR     cells_on
        LDA     #0
        STA     ginc
        STA     cc
        LDA     #80
        STA     nn
        LDA     #G_CHECK
        STA     gg
        LDA     #0
        STA     rr
@r:
        JSR     run_cells
        INC     rr
        LDA     rr
        CMP     #20
        BNE     @r
        JMP     vid_off

;----------------------------------------------------------------
; text_begin - text mode page 1, everything else off, clear screen
;----------------------------------------------------------------
text_begin:
        JSR     regs
        SETREG  R_SPRON, OFF
        SETREG  R_MULTI, OFF
        SETREG  R_MIXED, OFF
        SETREG  R_LORES, OFF
        SETREG  R_HIRES, OFF
        SETREG  R_80COL, ON
        SETREG  R_PAGE, ON
        SETREG  R_TEXT, ON
        JSR     vid_off
        LDA     #$0F
        STA     CURCOLOR
        FARCALL FC_SCNCLR
        RTS

;----------------------------------------------------------------
; mc_begin - clear page 1 (glyph space, white-on-black text rows),
; clear the second colors, then Multicolor 80 + Mixed, page 1.
; Space is blank in multicolor too (all pixels BG2 = black).
;----------------------------------------------------------------
mc_begin:
        LDA     #$0F
        STA     CURCOLOR
        FARCALL FC_SCNCLR
        JSR     cells_on
        SETW16  ptr, WINB
        SETW16  cnt, 1920
        LDA     #0
        JSR     memfill
        JSR     regs
        SETREG  R_TEXT, OFF
        SETREG  R_LORES, OFF
        SETREG  R_HIRES, OFF
        SETREG  R_80COL, ON
        SETREG  R_MIXED, ON
        SETREG  R_PAGE, ON
        SETREG  R_MULTI, ON
        JMP     vid_off

; qclear - blank text rows 20..23 directly in VRAM
qclear:
        JSR     cells_on
        SETW16  ptr, WIN+20*80
        SETW16  cnt, 320
        LDA     #' '
        JSR     memfill
        SETW16  ptr, WIN_COLOR+20*80
        SETW16  cnt, 320
        LDA     #$0F
        JSR     memfill
        JMP     vid_off

;----------------------------------------------------------------
; restore_all - leave the card as DOS/65 expects it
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
        JSR     frame_wait
        PLX
        DEX
        BNE     @w
        LDA     #1
        STA     SHOWCRSR
        LDA     #FC_SETMODE
        STA     farfunct
        LDA     #1
        JMP     DO_FARCALL

;----------------------------------------------------------------
; Console text
;----------------------------------------------------------------
; locate_p - cursor to X=col, Y=row and remember them for '|'
locate_p:
        STX     pcol
        STY     prow
        FARCALL FC_LOCATE
        RTS

putc:
        PHA
        LDA     #FC_CHROUT
        STA     farfunct
        PLA
        JMP     DO_FARCALL

; print - A/Y = 0-terminated string.  '|' = next line, same column.
print:
        STA     strp
        STY     strp+1
        LDY     #0
@l:
        LDA     (strp),Y
        BEQ     @d
        CMP     #'|'
        BNE     @c
        PHY
        INC     prow
        LDX     pcol
        LDY     prow
        FARCALL FC_LOCATE
        PLY
        BRA     @n
@c:
        PHY
        JSR     putc
        PLY
@n:
        INY
        BNE     @l
        INC     strp+1
        BRA     @l
@d:
        RTS

getkey_block:
        JSR     getkey
        BEQ     getkey_block
        RTS

; getkey - A = key, or 0 (Z set) if none
getkey:
        FARCALL FC_CHRIN
        CMP     #$FF
        BNE     @got
        LDA     #0
@got:
        RTS

; upcase - a..z -> A..Z
upcase:
        CMP     #'a'
        BCC     @r
        CMP     #'z'+1
        BCS     @r
        AND     #$DF
@r:
        RTS

; print_hex - A as "$hh"
print_hex:
        PHA
        LDA     #'$'
        JSR     putc
        PLA
        PHA
        LSR     A
        LSR     A
        LSR     A
        LSR     A
        JSR     @nib
        PLA
        AND     #$0F
@nib:
        CMP     #10
        BCC     @dig
        ADC     #'A'-10-1       ; carry is set here
        JMP     putc
@dig:
        ADC     #'0'
        JMP     putc

; print_u16 - A/Y = value
print_u16:
        STA     n32
        STY     n32+1
        LDA     #0
        STA     n32+2
        STA     n32+3
; fall through
; print_u32 - n32 in decimal (destroys n32)
print_u32:
        LDA     #0
        STA     ndig
@div:
        JSR     div10
        PHA
        INC     ndig
        LDA     n32
        ORA     n32+1
        ORA     n32+2
        ORA     n32+3
        BNE     @div
@out:
        PLA
        CLC
        ADC     #'0'
        JSR     putc
        DEC     ndig
        BNE     @out
        RTS

; div10 - n32 /= 10, A = remainder
div10:
        LDX     #32
        LDA     #0
@l:
        ASL     n32
        ROL     n32+1
        ROL     n32+2
        ROL     n32+3
        ROL     A
        CMP     #10
        BCC     @s
        SBC     #10
        INC     n32
@s:
        DEX
        BNE     @l
        RTS

; div32_16 - n32 /= d16 (d16 < $8000), r16 = remainder
div32_16:
        LDA     #0
        STA     r16
        STA     r16+1
        LDX     #32
@l:
        ASL     n32
        ROL     n32+1
        ROL     n32+2
        ROL     n32+3
        ROL     r16
        ROL     r16+1
        SEC
        LDA     r16
        SBC     d16
        TAY
        LDA     r16+1
        SBC     d16+1
        BCC     @n
        STA     r16+1
        STY     r16
        INC     n32
@n:
        DEX
        BNE     @l
        RTS

; mul16 - n32 = m1 * m2 (m1 destroyed)
mul16:
        LDA     #0
        STA     n32+2
        STA     n32+3
        LDX     #16
@sh:
        LSR     m1+1
        ROR     m1
        BCC     @no
        CLC
        LDA     n32+2
        ADC     m2
        STA     n32+2
        LDA     n32+3
        ADC     m2+1
        STA     n32+3
@no:
        ROR     n32+3
        ROR     n32+2
        ROR     n32+1
        ROR     n32
        DEX
        BNE     @sh
        RTS

;----------------------------------------------------------------
; PSG (same access sequence as Wyrmhold's sound.asm, PPI at $E230)
;----------------------------------------------------------------
psg_init:
        LDA     #%10000000
        STA     ppiControl
        LDA     #%00010000
        STA     ppiPortC
        LDA     #$00
        STA     ppiPortB
        LDX     #0
@c:
        TXA
        LDY     #0
        PHX
        JSR     psgwr
        PLX
        INX
        CPX     #14
        BNE     @c
; fall through
psg_silence:
        LDA     #8
        LDY     #0
        JSR     psgwr
        LDA     #9
        LDY     #0
        JSR     psgwr
        LDA     #10
        LDY     #0
        JSR     psgwr
        LDA     #7
        LDY     #%00111111      ; all off; bits 6-7 = 0 keep joystick ports inputs
        JMP     psgwr

; psgwr - write Y to PSG register A (trashes A)
psgwr:
        STA     ppiPortB
        LDA     #%00011100      ; latch address
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        LDA     #%00010000      ; inactive
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        TYA
        STA     ppiPortB
        STA     ppiPortB
        STA     ppiPortB
        LDA     #%00010100      ; write
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        LDA     #%00010000      ; inactive
        STA     ppiPortC
        RTS

; psgrd - read PSG register A into Y (trashes A)
psgrd:
        STA     ppiPortB
        LDA     #%00011100
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        LDA     #%00010000
        STA     ppiPortC
        STA     ppiPortC
        LDA     #%10000010      ; port B input
        STA     ppiControl
        LDA     #%00011000      ; read
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        LDA     ppiPortB
        TAY
        LDA     #%10000000      ; port B output
        STA     ppiControl
        LDA     #%00010000
        STA     ppiPortC
        RTS

;==============================================================================
; Data
;==============================================================================
row80lo:
        .REPEAT 24, I
        .BYTE   <(I*80)
        .ENDREP
row80hi:
        .REPEAT 24, I
        .BYTE   >(I*80)
        .ENDREP

; multicolor glyph rows: 2 bits per pixel, bits 1-0 = leftmost pixel
; 11 = FG  10 = FG2  01 = BG  00 = BG2
gl_stripe:
        .BYTE   $1B,$1B,$1B,$1B,$1B,$1B,$1B,$1B
gl_solid:
        .BYTE   $FF,$FF,$FF,$FF,$FF,$FF,$FF,$FF
gl_check:
        .BYTE   $0F,$0F,$F0,$F0,$0F,$0F,$F0,$F0

res_lo:
        .BYTE   <s_r0, <s_r1, <s_r2, <s_r3
res_hi:
        .BYTE   >s_r0, >s_r1, >s_r2, >s_r3
res_col:
        .BYTE   $08, $0A, $0C, $07
s_r0:   .BYTE   " ---- ",0
s_r1:   .BYTE   " PASS ",0
s_r2:   .BYTE   " FAIL ",0
s_r3:   .BYTE   " skip ",0

name_lo:
        .BYTE   <n0,<n1,<n2,<n3,<n4,<n5,<n6,<n7,<n8,<n9
        .BYTE   <n10,<n11,<n12,<n13,<n14,<n15,<n16,<n17,<n18,<n19
name_hi:
        .BYTE   >n0,>n1,>n2,>n3,>n4,>n5,>n6,>n7,>n8,>n9
        .BYTE   >n10,>n11,>n12,>n13,>n14,>n15,>n16,>n17,>n18,>n19
n0:     .BYTE   " 1 Frame timing (RTC) ",0
n1:     .BYTE   " 2 One-second blink   ",0
n3:     .BYTE   " 4 256 glyphs+4 colors ",0
n2:     .BYTE   " 3 Mixed text rows    ",0
n4:     .BYTE   " 5 Two-bank MMU (auto)",0
n5:     .BYTE   " 6 Custom palette     ",0
n6:     .BYTE   " 7 Palette fade       ",0
n7:     .BYTE   " 8 Sprites shown+moving",0
n8:     .BYTE   " 9 Sprite flip/double ",0
n9:     .BYTE   "10 Sprite color offset",0
n10:    .BYTE   "11 Scroll X/Y + wrap  ",0
n11:    .BYTE   "12 Scroll edge mask   ",0
n12:    .BYTE   "13 Text rows stay put ",0
n13:    .BYTE   "14 Glyph animation    ",0
n14:    .BYTE   "15 Text page 2 flip   ",0
n15:    .BYTE   "16 Scanline register  ",0
n16:    .BYTE   "17 PSG stereo A/B/C   ",0
n17:    .BYTE   "18 PSG envelope+noise ",0
n18:    .BYTE   "19 PSG clock (tuner)  ",0
n19:    .BYTE   "20 Joysticks          ",0

s_title:
        .BYTE   "MCTEST - video, sound and joystick check for Wyrmhold",0
s_welcome:
        .BYTE   "This program checks the new video card and sound card features|"
        .BYTE   "before Wyrmhold starts using them.|"
        .BYTE   "|"
        .BYTE   "Each group begins with a page like this one explaining what to|"
        .BYTE   "look or listen for.  Then answer each question with:|"
        .BYTE   "|"
        .BYTE   "   Y  = yes, it looks or sounds right|"
        .BYTE   "   N  = no (please note what you saw instead)|"
        .BYTE   "   S  = skip this question|"
        .BYTE   "   ESC = stop testing and go to the summary|"
        .BYTE   "|"
        .BYTE   "The summary at the end lists every result and the measured numbers.|"
        .BYTE   "Please photograph it or copy it into HARDWARE_TESTS.md.|"
        .BYTE   "|"
        .BYTE   "Press any key to begin.",0
s_intro_keys:
        .BYTE   "Any key = start this group    S = skip group    ESC = summary",0

s_i_timing:
        .BYTE   "GROUP 1 - FRAME TIMING|"
        .BYTE   "|"
        .BYTE   "The video card has no frame signal, so games time themselves with a|"
        .BYTE   "delay loop.  This measures the loop against the real-time clock for|"
        .BYTE   "about 5 seconds (up to a minute if there is no RTC).|"
        .BYTE   "|"
        .BYTE   "Afterwards a white block blinks, changing once per 60 frames.  Compare|"
        .BYTE   "it with a watch: it should change about once per second.",0
s_measuring:
        .BYTE   "Measuring - please wait...",0
s_timing_hdr:
        .BYTE   "Frame timing result:",0
s_nortc:
        .BYTE   "The RTC seconds never changed - using a default delay.",0
s_ufr:  .BYTE   "units/frame ",0
s_ups:  .BYTE   "  units/s ",0
s_cpu:  .BYTE   "  CPU ~",0
s_khz:  .BYTE   " kHz",0
s_blink_q:
        .BYTE   "Does the block below change about once per second (Y/N)?",0
s_block:
        .BYTE   "    ",0

s_i_glyphs:
        .BYTE   "GROUP 2 - MULTICOLOR TILES AND GLYPHS|"
        .BYTE   "|"
        .BYTE   "The screen switches to 80-column multicolor tile mode with 4 text rows|"
        .BYTE   "at the bottom (mixed mode).  You will see:|"
        .BYTE   "|"
        .BYTE   " - three rows of 'bar code' columns: glyphs 128-207, 208-255 and 2-31.|"
        .BYTE   "   Each column is white/blue bands that count up in binary from left|"
        .BYTE   "   to right.  Letters or junk in place of bands means those glyph|"
        .BYTE   "   numbers can't be redefined.|"
        .BYTE   " - two rows of cells striped yellow, red, green, blue (4 colors/cell).|"
        .BYTE   "|"
        .BYTE   "A memory-mapping check also runs automatically.",0
s_q_mixed:
        .BYTE   "Q: Can you read these 4 text rows clearly under the tile area?  Y / N",0
s_q_glyphs:
        .BYTE   "Q: Are all 3 bar-code rows clean bands (no letters/junk), and each|"
        .BYTE   "   striped cell yellow, red, green, blue left to right?  Y / N",0

s_i_palette:
        .BYTE   "GROUP 3 - CUSTOM PALETTE|"
        .BYTE   "|"
        .BYTE   "16 color bars appear in the built-in palette (black, blue, green, cyan,|"
        .BYTE   "red ... white).  When you press a key they switch to the Wyrmhold|"
        .BYTE   "palette: navy-black, sea blue, pine, sky cyan, crimson, plum, brown,|"
        .BYTE   "stone, night, grass, meadow, foam, orange, skin, gold, cream.|"
        .BYTE   "|"
        .BYTE   "Then the palette fades to black and back, over and over.",0
s_q_pal1:
        .BYTE   "Built-in palette bars.  Press any key to switch to the custom palette.",0
s_q_pal2:
        .BYTE   "Q: Did the bars change to the earthier Wyrmhold colors listed?  Y / N",0
s_q_fade:
        .BYTE   "Q: Does the picture fade smoothly to black and back?  Y / N",0

s_i_sprites:
        .BYTE   "GROUP 4 - SPRITES|"
        .BYTE   "|"
        .BYTE   "Over a green checker you should see:|"
        .BYTE   " - a knight walking left to right across the middle, wrapping around|"
        .BYTE   " - three orcs near the top: plain (left), mirrored (middle),|"
        .BYTE   "   and one whose colors keep changing (right)|"
        .BYTE   " - a double-size knight and an upside-down knight lower down",0
s_q_spr1:
        .BYTE   "Q: Do you see the knight walking smoothly over the checker?  Y / N",0
s_q_spr2:
        .BYTE   "Q: Is the middle orc mirrored, one knight double size and one|"
        .BYTE   "   upside down?  Y / N",0
s_q_spr3:
        .BYTE   "Q: Does the right-hand orc keep changing colors?  Y / N",0

s_i_scroll:
        .BYTE   "GROUP 5 - HARDWARE SCROLLING|"
        .BYTE   "|"
        .BYTE   "A pattern of diagonal color bands with a white line along its top row|"
        .BYTE   "and left column scrolls sideways through one full wrap, then upward|"
        .BYTE   "through one full wrap, and repeats.|"
        .BYTE   "|"
        .BYTE   "The leftmost cell column and the top cell row should be covered by a|"
        .BYTE   "solid red strip that does not move.  The text rows must not move.",0
s_q_scr1:
        .BYTE   "Q: Does the pattern scroll smoothly sideways and up, and wrap?  Y / N",0
s_q_scr2:
        .BYTE   "Q: Are the left column and top row covered by a still red strip?  Y / N",0
s_q_scr3:
        .BYTE   "Q: Do these text rows stay perfectly still while it scrolls?  Y / N",0

s_i_anim:
        .BYTE   "GROUP 6 - GLYPH ANIMATION, PAGE FLIP, SCANLINES|"
        .BYTE   "|"
        .BYTE   "1. The tile area fills with water whose ripples drift to the right.|"
        .BYTE   "   Only 8 glyph definitions are being rewritten.|"
        .BYTE   "2. Press a key and the screen flips to text page 2: a blue screen|"
        .BYTE   "   with a message.  Press a key again to come back: the water must|"
        .BYTE   "   reappear at once (nothing is redrawn).|"
        .BYTE   "3. Scanline emulation turns on: every other line goes dark.",0
s_q_anim:
        .BYTE   "Q: Do the water ripples drift smoothly?  Y / N|"
        .BYTE   "   (Y or N also flips to text page 2 - press a key there to return)",0
s_page2:
        .BYTE   "TEXT PAGE 2 - press any key to go back",0
s_q_page2:
        .BYTE   "Q: Did page 2 show, and the water come back instantly?  Y / N",0
s_q_scan:
        .BYTE   "Q: Is every other line now dark (scanline emulation)?  Y / N",0

s_i_sound:
        .BYTE   "GROUP 7 - SOUND CARD|"
        .BYTE   "|"
        .BYTE   "1. Stereo: the same note plays on channel A, then C, then B, repeating.|"
        .BYTE   "   With no jumpers on P2: A = right, C = left, B = both (center).|"
        .BYTE   "2. Envelope and noise: a plucked note that fades, then a hiss that|"
        .BYTE   "   fades, alternating.|"
        .BYTE   "3. Clock: a steady note plays.  Use a tuner app and adjust until it|"
        .BYTE   "   reads A4 = 440 Hz; the program then shows the PSG clock.",0
s_q_stereo:
        .BYTE   "Q: Does A come from the right, C from the left and B from both?  Y / N|"
        .BYTE   "   (If P2 is jumpered for mono, all three are in both: answer Y|"
        .BYTE   "   only if that is how your card is set.)",0
s_chA:  .BYTE   "Now playing: channel A (expect RIGHT)   ",0
s_chC:  .BYTE   "Now playing: channel C (expect LEFT)    ",0
s_chB:  .BYTE   "Now playing: channel B (expect CENTER)  ",0
s_q_env:
        .BYTE   "Q: Do you hear a plucked note fading out, then a fading hiss,|"
        .BYTE   "   taking turns?  Y / N",0
s_q_tune:
        .BYTE   "Tune the note to A4 = 440 Hz with a tuner app.|"
        .BYTE   "|"
        .BYTE   "  +  or  =   pitch up a little        >  or  .   pitch up more|"
        .BYTE   "  -          pitch down a little      <  or  ,   pitch down more|"
        .BYTE   "  ENTER      it reads 440 Hz now      S          skip (no tuner)",0
s_period:
        .BYTE   "period ",0
s_clockis:
        .BYTE   "   PSG clock = ",0
s_hz:   .BYTE   " Hz      ",0

s_i_joy:
        .BYTE   "GROUP 8 - JOYSTICKS|"
        .BYTE   "|"
        .BYTE   "Plug Atari-style joysticks into the sound card.  The next screen shows|"
        .BYTE   "both ports live: the raw value and U D L R A B lighting green while a|"
        .BYTE   "direction or fire button is held.|"
        .BYTE   "|"
        .BYTE   "Don't touch the sticks until the screen appears: the first reading|"
        .BYTE   "is recorded as the idle value (expected $FF or $3F).|"
        .BYTE   "|"
        .BYTE   "Press S to skip if no joystick is connected.",0
s_q_joy:
        .BYTE   "Q: Does each direction and button light the right letter?  Y / N",0
s_joyidle:
        .BYTE   "Idle reading: ",0
s_joy1: .BYTE   "Port 1: ",0
s_joy2: .BYTE   "Port 2: ",0

s_sum_hdr:
        .BYTE   "MCTEST SUMMARY - please photograph or copy into HARDWARE_TESTS.md",0
s_sum_foot:
        .BYTE   "Press any key to return to DOS/65.",0
s_bkept:
        .BYTE   "bank B kept after FARCALL",0
s_bchg:
        .BYTE   "bank B changed by FARCALL (remap needed)",0
s_rbok: .BYTE   "palette readback ok",0
s_rbbad:
        .BYTE   "palette readback MISMATCH",0
s_idle: .BYTE   "idle ",0

;----------------------------------------------------------------
; Generated art: pal_wyrm, spr_data, water_frames
;----------------------------------------------------------------
        .INCLUDE "mctest_data.inc"

;----------------------------------------------------------------
; Variables
;----------------------------------------------------------------
res:            .RES    NRES
abort:          .RES    1
frame_units:    .RES    2
units_sec:      .RES    2
cpu_khz:        .RES    2
u4s:            .RES    4
n32:            .RES    4
d16:            .RES    2
r16:            .RES    2
m1:             .RES    2
m2:             .RES    2
ndig:           .RES    1
mmu_kept:       .RES    1
pal_ok:         .RES    1
clk_done:       .RES    1
period:         .RES    2
joy_idle:       .RES    2
herox:          .RES    2
sx:             .RES    2
sy:             .RES    2
spat:           .RES    1
sflags:         .RES    1
scx:            .RES    2
scy:            .RES    1
smode:          .RES    1
wf:             .RES    1
sndph:          .RES    1
rtry:           .RES    1

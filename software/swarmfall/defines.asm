;______________________________________________________________________________
;  defines.asm - Swarmfall constants, zero page and macros
;______________________________________________________________________________

;----------------------------------------------------------------
; System (DOS/65 on the 6502PC)
;----------------------------------------------------------------
BOOT            = $0100         ; warm boot
DO_FARCALL      = $FFF0
farfunct        = $32           ; FARCALL function number (system ZP)
SETPAGE         = $FFF6         ; A=task, X=CPU bank, Y=physical page
PC6502_ACT_TASK = $EFE0         ; write 0=normal task, 1=driver task
SHOWCRSR        = $0649

FC_CHRIN        = 20            ; video keyboard, non-blocking, $FF = none
FC_RTCREAD      = 51            ; X=register (0 = seconds, BCD) -> Y
FC_SETMODE      = 57            ; A=0 40 col, 1 80 col text (clears)

; sound card 8255 (same as Wyrmhold / Bit Sweeper)
PPI_BASE        = $E230
ppiPortB        = PPI_BASE+1
ppiPortC        = PPI_BASE+2
ppiControl      = PPI_BASE+3

;----------------------------------------------------------------
; Video card.  Physical pages mapped into CPU bank A ($A000) or B ($B000)
; of task 1: $F8 registers/palette/sprite table, $F9 text page 1 glyphs
; ($A000) + colors ($A800), $FB multicolor second colors, $FC patterns.
;----------------------------------------------------------------
PG_REGS         = $F8
PG_TEXT1        = $F9
PG_MC2          = $FB
PG_PAT          = $FC
WIN             = $A000
WIN_COLOR       = $A800
WINB            = $B000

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

SPF_SHOWN       = $01
SPF_FLIPH       = $02
SPF_FLIPV       = $04
SPF_DOUBLE      = $08

;----------------------------------------------------------------
; Screen.  Tile rows 0-19 are the starfield (80x20 tiles, scrolled down
; for the falling stars); text rows 20-23 hold the score and messages.
; Positions are in sprite steps: 320 across, 160 down.
;----------------------------------------------------------------
TILE_CELLS      = 80*20
ROW_SCORE       = 20
ROW_INFO        = 21
ROW_MSG         = 22
ROW_HELP        = 23
SCROLL_ROWS     = 160           ; Mixed mode: Y scroll wraps at 160
STAR_DIV        = 2             ; stars fall one step every 2 frames

; text colors (bg<<4 | fg, custom palette)
TC_LABEL        = $05           ; yellow
TC_DIGIT        = $04           ; white
TC_MSG          = $0B           ; cyan
TC_HELP         = $0F           ; grey
TC_ALERT        = $07           ; red
TC_SHIP         = $0B           ; cyan

;----------------------------------------------------------------
; Sprites: lower numbers are drawn in front
;----------------------------------------------------------------
SPR_SHARD       = 0             ; 0-5  explosion debris (objects 21-26)
SPR_BURST       = 6             ; 6-7  explosion bursts
SPR_SHIELD      = 8
SPR_SHIP        = 9
SPR_SHOT        = 10
SPR_STING       = 11            ; 11-13 stingers (objects 18-20)
SPR_BUG         = 14            ; 14-31 bugs (objects 0-17)

;----------------------------------------------------------------
; Objects: everything that moves with a velocity.  Positions are 16-bit
; whole steps plus a fraction byte; velocities are signed 8.8 steps/frame.
;----------------------------------------------------------------
NBUGS           = 18
NSTING          = 3
NSHARD          = 6
O_STING         = NBUGS
O_SHARD         = NBUGS+NSTING
NOBJ            = NBUGS+NSTING+NSHARD

; bug states
BS_DEAD         = 0
BS_FORM         = 1             ; in the formation
BS_PEND         = 2             ; about to peel off (a hornet's partner)
BS_PEEL         = 3             ; arcing up and out of the formation
BS_DIVE         = 4             ; diving at the ship
BS_RETURN       = 5             ; flying back into its place
BS_ENTER        = 6             ; looping in at the start of a wave

; bug kinds
K_MITE          = 0
K_HORNET        = 1
K_QUEEN         = 2             ; two hits: the first cracks her shell

; wave types, in turn
WT_SWARM        = 0
WT_STORM        = 1
WT_QUEENS       = 2
WT_HIVE         = 3             ; the boss: a hive that hangs over the ship
NWAVETYPES      = 4
NTITLETYPES     = 3             ; the title's swarm page shows the first 3

; formation: 6 columns x 3 rows, slot = row*6 + col
FCOLS           = 6
FX_MIN          = 116           ; formation centre sways between these
FX_MAX          = 196
FORM_TOP        = 12

; ship
SHIP_Y          = 142
SHIP_XMIN       = 4
SHIP_XMAX       = 300
SHIP_X0         = 152
SHIP_SPD        = 2
SHOT_SPD        = 6
SHIELD_FRAMES   = 90            ; 1.5 s of shield
SHIELD_RECHARGE = 300           ; then 5 s to recharge
DEATH_FRAMES    = 150

NUM_LEVELS      = 8             ; difficulty tables; later waves repeat the last

;----------------------------------------------------------------
; Zero page ($10-$2F; $32 is farfunct)
;----------------------------------------------------------------
ptr             = $10
vptr            = $12
cptr            = $14
c2ptr           = $16
strp            = $18
cnt             = $1A
tmp0            = $1C
tmp1            = $1D
tmp2            = $1E
tmp3            = $1F
seed            = $20           ; 16-bit RNG state
t16             = $22           ; 16-bit scratch
u16             = $24           ; 16-bit scratch
obj             = $26           ; current object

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

; set a video register (bank A must hold the register page: JSR regs)
        .MACRO  SETREG  reg, value
        LDA     #value
        STA     WIN+reg
        .ENDMACRO

; print a 0-terminated string at col,row in color (text page mapped: JSR txt_on)
        .MACRO  TEXTAT  col, row, str, colr
        LDA     #colr
        STA     txt_color
        LDX     #col
        LDY     #row
        LDA     #<str
        STA     strp
        LDA     #>str
        STA     strp+1
        JSR     put_text
        .ENDMACRO

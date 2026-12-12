;______________________________________________________________________________
;  defines.asm - Bit Sweeper constants, zero page and macros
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
FC_SCNCLR       = 38
FC_RTCREAD      = 51            ; X=register (0 = seconds, BCD) -> Y
FC_SETMODE      = 57            ; A=0 40 col, 1 80 col text (clears)

; sound card 8255 (same as Wyrmhold / dbasic)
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

;----------------------------------------------------------------
; Screen layout: tile rows 0-18 maze (2 tiles per 8x8 cell, so a cell's
; VRAM offset is exactly 2 x its maze index), row 19 spare lives, text
; rows 20-23 (Mixed mode).
;----------------------------------------------------------------
MAZE_W          = 40
MAZE_H          = 19
MAZE_SIZE       = MAZE_W*MAZE_H
ROW_LIVES       = 19
ROW_SCORE       = 20
ROW_MSG         = 22
ROW_HELP        = 23
MAX_ICONS       = 6

; text colors (bg<<4 | fg, custom palette)
TC_LABEL        = $0F           ; yellow
TC_DIGIT        = $0C           ; white
TC_MSG          = $0E           ; cyan
TC_HELP         = $0B           ; grey
TC_ALERT        = $06           ; red

; maze cell codes (tools/pack.py writes the same)
C_EMPTY         = 0
C_BIT           = 1
C_POWER         = 2
C_TUNNEL        = 3
C_BAY           = 4
C_DOOR          = 5
C_OPEN_END      = 4             ; codes below this are open to the maze movers
C_WALL          = $10           ; + neighbour mask

;----------------------------------------------------------------
; Actors: 0-3 viruses, 4 the robot.  Positions are in pixels (= sprite
; steps); a cell is 8x8 and an actor is "aligned" on cell (cx,cy) when
; x = cx*8 and y = cy*8.  The sprite is drawn at x-4, y-4.
;----------------------------------------------------------------
NVIRUS          = 4
ACT_ROBOT       = 4

DIR_UP          = 0
DIR_LEFT        = 1
DIR_DOWN        = 2
DIR_RIGHT       = 3

VS_BAY          = 0             ; waiting in the quarantine bay
VS_LEAVE        = 1             ; walking out through the door
VS_ACTIVE       = 2             ; in the maze
VS_EATEN        = 3             ; eyes going home
VS_ENTER        = 4             ; eyes walking in through the door

BAY_X           = 19*8+4        ; centre of the door (cells 19-20)
BAY_Y           = 9*8           ; row of the bay
DOOR_Y          = 7*8           ; row above the door
DOOR_ROW        = 7
DOOR_C1         = 19
DOOR_C2         = 20
ROBOT_X         = BAY_X
ROBOT_Y         = 13*8

SPEED_ONE       = 64            ; speed units per pixel (64 = 1 px/frame)
SPD_BAY         = 16
SPD_DOOR        = 32
SPD_EYES        = 128
SPD_ENTER       = 64

; sprites: lower numbers are drawn in front
SPR_POP         = 0
SPR_ROBOT       = 1
SPR_FACE        = 2             ; 2-5
SPR_BODY        = 6             ; 6-9
SPR_BONUS       = 10
NSPR            = 11

; bonus items: below the bay after 70 and 170 bits, for 10 s
BONUS_X         = BAY_X
BONUS_Y         = 11*8
BONUS_FRAMES    = 600
; (the bits_left values that bring one out are per board: brd_at1/brd_at2)
HIST_MAX        = 7             ; items shown in row 19
HIST_CELL0      = 26            ; first history cell (every other cell)

OFF_VIRUS       = 5             ; color offset of virus 0 (pixel 1 -> palette 6)
OFF_SCARED      = 9             ; -> palette 10, quarantine blue
OFF_FLASH       = 11            ; -> palette 12, white
FLASH_FRAMES    = 120           ; quarantine flashes for its last 2 s

NUM_LEVELS      = 8             ; level tables; later levels repeat the last
; end-of-board rush: with this few bits left the hum quickens and the
; chasing viruses speed up a little (rush 1, then rush 2)
RUSH1_BITS      = 40
RUSH2_BITS      = 15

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
cx              = $20           ; cell under consideration
cy              = $21
nx              = $22           ; neighbour cell
ny              = $23
tx              = $24           ; virus target (signed)
ty              = $25
dist            = $26           ; 16-bit
bestd           = $28           ; 16-bit
bestdir         = $2A
act             = $2B           ; current actor
seed            = $2C           ; 16-bit RNG state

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

; print a 0-terminated string at col,row in color (cells mapped: JSR txt_on)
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

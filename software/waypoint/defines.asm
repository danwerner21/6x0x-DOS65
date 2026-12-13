;______________________________________________________________________________
;  defines.asm - Waypoint constants, zero page and macros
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

; sound card 8255 (same as Swarmfall)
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
; Screen.  Tile rows 0-19: the moon (80x20 tiles of 4x8 steps); text
; rows 20-23: the instruments and messages.  Positions are in sprite
; steps: 320 across, 160 down.
;----------------------------------------------------------------
TILE_CELLS      = 80*20
ROW_SCORE       = 20
ROW_INFO        = 21
ROW_MSG         = 22
ROW_HELP        = 23            ; (in a game: the moon, the job, the wind)

; text colors (bg<<4 | fg, custom palette)
TC_LABEL        = $05           ; yellow
TC_DIGIT        = $04           ; white
TC_MSG          = $05           ; yellow
TC_HELP         = $09           ; rock grey
TC_GOOD         = $0F           ; green
TC_BAD          = $07           ; red
TC_SHIP         = $0C           ; silver

; palette entries changed while running
PE_PADLIGHT     = $0E

;----------------------------------------------------------------
; Sprites: lower numbers are drawn in front
;----------------------------------------------------------------
SPR_DEBRIS      = 0             ; 0-5 bits of a wrecked lander
NDEBRIS         = 6
SPR_BURST       = 6
SPR_LANDER      = 7
SPR_FLAME       = 8             ; behind the lander
SPR_BEACON      = 9             ; (or the arrow pointing to it)
SPR_MARK        = 10            ; over the lander while it is above the screen
SPR_METEOR      = 11            ; 11-14
NMET            = 4
SPR_DRONE       = 15            ; 15-16 (MAX_DRONES)

;----------------------------------------------------------------
; Flight.  Positions: 16-bit whole steps + a fraction byte.  Velocities:
; signed, three bytes (whole, 1/256, 1/65536 steps a frame).  Forces:
; 1/65536 steps a frame per frame.
;----------------------------------------------------------------
; (gravity: each moon's own, in moon_work)
THRUST_UNIT     = 112           ; per throttle step; hover about 4.5, full (16) = 3.5 x gravity
THR_MAX         = 16
TILT_MAX        = 4             ; 4 x 22.5 = 90 degrees each way
SAFE_DOWN       = $00F0         ; landing limits (8.8 steps a frame)
SAFE_ACROSS     = $00A0
VMAX            = 4             ; speed limit, whole steps a frame
FUEL_FULL       = 4096          ; burns the throttle setting each frame
FUEL_LOW        = 768
TOP_Y           = -96           ; the lander can rise this far above the screen
BONUS_FRAMES    = 30            ; the time bonus drops 5 this often in flight

; lander states
LS_PARKED       = 0             ; on a pad
LS_FLYING       = 1
LS_WRECKED      = 2

CRASH_FRAMES    = 150
START_LANDERS   = 3
LIVES_MAX       = 7             ; 6 spares show
JOBS_PER_MOON   = 5

; hazards (hazards.asm)
WIND_UNIT       = 10            ; push per wind step, 1/65536 a frame per frame
WARN_FRAMES     = 150           ; warning before a meteor shower
SHOWER_FRAMES   = 480
METEOR_EVERY    = 20
PUFF_FRAMES     = 20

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

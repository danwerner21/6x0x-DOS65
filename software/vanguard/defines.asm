;______________________________________________________________________________
;  defines.asm - Vanguard constants, zero page and macros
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
; Screen.  Tile rows 0-19: the scanner and the forward view (80x20 tiles
; of 4x8 steps); text rows 20-23: the instruments and messages.
; Positions are in sprite steps: 320 across, 160 down.
;----------------------------------------------------------------
TILE_CELLS      = 80*20
ROW_SCORE       = 20
ROW_INFO        = 21
ROW_MSG         = 22
ROW_HELP        = 23

; text colors (bg<<4 | fg, custom palette)
TC_LABEL        = $05           ; yellow
TC_DIGIT        = $04           ; white
TC_MSG          = $05           ; yellow
TC_HELP         = $0C           ; grey
TC_GOOD         = $0F           ; green
TC_BAD          = $07           ; red
TC_SHIP         = $0A           ; cyan
TC_INFO         = $0B           ; pale cyan

; palette entries changed while running
PE_BEAM         = $0E           ; the beam's lines: black until it fires

;----------------------------------------------------------------
; Sprites: lower numbers are drawn in front
;----------------------------------------------------------------
; (slots: after NOBJ below)

;----------------------------------------------------------------
; The sector: 1024 x 1024 units, wrapping at the edges.  Positions:
; whole units 0-1023 (lo, hi 0-3) and a fraction.  Velocities: signed,
; whole and 1/256 units a frame.  Headings: 256ths of a turn, 0 north
; (up the scanner), clockwise.
;----------------------------------------------------------------
NOBJ            = 20            ; slots 0-19; the Vanguard is slot PL
PL              = NOBJ
OT_NONE         = 0
OT_DART         = 1             ; a raider: the Talon
OT_BOLT         = 2             ; a raider's shot
OT_TORP         = 3             ; the Vanguard's torpedo
OT_BURST        = 4             ; an explosion
OT_WEDGE        = 5             ; a heavy raider: slow, tough, two bolts
OT_SHADE        = 6             ; a raider that cloaks until it attacks
OT_MINE         = 7             ; sits still; goes off when you come near
OT_ROCK         = 8             ; an asteroid, drifting
OT_POST         = 9             ; an outpost (stands still; not a target)
OT_DEPOT        = 10            ; the depot: dock beside it for repairs
NTYPES          = 11
SPR_OBJ         = 0             ; 0 .. NOBJ-1: object n in the forward view
SPR_SCAN        = NOBJ          ; the Vanguard on the scanner
NSPR            = NOBJ+1
        .ASSERT NSPR <= 32, error, "32 sprites"
; type flags (t_flags)
TF_RAIDER       = $01           ; counts as a raider (the wave)
TF_BEAM         = $02           ; the beam hits it
TF_TORP         = $04           ; a torpedo hits it

; speeds: velocity = sine x k / 256 units a frame (30 frames a second)
SPEED_MAX       = 4
TURN_MIN        = $00A0         ; turning: heading units a frame (8.8),
TURN_ACC        = $0028         ; growing this much a frame it is held,
TURN_MAX        = $0380         ; up to this
TURN_GAP        = 24            ; frames without turning that start afresh (longer than the key repeat delay)
KEY_TURN        = 4             ; frames of turn for each key event
FPS             = 30            ; frames a second (pace)
DART_SPEED      = 4             ; 2 units a frame
DART_FAST       = 5             ; breaking off
DART_TURN       = 2
BOLT_SPEED      = 9
TORP_SPEED      = 12
; ranges and sizes, units (the sector is 1024 across)
FIRE_RANGE      = 50            ; raiders fire inside this x 4
BREAK_RANGE     = 12            ; and break off inside this x 4
BEAM_RANGE      = 100           ; x 4
BEAM_WIDTH      = 9             ; steps either side of the crosshair
RAM_DIST        = 10
BOLT_DIST       = 8
TORP_DIST       = 14
; times, frames
BEAM_FRAMES     = 6             ; the lines glow this long
BEAM_WAIT       = 7             ; between shots
TORP_WAIT       = 12
TORP_LIFE       = 50
BOLT_LIFE       = 50
BURST_LIFE      = 15
LOST_FRAMES     = 75
CLEAR_FRAMES    = 75
MSG_FRAMES      = 90
; the Vanguard
BEAM_COST       = 20
TORP_START      = 10
ENERGY_FULL     = 255
SHIELD_FULL     = 64
HULL_FULL       = 32
SHIELD_DELAY    = 3*FPS         ; frames after a hit before the shields recharge
RAM_DAMAGE      = 24
DART_HP         = 2             ; beam hits (a torpedo always kills)
MAX_DARTS       = 6
MAX_BOLTS       = 5
MAX_MINES       = 3
SHADE_SHOW      = 45            ; frames a Shade stays visible to attack
WEDGE_SPREAD    = 5             ; its two bolts: this either side
WEDGE_WAIT      = 25            ; it fires this much less often
MINE_DIST       = 14
MINE_DAMAGE     = 30
ROCK_DIST       = 12
ROCK_DAMAGE     = 16
NROCKS          = 3
; power (E): 0 balanced, 1 to the shields, 2 to the weapons
NMODES          = 3
START_SHIPS     = 3
MAX_SHIPS       = 5             ; shown on the instruments
; the stars: far ones turn with the heading only; near dust moves past
NFAR            = 40
NDUST           = 8
OV_BYTES        = TILE_CELLS / 8
; the frontier: 4 x 4 sectors, s = 4 row + column (A1 top left, D4)
NSECT           = 16
NPOSTS          = 4             ; outposts (post_secs)
POST_FULL       = 8             ; an outpost's health
DEPOT_SEC       = 13            ; B4
SECT_MAX        = MAX_DARTS     ; raiders in one sector
SHIFT_SECS      = 180           ; a patrol shift, seconds
FLEET_SECS      = 10            ; the fleets move this often
JUMP_COST       = 40            ; energy a sector
JUMP_FRAMES     = 24            ; the flash; the new sector half way
DOCK_DIST       = 24            ; units from the depot, at speed 0 or 1
MSG_MAX         = 76            ; built messages (msg_buf)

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
ma              = $26           ; multiply / divide
mb              = $27
mr              = $28           ; 16-bit result
msign           = $2A
mq              = $2B
mcnt            = $2C           ; multiply / divide loop count
p_fwd           = $2D           ; projection: forward (16 bits)
p_lat           = $2F           ;   right (16 bits)
pz              = $33           ;   up (16 bits) ($32 is farfunct)

; quarter squares for umul8 (made by qs_init): page aligned, above the
; program, below the video window
SQ1_LO          = $9800         ; x x x / 4, x = 0-511
SQ1_HI          = $9A00
SQ2_LO          = $9C00         ; (x - 255) x (x - 255) / 4
SQ2_HI          = $9E00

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

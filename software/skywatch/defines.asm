;______________________________________________________________________________
;  defines.asm - Skywatch constants, zero page and macros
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
; Screen.  Tile rows 0-19: the battery's view of the sky and the valley
; (80 x 20 tiles of 4 x 8 steps); text rows 20-23: the instruments and
; messages.  Positions are in sprite steps: 320 across, 160 down.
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

;----------------------------------------------------------------
; Things in the sky: slots 0 .. NOBJ-1, each with its own sprite (lower
; numbers are drawn in front).  Positions: x, y in whole steps (signed
; 16 bits) and a fraction; velocities 8.8 signed, in steps a frame.
;----------------------------------------------------------------
NOBJ            = 22
OT_NONE         = 0
OT_SHELL        = 1             ; the battery's shell, on its fuse
OT_FLAK         = 2             ; a flak burst: deadly while young
OT_BOMBER       = 3
OT_BOMB         = 4
OT_BLAST        = 5             ; something going up, or a bomb on the ground (harmless)
OT_DRONE        = 6             ; crosses, then dives at the gun
OT_HEAD         = 7             ; a warhead falling on a town
NTYPES          = 8
SPR_OBJ         = 0             ; 0 .. NOBJ-1: the slots
SPR_MARK        = NOBJ          ; where the shell will burst
SPR_BARREL      = NOBJ+1        ; the gun's barrel
NSPR            = NOBJ+2        ; (then the title's logo: title.asm)
        .ASSERT NSPR + 8 <= 32, error, "32 sprites"

; the gun
ANG_MAX         = 58            ; the barrel's turn either side of straight up (256ths of a turn; 64 = level)
AIM_VMIN        = $0180         ; the aim point: steps a frame (8.8),
AIM_ACC         = $0030         ; growing this much a frame it is held,
AIM_VMAX        = $0600         ; up to this
TURN_GAP        = 8             ; frames still that start it slow again
KEY_TURN        = 4             ; frames of move for each key event
AIM_XMIN        = 4             ; where the aim point may go (steps)
AIM_XMAX        = 315
AIM_YMIN        = 16            ; (the marker shows from SKY_TOP + 8)
AIM_YMAX        = 120
AIM_Y0          = 8             ; the aim table (tools/pack.py) from here,
AIM_ROWS        = 29            ; 4 steps a row
AIM_X0          = 160           ; the aim point at the start
AIM_YSTART      = 60
SHELL_K         = 8             ; muzzle speed: sine x SHELL_K / 256 steps a frame (about 4)
GRAV            = 13            ; gravity: 13/256 steps a frame, each frame
FUSE_MIN        = 6             ; frames
FUSE_MAX        = 72
FIRE_WAIT       = 8             ; frames between shots
MAX_SHELLS      = 4             ; in flight at once
MAG_SIZE        = 12            ; rounds in the magazine
LOAD_FRAMES     = 6             ; frames to load one round
GUN_HURT        = 4*FPS         ; frames the gun is out after a drone hits it
FPS             = 30

; flak and the raiders
FLAK_LIFE       = 20            ; frames: FLAK1-5, 4 frames each
FLAK_HOT        = FLAK_LIFE-12  ; deadly until its life is down to this
FLAK_RX         = 14            ; it destroys a bomber this near (steps)
FLAK_RY         = 9
FLAK_RB         = 10            ; or a bomb
BLAST_LIFE      = 16
GROUND_Y        = 146           ; a bomb goes off at this height
SKY_TOP         = 8             ; sprites show from here down
BOMBER_Y0       = 24            ; bombers fly between these heights
BOMBER_BANDS    = 5             ; 12 apart
TOWN_HP         = 3             ; hits: 3 intact, 1-2 damaged, 0 ruined
MAX_BOMBERS     = 6
MAX_HEADS       = 2             ; warheads falling at once
DRONE_HIT       = 16            ; a drone this near the pivot hits the gun
HEAD_Y0         = <-8           ; warheads start above the top (y = -8)
MSG_FRAMES      = 90

;----------------------------------------------------------------
; Waves come in nights of WAVES_NIGHT; the sky lightens through a
; night's last waves, and the dawn after its last pays a bigger bonus and
; mends damaged towns
;----------------------------------------------------------------
WAVES_NIGHT     = 4
WAVE_GAP        = 75            ; frames between waves


;----------------------------------------------------------------
; Zero page ($10-$36; $32 is farfunct)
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
mcnt            = $2C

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

;______________________________________________________________________________
;  defines.asm - system equates, constants and game state
;______________________________________________________________________________

;----------------------------------------------------------------
; DOS/65 system entry points
;----------------------------------------------------------------
DFLFCB          = $107          ; DEFAULT FCB
PEM             = $103          ; PEM ENTRY
BOOT            = $100          ; WARM BOOT (exit back to DOS/65)

;----------------------------------------------------------------
; Memory-mapped video state (firmware-shared, fixed addresses)
;----------------------------------------------------------------
CURX            = $0647         ; current cursor column
CURY            = $0648         ; current cursor row
SHOWCRSR        = $0649         ; show cursor (1=yes,0=no)
CURCOLOR        = $064A         ; current print color
CSRCOLOR        = $064B         ; current cursor color
BVIDEOMODE      = $064C         ; current video mode (0=40,1=80)

;----------------------------------------------------------------
; FARCALL dispatch
;----------------------------------------------------------------
DO_FARCALL      = $FFF0
farfunct        = $32           ; zero-page: FARCALL function number

; MMU / video paging
SETPAGE         = $FFF6         ; A=task, X=bank, Y=physical page
VIDEOBANK       = $F8           ; base physical page for video RAM
PC6502_ACT_TASK = $EFE0         ; MMU active task register (write only)
VIDTEXT_PAGE    = $01+VIDEOBANK ; physical page for text page 1 ($F9)
VIDTEXT2_PAGE   = $02+VIDEOBANK ; text page 2 ($FA): shop and help panels

; FARCALL function numbers (see 6502PC_firmware/dos65drv.asm)
FC_CHROUT       = 19
FC_CHRIN        = 20            ; non-blocking, returns A=key or $FF
FC_LOCATE       = 37            ; X=col, Y=row
FC_SCNCLR       = 38
FC_COLOR        = 39            ; X=color, Y=cursor color
FC_SCROLLDN     = 56
FC_SETMODE      = 57
FC_PAINTCSR     = 58
FC_UNPAINTCSR   = 59

;----------------------------------------------------------------
; Video memory window (we map sub-page $F9 into CPU bank $A,
; matching software/speedscript/screen.asm).
;   text  chars : $A000 + row*80 + col
;   color cells : $A800 + row*80 + col   (low nibble fg, high nibble bg)
;----------------------------------------------------------------
VRAM_TEXT       = $A000
VRAM_COLOR      = $A800
SCRW            = 80
SCRH            = 24

VRAM_MC2        = $B000         ; multicolor second colors (bank B = $FB)
VIDMC2_PAGE     = $03+VIDEOBANK ; multicolor second color pair ($FB)
VREG_CGADDR     = $02           ; video register: glyph number to load
VREG_CGDATA     = $03           ; video register: next glyph row
VREG_PALSEL     = $10           ; video register: $01 custom palette, $02 built-in
VREG_TEXT       = $05           ; mode flags: $01 on, $02 off
VREG_MIXED      = $0B
VREG_MULTI      = $0E
VREG_PAGE       = $01           ; text page shown: $01 page 1, $02 page 2
VREG_SPRBASE    = $15           ; sprite pattern base (x $100)
VREG_SPRITES    = $16           ; sprites: $01 on, $02 off
VREG_SPRHOLD    = $17           ; sprite table: $01 hold, $02 release
VREG_SCXL       = $11           ; scroll X low (held until SCXH is written)
VREG_SCXH       = $12           ; scroll X high (0-1); applies X
VREG_SCY        = $13           ; scroll Y (0-159 in Mixed mode)
VREG_SCMASK     = $14           ; bit 0 hide left cell column, bit 1 top row,
                                ; bits 7-4 fill color

; hero facing (sprites.asm hero_pats / hero_flags)
FACE_DOWN       = 0
FACE_UP         = 1
FACE_RIGHT      = 2
FACE_LEFT       = 3


;----------------------------------------------------------------
; "Wyrmhold 16" custom palette (art/palette.txt, loaded from
; WYRMHOLD.GFX).  Everything after the title uses these roles.
; pack_assets.py checks that the names and indices match.
; INK, GOLD and BONE are the UI colors and stay readable in every
; palette variant.
;----------------------------------------------------------------
P_INK           = 0             ; UI ground, outlines        000024
P_SEA           = 1             ; deep sea, UI blue          2449B6
P_PINE          = 2             ; forest                     244924
P_SHALLOW       = 3             ; shallows                   49B6DB
P_CRIMSON       = 4             ; crimson                    B62424
P_PLUM          = 5             ; plum                       6D2492
P_EARTH         = 6             ; earth, wood                924924
P_STONE         = 7             ; stone, dim text            B6B692
P_NIGHT         = 8             ; night, HUD bar             242449
P_GRASS         = 9             ; grass                      499224
P_MEADOW        = 10            ; meadow                     92DB49
P_FOAM          = 11            ; foam                       B6FFFF
P_FLAME         = 12            ; flame                      FF6D24
P_SKIN          = 13            ; skin                       FFB692
P_GOLD          = 14            ; gold, warnings             FFDB49
P_BONE          = 15            ; bone, bright text          FFFFDB

; convenience: build a color byte from fg,bg nibbles
        .DEFINE COLOR(fg,bg) (((bg)<<4)|(fg))

; Text colors in the Wyrmhold 16 palette.  (Map colors come from the
; art: art/tiles.txt.)
C_PANEL         = COLOR(P_BONE,   P_INK)  ; end screens
C_MSG           = COLOR(P_BONE,   P_INK)  ; newest message (row 23)
C_MSGOLD        = COLOR(P_STONE,  P_INK)  ; older message (row 22)
C_TITLE         = COLOR(P_GOLD,   P_INK)
C_BLANK         = COLOR(P_STONE,  P_INK)  ; light grey on black when built-in

; HUD (rows 20-21) on a night-blue bar
HUDBG           = P_NIGHT
C_HUD           = COLOR(P_STONE,  HUDBG)  ; labels
C_HUDVAL        = COLOR(P_BONE,   HUDBG)  ; values
C_HUDLOC        = COLOR(P_GOLD,   HUDBG)  ; location name
C_HUDHINT       = COLOR(P_SHALLOW,HUDBG)  ; terrain hints, "Healthy"
C_STATUSWARN    = COLOR(P_GOLD,   HUDBG)  ; poison / HP low / food low
C_HPBAR         = COLOR(P_CRIMSON,HUDBG)
C_HUD_HEART     = COLOR(P_CRIMSON,HUDBG)  ; HUD icons
C_HUD_GOLD      = COLOR(P_GOLD,   HUDBG)  ; star, coin, key
C_HUD_BREAD     = COLOR(P_SKIN,   HUDBG)
C_HUD_POTION    = COLOR(P_SHALLOW,HUDBG)
C_HUD_SWORD     = COLOR(P_FOAM,   HUDBG)
C_HUD_SHIELD    = COLOR(P_STONE,  HUDBG)
C_HPBAR_LOW     = COLOR(P_FLAME,  HUDBG)
C_HPBAR_POISON  = COLOR(P_MEADOW, HUDBG)

; shop and help panels (blue panel with bright text)
C_SHOPBG        = COLOR(P_BONE,   P_SEA)
C_SHOPBRD       = COLOR(P_FOAM,   P_SEA)
C_SHOPTTL       = COLOR(P_GOLD,   P_SEA)
C_SHOPTXT       = COLOR(P_BONE,   P_SEA)
C_SHOPST        = COLOR(P_MEADOW, P_SEA)
C_FRAME         = COLOR(P_GOLD,   P_SEA)  ; page 2 double frame
C_SHOPICON      = COLOR(P_FOAM,   P_SEA)  ; sword, shield
C_P2BG          = COLOR(P_PLUM,   P_INK)  ; page 2 stipple around it


;----------------------------------------------------------------
; Tile codes (index into terrain tables).  Stored in map data.
;----------------------------------------------------------------
T_GRASS         = 0
T_FOREST        = 1
T_MOUNT         = 2
T_WATER         = 3
T_TOWN          = 4
T_DUNG          = 5
T_CASTLE        = 6
T_ROAD          = 7
T_BRIDGE        = 8
T_FLOOR         = 9             ; dungeon/town floor
T_WALL          = 10            ; dungeon/town wall (impassable)
T_DOOR          = 11            ; exit tile (leave town/dungeon)
T_TREAS         = 12            ; treasure chest
T_UPSTAIR       = 13            ; leave dungeon
T_SHOP          = 14            ; shop counter inside a town
T_HILLS         = 15            ; passable rolling foothills
T_MARSH         = 16            ; passable wetland
NUM_TILES       = 17


;----------------------------------------------------------------
; Gameplay map art is multicolor: glyphs 128-255 and the metatile
; table mt_data both come from WYRMHOLD.GFX (art/tiles.txt).  MT_*
; tile numbers are in assets.inc; the terrains come first, so a tile
; code T_* is also its metatile number.
;----------------------------------------------------------------

;----------------------------------------------------------------
; Monster type ids
;----------------------------------------------------------------
M_NONE          = 0
M_ORC           = 1
M_SNAKE         = 2
M_SKELETON      = 3
M_THIEF         = 4
M_TROLL         = 5
M_BOSS          = 6
M_WARDEN        = 7
M_BARROW_KING   = 8             ; the barrow's lord (barrow.asm)
NUM_MTYPE       = 9
MAXMON          = 12            ; max simultaneously active monsters

; player attack feedback flags
ATTACK_CRITICAL = $01
ATTACK_HIGH     = $02           ; attacking from hills

; dragon breath directions
BREATH_NONE     = 0
BREATH_UP       = 1
BREATH_DOWN     = 2
BREATH_LEFT     = 3
BREATH_RIGHT    = 4

;----------------------------------------------------------------
; Screen layout (AV_OVERHAUL.md section 4):
;   rows 0-19   map, full width, Multicolor mode: each world tile is
;               16x16 pixels = 4 cells wide x 2 rows (Mixed mode keeps
;               rows 20-23 as text)
;   rows 20-21  HUD (draw_panel)
;   rows 22-23  message log (older above, newest below)
;----------------------------------------------------------------
VPW             = 80            ; viewport width in screen cells
VPH             = 20            ; viewport height in screen cells
VPTW            = VPW/4         ; viewport width in world tiles (4 cells each)
VPTH            = VPH/2         ; viewport height in world tiles (2 rows each)
VPCX            = 10            ; player world-tile column within viewport
VPCY            = 5             ; player world-tile row within viewport

; Metatile table (mt_data, loaded from WYRMHOLD.GFX): MT_FIELDS
; arrays of MT_MAX bytes - 8 glyphs, 8 colors, 8 second colors and
; the ground color.  pack_assets.py reads MT_MAX from here.
MT_MAX          = 64
MT_FIELDS       = 25

; HUD geometry
HUDY0           = 20            ; stats row; HUDY0+1 = location/quest row
HUD_GAUGE_STEPS = 56            ; 8 cells x 7 pixel columns

; message log geometry (bottom two rows)
MSGY0           = 22
MSGROWS         = 2

; map dimensions
OWW             = 64            ; overworld width
OWH             = 64            ; overworld height
TOWNW           = 32            ; town map width
TOWNH           = 20            ; town map height
DUNGW           = 32            ; dungeon map width
DUNGH           = 20            ; dungeon map height
CASTLEW         = 32            ; castle audience chamber width
CASTLEH         = 20            ; castle audience chamber height
SHRINEW         = 32            ; Sunken Shrine width
SHRINEH         = 20            ; Sunken Shrine height
BARROWW         = 32            ; the Barrow of the First King
BARROWH         = 20

; world/location ids (which map is active)
LOC_WORLD       = 0
LOC_TOWN        = 1
LOC_DUNG        = 2
LOC_CASTLE      = 3
LOC_SHRINE      = 4
LOC_BARROW      = 5             ; the Barrow of the First King

; town identities and their overworld landmarks
TOWN_EASTMERE   = 0
TOWN_VALEHAVEN  = 1
NUM_TOWNS       = 2
EASTMERE_X      = 53
EASTMERE_Y      = 8
VALEHAVEN_X     = 23
VALEHAVEN_Y     = 34
CASTLE_SITE_X   = 31
CASTLE_SITE_Y   = 12
DRAGON_SITE_X   = 51
DRAGON_SITE_Y   = 33

; overworld regions, selected by latitude
REGION_NORTHREACH = 0          ; rows 0..20
REGION_VALE       = 1          ; rows 21..43
REGION_SUNKEN     = 2          ; rows 44..63
NUM_REGIONS       = 3
REGION_ROW_VALE   = 21
REGION_ROW_SUNKEN = 44
REGION_ENC_SIZE   = 8          ; weighted entries per regional table
REGION_LATE_OFS   = NUM_REGIONS*REGION_ENC_SIZE

; handcrafted overworld discoveries and persistent flag bits
DISC_CACHE       = $01
DISC_CAIRN       = $02
DISC_WAYSTONE    = $04
DISC_LAIR_CHEST0 = $08          ; the lair's chests, once opened (lair_chest_*)
DISC_LAIR_CHEST1 = $10
LAIR_CHESTS      = 2
DISC_BARROW      = $20          ; the Barrow King slain, the First King's crown taken
DISC_GENTLE      = $80          ; a gentle quest (title E): bit 7, so BIT tests it
                                ; (combat.asm easy_half; set once, at the start)
CACHE_X          = 18
CACHE_Y          = 4
CAIRN_X          = 13
CAIRN_Y          = 25
WAYSTONE_X       = 24
WAYSTONE_Y       = 38
SHORTCUT_A_X     = 19          ; risky reed ford, west (shrine island)
SHORTCUT_A_Y     = 56
SHORTCUT_B_X     = 22          ; risky reed ford, east (the road side)
SHORTCUT_B_Y     = 56
SHORTCUT_HP_COST = 6
SHORTCUT_FOOD_COST = 20

; chest reward table types
REWARD_GOLD     = 0
REWARD_FOOD     = 1
REWARD_HEAL     = 2
REWARD_XP       = 3
REWARD_CURE     = 4
REWARD_EQUIP    = 5
REWARD_POTION   = 6
REWARD_TABLE_SIZE = 9
POTION_HEAL     = 20
START_HP        = 40            ; a new hero's health
LEVEL_HP        = 10            ; maximum health gained per level
LEVEL_MAX       = 12            ; highest level (check_levelup's 8-bit threshold)
REGEN_TURNS     = 4             ; turns per natural HP (fed, unpoisoned; guard x2)
POTION_MAX      = 9
FOOD_LOW_THRESHOLD = 25
HP_LOW_THRESHOLD = 10

; opening quest progression
QUEST_NONE      = 0             ; seek the castle and speak with the ruler
QUEST_FIND_KEY  = 1             ; recover the lost Wyrm Key
QUEST_HAVE_KEY  = 2             ; return to the ruler with the key
QUEST_DUNG_OPEN = 3             ; dragon's ward has been broken
QUEST_DRAGON_DEAD = 4           ; return to Aldren after defeating the dragon
QUEST_COMPLETE  = 5             ; Aldren has acknowledged the victory

; fixed audience-chamber landmark used for interaction and rendering
CASTLE_RULER_X  = 15
CASTLE_RULER_Y  = 2

; where the hero appears in a town: just north of the gate '+'
TOWN_ENTRY_X    = 15

; overworld and interior positions for the Wyrm Key quest
KEY_SITE_X      = 17
KEY_SITE_Y      = 56
BARROW_KING_X   = 16            ; his tomb's paving (barrow_src)
BARROW_KING_Y   = 16
WARDEN_X        = 27
WARDEN_Y        = 17
DRAGON_X        = 27
DRAGON_Y        = 18

; misc constants
space           = 32
ESC             = 27
CR              = 13

;----------------------------------------------------------------
; Zero-page allocation.  $00-$31 are largely free for the TEA;
; $32 (farfunct) is reserved by the system.  We use a contiguous
; block below it and a high block ($F0-$FE scratch pointers) the
; same way speedscript does.
;----------------------------------------------------------------
; 16-bit scratch pointers
ptr             = $10           ; general pointer (2)
ptr2            = $12           ; general pointer (2)
vptr            = $14           ; video text pointer (2)
cptr            = $16           ; video color pointer (2)
srcp            = $18           ; source pointer (2)
dstp            = $1A           ; dest pointer (2)
strp            = $1C           ; string pointer for prmsg (2)
numarg          = $1E           ; 16-bit number for displaynum (2)

; 8-bit scratch
tmp0            = $20
tmp1            = $21
tmp2            = $22
tmp3            = $23
cnt0            = $24
cnt1            = $25
colidx          = $26           ; saved column index
rowidx          = $27           ; saved row index
numspace        = $28           ; displaynum digit accumulator
keych           = $29           ; last key read
dx              = $2A           ; signed move delta x
dy              = $2B           ; signed move delta y
tgtx            = $2C           ; target tile x
tgty            = $2D           ; target tile y
tgttile         = $2E           ; tile code at target
monidx          = $2F           ; current monster index
seedlo          = $30           ; RNG state low
seedhi          = $31           ; RNG state high
; $32 = farfunct (system)
seed2lo         = $33           ; title timing counter low
seed2hi         = $34           ; title timing counter high
c2ptr           = $35           ; video second-color pointer (2), = vptr+$1000

;----------------------------------------------------------------
; Game state (in TEA RAM, defined as labels in wyrmhold.asm BSS area)
; declared here as equates is not possible; real storage is in the
; .SEGMENT "TEA" at the end of wyrmhold.asm.  See gamevars there.
;----------------------------------------------------------------

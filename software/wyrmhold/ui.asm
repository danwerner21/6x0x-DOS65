;______________________________________________________________________________
;  ui.asm - message log, stat panel, prompts, decimal output
;______________________________________________________________________________

;----------------------------------------------------------------
; displaynum - print the 16-bit value in numarg as decimal using
;              the firmware (honours CURCOLOR).  No leading spaces.
;              (adapted from speedscript displaynum)
;----------------------------------------------------------------
displaynum:
        LDY     #8              ; index into nums (5 entries x2 bytes)
@find:
        LDA     numarg+1
        CMP     nums+1,Y
        BCC     @next
        BNE     @start
        LDA     numarg
        CMP     nums,Y
        BCS     @start
@next:
        DEY
        DEY
        BNE     @find
@start:
        LDA     #'0'
        STA     numspace
@dig:
        LDA     numarg+1
        CMP     nums+1,Y
        BCC     @out
        BNE     @nocmp
        LDA     numarg
        SBC     nums,Y          ; carry set
        BCC     @out
        BCS     @sub
@nocmp:
        LDA     numarg
        SBC     nums,Y          ; carry set
@sub:
        INC     numspace
        STA     numarg
        LDA     numarg+1
        SBC     nums+1,Y
        STA     numarg+1
        JMP     @dig
@out:
        LDA     numspace
        JSR     putc
        DEY
        DEY
        BPL     @start
        RTS

; place value table (1,10,100,1000,10000) as 16-bit LE words
nums:
        .WORD   1
        .WORD   10
        .WORD   100
        .WORD   1000
        .WORD   10000

;----------------------------------------------------------------
; print a single 8-bit value (in A) as decimal.
;----------------------------------------------------------------
print_byte:
        STA     numarg
        LDA     #0
        STA     numarg+1
        JMP     displaynum

;----------------------------------------------------------------
; Message log: two lines at rows MSGY0 and MSGY0+1.
; msg_print scrolls the bottom line up and prints a new line.
;
;   msg_print:  IN A=lo,Y=hi of 0-terminated string
;----------------------------------------------------------------
msg_print:
        STA     strp
        STY     strp+1
; copy current bottom line (msgbuf1) up to (msgbuf0)
        LDX     #0
@up:
        LDA     msgbuf1,X
        STA     msgbuf0,X
        INX
        CPX     #SCRW
        BNE     @up
; copy new string into msgbuf1 (truncate/pad to SCRW)
        LDY     #0
@cp:
        LDA     (strp),Y
        BEQ     @padb
        STA     msgbuf1,Y
        INY
        CPY     #SCRW
        BNE     @cp
        JMP     @draw
@padb:
        LDA     #space
@pad:
        STA     msgbuf1,Y
        INY
        CPY     #SCRW
        BNE     @pad
@draw:
        JMP     msg_redraw

; (used by dialog below and the HUD further down)
; HUDAT col, color - start writing at column col of the current row
        .MACRO  HUDAT   col, colr
        LDA     #col
        STA     hcol
        LDA     #colr
        STA     hcolor
        .ENDMACRO

; HUDSTR label - write a 0-terminated string at the HUD cursor
        .MACRO  HUDSTR  label
        LDA     #<label
        LDY     #>label
        JSR     hud_puts
        .ENDMACRO

;----------------------------------------------------------------
; dialog - a speaker's window: their portrait (dlg_who) at double size
; over the bottom left of the map, and the text rows 20-23 as the
; speech box - the name (line 1 up to "Name: "), the words, a key
; prompt.  Waits for a key; then the HUD comes back and both lines
; are left in the message log.
;   IN: A/Y = line 1, dlg_l2 = line 2 (0 = none), dlg_who = DLG_*
;                                                    trashes A,X,Y
;----------------------------------------------------------------
; A speaker is a portrait (low byte) and a color offset for it (high
; byte: sprite flag bits 7-4, added to every pixel) - more faces from the
; two portraits, no new art.  Each offset keeps every pixel of its
; portrait off 0 (validate.py).
DLG_KING        = SP_PORT_KING_TL               ; King Aldren
DLG_FOLK        = SP_PORT_FOLK_TL               ; Eastmere folk
DLG_VALE        = SP_PORT_FOLK_TL + $9000       ; Valehaven folk: white-haired
DLG_SPIRIT      = SP_PORT_FOLK_TL + $E000       ; the Drowned Priestess: pale
DLG_WIGHT       = SP_PORT_KING_TL + $D000       ; the Barrow King: grave-green
DLG_X           = 8             ; portrait: two columns in from the left
DLG_Y           = 94            ; (64x64 steps), sitting on the text rows
DLG_TEXT        = 4             ; text column
DLG_NAMEMAX     = 24            ; "Name: " must start the line within this
        .assert SP_PORT_KING_BR = SP_PORT_KING_TL+3 && SP_PORT_FOLK_BR = SP_PORT_FOLK_TL+3, error, "portraits: four quarters"
dialog:
        STA     dlg_l1
        STY     dlg_l1+1
        JSR     msg_print       ; the log keeps the words
        LDA     dlg_l2+1
        BEQ     @one
        LDA     dlg_l2
        LDY     dlg_l2+1
        JSR     msg_print
@one:
; the speaker: "Name: " at the start of line 1
        STZ     dlg_name
        LDA     dlg_l1
        STA     strp
        LDA     dlg_l1+1
        STA     strp+1
        LDY     #0
@nm:
        LDA     (strp),Y
        BEQ     @noname
        CMP     #':'
        BNE     @nnext
        INY
        LDA     (strp),Y
        DEY
        CMP     #' '
        BEQ     @named
@nnext:
        INY
        CPY     #DLG_NAMEMAX
        BNE     @nm
@noname:
        LDY     #0
        BRA     @rows
@named:
        STY     dlg_name        ; the name's length
        INY                     ; the words start after ": "
        INY
@rows:
        STY     dlg_skip
        JSR     dlg_portrait
        JSR     vid_enter
        LDA     #HUDY0          ; the four text rows: one box
        JSR     hud_blank_row
        LDA     #HUDY0+1
        JSR     hud_blank_row
        LDA     #MSGY0
        JSR     hud_blank_row
        LDA     #MSGY0+1
        JSR     hud_blank_row
        LDA     #HUDY0          ; the name, in gold
        JSR     rowbase
        HUDAT   2, C_HUDLOC
        LDY     #0
@nput:
        CPY     dlg_name
        BEQ     @words
        LDA     (strp),Y
        JSR     hud_putc
        INY
        BRA     @nput
@words:
        LDA     #HUDY0+1        ; line 1's words
        JSR     rowbase
        HUDAT   DLG_TEXT, C_HUDVAL
        CLC
        LDA     strp
        ADC     dlg_skip
        STA     strp
        BCC     @w1
        INC     strp+1
@w1:
        JSR     hud_strp
        LDA     dlg_l2+1        ; line 2
        BEQ     @prompt
        LDA     #MSGY0
        JSR     rowbase
        HUDAT   DLG_TEXT, C_HUDVAL
        LDA     dlg_l2
        LDY     dlg_l2+1
        JSR     hud_puts
@prompt:
        LDA     #MSGY0+1        ; (never column 79 of the bottom row)
        JSR     rowbase
        HUDAT   66, C_HUDHINT
        HUDSTR  dlg_more
        JSR     vid_exit
        JSR     drainkeys       ; the T that opened it doesn't close it
        JSR     getkey_block
; close: portrait away, the HUD and the log back
        JSR     cg_enter
        LDA     #$01
        STA     VRAM_TEXT+VREG_SPRHOLD
        LDX     #3
@hide:
        LDY     dlg_spr,X
        LDA     #0
        STA     SPR_TABLE+5,Y
        DEX
        BPL     @hide
        LDA     #$02
        STA     VRAM_TEXT+VREG_SPRHOLD
        JSR     cg_exit
        JSR     sprites_update  ; the monsters' slots (3, 4) as they were
        JSR     draw_panel
        JMP     msg_redraw

; dlg_portrait - portrait dlg_who's four quarters on sprites 0, 1, 3, 4
; (in front of everything else; the hero is 2), double size.
dlg_portrait:
        JSR     cg_enter
        LDA     #$01
        STA     VRAM_TEXT+VREG_SPRHOLD
        LDA     dlg_tint        ; the speaker's colors
        ORA     #SPF_TTL
        STA     ttl_fl
        LDX     #0
@q:
        STX     ttl_q
        LDA     ttl_qx,X        ; (title.asm's quarter offsets and ttl_put)
        CLC
        ADC     #DLG_X
        STA     ttl_px
        STZ     ttl_px+1
        LDA     ttl_qy,X
        CLC
        ADC     #DLG_Y
        STA     ttl_py
        LDA     dlg_spr,X
        LSR     A               ; (table holds sprite*8)
        LSR     A
        LSR     A
        TAY
        TXA
        CLC
        ADC     dlg_who
        PHY
        PLX
        JSR     ttl_putf        ; (title.asm; ttl_fl as set above)
        LDX     ttl_q
        INX
        CPX     #4
        BNE     @q
        LDA     #$02
        STA     VRAM_TEXT+VREG_SPRHOLD
        JMP     cg_exit
dlg_spr:                        ; sprites 0, 1, 3, 4 (x8: table offsets)
        .BYTE   0*8, 1*8, 3*8, 4*8
dlg_more:
        .BYTE   "- any key -",0

;----------------------------------------------------------------
; dlg_pending - a speech raised during a turn (dlg_pend = SPK_*: a
; place entered, a boss waking or falling) is shown here, after the
; game loop's full_redraw, so the window opens over the map as it now
; stands.                                            trashes A,X,Y
;----------------------------------------------------------------
SPK_SPIRIT      = 1             ; the shrine, the Warden still there
SPK_KEY         = 2             ; the Warden falls
SPK_WAKE        = 3             ; the Barrow King wakes
SPK_CROWN       = 4             ; the Barrow King falls
SPK_COUNT       = 4
dlg_pending:
        LDX     dlg_pend
        BEQ     @none
        STZ     dlg_pend
        PHX
        JSR     sfx_talk
        PLX
        DEX
        LDA     spk_who,X
        STA     dlg_who
        LDA     spk_tint,X
        STA     dlg_tint
        TXA
        ASL     A
        TAX
        LDA     spk_l2,X
        STA     dlg_l2
        LDA     spk_l2+1,X
        STA     dlg_l2+1
        LDY     spk_l1+1,X
        LDA     spk_l1,X
        JMP     dialog
@none:
        RTS
spk_who:                        ; by SPK_* - 1
        .BYTE   <DLG_SPIRIT, <DLG_SPIRIT, <DLG_WIGHT, <DLG_WIGHT
spk_tint:
        .BYTE   >DLG_SPIRIT, >DLG_SPIRIT, >DLG_WIGHT, >DLG_WIGHT
spk_l1:
        .WORD   s_spirit1, s_key1, s_wake1, s_crown1
spk_l2:
        .WORD   s_spirit2, s_key2, 0, s_crown2
        .assert spk_tint - spk_who = SPK_COUNT && spk_l2 - spk_l1 = 2*SPK_COUNT, error, "a speech per SPK_*"

;----------------------------------------------------------------
; msg_redraw - blit both message buffers to the message rows via
;              direct VRAM (so it does not disturb the text cursor).
;----------------------------------------------------------------
msg_redraw:
        JSR     vid_enter
; row MSGY0 <- msgbuf0
        LDA     #MSGY0
        JSR     rowbase
        LDY     #0
@r0:
        LDA     msgbuf0,Y
        STA     (vptr),Y
        LDA     #C_MSGOLD
        STA     (cptr),Y
        INY
        CPY     #SCRW
        BNE     @r0
; row MSGY0+1 <- msgbuf1
        LDA     #MSGY0+1
        JSR     rowbase
        LDY     #0
@r1:
        LDA     msgbuf1,Y
        STA     (vptr),Y
        LDA     #C_MSG
        STA     (cptr),Y
        INY
        CPY     #SCRW
        BNE     @r1
        JMP     vid_exit

;----------------------------------------------------------------
; msg_clear - blank both message buffers and redraw.
;----------------------------------------------------------------
msg_clear:
        LDX     #0
        LDA     #space
@mc:
        STA     msgbuf0,X
        STA     msgbuf1,X
        INX
        CPX     #SCRW
        BNE     @mc
        JMP     msg_redraw

;----------------------------------------------------------------
; HUD - rows HUDY0 (stats) and HUDY0+1 (place, quest, status) on a
; night-blue bar, written straight to VRAM.  Both rows are repainted
; on every call, so no field ever needs padding.
;
;  row 20: [heart] HP [gauge 8] 34/40  [star] LV 3  XP 120  [coin] 45
;          [bread] 230  [potion] 2  [sword] Sword  [shield] Chain
;  row 21: Northreach   Quest: Seek Wyrmhold Castle  [key]  status
;----------------------------------------------------------------
; HUD field columns
HC_HEART        = 1
HC_HPLBL        = 3
HC_GAUGE        = 6
HC_HP           = 15
HC_STAR         = 23
HC_LVLBL        = 25
HC_LV           = 28
HC_XPLBL        = 31
HC_XP           = 34
HC_COIN         = 40
HC_GOLD         = 42
HC_BREAD        = 48
HC_FOOD         = 50
HC_POTION       = 56
HC_POTIONS      = 58
HC_SWORD        = 60
HC_WEAPON       = 62
HC_SHIELD       = 69
HC_ARMOR        = 71
HC_PLACE        = 1
HC_QUESTLBL     = 18
HC_QUEST        = 25
HC_KEY          = 49
HC_STATUS       = 52

draw_panel:
        JSR     vid_enter
; blank both HUD rows
        LDA     #HUDY0
        JSR     hud_blank_row
        LDA     #HUDY0+1
        JSR     hud_blank_row

;--- row 20: vitals and inventory ---
        LDA     #HUDY0
        JSR     rowbase
        HUDAT   HC_HEART, C_HUD_HEART
        LDA     #HG_HEART
        JSR     hud_putc
        HUDAT   HC_HPLBL, C_HUD
        HUDSTR  hl_hp
        HUDAT   HC_GAUGE, C_HPBAR
        JSR     hud_hp_gauge
        HUDAT   HC_HP, C_HUDVAL
        LDA     phealth
        JSR     hud_byte
        LDA     #'/'
        JSR     hud_putc
        LDA     pmaxhp
        JSR     hud_byte

        HUDAT   HC_STAR, C_HUD_GOLD
        LDA     #HG_STAR
        JSR     hud_putc
        HUDAT   HC_LVLBL, C_HUD
        HUDSTR  hl_lv
        HUDAT   HC_LV, C_HUDVAL
        LDA     plevel
        JSR     hud_byte
        HUDAT   HC_XPLBL, C_HUD
        HUDSTR  hl_xp
        HUDAT   HC_XP, C_HUDVAL
        COPY16  pxp, numarg
        JSR     hud_num

        HUDAT   HC_COIN, C_HUD_GOLD
        LDA     #HG_COIN
        JSR     hud_putc
        HUDAT   HC_GOLD, C_HUDVAL
        COPY16  pgold, numarg
        JSR     hud_num

        HUDAT   HC_BREAD, C_HUD_BREAD
        LDA     #HG_BREAD
        JSR     hud_putc
        HUDAT   HC_FOOD, C_HUDVAL
        COPY16  pfood, numarg
        JSR     hud_num

; Potions
        HUDAT   HC_POTION, C_HUD_POTION
        LDA     #HG_POTION
        JSR     hud_putc
        HUDAT   HC_POTIONS, C_HUDVAL
        LDA     ppotions
        JSR     hud_byte

        HUDAT   HC_SWORD, C_HUD_SWORD
        LDA     #HG_SWORD
        JSR     hud_putc
        HUDAT   HC_WEAPON, C_HUDVAL
        LDA     pweapon
        JSR     name_weapon     ; strp -> name
        JSR     hud_strp

        HUDAT   HC_SHIELD, C_HUD_SHIELD
        LDA     #HG_SHIELD
        JSR     hud_putc
        HUDAT   HC_ARMOR, C_HUDVAL
        LDA     parmor
        JSR     name_armor
        JSR     hud_strp

;--- row 21: place, quest, status ---
        LDA     #HUDY0+1
        JSR     rowbase
        HUDAT   HC_PLACE, C_HUDLOC
        LDA     loc
        JSR     name_loc
        JSR     hud_strp
        HUDAT   HC_QUESTLBL, C_HUD
        HUDSTR  hl_quest
        HUDAT   HC_QUEST, C_HUDVAL
        LDA     queststate
        JSR     name_objective
        JSR     hud_strp
        LDA     queststate
        CMP     #QUEST_HAVE_KEY
        BNE     @nokey
        HUDAT   HC_KEY, C_HUD_GOLD
        LDA     #HG_KEY
        JSR     hud_putc
@nokey:

; Current status (most urgent first)
        HUDAT   HC_STATUS, C_HUDHINT
        LDA     poison_turns
        BEQ     @healthy
        LDA     #C_STATUSWARN
        STA     hcolor
        LDA     #HG_SKULL
        JSR     hud_putc
        INC     hcol
        HUDSTR  status_poison
        LDA     poison_turns
        JSR     hud_byte
        JMP     @status_done
@healthy:
        LDA     phealth
        CMP     #HP_LOW_THRESHOLD+1
        BCS     @food_status
        LDA     #C_STATUSWARN
        STA     hcolor
        HUDSTR  status_hp_low
        JMP     @status_done
@food_status:
        LDA     pfood+1
        BNE     @terrain_status
        LDA     pfood
        CMP     #FOOD_LOW_THRESHOLD+1
        BCS     @terrain_status
        LDA     #C_STATUSWARN
        STA     hcolor
        HUDSTR  status_food_low
        JMP     @status_done
@terrain_status:
        LDA     loc
        BNE     @plain_healthy
        LDA     px
        STA     tgtx
        LDA     py
        STA     tgty
        JSR     tileat
        LDA     tgttile
        CMP     #T_ROAD
        BEQ     @road
        CMP     #T_BRIDGE
        BEQ     @road
        CMP     #T_FOREST
        BEQ     @forest
        CMP     #T_HILLS
        BEQ     @hills
        CMP     #T_MARSH
        BEQ     @marsh
@plain_healthy:
        HUDSTR  status_healthy
        JMP     @status_done
@road:
        HUDSTR  status_road
        JMP     @status_done
@forest:
        HUDSTR  status_forest
        JMP     @status_done
@hills:
        HUDSTR  status_hills
        JMP     @status_done
@marsh:
        HUDSTR  status_marsh
@status_done:
        JMP     vid_exit

;----------------------------------------------------------------
; HUD helpers.  All run between vid_enter and vid_exit, with vptr /
; cptr set by rowbase for the current row.  hcol = next column,
; hcolor = color byte for the next characters.
;----------------------------------------------------------------
; hud_blank_row - A = row: fill it with spaces in the HUD bar color
hud_blank_row:
        JSR     rowbase
        LDY     #0
@b:
        LDA     #space
        STA     (vptr),Y
        LDA     #C_HUD
        STA     (cptr),Y
        INY
        CPY     #SCRW
        BNE     @b
        RTS

; hud_putc - A = glyph at hcol, advance.  Keeps X.
hud_putc:
        PHY
        LDY     hcol
        STA     (vptr),Y
        LDA     hcolor
        STA     (cptr),Y
        INC     hcol
        PLY
        RTS

; hud_puts - A/Y = 0-terminated string.  hud_strp - string at strp.
hud_puts:
        STA     strp
        STY     strp+1
hud_strp:
        LDY     #0
@l:
        LDA     (strp),Y
        BEQ     @d
        JSR     hud_putc
        INY
        BNE     @l
@d:
        RTS

; hud_byte - A as decimal.  hud_num - numarg as decimal.
hud_byte:
        STA     numarg
        LDA     #0
        STA     numarg+1
hud_num:
        JSR     num_to_str
        LDA     #<numbuf
        LDY     #>numbuf
        JMP     hud_puts

; hud_hp_gauge - 8 cells, HUD_GAUGE_STEPS steps for phealth/pmaxhp.
; Color: poisoned green, low HP flame, otherwise C_HPBAR (crimson).
hud_hp_gauge:
        LDA     poison_turns
        BEQ     @notpois
        LDA     #C_HPBAR_POISON
        STA     hcolor
        BRA     @steps
@notpois:
        LDA     phealth
        CMP     #HP_LOW_THRESHOLD+1
        BCS     @steps
        LDA     #C_HPBAR_LOW
        STA     hcolor
@steps:
; filled = phealth * 56 / pmaxhp  (phealth*56 = phealth*64 - phealth*8)
        LDA     pmaxhp
        BEQ     @full           ; no max yet - never divide by 0
        LDA     phealth
        CMP     pmaxhp
        BCS     @full
        STA     numarg
        LDA     #0
        STA     numarg+1
        LDX     #3
@x8:
        ASL     numarg
        ROL     numarg+1
        DEX
        BNE     @x8             ; numarg = hp*8
        LDA     numarg
        STA     tmp1
        LDA     numarg+1
        STA     tmp2            ; tmp2:tmp1 = hp*8
        ASL     numarg
        ROL     numarg+1
        ASL     numarg
        ROL     numarg+1
        ASL     numarg
        ROL     numarg+1        ; numarg = hp*64
        SEC
        LDA     numarg
        SBC     tmp1
        STA     numarg
        LDA     numarg+1
        SBC     tmp2
        STA     numarg+1        ; numarg = hp*56
        LDA     pmaxhp
        JSR     div16_8         ; numarg = hp*56/max (< 56)
        LDA     numarg
        BNE     @have
        LDA     phealth
        BEQ     @have           ; truly empty
        LDA     #1              ; alive: show at least one step
        BRA     @have
@full:
        LDA     #HUD_GAUGE_STEPS
@have:
        STA     tmp3            ; steps still to draw
        LDX     #8
@cell:
        LDA     tmp3
        CMP     #7
        BCC     @part
        LDA     #7
@part:
        STA     tmp1            ; this cell's steps (0-7)
        CLC
        ADC     #HG_GAUGE0
        JSR     hud_putc        ; keeps X
        SEC
        LDA     tmp3
        SBC     tmp1
        STA     tmp3
        DEX
        BNE     @cell
        RTS

;----------------------------------------------------------------
; num_to_str - numarg as decimal, no leading zeros, into numbuf
; (0-terminated).  Destroys numarg; trashes A,X,Y,tmp0,tmp1.
;----------------------------------------------------------------
num_to_str:
        LDX     #0              ; output index
        LDY     #8              ; place: 10000 (nums+8)
        STZ     tmp1            ; set once a digit has been written
@place:
        STZ     tmp0            ; digit
@sub:
        LDA     numarg+1
        CMP     nums+1,Y
        BCC     @emit
        BNE     @do
        LDA     numarg
        CMP     nums,Y
        BCC     @emit
@do:
        SEC
        LDA     numarg
        SBC     nums,Y
        STA     numarg
        LDA     numarg+1
        SBC     nums+1,Y
        STA     numarg+1
        INC     tmp0
        BRA     @sub
@emit:
        LDA     tmp0
        ORA     tmp1
        BNE     @put
        CPY     #0
        BNE     @next           ; leading zero (the units digit always prints)
@put:
        LDA     tmp0
        ORA     #'0'
        STA     numbuf,X
        INX
        LDA     #1
        STA     tmp1
@next:
        DEY
        DEY
        BPL     @place
        STZ     numbuf,X
        RTS

;----------------------------------------------------------------
; div16_8 - numarg = numarg / A (A > 0); remainder in A.
; trashes X, tmp0.
;----------------------------------------------------------------
div16_8:
        STA     tmp0
        LDA     #0
        LDX     #16
@l:
        ASL     numarg
        ROL     numarg+1
        ROL     A
        BCS     @sub            ; 9-bit partial remainder: always >= divisor
        CMP     tmp0
        BCC     @no
@sub:
        SBC     tmp0            ; carry is set on both paths
        INC     numarg          ; quotient bit (bit 0 is 0 after ASL)
@no:
        DEX
        BNE     @l
        RTS

;----------------------------------------------------------------
; name_weapon / name_armor / name_loc - set strp to a name string
;   IN: A = index
;----------------------------------------------------------------
name_weapon:
        ASL     A
        TAX
        LDA     wpn_names,X
        STA     strp
        LDA     wpn_names+1,X
        STA     strp+1
        RTS
name_armor:
        ASL     A
        TAX
        LDA     arm_names,X
        STA     strp
        LDA     arm_names+1,X
        STA     strp+1
        RTS
name_loc:
        CMP     #LOC_WORLD
        BNE     @not_world
        LDA     py
        JSR     region_from_y
        ASL     A
        TAX
        LDA     region_names,X
        STA     strp
        LDA     region_names+1,X
        STA     strp+1
        RTS
@not_world:
        CMP     #LOC_TOWN
        BNE     @interior
        LDA     town_id
        ASL     A
        TAX
        LDA     town_names,X
        STA     strp
        LDA     town_names+1,X
        STA     strp+1
        RTS
@interior:
        ASL     A
        TAX
        LDA     loc_names,X
        STA     strp
        LDA     loc_names+1,X
        STA     strp+1
        RTS
name_objective:
        ASL     A
        TAX
        LDA     objective_names,X
        STA     strp
        LDA     objective_names+1,X
        STA     strp+1
        RTS

;----------------------------------------------------------------
; In-game help panel. Opening and closing it consumes no game turn.
;----------------------------------------------------------------
HELP_X0         = 16            ; a framed panel on text page 2 (p2_box)
HELP_X1         = 63
HELP_Y0         = 2
HELP_Y1         = 21
HELP_TX         = HELP_X0+3

help_menu:
        JSR     page2_show      ; the panel has text page 2 to itself
        JSR     help_draw
        JSR     drainkeys       ; do not close on a buffered '?' repeat
        JSR     getkey_block
        JMP     page2_hide      ; the map underneath is untouched

help_draw:
; the frame and its rules, then the words between them
        LDX     #P2F_HELP
        JSR     p2_box
        LDA     #C_SHOPTTL
        STA     CURCOLOR
        LDX     #HELP_X0+14
        LDY     #HELP_Y0+1
        JSR     locate
        LDA     #HG_STAR
        JSR     putc
        LDA     #' '
        JSR     putc
        PRINTMSG help_title
        LDA     #' '
        JSR     putc
        LDA     #HG_STAR
        JSR     putc

        LDA     #C_SHOPTXT
        STA     CURCOLOR
        LDX     #HELP_TX
        LDY     #HELP_Y0+4
        JSR     locate
        PRINTMSG help_move
        LDX     #HELP_TX
        LDY     #HELP_Y0+5
        JSR     locate
        PRINTMSG help_actions
        LDX     #HELP_TX
        LDY     #HELP_Y0+6
        JSR     locate
        PRINTMSG help_combat
        LDX     #HELP_TX
        LDY     #HELP_Y0+9
        JSR     locate
        PRINTMSG help_terrain1
        LDX     #HELP_TX
        LDY     #HELP_Y0+10
        JSR     locate
        PRINTMSG help_terrain2
        LDX     #HELP_TX
        LDY     #HELP_Y0+11
        JSR     locate
        PRINTMSG help_status
        LDX     #HELP_TX
        LDY     #HELP_Y0+12
        JSR     locate
        PRINTMSG help_shop
        LDX     #HELP_TX
        LDY     #HELP_Y0+14
        JSR     locate
        PRINTMSG help_objective
        LDA     queststate
        JSR     name_objective
        LDA     strp
        LDY     strp+1
        JSR     prmsg
        JSR     help_found_line

        LDA     #C_SHOPST
        STA     CURCOLOR
        LDX     #HELP_TX
        LDY     #HELP_Y1-2
        JSR     locate
        PRINTMSG help_return
        LDA     #C_SHOPTTL
        STA     CURCOLOR
        LDX     #HELP_X1-17
        LDY     #HELP_Y1-1
        JSR     locate
        PRINTMSG ttl_version
        BIT     discovery_flags ; DISC_GENTLE (bit 7)
        BPL     @hard
        LDX     #HELP_TX
        LDY     #HELP_Y1-1
        JSR     locate
        PRINTMSG help_gentle
@hard:
        RTS

;----------------------------------------------------------------
; help_found_line - the field guide's quest notes: "Found: " and what
; the journey has turned up (discovery_flags; the Wyrm Key while it
; is carried), in the order a journey meets them.  At most 41 letters.
;----------------------------------------------------------------
HN_COUNT        = 5
help_found_line:
        LDX     #HELP_TX
        LDY     #HELP_Y0+15
        JSR     locate
        PRINTMSG help_found
        STZ     hn_n
        STZ     hn_i
@it:
        LDX     hn_i
        LDA     hn_mask,X
        BEQ     @key
        AND     discovery_flags
        BEQ     @next
        BRA     @have
@key:
        LDA     queststate      ; the key: only while it is carried
        CMP     #QUEST_HAVE_KEY
        BNE     @next
@have:
        LDA     hn_n
        BEQ     @first
        PRINTMSG help_comma
@first:
        INC     hn_n
        LDX     hn_i
        LDA     hn_lo,X
        LDY     hn_hi,X
        JSR     prmsg
@next:
        INC     hn_i
        LDA     hn_i
        CMP     #HN_COUNT
        BNE     @it
        LDA     hn_n
        BNE     @done
        PRINTMSG help_none
@done:
        RTS
hn_mask:                        ; 0: the Wyrm Key (queststate)
        .BYTE   DISC_CACHE, DISC_CAIRN, DISC_WAYSTONE, 0, DISC_BARROW
hn_lo:
        .BYTE   <hn_cache, <hn_cairn, <hn_stone, <hn_key, <hn_crown
hn_hi:
        .BYTE   >hn_cache, >hn_cairn, >hn_stone, >hn_key, >hn_crown
        .assert hn_lo - hn_mask = HN_COUNT && hn_hi - hn_lo = HN_COUNT, error, "a name per note"
hn_n:                           ; notes printed so far
        .BYTE   0
hn_i:
        .BYTE   0
hn_cache:
        .BYTE   "Cache",0
hn_cairn:
        .BYTE   "Cairn",0
hn_stone:
        .BYTE   "Waystone",0
hn_key:
        .BYTE   "Key",0
hn_crown:
        .BYTE   "Crown",0

;----------------------------------------------------------------
; yorn - wait for a Y/N keypress.  Returns Z=1 if Yes (A='Y').
;----------------------------------------------------------------
yorn:
@wait:
        JSR     getkey_block
        CMP     #'Y'
        BEQ     @yes
        CMP     #'y'
        BEQ     @yes
        CMP     #'N'
        BEQ     @no
        CMP     #'n'
        BEQ     @no
        JSR     sfx_blocked
        PRINTMSG_MSG yorn_badkey
        JMP     @wait
@yes:
        LDA     #0              ; Z=1
        RTS
@no:
        LDA     #1              ; Z=0
        RTS

;----------------------------------------------------------------
; getkey_block - block until a key is pressed; return it in A.
;----------------------------------------------------------------
getkey_block:                   ; (a frame per poll: the sound plays on)
@gk:
        FARCALL FC_CHRIN
        CMP     #$FF
        BNE     @got
        JSR     frame_wait
        BRA     @gk
@got:
        RTS

;----------------------------------------------------------------
; getkey - non-blocking read; A=key or 0 if none.
;----------------------------------------------------------------
getkey:
        FARCALL FC_CHRIN
        CMP     #$FF
        BNE     @got
        LDA     #0
@got:
        RTS

;----------------------------------------------------------------
; drainkeys - consume and discard all buffered keystrokes.
;----------------------------------------------------------------
drainkeys:
@dk:
        FARCALL FC_CHRIN
        CMP     #$FF
        BNE     @dk             ; got a key - keep draining
        RTS

;----------------------------------------------------------------
; HUD labels and name tables
;----------------------------------------------------------------
hl_hp:
        .BYTE   "HP",0
hl_lv:
        .BYTE   "LV",0
hl_xp:
        .BYTE   "XP",0
hl_quest:
        .BYTE   "Quest:",0
status_healthy:
        .BYTE   "Healthy",0
status_poison:
        .BYTE   "Poison: ",0
status_food_low:
        .BYTE   "Food low",0
status_hp_low:
        .BYTE   "HP low",0
status_road:
        .BYTE   "Road: saves ration",0
status_forest:
        .BYTE   "Forest cover",0
status_hills:
        .BYTE   "High ground +2",0
status_marsh:
        .BYTE   "Marsh: costly",0

wpn_names:
        .WORD   wn0, wn1, wn2, wn3
wn0:
        .BYTE   "Fists",0
wn1:
        .BYTE   "Dagger",0
wn2:
        .BYTE   "Sword",0
wn3:
        .BYTE   "Axe",0

arm_names:
        .WORD   an0, an1, an2, an3
an0:
        .BYTE   "Clothes",0
an1:
        .BYTE   "Leather",0
an2:
        .BYTE   "Chain",0
an3:
        .BYTE   "Plate",0

loc_names:
        .WORD   ln0, ln1, ln2, ln3, ln4
ln0:
        .BYTE   "Wyrmhold",0
ln1:
        .BYTE   "Town",0
ln2:
        .BYTE   "Dungeon",0
ln3:
        .BYTE   "Wyrmhold Castle",0
ln4:
        .BYTE   "Sunken Shrine",0

region_names:
        .WORD   rn0, rn1, rn2
rn0:
        .BYTE   "Northreach",0
rn1:
        .BYTE   "Wyrmhold Vale",0
rn2:
        .BYTE   "Sunken March",0

town_names:
        .WORD   tn0, tn1
tn0:
        .BYTE   "Eastmere",0
tn1:
        .BYTE   "Valehaven",0

objective_names:
        .WORD   obj0, obj1, obj2, obj3, obj4, obj5
obj0:
        .BYTE   "Seek Wyrmhold Castle",0
obj1:
        .BYTE   "Find the Wyrm Key",0
obj2:
        .BYTE   "Return to the ruler",0
obj3:
        .BYTE   "Enter the dragon's lair",0
obj4:
        .BYTE   "Return to King Aldren",0
obj5:
        .BYTE   "The realm is saved",0

help_title:
        .BYTE   "- FIELD GUIDE -",0
help_move:
        .BYTE   "Move: W A S D or H J K L  M:sound",0
help_actions:
        .BYTE   "G:guard T:use P:potion V:save Q:quit",0
help_combat:
        .BYTE   "Bump to attack. Wounds mend; G rests.",0
help_terrain1:
        .BYTE   "Roads save food; forests conceal.",0
help_terrain2:
        .BYTE   "Hills aid attacks; marshes are risky.",0
help_status:
        .BYTE   "Yellow status warns of danger.",0
help_objective:
        .BYTE   "Objective: ",0
help_shop:
        .BYTE   "Shops show gear traits; sell supplies.",0
help_found:
        .BYTE   "Found: ",0
help_comma:
        .BYTE   ", ",0
help_none:
        .BYTE   "nothing yet",0
help_gentle:
        .BYTE   "Gentle quest",0
help_return:
        .BYTE   "Press any key to return to map",0

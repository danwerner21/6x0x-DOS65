;______________________________________________________________________________
;  barrow.asm - the Barrow of the First King (Next Plan step 5): an
;  optional crypt beneath the hilltop cairn.  T on the cairn goes down;
;  skeletons keep it, and the Barrow King (a giant skeleton: the
;  skeleton's art at double size) wears the First King's crown.  Taking
;  it is remembered in discovery_flags (DISC_BARROW, so saves keep it)
;  and changes King Aldren's last words and the victory screen.
;______________________________________________________________________________

;----------------------------------------------------------------
; enter_barrow - from the cairn (overworld_use).
;----------------------------------------------------------------
enter_barrow:
        JSR     save_overworld_monsters
        JSR     sfx_door
        JSR     decode_barrow
        LDA     #LOC_BARROW
        STA     loc
        LDA     #BARROWW
        STA     locw
        LDA     #BARROWH
        STA     loch
        LDA     px
        STA     owretx
        LDA     py
        STA     owrety
; begin just east of the stairs up '<' (at 1,1)
        LDA     #2
        STA     px
        LDA     #1
        STA     py
        JSR     spawn_barrow_monsters
        LDA     #1
        STA     did_move
        LDA     discovery_flags
        AND     #DISC_BARROW
        BNE     @quiet
        PRINTMSG_MSG m_barrow1
        PRINTMSG_MSG m_barrow2
        RTS
@quiet:
        PRINTMSG_MSG m_barrow_empty
        RTS

;----------------------------------------------------------------
; spawn_barrow_monsters - the King and his guard, until he falls.
;----------------------------------------------------------------
spawn_barrow_monsters:
        JSR     mon_clear_all
        LDA     discovery_flags
        AND     #DISC_BARROW
        BNE     @done
        LDA     #BARROW_KING_X
        STA     tgtx
        LDA     #BARROW_KING_Y
        STA     tgty
        LDA     #M_BARROW_KING
        JSR     mon_spawn
        LDX     #BARROW_GUARDS-1
@g:
        PHX
        LDA     barrow_guard_x,X
        STA     tgtx
        LDA     barrow_guard_y,X
        STA     tgty
        LDA     #M_SKELETON
        JSR     mon_spawn
        PLX
        DEX
        BPL     @g
@done:
        RTS

BARROW_GUARDS   = 6
barrow_guard_x:
        .BYTE   5, 20, 8, 21, 12, 20
barrow_guard_y:
        .BYTE   3, 3, 9, 8, 16, 16

;----------------------------------------------------------------
; king_act - the Barrow King sits until the hero comes within
; KING_WAKE tiles, then rises with a cry; awake, he fights like any
; other (mon_step_or_attack).
;----------------------------------------------------------------
KING_WAKE       = 4
king_act:
        LDX     monidx
        LDA     mon_state,X
        BNE     @awake
        SEC
        LDA     px
        SBC     mon_x,X
        JSR     abs_a
        CMP     #KING_WAKE+1
        BCS     @done
        LDX     monidx
        SEC
        LDA     py
        SBC     mon_y,X
        JSR     abs_a
        CMP     #KING_WAKE+1
        BCS     @done
        LDX     monidx
        LDA     #1
        STA     mon_state,X
        JSR     sfx_wake
        JSR     fx_shake
        LDA     #SPK_WAKE       ; he speaks (after the redraw)
        STA     dlg_pend
@awake:
        JMP     mon_step_or_attack
@done:
        RTS

;----------------------------------------------------------------
; award_barrow - the Barrow King has fallen: the crown, his gold, his
; vigor (+KING_HP maximum health, healed), remembered for good.
;----------------------------------------------------------------
KING_HP         = 10
KING_GOLD       = 100
award_barrow:
        LDA     discovery_flags
        ORA     #DISC_BARROW
        STA     discovery_flags
        CLC
        LDA     pmaxhp
        ADC     #KING_HP
        STA     pmaxhp
        STA     phealth
        STZ     poison_turns
        CLC
        LDA     pgold
        ADC     #KING_GOLD
        STA     pgold
        LDA     pgold+1
        ADC     #0
        STA     pgold+1
        JSR     jg_quest
        LDA     #SPK_CROWN      ; his last words, and the reward
        STA     dlg_pend
        RTS

;----------------------------------------------------------------
; Barrow messages
;----------------------------------------------------------------
m_cairn_stair:
        .BYTE   "Beneath the cairn a stair descends. Press T to go down.",0
m_barrow1:
        .BYTE   "The Barrow of the First King. Dust, bones, and old iron.",0
m_barrow2:
        .BYTE   "Something vast sleeps at the barrow's heart.",0
m_barrow_empty:
        .BYTE   "The barrow is still. The First King rests at last.",0
; the Barrow King's speeches (ui.asm dlg_pending): dialog lines, so
; below $A000 - never high.asm
s_wake1:
        .BYTE   "Barrow King: Who breaks the sleep of the First King? Kneel, thief, and die!",0
s_crown1:
        .BYTE   "Barrow King: At last... rest. Take my crown, heir, and rule better than I.",0
s_crown2:
        .BYTE   "Old strength fills thee: +10 maximum health, and 100 gold.",0

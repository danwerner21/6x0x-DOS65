;______________________________________________________________________________
;  castle.asm - Wyrmhold Castle interaction and opening commission
;______________________________________________________________________________

;----------------------------------------------------------------
; castle_use - contextual USE action inside the audience chamber.
;----------------------------------------------------------------
castle_use:
        JSR     ruler_adjacent
        BCS     @ruler
        JSR     sfx_blocked
        PRINTMSG_MSG c_approach
        RTS
@ruler:
        LDA     queststate
        CMP     #QUEST_NONE
        BEQ     @commission
        CMP     #QUEST_FIND_KEY
        BEQ     @reminder
        CMP     #QUEST_HAVE_KEY
        BEQ     @unlock
        CMP     #QUEST_DRAGON_DEAD
        BNE     @open
        JMP     @finale         ; (too far to branch past the speeches)
@open:
; QUEST_DUNG_OPEN while the dragon still lives
        JSR     sfx_talk
        JMP     castle_open
@commission:
        LDA     #QUEST_FIND_KEY
        STA     queststate
        JSR     jg_quest
        DIALOG  DLG_KING, c_commission1, c_commission2
        RTS
@reminder:
        JSR     sfx_talk
        JMP     castle_remind
@unlock:
        LDA     #QUEST_DUNG_OPEN
        STA     queststate
; royal reward: full healing and fresh provisions
        LDA     pmaxhp
        STA     phealth
        LDA     #0
        STA     poison_turns
        CLC
        LDA     pfood
        ADC     #100
        STA     pfood
        LDA     pfood+1
        ADC     #0
        STA     pfood+1
        JSR     sfx_door
        DIALOG  DLG_KING, c_unlock1, c_unlock2
        RTS
@finale:
        LDA     #QUEST_COMPLETE
        STA     queststate
        LDA     #1
        STA     bosskilled
        JSR     jg_quest
        LDA     discovery_flags
        AND     #DISC_BARROW
        BNE     @crowned
        DIALOG  DLG_KING, c_finale1, c_finale2
        RTS
@crowned:
        DIALOG  DLG_KING, c_finale1, c_finale_crown
        RTS

;----------------------------------------------------------------
; castle_remind / castle_open - Aldren's words while the key is sought
; and while the lair stands open; he greets the First King's crown
; (DISC_BARROW) when the hero has it.
;----------------------------------------------------------------
castle_remind:
        LDA     discovery_flags
        AND     #DISC_BARROW
        BNE     @crowned
        DIALOG  DLG_KING, c_reminder1, c_reminder2
        RTS
@crowned:
        DIALOG  DLG_KING, c_crowned1, c_crowned_key
        RTS
castle_open:
        LDA     discovery_flags
        AND     #DISC_BARROW
        BNE     @crowned
        DIALOG  DLG_KING, c_open, 0
        RTS
@crowned:
        DIALOG  DLG_KING, c_open, c_open_crown
        RTS

;----------------------------------------------------------------
; ruler_adjacent - C=1 if player is orthogonally adjacent to the
; ruler's throne. The throne itself is a wall and cannot be entered.
;----------------------------------------------------------------
ruler_adjacent:
        LDA     px
        CMP     #CASTLE_RULER_X
        BNE     @side
        LDA     py
        CMP     #CASTLE_RULER_Y-1
        BEQ     @yes
        CMP     #CASTLE_RULER_Y+1
        BEQ     @yes
        CLC
        RTS
@side:
        LDA     py
        CMP     #CASTLE_RULER_Y
        BNE     @no
        LDA     px
        CMP     #CASTLE_RULER_X-1
        BEQ     @yes
        CMP     #CASTLE_RULER_X+1
        BEQ     @yes
@no:
        CLC
        RTS
@yes:
        SEC
        RTS

;----------------------------------------------------------------
; Audience chamber messages
;----------------------------------------------------------------
c_commission1:
        .BYTE   "King Aldren: A wyrm stirs beneath the eastern peaks.",0
c_commission2:
        .BYTE   "Recover the Wyrm Key from the Sunken Shrine in the southern marshes.",0
c_reminder1:
        .BYTE   "King Aldren: Seek the Sunken Shrine in the southern marshes.",0
c_reminder2:
        .BYTE   "Search the realm, then return to me with the key.",0
c_crowned1:
        .BYTE   "King Aldren: The First King's crown, out of the barrow! Thou art bold.",0
c_crowned_key:
        .BYTE   "Yet the Wyrm Key lies lost in the Sunken Shrine, in the southern marsh.",0
c_open_crown:
        .BYTE   "Wear the First King's crown into the lair, and let the dragon see it.",0
c_unlock1:
        .BYTE   "King Aldren raises the Wyrm Key. The ancient ward breaks!",0
c_unlock2:
        .BYTE   "Thou art healed and provisioned. Enter the dragon's lair!",0
c_open:
        .BYTE   "King Aldren: The way is open. Wyrmhold stands with thee.",0
c_finale1:
        .BYTE   "King Aldren: The wyrm is slain. The realm breathes freely!",0
c_finale2:
        .BYTE   "Rise, Champion of Wyrmhold. Thy courage shall be remembered.",0
c_finale_crown:
        .BYTE   "The First King's crown! Rise, Champion, heir to the old throne.",0

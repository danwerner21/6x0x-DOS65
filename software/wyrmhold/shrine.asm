;______________________________________________________________________________
;  shrine.asm - Sunken Shrine transition and Wyrm Key reward
;______________________________________________________________________________

;----------------------------------------------------------------
; enter_shrine - enter the southern-marsh quest location.
;----------------------------------------------------------------
enter_shrine:
        JSR     sfx_door
        JSR     decode_shrine
        LDA     #LOC_SHRINE
        STA     loc
        LDA     #SHRINEW
        STA     locw
        LDA     #SHRINEH
        STA     loch
        LDA     px
        STA     owretx
        LDA     py
        STA     owrety
; begin just east of the stairs-up tile
        LDA     #2
        STA     px
        LDA     #1
        STA     py
        JSR     spawn_shrine_monsters
        LDA     #1
        STA     did_move
        LDA     queststate
        CMP     #QUEST_FIND_KEY
        BNE     @quiet
        LDA     #SPK_SPIRIT     ; the Drowned Priestess (after the redraw)
        STA     dlg_pend
        RTS
@quiet:
        PRINTMSG_MSG m_shrine_empty
        RTS

;----------------------------------------------------------------
; award_wyrm_key - called when the Wyrm Warden dies.
;----------------------------------------------------------------
award_wyrm_key:
        LDA     queststate
        CMP     #QUEST_FIND_KEY
        BNE     @done
        LDA     #QUEST_HAVE_KEY
        STA     queststate
        JSR     jg_item         ; the Wyrm Key
        LDA     #SPK_KEY        ; the Priestess hands it over
        STA     dlg_pend
@done:
        RTS

;----------------------------------------------------------------
; Shrine and sealed-lair messages (the log lines are in high.asm)
;----------------------------------------------------------------
; The Drowned Priestess's speeches (ui.asm dlg_pending): dialog lines,
; read while the video is paged in, so below $A000 - never high.asm.
s_spirit1:
        .BYTE   "Drowned Priestess: Black water took my shrine; its Warden keeps the Key.",0
s_spirit2:
        .BYTE   "It strides twice to thy once. Let it come to thee, and guard (G) when hurt.",0
s_key1:
        .BYTE   "Drowned Priestess: The Warden is fallen, and the lost Wyrm Key is thine!",0
s_key2:
        .BYTE   "Bear it to King Aldren at Wyrmhold Castle. My waters may rest now.",0

;______________________________________________________________________________
;  save.asm - one saved journey in WYRMHOLD.SAV (improvements.md, Next
;  Plan step 1).
;
;  The file is one 128-byte record:
;     "WYRMSAV", SAVE_VERSION, ow_sum (2), the state block (SAVE_LEN
;     bytes, px .. attack_flags in wyrmhold.asm), a check byte, $1A pad
;  The hero saves only outdoors (V).  The overworld never changes in play
;  and every interior is rebuilt when it is entered, so the state block is
;  the whole journey; the monsters about are spawned afresh on loading.
;  ow_sum is a sum of the decoded overworld, so a save from a build with a
;  different map is refused rather than dropping the hero into the sea.
;
;  save_read runs once at start-up and leaves the record in gfx_buf; the
;  title offers C (continue) when it is good, and save_apply copies it in.
;______________________________________________________________________________

PEM_DELETE      = 19
PEM_WRITESEQ    = 21
PEM_MAKE        = 22

SAVE_VERSION    = 1             ; bump when the state block changes
SAVE_LEN        = did_move - px ; the state block: px .. attack_flags
SV_HDR          = 10            ; magic (7), version, ow_sum (2)
SV_SUM          = SV_HDR + SAVE_LEN     ; the check byte
        .assert SV_SUM < 128, error, "the save must fit one record"
        .assert OWW*OWH = 16*256, error, "world_sum sums 16 pages"

;----------------------------------------------------------------
; world_sum - ow_sum = a rotating 16-bit sum of the decoded overworld.
; Run once, after decode_world.                         trashes A,X,Y
;----------------------------------------------------------------
world_sum:
        LDA     #<owmap
        STA     ptr
        LDA     #>owmap
        STA     ptr+1
        STZ     ow_sum
        STZ     ow_sum+1
        LDX     #16
        LDY     #0
@l:
        ASL     ow_sum          ; rotate left one bit, so the order of
        ROL     ow_sum+1        ; the tiles counts, not only their mix
        BCC     @add
        INC     ow_sum
@add:
        LDA     (ptr),Y
        CLC
        ADC     ow_sum
        STA     ow_sum
        BCC     @n
        INC     ow_sum+1
@n:
        INY
        BNE     @l
        INC     ptr+1
        DEX
        BNE     @l
        RTS

;----------------------------------------------------------------
; save_read - read WYRMHOLD.SAV into gfx_buf; sv_ok = 1 if it is a
; good save for this build.  Start-up only (after gfx_load and
; world_sum).                                           trashes A,X,Y
;----------------------------------------------------------------
save_read:
        STZ     sv_ok
        JSR     sv_fcb
        LDX     #PEM_OPEN
        JSR     PEM
        CMP     #$FF
        BEQ     @done           ; no save
        JSR     sv_dma
        JSR     sv_fcbptr
        LDX     #PEM_READSEQ
        JSR     PEM
        PHA
        JSR     sv_fcbptr
        LDX     #PEM_CLOSE
        JSR     PEM
        PLA
        BNE     @done           ; empty file
        LDX     #6
@magic:
        LDA     gfx_buf,X
        CMP     sv_magic,X
        BNE     @done
        DEX
        BPL     @magic
        LDA     gfx_buf+7
        CMP     #SAVE_VERSION
        BNE     @done
        LDA     gfx_buf+8
        CMP     ow_sum
        BNE     @done
        LDA     gfx_buf+9
        CMP     ow_sum+1
        BNE     @done
        JSR     sv_check
        CMP     gfx_buf+SV_SUM
        BNE     @done
        LDA     #1
        STA     sv_ok
@done:
        RTS

;----------------------------------------------------------------
; save_apply - the saved state block into play.         trashes A,X
;----------------------------------------------------------------
save_apply:
        LDX     #SAVE_LEN-1
@c:
        LDA     gfx_buf+SV_HDR,X
        STA     px,X
        DEX
        BPL     @c
        RTS

;----------------------------------------------------------------
; save_game - the V key.  Outdoors only; says how it went.
;----------------------------------------------------------------
save_game:
        LDA     loc
        CMP     #LOC_WORLD
        BEQ     @out
        JSR     sfx_blocked
        PRINTMSG_MSG m_save_inside
        RTS
@out:
        JSR     save_write
        BCC     @ok
        JSR     sfx_blocked
        PRINTMSG_MSG m_save_fail
        RTS
@ok:
        JSR     sfx_talk
        PRINTMSG_MSG m_saved
        RTS

;----------------------------------------------------------------
; save_write - build the record in gfx_buf and write WYRMHOLD.SAV
; (delete, make, write, close).  C=1 if the disk refused.
;                                                       trashes A,X,Y
;----------------------------------------------------------------
save_write:
        LDX     #6
@m:
        LDA     sv_magic,X
        STA     gfx_buf,X
        DEX
        BPL     @m
        LDA     #SAVE_VERSION
        STA     gfx_buf+7
        LDA     ow_sum
        STA     gfx_buf+8
        LDA     ow_sum+1
        STA     gfx_buf+9
        LDX     #SAVE_LEN-1
@b:
        LDA     px,X
        STA     gfx_buf+SV_HDR,X
        DEX
        BPL     @b
        JSR     sv_check
        STA     gfx_buf+SV_SUM
        LDX     #SV_SUM+1
        LDA     #$1A            ; the rest of the record: end-of-file
@p:
        STA     gfx_buf,X
        INX
        BPL     @p
        JSR     sv_fcb          ; the old save goes first
        LDX     #PEM_DELETE
        JSR     PEM             ; (none there: fine)
        JSR     sv_fcb
        LDX     #PEM_MAKE
        JSR     PEM
        CMP     #$FF
        BEQ     @fail           ; directory full
        JSR     sv_dma
        JSR     sv_fcbptr
        LDX     #PEM_WRITESEQ
        JSR     PEM
        PHA
        JSR     sv_fcbptr
        LDX     #PEM_CLOSE
        JSR     PEM
        TAX                     ; close: $FF = failed
        PLA
        BNE     @fail           ; write: not 0 = disk full
        INX
        BEQ     @fail
        LDA     #1              ; this run's save is good too
        STA     sv_ok
        CLC
        RTS
@fail:
        SEC
        RTS

; sv_check - the check byte over the record before it -> A
sv_check:
        LDA     #$A5            ; (an all-zero record doesn't pass)
        LDX     #0
@s:
        CLC
        ADC     gfx_buf,X
        INX
        CPX     #SV_SUM
        BNE     @s
        RTS

; sv_fcb - a fresh FCB for WYRMHOLD.SAV in gfx_fcb, A/Y -> it
sv_fcb:
        LDX     #32
@c:
        LDA     sv_fcb_init,X
        STA     gfx_fcb,X
        DEX
        BPL     @c
sv_fcbptr:
        LDA     #<gfx_fcb
        LDY     #>gfx_fcb
        RTS

; sv_dma - records go to and from gfx_buf
sv_dma:
        LDA     #<gfx_buf
        LDY     #>gfx_buf
        LDX     #PEM_SETDMA
        JMP     PEM

;----------------------------------------------------------------
; start_game - after the title: C continues a good save, E begins a
; gentle quest, any other key a new quest.
;----------------------------------------------------------------
start_game:
        LDA     sv_ok
        BEQ     @new
        LDA     keych
        ORA     #$20            ; either case
        CMP     #'c'
        BNE     @new
        JSR     save_apply
        LDA     #LOC_WORLD      ; (saved outdoors)
        STA     loc
        JSR     spawn_overworld_monsters
        JSR     draw_frame
        JSR     msg_clear
        PRINTMSG_MSG m_resumed
        JMP     full_redraw
@new:
        LDA     keych           ; E: a gentle quest (DISC_GENTLE, kept in
        ORA     #$20            ; discovery_flags, so a save keeps it)
        CMP     #'e'
        BNE     @normal
        JSR     new_game
        LDA     discovery_flags
        ORA     #DISC_GENTLE
        STA     discovery_flags
        PRINTMSG_MSG m_gentle
        RTS
@normal:
        JMP     new_game

sv_magic:
        .BYTE   "WYRMSAV"
sv_fcb_init:
        .BYTE   0               ; current drive
        .BYTE   "WYRMHOLD"      ; name
        .BYTE   "SAV"           ; type
        .RES    21, 0           ; extent, counts, map, next record

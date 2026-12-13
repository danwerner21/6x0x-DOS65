;______________________________________________________________________________
;  scores.asm - the high score table: five scores with initials, kept on
;  disk in VANGUARD.HI (the file handling is Swarmfall's, as in Waypoint)
;
;  The file is one 128-byte record: "VANGDHI", HS_VERSION, the scores
;  (HS_N x 3 BCD bytes, low first), the initials (HS_N x 3), a check
;  byte, $1A pad.  A missing or damaged file leaves the built-in table.
;  It is read once at start-up and written after each new entry (a disk
;  that refuses is ignored: the table still holds until DOS/65).
;
;  The table is shown on a page of plain 80-column text (mode_text), in
;  the game's own font.  A score that makes the table is
;  entered after the game: type the initials (Backspace or Left takes one
;  back, Enter or Space finishes), or with a joystick: up / down pick the
;  letter, fire moves on.
;______________________________________________________________________________

HS_N            = 5
HS_VERSION      = 1
HS_SCORES       = 8             ; record offsets
HS_NAMES        = HS_SCORES + HS_N*3
HS_SUM          = HS_NAMES + HS_N*3
        .ASSERT HS_SUM < 128, error, "the table must fit one record"

HS_TOP_ROW      = 5             ; text rows of the page
HS_ROW0         = 9
HS_COL          = 31
SCORES_FRAMES   = 7*FPS         ; the title's score page: 7 s
ENTRY_FRAMES    = 30*FPS        ; initials: 30 s at most

PEM             = $0103
PEM_OPEN        = 15
PEM_CLOSE       = 16
PEM_DELETE      = 19
PEM_READSEQ     = 20
PEM_WRITESEQ    = 21
PEM_MAKE        = 22
PEM_SETDMA      = 26

;----------------------------------------------------------------
; hs_load - the built-in table, then the saved one if it is good.
; Start-up only (task 0).
;----------------------------------------------------------------
hs_load:
        LDX     #HS_N*3-1
@d:
        LDA     hs_def_score,X
        STA     hs_score,X
        LDA     hs_def_name,X
        STA     hs_name,X
        DEX
        BPL     @d
        JSR     hs_fcb_new
        LDX     #PEM_OPEN
        JSR     PEM
        CMP     #$FF
        BEQ     hs_top          ; no file yet
        JSR     hs_dma
        JSR     hs_fcbptr
        LDX     #PEM_READSEQ
        JSR     PEM
        PHA
        JSR     hs_fcbptr
        LDX     #PEM_CLOSE
        JSR     PEM
        PLA
        BNE     hs_top          ; empty
        LDX     #7
@m:
        LDA     hs_buf,X
        CMP     hs_magic,X
        BNE     hs_top
        DEX
        BPL     @m
        JSR     hs_check
        CMP     hs_buf+HS_SUM
        BNE     hs_top
        LDX     #HS_N*3-1
@c:
        LDA     hs_buf+HS_SCORES,X
        STA     hs_score,X
        LDA     hs_buf+HS_NAMES,X
        STA     hs_name,X
        DEX
        BPL     @c
; hs_top - the HUD's high score is the table's best
hs_top:
        LDA     hs_score
        STA     hiscore
        LDA     hs_score+1
        STA     hiscore+1
        LDA     hs_score+2
        STA     hiscore+2
        RTS

;----------------------------------------------------------------
; hs_save - write the table to VANGUARD.HI (delete, make, write,
; close).  Failures are ignored.
;----------------------------------------------------------------
hs_save:
        LDX     #7
@m:
        LDA     hs_magic,X
        STA     hs_buf,X
        DEX
        BPL     @m
        LDX     #HS_N*3-1
@c:
        LDA     hs_score,X
        STA     hs_buf+HS_SCORES,X
        LDA     hs_name,X
        STA     hs_buf+HS_NAMES,X
        DEX
        BPL     @c
        JSR     hs_check
        STA     hs_buf+HS_SUM
        LDX     #HS_SUM+1
        LDA     #$1A
@p:
        STA     hs_buf,X
        INX
        BPL     @p
        JSR     hs_fcb_new      ; the old file goes first
        LDX     #PEM_DELETE
        JSR     PEM
        JSR     hs_fcb_new
        LDX     #PEM_MAKE
        JSR     PEM
        CMP     #$FF
        BEQ     @r              ; directory full
        JSR     hs_dma
        JSR     hs_fcbptr
        LDX     #PEM_WRITESEQ
        JSR     PEM
        JSR     hs_fcbptr
        LDX     #PEM_CLOSE
        JMP     PEM
@r:
        RTS

; hs_check - check byte over the record before it -> A
hs_check:
        LDA     #$A5
        LDX     #0
@s:
        CLC
        ADC     hs_buf,X
        INX
        CPX     #HS_SUM
        BNE     @s
        RTS

; hs_fcb_new - a fresh FCB for VANGUARD.HI; A/Y -> it
hs_fcb_new:
        LDX     #32
@c:
        LDA     hs_fcb_init,X
        STA     hs_fcb,X
        DEX
        BPL     @c
hs_fcbptr:
        LDA     #<hs_fcb
        LDY     #>hs_fcb
        RTS

; hs_dma - records go to and from hs_buf
hs_dma:
        LDA     #<hs_buf
        LDY     #>hs_buf
        LDX     #PEM_SETDMA
        JMP     PEM

hs_magic:
        .BYTE   "VANGDHI", HS_VERSION
hs_fcb_init:
        .BYTE   0               ; current drive
        .BYTE   "VANGUARD"      ; name
        .BYTE   "HI "           ; type
        .RES    21, 0           ; extent, counts, map, next record

; the built-in table (BCD low byte first)
hs_def_score:
        .BYTE   $00,$50,$00, $00,$40,$00, $00,$30,$00, $00,$20,$00, $00,$10,$00
hs_def_name:
        .BYTE   "CPT", "CDR", "LTN", "ENS", "CDT"

;----------------------------------------------------------------
; Drawing (text page mapped: txt_on)
;----------------------------------------------------------------
; hs_draw - heading and the whole table; line A highlighted ($FF none)
hs_draw:
        STA     hs_hl
        TEXTAT  34, HS_TOP_ROW, t_top, TC_LABEL
        LDX     #0
@l:
        JSR     hs_row
        INX
        CPX     #HS_N
        BNE     @l
        RTS

; hs_row - table line X.  The line being entered is cyan, with its next
; initial blinking.  Keeps X.
hs_row:
        JSR     hs_line
        LDA     hs_color,X
        CPX     hs_hl
        BNE     @c
        LDY     ent_pos
        CPY     #3
        BCS     @hc
        LDA     frame_ctr
        AND     #16
        BEQ     @hc
        LDA     #'-'
        STA     ln_buf+15,Y
@hc:
        LDA     #TC_ENTRY
@c:
        STA     txt_color
        SETW16  strp, ln_buf
        LDY     hs_rows,X
        LDX     #HS_COL
        JSR     put_text
        LDX     hs_i
        RTS

; hs_line - ln_buf = "1ST   12340   ABC" for line X.  Keeps X.
hs_line:
        STX     hs_i
        TXA
        ASL     A
        ADC     hs_i            ; x3 (carry clear)
        STA     hs_o
        TAX
        LDA     rk_txt,X
        STA     ln_buf
        LDA     rk_txt+1,X
        STA     ln_buf+1
        LDA     rk_txt+2,X
        STA     ln_buf+2
        LDA     #' '
        LDY     #5
@sp:
        STA     ln_buf+3,Y      ; spaces at 3-5 and 12-14 (digits overwrite)
        STA     ln_buf+9,Y
        DEY
        BPL     @sp
        LDA     #$80            ; blank leading zeros
        STA     hs_z
        LDY     #6
        LDA     hs_score+2,X
        JSR     ln_bcd
        LDX     hs_o
        LDA     hs_score+1,X
        JSR     ln_bcd
        LDX     hs_o
        LDA     hs_score,X
        JSR     ln_bcd
        BIT     hs_z            ; all zero: one 0
        BPL     @nm
        LDA     #'0'
        STA     ln_buf+11
@nm:
        LDX     hs_o
        LDA     hs_name,X
        STA     ln_buf+15
        LDA     hs_name+1,X
        STA     ln_buf+16
        LDA     hs_name+2,X
        STA     ln_buf+17
        STZ     ln_buf+18
        LDX     hs_i
        RTS

; ln_bcd - BCD byte A as two digits at ln_buf,Y (Y += 2)
ln_bcd:
        PHA
        LSR     A
        LSR     A
        LSR     A
        LSR     A
        JSR     @d
        PLA
        AND     #$0F
@d:
        BNE     @s
        BIT     hs_z
        BPL     @s
        LDA     #' '
        BRA     @p
@s:
        STZ     hs_z
        ORA     #'0'
@p:
        STA     ln_buf,Y
        INY
        RTS

TC_ENTRY        = TC_INFO       ; the line being entered: cyan
rk_txt:
        .BYTE   "1ST2ND3RD4TH5TH"
hs_color:
        .BYTE   TC_LABEL, TC_DIGIT, TC_DIGIT, TC_DIGIT, TC_DIGIT
hs_rows:
        .REPEAT HS_N, I
            .BYTE   HS_ROW0 + 2*I
            .ENDREP
t_top:
            .BYTE   "TOP CAPTAINS",0

;----------------------------------------------------------------
; scores_show - the title's high score page
;----------------------------------------------------------------
scores_show:
            SETW16  title_t, SCORES_FRAMES
            JSR     mode_text
            JSR     txt_on
            TEXTAT  32, 2, t_name, TC_GOOD
            LDA     #$FF
            JSR     hs_draw
            TEXTAT  18, 20, s_press, TC_MSG
            TEXTAT  3, 22, s_help, TC_HELP
            JSR     vid_off
            JMP     pace_reset

;----------------------------------------------------------------
; keep_high - after a game: a score that makes the table is entered
;----------------------------------------------------------------
keep_high:
            LDX     #0              ; the first line the score beats
@f:
            TXA
            ASL     A
            STA     tmp0
            TXA
            ADC     tmp0            ; x3
            TAY
            LDA     score+2
            CMP     hs_score+2,Y
            BCC     @n
            BNE     @in
            LDA     score+1
            CMP     hs_score+1,Y
            BCC     @n
            BNE     @in
            LDA     score
            CMP     hs_score,Y
            BEQ     @n              ; a tie stays below
            BCS     @in
@n:
            INX
            CPX     #HS_N
            BNE     @f
            RTS
; it goes in at line X: the lines below move down
@in:
            STX     hs_hl
            STY     ent_ofs
            TYA
            CLC
            ADC     #3
            STA     tmp0
            LDX     #HS_N*3-1
@sh:
            CPX     tmp0
            BCC     @put
            LDA     hs_score-3,X
            STA     hs_score,X
            LDA     hs_name-3,X
            STA     hs_name,X
            DEX
            BRA     @sh
@put:
            LDX     ent_ofs
            LDA     score
            STA     hs_score,X
            LDA     score+1
            STA     hs_score+1,X
            LDA     score+2
            STA     hs_score+2,X
            LDA     #'A'
            STA     hs_name,X
            LDA     #' '
            STA     hs_name+1,X
            STA     hs_name+2,X
            STZ     ent_pos
            JSR     hs_top
; the entry page
            JSR     mode_text
            JSR     txt_on
            TEXTAT  32, 2, t_name, TC_GOOD
            TEXTAT  16, 20, s_newhi, TC_MSG
            TEXTAT  15, 22, s_enthelp, TC_HELP
            LDA     hs_hl
            JSR     hs_draw
            JSR     vid_off
            LDA     #SONG_START
            JSR     mus_start
            JSR     joy_read        ; a button still held does not count
            STA     joy_prev
            SETW16  title_t, ENTRY_FRAMES
            JSR     pace_reset
@loop:
            JSR     ent_input
            BCS     @done
            JSR     txt_on          ; the line being entered
            LDX     hs_hl
            JSR     hs_row
            JSR     vid_off
            JSR     frame_end
            JSR     title_tick
            BNE     @loop
@done:
            LDA     #3              ; show it finished
            STA     ent_pos
            JSR     txt_on
            LDA     hs_hl
            JSR     hs_draw
            JSR     vid_off
            JSR     hs_save
            LDA     #90             ; a moment to see it
            STA     wf_n
@w:
            JSR     frame_end
            DEC     wf_n
            BNE     @w
            STZ     kq_n            ; (keys typed meanwhile do not count)
            JMP     snd_stop

; joy_read - joystick bits, 1 = pressed: $01 up, $02 down, $10 fire
joy_read:
            LDA     #$0E
            JSR     psgrd
            TYA
            EOR     #$FF
            AND     #$13
            RTS

; ent_input - one frame of initials: every key in the queue (poll_key
; fills it through the frame's wait), then the joystick.  C set when
; finished.
ent_input:
            JSR     poll_key
            JSR     poll_key
            STZ     kq_i
@k:
            LDX     kq_i
            CPX     kq_n
            BCS     @kd
            LDA     kq,X
            INC     kq_i
            JSR     ent_key
            BCC     @k
            STZ     kq_n            ; finished
            RTS
@kd:
            STZ     kq_n
            JMP     ent_joy

; ent_key - one key A.  C set: finished.
ent_key:
            CMP     #$0D
            BEQ     @done
            CMP     #' '
            BEQ     @done
            CMP     #$1B
            BEQ     @done
            CMP     #$08
            BEQ     @back
            CMP     #$7F
            BEQ     @back
            CMP     #$F8            ; left arrow
            BEQ     @back
            CMP     #'a'
            BCC     @uc
            CMP     #'z'+1
            BCS     @no
            SBC     #31             ; (carry clear) to upper case
@uc:
            CMP     #'A'
            BCC     @no
            CMP     #'Z'+1
            BCS     @no
            LDX     ent_pos         ; a letter
            CPX     #3
            BCS     @no
            PHA
            JSR     ent_x
            PLA
            STA     hs_name,X
            INC     ent_pos
            JSR     ent_click
@no:
            CLC
            RTS
@done:
            SEC
            RTS
@back:
            LDA     ent_pos
            BEQ     @no
            DEC     ent_pos
            JSR     ent_x
            LDA     #' '
            STA     hs_name,X
            CLC
            RTS

; ent_joy - the joystick: up / down pick the letter, fire moves on.
; C set: finished.
ent_joy:
            JSR     joy_read
            TAY
            LDA     joy_prev        ; just pressed: now and not before
            EOR     #$FF
            STY     joy_prev
            AND     joy_prev
            BEQ     @no
            LDY     ent_pos
            CPY     #3
            BCS     @jf
            BIT     #$01
            BNE     @upl
            BIT     #$02
            BNE     @dnl
@jf:
            AND     #$10
            BEQ     @no
            LDA     ent_pos         ; fire: on to the next, or done
            CMP     #2
            BCS     @fin
            INC     ent_pos
            JSR     ent_x
            LDA     hs_name,X
            CMP     #' '
            BNE     @c
            LDA     #'A'            ; a fresh place starts at A
            STA     hs_name,X
@c:
            JSR     ent_click
@no:
            CLC
            RTS
@fin:
            SEC
            RTS
@upl:
            JSR     ent_x           ; up: the next letter (Z wraps to A)
            LDA     hs_name,X
            CMP     #'A'
            BCC     @ua
            CMP     #'Z'
            BCS     @ua
            INC     A
            BRA     @set
@ua:
            LDA     #'A'
            BRA     @set
@dnl:
            JSR     ent_x           ; down: the letter before (A wraps to Z)
            LDA     hs_name,X
            CMP     #'B'
            BCC     @dz
            CMP     #'Z'+1
            BCS     @dz
            DEC     A
            BRA     @set
@dz:
            LDA     #'Z'
@set:
            STA     hs_name,X
            BRA     @c

; ent_x - X = the place of initial ent_pos in hs_name
ent_x:
            LDA     ent_ofs
            CLC
            ADC     ent_pos
            TAX
            RTS

ent_click:
            LDA     #SFX_CLICK
            JMP     sfx_play

t_name:
            .BYTE   "V A N G U A R D",0
s_newhi:
            .BYTE   "NEW HIGH SCORE!  TYPE YOUR INITIALS, THEN ENTER",0
s_enthelp:
            .BYTE   "JOYSTICK: UP / DOWN PICKS A LETTER, FIRE MOVES ON",0

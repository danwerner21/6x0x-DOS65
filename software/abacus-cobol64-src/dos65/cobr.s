; ----------------------------------------------------------------------
; cobr.s - COBOL 64 run-time for DOS/65 (PC6502)
;
;     A>COBR PROG        loads PROG.C1 + PROG.C2 and runs the program
;     A>COBR PROG D      the same under CORD's debugger (breakpoints,
;                        single step, trace: docs/PORTING.md milestone 4)
;
; The program is compiled with COBC.COM on DOS/65 or with tools/cobc.py on
; the PC (table top $B1FF).
; Memory while it runs:
;
;   $0800        jmp COBR_START, then this file: start-up, loader, console
;                and file I/O on PEM, and the kept C64 resident pieces
;                (res_c64.s, generated)
;   $20D8-$6494  CORD, the original interpreter (cord.s, generated), with
;                its resident and KERNAL calls bound to the routines here
;   $6495-$64F2  variables
;   $6500        program image C1
;   ...-$B1FF    tables C2 (TABLE_TOP)
;   $B200-$B7FF  screen handling (milestone 5: screen.s, and term_ansi.s,
;                or term_video.s with -D VIDEO for COBRV.COM),
;                stored in the .COM file after the rest and copied here
;                at start-up by R_INIT
;   $B800        DOS/65 - never written
;
; Everything machine-specific that CORD calls is in this file.  CORD
; itself is unchanged (see docs/PORTING.md section 2.1 and milestone 2)
; but for four jumps into the screen code (tools/n_cord.py).
; ----------------------------------------------------------------------

        .setcpu "6502"

TABLE_TOP       = $B1FF                 ; must end a page (see cobc.py --top)
PROG            = $6500                 ; program header
PH_STATUS       = $6503                 ; 2 = compiled
PH_STATE        = $650E

        .include "dos65.inc"

        .org $0800
        jmp  COBR_START

; ======================================================================
;  Start-up
; ======================================================================
COBR_START:
        cld
        tsx
        stx  SAVED_SP
        lda  #0
        sta  CON_COL
        lda  #<MSG_COBR
        ldy  #>MSG_COBR
        jsr  CON_STR
        lda  DFLFCB+1                   ; a name on the command line?
        cmp  #' '
        bne  @have
        lda  #<MSG_COBRUSE
        ldy  #>MSG_COBRUSE
        jsr  CON_STR
        jmp  COBR_EXIT
@have:
        jsr  R_INIT                     ; screen code to $B200 (screen.s)
        jsr  IO_RESET                   ; all file slots free
        lda  #'1'
        jsr  LOAD_PART
        bcs  @fail
        lda  #'2'
        jsr  LOAD_PART
        bcs  @fail
        lda  PH_STATUS
        cmp  #2
        beq  @run
        lda  #<MSG_NOTCOMP
        ldy  #>MSG_NOTCOMP
        jsr  CON_STR
@fail:
        jmp  COBR_EXIT

; What MAIN_INIT and CORD's entry do before X_RUN on the C64, without the
; "RETURN to abort" question.
@run:
        lda  #$03
        sta  END_REC_TYPE
        lda  #$00
        sta  PRINTER_ON
        sta  DEBUG_MODE
        sta  USER_ABORT
        sta  CORD_SINGLE_STEP
        sta  CORD_TRACE_ACTIVE
        lda  #'D'
        sta  CUR_OVERLAY
        lda  K_CR
        sta  WORK_0F7A
        sta  D0F29
        ldy  #$00
        lda  K_ZERO
@num:   sta  NUMBUF,y
        iny
        cpy  #$12
        bne  @num
        lda  DFLFCB+17                  ; COBR PROG D: under the debugger
        cmp  #'D'
        beq  @debug
        jsr  CORD_X_INIT
        jmp  CORD_X_RUN
@debug: lda  #1                         ; what CORD's entry does when the C64
        sta  DEBUG_MODE                 ; menu's DEBUG sets DEBUG_MODE
        jmp  CORD_X_DEBUG_START

; MAIN_MENU, MENU_PROMPT: where CORD goes when the program ends or stops
; with an error.  Close the files and return to DOS/65.
MAIN_MENU:
MENU_PROMPT:
COBR_EXIT:
        jsr  IO_RESET
        jsr  FRESH_LINE
        ldx  SAVED_SP
        txs
        rts                             ; back to CCM

; ----------------------------------------------------------------------
;  LOAD_PART: A = '1' or '2': load <name>.C<A> from the command line.
;  The file starts with its 2-byte load address, like a C64 .prg.  Bytes
;  in the page above TABLE_TOP are the padding of the last record and are
;  dropped.  A file that goes further was built for a higher table top (an
;  older COBC, or the C64) and is refused, as is one that starts below PROG
;  or above TABLE_TOP.  C=1 on error, message printed.
; ----------------------------------------------------------------------
LOAD_PART:
        sta  LFCB+10
        ldx  #8
@name:  lda  DFLFCB,x                   ; drive + name
        sta  LFCB,x
        dex
        bpl  @name
        lda  #'C'
        sta  LFCB+9
        lda  #' '
        sta  LFCB+11
        ldx  #12
        lda  #0
@zero:  sta  LFCB,x
        inx
        cpx  #33
        bne  @zero
        lda  #<LFCB
        ldy  #>LFCB
        ldx  #P_OPEN
        jsr  PEM
        cmp  #$FF
        bne  @opened
        lda  #<MSG_NOFILE
        ldy  #>MSG_NOFILE
        jsr  CON_STR
        jsr  PRINT_LFCB_NAME
        jsr  CRLF
        sec
        rts
@opened:
        lda  #2
        sta  LD_HDR
@rec:   lda  #<DFLBUF
        ldy  #>DFLBUF
        ldx  #P_SETDMA
        jsr  PEM
        lda  #<LFCB
        ldy  #>LFCB
        ldx  #P_READ
        jsr  PEM
        cmp  #0
        bne  @eof
        ldy  #0
@byte:  lda  DFLBUF,y
        ldx  LD_HDR
        beq  @store
        cpx  #2
        bne  @hi
        sta  PTR1
        dec  LD_HDR
        jmp  @next
@hi:    sta  PTR1H
        dec  LD_HDR
        lda  PTR1H                      ; PROG <= load address <= TABLE_TOP
        cmp  #>PROG
        bcc  @bad
        cmp  #>(TABLE_TOP+1)
        bcs  @bad
        jmp  @next
@store: ldx  PTR1H
        cpx  #>(TABLE_TOP+1)
        bcc  @put
        bne  @bad                       ; a page above the tables: built for another top
        beq  @skip                      ; the record padding above the tables: drop
@put:   sty  TMP29
        ldy  #0
        sta  (PTR1),y
        ldy  TMP29
@skip:  inc  PTR1
        bne  @next
        inc  PTR1H
@next:  iny
        bpl  @byte
        jmp  @rec
@eof:   lda  LD_HDR
        bne  @bad                       ; empty file
        clc
        rts
@bad:   lda  #<MSG_BADFILE
        ldy  #>MSG_BADFILE
        jsr  CON_STR
        jsr  PRINT_LFCB_NAME
        jsr  CRLF
        sec
        rts

PRINT_LFCB_NAME:
        ldx  #1
@n:     lda  LFCB,x
        cmp  #' '
        beq  @dot
        jsr  SCR_OUT
        inx
        cpx  #9
        bne  @n
@dot:   lda  #'.'
        jsr  SCR_OUT
        lda  LFCB+9
        jsr  SCR_OUT
        lda  LFCB+10
        jmp  SCR_OUT

; ======================================================================
;  Console
; ======================================================================

        .include "pemcon.s"

; LST_OUT: one byte to the list device; CR becomes CR LF.
LST_OUT:
        stx  CO_X
        sty  CO_Y
        pha
        ldx  #P_LIST
        jsr  PEM
        pla
        cmp  #CR
        bne  @x
        lda  #LF
        ldx  #P_LIST
        jsr  PEM
@x:     ldx  CO_X
        ldy  CO_Y
        rts

; PRINT_LINE: copy 80 bytes from (PTR1) to OUTBUF and print it.
; PRINT_OUTBUF: print OUTBUF on a line of its own (up to the CR, at most
; LINE_LEN bytes), and on the printer when PRINT-ON is active.
PRINT_LINE:
        ldy  #0
@c:     lda  (PTR1),y
        sta  OUTBUF,y
        iny
        cpy  #$50
        bne  @c
PRINT_OUTBUF:
        jsr  FRESH_LINE
        lda  LINE_LEN
        sta  FCB_SCREEN_LEN
        lda  LINE_LEN_HI
        sta  FCB_SCREEN_LEN+1
        ldx  #<FCB_SCREEN
        ldy  #>FCB_SCREEN
        jsr  IO_WRITE
        jsr  FRESH_LINE                 ; a message without CR still ends its line
        lda  PRINTER_ON
        cmp  #1
        bne  @x
        ldx  #<FCB_PRINTER
        ldy  #>FCB_PRINTER
        jsr  IO_WRITE
@x:     rts

; INPUT_LINE: read a line into INBUF (ending in CR), as on the C64.
INPUT_LINE:
        ldx  #<FCB_KBD
        ldy  #>FCB_KBD
        jsr  IO_READ
        lda  K_CR
        sta  OUTBUF
        ldx  #<FCB_SCREEN
        ldy  #>FCB_SCREEN
        jsr  IO_WRITE
        lda  PRINTER_ON
        cmp  #1
        bne  @x
        ldy  #0
@c:     lda  INBUF,y
        sta  OUTBUF,y
        iny
        cpy  #$50
        bne  @c
        ldx  #<FCB_PRINTER
        ldy  #>FCB_PRINTER
        jsr  IO_WRITE
@x:     rts

; PLOT (KERNAL): CORD reads the cursor after DISPLAY (C=1) and sets it
; for debugger output (C=0).  Reading gives the console column.
PLOT:
        bcc  @set
        ldy  CON_COL
        ldx  #24
@set:   rts

UPCASE:
        cmp  #'a'
        bcc  @x
        cmp  #'z'+1
        bcs  @x
        and  #$DF
@x:     rts

; ======================================================================
;  The I/O layer: IO_OPEN, IO_READ, IO_WRITE, IO_CLOSE, IO_GETKEY with the
;  C64's 12-byte FCB at X/Y (see IOB).  C=0 ok; C=1 error with IO_ERR_A
;  ($FF = end of file) and IO_ERR_ST ($80 = device not present).
;  Devices: 0 keyboard, 3 screen, 4 printer (list device), 8 disk files.
; ======================================================================

; IO_SETUP: copy the FCB at X/Y to IOB, W62 = its buffer address.
IO_SETUP:
        stx  W62
        sty  W63
        ldy  #11
@c:     lda  (W62),y
        sta  IOB,y
        dey
        bpl  @c
        lda  IOB_BUF
        sta  W62
        lda  IOB_BUF+1
        sta  W63
        lda  IOB
        rts

IO_OK:
        lda  #'0'
        sta  DOS_STATUS_TXT
        sta  DOS_STATUS_TXT+1
        clc
        rts

IO_EOF:
        lda  #$FF
        ldx  #$40
        bne  IO_ERR
IO_NODEV:
        lda  #$05
        ldx  #$80
        bne  IO_ERR
IO_NOREC:                               ; relative record not present: as the 1541,
        lda  #'5'                       ; drive status "50"
        sta  DOS_STATUS_TXT
        lda  #'0'
        sta  DOS_STATUS_TXT+1
        lda  #$01
        sta  IO_ERR_A
        lda  #$00
        sta  IO_ERR_ST
        sec
        rts
IO_FAIL:
        lda  #$01
        ldx  #$00
IO_ERR:
        sta  IO_ERR_A
        stx  IO_ERR_ST
        lda  #'3'
        sta  DOS_STATUS_TXT
        lda  #'0'
        sta  DOS_STATUS_TXT+1
        sec
        rts

; DEC_COUNT: IOB_LEN - 1; Z=1 when it reaches 0.
DEC_COUNT:
        lda  IOB_LEN
        bne  @lo
        dec  IOB_LEN+1
@lo:    dec  IOB_LEN
        lda  IOB_LEN
        ora  IOB_LEN+1
        rts

IO_OPEN:
        jsr  IO_SETUP
        cmp  #8
        bne  CON_DEVICE
        jmp  D_OPEN
CON_DEVICE:
        cmp  #0
        beq  IO_OK
        cmp  #3
        beq  IO_OK
        cmp  #4
        beq  IO_OK
        jmp  IO_NODEV

IO_CLOSE:
        jsr  IO_SETUP
        cmp  #8
        bne  CON_DEVICE
        jmp  D_CLOSE

IO_WRITE:
        jsr  IO_SETUP
        cmp  #8
        bne  @con
        jmp  D_WRITE
@con:   cmp  #3
        beq  @go
        cmp  #4
        bne  CON_DEVICE
@go:    ldy  #0
        lda  (W62),y
        inc  W62
        bne  @out
        inc  W63
@out:   pha
        ldx  IOB
        cpx  #3
        bne  @lst
        jsr  SCR_OUT
        jmp  @cnt
@lst:   jsr  LST_OUT
@cnt:   pla
        cmp  #CR                        ; non-disk transfers stop after a CR
        beq  @ok
        jsr  DEC_COUNT
        bne  @go
@ok:    jmp  IO_OK

IO_READ:
        jsr  IO_SETUP
        cmp  #8
        bne  @kbd
        jmp  D_READ
@kbd:   cmp  #0
        beq  @line
        jmp  IO_NODEV
; one line from the console: PEM buffered input into DFLBUF, then copied
; to the FCB buffer in upper case, ending in CR
@line:  ldx  IOB_LEN                    ; room for count-1 characters + CR
        lda  IOB_LEN+1
        beq  @len
        ldx  #81
@len:   dex
        cpx  #81
        bcc  @max
        ldx  #80
@max:   stx  DFLBUF
        lda  #<DFLBUF
        ldy  #>DFLBUF
        ldx  #P_READLN
        jsr  PEM
        lda  #0
        sta  CON_COL                    ; PEM echoed the CR
        ldx  #0
        ldy  #0
@cp:    cpx  DFLBUF+1
        beq  @end
        lda  DFLBUF+2,x
        jsr  UPCASE
        sta  (W62),y
        inx
        iny
        bne  @cp
@end:   lda  #CR
        sta  (W62),y
        jmp  IO_OK

IO_GETKEY:
        jsr  IO_SETUP
        ldx  #P_GETKEY
        jsr  PEM
        jsr  UPCASE
        ldy  #0
        sta  (W62),y
        jmp  IO_OK

; IO_RESET: close every disk file (writing out what is buffered) and free
; the slots.  CORD calls it when the program ends.
IO_RESET:
        ldx  #NSLOT-1
@s:     stx  RS_X
        jsr  SLOT_X
        ldy  #S_LFN
        lda  (SLOTP),y
        beq  @n
        jsr  D_FINISH
@n:     ldx  RS_X
        dex
        bpl  @s
        rts

; ======================================================================
;  Disk files.  Each open file has a slot: the LFN it was opened with,
;  its mode ('R' or 'W'), the position in its 128-byte record buffer, and
;  a DOS/65 FCB.  Records are stored back to back, as on the 1541; the
;  last DOS/65 record is padded with $1A, and a READ that starts at a $1A
;  is end of file.
; ======================================================================
NSLOT           = 4
S_LFN           = 0
S_MODE          = 1                     ; 'R', 'W' sequential, 'L' relative
S_POS           = 2                     ; sequential: next byte in S_BUF (128 = empty)
S_FCB           = 3
S_BUF           = 36
S_REL           = 164                   ; relative: RBLK, RDIRTY, RNBLK (see REL_LOAD)
S_SIZE          = 169

; SLOT_X: SLOTP = slot X
SLOT_X:
        lda  SLOT_LO,x
        sta  SLOTP
        lda  SLOT_HI,x
        sta  SLOTPH
        rts

; FIND_SLOT: slot whose LFN is A (0 = a free one): C=0 and SLOTP set
FIND_SLOT:
        sta  FS_LFN
        ldx  #NSLOT-1
@s:     jsr  SLOT_X
        ldy  #S_LFN
        lda  (SLOTP),y
        cmp  FS_LFN
        beq  @f
        dex
        bpl  @s
        sec
        rts
@f:     clc
        rts

; the slot for IOB_LFN, or IO_FAIL from the caller (pops the return)
OPEN_SLOT:
        lda  IOB_LFN
        jsr  FIND_SLOT
        bcc  @x
        pla
        pla
        jmp  IO_FAIL
@x:     rts

; FCB_AY: A/Y = address of the slot's FCB
FCB_AY:
        clc
        lda  SLOTP
        adc  #S_FCB
        pha
        lda  SLOTPH
        adc  #0
        tay
        pla
        rts

; PEM_FCB: PEM function X with the slot's FCB
PEM_FCB:
        stx  PF_FN
        jsr  FCB_AY
        ldx  PF_FN
        jmp  PEM

; SET_DMA: DOS/65 buffer = the slot's record buffer
SET_DMA:
        clc
        lda  SLOTP
        adc  #S_BUF
        pha
        lda  SLOTPH
        adc  #0
        tay
        pla
        ldx  #P_SETDMA
        jmp  PEM

; MAKE_FCB: fill the slot's FCB from the CBM name at IOB_NAME
; ("FILE-ID,S,R" + '"') and IOB_DRIVE (8 = current drive, 9-11 = B: C: D:).
; Name: up to 8 characters before a '.', type up to 3 after it, default
; DAT; '-' and other characters are kept, letters made upper case.
; Returns A = 'R' or 'W', C=1 for a file type other than S (relative).
MAKE_FCB:
        ldy  #S_FCB
        lda  IOB_DRIVE
        sec
        sbc  #8
        beq  @drv
        clc
        adc  #1                         ; 9 -> 2 (B:)
@drv:   sta  (SLOTP),y
        iny
        lda  #' '
@sp:    sta  (SLOTP),y
        iny
        cpy  #S_FCB+12
        bne  @sp
        lda  #0
@z:     sta  (SLOTP),y
        iny
        cpy  #S_FCB+33
        bne  @z
        lda  IOB_NAME
        sta  PTR2
        lda  IOB_NAME+1
        sta  PTR2H
        lda  #S_FCB+1                   ; where the next character goes
        sta  MF_OUT
        lda  #S_FCB+9                   ; end of the current field
        sta  MF_END
        lda  #0
        sta  MF_IN
        sta  MF_TYPE
        tay                             ; a CBM prefix "@0:" / "0:" is dropped:
@pre:   lda  (PTR2),y                   ; the name starts after a ':'
        cmp  #','
        beq  @ch
        cmp  #'"'
        beq  @ch
        iny
        cmp  #':'
        bne  @pre
        sty  MF_IN
        jmp  @pre
@ch:    ldy  MF_IN
        lda  (PTR2),y
        cmp  #','
        beq  @mode
        cmp  #'"'
        beq  @mode
        inc  MF_IN
        cmp  #'.'
        bne  @put
        lda  #1
        sta  MF_TYPE
        lda  #S_FCB+9
        sta  MF_OUT
        lda  #S_FCB+12
        sta  MF_END
        bne  @ch
@put:   cmp  #' '+1
        bcc  @ch
        jsr  UPCASE
        ldy  MF_OUT
        cpy  MF_END
        bcs  @ch                        ; too long: cut
        sta  (SLOTP),y
        inc  MF_OUT
        bne  @ch
@mode:  lda  MF_TYPE
        bne  @t
        ldy  #S_FCB+9
        lda  #'D'
        sta  (SLOTP),y
        iny
        lda  #'A'
        sta  (SLOTP),y
        iny
        lda  #'T'
        sta  (SLOTP),y
@t:     ldy  MF_IN                      ; ",S,R" / ",S,W" / ",L,..."
        iny
        lda  (PTR2),y
        cmp  #'L'
        beq  @rel
        cmp  #'S'
        bne  @bad
        iny
        iny
        lda  (PTR2),y
@rel:   clc
        rts
@bad:   sec
        rts

D_OPEN:
        lda  IOB_LFN
        jsr  FIND_SLOT
        bcs  @new
        jmp  IO_FAIL                    ; LFN already open
@new:   lda  #0
        jsr  FIND_SLOT
        bcc  @slot
        jmp  IO_FAIL                    ; no free slot
@slot:  jsr  MAKE_FCB
        bcc  @mode
        jmp  IO_FAIL                    ; unknown file type
; CORD's X_OPEN writes the 'R' of OPEN INPUT and then overwrites it with
; the closing '"' (the 1541 reads a SEQ file by default), so anything
; but 'W' (or 'L') means read.
@mode:  cmp  #'L'
        bne  @seq
        jmp  REL_OPEN
@seq:   cmp  #'W'
        beq  @w
        lda  #'R'
@w:     ldy  #S_MODE
        sta  (SLOTP),y
        cmp  #'W'
        beq  @write
@read:  ldx  #P_OPEN
        jsr  PEM_FCB
        cmp  #$FF
        bne  @ropen
        jmp  IO_FAIL                    ; not found
@ropen: lda  #128                       ; buffer empty
        bne  @done
@write: ldx  #P_DELETE                  ; replace an old file
        jsr  PEM_FCB
        jsr  MAKE_FCB
        ldx  #P_MAKE
        jsr  PEM_FCB
        cmp  #$FF
        bne  @wopen
        jmp  IO_FAIL                    ; directory full
@wopen: lda  #0
@done:  ldy  #S_POS
        sta  (SLOTP),y
        ldy  #S_LFN
        lda  IOB_LFN
        sta  (SLOTP),y
        jmp  IO_OK

D_CLOSE:
        jsr  OPEN_SLOT
        jsr  D_FINISH
        bcc  @ok
        jmp  IO_FAIL
@ok:    jmp  IO_OK

; D_FINISH: write out the last record of a file being written, close it,
; free the slot.  C=1 on error.
D_FINISH:
        ldy  #S_LFN
        lda  #0
        sta  (SLOTP),y
        ldy  #S_MODE
        lda  (SLOTP),y
        cmp  #'L'
        bne  @seq
        jsr  REL_LOAD                   ; relative: write the cached block back
        jsr  REL_FLUSH
        bcs  @err
        bcc  @close
@seq:   cmp  #'W'
        bne  @ok
        ldy  #S_POS
        lda  (SLOTP),y
        beq  @close
@pad:   lda  #EOFCH
        jsr  PUT_BYTE
        bcs  @err
        ldy  #S_POS
        lda  (SLOTP),y
        bne  @pad
@close: ldx  #P_CLOSE
        jsr  PEM_FCB
        cmp  #$FF
        beq  @err
@ok:    clc
        rts
@err:   sec
        rts

; PUT_BYTE: A into the record buffer, writing the record when it is full.
; C=1 on a write error (disk full).
PUT_BYTE:
        pha
        ldy  #S_POS
        lda  (SLOTP),y
        clc
        adc  #S_BUF
        tay
        pla
        sta  (SLOTP),y
        ldy  #S_POS
        lda  (SLOTP),y
        clc
        adc  #1
        and  #$7F
        sta  (SLOTP),y
        bne  @ok
        jsr  SET_DMA
        ldx  #P_WRITE
        jsr  PEM_FCB
        cmp  #0
        bne  @err
@ok:    clc
        rts
@err:   sec
        rts

; GET_BYTE: next byte of the file in A; C=1 at end of file.
GET_BYTE:
        ldy  #S_POS
        lda  (SLOTP),y
        bpl  @have
        jsr  SET_DMA
        ldx  #P_READ
        jsr  PEM_FCB
        cmp  #0
        bne  @eof
        ldy  #S_POS
        sta  (SLOTP),y                  ; A = 0
@have:  tax
        inx
        txa
        sta  (SLOTP),y
        dex
        txa
        clc
        adc  #S_BUF
        tay
        lda  (SLOTP),y
        clc
        rts
@eof:   sec
        rts

D_WRITE:
        jsr  OPEN_SLOT
        ldy  #S_MODE
        lda  (SLOTP),y
        cmp  #'L'
        bne  @seq
        jmp  REL_WRITE
@seq:   cmp  #'W'
        beq  @go
        jmp  IO_FAIL
@go:    ldy  #0
        lda  (W62),y
        inc  W62
        bne  @put
        inc  W63
@put:   jsr  PUT_BYTE
        bcc  @cnt
        jmp  IO_FAIL
@cnt:   jsr  DEC_COUNT
        bne  @go
        jmp  IO_OK

D_READ:
        jsr  OPEN_SLOT
        ldy  #S_MODE
        lda  (SLOTP),y
        cmp  #'L'
        bne  @seq
        jmp  REL_READ
@seq:   cmp  #'R'
        beq  @first
        jmp  IO_FAIL
@first: jsr  GET_BYTE
        bcs  @eof
        cmp  #EOFCH
        bne  @put
        ldy  #S_POS                     ; leave it there: the next READ ends too
        lda  (SLOTP),y
        sec
        sbc  #1
        sta  (SLOTP),y
@eof:   jmp  IO_EOF
@go:    jsr  GET_BYTE
        bcs  @eof
@put:   ldy  #0
        sta  (W62),y
        inc  W62
        bne  @cnt
        inc  W63
@cnt:   jsr  DEC_COUNT
        bne  @go
        jmp  IO_OK

; ======================================================================
;  Relative files (ORGANIZATION RELATIVE), like the 1541's REL files.
;
;  Record n (from 1) of length L is at byte (n-1)*L of an ordinary DOS/65
;  file.  A record never written reads as $FF and zeros, as on the 1541:
;  CORD skips it (sequential READ) or reports 23 (random READ).  A record
;  that does not fit completely in the file is not present: READ ends with
;  drive status 50 (CORD: end of file, or 24 for a random READ), and WRITE
;  first extends the file with empty records up to it.
;
;  One 128-byte block is cached in the slot's buffer (written back when
;  another block is needed and at CLOSE).  Block B is record B mod 128 of
;  extent B / 128: positioning closes the current extent and opens, or
;  makes, the wanted one, the CP/M 1.4 way of random access.
; ======================================================================

; REL_LOAD / REL_SAVE: the slot's cache state <-> RBLK, RDIRTY, RNBLK
REL_LOAD:
        ldy  #S_REL
        ldx  #0
@l:     lda  (SLOTP),y
        sta  RBLK,x
        iny
        inx
        cpx  #5
        bne  @l
        rts

REL_SAVE:
        ldy  #S_REL
        ldx  #0
@l:     lda  RBLK,x
        sta  (SLOTP),y
        iny
        inx
        cpx  #5
        bne  @l
        rts

; REL_OPEN: from D_OPEN with the slot's FCB made.  Opens the file or
; creates it, and finds its size in blocks (RNBLK): the record counts of
; its extents, up to the first that is not full.
REL_OPEN:
        lda  #'L'
        ldy  #S_MODE
        sta  (SLOTP),y
        ldx  #P_OPEN
        jsr  PEM_FCB
        cmp  #$FF
        bne  @size
        jsr  MAKE_FCB                   ; a new file
        ldx  #P_MAKE
        jsr  PEM_FCB
        cmp  #$FF
        bne  @size
        jmp  IO_FAIL
@size:  ldy  #S_FCB+12                  ; RNBLK = extent * 128 + its records
        lda  (SLOTP),y
        lsr  a
        sta  RNBLK+1
        lda  #0
        ror  a
        ldy  #S_FCB+15
        clc
        adc  (SLOTP),y
        sta  RNBLK
        bcc  @full
        inc  RNBLK+1
@full:  lda  (SLOTP),y
        bpl  @done                      ; fewer than 128 records: the last extent
        ldy  #S_FCB+12
        lda  (SLOTP),y
        clc
        adc  #1
        sta  (SLOTP),y
        ldx  #P_OPEN
        jsr  PEM_FCB
        cmp  #$FF
        bne  @size
        ldy  #S_FCB+12                  ; no next extent: stay on the last one
        lda  (SLOTP),y
        sec
        sbc  #1
        sta  (SLOTP),y
@done:  lda  #$FF                       ; nothing cached
        sta  RBLK
        sta  RBLK+1
        lda  #0
        sta  RDIRTY
        jsr  REL_SAVE
        ldy  #S_LFN
        lda  IOB_LFN
        sta  (SLOTP),y
        jmp  IO_OK

; REL_OFFSET: record IOB_REC of length IOB_LEN -> its first byte at block
; CB, index CI, and its last byte in block EB.  C=1 for record 0.
REL_OFFSET:
        lda  IOB_LEN
        sta  RL
        lda  IOB_REC                    ; TB = n - 1
        sec
        sbc  #1
        sta  TB
        lda  IOB_REC+1
        sbc  #0
        sta  TB+1
        bcs  @mul
        sec                             ; record 0: return C=1
        rts
@mul:   lda  #0                         ; O = TB * L (24 bits)
        sta  O0
        sta  O1
        sta  O2
        lda  RL
        sta  ML
        ldx  #8
@ml:    asl  O0
        rol  O1
        rol  O2
        asl  ML
        bcc  @nx
        clc
        lda  O0
        adc  TB
        sta  O0
        lda  O1
        adc  TB+1
        sta  O1
        bcc  @nx
        inc  O2
@nx:    dex
        bne  @ml
        lda  O0                         ; CB = O / 128, CI = O mod 128
        and  #$7F
        sta  CI
        lda  O0
        asl  a
        lda  O1
        rol  a
        sta  CB
        lda  O2
        rol  a
        sta  CB+1
        ldx  RL                         ; EB = (O + L - 1) / 128
        dex
        txa
        clc
        adc  O0
        sta  O0
        bcc  @e
        inc  O1
        bne  @e
        inc  O2
@e:     lda  O0
        asl  a
        lda  O1
        rol  a
        sta  EB
        lda  O2
        rol  a
        sta  EB+1
        clc
        rts

; REL_NEXT: CB/CI to the next byte
REL_NEXT:
        inc  CI
        lda  CI
        bpl  @x
        lda  #0
        sta  CI
        inc  CB
        bne  @x
        inc  CB+1
@x:     rts

; REL_SEEK: point the slot's FCB at block TBLK.  C=1 on error.
REL_SEEK:
        lda  TBLK
        asl  a
        lda  TBLK+1
        rol  a                          ; extent = block / 128
        sta  TEX
        ldy  #S_FCB+12
        cmp  (SLOTP),y
        beq  @rec
        ldx  #P_CLOSE                   ; leave this extent (records its size)
        jsr  PEM_FCB
        cmp  #$FF
        beq  @err
        ldy  #S_FCB+12
        lda  TEX
        sta  (SLOTP),y
        ldx  #P_OPEN
        jsr  PEM_FCB
        cmp  #$FF
        bne  @rec
        ldy  #S_FCB+13                  ; not there yet: make it, empty
        lda  #0
@z:     sta  (SLOTP),y
        iny
        cpy  #S_FCB+33
        bne  @z
        ldx  #P_MAKE
        jsr  PEM_FCB
        cmp  #$FF
        beq  @err
@rec:   lda  TBLK
        and  #$7F
        ldy  #S_FCB+32
        sta  (SLOTP),y
        clc
        rts
@err:   sec
        rts

; REL_FLUSH: write the cached block back if it was changed.  C=1 on error.
REL_FLUSH:
        lda  RDIRTY
        beq  @ok
        lda  RBLK
        sta  TBLK
        lda  RBLK+1
        sta  TBLK+1
        jsr  REL_SEEK
        bcs  @x
        jsr  SET_DMA
        ldx  #P_WRITE
        jsr  PEM_FCB
        cmp  #1
        bcs  @x
        lda  #0
        sta  RDIRTY
        lda  RBLK                       ; RNBLK = max(RNBLK, RBLK + 1)
        cmp  RNBLK
        lda  RBLK+1
        sbc  RNBLK+1
        bcc  @ok
        lda  RBLK
        clc
        adc  #1
        sta  RNBLK
        lda  RBLK+1
        adc  #0
        sta  RNBLK+1
@ok:    clc
@x:     rts

; REL_EMPTY: fill the buffer for block RBLK with empty records ($FF at
; the start of each record, $00 elsewhere) and mark it changed.
REL_EMPTY:
        lda  RBLK                       ; RR = (RBLK * 128) mod L
        sta  TB
        lda  RBLK+1
        sta  TB+1
        lda  #0
        sta  RR
        ldx  #23
@m:     asl  TB
        rol  TB+1
        rol  RR
        bcs  @s
        lda  RR
        cmp  RL
        bcc  @n
@s:     lda  RR                         ; C=1 on both paths
        sbc  RL
        sta  RR
@n:     dex
        bne  @m
        ldy  #S_BUF
@f:     lda  #0
        ldx  RR
        bne  @z
        lda  #$FF
@z:     sta  (SLOTP),y
        inx
        cpx  RL
        bne  @k
        ldx  #0
@k:     stx  RR
        iny
        cpy  #S_BUF+128
        bne  @f
        lda  #1
        sta  RDIRTY
        clc
        rts

; REL_ENSURE: block CB in the cache.  A block past the end of the file is
; added (with every block before it) as empty records.  C=1 on error.
REL_ENSURE:
        lda  CB
        cmp  RBLK
        bne  @load
        lda  CB+1
        cmp  RBLK+1
        bne  @load
        clc
        rts
@load:  jsr  REL_FLUSH
        bcs  @x
@grow:  lda  RNBLK                      ; RNBLK < CB: append an empty block
        cmp  CB
        lda  RNBLK+1
        sbc  CB+1
        bcs  @have
        lda  RNBLK
        sta  RBLK
        lda  RNBLK+1
        sta  RBLK+1
        jsr  REL_EMPTY
        jsr  REL_FLUSH                  ; RNBLK grows by one
        bcs  @x
        bcc  @grow
@have:  lda  CB
        sta  RBLK
        sta  TBLK
        lda  CB+1
        sta  RBLK+1
        sta  TBLK+1
        lda  CB                         ; CB = RNBLK: a new block
        cmp  RNBLK
        bne  @read
        lda  CB+1
        cmp  RNBLK+1
        bne  @read
        jmp  REL_EMPTY
@read:  jsr  REL_SEEK
        bcs  @bad
        jsr  SET_DMA
        ldx  #P_READ
        jsr  PEM_FCB
        cmp  #1
        bcc  @x
@bad:   lda  #$FF                       ; nothing cached after an error
        sta  RBLK
        sta  RBLK+1
        sec
@x:     rts

; REL_READ: record IOB_REC into the FCB buffer
REL_READ:
        jsr  REL_LOAD
        jsr  REL_OFFSET
        bcs  @np
        lda  EB                         ; present when EB < RNBLK
        cmp  RNBLK
        lda  EB+1
        sbc  RNBLK+1
        bcc  @go
@np:    jsr  REL_SAVE
        jmp  IO_NOREC
@go:    jsr  REL_ENSURE
        bcs  @err
        lda  CI
        clc
        adc  #S_BUF
        tay
        lda  (SLOTP),y
        ldy  #0
        sta  (W62),y
        inc  W62
        bne  @n
        inc  W63
@n:     jsr  REL_NEXT
        jsr  DEC_COUNT
        bne  @go
        jsr  REL_SAVE
        jmp  IO_OK
@err:   jsr  REL_SAVE
        jmp  IO_FAIL

; REL_WRITE: the FCB buffer to record IOB_REC
REL_WRITE:
        jsr  REL_LOAD
        jsr  REL_OFFSET
        bcs  @err
@go:    jsr  REL_ENSURE
        bcs  @err
        lda  CI
        clc
        adc  #S_BUF
        sta  RW_Y
        ldy  #0
        lda  (W62),y
        ldy  RW_Y
        sta  (SLOTP),y
        lda  #1
        sta  RDIRTY
        inc  W62
        bne  @n
        inc  W63
@n:     jsr  REL_NEXT
        jsr  DEC_COUNT
        bne  @go
        jsr  REL_SAVE
        jmp  IO_OK
@err:   jsr  REL_SAVE
        jmp  IO_FAIL

; ======================================================================
;  Data
; ======================================================================
; (the variables are after CORD, below PROG)

SLOT_LO:        .byte <SLOTS, <(SLOTS+S_SIZE), <(SLOTS+2*S_SIZE), <(SLOTS+3*S_SIZE)
SLOT_HI:        .byte >SLOTS, >(SLOTS+S_SIZE), >(SLOTS+2*S_SIZE), >(SLOTS+3*S_SIZE)
SLOTS:          .res NSLOT*S_SIZE, 0

MSG_COBR:     .byte "COBOL 64 RUN-TIME FOR DOS/65", CR, 0
MSG_COBRUSE:      .byte "USAGE: COBR PROG [D]  (RUNS PROG.C1 + PROG.C2; D: DEBUG)", CR, 0
MSG_NOFILE:    .byte "NO FILE ", 0
MSG_BADFILE:   .byte "NOT A PROGRAM FOR THIS MEMORY SIZE: ", 0
MSG_NOTCOMP: .byte "PROGRAM IS NOT COMPILED", CR, 0

; ======================================================================
;  The C64 resident pieces CORD uses, unchanged (generated)
; ======================================================================
        .include "res_c64.s"

        .assert * <= $20D8, error, "resident part overlaps CORD"
        .res $20D8 - *, 0

; ======================================================================
;  Screen handling (milestone 5): segment HIGH, run at $B200; its start-up
;  copy R_INIT in segment INIT (see dos65.cfg).
; ======================================================================
        .import __HIGH_LOAD__, __HIGH_RUN__, __HIGH_SIZE__
        .include "screen.s"
        .segment "HIGH"
        .reloc
.ifdef VIDEO
        .include "term_video.s"         ; COBRV.COM: the PC6502's video card
.else
        .include "term_ansi.s"          ; COBR.COM: an ANSI terminal
.endif
        .assert * <= $B800, error, "screen code over $B7FF"
        .segment "CODE"
        .org $20D8                      ; back to absolute: CORD follows

; ======================================================================
;  CORD, the original interpreter (generated).  Its own labels stay in
;  this scope; what it calls outside itself resolves to the symbols above.
; ======================================================================
.scope CORD
        .include "cord.s"
.endscope
; ======================================================================
;  Variables: in the gap between the end of CORD and PROG
; ======================================================================
IOB:            .res 1                  ; working copy of the FCB (see res_c64.s)
IOB_LFN:        .res 1
IOB_BUF:        .res 2
IOB_LEN:        .res 2
IOB_NAME:       .res 2
IOB_REC:        .res 2
IOB_MODE:       .res 1
IOB_DRIVE:      .res 1

SAVED_SP:       .res 1
CON_COL:        .res 1
CO_X:           .res 1
CO_Y:           .res 1
LD_HDR:         .res 1
RS_X:           .res 1
FS_LFN:         .res 1
PF_FN:          .res 1
MF_IN:          .res 1
MF_OUT:         .res 1
MF_END:         .res 1
MF_TYPE:        .res 1
LFCB:           .res 33                 ; loader FCB

RBLK:           .res 2                  ; relative file: cached block ($FFFF none)
RDIRTY:         .res 1                  ;   1 = cached block changed
RNBLK:          .res 2                  ;   file size in blocks
TBLK:           .res 2                  ; block for REL_SEEK
TEX:            .res 1
CB:             .res 2                  ; current block / index
CI:             .res 1
EB:             .res 2                  ; block of a record's last byte
RL:             .res 1                  ; record length
ML:             .res 1
TB:             .res 2
RR:             .res 1
O0:             .res 1
O1:             .res 1
O2:             .res 1
RW_Y:           .res 1
R_ROW:          .res 1                  ; screen.s: the position (1-based,
R_COL:          .res 1                  ;   0 counts as 1)
R_FLAGS:        .res 1                  ;   ACCEPT's options (F_*)
R_POSD:         .res 1                  ;   1 = ACCEPT had a position
R_LINK:         .res 2                  ;   R_PEEK: the next line record
R_KEY:          .res 1                  ;   the key that ended the field
R_W:            .res 1                  ;   field width
R_POS:          .res 1                  ;   cursor in the field
R_ACC:          .res 1
R_V:            .res 1
R_LEN:          .res 1
R_X:            .res 1
R_NUM:          .res 1                  ; 0, or the numeric item's PIC type
R_SGN:          .res 1                  ; R_CONVERT: $30 or $50 (negative)
T_DIV:          .res 1                  ; term_ansi.s
T_DIG:          .res 1
        .assert * <= PROG, error, "CORD + variables overlap the program area"

CORD_X_INIT     = CORD::X_INIT
CORD_X_RUN      = CORD::X_RUN
CORD_TRACE_ACTIVE = CORD::X_TRACE_ACTIVE
CORD_SINGLE_STEP = CORD::X_SINGLE_STEP
CORD_X_DEBUG_START = CORD::X_DEBUG_START
C_X_FETCH       = CORD::X_FETCH         ; for screen.s
C_X_OPERAND     = CORD::X_OPERAND
C_X_STMT_DONE   = CORD::X_STMT_DONE
C_X_TRACE_VALUE = CORD::X_TRACE_VALUE
C_X_TAKE_IMPERATIVE = CORD::X_TAKE_IMPERATIVE
C_X_SKIP_TO_SLOT = CORD::X_SKIP_TO_SLOT
C_X_ACCEPT_FILL = CORD::X_ACCEPT_FILL
C_X_ACCEPT_LINE = CORD::X_ACCEPT_LINE
C_X_ACCEPT_1_KEY_GET = CORD::X_ACCEPT_1_KEY_GET
C_X_DISPLAY_ITEM = CORD::X_DISPLAY_ITEM
C_X_DISPLAY_END = CORD::X_DISPLAY_END
C_OPD           = CORD::OPD
C_OPD_A         = CORD::OPD_A
C_OPD_PIC       = CORD::OPD+6           ; the PIC type: $B5 numeric, $C5 edited
C_OPD_DIGITS    = CORD::OPD+7           ; digits
C_OPD_INT       = CORD::OPD+8           ; integer digits
C_OPD_SIGNED    = CORD::OPD+10          ; 1: signed
C_NUM_A_SIGN    = CORD::NUM_A+37        ; sign class: $30 none, $40 +, $50 -
C_PH            = CORD::PH              ; the program's decimal point character
C_TRACE_ACTIVE  = CORD::X_TRACE_ACTIVE
C_X_PARSE_NUMBER = CORD::X_PARSE_NUMBER
C_X_STORE_NUM   = CORD::X_STORE_NUM

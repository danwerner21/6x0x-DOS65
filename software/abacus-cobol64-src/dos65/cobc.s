; ----------------------------------------------------------------------
; cobc.s - COBOL 64 compiler for DOS/65 (PC6502)
;
;     A>COBC PROG        compiles PROG.COB into PROG.C1 + PROG.C2
;     A>COBC B:PROG.CBL  (drive and type may be given; the output goes to
;                        the drive of the source)
;     A>COBC PROG L      also writes the listing PROG.LST (LIST_BODY)
;     A>COBC PROG P      also prints the listing (PEM list device)
;
; The original compiler, unchanged: COEDIT's tokeniser builds the program
; one source line at a time, then COSYN (pass 1) and COSYNP (pass 2)
; compile it, as on the C64.  The three are far too big to be in memory
; together, so they stay overlays, loaded from COEDIT.OVL, COSYN.OVL and
; COSYNP.OVL on the current drive.  Memory while it runs:
;
;   $0800        jmp COBC_START, then this file: start-up, driver, console
;                and files on PEM, and the kept C64 resident pieces
;                (res_cobc.s, generated)
;   $20D8-$5FFF  overlay area: COEDIT, then COSYN, then COSYNP (coedit.s,
;                cosyn.s, cosynp.s, generated), with their resident and
;                KERNAL calls bound to the routines here
;   $6000-$64FF  the messages kept for the listing (MSG_STORE)
;   $6500        program image C1
;   ...-$B1FF    tables C2 (TABLE_TOP; COBR keeps $B200-$B7FF)
;   $B800        DOS/65 - never written
;
; The result is the same as tools/cobc.py gives on the PC: the source
; lines are read by the rules of tools/cobsrc.py read_source, and the
; files are written as cobcomp_ref.save writes them.  One ld65 run writes
; cobc.com and the three .ovl files (cobc.cfg).  See docs/PORTING.md,
; milestone 3.
; ----------------------------------------------------------------------

        .setcpu "6502"

TABLE_TOP       = $B1FF                 ; must end a page (see cobc.py --top)
PROG            = $6500                 ; program header
PH_STATUS       = $6503                 ; 1 after a failed pass, 2 = compiled
PH_CODE_END     = $6504                 ; end of C1 (exclusive)
PH_TAB_PTR      = $6508                 ; start of C2
PH_STATE        = $650E
PH_ERRORS       = $650F
OVL_ENTRY       = $20D8                 ; overlay area: entry point = start

; SOURCE-COMPUTER and OBJECT-COMPUTER must name DOS65 (C64 on the C64): the
; check in COSYN compares COMPUTER_NAME_SIZE bytes (length byte + text).
COMPUTER_NAME   = K_DOS65
COMPUTER_NAME_SIZE = 6

        .include "dos65.inc"

WITH_LISTING    = 1                     ; pemcon.s: CON_SINK
MSG_STORE       = $6000                 ; the listing's messages, up to PROG
LST_PAGE        = 60                    ; lines on a page of 66 (header incl.)
FF              = $0C                   ; form feed
MP              = SLOTP                 ; zero page: MSG_KEEP / MSG_LIST pointer

TAB             = $09
LINEMAX         = 80                    ; columns kept of a source line

        .org $0800
        jmp  COBC_START

; ======================================================================
;  Start-up and driver
;
;  1. load COEDIT and start a new program (ED_NEW_PROGRAM)
;  2. read the source once to see whether every line has a 6-digit
;     sequence number in columns 1-6
;  3. read it again and give each line to LN_STORE in INBUF: the line
;     number, columns 7-80, CR
;  4. if the tokeniser printed nothing, RUN_COSYN: pass 1, pass 2, then
;     COMPILE_DONE writes PROG.C1 and PROG.C2 if there are no errors
; ======================================================================
COBC_START:
        cld
        tsx
        stx  SAVED_SP
        lda  #0
        sta  CON_COL
        sta  TOKERRS
        sta  TOKPHASE
        sta  CON_SINK
        sta  LOPEN
        sta  MSGFULL
        sta  LSTERR
        sta  MSG_STORE                  ; no messages kept
        lda  #<MSG_STORE
        sta  MP
        lda  #>MSG_STORE
        sta  MP+1
        lda  #' '
        sta  HISTNUM
        lda  DFLFCB+17                  ; COBC PROG L / COBC PROG P
        cmp  #'L'
        beq  @lst
        cmp  #'P'
        beq  @lst
        lda  #0
@lst:   sta  LSTDEV
        lda  #<MSG_COBC
        ldy  #>MSG_COBC
        jsr  CON_STR
        jsr  CRLF
        lda  DFLFCB+1                   ; a name on the command line?
        cmp  #' '
        bne  @have
        lda  #<MSG_COBCUSE
        ldy  #>MSG_COBCUSE
        jsr  CON_STR
        jmp  COBC_EXIT
@have:
        ldx  #11                        ; keep drive, name and type: the
@keep:  lda  DFLFCB,x                   ; default FCB is not ours
        sta  SRCNAME,x
        dex
        bpl  @keep
        lda  SRCNAME+9                  ; no type given: .COB
        cmp  #' '
        bne  @typed
        lda  #'C'
        sta  SRCNAME+9
        lda  #'O'
        sta  SRCNAME+10
        lda  #'B'
        sta  SRCNAME+11
@typed:
        lda  #$2F                       ; $00 as on a C64 (6510 port direction):
        sta  $00                        ; COEDIT $46C0 and COSYN $4A44 read it
        lda  #$03                       ; as MAIN_INIT on the C64
        sta  END_REC_TYPE
        lda  #<OVL_COEDIT
        sta  PTR1
        lda  #>OVL_COEDIT
        sta  PTR1H
        jsr  LOAD_OVERLAY
        lda  RESULT
        beq  @loaded
        jmp  COBC_EXIT
@loaded:
        lda  #'E'
        sta  CUR_OVERLAY
        jsr  ED_NEW_PROGRAM

        ; pass 1 over the text: numbered?
        jsr  SRC_OPEN
        bcc  *+5
        jmp  COBC_EXIT
        lda  #1
        sta  NUMBERED
        lda  #0
        sta  ANYLINE
@scan:  jsr  READ_LINE
        bcs  @scanned
        lda  #1
        sta  ANYLINE
        lda  LLEN
        cmp  #6
        bcc  @plain
        ldx  #5
@dig:   lda  LBUF,x
        cmp  #'0'
        bcc  @plain
        cmp  #'9'+1
        bcs  @plain
        dex
        bpl  @dig
        bmi  @scan
@plain: lda  #0
        sta  NUMBERED
        beq  @scan
@scanned:
        lda  ANYLINE                    ; no lines: not numbered
        bne  @pass2
        sta  NUMBERED

        ; pass 2: every line to the tokeniser
@pass2: jsr  SRC_OPEN
        bcs  COBC_EXIT
        ldx  #5
        lda  #'0'
@cnt:   sta  LCOUNT,x                   ; 000000, then 000100, 000200, ...
        dex
        bpl  @cnt
        lda  #1
        sta  TOKPHASE
@line:  jsr  READ_LINE
        bcs  @tokenised
        jsr  MAKE_INBUF
        tsx
        stx  LS_SP
        jsr  LN_STORE
        ldx  LS_SP
        txs
        jmp  @line
@tokenised:
        lda  #0
        sta  TOKPHASE
        lda  TOKERRS
        beq  @ok
        jsr  LIST_BODY
        jmp  NOT_COMPILED
@ok:
        lda  #1                         ; as saved by the editor (cobc.py does
        sta  PH_STATE                   ; the same)
        jmp  RUN_COSYN

NOT_COMPILED:
        lda  #<MSG_NOTCOMP
        ldy  #>MSG_NOTCOMP
        jsr  CON_STR
        ; fall through

; COBC_EXIT: back to CCM, from any depth (the overlays are entered with
; jumps, as on the C64).
COBC_EXIT:
        jsr  FRESH_LINE
        ldx  SAVED_SP
        txs
        jmp  LST_CLOSE

; ----------------------------------------------------------------------
;  MAKE_INBUF: the line in LBUF/LLEN as LN_STORE reads it from INBUF:
;  6 ASCII digits (columns 1-6, or the line counter), columns 7-80, CR.
;  Lower case outside quotes becomes upper case, except in a comment
;  line ('*' or '/' in column 7).  The number is also kept in LNUM for
;  the tokeniser's messages.
; ----------------------------------------------------------------------
MAKE_INBUF:
        lda  NUMBERED
        bne  @num
        ldx  #3                         ; LCOUNT += 100
@inc:   inc  LCOUNT,x
        lda  LCOUNT,x
        cmp  #'9'+1
        bne  @cpy
        lda  #'0'
        sta  LCOUNT,x
        dex
        bpl  @inc
@cpy:   ldx  #5
@c:     lda  LCOUNT,x
        sta  LBUF,x
        dex
        bpl  @c
@num:   ldx  #5
@n:     lda  LBUF,x
        sta  INBUF,x
        sta  LNUM,x
        dex
        bpl  @n
        lda  #0
        sta  QUOTE
        sta  NOFOLD
        lda  LLEN
        cmp  #7
        bcc  @body
        lda  LBUF+6
        cmp  #'*'
        beq  @cmt
        cmp  #'/'
        bne  @body
@cmt:   inc  NOFOLD
@body:  ldx  #6
@b:     cpx  LLEN
        bcs  @end
        lda  LBUF,x
        cmp  #'"'
        bne  @fold
        pha
        lda  QUOTE
        eor  #1
        sta  QUOTE
        pla
@fold:  ldy  NOFOLD
        bne  @put
        ldy  QUOTE
        bne  @put
        cmp  #'a'
        bcc  @put
        cmp  #'z'+1
        bcs  @put
        and  #$DF
@put:   sta  INBUF,x
        inx
        bne  @b
@end:   lda  #CR
        sta  INBUF,x
        rts

; ======================================================================
;  Source file: SRC_OPEN, READ_LINE
; ======================================================================

; SRC_OPEN: open the source from the start.  C=1 (message printed) when
; there is none.
SRC_OPEN:
        ldx  #11
@n:     lda  SRCNAME,x
        sta  FCB,x
        dex
        bpl  @n
        jsr  FCB_CLEAR
        lda  #<FCB
        ldy  #>FCB
        ldx  #P_OPEN
        jsr  PEM
        cmp  #$FF
        bne  @ok
        lda  #<MSG_NOFILE
        ldy  #>MSG_NOFILE
        jsr  CON_STR
        jsr  PRINT_FCB_NAME
        jsr  CRLF
        sec
        rts
@ok:    lda  #$80                       ; buffer empty
        sta  SBI
        lda  #0
        sta  SEOF
        sta  PREVCR
        clc
        rts

; FCB_CLEAR: FCB bytes 12-32 to zero (extent, record counts, next record).
FCB_CLEAR:
        ldx  #12
        lda  #0
@z:     sta  FCB,x
        inx
        cpx  #33
        bne  @z
        rts

; GET_CH: next byte of the source in A, C=0; C=1 at the end of the file
; (the physical end or the first $1A).
GET_CH:
        lda  SEOF
        bne  @eof
        ldx  SBI
        bpl  @have
        lda  #<SRCBUF
        ldy  #>SRCBUF
        ldx  #P_SETDMA
        jsr  PEM
        lda  #<FCB
        ldy  #>FCB
        ldx  #P_READ
        jsr  PEM
        cmp  #0
        bne  @end
        ldx  #0
@have:  lda  SRCBUF,x
        inx
        stx  SBI
        cmp  #EOFCH
        beq  @end
        clc
        rts
@end:   lda  #1
        sta  SEOF
@eof:   sec
        rts

; READ_LINE: the next line into LBUF, LLEN columns (at most 80, tabs
; expanded to 8-column stops).  A line ends at CR, LF or CR LF.  C=1 when
; there is no more line; a last line without an end is still a line.
READ_LINE:
        lda  #0
        sta  COL
        sta  GOT
@c:     jsr  GET_CH
        bcs  @eof
        cmp  #LF
        bne  @notlf
        lda  PREVCR                     ; the LF of a CR LF: skip it
        beq  @end
        lda  #0
        sta  PREVCR
        beq  @c
@notlf: ldx  #0
        stx  PREVCR
        cmp  #CR
        beq  @cr
        ldx  #1
        stx  GOT
        cmp  #TAB
        beq  @tab
        jsr  PUT_COL
        jmp  @c
@tab:   lda  #' '
        jsr  PUT_COL
        lda  COL
        and  #7
        bne  @tab
        beq  @c
@cr:    lda  #1
        sta  PREVCR
@end:   jsr  @len
        clc
        rts
@eof:   jsr  @len
        lda  GOT
        bne  @last
        sec
        rts
@last:  clc
        rts
@len:   lda  COL                        ; LLEN = min(COL, 80)
        cmp  #LINEMAX
        bcc  @l
        lda  #LINEMAX
@l:     sta  LLEN
        rts

; PUT_COL: A into column COL of the line (dropped past column 80).  COL
; keeps counting for the tab stops; it stays below 256 with the same
; value mod 8.
PUT_COL:
        ldx  COL
        cpx  #LINEMAX
        bcs  @skip
        sta  LBUF,x
@skip:  inx
        cpx  #$F8
        bne  @x
        ldx  #$80
@x:     stx  COL
        rts

; ======================================================================
;  The compiler chain (the C64's RUN_COSYN ... COMPILE_NEXT, $18BE-$191D)
;  RUN_COSYN loads COSYN and enters it.  When a pass ends it jumps to
;  COMPILE_NEXT: after COSYNP, or when pass 1 left PH_STATUS = 1, the
;  compile is over (COMPILE_DONE); otherwise load COSYNP and enter it.
; ======================================================================
RUN_COSYN:
        lda  #<OVL_COSYN
        sta  PTR1
        lda  #>OVL_COSYN
        sta  PTR1H
        jsr  LOAD_OVERLAY
        lda  RESULT
        beq  @go
        jmp  COBC_EXIT
@go:    lda  #'S'
        sta  CUR_OVERLAY
        jmp  OVL_ENTRY

COMPILE_NEXT:
        lda  CUR_OVERLAY
        cmp  #'P'
        beq  COMPILE_DONE
        lda  PH_STATUS
        cmp  #1
        beq  COMPILE_DONE
        lda  #<OVL_COSYNP
        sta  PTR1
        lda  #>OVL_COSYNP
        sta  PTR1H
        jsr  LOAD_OVERLAY
        lda  RESULT
        beq  @go
        jmp  COBC_EXIT
@go:    lda  #'P'
        sta  CUR_OVERLAY
        jmp  OVL_ENTRY

; COMPILE_DONE: compiled without errors (PH_STATUS = 2, PH_ERRORS = 0):
; write PROG.C1 ($6500 .. PH_CODE_END-1) and PROG.C2 (PH_TAB_PTR ..
; TABLE_TOP), each with its 2-byte load address, and show where they go.
COMPILE_DONE:
        ldx  SAVED_SP                   ; the passes end with a jump
        txs
        jsr  LIST_BODY
        lda  PH_STATUS
        cmp  #2
        bne  @bad
        lda  PH_ERRORS
        beq  @ok
@bad:   jmp  NOT_COMPILED
@ok:    lda  #<PROG                     ; C1
        sta  PTR1
        lda  #>PROG
        sta  PTR1H
        lda  PH_CODE_END
        sta  WEND
        lda  PH_CODE_END+1
        sta  WEND+1
        lda  #'1'
        jsr  WRITE_PART
        bcc  @c1
        jmp  COBC_EXIT
@c1:
        lda  #'$'
        jsr  SCR_OUT
        lda  #>PROG
        ldx  #<PROG
        jsr  PRINT_HEX16
        lda  #'-'
        jsr  SCR_OUT
        lda  #'$'
        jsr  SCR_OUT
        sec
        lda  PH_CODE_END
        sbc  #1
        tax
        lda  PH_CODE_END+1
        sbc  #0
        jsr  PRINT_HEX16
        jsr  CRLF
        lda  PH_TAB_PTR                 ; C2
        sta  PTR1
        lda  PH_TAB_PTR+1
        sta  PTR1H
        lda  #<(TABLE_TOP+1)
        sta  WEND
        lda  #>(TABLE_TOP+1)
        sta  WEND+1
        lda  #'2'
        jsr  WRITE_PART
        bcs  @fail
        lda  #'$'
        jsr  SCR_OUT
        lda  PH_TAB_PTR+1
        ldx  PH_TAB_PTR
        jsr  PRINT_HEX16
        lda  #'-'
        jsr  SCR_OUT
        lda  #'$'
        jsr  SCR_OUT
        lda  #>TABLE_TOP
        ldx  #<TABLE_TOP
        jsr  PRINT_HEX16
        lda  #<MSG_FREE1
        ldy  #>MSG_FREE1
        jsr  CON_STR
        sec                             ; free = PH_TAB_PTR - PH_CODE_END
        lda  PH_TAB_PTR
        sbc  PH_CODE_END
        tax
        lda  PH_TAB_PTR+1
        sbc  PH_CODE_END+1
        jsr  PRINT_DEC16
        lda  #<MSG_FREE2
        ldy  #>MSG_FREE2
        jsr  CON_STR
@fail:  jmp  COBC_EXIT

; ----------------------------------------------------------------------
;  WRITE_PART: A = '1' or '2': write <name>.C<A> (replacing any old
;  file) with the load address PTR1 and the bytes PTR1 .. WEND-1.  The
;  last record is padded with $1A.  On success the name and two spaces
;  are printed and C=0; otherwise C=1, message printed.
; ----------------------------------------------------------------------
WRITE_PART:
        pha
        ldx  #8
@n:     lda  SRCNAME,x
        sta  FCB,x
        dex
        bpl  @n
        lda  #'C'
        sta  FCB+9
        pla
        sta  FCB+10
        lda  #' '
        sta  FCB+11
        jsr  FCB_CLEAR
        lda  #<FCB
        ldy  #>FCB
        ldx  #P_DELETE
        jsr  PEM
        jsr  FCB_CLEAR
        lda  #<FCB
        ldy  #>FCB
        ldx  #P_MAKE
        jsr  PEM
        cmp  #$FF
        beq  @fail
        lda  #0
        sta  WBI
        lda  PTR1                       ; load address
        jsr  PUT_BYTE
        bcs  @fail
        lda  PTR1H
        jsr  PUT_BYTE
        bcs  @fail
@byte:  lda  PTR1                       ; PTR1 < WEND?
        cmp  WEND
        lda  PTR1H
        sbc  WEND+1
        bcs  @pad
        ldy  #0
        lda  (PTR1),y
        jsr  PUT_BYTE
        bcs  @fail
        inc  PTR1
        bne  @byte
        inc  PTR1H
        bne  @byte
@pad:   lda  WBI                        ; a part-filled last record
        beq  @close
        lda  #EOFCH
        jsr  PUT_BYTE
        bcs  @fail
        jmp  @pad
@close: lda  #<FCB
        ldy  #>FCB
        ldx  #P_CLOSE
        jsr  PEM
        cmp  #$FF
        beq  @fail
        jsr  PRINT_FCB_NAME
        lda  #' '
        jsr  SCR_OUT
        lda  #' '
        jsr  SCR_OUT
        clc
        rts
@fail:  lda  #<MSG_NOWRITE
        ldy  #>MSG_NOWRITE
        jsr  CON_STR
        jsr  PRINT_FCB_NAME
        jsr  CRLF
        sec
        rts

; PUT_BYTE: A to the output record; a full record is written.  C=1 when
; the disk is full.
PUT_BYTE:
        ldx  WBI
        sta  SRCBUF,x
        inx
        stx  WBI
        bpl  @ok
        lda  #<SRCBUF
        ldy  #>SRCBUF
        ldx  #P_SETDMA
        jsr  PEM
        lda  #<FCB
        ldy  #>FCB
        ldx  #P_WRITE
        jsr  PEM
        cmp  #0
        bne  @full
        lda  #0
        sta  WBI
@ok:    clc
        rts
@full:  sec
        rts

; ----------------------------------------------------------------------
;  LOAD_OVERLAY: (PTR1) -> length-prefixed name (at most 8 characters),
;  then the address of the overlay's stamp.  Reads <name>.OVL from the
;  current drive into the overlay area, one 128-byte record at a time
;  straight into place.  RESULT = 0 when loaded; otherwise a message is
;  printed and RESULT = 1.
;
;  The overlays call this file by address, so they only work with the
;  cobc.com of the same build.  Each ends with OVL_STAMP, which follows
;  those addresses; an overlay from another build is refused.
; ----------------------------------------------------------------------
LOAD_OVERLAY:
        lda  #0                         ; drive 0 (current), name in blanks
        sta  FCB
        ldx  #8
        lda  #' '
@b:     sta  FCB,x
        dex
        bne  @b
        ldy  #0
        lda  (PTR1),y
        tax                             ; X = name length
@n:     iny
        lda  (PTR1),y
        sta  FCB,y
        dex
        bne  @n
        lda  #'O'
        sta  FCB+9
        lda  #'V'
        sta  FCB+10
        lda  #'L'
        sta  FCB+11
        jsr  FCB_CLEAR
        lda  #<FCB
        ldy  #>FCB
        ldx  #P_OPEN
        jsr  PEM
        cmp  #$FF
        beq  @nofile
        lda  #<OVL_ENTRY
        sta  PTR2
        lda  #>OVL_ENTRY
        sta  PTR2H
@rec:   lda  PTR2H                      ; a whole record below MSG_STORE?
        cmp  #>(MSG_STORE-$80)          ; (each overlay ends below it, see
        bcc  @read                      ; the .asserts; what is beyond is
        bne  @eof                       ; padding, as XMODEM-1K leaves, and
        lda  PTR2                       ; must not reach the messages)
        cmp  #<(MSG_STORE-$80)
        beq  @read
        bcs  @eof
@read:  lda  PTR2
        ldy  PTR2H
        ldx  #P_SETDMA
        jsr  PEM
        lda  #<FCB
        ldy  #>FCB
        ldx  #P_READ
        jsr  PEM
        cmp  #0
        bne  @eof
        clc
        lda  PTR2
        adc  #$80
        sta  PTR2
        bcc  @rec
        inc  PTR2H
        bne  @rec
@eof:   ldy  #0                         ; the stamp
        lda  (PTR1),y
        tay
        iny
        lda  (PTR1),y
        sta  PTR2
        iny
        lda  (PTR1),y
        sta  PTR2H
        ldy  #0
        lda  (PTR2),y
        cmp  #<OVL_STAMP
        bne  @old
        iny
        lda  (PTR2),y
        cmp  #>OVL_STAMP
        bne  @old
        lda  #0
        sta  RESULT
        rts
@old:   lda  #<MSG_OVLOLD
        ldy  #>MSG_OVLOLD
        jmp  @fail
@nofile:
        lda  #<MSG_NOFILE
        ldy  #>MSG_NOFILE
@fail:  jsr  CON_STR
        jsr  PRINT_FCB_NAME
        jsr  CRLF
        lda  #1
        sta  RESULT
        rts

; PRINT_FCB_NAME: the name in FCB as NAME.TYP (no drive).
PRINT_FCB_NAME:
        ldx  #1
@n:     lda  FCB,x
        cmp  #' '
        beq  @dot
        jsr  SCR_OUT
        inx
        cpx  #9
        bne  @n
@dot:   lda  #'.'
        jsr  SCR_OUT
        ldx  #9
@t:     lda  FCB,x
        cmp  #' '
        beq  @x
        jsr  SCR_OUT
        inx
        cpx  #12
        bne  @t
@x:     rts

; ======================================================================
;  Console
; ======================================================================

        .include "pemcon.s"

; PRINT_LINE: copy 80 bytes from (PTR1) to OUTBUF and print it.
; PRINT_OUTBUF: print the message in OUTBUF on a line of its own.  The
; compiler's messages are 74 bytes of a table where they follow each
; other, so the text is cut as cobcomp_ref.py does: at the CR (at most
; 80 bytes), then after the leading '*'s at the next "**", without
; trailing spaces.  An empty message prints nothing.  While the
; tokeniser runs, a message is a rejected line: it is counted and shown
; with the line number.
PRINT_LINE:
        ldy  #0
@c:     lda  (PTR1),y
        sta  OUTBUF,y
        iny
        cpy  #$50
        bne  @c
PRINT_OUTBUF:
        ldy  #0                         ; MEND = first CR, or 80
@e:     lda  OUTBUF,y
        cmp  #CR
        beq  @ge
        iny
        cpy  #$50
        bne  @e
@ge:    sty  MEND
        ldy  #0                         ; skip the leading '*'s
@s:     cpy  MEND
        beq  @k
        lda  OUTBUF,y
        cmp  #'*'
        bne  @k
        iny
        bne  @s
@k:     iny                             ; "**" at Y, Y+1 (both before MEND)?
        cpy  MEND
        dey
        bcs  @t
        lda  OUTBUF,y
        cmp  #'*'
        bne  @nx
        lda  OUTBUF+1,y
        cmp  #'*'
        beq  @cut
@nx:    iny
        bne  @k
@t:     ldy  MEND
@cut:   cpy  #0                         ; drop trailing spaces
        beq  @x
        lda  OUTBUF-1,y
        cmp  #' '
        bne  @show
        dey
        bne  @cut
@x:     rts                             ; empty
@show:  sty  MEND
        jsr  MSG_KEEP
        jsr  FRESH_LINE
        lda  TOKPHASE
        beq  @text
        inc  TOKERRS
        ldx  #0
@ln:    lda  LNUM,x
        jsr  SCR_OUT
        inx
        cpx  #6
        bne  @ln
        lda  #' '
        jsr  SCR_OUT
@text:  ldy  #0
@o:     lda  OUTBUF,y
        jsr  SCR_OUT
        iny
        cpy  MEND
        bne  @o
        jmp  CRLF

; ======================================================================
;  The listing (COBC PROG L / P)
;
;  While the source is tokenised and compiled, MSG_KEEP keeps every
;  message PRINT_OUTBUF shows, with the number of its line, in MSG_STORE
;  ($6000-$64FF: no overlay reaches it, and the program starts at $6500):
;  6 digits, the text, CR; a 0 ends the list.  The tokeniser's messages
;  are about the line it is on (LNUM).  Those of COSYN and COSYNP follow
;  the lines they show before an error (the compiler's line history,
;  "NNNNNN text"): a message is about the last of them.  Messages before
;  any such line (**START SYNTAX) are not kept.
;
;  When the compile is over, LIST_BODY reads the source again and writes
;  each line as the compiler saw it (the line number, columns 7-80 as
;  typed) with its messages under it, in pages of LST_PAGE lines with a
;  header.  Then CON_SINK copies the console to the listing as well, so
;  that it ends with what COBC prints at the end (the C1/C2 lines, or NOT
;  COMPILED).  COBC_EXIT closes it (LST_CLOSE).
; ======================================================================

; MSG_KEEP: OUTBUF[0..MEND) is about to be shown.
MSG_KEEP:
        lda  LSTDEV
        beq  @x
        lda  TOKPHASE
        bne  @tok
        ldx  #5                         ; a line of the history?
@d:     lda  OUTBUF,x
        cmp  #'0'
        bcc  @msg
        cmp  #'9'+1
        bcs  @msg
        dex
        bpl  @d
        ldx  #5                         ; yes: the messages after it are its
@h:     lda  OUTBUF,x
        sta  HISTNUM,x
        dex
        bpl  @h
@x:     rts
@tok:   ldx  #5
@t:     lda  LNUM,x
        sta  HISTNUM,x
        dex
        bpl  @t
@msg:   lda  HISTNUM
        cmp  #' '
        beq  @x
        lda  MEND                       ; room for 6 + MEND + CR + the end?
        clc
        adc  #8
        adc  MP
        lda  MP+1
        adc  #0
        cmp  #>PROG
        bcs  @full
        ldy  #0
@n:     lda  HISTNUM,y
        sta  (MP),y
        iny
        cpy  #6
        bne  @n
        ldx  #0
@c:     cpx  MEND
        beq  @e
        lda  OUTBUF,x
        sta  (MP),y
        iny
        inx
        bne  @c
@e:     lda  #CR
        sta  (MP),y
        iny
        lda  #0
        sta  (MP),y
        tya
        clc
        adc  MP
        sta  MP
        bcc  @r
        inc  MP+1
@r:     rts
@full:  lda  #1
        sta  MSGFULL
        rts

; LIST_BODY: at the end of the compile (before COMPILE_DONE writes the
; files, or before NOT COMPILED), write the listing up to the summary.
LIST_BODY:
        lda  LSTDEV
        bne  @go
@x:     rts
@go:    cmp  #'P'
        beq  @open
        ldx  #8                         ; <name>.LST on the source's drive
@nm:    lda  SRCNAME,x
        sta  LFCB,x
        dex
        bpl  @nm
        lda  #'L'
        sta  LFCB+9
        lda  #'S'
        sta  LFCB+10
        lda  #'T'
        sta  LFCB+11
        jsr  LFCB_CLEAR
        lda  #<LFCB
        ldy  #>LFCB
        ldx  #P_DELETE
        jsr  PEM
        jsr  LFCB_CLEAR
        lda  #<LFCB
        ldy  #>LFCB
        ldx  #P_MAKE
        jsr  PEM
        cmp  #$FF
        bne  @open
        lda  #0                         ; no listing
        sta  LSTDEV
        lda  #<MSG_NOWRITE
        ldy  #>MSG_NOWRITE
        jsr  CON_STR
        ldx  #8
@fn:    lda  LFCB,x
        sta  FCB,x
        dex
        bpl  @fn
        lda  #'L'
        sta  FCB+9
        lda  #'S'
        sta  FCB+10
        lda  #'T'
        sta  FCB+11
        jsr  PRINT_FCB_NAME
        jmp  CRLF
@open:  lda  #0
        sta  LBI
        sta  LPAGE
        inc  LOPEN
        jsr  LST_HEAD
        jsr  SRC_OPEN                   ; the source once more
        bcs  @end
        ldx  #5
        lda  #'0'
@cnt:   sta  LCOUNT,x
        dex
        bpl  @cnt
@line:  jsr  READ_LINE
        bcs  @end
        jsr  MAKE_INBUF                 ; LNUM, and the number in LBUF
        ldx  LLEN                       ; without trailing spaces
@tr:    cpx  #7
        bcc  @l
        lda  LBUF-1,x
        cmp  #' '
        bne  @l
        dex
        bne  @tr
@l:     cpx  #6
        bcs  @l6
        ldx  #6
@l6:    stx  LLEN
        ldx  #0
@o:     lda  LBUF,x
        jsr  LST_PUT
        inx
        cpx  LLEN
        bne  @o
        jsr  LST_NL
        lda  #0                         ; its messages
        jsr  MSG_LIST
        jmp  @line
@end:   lda  #1                         ; any left (not about a line read)
        jsr  MSG_LIST
        lda  MSGFULL
        beq  @sum
        ldx  #0
@more:  lda  MSG_MORE,x
        beq  @mnl
        jsr  LST_PUT
        inx
        bne  @more
@mnl:   jsr  LST_NL
@sum:   jsr  LST_NL
        lda  #$80                       ; the summary: console and listing
        sta  CON_SINK
        rts

; MSG_LIST: A = 0: list the kept messages about line LNUM; A = 1: list
; all, with their line numbers.  Each is marked ($FF) once listed.
MSG_LIST:
        sta  LALL
        lda  #<MSG_STORE
        sta  MP
        lda  #>MSG_STORE
        sta  MP+1
@rec:   ldy  #0
        lda  (MP),y
        beq  @x                         ; the end
        cmp  #$FF
        beq  @skip                      ; listed
        lda  LALL
        bne  @show
@cmp:   lda  (MP),y
        cmp  LNUM,y
        bne  @skip
        iny
        cpy  #6
        bne  @cmp
@show:  ldy  #0
        lda  LALL
        beq  @t
@num:   lda  (MP),y
        jsr  LST_PUT
        iny
        cpy  #6
        bne  @num
        lda  #' '
        jsr  LST_PUT
@t:     ldy  #6
@tx:    lda  (MP),y
        cmp  #CR
        beq  @nl
        jsr  LST_PUT
        iny
        bne  @tx
@nl:    jsr  LST_NL
        ldy  #0
        lda  #$FF
        sta  (MP),y
@skip:  ldy  #6                         ; to the next record
@sk:    lda  (MP),y
        iny
        cmp  #CR
        bne  @sk
        tya
        clc
        adc  MP
        sta  MP
        bcc  @rec
        inc  MP+1
        bne  @rec
@x:     rts

; LST_NL: end a line of the listing; a full page gets a new one.
LST_NL:
        lda  #CR
        jsr  LST_PUT
        lda  #LF
        jsr  LST_PUT
        inc  LLINES
        lda  LLINES
        cmp  #LST_PAGE
        bne  LST_RTS
        ; fall through
; LST_HEAD: a page: form feed (but before the first), the header, a blank
; line.  The header goes through the console routines with CON_SINK =
; listing only.
LST_HEAD:
        lda  LPAGE
        beq  @first
        lda  #FF
        jsr  LST_PUT
@first: inc  LPAGE
        lda  CON_SINK
        pha
        lda  CON_COL
        pha
        lda  #$C0
        sta  CON_SINK
        lda  #<MSG_COBC                 ; "COBOL 64 COMPILER FOR DOS/65"
        ldy  #>MSG_COBC
        jsr  CON_STR
        lda  #<MSG_LSRC
        ldy  #>MSG_LSRC
        jsr  CON_STR
        ldx  #1                         ; NAME.TYP of the source
@n:     lda  SRCNAME,x
        cmp  #' '
        beq  @dot
        jsr  SCR_OUT
        inx
        cpx  #9
        bne  @n
@dot:   lda  #'.'
        jsr  SCR_OUT
        ldx  #9
@t:     lda  SRCNAME,x
        cmp  #' '
        beq  @pg
        jsr  SCR_OUT
        inx
        cpx  #12
        bne  @t
@pg:    lda  #<MSG_LPAGE
        ldy  #>MSG_LPAGE
        jsr  CON_STR
        lda  #0
        ldx  LPAGE
        jsr  PRINT_DEC16
        jsr  CRLF
        jsr  CRLF
        pla
        sta  CON_COL
        pla
        sta  CON_SINK
        lda  #2
        sta  LLINES
LST_RTS:
        rts

; LST_PUT: A to the listing (the printer, or the file's record; a full
; record is written).  Keeps A, X and Y.
LST_PUT:
        sta  LA
        stx  LX
        sty  LY
        ldx  LSTDEV
        cpx  #'P'
        bne  @file
        ldx  #P_LIST
        jsr  PEM
        jmp  @r
@file:  ldx  LBI
        sta  LSTBUF,x
        inx
        stx  LBI
        bpl  @r
        jsr  LST_WRITE
@r:     lda  LA
        ldx  LX
        ldy  LY
        rts

; LST_WRITE: the listing's record to the file.  A full disk drops the
; rest (LSTERR, reported by LST_CLOSE).
LST_WRITE:
        lda  #<LSTBUF
        ldy  #>LSTBUF
        ldx  #P_SETDMA
        jsr  PEM
        lda  #<LFCB
        ldy  #>LFCB
        ldx  #P_WRITE
        jsr  PEM
        cmp  #0
        beq  @ok
        sta  LSTERR
@ok:    lda  #0
        sta  LBI
        rts

; LST_CLOSE: (COBC_EXIT) end the listing, if one was begun: a form feed,
; and for the file the last record padded with $1A, then close it.
LST_CLOSE:
        lda  LOPEN
        beq  @x
        lda  #0
        sta  CON_SINK
        sta  LOPEN
        lda  #FF
        jsr  LST_PUT
        lda  LSTDEV
        cmp  #'P'
        beq  @x
        lda  LBI
        beq  @cl
@pad:   lda  #EOFCH
        jsr  LST_PUT
        lda  LBI
        bne  @pad
@cl:    lda  #<LFCB
        ldy  #>LFCB
        ldx  #P_CLOSE
        jsr  PEM
        cmp  #$FF
        beq  @bad
        lda  LSTERR
        beq  @x
@bad:   lda  #<MSG_LSTFULL
        ldy  #>MSG_LSTFULL
        jsr  CON_STR
@x:     rts

; LFCB_CLEAR: LFCB bytes 12-32 to zero.
LFCB_CLEAR:
        ldx  #12
        lda  #0
@z:     sta  LFCB,x
        inx
        cpx  #33
        bne  @z
        rts

; PRINT_HEX16: A/X (high/low) as 4 hex digits.
PRINT_HEX16:
        jsr  PRINT_HEX8
        txa
PRINT_HEX8:
        pha
        lsr  a
        lsr  a
        lsr  a
        lsr  a
        jsr  @dig
        pla
        and  #$0F
@dig:   cmp  #10
        bcc  @d
        adc  #'A'-'0'-10-1
@d:     adc  #'0'
        jmp  SCR_OUT

; PRINT_DEC16: A/X (high/low) in decimal, without leading zeros.
PRINT_DEC16:
        sta  DV+1
        stx  DV
        lda  #0
        sta  DZ                         ; a digit printed yet?
        ldy  #4
@p:     ldx  #'0'
@sub:   lda  DV                         ; DV -= 10^Y while it fits
        sec
        sbc  DEC_LO,y
        pha
        lda  DV+1
        sbc  DEC_HI,y
        bcc  @dig
        sta  DV+1
        pla
        sta  DV
        inx
        bne  @sub
@dig:   pla
        cpx  #'0'
        bne  @out
        lda  DZ
        bne  @out
        cpy  #0
        bne  @nxt
@out:   txa
        jsr  SCR_OUT
        inc  DZ
@nxt:   dey
        bpl  @p
        rts
DEC_LO: .byte <1, <10, <100, <1000, <10000
DEC_HI: .byte >1, >10, >100, >1000, >10000

; ======================================================================
;  Resident and KERNAL symbols that only the editor code of the overlays
;  uses.  tools/reach.py finds none of them reachable from the entry
;  points the compiler uses (ED_NEW_PROGRAM, LN_STORE, COSYN and COSYNP
;  at $20D8), but the overlays are assembled whole, so they must exist.
;  Code goes to UNREACHED; data to a scratch area.
; ======================================================================
UNREACHED:
        lda  #<MSG_UNREACHED
        ldy  #>MSG_UNREACHED
        jsr  CON_STR
        jmp  COBC_EXIT

ASK_FILENAME    = UNREACHED             ; resident: menu, editor, disk commands
ASK_SAVE_FIRST  = UNREACHED
BUILD_DOSNAME   = UNREACHED
BUILD_SEQ_FCB   = UNREACHED
CMD_PRINT_OFF   = UNREACHED
CMD_PRINT_ON    = UNREACHED
CMD_SAVE        = UNREACHED
DISK_ERROR      = UNREACHED
EDIT_COMPILE    = UNREACHED
INPUT_LINE      = UNREACHED
IO_CLOSE        = UNREACHED             ; resident: the C64 I/O layer
IO_DONE         = UNREACHED
IO_GETKEY       = UNREACHED
IO_OPEN         = UNREACHED
IO_READ         = UNREACHED
IO_RESET        = UNREACHED
IO_WRITE        = UNREACHED
CHKOUT          = UNREACHED             ; KERNAL
CHROUT          = UNREACHED
CLRCHN          = UNREACHED
PLOT            = UNREACHED
STOP            = UNREACHED
UDTIM           = UNREACHED

D1341           = UNUSED_DATA           ; resident data
DOSNAME         = UNUSED_DATA
DOSNAME_LEN     = UNUSED_DATA
EDIT_RETVEC     = UNUSED_DATA
FN_PREFIX       = UNUSED_DATA
IMPORT_ACTIVE   = UNUSED_DATA
IOB             = UNUSED_DATA
IOB_DRIVE       = UNUSED_DATA
IO_ERR_A        = UNUSED_DATA
MSG_COMPLETED   = UNUSED_DATA
PFX_CS          = UNUSED_DATA

; ======================================================================
;  Data
; ======================================================================
OVL_COEDIT:     .byte 6, "COEDIT"       ; name, then where its stamp is
                .word COEDIT_STAMP
OVL_COSYN:      .byte 5, "COSYN"
                .word COSYN_STAMP
OVL_COSYNP:     .byte 6, "COSYNP"
                .word COSYNP_STAMP

MSG_COBC:       .byte "COBOL 64 COMPILER FOR DOS/65", 0
MSG_COBCUSE:    .byte "USAGE: COBC PROG [L|P]  (COMPILES PROG.COB INTO PROG.C1 + PROG.C2;", CR
                .byte "  L: LISTING IN PROG.LST, P: LISTING TO THE PRINTER)", CR, 0
MSG_NOFILE:     .byte "NO FILE ", 0
MSG_NOWRITE:    .byte "CANNOT WRITE ", 0
MSG_OVLOLD:     .byte "NOT FROM THIS BUILD OF COBC.COM: ", 0
MSG_NOTCOMP:    .byte "NOT COMPILED", CR, 0
MSG_FREE1:      .byte "  (", 0
MSG_FREE2:      .byte " BYTES FREE)", CR, 0
MSG_UNREACHED:  .byte "COBC: INTERNAL ERROR (EDITOR CODE REACHED)", CR, 0
MSG_LSRC:       .byte "   ", 0
MSG_LPAGE:      .byte "   PAGE ", 0
MSG_MORE:       .byte "**MORE MESSAGES: SEE THE CONSOLE", 0
MSG_LSTFULL:    .byte "LISTING INCOMPLETE: DISK FULL", CR, 0

SAVED_SP:       .res 1                  ; CCM's stack pointer
CON_COL:        .res 1                  ; console column (pemcon.s)
CO_X:           .res 1
CO_Y:           .res 1
FCB:            .res 33                 ; overlays, source, output: one at a time
SRCNAME:        .res 12                 ; drive, name, type of the source
SRCBUF:         .res 128                ; source / output record
SBI:            .res 1                  ;   index in SRCBUF ($80: empty)
SEOF:           .res 1                  ;   1 = end of the source
WBI:            .res 1                  ;   bytes in the output record
WEND:           .res 2                  ; end of the bytes WRITE_PART writes
LBUF:           .res LINEMAX            ; the source line, columns 1-80
LLEN:           .res 1
COL:            .res 1                  ; column while reading (tab stops)
GOT:            .res 1                  ; any byte in this line yet
PREVCR:         .res 1                  ; the last line ended with a CR
NUMBERED:       .res 1                  ; 1 = columns 1-6 are the line numbers
ANYLINE:        .res 1
LCOUNT:         .res 6                  ; line counter when not numbered
LNUM:           .res 6                  ; number of the line being tokenised
QUOTE:          .res 1                  ; inside a "..." literal
NOFOLD:         .res 1                  ; comment line: keep lower case
TOKPHASE:       .res 1                  ; 1 while LN_STORE runs
TOKERRS:        .res 1                  ; lines the tokeniser rejected
LS_SP:          .res 1
MEND:           .res 1                  ; PRINT_OUTBUF: end of the message
DV:             .res 2                  ; PRINT_DEC16
DZ:             .res 1
UNUSED_DATA:    .res 32                 ; the editor-only data symbols
LSTDEV:         .res 1                  ; listing: 0 none, 'L' file, 'P' printer
LOPEN:          .res 1                  ;   1 once begun (LST_CLOSE ends it)
CON_SINK:       .res 1                  ;   pemcon.s: bit 7 to it, bit 6 not
                                        ;   to the console
LFCB:           .res 33                 ;   the file
LSTBUF:         .res 128                ;   its record
LBI:            .res 1                  ;   bytes in it
LSTERR:         .res 1                  ;   a write failed
LPAGE:          .res 1                  ;   page number
LLINES:         .res 1                  ;   lines on this page
LALL:           .res 1                  ;   MSG_LIST: 1 = all
LA:             .res 1                  ;   LST_PUT keeps A, X, Y
LX:             .res 1
LY:             .res 1
HISTNUM:        .res 6                  ; MSG_KEEP: the line its messages are
MSGFULL:        .res 1                  ;   about; MSG_STORE was full
K_DOS65:        .byte 5, "DOS65"        ; COMPUTER_NAME

; ======================================================================
;  The C64 resident pieces the compiler uses, unchanged (generated)
; ======================================================================
        .include "res_cobc.s"

        .assert * <= OVL_ENTRY, error, "resident part overlaps the overlay area"

; ======================================================================
;  The overlays (generated), each in a segment of its own that cobc.cfg
;  writes to its own file.  Their own labels stay in their scope; what
;  they call outside themselves resolves to the symbols above.
; ======================================================================
        .segment "COEDIT"
.scope COEDIT
        .include "coedit.s"

; The DOS/65 dialect of the tokeniser (milestone 5).  The hooks in
; coedit.s (tools/n_coedit.py PORT_REPLACE) jump here; tools/cobtok.py
; --dialect dos65 does the same.
;
; TK_SKIP_COMMA: while skipping spaces before a word, PTR1 is at a byte that
; is not a space.  A comma followed by a space or the CR is skipped like a
; space, except where a picture string comes next.
TK_SKIP_COMMA:
        jsr  IS_SEP_COMMA
        bne  @no
        lda  TK_PIC_NEXT
        cmp  #1
        beq  @no
        jmp  TK_SKIP_SPACE
@no:    jmp  TK_SKIP_NOT_SPACE

; TK_WORD_COMMA: inside a word (not a picture string), PTR1 is at a byte that
; is not ( or ).  A comma followed by a space or the CR ends the word; the
; next scan skips it.
TK_WORD_COMMA:
        jsr  IS_SEP_COMMA
        bne  @no
        jmp  TK_WORD_END
@no:    jmp  TK_WORD_PERIOD

; IS_SEP_COMMA: Z=1 if (PTR1) is a comma followed by a space or the CR.
IS_SEP_COMMA:
        ldy  #0
        lda  (PTR1),y
        cmp  #','
        bne  @x
        iny
        lda  (PTR1),y
        cmp  #' '
        beq  @x
        cmp  #$0D
@x:     rts

; TK_STRING_COMMA: after the closing quote of a literal, PTR1 is at a byte
; that is not a space, a period or the CR: a ", " may also end it.
TK_STRING_COMMA:
        jsr  IS_SEP_COMMA
        bne  @no
        lda  TK_PIC_NEXT
        cmp  #1
        beq  @no
        jmp  TK_STRING_END
@no:    jmp  TK_STRING_BAD

; TK_ESCAPE_SLOT: after the token, ESCAPE gets a 4-byte slot like ERROR.
TK_ESCAPE_SLOT:
        lda  RW_ESCAPE
        cmp  TK_CLASS
        bne  @no
        jmp  TK_EMIT_SLOT4
@no:    jmp  TK_EMIT_DONE

        .include "dt_escape.s"
.endscope
COEDIT_STAMP:  .word OVL_STAMP
        .assert OVL_ENTRY + ((* - OVL_ENTRY + 127) & $FF80) <= MSG_STORE, error, "overlay (whole records) reaches MSG_STORE"
        .segment "COSYN"
.scope COSYN
        .include "cosyn.s"
        .include "dt_escape.s"
.endscope
COSYN_STAMP:   .word OVL_STAMP
        .assert OVL_ENTRY + ((* - OVL_ENTRY + 127) & $FF80) <= MSG_STORE, error, "overlay (whole records) reaches MSG_STORE"
        .segment "COSYNP"
.scope COSYNP
        .include "cosynp.s"
        .include "dt_escape.s"

; SKIP_ESCAPE_SLOT: after an error, SKIP_STATEMENT skips ESCAPE's slot as
; it does ERROR's (hook in SKIP_STATEMENT, n_cosynp.py).
SKIP_ESCAPE_SLOT:
        lda  RW_ESCAPE
        cmp  VERB
        bne  @no
        jmp  SKIP_SLOT
@no:    jmp  SKIP_NEXT_TOKEN

; ----------------------------------------------------------------------
; Screen handling (milestone 5), the checks of the DOS/65 dialect.  The
; hooks in cosynp.s (tools/n_cosynp.py PORT_REPLACE) jump here:
;
;   DISPLAY [(pos)] item|ERASE [(pos)] item|ERASE ...
;   ACCEPT [(pos)] item [WITH] [PROMPT] [UPDATE] [AUTO-SKIP]
;          [[ON] ESCAPE imperative-statement]
;   ACCEPT-1-KEY [(pos)] item
;   pos:   (value, value), value: a numeric literal or numeric item
;          without decimals, optionally followed by + or - and such a
;          literal (the comma is a separator, not stored)
;
; ERASE, WITH, PROMPT, UPDATE and AUTO-SKIP are recognised by their text
; (ordinary names); ESCAPE is a reserved word with a slot, which is filled
; like the one of ON ERROR in FILTER-NUMERIC.  Nothing is generated: CORD
; reads the same tokens when it runs the statement.
; ----------------------------------------------------------------------
ACCEPT_HEAD:                            ; G_ACCEPT, VERB = ACCEPT / ACCEPT-1-KEY
        lda  VERB
        sta  P_STMT
        lda  #0
        sta  P_FORM
        sta  P_DEC
        jsr  P_NEXT_TOKEN
        lda  VERB
        cmp  #'('
        bne  @opnd
        jsr  P_POSITION
        bcs  P_FAIL
        inc  P_FORM
@opnd:  jmp  G_ACCEPT_OPND


P_FAIL: jmp  SKIP_STATEMENT

ACCEPT_TAIL:                            ; the item was good: the options
        jsr  P_NEXT_TOKEN
        lda  P_STMT
        cmp  RW_ACCEPT
        bne  @done                      ; ACCEPT-1-KEY: none
        ldx  #<W_WITH
        ldy  #>W_WITH
        jsr  P_IS_WORD
        bne  @opt
        inc  P_FORM
        jsr  P_NEXT_TOKEN
@opt:   ldx  #<W_PROMPT
        ldy  #>W_PROMPT
        jsr  P_IS_WORD
        beq  @next
        ldx  #<W_UPDATE
        ldy  #>W_UPDATE
        jsr  P_IS_WORD
        beq  @next
        ldx  #<W_AUTO_SKIP
        ldy  #>W_AUTO_SKIP
        jsr  P_IS_WORD
        bne  @esc
@next:  inc  P_FORM
        jsr  P_NEXT_TOKEN
        jmp  @opt
@esc:   lda  VERB
        cmp  RW_ON
        bne  @esc2
        jsr  P_NEXT_TOKEN
        lda  VERB
        cmp  RW_ESCAPE
        beq  @slot
        jsr  PRINT_INVALID
        jmp  SKIP_STATEMENT
@esc2:  cmp  RW_ESCAPE
        bne  @done
@slot:  jsr  CHECK_NOT_NESTED           ; as ON ERROR in FILTER-NUMERIC
        lda  #1
        sta  CMP_FLAG1
        jsr  TAKE_SLOT
        jmp  NEXT_STATEMENT
@done:  lda  P_DEC                      ; decimals without a position or an
        beq  @ok                        ; option: as on the C64, an error
        lda  P_FORM
        bne  @ok
        jsr  PRINT_INVALID
        jmp  SKIP_STATEMENT
@ok:    jmp  NEXT_STATEMENT

DISPLAY_HEAD:                           ; G_DISPLAY
        jsr  P_NEXT_TOKEN
DISPLAY_ITEM:                           ; VERB = the first token of an item
        lda  VERB
        cmp  #'('
        bne  @erase
        jsr  P_POSITION
        bcc  @erase
        jmp  SKIP_STATEMENT
@erase: ldx  #<W_ERASE
        ldy  #>W_ERASE
        jsr  P_IS_WORD
        bne  @opnd
        jsr  P_NEXT_TOKEN
        jmp  DISPLAY_NEXT
@opnd:  jmp  G_DISPLAY_ITEM             ; the original check (an error if no operand)

DISPLAY_NEXT:                           ; VERB = the token after an item
        lda  VERB
        cmp  #'('
        beq  DISPLAY_ITEM
        cmp  #$0A
        beq  DISPLAY_ITEM
        jmp  NEXT_STATEMENT

; P_POSITION: VERB = '('.  Checks "(value, value)"; C=0 and VERB = the token
; after the ')', or C=1 after a message.
P_POSITION:
        jsr  P_NEXT_TOKEN
        jsr  P_POS_VALUE
        bcs  @x
        jsr  P_POS_VALUE
        bcs  @x
        lda  VERB
        cmp  #')'
        bne  P_BAD
        jsr  P_NEXT_TOKEN
        clc
@x:     rts

P_BAD:  jsr  PRINT_INVALID
        sec
        rts

; P_POS_VALUE: a value at VERB, optionally + or - a literal; VERB = the token
; after it.  C=1 after a message.
P_POS_VALUE:
        jsr  P_INT_OPERAND
        bcs  @x
        jsr  P_NEXT_TOKEN
        lda  VERB
        cmp  #'+'
        beq  @off
        cmp  #'-'
        bne  @ok
@off:   jsr  P_NEXT_TOKEN
        jsr  P_INT_OPERAND
        bcs  @x
        lda  OPND_TYPE
        cmp  #$13                       ; a numeric literal
        bne  P_BAD
        jsr  P_NEXT_TOKEN
@ok:    clc
@x:     rts

; P_INT_OPERAND: VERB must be a numeric literal or item without decimals.
; C=1 after a message.
P_INT_OPERAND:
        lda  VERB
        cmp  #$0A                       ; (PARSE_OPERAND would take + / - as a sign)
        bne  P_BAD
        jsr  PARSE_OPERAND
        lda  OPND_ERROR
        bne  @err
        jsr  IS_INTEGER_OPND
        lda  RESULT
        cmp  #1
        bne  P_BAD
        clc
        rts
@err:   sec
        rts

; P_IS_WORD: Z=1 if VERB is a name ($0A ref) whose text is the string at
; X/Y (length, text).
P_IS_WORD:
        stx  PTR2
        sty  PTR2H
        lda  VERB
        cmp  #$0A
        bne  @x
        lda  OPND
        sta  PTR1
        lda  OPNDH
        sta  PTR1H
        ldy  #0
        lda  (PTR1),y                   ; type: the low nibble is the offset
        and  #$0F                       ; of the length byte
        clc
        adc  PTR1
        sta  PTR1
        bcc  @c0
        inc  PTR1H
@c0:    lda  (PTR2),y
        sta  P_LEN
@c:     lda  (PTR1),y                   ; length, then the text
        cmp  (PTR2),y
        bne  @x
        cpy  P_LEN
        beq  @x                         ; all equal: Z=1
        iny
        bne  @c
@x:     rts

; ACCEPT_DECIMALS: G_ACCEPT_OPND's check that the item has no decimals
; (IS_DECIMAL_OPND, RESULT = 1 rejects it).  The field editor of COBR
; converts numbers, so an ACCEPT (not ACCEPT-1-KEY) may take such an item
; if it has a position or an option: ACCEPT_TAIL checks that at the end.
ACCEPT_DECIMALS:
        jsr  IS_DECIMAL_OPND
        lda  RESULT
        beq  @x
        lda  P_STMT
        cmp  RW_ACCEPT
        bne  @x
        sta  P_DEC
        lda  #0
        sta  RESULT
@x:     rts

P_STMT:         .res 1                  ; ACCEPT or ACCEPT-1-KEY
P_FORM:         .res 1                  ; ACCEPT: not 0 with a position or option
P_DEC:          .res 1                  ; ACCEPT: not 0 if the item has decimals
P_LEN:          .res 1
W_ERASE:        .byte 5, "ERASE"
W_WITH:         .byte 4, "WITH"
W_PROMPT:       .byte 6, "PROMPT"
W_UPDATE:       .byte 6, "UPDATE"
W_AUTO_SKIP:    .byte 9, "AUTO-SKIP"
.endscope
COSYNP_STAMP:  .word OVL_STAMP
        .assert OVL_ENTRY + ((* - OVL_ENTRY + 127) & $FF80) <= MSG_STORE, error, "overlay (whole records) reaches MSG_STORE"
        .segment "CODE"

; The overlays' stamp: a sum of resident addresses they use, so it changes
; whenever this file or res_cobc.s moves them.
OVL_STAMP       = (BCD_TO_BIN + INBUF + RESERVED_WORDS + END_REC_TYPE + NAME_TEXT + PRINT_LINE + PRINT_OUTBUF + COMPILE_NEXT + UNREACHED + UNUSED_DATA) & $FFFF

ED_NEW_PROGRAM  = COEDIT::ED_NEW_PROGRAM
LN_STORE        = COEDIT::LN_STORE

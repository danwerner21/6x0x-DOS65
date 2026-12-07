;__screen_ansi.asm______________________________________________________________
;
; Serial / ANSI (VT100) console screen driver for SpeedScript.
; Assembled in place of screen.asm when the ANSI symbol is defined:
;
;       ca65 -D ANSI spsc.asm ...
;
; Provides the same entry points as screen.asm:
;       INIT, INIT2, INIT3, sysmsg, topclr, chrin, chrout, drainkeys,
;       refresh, showcursor, hidecursor
; plus catalog (the memory mapped catalog in io.asm is excluded when ANSI
; is defined) and a_screxit (called by quit).
;
; Console I/O goes through the BIOS console FARCALLs (#0 write, #1 read),
; which route to whichever device DOS/65 has selected as the console.
;
; Because a serial line is slow (the 6502PC UART defaults to 9600 baud),
; the editing area (screen rows 1-22) is mirrored in a shadow buffer.
; refresh lays out the text exactly as screen.asm does, but only sends
; the characters that differ from the shadow, and uses the terminal's
; scrolling region to scroll when the top of the screen moves by whole
; lines.  The shadow buffer always holds what the terminal shows.
;
; The UART has no receive buffer, so every character sent also polls
; for an incoming key and keeps it in a small type-ahead ring.  Cursor,
; Home/End, Insert/Delete and F1/F3/F9 escape sequences are translated
; into the same key codes the memory mapped keyboard produces, so CTBL
; is shared by both versions.
;
; Terminal assumptions: 80x24 VT100/ANSI compatible, software flow
; control (XON/XOFF) turned OFF, because Ctrl+S and Ctrl+Q are editor
; commands.
;______________________________________________________________________________

FC_CONOUT       = 0             ; FARCALL: write console (A=char)
FC_CONIN        = 1             ; FARCALL: read console (non-blocking)

NROWS           = 22            ; editing rows (screen rows 1-22)
RINGMASK        = 31            ; type-ahead ring size - 1 (32 bytes)
ESC_TIMEOUT     = $1000         ; polls to wait for the rest of an ESC sequence

;------------------------------------------------------------------------------
; INIT: set up screen state and the memory map.
;------------------------------------------------------------------------------
INIT:
; 80 col, rows 1-22 for text (same layout as the memory mapped version)
        LDX     #80
        STX     COLUMNS
        LDY     #23
        STY     ROWS
; reset terminal and screen state
        JSR     a_scrinit
; init default cursor tracking
        LDA     #1
        STA     csrrow
        STZ     csrcol

        STZ     INSMODE
        STZ     texstart
        STZ     texend
        STZ     texbuf
        STZ     bufend
        STZ     huntlen
        STZ     replen
        STZ     fnlen           ; no previous filename (storage is not cleared at load)
        STZ     inlen

        LDA     #>END           ;
        INC
        STA     texstart+1
        LDA     #>TEXEND_INIT
        STA     texend+1
        LDA     #>TEXBUF_INIT
        STA     texbuf+1
        LDA     #>BUFEND_INIT
        STA     bufend+1
        STA     fpos+1
        RTS
INIT2:
        JSR     killbuff
INIT3:
        COPY16  texstart,curr
; display program title
        JSR     sysmsg
; display author name
        PRINTMESSAGE MSG2
        INC     msgflg
        RTS

;sysmsg displays "SpeedScript" and the version.
;The command line colour shows the insert mode.
sysmsg:
        LDA     INSMODE
        AND     #1
        STA     a_cmdsel
        JSR     topclr
        PRINTMESSAGE MSG1
        STZ     msgflg
        RTS

;topclr clears the command line (row 0) and leaves the
;terminal cursor at row 0, col 0 for PRINTMESSAGE.
topclr:
        LDA     #<s_home
        LDY     #>s_home
        JSR     a_str
        JSR     a_cmdattr
        LDX     #80
        LDA     #space
@tcl:
        JSR     a_out
        DEX
        BNE     @tcl
        LDA     #<s_home
        LDY     #>s_home
        JSR     a_str
        LDA     #$FF            ; terminal cursor now used by command line
        STA     a_trow
        RTS

;------------------------------------------------------------------------------
; chrin: non-blocking key read. Returns A=key (Z clear) or A=0 (Z set).
; Preserves X and Y.
;------------------------------------------------------------------------------
chrin:
        PHX
        PHY
        JSR     a_key
        PLY
        PLX
        CMP     #0
        RTS

;------------------------------------------------------------------------------
; chrout: print a character on the command line. Preserves X and Y.
;------------------------------------------------------------------------------
chrout:
        PHA
        LDA     a_attr
        CMP     #1
        BEQ     @attrok
        JSR     a_cmdattr
@attrok:
        PLA
        JSR     a_out
        PHA
        LDA     #$FF            ; cursor is on the command line now
        STA     a_trow
        PLA
        RTS

; drain all pending keystrokes (type-ahead ring and UART)
drainkeys:
        JSR     a_rawin
        BNE     drainkeys
        RTS

;------------------------------------------------------------------------------
; refresh: lay out a screenful of text from toplin (same word wrap as
; screen.asm), set LENTABLE, BOTSCR, csrrow and csrcol, then bring the
; terminal up to date by scrolling and/or sending changed characters.
; Trashes A, Y, tex, temp, indir. Preserves X.
;------------------------------------------------------------------------------
refresh:
        PHX
; force screen dimensions (protect against corruption)
        LDA     #23
        STA     ROWS
        LDA     #80
        STA     COLUMNS

; ---- pass 1: find where each screen row starts and how long it is ----
        COPY16  toplin,tex
        LDX     #0
@lay:
        LDA     tex
        STA     a_nslo,X
        LDA     tex+1
        STA     a_nshi,X
        LDY     #0
@scan:
        LDA     (tex),Y
        INY
        AND     #$7F            ; strip high bit for comparison
        CMP     #retchar        ; end of paragraph?
        BEQ     @brk
        CPY     COLUMNS
        BNE     @scan
; hit screen width without a paragraph break - word wrap
        DEY
@sp:
        LDA     (tex),Y
        AND     #$7F
        CMP     #space
        BEQ     @spf            ; found a space - wrap here
        DEY
        BNE     @sp
; no space found in entire line - force break at column width
        LDY     COLUMNS
        DEY
@spf:
        INY                     ; wrap point (char after the space)
@brk:
        TYA
        STA     a_nlen,X        ; chars in this row
        CLC
        ADC     tex
        STA     tex
        LDA     tex+1
        ADC     #0
        STA     tex+1
        INX
        CPX     #NROWS
        BNE     @lay
; record bottom-of-screen text address and first line length
        COPY16  tex,BOTSCR
        LDA     a_nlen
        STA     LENTABLE

; ---- scroll the terminal if the top moved by whole screen rows ----
        LDA     a_ovalid
        BEQ     @noscr
        LDA     a_nslo
        CMP     a_oslo
        BNE     @try
        LDA     a_nshi
        CMP     a_oshi
        BEQ     @noscr          ; same top line - no scroll
@try:
; forward: new top row was old row n -> scroll up n
        LDX     #1
@fw:
        LDA     a_oslo,X
        CMP     a_nslo
        BNE     @fwn
        LDA     a_oshi,X
        CMP     a_nshi
        BNE     @fwn
        JSR     a_scrup
        BRA     @noscr
@fwn:
        INX
        CPX     #NROWS
        BNE     @fw
; backward: old top row is new row n -> scroll down n
        LDX     #1
@bw:
        LDA     a_nslo,X
        CMP     a_oslo
        BNE     @bwn
        LDA     a_nshi,X
        CMP     a_oshi
        BNE     @bwn
        JSR     a_scrdn
        BRA     @noscr
@bwn:
        INX
        CPX     #NROWS
        BNE     @bw
@noscr:
; remember this layout for next time
        LDX     #NROWS-1
@sv:
        LDA     a_nslo,X
        STA     a_oslo,X
        LDA     a_nshi,X
        STA     a_oshi,X
        DEX
        BPL     @sv
        LDA     #1
        STA     a_ovalid

; ---- pass 2: send changed characters, find the cursor ----
        COPY16  toplin,tex
        LDA     #1
        STA     scrrow          ; screen row 1 (row 0 = command line)
        STA     csrrow          ; default cursor position (curr off-screen)
        STZ     csrcol
        LDX     #0
@prow:
        LDA     a_rowlo,X       ; indir -> shadow row
        STA     indir
        LDA     a_rowhi,X
        STA     indir+1
        LDA     a_nlen,X
        STA     temp            ; temp = number of chars in this row
        LDY     #0
@pc:
; check if this text position is the cursor (tex + Y == curr?)
        TYA
        CLC
        ADC     tex
        PHA
        LDA     tex+1
        ADC     #0
        CMP     curr+1
        BNE     @nc
        PLA
        CMP     curr
        BNE     @dc
        STY     csrcol
        LDA     scrrow
        STA     csrrow
        BRA     @dc
@nc:
        PLA
@dc:
        LDA     (tex),Y
        AND     #$7F            ; strip high bit
        CMP     #space
        BCS     @pr
        LDA     #space          ; control chars show as space
@pr:
        CMP     #$7F
        BNE     @pr2
        LDA     #space          ; so does DEL
@pr2:
        CMP     (indir),Y       ; already on the terminal?
        BEQ     @same
        JSR     a_put
@same:
        INY
        CPY     temp
        BNE     @pc
; pad remainder of row with spaces
@pad:
        CPY     COLUMNS
        BEQ     @rdone
        LDA     #space
        CMP     (indir),Y
        BEQ     @ps
        JSR     a_put
@ps:
        INY
        BRA     @pad
@rdone:
; advance tex past the characters consumed
        CLC
        LDA     temp
        ADC     tex
        STA     tex
        LDA     tex+1
        ADC     #0
        STA     tex+1
        INC     scrrow
        INX
        CPX     #NROWS
        BEQ     @done
        JMP     @prow
@done:
        PLX
        RTS

; Put the terminal cursor at the position found by refresh.
showcursor:
        LDA     csrrow
        LDY     csrcol
        JMP     a_goto

; The terminal draws its own cursor - nothing to hide.
hidecursor:
        RTS

;------------------------------------------------------------------------------
; catalog: show the disk directory in 5 columns in the editing area.
; Same layout as the memory mapped version; goes through the shadow
; buffer so refresh restores the text afterwards.
;------------------------------------------------------------------------------
catalog:
; set up wildcard FCB (match all files on default drive)
        LDX     #32
        LDA     #0
@clrfcb:
        STA     fcb,X
        DEX
        BPL     @clrfcb
        LDX     #1
        LDA     #'?'
@wcfcb:
        STA     fcb,X
        INX
        CPX     #12
        BNE     @wcfcb

; initialize DOS/65
        LDX     #13
        JSR     PEM

; set DMA buffer to codebuffer
        LDA     #<codebuffer
        LDY     #>codebuffer
        LDX     #26             ; PEM: set DMA address
        JSR     PEM

; clear editing area and show header
        JSR     a_clrbody
        JSR     topclr
        PRINTMESSAGE a_cathdr
        JSR     a_catreset

; find first file
        LDA     #<fcb
        LDY     #>fcb
        LDX     #17             ; PEM: find first match
        JSR     PEM
        CMP     #$FF
        BNE     @catshow
        JMP     @nofiles

@catshow:
; A = dirmod (0-3), compute offset = dirmod * 32
        ASL
        ASL
        ASL
        ASL
        ASL
        TAX                     ; X = base offset in codebuffer
        INX                     ; +1 to skip user number byte
; Y = starting column in current row
        LDY     csrcol
; write 8 filename chars
        LDA     #8
        STA     temp
@cfname:
        LDA     codebuffer,X
        AND     #$7F            ; strip read-only flag
        JSR     a_cput
        INX
        INY
        DEC     temp
        BNE     @cfname
; write dot separator
        LDA     #'.'
        JSR     a_cput
        INY
; write 3 extension chars
        LDA     #3
        STA     temp
@cfext:
        LDA     codebuffer,X
        AND     #$7F
        JSR     a_cput
        INX
        INY
        DEC     temp
        BNE     @cfext
; pad remainder to 16-char column with spaces
@cfpad:
        CPY     #80
        BCS     @cfpaddn
        TYA
        SEC
        SBC     csrcol
        CMP     #16
        BCS     @cfpaddn
        LDA     #space
        JSR     a_cput
        INY
        BRA     @cfpad
@cfpaddn:
; advance to next column
        CLC
        LDA     csrcol
        ADC     #16
        STA     csrcol
        CMP     #80
        BCC     @catnext        ; still on same row
; wrap to next row
        STZ     csrcol
        INC     scrrow
        CLC
        LDA     indir
        ADC     #80
        STA     indir
        LDA     indir+1
        ADC     #0
        STA     indir+1
; check if page full (row 23 = past editing area)
        LDA     scrrow
        CMP     #23
        BCC     @catnext
; page full - prompt and reset
        JSR     topclr
        PRINTMESSAGE a_catmore
        JSR     getakey
        JSR     a_clrbody
        JSR     a_catreset

@catnext:
; find next file
        LDA     #<fcb
        LDY     #>fcb
        LDX     #18             ; PEM: find next match
        JSR     PEM
        BMI     @catdone
        JMP     @catshow

@nofiles:
        JSR     topclr
        PRINTMESSAGE a_catnf
        JSR     getakey
        JMP     @catreturn

@catdone:
        JSR     topclr
        PRINTMESSAGE a_catdone
        JSR     getakey

@catreturn:
; restore banner (main loop will refresh editing area)
        JSR     sysmsg
        RTS

; catalog position: screen row 1, column 0
a_catreset:
        LDA     #1
        STA     scrrow
        STZ     csrcol
        LDA     a_rowlo
        STA     indir
        LDA     a_rowhi
        STA     indir+1
        RTS

; put A at (scrrow, Y) if it differs from the shadow. Preserves X, Y.
a_cput:
        CMP     (indir),Y
        BEQ     @same
        JSR     a_put
@same:
        RTS

a_cathdr:
        .ASCIIZ "Directory"
a_catmore:
        .ASCIIZ "-- more -- (press any key)"
a_catnf:
        .ASCIIZ "No files found"
a_catdone:
        .ASCIIZ "Press any key to return"

;------------------------------------------------------------------------------
; Terminal setup / teardown
;------------------------------------------------------------------------------

; reset terminal: attributes off, autowrap off, clear screen
a_scrinit:
        STZ     a_rhead
        STZ     a_rtail
        STZ     a_lastcr
        STZ     a_ovalid
        STZ     a_cmdsel
        LDA     #$FF
        STA     a_attr          ; unknown - forces ESC[0m
        STA     a_trow          ; cursor position unknown
        JSR     a_normal
        LDA     #<s_init
        LDY     #>s_init
        JSR     a_str
        JMP     a_blankall

; restore terminal on exit: attributes off, autowrap on, clear screen
a_screxit:
        LDA     #<s_exit
        LDY     #>s_exit
        JMP     a_str

; clear editing area (rows 1-23) on the terminal and in the shadow
a_clrbody:
        JSR     a_normal
        LDA     #<s_clrbody
        LDY     #>s_clrbody
        JSR     a_str
        LDA     #$FF
        STA     a_trow
; fall through
a_blankall:
        LDX     #NROWS-1
@ba:
        JSR     a_blankrow
        DEX
        BPL     @ba
        RTS

; fill shadow row X with spaces. Preserves X.
a_blankrow:
        LDA     a_rowlo,X
        STA     indir
        LDA     a_rowhi,X
        STA     indir+1
        LDY     #79
        LDA     #space
@br:
        STA     (indir),Y
        DEY
        BPL     @br
        RTS

; copy shadow row Y to shadow row X. Preserves X.
a_cprow:
        LDA     a_rowlo,Y
        STA     tex
        LDA     a_rowhi,Y
        STA     tex+1
        LDA     a_rowlo,X
        STA     indir
        LDA     a_rowhi,X
        STA     indir+1
        LDY     #79
@cr:
        LDA     (tex),Y
        STA     (indir),Y
        DEY
        BPL     @cr
        RTS

;------------------------------------------------------------------------------
; a_scrup: scroll editing area up X rows (text moved toward the end).
; a_scrdn: scroll editing area down X rows (text moved toward the start).
; Uses a VT100 scrolling region of screen rows 1-22 (terminal rows 2-23).
; Trashes A, X, Y, tex, indir.
;------------------------------------------------------------------------------
a_scrup:
        STX     a_n
        JSR     a_normal        ; new lines get the normal background
        LDA     #<s_region
        LDY     #>s_region
        JSR     a_str
        LDA     #<s_regbot
        LDY     #>s_regbot
        JSR     a_str
        LDX     a_n
@lf:
        LDA     #10             ; LF at bottom margin scrolls the region
        JSR     a_out
        DEX
        BNE     @lf
        LDA     #<s_noreg
        LDY     #>s_noreg
        JSR     a_str
        LDA     #$FF
        STA     a_trow
; shadow: row d <- row d+n
        LDX     #0
@mv:
        TXA
        CLC
        ADC     a_n
        CMP     #NROWS
        BCS     @fl
        TAY
        JSR     a_cprow
        INX
        BRA     @mv
; blank the bottom n rows
@fl:
        JSR     a_blankrow
        INX
        CPX     #NROWS
        BNE     @fl
        RTS

a_scrdn:
        STX     a_n
        JSR     a_normal
        LDA     #<s_region
        LDY     #>s_region
        JSR     a_str
        LDA     #<s_regtop
        LDY     #>s_regtop
        JSR     a_str
        LDX     a_n
@ri:
        LDA     #27             ; ESC M (reverse index) at top margin
        JSR     a_out
        LDA     #'M'
        JSR     a_out
        DEX
        BNE     @ri
        LDA     #<s_noreg
        LDY     #>s_noreg
        JSR     a_str
        LDA     #$FF
        STA     a_trow
; shadow: row d <- row d-n, from the bottom up
        LDX     #NROWS-1
@mv:
        TXA
        SEC
        SBC     a_n
        BCC     @fl
        TAY
        JSR     a_cprow
        DEX
        BRA     @mv
; blank the top n rows (X = n-1 here)
@fl:
        JSR     a_blankrow
        DEX
        BPL     @fl
        RTS

;------------------------------------------------------------------------------
; a_put: write A at screen row scrrow, column Y; indir -> shadow row.
; Stores A in the shadow, moves the terminal cursor if needed and sends
; the character. Preserves X and Y.
;------------------------------------------------------------------------------
a_put:
        STA     (indir),Y
        STA     a_ch
        PHX
        LDA     a_attr
        BEQ     @attrok
        JSR     a_normal
@attrok:
        LDA     scrrow
        CMP     a_trow
        BNE     @move
        TYA
        SEC
        SBC     a_tcol
        BEQ     @here           ; cursor already there
        BCC     @move           ; cursor is to the right
        CMP     #5
        BCS     @move           ; gap too big - cheaper to position
; small gap: resend the (unchanged) characters in between
        STY     a_ysv
        LDY     a_tcol
@gap:
        LDA     (indir),Y
        JSR     a_out
        INY
        CPY     a_ysv
        BNE     @gap
        BRA     @here
@move:
        LDA     scrrow
        JSR     a_goto
@here:
        LDA     a_ch
        JSR     a_out
        INY
        STY     a_tcol
        DEY
        PLX
        RTS

;------------------------------------------------------------------------------
; a_goto: move terminal cursor to screen row A, column Y (both 0-based).
; Preserves X and Y.
;------------------------------------------------------------------------------
a_goto:
        CMP     a_trow
        BNE     @go
        CPY     a_tcol
        BNE     @go
        RTS                     ; already there
@go:
        STA     a_grow
        PHX
        PHY
        CPY     #0
        BNE     @full
; column 0: CR, or CR LF for the next row, is shorter than ESC[r;cH
        LDA     a_trow
        CMP     #$FF
        BEQ     @full
        CMP     a_grow
        BEQ     @cr
        INC
        CMP     a_grow
        BNE     @full
        LDA     #13
        JSR     a_out
        LDA     #10
        JSR     a_out
        BRA     @done
@cr:
        LDA     #13
        JSR     a_out
        BRA     @done
@full:
        LDA     #27
        JSR     a_out
        LDA     #'['
        JSR     a_out
        LDA     a_grow
        INC
        JSR     a_dec
        LDA     #';'
        JSR     a_out
        PLY
        PHY
        TYA
        INC
        JSR     a_dec
        LDA     #'H'
        JSR     a_out
@done:
        LDA     a_grow
        STA     a_trow
        PLY
        STY     a_tcol
        PLX
        RTS

; send A (1-99) as decimal. Trashes A, X.
a_dec:
        LDX     #0
@tens:
        CMP     #10
        BCC     @ones
        SBC     #10             ; carry is set
        INX
        BRA     @tens
@ones:
        PHA
        TXA
        BEQ     @nt
        ORA     #'0'
        JSR     a_out
@nt:
        PLA
        ORA     #'0'
        JMP     a_out

;------------------------------------------------------------------------------
; Attributes
;------------------------------------------------------------------------------

; switch to normal attributes if not already. Trashes A.
a_normal:
        LDA     a_attr
        BEQ     @done
        PHY
        LDA     #<s_norm
        LDY     #>s_norm
        JSR     a_str
        STZ     a_attr
        PLY
@done:
        RTS

; switch to command line attributes (by a_cmdsel). Trashes A.
a_cmdattr:
        PHX
        PHY
        LDA     a_cmdsel
        BNE     @ins
        LDA     #<s_cmd0
        LDY     #>s_cmd0
        BRA     @set
@ins:
        LDA     #<s_cmd1
        LDY     #>s_cmd1
@set:
        JSR     a_str
        LDA     #1
        STA     a_attr
        PLY
        PLX
        RTS

;------------------------------------------------------------------------------
; Low level console I/O
;------------------------------------------------------------------------------

; send zero terminated string at A(lo)/Y(hi). Preserves X.
a_str:
        STA     @ld+1
        STY     @ld+2
        PHX
        LDX     #0
@ld:
        LDA     $FFFF,X         ; address patched above
        BEQ     @end
        JSR     a_out
        INX
        BNE     @ld
@end:
        PLX
        RTS

; send A to the console. Preserves A, X, Y.
; Also polls the UART so keys typed during long updates are not lost.
a_out:
        PHX
        PHY
        PHA
        JSR     a_hwin
        BEQ     @tx
        LDX     a_rtail
        STA     a_ring,X
        INX
        TXA
        AND     #RINGMASK
        CMP     a_rhead
        BEQ     @tx             ; ring full - drop the key
        STA     a_rtail
@tx:
        LDA     #FC_CONOUT
        STA     farfunct
        PLA
        PHA
        JSR     DO_FARCALL
        PLA
        PLY
        PLX
        RTS

; next raw byte from the type-ahead ring or the console.
; Returns A=byte (Z clear) or A=0 (Z set). Trashes X, Y.
a_rawin:
        LDX     a_rhead
        CPX     a_rtail
        BEQ     a_hwin
        LDA     a_ring,X
        PHA
        INX
        TXA
        AND     #RINGMASK
        STA     a_rhead
        PLA                     ; ring never holds 0, so Z is clear
        RTS

; read the console directly. Returns A=byte (Z clear) or A=0 (Z set).
a_hwin:
        LDA     #FC_CONIN
        STA     farfunct
        JSR     DO_FARCALL
        CMP     #$FF            ; video keyboard reports "no key" as $FF
        BNE     @ok
        LDA     #0
@ok:
        CMP     #0
        RTS

; wait a short time for the next byte of an escape sequence.
; Returns A=byte (Z clear) or A=0 on timeout (Z set). Trashes X, Y.
a_wait:
        LDA     #<ESC_TIMEOUT
        STA     a_cnt
        LDA     #>ESC_TIMEOUT
        STA     a_cnt+1
@lp:
        JSR     a_rawin
        BNE     @got
        LDA     a_cnt
        BNE     @lo
        DEC     a_cnt+1
@lo:
        DEC     a_cnt
        LDA     a_cnt
        ORA     a_cnt+1
        BNE     @lp
        LDA     #0
@got:
        RTS

;------------------------------------------------------------------------------
; a_key: read and translate one key. Returns A=key code or 0.
; Escape sequences become the memory mapped keyboard codes used by CTBL:
;   Up $F6, Down $F7, Left $F8, Right $F9, Ins $F0, Del $F1,
;   F1 $E0, F3 $E2, F9 $E8, Home -> Ctrl+S, End -> Ctrl+Z.
; Bytes >= $80 are dropped so they cannot be taken as commands, and a LF
; straight after a CR (terminals set to send CR/LF) is ignored.
; Trashes X, Y.
;------------------------------------------------------------------------------
a_key:
        JSR     a_rawin
        BEQ     @ret            ; no key
        CMP     #27
        BEQ     a_esc
        CMP     #$80
        BCS     a_kzero
        CMP     #10
        BNE     @notlf
        LDX     a_lastcr
        STZ     a_lastcr
        CPX     #0
        BNE     a_kzero         ; LF of a CR/LF pair
        RTS
@notlf:
        LDX     #0
        CMP     #13
        BNE     @setcr
        INX
@setcr:
        STX     a_lastcr
@ret:
        RTS

a_kzero:
        LDA     #0
        RTS

a_esc:
        STZ     a_lastcr
        JSR     a_wait
        BEQ     a_kzero         ; lone ESC - ignored
        CMP     #'['
        BEQ     @csi
        CMP     #'O'
        BNE     a_kzero         ; ESC + key (Alt) - ignored
; SS3: ESC O <final>
        JSR     a_wait
        BEQ     a_kzero
        JMP     a_eslet
; CSI: ESC [ <params> <final>
@csi:
        STZ     a_escp
        STZ     a_escsemi
        LDA     #12             ; give up after this many bytes
        STA     a_esccnt
@cl:
        DEC     a_esccnt
        BEQ     a_kzero
        JSR     a_wait
        BEQ     a_kzero
        CMP     #';'
        BNE     @notsemi
        INC     a_escsemi       ; later parameters (modifiers) ignored
        BRA     @cl
@notsemi:
        CMP     #'0'
        BCC     @notdig
        CMP     #'9'+1
        BCS     @notdig
        LDX     a_escsemi
        BNE     @cl
; a_escp = a_escp * 10 + digit
        AND     #$0F
        STA     a_tmp
        LDA     a_escp
        ASL
        STA     a_t2
        ASL
        ASL
        CLC
        ADC     a_t2
        CLC
        ADC     a_tmp
        STA     a_escp
        BRA     @cl
@notdig:
        CMP     #$40
        BCC     @cl             ; '?', '<' etc - keep reading
        CMP     #'~'
        BEQ     a_estil
        CMP     #'['
        BNE     a_eslet
; Linux console: ESC [ [ A = F1, ESC [ [ C = F3
        JSR     a_wait
        CMP     #'A'
        BEQ     @lf1
        CMP     #'C'
        BNE     a_esz
        LDA     #$E2
        RTS
@lf1:
        LDA     #$E0
        RTS

; ESC [ n ~
a_estil:
        LDA     a_escp
        LDX     #a_tkey-a_tnum
@tl:
        CMP     a_tnum-1,X
        BEQ     @found
        DEX
        BNE     @tl
        BRA     a_esz
@found:
        LDA     a_tkey-1,X
        RTS

; letter final (CSI or SS3)
a_eslet:
        LDX     #a_lkey-a_lfin
@ll:
        CMP     a_lfin-1,X
        BEQ     @found
        DEX
        BNE     @ll
        BRA     a_esz
@found:
        LDA     a_lkey-1,X
        RTS

a_esz:
        LDA     #0
        RTS

; F2 (ESC O Q / ESC [ 12 ~) = Ctrl+V save, for terminals that use Ctrl+V as paste
a_lfin:
        .BYTE   'A','B','C','D','H','F','P','R','Q'
a_lkey:
        .BYTE   $F6,$F7,$F9,$F8,19,26,$E0,$E2,22
a_tnum:
        .BYTE   1,7,4,8,2,3,11,13,20,12
a_tkey:
        .BYTE   19,19,26,26,$F0,$F1,$E0,$E2,$E8,22

;------------------------------------------------------------------------------
; Shadow row addresses (row 0 = screen row 1)
;------------------------------------------------------------------------------
a_rowlo:
        .REPEAT NROWS, I
        .BYTE   <(a_shadow + I*80)
        .ENDREP
a_rowhi:
        .REPEAT NROWS, I
        .BYTE   >(a_shadow + I*80)
        .ENDREP

;------------------------------------------------------------------------------
; Escape sequences
;------------------------------------------------------------------------------
s_init:
        .BYTE   27,"[?7l",27,"[H",27,"[2J",0    ; autowrap off, home, clear
s_exit:
        .BYTE   27,"[0m",27,"[?7h",27,"[2J",27,"[H",0
s_norm:
        .BYTE   27,"[0m",0
s_cmd0:
        .BYTE   27,"[0;7;34;47m",0              ; command line: white on blue
s_cmd1:
        .BYTE   27,"[0;1;7;36;40m",0            ; insert mode: black on cyan
s_home:
        .BYTE   27,"[H",0
s_region:
        .BYTE   27,"[2;23r",0                   ; scroll region = rows 1-22
s_regbot:
        .BYTE   27,"[23;1H",0
s_regtop:
        .BYTE   27,"[2;1H",0
s_noreg:
        .BYTE   27,"[r",0
s_clrbody:
        .BYTE   27,"[2;1H",27,"[J",0

; ----------------------------------------------------------------------
; COEDIT.prg
; load address $20D8, length $3B38
; ----------------------------------------------------------------------

        .setcpu "6502"

RESULT              = $28
TMP29               = $29
TMP2A               = $2A
W62                 = $62
W63                 = $63
PTR1                = $FB
PTR1H               = $FC
PTR2                = $FD
PTR2H               = $FE
BCD_TO_BIN          = $080A
IOB                 = $0B35
IOB_DRIVE           = $0B40
IO_ERR_A            = $0B44
IO_OPEN             = $0BBB
IO_READ             = $0C12
IO_WRITE            = $0C6D
IO_CLOSE            = $0D0F
IO_DONE             = $0D40
IO_GETKEY           = $0D7A
ASK_FILENAME        = $0E1D
EDIT_DIRTY          = $0E9C
CUR_OVERLAY         = $0EAF
FCB_KBD             = $0EB5
FCB_SCREEN          = $0EC1
FCB_SCREEN_LEN      = $0EC5
D0EC6               = $0EC6
INBUF               = $0ED9
OUTBUF              = $0F2A
NUMBUF              = $0F7B
K_SPACE             = $0F92
K_SLASH             = $0F93
K_STAR              = $0F94
K_PLUS              = $0F96
K_MINUS             = $0F97
K_LPAREN            = $0F9A
K_RPAREN            = $0F9B
K_PERIOD            = $0F9C
K_P                 = $0F9D
K_QUOTE             = $0F9E
K_ZERO              = $0FA2
K_NINE              = $0FA4
K_CR                = $0FA5
K_FF                = $0FA6
K_A                 = $0FA8
K_Z                 = $0FA9
K_SEVEN             = $0FAA
K_ZERO2             = $0FAC
K_01                = $0FAE
MSG_INVALID         = $1069
MSG_COMPLETED       = $108B
MSG_START_EDIT      = $10C1
MSG_MEM_EXCEEDED    = $10D4
IMPORT_ACTIVE       = $11D7
FN_PREFIX           = $11DB
DOSNAME_LEN         = $11F2
DOSNAME             = $11F3
PFX_CS              = $120A
EDIT_RETVEC         = $1340
D1341               = $1341
ASK_SAVE_FIRST      = $1342
CMD_SAVE            = $1380
BUILD_DOSNAME       = $14C0
BUILD_SEQ_FCB       = $1593
WORK_1698           = $1698
LINE_HDR            = $169D
LINE_NUM            = $169E
LINE_LINK           = $16A1
LINE_BODY           = $16A3
LINE_BODY_LEN       = $1707
USER_ABORT          = $170E
K_WORD_0            = $170F
K_WORD_1            = $1711
K_WORD_9999         = $1713
SCAN_PTR            = $1718
LIB_FLAG_171A       = $171A
FATAL_SCREEN        = $171C
IO_RESET            = $171E
DISK_ERROR          = $1933
SEQ_FCB             = $19E3
RJUST_DIGITS        = $1A14
PACK_BCD3           = $1A5D
UNPACK_BCD3         = $1AAC
PRINT_LINE          = $1B0B
PRINT_OUTBUF        = $1B17
INPUT_LINE          = $1B49
RESERVED_WORDS      = $1B8D
RW_ELSE             = $1C92
RW_END              = $1C98
RW_ERROR            = $1CB1
RW_FILE_70          = $1CC2
RW_FILE_FD          = $1CC8
RW_GO               = $1CFA
RW_IF               = $1D4D
RW_INVALID          = $1D8A
RW_IS               = $1D93
RW_IS_TEXT          = $1D94
RW_PIC              = $1E34
RW_TABLE_END        = $1F59
END_REC_TYPE        = $1F5A
TK_ENTRY            = $1F5D
TK_AREA_A           = $1FAD
CHECK_6_DIGITS      = $1FAE
TK_COLUMN           = $1FE5
NAME_LEN            = $1FE6
NAME_TEXT           = $1FE7
TK_CLASS            = $2037
TK_WORD_COL         = $2039
TK_EOL              = $203A
TK_INT_DIGITS       = $203B
TK_FRAC_DIGITS      = $203C
TK_LIT_FLAG         = $203D
TK_LIT_LEN          = $203E
TK_PIC_NEXT         = $203F
CMD_PRINT_ON        = $2042
CMD_PRINT_OFF       = $205D
EDIT_COMPILE        = $207D
PH_STATUS           = $6503
PH_TAB_START        = $6506
PH_SRC_END          = $650C
PH_STATE            = $650E
PH_ERRORS           = $650F
PH_FIRST_REC        = $6514
CHKOUT              = $FFC9
CLRCHN              = $FFCC
CHROUT              = $FFD2
STOP                = $FFE1
UDTIM               = $FFEA
PLOT                = $FFF0

; build setting: override with ca65 -D TABLE_TOP=...
.ifndef TABLE_TOP
TABLE_TOP           = $CFFF
.endif

        .segment "LOADADDR"
        .word $20D8
        .segment "CODE"
        .org $20D8


; ======================================================================
;  COEDIT - line-numbered source editor (overlay, loaded at $20D8)
;  Entered from the resident module at:
;    ED_ENTRY ($226C)   edit (returns via JMP (EDIT_RETVEC))
;    ED_RESUME ($228A)  continue after a compile started from the editor
;    ED_CRUNCH ($20DF)  menu 7 CRUNCH: write the source as text to CS<name>
;    ED_IMPORT ($2171)  undocumented CRIP: read source from SEQ file CS<name>
;    ED_SWAP_PROMPT ($3CA1)  "REMOVE VS64COBOL DISK AND INSERT YOUR DISK"
;  The first seven bytes are a signature string, not code.
;
;  PORT NOTE: the editor UI is not needed for a text-file compiler, but
;  this overlay also holds the TOKENISER (TK_*, SYM_*) that turns a text
;  line into the tokenised line record COSYN/COSYNP/CORD work on, and the
;  DE-TOKENISER (DT_*).  See docs/PROGRAM_FORMAT.md and docs/PORTING.md.
; ======================================================================
ED_SIGNATURE:
        .byte "EORINC"                  ; 20D8
D20DE:
        .byte $49                       ; 20DE

; ED_CRUNCH: de-tokenise every line (DT_LINE) and write columns 7-80 of
; it (74 bytes, OUTBUF+6) as one record of the SEQ file CS<name>.
ED_CRUNCH:
        ldy  #$00                       ; 20DF  A0 00

L20E1:
        lda  PFX_CS,y                   ; 20E1  B9 0A 12
        sta  FN_PREFIX,y                ; 20E4  99 DB 11
        iny                             ; 20E7  C8
        cpy  #$02                       ; 20E8  C0 02
        bne  L20E1                      ; 20EA  D0 F5
        jsr  BUILD_DOSNAME              ; 20EC  20 C0 14
        jsr  L397D                      ; 20EF  20 7D 39
        lda  #$00                       ; 20F2  A9 00
        cmp  RESULT                     ; 20F4  C5 28
        beq  L2101                      ; 20F6  F0 09
        bcs  L20FD                      ; 20F8  B0 03
        bcc  L20FD                      ; 20FA  90 01
        nop                             ; 20FC  EA

L20FD:
        nop                             ; 20FD  EA
        jmp  L21C7                      ; 20FE  4C C7 21

L2101:
        lda  PH_FIRST_REC+4             ; 2101  AD 18 65
        sta  LINE_LINK                  ; 2104  8D A1 16
        lda  PH_FIRST_REC+5             ; 2107  AD 19 65
        sta  LINE_LINK+1                ; 210A  8D A2 16
        lda  #$57                       ; 210D  A9 57
        sta  RESULT                     ; 210F  85 28
        lda  #<D3926                    ; 2111  A9 26
        sta  PTR1                       ; 2113  85 FB
        lda  #>D3926                    ; 2115  A9 39
        sta  PTR1H                      ; 2117  85 FC
        jsr  BUILD_SEQ_FCB              ; 2119  20 93 15
        ldx  #<SEQ_FCB                  ; 211C  A2 E3
        ldy  #>SEQ_FCB                  ; 211E  A0 19
        jsr  IO_OPEN                    ; 2120  20 BB 0B
        bcs  L2146                      ; 2123  B0 21

L2125:
        lda  LINE_LINK                  ; 2125  AD A1 16
        sta  PTR1                       ; 2128  85 FB
        lda  LINE_LINK+1                ; 212A  AD A2 16
        sta  PTR1H                      ; 212D  85 FC
        ldy  #$00                       ; 212F  A0 00

L2131:
        lda  (PTR1),y                   ; 2131  B1 FB
        sta  LINE_HDR,y                 ; 2133  99 9D 16
        iny                             ; 2136  C8
        cpy  #$6A                       ; 2137  C0 6A
        bne  L2131                      ; 2139  D0 F6
        lda  #$03                       ; 213B  A9 03
        cmp  LINE_HDR                   ; 213D  CD 9D 16
        beq  L2149                      ; 2140  F0 07
        bcs  L2155                      ; 2142  B0 11
        bcc  L2155                      ; 2144  90 0F

L2146:
        jmp  L21C7                      ; 2146  4C C7 21

L2149:
        ldx  #<D3926                    ; 2149  A2 26
        ldy  #>D3926                    ; 214B  A0 39
        jsr  IO_CLOSE                   ; 214D  20 0F 0D
        bcs  L2146                      ; 2150  B0 F4
        jmp  ED_IMPORT                  ; 2152  4C 71 21

L2155:
        jsr  DT_LINE                    ; 2155  20 D3 53
        ldy  #$00                       ; 2158  A0 00

L215A:
        lda  OUTBUF+6,y                 ; 215A  B9 30 0F
        sta  M3932,y                    ; 215D  99 32 39
        iny                             ; 2160  C8
        cpy  #$4A                       ; 2161  C0 4A
        bne  L215A                      ; 2163  D0 F5
        ldx  #<D3926                    ; 2165  A2 26
        ldy  #>D3926                    ; 2167  A0 39
        jsr  IO_WRITE                   ; 2169  20 6D 0C
        bcs  L21C3                      ; 216C  B0 55
        jmp  L2125                      ; 216E  4C 25 21

; ED_IMPORT: open CS<name> for reading, set IMPORT_ACTIVE and enter the
; editor, which then takes its input lines from the file instead of the
; keyboard and tokenises them like typed lines.
ED_IMPORT:
        ldy  #$00                       ; 2171  A0 00

L2173:
        lda  PFX_CS,y                   ; 2173  B9 0A 12
        sta  FN_PREFIX,y                ; 2176  99 DB 11
        iny                             ; 2179  C8
        cpy  #$02                       ; 217A  C0 02
        bne  L2173                      ; 217C  D0 F5
        jsr  BUILD_DOSNAME              ; 217E  20 C0 14
        lda  #$52                       ; 2181  A9 52
        sta  RESULT                     ; 2183  85 28
        lda  #<D3926                    ; 2185  A9 26
        sta  PTR1                       ; 2187  85 FB
        lda  #>D3926                    ; 2189  A9 39
        sta  PTR1H                      ; 218B  85 FC
        jsr  BUILD_SEQ_FCB              ; 218D  20 93 15
        ldx  #<SEQ_FCB                  ; 2190  A2 E3
        ldy  #>SEQ_FCB                  ; 2192  A0 19
        jsr  IO_OPEN                    ; 2194  20 BB 0B
        bcs  L21C4                      ; 2197  B0 2B
        ldy  #$00                       ; 2199  A0 00
        lda  #$30                       ; 219B  A9 30

L219D:
        sta  ED_SIGNATURE,y             ; 219D  99 D8 20
        iny                             ; 21A0  C8
        cpy  #$06                       ; 21A1  C0 06
        bne  L219D                      ; 21A3  D0 F8
        lda  #$01                       ; 21A5  A9 01
        sta  IMPORT_ACTIVE              ; 21A7  8D D7 11
        lda  #$03                       ; 21AA  A9 03
        sta  PH_STATE                   ; 21AC  8D 0E 65
        lda  #<L21BC                    ; 21AF  A9 BC
        sta  EDIT_RETVEC                ; 21B1  8D 40 13
        lda  #>L21BC                    ; 21B4  A9 21
        sta  D1341                      ; 21B6  8D 41 13
        jmp  ED_ENTRY                   ; 21B9  4C 6C 22

L21BC:
        lda  #$00                       ; 21BC  A9 00
        sta  IMPORT_ACTIVE              ; 21BE  8D D7 11
        rts                             ; 21C1  60
        .byte $EA                       ; 21C2

L21C3:
        nop                             ; 21C3  EA

L21C4:
        nop                             ; 21C4  EA
        nop                             ; 21C5  EA
        nop                             ; 21C6  EA

L21C7:
        jsr  DISK_ERROR                 ; 21C7  20 33 19
        rts                             ; 21CA  60

; ----------------------------------------------------------------------
;  ED_NEW_PROGRAM: initialise an empty program:
;    PH_STATUS=0, PH_STATE=1, list head record at $6514 = 04 000000 <$651A>,
;    end record at $651A = 03 FF .., PH_SRC_END=$6520, $CFFF=$FF (empty
;    symbol table), PH_TAB_START=$CFFF.
; ----------------------------------------------------------------------
ED_NEW_PROGRAM:
        lda  #$00                       ; 21CB  A9 00
        sta  USER_ABORT                 ; 21CD  8D 0E 17
        lda  #$00                       ; 21D0  A9 00
        sta  LIB_FLAG_171A              ; 21D2  8D 1A 17
        lda  #$00                       ; 21D5  A9 00
        sta  PH_ERRORS                  ; 21D7  8D 0F 65
        lda  #$00                       ; 21DA  A9 00
        sta  PH_STATUS                  ; 21DC  8D 03 65
        lda  #$01                       ; 21DF  A9 01
        sta  PH_STATE                   ; 21E1  8D 0E 65
        lda  #<PH_FIRST_REC             ; 21E4  A9 14
        sta  PH_SRC_END                 ; 21E6  8D 0C 65
        lda  #>PH_FIRST_REC             ; 21E9  A9 65
        sta  PH_SRC_END+1               ; 21EB  8D 0D 65
        lda  #$04                       ; 21EE  A9 04
        sta  LINE_HDR                   ; 21F0  8D 9D 16
        ldy  #$00                       ; 21F3  A0 00
        lda  #$00                       ; 21F5  A9 00

L21F7:
        sta  LINE_NUM,y                 ; 21F7  99 9E 16
        iny                             ; 21FA  C8
        cpy  #$03                       ; 21FB  C0 03
        bne  L21F7                      ; 21FD  D0 F8
        clc                             ; 21FF  18
        lda  #$06                       ; 2200  A9 06
        adc  PH_SRC_END                 ; 2202  6D 0C 65
        sta  PH_SRC_END                 ; 2205  8D 0C 65
        bcc  L220D                      ; 2208  90 03
        inc  PH_SRC_END+1               ; 220A  EE 0D 65

L220D:
        lda  PH_SRC_END                 ; 220D  AD 0C 65
        sta  LINE_LINK                  ; 2210  8D A1 16
        lda  PH_SRC_END+1               ; 2213  AD 0D 65
        sta  LINE_LINK+1                ; 2216  8D A2 16
        ldy  #$00                       ; 2219  A0 00

L221B:
        lda  LINE_HDR,y                 ; 221B  B9 9D 16
        sta  PH_FIRST_REC,y             ; 221E  99 14 65
        iny                             ; 2221  C8
        cpy  #$06                       ; 2222  C0 06
        bne  L221B                      ; 2224  D0 F5
        lda  PH_SRC_END                 ; 2226  AD 0C 65
        sta  PTR1                       ; 2229  85 FB
        lda  PH_SRC_END+1               ; 222B  AD 0D 65
        sta  PTR1H                      ; 222E  85 FC
        lda  #$03                       ; 2230  A9 03
        sta  LINE_HDR                   ; 2232  8D 9D 16
        lda  K_FF                       ; 2235  AD A6 0F
        sta  LINE_NUM                   ; 2238  8D 9E 16
        ldy  #$00                       ; 223B  A0 00

L223D:
        lda  LINE_HDR,y                 ; 223D  B9 9D 16
        sta  (PTR1),y                   ; 2240  91 FB
        iny                             ; 2242  C8
        cpy  #$06                       ; 2243  C0 06
        bne  L223D                      ; 2245  D0 F6
        clc                             ; 2247  18
        lda  #$06                       ; 2248  A9 06
        adc  PH_SRC_END                 ; 224A  6D 0C 65
        sta  PH_SRC_END                 ; 224D  8D 0C 65
        bcc  L2255                      ; 2250  90 03
        inc  PH_SRC_END+1               ; 2252  EE 0D 65

L2255:
        lda  K_FF                       ; 2255  AD A6 0F
        sta  TABLE_TOP                  ; 2258  8D FF CF
        lda  #<TABLE_TOP                ; 225B  A9 FF
        sta  PH_TAB_START               ; 225D  8D 06 65
        lda  #>TABLE_TOP                ; 2260  A9 CF
        sta  PH_TAB_START+1             ; 2262  8D 07 65
        rts                             ; 2265  60

L2266:
        jsr  DISK_ERROR                 ; 2266  20 33 19
        jmp  L23AD                      ; 2269  4C AD 23

ED_ENTRY:
        lda  #$00                       ; 226C  A9 00
        sta  EDIT_DIRTY                 ; 226E  8D 9C 0E
        lda  #$03                       ; 2271  A9 03
        cmp  PH_STATE                   ; 2273  CD 0E 65
        beq  L227C                      ; 2276  F0 04
        bcs  L227F                      ; 2278  B0 05
        bcc  L227F                      ; 227A  90 03

L227C:
        jsr  ED_NEW_PROGRAM             ; 227C  20 CB 21

L227F:
        lda  #<(MSG_START_EDIT+6)       ; 227F  A9 C7
        sta  PTR1                       ; 2281  85 FB
        lda  #>(MSG_START_EDIT+6)       ; 2283  A9 10
        sta  PTR1H                      ; 2285  85 FC
        jsr  PRINT_LINE                 ; 2287  20 0B 1B

ED_RESUME:
        lda  #$01                       ; 228A  A9 01
        cmp  IMPORT_ACTIVE              ; 228C  CD D7 11
        beq  ED_IMPORT_NEXT             ; 228F  F0 32
        bcs  L2295                      ; 2291  B0 02
        bcc  L2295                      ; 2293  90 00

L2295:
        jmp  L231F                      ; 2295  4C 1F 23
        .byte $EA,$EA,$EA,$EA,$EA       ; 2298

L229D:
        jsr  L21C7                      ; 229D  20 C7 21
        lda  #$01                       ; 22A0  A9 01
        sta  RESULT                     ; 22A2  85 28
        rts                             ; 22A4  60

L22A5:
        ldx  #<D3926                    ; 22A5  A2 26
        ldy  #>D3926                    ; 22A7  A0 39
        jsr  IO_CLOSE                   ; 22A9  20 0F 0D
        bcs  L22B1                      ; 22AC  B0 03
        jmp  L2396                      ; 22AE  4C 96 23

L22B1:
        jmp  L2266                      ; 22B1  4C 66 22

L22B4:
        nop                             ; 22B4  EA
        lda  #$FF                       ; 22B5  A9 FF
        cmp  IO_ERR_A                   ; 22B7  CD 44 0B
        beq  L22A5                      ; 22BA  F0 E9
        bcs  L229D                      ; 22BC  B0 DF
        bcc  L229D                      ; 22BE  90 DD
        jmp  L229D                      ; 22C0  4C 9D 22

; ----------------------------------------------------------------------
;  ED_IMPORT_NEXT (CRIP import active): read the next 74-byte record of
;  CS<name> into M3932, copy it to INBUF+6 (columns 7-80), add 100 to the
;  6-digit ASCII line counter kept in ED_SIGNATURE, put it in INBUF columns
;  1-6, echo the line and process it like a typed line.  End of file closes
;  the file and leaves the editor.
; ----------------------------------------------------------------------
ED_IMPORT_NEXT:
        ldx  #<D3926                    ; 22C3  A2 26
        ldy  #>D3926                    ; 22C5  A0 39
        jsr  IO_READ                    ; 22C7  20 12 0C
        bcs  L22B4                      ; 22CA  B0 E8
        ldy  #$00                       ; 22CC  A0 00

L22CE:
        lda  M3932,y                    ; 22CE  B9 32 39
        sta  INBUF+6,y                  ; 22D1  99 DF 0E
        iny                             ; 22D4  C8
        cpy  #$4A                       ; 22D5  C0 4A
        bne  L22CE                      ; 22D7  D0 F5
        ldy  #$04                       ; 22D9  A0 04
        ldx  #$04                       ; 22DB  A2 04
        sed                             ; 22DD  F8
        clc                             ; 22DE  18
        dey                             ; 22DF  88
        lda  ED_SIGNATURE,y             ; 22E0  B9 D8 20
        eor  #$50                       ; 22E3  49 50
        adc  #$31                       ; 22E5  69 31
        and  #$0F                       ; 22E7  29 0F
        ora  #$30                       ; 22E9  09 30
        sta  ED_SIGNATURE,y             ; 22EB  99 D8 20
        dex                             ; 22EE  CA
        beq  L2303                      ; 22EF  F0 12

L22F1:
        dey                             ; 22F1  88
        lda  ED_SIGNATURE,y             ; 22F2  B9 D8 20
        eor  #$50                       ; 22F5  49 50
        adc  #$30                       ; 22F7  69 30
        and  #$0F                       ; 22F9  29 0F
        ora  #$30                       ; 22FB  09 30
        sta  ED_SIGNATURE,y             ; 22FD  99 D8 20
        dex                             ; 2300  CA
        bne  L22F1                      ; 2301  D0 EE

L2303:
        cld                             ; 2303  D8
        ldy  #$00                       ; 2304  A0 00

L2306:
        lda  ED_SIGNATURE,y             ; 2306  B9 D8 20
        sta  INBUF,y                    ; 2309  99 D9 0E
        iny                             ; 230C  C8
        cpy  #$06                       ; 230D  C0 06
        bne  L2306                      ; 230F  D0 F5
        lda  #<INBUF                    ; 2311  A9 D9
        sta  PTR1                       ; 2313  85 FB
        lda  #>INBUF                    ; 2315  A9 0E
        sta  PTR1H                      ; 2317  85 FC
        jsr  PRINT_LINE                 ; 2319  20 0B 1B
        jmp  L2385                      ; 231C  4C 85 23

L231F:
        lda  #$01                       ; 231F  A9 01
        cmp  EDIT_DIRTY                 ; 2321  CD 9C 0E
        beq  L232D                      ; 2324  F0 07
        bcs  L232A                      ; 2326  B0 02
        bcc  L232A                      ; 2328  90 00

L232A:
        jmp  L2382                      ; 232A  4C 82 23

L232D:
        lda  D3712                      ; 232D  AD 12 37
        sta  FCB_SCREEN_LEN             ; 2330  8D C5 0E
        lda  D3713                      ; 2333  AD 13 37
        sta  D0EC6                      ; 2336  8D C6 0E
        ldy  #$00                       ; 2339  A0 00

L233B:
        lda  D3703,y                    ; 233B  B9 03 37
        sta  OUTBUF,y                   ; 233E  99 2A 0F
        iny                             ; 2341  C8
        cpy  #$0C                       ; 2342  C0 0C
        bne  L233B                      ; 2344  D0 F5
        ldx  #<FCB_SCREEN               ; 2346  A2 C1
        ldy  #>FCB_SCREEN               ; 2348  A0 0E
        jsr  IO_WRITE                   ; 234A  20 6D 0C
        bcs  L236E                      ; 234D  B0 1F
        sec                             ; 234F  38
        jsr  PLOT                       ; 2350  20 F0 FF
        sty  RESULT                     ; 2353  84 28
        stx  TMP29                      ; 2355  86 29
        lda  #$00                       ; 2357  A9 00
        sta  RESULT                     ; 2359  85 28
        clc                             ; 235B  18
        ldy  RESULT                     ; 235C  A4 28
        ldx  TMP29                      ; 235E  A6 29
        jsr  PLOT                       ; 2360  20 F0 FF
        lda  #$30                       ; 2363  A9 30
        cmp  D3702                      ; 2365  CD 02 37
        beq  L2382                      ; 2368  F0 18
        bcs  L236F                      ; 236A  B0 03
        bcc  L236F                      ; 236C  90 01

L236E:
        brk                             ; 236E  00

L236F:
        lda  #<K_CR                     ; 236F  A9 A5
        sta  PTR1                       ; 2371  85 FB
        lda  #>K_CR                     ; 2373  A9 0F
        sta  PTR1H                      ; 2375  85 FC
        jsr  PRINT_LINE                 ; 2377  20 0B 1B
        jsr  ED_INVALID_ENTRY           ; 237A  20 F7 24
        lda  #$00                       ; 237D  A9 00
        sta  EDIT_DIRTY                 ; 237F  8D 9C 0E

L2382:
        jsr  INPUT_LINE                 ; 2382  20 49 1B

L2385:
        jsr  ED_PROCESS_INPUT           ; 2385  20 FE 23
        lda  #$01                       ; 2388  A9 01
        cmp  USER_ABORT                 ; 238A  CD 0E 17
        beq  L2396                      ; 238D  F0 07
        bcs  L2393                      ; 238F  B0 02
        bcc  L2393                      ; 2391  90 00

L2393:
        jmp  ED_RESUME                  ; 2393  4C 8A 22

L2396:
        lda  #$00                       ; 2396  A9 00
        sta  USER_ABORT                 ; 2398  8D 0E 17
        lda  #$00                       ; 239B  A9 00
        sta  RESULT                     ; 239D  85 28
        lda  #$01                       ; 239F  A9 01
        cmp  PH_STATE                   ; 23A1  CD 0E 65
        beq  L23AD                      ; 23A4  F0 07
        bcs  L23AA                      ; 23A6  B0 02
        bcc  L23AA                      ; 23A8  90 00

L23AA:
        jsr  ASK_SAVE_FIRST             ; 23AA  20 42 13

L23AD:
        jmp  (EDIT_RETVEC)              ; 23AD  6C 40 13

L23B0:
        jsr  ASK_FILENAME               ; 23B0  20 1D 0E
        ldy  #$00                       ; 23B3  A0 00

L23B5:
        lda  PFX_CS,y                   ; 23B5  B9 0A 12
        sta  FN_PREFIX,y                ; 23B8  99 DB 11
        iny                             ; 23BB  C8
        cpy  #$02                       ; 23BC  C0 02
        bne  L23B5                      ; 23BE  D0 F5
        jsr  BUILD_DOSNAME              ; 23C0  20 C0 14
        lda  #<D3926                    ; 23C3  A9 26
        sta  PTR1                       ; 23C5  85 FB
        lda  #>D3926                    ; 23C7  A9 39
        sta  PTR1H                      ; 23C9  85 FC
        lda  #$52                       ; 23CB  A9 52
        sta  RESULT                     ; 23CD  85 28
        jsr  BUILD_SEQ_FCB              ; 23CF  20 93 15
        ldx  #<SEQ_FCB                  ; 23D2  A2 E3
        ldy  #>SEQ_FCB                  ; 23D4  A0 19
        jsr  IO_OPEN                    ; 23D6  20 BB 0B
        bcs  L23F2                      ; 23D9  B0 17

L23DB:
        ldx  #<D3926                    ; 23DB  A2 26
        ldy  #>D3926                    ; 23DD  A0 39
        jsr  IO_READ                    ; 23DF  20 12 0C
        bcs  L23F4                      ; 23E2  B0 10
        lda  #<M3932                    ; 23E4  A9 32
        sta  PTR1                       ; 23E6  85 FB
        lda  #>M3932                    ; 23E8  A9 39
        sta  PTR1H                      ; 23EA  85 FC
        jsr  PRINT_LINE                 ; 23EC  20 0B 1B
        jmp  L23DB                      ; 23EF  4C DB 23

L23F2:
        brk                             ; 23F2  00

L23F3:
        brk                             ; 23F3  00

L23F4:
        ldx  #<D3926                    ; 23F4  A2 26
        ldy  #>D3926                    ; 23F6  A0 39
        jsr  IO_CLOSE                   ; 23F8  20 0F 0D
        bcs  L23F3                      ; 23FB  B0 F6
        brk                             ; 23FD  00

; ED_PROCESS_INPUT: INBUF holds one input line.  If columns 1-6 are digits
; (CHECK_6_DIGITS) it is a source line: remember it for AUTO and LN_STORE
; it.  Otherwise it is an editor command (ED_KEYWORDS).
ED_PROCESS_INPUT:
        ldy  #$00                       ; 23FE  A0 00

L2400:
        lda  PFX_CS+2,y                 ; 2400  B9 0C 12
        cmp  INBUF,y                    ; 2403  D9 D9 0E
        beq  L240C                      ; 2406  F0 04
        bcs  L2414                      ; 2408  B0 0A
        bcc  L2414                      ; 240A  90 08

L240C:
        iny                             ; 240C  C8
        cpy  #$02                       ; 240D  C0 02
        bne  L2400                      ; 240F  D0 EF
        beq  L2413                      ; 2411  F0 00

L2413:
        rts                             ; 2413  60

L2414:
        lda  #$D1                       ; 2414  A9 D1
        cmp  INBUF+11                   ; 2416  CD E4 0E
        beq  L241F                      ; 2419  F0 04
        bcs  L2425                      ; 241B  B0 08
        bcc  L2425                      ; 241D  90 06

L241F:
        lda  K_SPACE                    ; 241F  AD 92 0F
        sta  INBUF+11                   ; 2422  8D E4 0E

L2425:
        lda  #<INBUF                    ; 2425  A9 D9
        sta  PTR1                       ; 2427  85 FB
        lda  #>INBUF                    ; 2429  A9 0E
        sta  PTR1H                      ; 242B  85 FC
        jsr  CHECK_6_DIGITS             ; 242D  20 AE 1F
        lda  RESULT                     ; 2430  A5 28
        cmp  #$00                       ; 2432  C9 00
        beq  L243A                      ; 2434  F0 04
        bcs  L2465                      ; 2436  B0 2D
        bcc  L2465                      ; 2438  90 2B

L243A:
        ldy  #$00                       ; 243A  A0 00

L243C:
        lda  INBUF,y                    ; 243C  B9 D9 0E
        sta  D3703,y                    ; 243F  99 03 37
        iny                             ; 2442  C8
        cpy  #$06                       ; 2443  C0 06
        bne  L243C                      ; 2445  D0 F5
        ldy  #$07                       ; 2447  A0 07
        ldx  #$07                       ; 2449  A2 07
        sed                             ; 244B  F8
        clc                             ; 244C  18

L244D:
        dey                             ; 244D  88
        lda  D36FB,y                    ; 244E  B9 FB 36
        eor  #$50                       ; 2451  49 50
        adc  D3702,y                    ; 2453  79 02 37
        and  #$0F                       ; 2456  29 0F
        ora  #$30                       ; 2458  09 30
        sta  D3702,y                    ; 245A  99 02 37
        dex                             ; 245D  CA
        bne  L244D                      ; 245E  D0 ED
        cld                             ; 2460  D8
        jsr  LN_STORE                   ; 2461  20 54 25
        rts                             ; 2464  60

L2465:
        lda  #<INBUF                    ; 2465  A9 D9
        sta  PTR1                       ; 2467  85 FB
        lda  #>INBUF                    ; 2469  A9 0E
        sta  PTR1H                      ; 246B  85 FC
        lda  #$51                       ; 246D  A9 51
        sta  RESULT                     ; 246F  85 28

L2471:
        ldy  #$00                       ; 2471  A0 00

L2473:
        lda  K_SPACE,y                  ; 2473  B9 92 0F
        cmp  (PTR1),y                   ; 2476  D1 FB
        beq  L247E                      ; 2478  F0 04
        bcs  L2490                      ; 247A  B0 14
        bcc  L2490                      ; 247C  90 12

L247E:
        iny                             ; 247E  C8
        cpy  #$01                       ; 247F  C0 01
        bne  L2473                      ; 2481  D0 F0
        beq  L2485                      ; 2483  F0 00

L2485:
        inc  PTR1                       ; 2485  E6 FB
        bne  L248B                      ; 2487  D0 02
        inc  PTR1H                      ; 2489  E6 FC

L248B:
        dec  RESULT                     ; 248B  C6 28
        bne  L2471                      ; 248D  D0 E2
        rts                             ; 248F  60

L2490:
        lda  #<ED_KEYWORDS              ; 2490  A9 BE
        sta  PTR2                       ; 2492  85 FD
        lda  #>ED_KEYWORDS              ; 2494  A9 39
        sta  PTR2H                      ; 2496  85 FE

L2498:
        ldy  #$00                       ; 2498  A0 00

L249A:
        lda  (PTR2),y                   ; 249A  B1 FD
        sta  a:RESULT,y                 ; 249C  99 28 00
        iny                             ; 249F  C8
        cpy  #$01                       ; 24A0  C0 01
        bne  L249A                      ; 24A2  D0 F6
        inc  PTR2                       ; 24A4  E6 FD
        bne  L24AA                      ; 24A6  D0 02
        inc  PTR2H                      ; 24A8  E6 FE

L24AA:
        ldy  #$00                       ; 24AA  A0 00

L24AC:
        lda  (PTR1),y                   ; 24AC  B1 FB
        cmp  (PTR2),y                   ; 24AE  D1 FD
        beq  L24B6                      ; 24B0  F0 04
        bcs  L24BD                      ; 24B2  B0 09
        bcc  L24BD                      ; 24B4  90 07

L24B6:
        iny                             ; 24B6  C8
        cpy  RESULT                     ; 24B7  C4 28
        bne  L24AC                      ; 24B9  D0 F1
        beq  L2511                      ; 24BB  F0 54

L24BD:
        clc                             ; 24BD  18
        lda  #$02                       ; 24BE  A9 02
        adc  RESULT                     ; 24C0  65 28
        sta  RESULT                     ; 24C2  85 28
        clc                             ; 24C4  18
        lda  RESULT                     ; 24C5  A5 28
        adc  PTR2                       ; 24C7  65 FD
        sta  PTR2                       ; 24C9  85 FD
        bcc  L24CF                      ; 24CB  90 02
        inc  PTR2H                      ; 24CD  E6 FE

L24CF:
        ldy  #$00                       ; 24CF  A0 00

L24D1:
        lda  K3A3C,y                    ; 24D1  B9 3C 3A
        cmp  (PTR2),y                   ; 24D4  D1 FD
        beq  L24DC                      ; 24D6  F0 04
        bcs  L2498                      ; 24D8  B0 BE
        bcc  L2498                      ; 24DA  90 BC

L24DC:
        iny                             ; 24DC  C8
        cpy  #$01                       ; 24DD  C0 01
        bne  L24D1                      ; 24DF  D0 F0
        beq  ED_INVALID_ENTRY           ; 24E1  F0 14

L24E3:
        ldy  #$00                       ; 24E3  A0 00

L24E5:
        lda  K_CR,y                     ; 24E5  B9 A5 0F
        cmp  (PTR1),y                   ; 24E8  D1 FB
        beq  L24F0                      ; 24EA  F0 04
        bcs  L2503                      ; 24EC  B0 15
        bcc  L2503                      ; 24EE  90 13

L24F0:
        iny                             ; 24F0  C8
        cpy  #$01                       ; 24F1  C0 01
        bne  L24E5                      ; 24F3  D0 F0
        beq  L2530                      ; 24F5  F0 39

ED_INVALID_ENTRY:
        lda  #<MSG_INVALID              ; 24F7  A9 69
        sta  PTR1                       ; 24F9  85 FB
        lda  #>MSG_INVALID              ; 24FB  A9 10
        sta  PTR1H                      ; 24FD  85 FC
        jsr  PRINT_LINE                 ; 24FF  20 0B 1B
        rts                             ; 2502  60

L2503:
        sec                             ; 2503  38
        lda  PTR1                       ; 2504  A5 FB
        sbc  RESULT                     ; 2506  E5 28
        sta  PTR1                       ; 2508  85 FB
        bcs  L250E                      ; 250A  B0 02
        dec  PTR1H                      ; 250C  C6 FC

L250E:
        jmp  L24BD                      ; 250E  4C BD 24

L2511:
        clc                             ; 2511  18
        lda  RESULT                     ; 2512  A5 28
        adc  PTR1                       ; 2514  65 FB
        sta  PTR1                       ; 2516  85 FB
        bcc  L251C                      ; 2518  90 02
        inc  PTR1H                      ; 251A  E6 FC

L251C:
        ldy  #$00                       ; 251C  A0 00

L251E:
        lda  K_SPACE,y                  ; 251E  B9 92 0F
        cmp  (PTR1),y                   ; 2521  D1 FB
        beq  L2529                      ; 2523  F0 04
        bcs  L24E3                      ; 2525  B0 BC
        bcc  L24E3                      ; 2527  90 BA

L2529:
        iny                             ; 2529  C8
        cpy  #$01                       ; 252A  C0 01
        bne  L251E                      ; 252C  D0 F0
        beq  L2530                      ; 252E  F0 00

L2530:
        clc                             ; 2530  18
        lda  RESULT                     ; 2531  A5 28
        adc  PTR2                       ; 2533  65 FD
        sta  PTR2                       ; 2535  85 FD
        bcc  L253B                      ; 2537  90 02
        inc  PTR2H                      ; 2539  E6 FE

L253B:
        lda  PTR1                       ; 253B  A5 FB
        sta  SCAN_PTR                   ; 253D  8D 18 17
        lda  PTR1H                      ; 2540  A5 FC
        sta  SCAN_PTR+1                 ; 2542  8D 19 17
        ldy  #$00                       ; 2545  A0 00

L2547:
        lda  (PTR2),y                   ; 2547  B1 FD
        sta  WORK_1698+1,y              ; 2549  99 99 16
        iny                             ; 254C  C8
        cpy  #$02                       ; 254D  C0 02
        bne  L2547                      ; 254F  D0 F6
        jmp  (WORK_1698+1)              ; 2551  6C 99 16

; ----------------------------------------------------------------------
;  LN_STORE: tokenise INBUF and store it in the program.
;    In : INBUF = 80 columns, 1-6 = ASCII line number, 7-80 = source text
;    Refused (message only) when PH_ERRORS = 1 (memory full earlier).
;    1. LINE_NUM = PACK_BCD3(INBUF[0..5]), LINE_HDR = 02,
;       PH_STATE = 2 (edited), PH_STATUS = 0 (must recompile).
;    2. TK_LINE_START builds LINE_HDR/LINE_BODY (LINE_BODY_LEN bytes);
;       a comment line sets LINE_HDR = 01; an error sets LINE_HDR = 06
;       and nothing is stored.
;    3. LN_FIND looks up LINE_NUM.  Existing line: LN_MARK_DELETED the old
;       record and take over its link.  New line: take over the link of
;       the predecessor.  Either way the predecessor's link is set to the
;       new record, so the list stays sorted by line number.
;    4. LN_APPEND: copy LINE_HDR + 6+LINE_BODY_LEN bytes to PH_SRC_END,
;       advance PH_SRC_END, write END_REC_TYPE (03) there, and fail with
;       "**MEMORY SIZE EXCEEDED" (PH_ERRORS = 1) if fewer than 200 bytes
;       remain below PH_TAB_START.
;  Records are never moved: the memory order is the order of entry, the
;  link chain gives the line order.  For a batch compiler that reads lines
;  in ascending order, step 3 reduces to "link after the last record".
; ----------------------------------------------------------------------
LN_STORE:
        lda  #$01                       ; 2554  A9 01
        cmp  PH_ERRORS                  ; 2556  CD 0F 65
        beq  L255F                      ; 2559  F0 04
        bcs  L2563                      ; 255B  B0 06
        bcc  L2563                      ; 255D  90 04

L255F:
        jsr  ERR_MEMORY_FULL            ; 255F  20 6F 26
        rts                             ; 2562  60

L2563:
        lda  #<INBUF                    ; 2563  A9 D9
        sta  PTR1                       ; 2565  85 FB
        lda  #>INBUF                    ; 2567  A9 0E
        sta  PTR1H                      ; 2569  85 FC
        lda  #<LINE_NUM                 ; 256B  A9 9E
        sta  PTR2                       ; 256D  85 FD
        lda  #>LINE_NUM                 ; 256F  A9 16
        sta  PTR2H                      ; 2571  85 FE
        jsr  PACK_BCD3                  ; 2573  20 5D 1A
        lda  #$02                       ; 2576  A9 02
        sta  LINE_HDR                   ; 2578  8D 9D 16
        lda  #$02                       ; 257B  A9 02
        sta  PH_STATE                   ; 257D  8D 0E 65
        lda  #$00                       ; 2580  A9 00
        sta  PH_STATUS                  ; 2582  8D 03 65
        jsr  TK_LINE_START              ; 2585  20 28 2D
        lda  #$06                       ; 2588  A9 06
        cmp  LINE_HDR                   ; 258A  CD 9D 16
        beq  L2593                      ; 258D  F0 04
        bcs  LN_LINK_IN                 ; 258F  B0 03
        bcc  LN_LINK_IN                 ; 2591  90 01

L2593:
        rts                             ; 2593  60

LN_LINK_IN:
        jsr  LN_FIND                    ; 2594  20 86 26
        lda  RESULT                     ; 2597  A5 28
        cmp  #$01                       ; 2599  C9 01
        beq  L25A2                      ; 259B  F0 05
        bcs  L25A1                      ; 259D  B0 02
        bcc  L25D7                      ; 259F  90 36

L25A1:
        brk                             ; 25A1  00

L25A2:
        lda  PTR1                       ; 25A2  A5 FB
        sta  PTR2                       ; 25A4  85 FD
        lda  PTR1H                      ; 25A6  A5 FC
        sta  PTR2H                      ; 25A8  85 FE
        jsr  LN_MARK_DELETED            ; 25AA  20 66 36
        inc  PTR1                       ; 25AD  E6 FB
        bne  L25B3                      ; 25AF  D0 02
        inc  PTR1H                      ; 25B1  E6 FC

L25B3:
        clc                             ; 25B3  18
        lda  #$03                       ; 25B4  A9 03
        adc  PTR1                       ; 25B6  65 FB
        sta  PTR1                       ; 25B8  85 FB
        bcc  L25BE                      ; 25BA  90 02
        inc  PTR1H                      ; 25BC  E6 FC

L25BE:
        ldy  #$00                       ; 25BE  A0 00

L25C0:
        lda  (PTR1),y                   ; 25C0  B1 FB
        sta  LINE_LINK,y                ; 25C2  99 A1 16
        iny                             ; 25C5  C8
        cpy  #$02                       ; 25C6  C0 02
        bne  L25C0                      ; 25C8  D0 F6
        lda  WORK_1698+3                ; 25CA  AD 9B 16
        sta  PTR2                       ; 25CD  85 FD
        lda  WORK_1698+4                ; 25CF  AD 9C 16
        sta  PTR2H                      ; 25D2  85 FE
        jmp  LN_APPEND                  ; 25D4  4C ED 25

L25D7:
        lda  WORK_1698+3                ; 25D7  AD 9B 16
        sta  PTR2                       ; 25DA  85 FD
        lda  WORK_1698+4                ; 25DC  AD 9C 16
        sta  PTR2H                      ; 25DF  85 FE
        ldy  #$00                       ; 25E1  A0 00

L25E3:
        lda  (PTR2),y                   ; 25E3  B1 FD
        sta  LINE_LINK,y                ; 25E5  99 A1 16
        iny                             ; 25E8  C8
        cpy  #$02                       ; 25E9  C0 02
        bne  L25E3                      ; 25EB  D0 F6

LN_APPEND:
        ldy  #$00                       ; 25ED  A0 00

L25EF:
        lda  PH_SRC_END,y               ; 25EF  B9 0C 65
        sta  (PTR2),y                   ; 25F2  91 FD
        iny                             ; 25F4  C8
        cpy  #$02                       ; 25F5  C0 02
        bne  L25EF                      ; 25F7  D0 F6
        lda  PH_SRC_END                 ; 25F9  AD 0C 65
        sta  PTR1                       ; 25FC  85 FB
        lda  PH_SRC_END+1               ; 25FE  AD 0D 65
        sta  PTR1H                      ; 2601  85 FC
        clc                             ; 2603  18
        lda  LINE_BODY_LEN              ; 2604  AD 07 17
        adc  PH_SRC_END                 ; 2607  6D 0C 65
        sta  PH_SRC_END                 ; 260A  8D 0C 65
        bcc  L2612                      ; 260D  90 03
        inc  PH_SRC_END+1               ; 260F  EE 0D 65

L2612:
        clc                             ; 2612  18
        lda  #$06                       ; 2613  A9 06
        adc  PH_SRC_END                 ; 2615  6D 0C 65
        sta  PH_SRC_END                 ; 2618  8D 0C 65
        bcc  L2620                      ; 261B  90 03
        inc  PH_SRC_END+1               ; 261D  EE 0D 65

L2620:
        lda  LINE_BODY_LEN              ; 2620  AD 07 17
        sta  RESULT                     ; 2623  85 28
        clc                             ; 2625  18
        lda  #$06                       ; 2626  A9 06
        adc  RESULT                     ; 2628  65 28
        sta  RESULT                     ; 262A  85 28
        ldy  #$00                       ; 262C  A0 00

L262E:
        lda  LINE_HDR,y                 ; 262E  B9 9D 16
        sta  (PTR1),y                   ; 2631  91 FB
        iny                             ; 2633  C8
        cpy  RESULT                     ; 2634  C4 28
        bne  L262E                      ; 2636  D0 F6
        lda  PH_SRC_END                 ; 2638  AD 0C 65
        sta  PTR1                       ; 263B  85 FB
        lda  PH_SRC_END+1               ; 263D  AD 0D 65
        sta  PTR1H                      ; 2640  85 FC
        ldy  #$00                       ; 2642  A0 00

L2644:
        lda  END_REC_TYPE,y             ; 2644  B9 5A 1F
        sta  (PTR1),y                   ; 2647  91 FB
        iny                             ; 2649  C8
        cpy  #$01                       ; 264A  C0 01
        bne  L2644                      ; 264C  D0 F6
        clc                             ; 264E  18
        lda  #$C8                       ; 264F  A9 C8
        adc  PTR1                       ; 2651  65 FB
        sta  PTR1                       ; 2653  85 FB
        bcc  L2659                      ; 2655  90 02
        inc  PTR1H                      ; 2657  E6 FC

L2659:
        lda  PTR1H                      ; 2659  A5 FC
        cmp  PH_TAB_START+1             ; 265B  CD 07 65
        beq  L2664                      ; 265E  F0 04
        bcs  ERR_MEMORY_FULL            ; 2660  B0 0D
        bcc  L267F                      ; 2662  90 1B

L2664:
        lda  PTR1                       ; 2664  A5 FB
        cmp  PH_TAB_START               ; 2666  CD 06 65
        beq  ERR_MEMORY_FULL            ; 2669  F0 04
        bcs  ERR_MEMORY_FULL            ; 266B  B0 02
        bcc  L267F                      ; 266D  90 10

ERR_MEMORY_FULL:
        lda  #$01                       ; 266F  A9 01
        sta  PH_ERRORS                  ; 2671  8D 0F 65
        lda  #<(MSG_MEM_EXCEEDED+2)     ; 2674  A9 D6
        sta  PTR1                       ; 2676  85 FB
        lda  #>(MSG_MEM_EXCEEDED+2)     ; 2678  A9 10
        sta  PTR1H                      ; 267A  85 FC
        jsr  PRINT_LINE                 ; 267C  20 0B 1B

L267F:
        rts                             ; 267F  60

EC_EXIT:
        lda  #$01                       ; 2680  A9 01
        sta  USER_ABORT                 ; 2682  8D 0E 17
        rts                             ; 2685  60

; LN_FIND: walk the line list from $6514 comparing LINE_NUM (3-byte BCD)
; with each record's number.  Out: RESULT=1, PTR1 = record if equal;
; RESULT=0 if not present.  WORK_1698+3/4 = address of the link field
; that points to that position (the predecessor's link).  The end record
; has number FFFFFF, so the search always stops.
LN_FIND:
        lda  PH_FIRST_REC+4             ; 2686  AD 18 65
        sta  PTR1                       ; 2689  85 FB
        lda  PH_FIRST_REC+5             ; 268B  AD 19 65
        sta  PTR1H                      ; 268E  85 FC
        inc  PTR1                       ; 2690  E6 FB
        bne  L2696                      ; 2692  D0 02
        inc  PTR1H                      ; 2694  E6 FC

L2696:
        lda  #$18                       ; 2696  A9 18
        sta  WORK_1698+3                ; 2698  8D 9B 16
        lda  #$65                       ; 269B  A9 65
        sta  WORK_1698+4                ; 269D  8D 9C 16

L26A0:
        ldy  #$00                       ; 26A0  A0 00

L26A2:
        lda  LINE_NUM,y                 ; 26A2  B9 9E 16
        cmp  (PTR1),y                   ; 26A5  D1 FB
        beq  L26AD                      ; 26A7  F0 04
        bcs  L26C1                      ; 26A9  B0 16
        bcc  L26F5                      ; 26AB  90 48

L26AD:
        iny                             ; 26AD  C8
        cpy  #$03                       ; 26AE  C0 03
        bne  L26A2                      ; 26B0  D0 F0
        beq  L26B4                      ; 26B2  F0 00

L26B4:
        lda  #$01                       ; 26B4  A9 01
        sta  RESULT                     ; 26B6  85 28
        lda  PTR1                       ; 26B8  A5 FB
        bne  L26BE                      ; 26BA  D0 02
        dec  PTR1H                      ; 26BC  C6 FC

L26BE:
        dec  PTR1                       ; 26BE  C6 FB
        rts                             ; 26C0  60

L26C1:
        clc                             ; 26C1  18
        lda  #$03                       ; 26C2  A9 03
        adc  PTR1                       ; 26C4  65 FB
        sta  PTR1                       ; 26C6  85 FB
        bcc  L26CC                      ; 26C8  90 02
        inc  PTR1H                      ; 26CA  E6 FC

L26CC:
        lda  PTR1                       ; 26CC  A5 FB
        sta  WORK_1698+3                ; 26CE  8D 9B 16
        lda  PTR1H                      ; 26D1  A5 FC
        sta  WORK_1698+4                ; 26D3  8D 9C 16
        ldy  #$00                       ; 26D6  A0 00

L26D8:
        lda  (PTR1),y                   ; 26D8  B1 FB
        sta  WORK_1698+1,y              ; 26DA  99 99 16
        iny                             ; 26DD  C8
        cpy  #$02                       ; 26DE  C0 02
        bne  L26D8                      ; 26E0  D0 F6
        lda  WORK_1698+1                ; 26E2  AD 99 16
        sta  PTR1                       ; 26E5  85 FB
        lda  WORK_1698+2                ; 26E7  AD 9A 16
        sta  PTR1H                      ; 26EA  85 FC
        inc  PTR1                       ; 26EC  E6 FB
        bne  L26F2                      ; 26EE  D0 02
        inc  PTR1H                      ; 26F0  E6 FC

L26F2:
        jmp  L26A0                      ; 26F2  4C A0 26

L26F5:
        lda  #$00                       ; 26F5  A9 00
        sta  RESULT                     ; 26F7  85 28
        rts                             ; 26F9  60

EC_DELETE:
        lda  #$00                       ; 26FA  A9 00
        sta  K_WORD_9999+2              ; 26FC  8D 15 17

L26FF:
        jsr  L2831                      ; 26FF  20 31 28
        lda  #$01                       ; 2702  A9 01
        cmp  RESULT                     ; 2704  C5 28
        beq  L270D                      ; 2706  F0 05
        bcs  L270C                      ; 2708  B0 02
        bcc  L270C                      ; 270A  90 00

L270C:
        rts                             ; 270C  60

L270D:
        lda  #$00                       ; 270D  A9 00
        sta  D20DE                      ; 270F  8D DE 20
        lda  PH_FIRST_REC+4             ; 2712  AD 18 65
        sta  PTR2                       ; 2715  85 FD
        lda  PH_FIRST_REC+5             ; 2717  AD 19 65
        sta  PTR2H                      ; 271A  85 FE
        lda  #<PH_FIRST_REC             ; 271C  A9 14
        sta  WORK_1698+3                ; 271E  8D 9B 16
        lda  #>PH_FIRST_REC             ; 2721  A9 65
        sta  WORK_1698+4                ; 2723  8D 9C 16

L2726:
        ldy  #$00                       ; 2726  A0 00

L2728:
        lda  (PTR2),y                   ; 2728  B1 FD
        sta  LINE_HDR,y                 ; 272A  99 9D 16
        iny                             ; 272D  C8
        cpy  #$6A                       ; 272E  C0 6A
        bne  L2728                      ; 2730  D0 F6
        lda  PTR2                       ; 2732  A5 FD
        sta  K_WORD_9999+3              ; 2734  8D 16 17
        lda  PTR2H                      ; 2737  A5 FE
        sta  K_WORD_9999+4              ; 2739  8D 17 17
        lda  PTR2                       ; 273C  A5 FD
        sta  D3B28                      ; 273E  8D 28 3B
        lda  PTR2H                      ; 2741  A5 FE
        sta  D3B29                      ; 2743  8D 29 3B
        ldy  #$00                       ; 2746  A0 00

L2748:
        lda  LINE_NUM,y                 ; 2748  B9 9E 16
        cmp  LINE_BODY_LEN+1,y          ; 274B  D9 08 17
        beq  L2754                      ; 274E  F0 04
        bcs  L2761                      ; 2750  B0 0F
        bcc  L275E                      ; 2752  90 0A

L2754:
        iny                             ; 2754  C8
        cpy  #$03                       ; 2755  C0 03
        bne  L2748                      ; 2757  D0 EF
        beq  L2761                      ; 2759  F0 06

L275B:
        jmp  L2818                      ; 275B  4C 18 28

L275E:
        jmp  L27E8                      ; 275E  4C E8 27

L2761:
        ldy  #$00                       ; 2761  A0 00

L2763:
        lda  LINE_NUM,y                 ; 2763  B9 9E 16
        cmp  LINE_BODY_LEN+4,y          ; 2766  D9 0B 17
        beq  L276F                      ; 2769  F0 04
        bcs  L275B                      ; 276B  B0 EE
        bcc  L2776                      ; 276D  90 07

L276F:
        iny                             ; 276F  C8
        cpy  #$03                       ; 2770  C0 03
        bne  L2763                      ; 2772  D0 EF
        beq  L2776                      ; 2774  F0 00

L2776:
        lda  #$01                       ; 2776  A9 01
        cmp  D20DE                      ; 2778  CD DE 20
        beq  L2792                      ; 277B  F0 15
        bcs  L2781                      ; 277D  B0 02
        bcc  L2781                      ; 277F  90 00

L2781:
        lda  WORK_1698+3                ; 2781  AD 9B 16
        sta  WORK_1698+1                ; 2784  8D 99 16
        lda  WORK_1698+4                ; 2787  AD 9C 16
        sta  WORK_1698+2                ; 278A  8D 9A 16
        lda  #$01                       ; 278D  A9 01
        sta  D20DE                      ; 278F  8D DE 20

L2792:
        jsr  DT_LINE                    ; 2792  20 D3 53
        lda  K_WORD_9999+2              ; 2795  AD 15 17
        cmp  #$01                       ; 2798  C9 01
        beq  L27E8                      ; 279A  F0 4C
        bcs  L27A0                      ; 279C  B0 02
        bcc  L27A0                      ; 279E  90 00

L27A0:
        lda  K_WORD_9999+3              ; 27A0  AD 16 17
        sta  PTR2                       ; 27A3  85 FD
        lda  K_WORD_9999+4              ; 27A5  AD 17 17
        sta  PTR2H                      ; 27A8  85 FE
        jsr  LN_MARK_DELETED            ; 27AA  20 66 36
        lda  #$02                       ; 27AD  A9 02
        sta  PH_STATE                   ; 27AF  8D 0E 65
        lda  #$00                       ; 27B2  A9 00
        sta  PH_STATUS                  ; 27B4  8D 03 65
        lda  WORK_1698+1                ; 27B7  AD 99 16
        sta  PTR1                       ; 27BA  85 FB
        lda  WORK_1698+2                ; 27BC  AD 9A 16
        sta  PTR1H                      ; 27BF  85 FC
        lda  #$05                       ; 27C1  A9 05
        sta  RESULT                     ; 27C3  85 28
        ldy  #$00                       ; 27C5  A0 00

L27C7:
        lda  a:RESULT,y                 ; 27C7  B9 28 00
        sta  (PTR1),y                   ; 27CA  91 FB
        iny                             ; 27CC  C8
        cpy  #$01                       ; 27CD  C0 01
        bne  L27C7                      ; 27CF  D0 F6
        clc                             ; 27D1  18
        lda  #$04                       ; 27D2  A9 04
        adc  PTR1                       ; 27D4  65 FB
        sta  PTR1                       ; 27D6  85 FB
        bcc  L27DC                      ; 27D8  90 02
        inc  PTR1H                      ; 27DA  E6 FC

L27DC:
        ldy  #$00                       ; 27DC  A0 00

L27DE:
        lda  LINE_LINK,y                ; 27DE  B9 A1 16
        sta  (PTR1),y                   ; 27E1  91 FB
        iny                             ; 27E3  C8
        cpy  #$02                       ; 27E4  C0 02
        bne  L27DE                      ; 27E6  D0 F6

L27E8:
        lda  LINE_LINK                  ; 27E8  AD A1 16
        sta  PTR2                       ; 27EB  85 FD
        lda  LINE_LINK+1                ; 27ED  AD A2 16
        sta  PTR2H                      ; 27F0  85 FE
        lda  K_WORD_9999+3              ; 27F2  AD 16 17
        sta  WORK_1698+3                ; 27F5  8D 9B 16
        lda  K_WORD_9999+4              ; 27F8  AD 17 17
        sta  WORK_1698+4                ; 27FB  8D 9C 16

L27FE:
        lda  $028D                      ; 27FE  AD 8D 02
        sta  RESULT                     ; 2801  85 28
        lda  #$01                       ; 2803  A9 01
        cmp  RESULT                     ; 2805  C5 28
        beq  L27FE                      ; 2807  F0 F5
        bcs  L280D                      ; 2809  B0 02
        bcc  L280D                      ; 280B  90 00

L280D:
        jsr  UDTIM                      ; 280D  20 EA FF
        jsr  STOP                       ; 2810  20 E1 FF
        beq  L2818                      ; 2813  F0 03
        jmp  L2726                      ; 2815  4C 26 27

L2818:
        jsr  L2825                      ; 2818  20 25 28
        rts                             ; 281B  60

EC_LIST_L:
        lda  #$01                       ; 281C  A9 01
        sta  K_WORD_9999+2              ; 281E  8D 15 17
        jsr  L26FF                      ; 2821  20 FF 26
        rts                             ; 2824  60

L2825:
        lda  #<MSG_COMPLETED            ; 2825  A9 8B
        sta  PTR1                       ; 2827  85 FB
        lda  #>MSG_COMPLETED            ; 2829  A9 10
        sta  PTR1H                      ; 282B  85 FC
        jsr  PRINT_LINE                 ; 282D  20 0B 1B
        rts                             ; 2830  60

L2831:
        jsr  L3345                      ; 2831  20 45 33
        rts                             ; 2834  60

; ----------------------------------------------------------------------
;  TK_SCAN_WORD: scan the next word of INBUF from column TK_COLUMN into
;  NAME_LEN/NAME_TEXT and set TK_CLASS:
;    0 end of line          1 error             2 numeric literal
;    3 comment line (* or / in column 7)        4 quoted literal
;    5 picture string (word after PIC)          6 period
;    7 single + - ( )       8 word (reserved word or user name)
;  TK_AREA_A=1 if the word starts in columns 8-11.
; ----------------------------------------------------------------------
TK_SCAN_WORD:
        lda  TK_COLUMN                  ; 2835  AD E5 1F
        sta  TMP2A                      ; 2838  85 2A
        lda  #<INBUF                    ; 283A  A9 D9
        sta  PTR1                       ; 283C  85 FB
        lda  #>INBUF                    ; 283E  A9 0E
        sta  PTR1H                      ; 2840  85 FC
        lda  PTR1                       ; 2842  A5 FB
        bne  L2848                      ; 2844  D0 02
        dec  PTR1H                      ; 2846  C6 FC

L2848:
        dec  PTR1                       ; 2848  C6 FB
        clc                             ; 284A  18
        lda  TMP2A                      ; 284B  A5 2A
        adc  PTR1                       ; 284D  65 FB
        sta  PTR1                       ; 284F  85 FB
        bcc  L2855                      ; 2851  90 02
        inc  PTR1H                      ; 2853  E6 FC

L2855:
        jmp  L285C                      ; 2855  4C 5C 28

L2858:
        lda  #$00                       ; 2858  A9 00
        sta  TMP2A                      ; 285A  85 2A

L285C:
        lda  #<NAME_TEXT                ; 285C  A9 E7
        sta  PTR2                       ; 285E  85 FD
        lda  #>NAME_TEXT                ; 2860  A9 1F
        sta  PTR2H                      ; 2862  85 FE
        ldy  #$00                       ; 2864  A0 00
        lda  #$00                       ; 2866  A9 00

L2868:
        sta  NAME_LEN,y                 ; 2868  99 E6 1F
        iny                             ; 286B  C8
        cpy  #$59                       ; 286C  C0 59
        bne  L2868                      ; 286E  D0 F8
        jsr  TK_SCAN                    ; 2870  20 C1 28
        lda  TMP2A                      ; 2873  A5 2A
        sta  TK_COLUMN                  ; 2875  8D E5 1F
        lda  PTR1                       ; 2878  A5 FB
        sta  SCAN_PTR                   ; 287A  8D 18 17
        lda  PTR1H                      ; 287D  A5 FC
        sta  SCAN_PTR+1                 ; 287F  8D 19 17
        lda  #$01                       ; 2882  A9 01
        cmp  TK_EOL                     ; 2884  CD 3A 20
        beq  L288E                      ; 2887  F0 05
        bcs  L288D                      ; 2889  B0 02
        bcc  L288D                      ; 288B  90 00

L288D:
        rts                             ; 288D  60

L288E:
        lda  #$01                       ; 288E  A9 01
        cmp  TK_PIC_NEXT                ; 2890  CD 3F 20
        beq  L2899                      ; 2893  F0 04
        bcs  L28BD                      ; 2895  B0 26
        bcc  L28BD                      ; 2897  90 24

L2899:
        lda  #$02                       ; 2899  A9 02
        cmp  NAME_LEN                   ; 289B  CD E6 1F
        beq  L28A4                      ; 289E  F0 04
        bcs  L28B9                      ; 28A0  B0 17
        bcc  L28B9                      ; 28A2  90 15

L28A4:
        ldy  #$00                       ; 28A4  A0 00

L28A6:
        lda  RW_IS_TEXT,y               ; 28A6  B9 94 1D
        cmp  NAME_TEXT,y                ; 28A9  D9 E7 1F
        beq  L28B2                      ; 28AC  F0 04
        bcs  L28B9                      ; 28AE  B0 09
        bcc  L28B9                      ; 28B0  90 07

L28B2:
        iny                             ; 28B2  C8
        cpy  #$02                       ; 28B3  C0 02
        bne  L28A6                      ; 28B5  D0 EF
        beq  L28BD                      ; 28B7  F0 04

L28B9:
        jsr  PIC_PARSE                  ; 28B9  20 B5 41
        rts                             ; 28BC  60

L28BD:
        jsr  TK_CLASSIFY                ; 28BD  20 2A 31
        rts                             ; 28C0  60

TK_SCAN:
        lda  #$51                       ; 28C1  A9 51
        cmp  TMP2A                      ; 28C3  C5 2A
        beq  L28CB                      ; 28C5  F0 04
        bcs  L28D1                      ; 28C7  B0 08
        bcc  L28D1                      ; 28C9  90 06

L28CB:
        lda  #$00                       ; 28CB  A9 00
        sta  TK_CLASS                   ; 28CD  8D 37 20
        rts                             ; 28D0  60

L28D1:
        lda  #$07                       ; 28D1  A9 07
        cmp  TMP2A                      ; 28D3  C5 2A
        beq  L28DE                      ; 28D5  F0 07
        bcs  L28DB                      ; 28D7  B0 02
        bcc  L28DB                      ; 28D9  90 00

L28DB:
        jmp  L29B5                      ; 28DB  4C B5 29

L28DE:
        ldy  #$00                       ; 28DE  A0 00

L28E0:
        lda  K_SLASH,y                  ; 28E0  B9 93 0F
        cmp  (PTR1),y                   ; 28E3  D1 FB
        beq  L28EB                      ; 28E5  F0 04
        bcs  L28F2                      ; 28E7  B0 09
        bcc  L28F2                      ; 28E9  90 07

L28EB:
        iny                             ; 28EB  C8
        cpy  #$01                       ; 28EC  C0 01
        bne  L28E0                      ; 28EE  D0 F0
        beq  L2906                      ; 28F0  F0 14

L28F2:
        ldy  #$00                       ; 28F2  A0 00

L28F4:
        lda  K_STAR,y                   ; 28F4  B9 94 0F
        cmp  (PTR1),y                   ; 28F7  D1 FB
        beq  L28FF                      ; 28F9  F0 04
        bcs  L290C                      ; 28FB  B0 0F
        bcc  L290C                      ; 28FD  90 0D

L28FF:
        iny                             ; 28FF  C8
        cpy  #$01                       ; 2900  C0 01
        bne  L28F4                      ; 2902  D0 F0
        beq  L2906                      ; 2904  F0 00

L2906:
        lda  #$03                       ; 2906  A9 03
        sta  TK_CLASS                   ; 2908  8D 37 20
        rts                             ; 290B  60

L290C:
        ldy  #$00                       ; 290C  A0 00

L290E:
        lda  K_CR,y                     ; 290E  B9 A5 0F
        cmp  (PTR1),y                   ; 2911  D1 FB
        beq  L2919                      ; 2913  F0 04
        bcs  L2920                      ; 2915  B0 09
        bcc  L2920                      ; 2917  90 07

L2919:
        iny                             ; 2919  C8
        cpy  #$01                       ; 291A  C0 01
        bne  L290E                      ; 291C  D0 F0
        beq  L28CB                      ; 291E  F0 AB

L2920:
        ldy  #$00                       ; 2920  A0 00

L2922:
        lda  K_MINUS,y                  ; 2922  B9 97 0F
        cmp  (PTR1),y                   ; 2925  D1 FB
        beq  L292D                      ; 2927  F0 04
        bcs  L2999                      ; 2929  B0 6E
        bcc  L2999                      ; 292B  90 6C

L292D:
        iny                             ; 292D  C8
        cpy  #$01                       ; 292E  C0 01
        bne  L2922                      ; 2930  D0 F0
        beq  L2934                      ; 2932  F0 00

L2934:
        inc  TMP2A                      ; 2934  E6 2A
        inc  TK_CLASS+1                 ; 2936  EE 38 20
        inc  PTR1                       ; 2939  E6 FB
        bne  L293F                      ; 293B  D0 02
        inc  PTR1H                      ; 293D  E6 FC

L293F:
        ldy  #$00                       ; 293F  A0 00

L2941:
        lda  K_SPACE,y                  ; 2941  B9 92 0F
        cmp  (PTR1),y                   ; 2944  D1 FB
        beq  L294C                      ; 2946  F0 04
        bcs  L2963                      ; 2948  B0 19
        bcc  L2963                      ; 294A  90 17

L294C:
        iny                             ; 294C  C8
        cpy  #$01                       ; 294D  C0 01
        bne  L2941                      ; 294F  D0 F0
        beq  L2953                      ; 2951  F0 00

L2953:
        lda  #$50                       ; 2953  A9 50
        cmp  TMP2A                      ; 2955  C5 2A
        beq  L295D                      ; 2957  F0 04
        bcs  L2934                      ; 2959  B0 D9
        bcc  L2934                      ; 295B  90 D7

L295D:
        lda  #$01                       ; 295D  A9 01
        sta  TK_CLASS                   ; 295F  8D 37 20
        rts                             ; 2962  60

L2963:
        ldy  #$00                       ; 2963  A0 00

L2965:
        lda  K_QUOTE,y                  ; 2965  B9 9E 0F
        cmp  (PTR1),y                   ; 2968  D1 FB
        beq  L2970                      ; 296A  F0 04
        bcs  L295D                      ; 296C  B0 EF
        bcc  L295D                      ; 296E  90 ED

L2970:
        iny                             ; 2970  C8
        cpy  #$01                       ; 2971  C0 01
        bne  L2965                      ; 2973  D0 F0
        beq  L2977                      ; 2975  F0 00

L2977:
        lda  #$50                       ; 2977  A9 50
        cmp  TMP2A                      ; 2979  C5 2A
        beq  L295D                      ; 297B  F0 E0
        bcs  L2981                      ; 297D  B0 02
        bcc  L2981                      ; 297F  90 00

L2981:
        lda  #$0C                       ; 2981  A9 0C
        cmp  TMP2A                      ; 2983  C5 2A
        beq  L298B                      ; 2985  F0 04
        bcs  L295D                      ; 2987  B0 D4
        bcc  L298B                      ; 2989  90 00

L298B:
        lda  #$02                       ; 298B  A9 02
        sta  TK_LIT_FLAG                ; 298D  8D 3D 20
        lda  TMP2A                      ; 2990  A5 2A
        sta  TK_WORD_COL                ; 2992  8D 39 20
        jsr  TK_SCAN_STRING             ; 2995  20 FC 2B
        rts                             ; 2998  60

L2999:
        ldy  #$00                       ; 2999  A0 00

L299B:
        lda  K_SPACE,y                  ; 299B  B9 92 0F
        cmp  (PTR1),y                   ; 299E  D1 FB
        beq  L29A6                      ; 29A0  F0 04
        bcs  L295D                      ; 29A2  B0 B9
        bcc  L295D                      ; 29A4  90 B7

L29A6:
        iny                             ; 29A6  C8
        cpy  #$01                       ; 29A7  C0 01
        bne  L299B                      ; 29A9  D0 F0
        beq  L29AD                      ; 29AB  F0 00

L29AD:
        inc  TMP2A                      ; 29AD  E6 2A
        inc  PTR1                       ; 29AF  E6 FB
        bne  L29B5                      ; 29B1  D0 02
        inc  PTR1H                      ; 29B3  E6 FC

L29B5:
        ldy  #$00                       ; 29B5  A0 00

L29B7:
        lda  K_SPACE,y                  ; 29B7  B9 92 0F
        cmp  (PTR1),y                   ; 29BA  D1 FB
        beq  L29C2                      ; 29BC  F0 04
        bcs  TK_SKIP_NOT_SPACE          ; 29BE  B0 09
        bcc  TK_SKIP_NOT_SPACE          ; 29C0  90 07

L29C2:
        iny                             ; 29C2  C8
        cpy  #$01                       ; 29C3  C0 01
        bne  L29B7                      ; 29C5  D0 F0
        beq  TK_SKIP_SPACE              ; 29C7  F0 14

TK_SKIP_NOT_SPACE:
        ldy  #$00                       ; 29C9  A0 00

L29CB:
        lda  K_CR,y                     ; 29CB  B9 A5 0F
        cmp  (PTR1),y                   ; 29CE  D1 FB
        beq  L29D6                      ; 29D0  F0 04
        bcs  L29F8                      ; 29D2  B0 24
        bcc  L29F8                      ; 29D4  90 22

L29D6:
        iny                             ; 29D6  C8
        cpy  #$01                       ; 29D7  C0 01
        bne  L29CB                      ; 29D9  D0 F0
        beq  L29F2                      ; 29DB  F0 15

TK_SKIP_SPACE:
        inc  TMP2A                      ; 29DD  E6 2A
        inc  TK_CLASS+1                 ; 29DF  EE 38 20
        inc  PTR1                       ; 29E2  E6 FB
        bne  L29E8                      ; 29E4  D0 02
        inc  PTR1H                      ; 29E6  E6 FC

L29E8:
        lda  #$51                       ; 29E8  A9 51
        cmp  TMP2A                      ; 29EA  C5 2A
        beq  L29F2                      ; 29EC  F0 04
        bcs  L29B5                      ; 29EE  B0 C5
        bcc  L29B5                      ; 29F0  90 C3

L29F2:
        lda  #$00                       ; 29F2  A9 00
        sta  TK_CLASS                   ; 29F4  8D 37 20
        rts                             ; 29F7  60

L29F8:
        lda  #$08                       ; 29F8  A9 08
        cmp  TMP2A                      ; 29FA  C5 2A
        beq  L2A0C                      ; 29FC  F0 0E
        bcs  L2A11                      ; 29FE  B0 11
        bcc  L2A02                      ; 2A00  90 00

L2A02:
        lda  #$0B                       ; 2A02  A9 0B
        cmp  TMP2A                      ; 2A04  C5 2A
        beq  L2A0C                      ; 2A06  F0 04
        bcs  L2A0C                      ; 2A08  B0 02
        bcc  L2A11                      ; 2A0A  90 05

L2A0C:
        lda  #$01                       ; 2A0C  A9 01
        sta  TK_AREA_A                  ; 2A0E  8D AD 1F

L2A11:
        lda  TMP2A                      ; 2A11  A5 2A
        sta  TK_WORD_COL                ; 2A13  8D 39 20

L2A16:
        ldy  #$00                       ; 2A16  A0 00

L2A18:
        lda  K_QUOTE,y                  ; 2A18  B9 9E 0F
        cmp  (PTR1),y                   ; 2A1B  D1 FB
        beq  L2A23                      ; 2A1D  F0 04
        bcs  L2A33                      ; 2A1F  B0 12
        bcc  L2A33                      ; 2A21  90 10

L2A23:
        iny                             ; 2A23  C8
        cpy  #$01                       ; 2A24  C0 01
        bne  L2A18                      ; 2A26  D0 F0
        beq  L2A2A                      ; 2A28  F0 00

L2A2A:
        lda  #$00                       ; 2A2A  A9 00
        sta  TK_LIT_FLAG                ; 2A2C  8D 3D 20
        jsr  TK_SCAN_STRING             ; 2A2F  20 FC 2B
        rts                             ; 2A32  60

L2A33:
        lda  #$01                       ; 2A33  A9 01
        cmp  TK_PIC_NEXT                ; 2A35  CD 3F 20
        beq  L2A91                      ; 2A38  F0 57
        bcs  L2A3E                      ; 2A3A  B0 02
        bcc  L2A3E                      ; 2A3C  90 00

L2A3E:
        ldy  #$00                       ; 2A3E  A0 00

L2A40:
        lda  K_PLUS,y                   ; 2A40  B9 96 0F
        cmp  (PTR1),y                   ; 2A43  D1 FB
        beq  L2A4B                      ; 2A45  F0 04
        bcs  L2A52                      ; 2A47  B0 09
        bcc  L2A52                      ; 2A49  90 07

L2A4B:
        iny                             ; 2A4B  C8
        cpy  #$01                       ; 2A4C  C0 01
        bne  L2A40                      ; 2A4E  D0 F0
        beq  L2A66                      ; 2A50  F0 14

L2A52:
        ldy  #$00                       ; 2A52  A0 00

L2A54:
        lda  K_MINUS,y                  ; 2A54  B9 97 0F
        cmp  (PTR1),y                   ; 2A57  D1 FB
        beq  L2A5F                      ; 2A59  F0 04
        bcs  L2A69                      ; 2A5B  B0 0C
        bcc  L2A69                      ; 2A5D  90 0A

L2A5F:
        iny                             ; 2A5F  C8
        cpy  #$01                       ; 2A60  C0 01
        bne  L2A54                      ; 2A62  D0 F0
        beq  L2A66                      ; 2A64  F0 00

L2A66:
        jmp  L2A94                      ; 2A66  4C 94 2A

L2A69:
        ldy  #$00                       ; 2A69  A0 00

L2A6B:
        lda  K_LPAREN,y                 ; 2A6B  B9 9A 0F
        cmp  (PTR1),y                   ; 2A6E  D1 FB
        beq  L2A76                      ; 2A70  F0 04
        bcs  L2A7D                      ; 2A72  B0 09
        bcc  L2A7D                      ; 2A74  90 07

L2A76:
        iny                             ; 2A76  C8
        cpy  #$01                       ; 2A77  C0 01
        bne  L2A6B                      ; 2A79  D0 F0
        beq  L2A94                      ; 2A7B  F0 17

L2A7D:
        ldy  #$00                       ; 2A7D  A0 00

L2A7F:
        lda  K_RPAREN,y                 ; 2A7F  B9 9B 0F
        cmp  (PTR1),y                   ; 2A82  D1 FB
        beq  L2A8A                      ; 2A84  F0 04
        bcs  L2AB0                      ; 2A86  B0 28
        bcc  L2AB0                      ; 2A88  90 26

L2A8A:
        iny                             ; 2A8A  C8
        cpy  #$01                       ; 2A8B  C0 01
        bne  L2A7F                      ; 2A8D  D0 F0
        beq  L2A94                      ; 2A8F  F0 03

L2A91:
        jmp  L2AB0                      ; 2A91  4C B0 2A

L2A94:
        ldy  #$00                       ; 2A94  A0 00

L2A96:
        lda  (PTR1),y                   ; 2A96  B1 FB
        sta  (PTR2),y                   ; 2A98  91 FD
        iny                             ; 2A9A  C8
        cpy  #$01                       ; 2A9B  C0 01
        bne  L2A96                      ; 2A9D  D0 F7
        inc  NAME_LEN                   ; 2A9F  EE E6 1F
        inc  TMP2A                      ; 2AA2  E6 2A
        inc  PTR1                       ; 2AA4  E6 FB
        bne  L2AAA                      ; 2AA6  D0 02
        inc  PTR1H                      ; 2AA8  E6 FC

L2AAA:
        lda  #$07                       ; 2AAA  A9 07
        sta  TK_CLASS                   ; 2AAC  8D 37 20
        rts                             ; 2AAF  60

L2AB0:
        ldy  #$00                       ; 2AB0  A0 00

L2AB2:
        lda  K_PERIOD,y                 ; 2AB2  B9 9C 0F
        cmp  (PTR1),y                   ; 2AB5  D1 FB
        beq  L2ABD                      ; 2AB7  F0 04
        bcs  L2B15                      ; 2AB9  B0 5A
        bcc  L2B15                      ; 2ABB  90 58

L2ABD:
        iny                             ; 2ABD  C8
        cpy  #$01                       ; 2ABE  C0 01
        bne  L2AB2                      ; 2AC0  D0 F0
        beq  L2AC4                      ; 2AC2  F0 00

L2AC4:
        lda  #$50                       ; 2AC4  A9 50
        cmp  TMP2A                      ; 2AC6  C5 2A
        beq  L2AFC                      ; 2AC8  F0 32
        bcs  L2ACE                      ; 2ACA  B0 02
        bcc  L2ACE                      ; 2ACC  90 00

L2ACE:
        inc  PTR1                       ; 2ACE  E6 FB
        bne  L2AD4                      ; 2AD0  D0 02
        inc  PTR1H                      ; 2AD2  E6 FC

L2AD4:
        ldy  #$00                       ; 2AD4  A0 00

L2AD6:
        lda  K_SPACE,y                  ; 2AD6  B9 92 0F
        cmp  (PTR1),y                   ; 2AD9  D1 FB
        beq  L2AE1                      ; 2ADB  F0 04
        bcs  L2AE8                      ; 2ADD  B0 09
        bcc  L2AE8                      ; 2ADF  90 07

L2AE1:
        iny                             ; 2AE1  C8
        cpy  #$01                       ; 2AE2  C0 01
        bne  L2AD6                      ; 2AE4  D0 F0
        beq  L2AFC                      ; 2AE6  F0 14

L2AE8:
        ldy  #$00                       ; 2AE8  A0 00

L2AEA:
        lda  K_CR,y                     ; 2AEA  B9 A5 0F
        cmp  (PTR1),y                   ; 2AED  D1 FB
        beq  L2AF5                      ; 2AEF  F0 04
        bcs  L2B0D                      ; 2AF1  B0 1A
        bcc  L2B0D                      ; 2AF3  90 18

L2AF5:
        iny                             ; 2AF5  C8
        cpy  #$01                       ; 2AF6  C0 01
        bne  L2AEA                      ; 2AF8  D0 F0
        beq  L2AFC                      ; 2AFA  F0 00

L2AFC:
        inc  TMP2A                      ; 2AFC  E6 2A
        lda  #$06                       ; 2AFE  A9 06
        sta  TK_CLASS                   ; 2B00  8D 37 20
        lda  K_PERIOD                   ; 2B03  AD 9C 0F
        sta  NAME_TEXT                  ; 2B06  8D E7 1F
        inc  NAME_LEN                   ; 2B09  EE E6 1F
        rts                             ; 2B0C  60

L2B0D:
        lda  PTR1                       ; 2B0D  A5 FB
        bne  L2B13                      ; 2B0F  D0 02
        dec  PTR1H                      ; 2B11  C6 FC

L2B13:
        dec  PTR1                       ; 2B13  C6 FB

L2B15:
        ldy  #$00                       ; 2B15  A0 00

L2B17:
        lda  (PTR1),y                   ; 2B17  B1 FB
        sta  (PTR2),y                   ; 2B19  91 FD
        iny                             ; 2B1B  C8
        cpy  #$01                       ; 2B1C  C0 01
        bne  L2B17                      ; 2B1E  D0 F7
        inc  PTR2                       ; 2B20  E6 FD
        bne  L2B26                      ; 2B22  D0 02
        inc  PTR2H                      ; 2B24  E6 FE

L2B26:
        inc  PTR1                       ; 2B26  E6 FB
        bne  L2B2C                      ; 2B28  D0 02
        inc  PTR1H                      ; 2B2A  E6 FC

L2B2C:
        inc  TMP2A                      ; 2B2C  E6 2A
        inc  NAME_LEN                   ; 2B2E  EE E6 1F
        lda  #$51                       ; 2B31  A9 51
        cmp  TMP2A                      ; 2B33  C5 2A
        beq  L2B3B                      ; 2B35  F0 04
        bcs  L2B3E                      ; 2B37  B0 05
        bcc  L2B3E                      ; 2B39  90 03

L2B3B:
        jmp  TK_WORD_END                ; 2B3B  4C F6 2B

L2B3E:
        ldy  #$00                       ; 2B3E  A0 00

L2B40:
        lda  K_SPACE,y                  ; 2B40  B9 92 0F
        cmp  (PTR1),y                   ; 2B43  D1 FB
        beq  L2B4B                      ; 2B45  F0 04
        bcs  L2B52                      ; 2B47  B0 09
        bcc  L2B52                      ; 2B49  90 07

L2B4B:
        iny                             ; 2B4B  C8
        cpy  #$01                       ; 2B4C  C0 01
        bne  L2B40                      ; 2B4E  D0 F0
        beq  L2B3B                      ; 2B50  F0 E9

L2B52:
        ldy  #$00                       ; 2B52  A0 00

L2B54:
        lda  K_CR,y                     ; 2B54  B9 A5 0F
        cmp  (PTR1),y                   ; 2B57  D1 FB
        beq  L2B5F                      ; 2B59  F0 04
        bcs  L2B69                      ; 2B5B  B0 0C
        bcc  L2B69                      ; 2B5D  90 0A

L2B5F:
        iny                             ; 2B5F  C8
        cpy  #$01                       ; 2B60  C0 01
        bne  L2B54                      ; 2B62  D0 F0
        beq  L2B3B                      ; 2B64  F0 D5
        jmp  TK_WORD_END                ; 2B66  4C F6 2B

L2B69:
        lda  #$01                       ; 2B69  A9 01
        cmp  TK_PIC_NEXT                ; 2B6B  CD 3F 20
        beq  TK_WORD_PERIOD             ; 2B6E  F0 2C
        bcs  L2B74                      ; 2B70  B0 02
        bcc  L2B74                      ; 2B72  90 00

L2B74:
        ldy  #$00                       ; 2B74  A0 00

L2B76:
        lda  K_LPAREN,y                 ; 2B76  B9 9A 0F
        cmp  (PTR1),y                   ; 2B79  D1 FB
        beq  L2B81                      ; 2B7B  F0 04
        bcs  L2B88                      ; 2B7D  B0 09
        bcc  L2B88                      ; 2B7F  90 07

L2B81:
        iny                             ; 2B81  C8
        cpy  #$01                       ; 2B82  C0 01
        bne  L2B76                      ; 2B84  D0 F0
        beq  L2BB0                      ; 2B86  F0 28

L2B88:
        ldy  #$00                       ; 2B88  A0 00

L2B8A:
        lda  K_RPAREN,y                 ; 2B8A  B9 9B 0F
        cmp  (PTR1),y                   ; 2B8D  D1 FB
        beq  L2B95                      ; 2B8F  F0 04
        bcs  TK_WORD_PERIOD             ; 2B91  B0 09
        bcc  TK_WORD_PERIOD             ; 2B93  90 07

L2B95:
        iny                             ; 2B95  C8
        cpy  #$01                       ; 2B96  C0 01
        bne  L2B8A                      ; 2B98  D0 F0
        beq  L2BB0                      ; 2B9A  F0 14

TK_WORD_PERIOD:
        ldy  #$00                       ; 2B9C  A0 00

L2B9E:
        lda  K_PERIOD,y                 ; 2B9E  B9 9C 0F
        cmp  (PTR1),y                   ; 2BA1  D1 FB
        beq  L2BA9                      ; 2BA3  F0 04
        bcs  L2BF3                      ; 2BA5  B0 4C
        bcc  L2BF3                      ; 2BA7  90 4A

L2BA9:
        iny                             ; 2BA9  C8
        cpy  #$01                       ; 2BAA  C0 01
        bne  L2B9E                      ; 2BAC  D0 F0
        beq  L2BB3                      ; 2BAE  F0 03

L2BB0:
        jmp  TK_WORD_END                ; 2BB0  4C F6 2B

L2BB3:
        lda  #$50                       ; 2BB3  A9 50
        cmp  TMP2A                      ; 2BB5  C5 2A
        beq  TK_WORD_END                ; 2BB7  F0 3D
        bcs  L2BBD                      ; 2BB9  B0 02
        bcc  L2BBD                      ; 2BBB  90 00

L2BBD:
        inc  PTR1                       ; 2BBD  E6 FB
        bne  L2BC3                      ; 2BBF  D0 02
        inc  PTR1H                      ; 2BC1  E6 FC

L2BC3:
        ldy  #$00                       ; 2BC3  A0 00

L2BC5:
        lda  K_SPACE,y                  ; 2BC5  B9 92 0F
        cmp  (PTR1),y                   ; 2BC8  D1 FB
        beq  L2BD0                      ; 2BCA  F0 04
        bcs  L2BD7                      ; 2BCC  B0 09
        bcc  L2BD7                      ; 2BCE  90 07

L2BD0:
        iny                             ; 2BD0  C8
        cpy  #$01                       ; 2BD1  C0 01
        bne  L2BC5                      ; 2BD3  D0 F0
        beq  TK_WORD_END                ; 2BD5  F0 1F

L2BD7:
        ldy  #$00                       ; 2BD7  A0 00

L2BD9:
        lda  K_CR,y                     ; 2BD9  B9 A5 0F
        cmp  (PTR1),y                   ; 2BDC  D1 FB
        beq  L2BE4                      ; 2BDE  F0 04
        bcs  L2BEB                      ; 2BE0  B0 09
        bcc  L2BEB                      ; 2BE2  90 07

L2BE4:
        iny                             ; 2BE4  C8
        cpy  #$01                       ; 2BE5  C0 01
        bne  L2BD9                      ; 2BE7  D0 F0
        beq  TK_WORD_END                ; 2BE9  F0 0B

L2BEB:
        lda  PTR1                       ; 2BEB  A5 FB
        bne  L2BF1                      ; 2BED  D0 02
        dec  PTR1H                      ; 2BEF  C6 FC

L2BF1:
        dec  PTR1                       ; 2BF1  C6 FB

L2BF3:
        jmp  L2B15                      ; 2BF3  4C 15 2B

TK_WORD_END:
        lda  #$01                       ; 2BF6  A9 01
        sta  TK_EOL                     ; 2BF8  8D 3A 20
        rts                             ; 2BFB  60

TK_SCAN_STRING:
        lda  #$04                       ; 2BFC  A9 04
        sta  TK_CLASS                   ; 2BFE  8D 37 20

L2C01:
        ldy  #$00                       ; 2C01  A0 00

L2C03:
        lda  (PTR1),y                   ; 2C03  B1 FB
        sta  (PTR2),y                   ; 2C05  91 FD
        iny                             ; 2C07  C8
        cpy  #$01                       ; 2C08  C0 01
        bne  L2C03                      ; 2C0A  D0 F7
        inc  NAME_LEN                   ; 2C0C  EE E6 1F
        inc  PTR2                       ; 2C0F  E6 FD
        bne  L2C15                      ; 2C11  D0 02
        inc  PTR2H                      ; 2C13  E6 FE

L2C15:
        lda  #$50                       ; 2C15  A9 50
        cmp  TMP2A                      ; 2C17  C5 2A
        beq  L2C58                      ; 2C19  F0 3D
        bcs  L2C1F                      ; 2C1B  B0 02
        bcc  L2C1F                      ; 2C1D  90 00

L2C1F:
        inc  TMP2A                      ; 2C1F  E6 2A
        inc  PTR1                       ; 2C21  E6 FB
        bne  L2C27                      ; 2C23  D0 02
        inc  PTR1H                      ; 2C25  E6 FC

L2C27:
        ldy  #$00                       ; 2C27  A0 00

L2C29:
        lda  K_QUOTE,y                  ; 2C29  B9 9E 0F
        cmp  (PTR1),y                   ; 2C2C  D1 FB
        beq  L2C34                      ; 2C2E  F0 04
        bcs  L2C3B                      ; 2C30  B0 09
        bcc  L2C3B                      ; 2C32  90 07

L2C34:
        iny                             ; 2C34  C8
        cpy  #$01                       ; 2C35  C0 01
        bne  L2C29                      ; 2C37  D0 F0
        beq  L2C61                      ; 2C39  F0 26

L2C3B:
        ldy  #$00                       ; 2C3B  A0 00

L2C3D:
        lda  K_CR,y                     ; 2C3D  B9 A5 0F
        cmp  (PTR1),y                   ; 2C40  D1 FB
        beq  L2C48                      ; 2C42  F0 04
        bcs  L2C52                      ; 2C44  B0 0C
        bcc  L2C52                      ; 2C46  90 0A

L2C48:
        iny                             ; 2C48  C8
        cpy  #$01                       ; 2C49  C0 01
        bne  L2C3D                      ; 2C4B  D0 F0
        beq  L2C4F                      ; 2C4D  F0 00

L2C4F:
        jmp  L2CEA                      ; 2C4F  4C EA 2C

L2C52:
        inc  TK_LIT_LEN                 ; 2C52  EE 3E 20
        jmp  L2C01                      ; 2C55  4C 01 2C

L2C58:
        inc  TMP2A                      ; 2C58  E6 2A
        inc  PTR1                       ; 2C5A  E6 FB
        bne  L2C60                      ; 2C5C  D0 02
        inc  PTR1H                      ; 2C5E  E6 FC

L2C60:
        rts                             ; 2C60  60

L2C61:
        lda  #$50                       ; 2C61  A9 50
        cmp  TMP2A                      ; 2C63  C5 2A
        beq  L2C6B                      ; 2C65  F0 04
        bcs  L2C6E                      ; 2C67  B0 05
        bcc  L2C6E                      ; 2C69  90 03

L2C6B:
        jmp  L2D17                      ; 2C6B  4C 17 2D

L2C6E:
        inc  TMP2A                      ; 2C6E  E6 2A
        inc  PTR1                       ; 2C70  E6 FB
        bne  L2C76                      ; 2C72  D0 02
        inc  PTR1H                      ; 2C74  E6 FC

L2C76:
        ldy  #$00                       ; 2C76  A0 00

L2C78:
        lda  K_QUOTE,y                  ; 2C78  B9 9E 0F
        cmp  (PTR1),y                   ; 2C7B  D1 FB
        beq  L2C83                      ; 2C7D  F0 04
        bcs  L2C8A                      ; 2C7F  B0 09
        bcc  L2C8A                      ; 2C81  90 07

L2C83:
        iny                             ; 2C83  C8
        cpy  #$01                       ; 2C84  C0 01
        bne  L2C78                      ; 2C86  D0 F0
        beq  L2C52                      ; 2C88  F0 C8

L2C8A:
        ldy  #$00                       ; 2C8A  A0 00

L2C8C:
        lda  K_SPACE,y                  ; 2C8C  B9 92 0F
        cmp  (PTR1),y                   ; 2C8F  D1 FB
        beq  L2C97                      ; 2C91  F0 04
        bcs  L2C9E                      ; 2C93  B0 09
        bcc  L2C9E                      ; 2C95  90 07

L2C97:
        iny                             ; 2C97  C8
        cpy  #$01                       ; 2C98  C0 01
        bne  L2C8C                      ; 2C9A  D0 F0
        beq  TK_STRING_END              ; 2C9C  F0 2E

L2C9E:
        ldy  #$00                       ; 2C9E  A0 00

L2CA0:
        lda  K_PERIOD,y                 ; 2CA0  B9 9C 0F
        cmp  (PTR1),y                   ; 2CA3  D1 FB
        beq  L2CAB                      ; 2CA5  F0 04
        bcs  L2CB2                      ; 2CA7  B0 09
        bcc  L2CB2                      ; 2CA9  90 07

L2CAB:
        iny                             ; 2CAB  C8
        cpy  #$01                       ; 2CAC  C0 01
        bne  L2CA0                      ; 2CAE  D0 F0
        beq  TK_STRING_END              ; 2CB0  F0 1A

L2CB2:
        ldy  #$00                       ; 2CB2  A0 00

L2CB4:
        lda  K_CR,y                     ; 2CB4  B9 A5 0F
        cmp  (PTR1),y                   ; 2CB7  D1 FB
        beq  L2CBF                      ; 2CB9  F0 04
        bcs  TK_STRING_BAD              ; 2CBB  B0 09
        bcc  TK_STRING_BAD              ; 2CBD  90 07

L2CBF:
        iny                             ; 2CBF  C8
        cpy  #$01                       ; 2CC0  C0 01
        bne  L2CB4                      ; 2CC2  D0 F0
        beq  TK_STRING_END              ; 2CC4  F0 06

TK_STRING_BAD:
        lda  #$01                       ; 2CC6  A9 01
        sta  TK_CLASS                   ; 2CC8  8D 37 20
        rts                             ; 2CCB  60

TK_STRING_END:
        dec  TMP2A                      ; 2CCC  C6 2A
        lda  PTR1                       ; 2CCE  A5 FB
        bne  L2CD4                      ; 2CD0  D0 02
        dec  PTR1H                      ; 2CD2  C6 FC

L2CD4:
        dec  PTR1                       ; 2CD4  C6 FB

L2CD6:
        ldy  #$00                       ; 2CD6  A0 00

L2CD8:
        lda  (PTR1),y                   ; 2CD8  B1 FB
        sta  (PTR2),y                   ; 2CDA  91 FD
        iny                             ; 2CDC  C8
        cpy  #$01                       ; 2CDD  C0 01
        bne  L2CD8                      ; 2CDF  D0 F7
        inc  NAME_LEN                   ; 2CE1  EE E6 1F
        inc  TK_LIT_FLAG                ; 2CE4  EE 3D 20

L2CE7:
        jmp  L2C58                      ; 2CE7  4C 58 2C

L2CEA:
        ldy  #$00                       ; 2CEA  A0 00

L2CEC:
        lda  K_SPACE,y                  ; 2CEC  B9 92 0F
        sta  (PTR2),y                   ; 2CEF  91 FD
        iny                             ; 2CF1  C8
        cpy  #$01                       ; 2CF2  C0 01
        bne  L2CEC                      ; 2CF4  D0 F6
        inc  NAME_LEN                   ; 2CF6  EE E6 1F
        inc  PTR2                       ; 2CF9  E6 FD
        bne  L2CFF                      ; 2CFB  D0 02
        inc  PTR2H                      ; 2CFD  E6 FE

L2CFF:
        inc  TK_LIT_LEN                 ; 2CFF  EE 3E 20
        lda  #$50                       ; 2D02  A9 50
        cmp  TMP2A                      ; 2D04  C5 2A
        beq  L2CE7                      ; 2D06  F0 DF
        bcs  L2D0C                      ; 2D08  B0 02
        bcc  L2D0C                      ; 2D0A  90 00

L2D0C:
        inc  TMP2A                      ; 2D0C  E6 2A
        inc  PTR1                       ; 2D0E  E6 FB
        bne  L2D14                      ; 2D10  D0 02
        inc  PTR1H                      ; 2D12  E6 FC

L2D14:
        jmp  L2CEA                      ; 2D14  4C EA 2C

L2D17:
        lda  #$00                       ; 2D17  A9 00
        cmp  TK_LIT_LEN                 ; 2D19  CD 3E 20
        beq  L2D22                      ; 2D1C  F0 04
        bcs  L2CD6                      ; 2D1E  B0 B6
        bcc  L2CD6                      ; 2D20  90 B4

L2D22:
        inc  TK_LIT_LEN                 ; 2D22  EE 3E 20
        jmp  L2CD6                      ; 2D25  4C D6 2C

; ----------------------------------------------------------------------
;  TK_LINE_START: tokenise INBUF into LINE_BODY.
;    In : INBUF (columns 1-80), LINE_HDR = 02, LINE_NUM set.
;         Program header ($6500-$651F) and symbol table (PH_TAB_START).
;    Out: LINE_BODY / LINE_BODY_LEN; LINE_HDR = 01 (comment) or 06 (error,
;         "**INVALID ENTRY" already printed); new symbol entries below
;         PH_TAB_START; TK_PARA_ENTRY.  A paragraph entry is given the
;         address PH_SRC_END, i.e. where LN_APPEND will put this line.
;    Returns with RTS from TK_C0_EOL / TK_C1_ERROR / TK_C3_COMMENT.
; ----------------------------------------------------------------------
TK_LINE_START:
        lda  K_WORD_0                   ; 2D28  AD 0F 17
        sta  TK_PARA_ENTRY              ; 2D2B  8D F5 36
        lda  K_WORD_0+1                 ; 2D2E  AD 10 17
        sta  D36F6                      ; 2D31  8D F6 36
        lda  #$00                       ; 2D34  A9 00
        sta  TK_NOT_FIRST               ; 2D36  8D 94 2D
        lda  #$00                       ; 2D39  A9 00
        sta  LINE_BODY_LEN              ; 2D3B  8D 07 17
        lda  #$00                       ; 2D3E  A9 00
        sta  TK_PIC_NEXT                ; 2D40  8D 3F 20
        lda  #$07                       ; 2D43  A9 07
        sta  TK_COLUMN                  ; 2D45  8D E5 1F

; ----------------------------------------------------------------------
;  TK_NEXT_WORD: tokeniser main loop.  Scan one word and dispatch on its
;  class through TK_CLASS_TABLE; each handler appends to LINE_BODY and
;  jumps back here.
; ----------------------------------------------------------------------
TK_NEXT_WORD:
        ldy  #$00                       ; 2D48  A0 00
        lda  #$00                       ; 2D4A  A9 00

L2D4C:
        sta  TK_ENTRY,y                 ; 2D4C  99 5D 1F
        iny                             ; 2D4F  C8
        cpy  #$51                       ; 2D50  C0 51
        bne  L2D4C                      ; 2D52  D0 F8
        jsr  TK_SCAN_WORD               ; 2D54  20 35 28
        lda  #<TK_CLASS_TABLE           ; 2D57  A9 82
        sta  PTR1                       ; 2D59  85 FB
        lda  #>TK_CLASS_TABLE           ; 2D5B  A9 2D
        sta  PTR1H                      ; 2D5D  85 FC
        lda  #$02                       ; 2D5F  A9 02
        sta  RESULT                     ; 2D61  85 28

L2D63:
        clc                             ; 2D63  18
        lda  TK_CLASS                   ; 2D64  AD 37 20
        adc  PTR1                       ; 2D67  65 FB
        sta  PTR1                       ; 2D69  85 FB
        bcc  L2D6F                      ; 2D6B  90 02
        inc  PTR1H                      ; 2D6D  E6 FC

L2D6F:
        dec  RESULT                     ; 2D6F  C6 28
        bne  L2D63                      ; 2D71  D0 F0
        ldy  #$00                       ; 2D73  A0 00

L2D75:
        lda  (PTR1),y                   ; 2D75  B1 FB
        sta  a:PTR2,y                   ; 2D77  99 FD 00
        iny                             ; 2D7A  C8
        cpy  #$02                       ; 2D7B  C0 02
        bne  L2D75                      ; 2D7D  D0 F6
        jmp  (PTR2)                     ; 2D7F  6C FD 00

; Tokeniser word-class dispatch table, indexed by TK_CLASS (0..8).
; (Not the editor command table - that is ED_KEYWORDS.)
TK_CLASS_TABLE:
        .word TK_C0_EOL                 ; 2D82
        .word TK_C1_ERROR               ; 2D84
        .word TK_C2_NUMBER              ; 2D86
        .word TK_C3_COMMENT             ; 2D88
        .word TK_C4_STRING              ; 2D8A
        .word TK_C5_PICTURE             ; 2D8C
        .word TK_C6_PERIOD              ; 2D8E
        .word TK_C7_SPECIAL             ; 2D90
        .word TK_C8_WORD                ; 2D92

; 1 once the line has produced a token (77/01 must come first)
TK_NOT_FIRST:
        .byte $4C                       ; 2D94

TK_C0_EOL:
        lda  #$01                       ; 2D95  A9 01
        cmp  TK_PIC_NEXT                ; 2D97  CD 3F 20
        beq  TK_C1_ERROR                ; 2D9A  F0 05
        bcs  L2DA0                      ; 2D9C  B0 02
        bcc  L2DA0                      ; 2D9E  90 00

L2DA0:
        rts                             ; 2DA0  60

TK_C1_ERROR:
        jsr  ED_INVALID_ENTRY           ; 2DA1  20 F7 24
        lda  #$00                       ; 2DA4  A9 00
        sta  LINE_BODY_LEN              ; 2DA6  8D 07 17
        lda  #$06                       ; 2DA9  A9 06
        sta  LINE_HDR                   ; 2DAB  8D 9D 16
        rts                             ; 2DAE  60

; TK_C2_NUMBER: numeric literal.  In Area A "77" -> token $08 and
; "01" -> token $09.  Anything else becomes a $13 literal entry
; {13, int digits, frac digits, len, text} referenced as $0A <ptr>.
TK_C2_NUMBER:
        lda  #$01                       ; 2DAF  A9 01
        cmp  TK_AREA_A                  ; 2DB1  CD AD 1F
        beq  L2DBA                      ; 2DB4  F0 04
        bcs  L2E17                      ; 2DB6  B0 5F
        bcc  L2E17                      ; 2DB8  90 5D

L2DBA:
        lda  #$02                       ; 2DBA  A9 02
        cmp  NAME_LEN                   ; 2DBC  CD E6 1F
        beq  L2DC5                      ; 2DBF  F0 04
        bcs  L2DFA                      ; 2DC1  B0 37
        bcc  L2DFA                      ; 2DC3  90 35

L2DC5:
        lda  #$01                       ; 2DC5  A9 01
        cmp  TK_NOT_FIRST               ; 2DC7  CD 94 2D
        beq  L2DFA                      ; 2DCA  F0 2E
        bcs  L2DD0                      ; 2DCC  B0 02
        bcc  L2DD0                      ; 2DCE  90 00

L2DD0:
        ldy  #$00                       ; 2DD0  A0 00

L2DD2:
        lda  K_SEVEN,y                  ; 2DD2  B9 AA 0F
        cmp  NAME_TEXT,y                ; 2DD5  D9 E7 1F
        beq  L2DDE                      ; 2DD8  F0 04
        bcs  L2DE5                      ; 2DDA  B0 09
        bcc  L2DFA                      ; 2DDC  90 1C

L2DDE:
        iny                             ; 2DDE  C8
        cpy  #$02                       ; 2DDF  C0 02
        bne  L2DD2                      ; 2DE1  D0 EF
        beq  L2DFD                      ; 2DE3  F0 18

L2DE5:
        ldy  #$00                       ; 2DE5  A0 00

L2DE7:
        lda  K_ZERO2,y                  ; 2DE7  B9 AC 0F
        cmp  NAME_TEXT,y                ; 2DEA  D9 E7 1F
        beq  L2DF3                      ; 2DED  F0 04
        bcs  L2DFA                      ; 2DEF  B0 09
        bcc  L2DFA                      ; 2DF1  90 07

L2DF3:
        iny                             ; 2DF3  C8
        cpy  #$02                       ; 2DF4  C0 02
        bne  L2DE7                      ; 2DF6  D0 EF
        beq  L2E0A                      ; 2DF8  F0 10

L2DFA:
        jmp  TK_C1_ERROR                ; 2DFA  4C A1 2D

L2DFD:
        lda  #$08                       ; 2DFD  A9 08
        sta  NAME_TEXT                  ; 2DFF  8D E7 1F
        lda  #$01                       ; 2E02  A9 01
        sta  TK_NOT_FIRST               ; 2E04  8D 94 2D
        jmp  TK_EMIT_BYTE               ; 2E07  4C F8 2E

L2E0A:
        lda  #$09                       ; 2E0A  A9 09
        sta  NAME_TEXT                  ; 2E0C  8D E7 1F
        lda  #$01                       ; 2E0F  A9 01
        sta  TK_NOT_FIRST               ; 2E11  8D 94 2D
        jmp  TK_EMIT_BYTE               ; 2E14  4C F8 2E

L2E17:
        jsr  SYM_FIND                   ; 2E17  20 5F 35
        lda  #$01                       ; 2E1A  A9 01
        cmp  RESULT                     ; 2E1C  C5 28
        beq  L2E24                      ; 2E1E  F0 04
        bcs  L2E2A                      ; 2E20  B0 08
        bcc  L2E2A                      ; 2E22  90 06

L2E24:
        jsr  TK_EMIT_REF                ; 2E24  20 14 35
        jmp  L2E72                      ; 2E27  4C 72 2E

L2E2A:
        lda  #<TK_ENTRY                 ; 2E2A  A9 5D
        sta  PTR1                       ; 2E2C  85 FB
        lda  #>TK_ENTRY                 ; 2E2E  A9 1F
        sta  PTR1H                      ; 2E30  85 FC
        lda  #$13                       ; 2E32  A9 13
        sta  RESULT                     ; 2E34  85 28
        ldy  #$00                       ; 2E36  A0 00

L2E38:
        lda  a:RESULT,y                 ; 2E38  B9 28 00
        sta  (PTR1),y                   ; 2E3B  91 FB
        iny                             ; 2E3D  C8
        cpy  #$01                       ; 2E3E  C0 01
        bne  L2E38                      ; 2E40  D0 F6
        inc  PTR1                       ; 2E42  E6 FB
        bne  L2E48                      ; 2E44  D0 02
        inc  PTR1H                      ; 2E46  E6 FC

L2E48:
        ldy  #$00                       ; 2E48  A0 00

L2E4A:
        lda  TK_INT_DIGITS,y            ; 2E4A  B9 3B 20
        sta  (PTR1),y                   ; 2E4D  91 FB
        iny                             ; 2E4F  C8
        cpy  #$01                       ; 2E50  C0 01
        bne  L2E4A                      ; 2E52  D0 F6
        inc  PTR1                       ; 2E54  E6 FB
        bne  L2E5A                      ; 2E56  D0 02
        inc  PTR1H                      ; 2E58  E6 FC

L2E5A:
        ldy  #$00                       ; 2E5A  A0 00

L2E5C:
        lda  TK_FRAC_DIGITS,y           ; 2E5C  B9 3C 20
        sta  (PTR1),y                   ; 2E5F  91 FB
        iny                             ; 2E61  C8
        cpy  #$01                       ; 2E62  C0 01
        bne  L2E5C                      ; 2E64  D0 F6
        inc  PTR1                       ; 2E66  E6 FB
        bne  L2E6C                      ; 2E68  D0 02
        inc  PTR1H                      ; 2E6A  E6 FC

L2E6C:
        jsr  SYM_ADD                    ; 2E6C  20 B0 34
        jsr  TK_EMIT_REF                ; 2E6F  20 14 35

L2E72:
        lda  #$00                       ; 2E72  A9 00
        sta  TK_PIC_NEXT                ; 2E74  8D 3F 20
        jmp  TK_NEXT_WORD               ; 2E77  4C 48 2D

; TK_C4_STRING: quoted literal -> $03 entry {03, flag, content len, len,
; "text"} (quotes included), referenced as $0A <ptr>.
TK_C4_STRING:
        lda  #$01                       ; 2E7A  A9 01
        cmp  TK_AREA_A                  ; 2E7C  CD AD 1F
        beq  L2E85                      ; 2E7F  F0 04
        bcs  L2E88                      ; 2E81  B0 05
        bcc  L2E88                      ; 2E83  90 03

L2E85:
        jmp  TK_C1_ERROR                ; 2E85  4C A1 2D

L2E88:
        lda  #$01                       ; 2E88  A9 01
        sta  TK_NOT_FIRST               ; 2E8A  8D 94 2D
        jsr  SYM_FIND                   ; 2E8D  20 5F 35
        lda  #$01                       ; 2E90  A9 01
        cmp  RESULT                     ; 2E92  C5 28
        beq  L2EC1                      ; 2E94  F0 2B
        bcs  L2E9A                      ; 2E96  B0 02
        bcc  L2E9A                      ; 2E98  90 00

L2E9A:
        lda  #$03                       ; 2E9A  A9 03
        sta  TK_ENTRY                   ; 2E9C  8D 5D 1F
        lda  TK_LIT_FLAG                ; 2E9F  AD 3D 20
        sta  TK_ENTRY+1                 ; 2EA2  8D 5E 1F
        lda  TK_LIT_LEN                 ; 2EA5  AD 3E 20
        sta  TK_ENTRY+2                 ; 2EA8  8D 5F 1F
        lda  #<TK_ENTRY                 ; 2EAB  A9 5D
        sta  PTR1                       ; 2EAD  85 FB
        lda  #>TK_ENTRY                 ; 2EAF  A9 1F
        sta  PTR1H                      ; 2EB1  85 FC
        clc                             ; 2EB3  18
        lda  #$03                       ; 2EB4  A9 03
        adc  PTR1                       ; 2EB6  65 FB
        sta  PTR1                       ; 2EB8  85 FB
        bcc  L2EBE                      ; 2EBA  90 02
        inc  PTR1H                      ; 2EBC  E6 FC

L2EBE:
        jsr  SYM_ADD                    ; 2EBE  20 B0 34

L2EC1:
        jsr  TK_EMIT_REF                ; 2EC1  20 14 35
        lda  #$00                       ; 2EC4  A9 00
        sta  TK_PIC_NEXT                ; 2EC6  8D 3F 20
        jmp  TK_NEXT_WORD               ; 2EC9  4C 48 2D

; TK_C6_PERIOD: emit $11
TK_C6_PERIOD:
        lda  #$11                       ; 2ECC  A9 11
        sta  NAME_TEXT                  ; 2ECE  8D E7 1F
        lda  #$01                       ; 2ED1  A9 01
        cmp  TK_AREA_A                  ; 2ED3  CD AD 1F
        beq  L2EDC                      ; 2ED6  F0 04
        bcs  TK_EMIT_BYTE               ; 2ED8  B0 1E
        bcc  TK_EMIT_BYTE               ; 2EDA  90 1C

L2EDC:
        lda  #$01                       ; 2EDC  A9 01
        cmp  TK_NOT_FIRST               ; 2EDE  CD 94 2D
        beq  TK_EMIT_BYTE               ; 2EE1  F0 15
        bcs  L2EE7                      ; 2EE3  B0 02
        bcc  L2EE7                      ; 2EE5  90 00

L2EE7:
        jmp  TK_C1_ERROR                ; 2EE7  4C A1 2D

; TK_C7_SPECIAL: emit the character itself ( + - ( ) )
TK_C7_SPECIAL:
        lda  #$01                       ; 2EEA  A9 01
        cmp  TK_AREA_A                  ; 2EEC  CD AD 1F
        beq  L2EF5                      ; 2EEF  F0 04
        bcs  TK_EMIT_BYTE               ; 2EF1  B0 05
        bcc  TK_EMIT_BYTE               ; 2EF3  90 03

L2EF5:
        jmp  TK_C1_ERROR                ; 2EF5  4C A1 2D

; TK_EMIT_BYTE: append NAME_TEXT[0] to LINE_BODY, then reserve operand
; slots that COSYNP fills in later:
;    IF, ELSE, ERROR, END, INVALID: 4 bytes FF     GO: 2 bytes FF
; A word after IS sets/clears TK_PIC_NEXT handling; PIC sets TK_PIC_NEXT.
TK_EMIT_BYTE:
        lda  #<LINE_BODY                ; 2EF8  A9 A3
        sta  PTR2                       ; 2EFA  85 FD
        lda  #>LINE_BODY                ; 2EFC  A9 16
        sta  PTR2H                      ; 2EFE  85 FE
        clc                             ; 2F00  18
        lda  LINE_BODY_LEN              ; 2F01  AD 07 17
        adc  PTR2                       ; 2F04  65 FD
        sta  PTR2                       ; 2F06  85 FD
        bcc  L2F0C                      ; 2F08  90 02
        inc  PTR2H                      ; 2F0A  E6 FE

L2F0C:
        jsr  TK_INDENT                  ; 2F0C  20 B9 38
        ldy  #$00                       ; 2F0F  A0 00

L2F11:
        lda  NAME_TEXT,y                ; 2F11  B9 E7 1F
        sta  (PTR2),y                   ; 2F14  91 FD
        iny                             ; 2F16  C8
        cpy  #$01                       ; 2F17  C0 01
        bne  L2F11                      ; 2F19  D0 F6
        inc  LINE_BODY_LEN              ; 2F1B  EE 07 17
        inc  PTR2                       ; 2F1E  E6 FD
        bne  L2F24                      ; 2F20  D0 02
        inc  PTR2H                      ; 2F22  E6 FE

L2F24:
        lda  RW_IS                      ; 2F24  AD 93 1D
        cmp  TK_CLASS                   ; 2F27  CD 37 20
        beq  L2F35                      ; 2F2A  F0 09
        bcs  L2F30                      ; 2F2C  B0 02
        bcc  L2F30                      ; 2F2E  90 00

L2F30:
        lda  #$00                       ; 2F30  A9 00
        sta  TK_PIC_NEXT                ; 2F32  8D 3F 20

L2F35:
        lda  TK_CLASS                   ; 2F35  AD 37 20
        cmp  RW_PIC                     ; 2F38  CD 34 1E
        beq  L2F41                      ; 2F3B  F0 04
        bcs  L2F49                      ; 2F3D  B0 0A
        bcc  L2F49                      ; 2F3F  90 08

L2F41:
        lda  #$01                       ; 2F41  A9 01
        sta  TK_PIC_NEXT                ; 2F43  8D 3F 20
        jmp  TK_EMIT_DONE               ; 2F46  4C BF 2F

L2F49:
        lda  RW_IF                      ; 2F49  AD 4D 1D
        cmp  TK_CLASS                   ; 2F4C  CD 37 20
        beq  TK_EMIT_SLOT4              ; 2F4F  F0 10
        bcs  L2F55                      ; 2F51  B0 02
        bcc  L2F55                      ; 2F53  90 00

L2F55:
        lda  RW_ELSE                    ; 2F55  AD 92 1C
        cmp  TK_CLASS                   ; 2F58  CD 37 20
        beq  TK_EMIT_SLOT4              ; 2F5B  F0 04
        bcs  L2F78                      ; 2F5D  B0 19
        bcc  L2F78                      ; 2F5F  90 17

TK_EMIT_SLOT4:
        ldy  #$00                       ; 2F61  A0 00
        lda  #$FF                       ; 2F63  A9 FF

L2F65:
        sta  (PTR2),y                   ; 2F65  91 FD
        iny                             ; 2F67  C8
        cpy  #$04                       ; 2F68  C0 04
        bne  L2F65                      ; 2F6A  D0 F9
        clc                             ; 2F6C  18
        lda  #$04                       ; 2F6D  A9 04
        adc  LINE_BODY_LEN              ; 2F6F  6D 07 17
        sta  LINE_BODY_LEN              ; 2F72  8D 07 17
        jmp  TK_EMIT_DONE               ; 2F75  4C BF 2F

L2F78:
        lda  RW_GO                      ; 2F78  AD FA 1C
        cmp  TK_CLASS                   ; 2F7B  CD 37 20
        beq  L2F84                      ; 2F7E  F0 04
        bcs  L2F9B                      ; 2F80  B0 19
        bcc  L2F9B                      ; 2F82  90 17

L2F84:
        ldy  #$00                       ; 2F84  A0 00
        lda  #$FF                       ; 2F86  A9 FF

L2F88:
        sta  (PTR2),y                   ; 2F88  91 FD
        iny                             ; 2F8A  C8
        cpy  #$02                       ; 2F8B  C0 02
        bne  L2F88                      ; 2F8D  D0 F9
        clc                             ; 2F8F  18
        lda  #$02                       ; 2F90  A9 02
        adc  LINE_BODY_LEN              ; 2F92  6D 07 17
        sta  LINE_BODY_LEN              ; 2F95  8D 07 17
        jmp  TK_EMIT_DONE               ; 2F98  4C BF 2F

L2F9B:
        lda  RW_ERROR                   ; 2F9B  AD B1 1C
        cmp  TK_CLASS                   ; 2F9E  CD 37 20
        beq  TK_EMIT_SLOT4              ; 2FA1  F0 BE
        bcs  L2FA7                      ; 2FA3  B0 02
        bcc  L2FA7                      ; 2FA5  90 00

L2FA7:
        lda  RW_END                     ; 2FA7  AD 98 1C
        cmp  TK_CLASS                   ; 2FAA  CD 37 20
        beq  TK_EMIT_SLOT4              ; 2FAD  F0 B2
        bcs  L2FB3                      ; 2FAF  B0 02
        bcc  L2FB3                      ; 2FB1  90 00

L2FB3:
        lda  RW_INVALID                 ; 2FB3  AD 8A 1D
        cmp  TK_CLASS                   ; 2FB6  CD 37 20
        beq  TK_EMIT_SLOT4              ; 2FB9  F0 A6
        bcs  TK_EMIT_DONE               ; 2FBB  B0 02
        bcc  TK_EMIT_DONE               ; 2FBD  90 00

TK_EMIT_DONE:
        jmp  TK_NEXT_WORD               ; 2FBF  4C 48 2D

; ----------------------------------------------------------------------
;  TK_C8_WORD: reserved word -> its token (tokens >= $E0 are division /
;  section words and must start in Area A).  Otherwise a user name: find or
;  add a symbol entry ($25 paragraph if it is in Area A in the PROCEDURE
;  DIVISION - the line then gets a $10 marker; $35 for any other name) and
;  emit $0A <ptr>.  A paragraph entry holds the address of its line.
; ----------------------------------------------------------------------
TK_C8_WORD:
        jsr  TK_FIND_RESERVED           ; 2FC2  20 AC 32
        lda  #$08                       ; 2FC5  A9 08
        cmp  TK_CLASS                   ; 2FC7  CD 37 20
        beq  L3028                      ; 2FCA  F0 5C
        bcs  L2FD0                      ; 2FCC  B0 02
        bcc  L2FD0                      ; 2FCE  90 00

L2FD0:
        lda  TK_CLASS                   ; 2FD0  AD 37 20
        sta  RESULT                     ; 2FD3  85 28
        lda  #$E0                       ; 2FD5  A9 E0
        and  RESULT                     ; 2FD7  25 28
        sta  RESULT                     ; 2FD9  85 28
        lda  #$01                       ; 2FDB  A9 01
        cmp  TK_AREA_A                  ; 2FDD  CD AD 1F
        beq  L2FE6                      ; 2FE0  F0 04
        bcs  L3010                      ; 2FE2  B0 2C
        bcc  L3010                      ; 2FE4  90 2A

L2FE6:
        lda  RW_FILE_70                 ; 2FE6  AD C2 1C
        cmp  TK_CLASS                   ; 2FE9  CD 37 20
        beq  L2FFC                      ; 2FEC  F0 0E
        bcs  L2FF2                      ; 2FEE  B0 02
        bcc  L2FF2                      ; 2FF0  90 00

L2FF2:
        lda  #$E0                       ; 2FF2  A9 E0
        cmp  RESULT                     ; 2FF4  C5 28
        beq  L3002                      ; 2FF6  F0 0A
        bcs  L300D                      ; 2FF8  B0 13
        bcc  L300D                      ; 2FFA  90 11

L2FFC:
        lda  RW_FILE_FD                 ; 2FFC  AD C8 1C
        sta  TK_CLASS                   ; 2FFF  8D 37 20

L3002:
        lda  #$01                       ; 3002  A9 01
        cmp  TK_NOT_FIRST               ; 3004  CD 94 2D
        beq  L300D                      ; 3007  F0 04
        bcs  L301A                      ; 3009  B0 0F
        bcc  L301A                      ; 300B  90 0D

L300D:
        jmp  TK_C1_ERROR                ; 300D  4C A1 2D

L3010:
        lda  #$E0                       ; 3010  A9 E0
        cmp  RESULT                     ; 3012  C5 28
        beq  L300D                      ; 3014  F0 F7
        bcs  L301F                      ; 3016  B0 07
        bcc  L301F                      ; 3018  90 05

L301A:
        lda  #$01                       ; 301A  A9 01
        sta  TK_NOT_FIRST               ; 301C  8D 94 2D

L301F:
        lda  TK_CLASS                   ; 301F  AD 37 20
        sta  NAME_TEXT                  ; 3022  8D E7 1F
        jmp  TK_EMIT_BYTE               ; 3025  4C F8 2E

L3028:
        lda  #$01                       ; 3028  A9 01
        cmp  TK_AREA_A                  ; 302A  CD AD 1F
        beq  L3033                      ; 302D  F0 04
        bcs  L3041                      ; 302F  B0 10
        bcc  L3041                      ; 3031  90 0E

L3033:
        lda  #$01                       ; 3033  A9 01
        cmp  TK_NOT_FIRST               ; 3035  CD 94 2D
        beq  L303E                      ; 3038  F0 04
        bcs  L3041                      ; 303A  B0 05
        bcc  L3041                      ; 303C  90 03

L303E:
        jmp  TK_C1_ERROR                ; 303E  4C A1 2D

L3041:
        lda  #$01                       ; 3041  A9 01
        sta  TK_NOT_FIRST               ; 3043  8D 94 2D
        jsr  SYM_FIND                   ; 3046  20 5F 35
        lda  #$01                       ; 3049  A9 01
        cmp  RESULT                     ; 304B  C5 28
        beq  L3053                      ; 304D  F0 04
        bcs  L30A0                      ; 304F  B0 4F
        bcc  L30A0                      ; 3051  90 4D

L3053:
        lda  #$01                       ; 3053  A9 01
        cmp  TK_AREA_A                  ; 3055  CD AD 1F
        beq  L305E                      ; 3058  F0 04
        bcs  L309A                      ; 305A  B0 3E
        bcc  L309A                      ; 305C  90 3C

L305E:
        lda  #$25                       ; 305E  A9 25
        sta  RESULT                     ; 3060  85 28
        ldy  #$00                       ; 3062  A0 00

L3064:
        lda  a:RESULT,y                 ; 3064  B9 28 00
        sta  (PTR1),y                   ; 3067  91 FB
        iny                             ; 3069  C8
        cpy  #$01                       ; 306A  C0 01
        bne  L3064                      ; 306C  D0 F6
        lda  PTR1                       ; 306E  A5 FB
        sta  TK_PARA_ENTRY              ; 3070  8D F5 36
        lda  PTR1H                      ; 3073  A5 FC
        sta  D36F6                      ; 3075  8D F6 36
        inc  PTR1                       ; 3078  E6 FB
        bne  L307E                      ; 307A  D0 02
        inc  PTR1H                      ; 307C  E6 FC

L307E:
        ldy  #$00                       ; 307E  A0 00

L3080:
        lda  PH_SRC_END,y               ; 3080  B9 0C 65
        sta  (PTR1),y                   ; 3083  91 FB
        iny                             ; 3085  C8
        cpy  #$02                       ; 3086  C0 02
        bne  L3080                      ; 3088  D0 F6
        lda  #$10                       ; 308A  A9 10
        sta  LINE_BODY                  ; 308C  8D A3 16
        inc  LINE_BODY_LEN              ; 308F  EE 07 17
        lda  PTR1                       ; 3092  A5 FB
        bne  L3098                      ; 3094  D0 02
        dec  PTR1H                      ; 3096  C6 FC

L3098:
        dec  PTR1                       ; 3098  C6 FB

L309A:
        jsr  TK_EMIT_REF                ; 309A  20 14 35
        jmp  L30EE                      ; 309D  4C EE 30

L30A0:
        lda  #$35                       ; 30A0  A9 35
        sta  TK_ENTRY                   ; 30A2  8D 5D 1F
        lda  #$01                       ; 30A5  A9 01
        cmp  TK_AREA_A                  ; 30A7  CD AD 1F
        beq  L30B0                      ; 30AA  F0 04
        bcs  L30CA                      ; 30AC  B0 1C
        bcc  L30CA                      ; 30AE  90 1A

L30B0:
        lda  #$25                       ; 30B0  A9 25
        sta  TK_ENTRY                   ; 30B2  8D 5D 1F
        ldy  #$00                       ; 30B5  A0 00

L30B7:
        lda  PH_SRC_END,y               ; 30B7  B9 0C 65
        sta  TK_ENTRY+1,y               ; 30BA  99 5E 1F
        iny                             ; 30BD  C8
        cpy  #$02                       ; 30BE  C0 02
        bne  L30B7                      ; 30C0  D0 F5
        lda  #$10                       ; 30C2  A9 10
        sta  LINE_BODY                  ; 30C4  8D A3 16
        inc  LINE_BODY_LEN              ; 30C7  EE 07 17

L30CA:
        lda  #<TK_ENTRY                 ; 30CA  A9 5D
        sta  PTR1                       ; 30CC  85 FB
        lda  #>TK_ENTRY                 ; 30CE  A9 1F
        sta  PTR1H                      ; 30D0  85 FC
        lda  TK_ENTRY                   ; 30D2  AD 5D 1F
        sta  RESULT                     ; 30D5  85 28
        lda  #$0F                       ; 30D7  A9 0F
        and  RESULT                     ; 30D9  25 28
        sta  RESULT                     ; 30DB  85 28
        clc                             ; 30DD  18
        lda  RESULT                     ; 30DE  A5 28
        adc  PTR1                       ; 30E0  65 FB
        sta  PTR1                       ; 30E2  85 FB
        bcc  L30E8                      ; 30E4  90 02
        inc  PTR1H                      ; 30E6  E6 FC

L30E8:
        jsr  SYM_ADD                    ; 30E8  20 B0 34

L30EB:
        jsr  TK_EMIT_REF                ; 30EB  20 14 35

L30EE:
        lda  #$00                       ; 30EE  A9 00
        sta  TK_PIC_NEXT                ; 30F0  8D 3F 20
        jmp  TK_NEXT_WORD               ; 30F3  4C 48 2D

; TK_C5_PICTURE: picture string -> entry {class<<4|off, size...,len,
; chars with '(' n ')' stored as '(' + 2-byte binary n, $FF}.
TK_C5_PICTURE:
        lda  #<LINE_BODY                ; 30F6  A9 A3
        sta  PTR2                       ; 30F8  85 FD
        lda  #>LINE_BODY                ; 30FA  A9 16
        sta  PTR2H                      ; 30FC  85 FE
        clc                             ; 30FE  18
        lda  LINE_BODY_LEN              ; 30FF  AD 07 17
        adc  PTR2                       ; 3102  65 FD
        sta  PTR2                       ; 3104  85 FD
        bcc  L310A                      ; 3106  90 02
        inc  PTR2H                      ; 3108  E6 FE

L310A:
        lda  PIC_LEN                    ; 310A  AD 08 41
        sta  NAME_LEN                   ; 310D  8D E6 1F
        ldy  #$00                       ; 3110  A0 00

L3112:
        lda  PIC_TEXT,y                 ; 3112  B9 09 41
        sta  NAME_TEXT,y                ; 3115  99 E7 1F
        iny                             ; 3118  C8
        cpy  #$1E                       ; 3119  C0 1E
        bne  L3112                      ; 311B  D0 F5
        jsr  SYM_FIND                   ; 311D  20 5F 35
        lda  #$01                       ; 3120  A9 01
        cmp  RESULT                     ; 3122  C5 28
        beq  L30EB                      ; 3124  F0 C5
        bcs  L30CA                      ; 3126  B0 A2
        bcc  L30CA                      ; 3128  90 A0

; TK_CLASSIFY: decide between a user word (TK_CLASS 8, max 30 chars of
; A-Z 0-9 -, not ending in '-') and a numeric literal (class 2, at most
; 18 digits), else 1 = error.
TK_CLASSIFY:
        lda  NAME_LEN                   ; 312A  AD E6 1F
        sta  RESULT                     ; 312D  85 28
        lda  #<NAME_TEXT                ; 312F  A9 E7
        sta  PTR1                       ; 3131  85 FB
        lda  #>NAME_TEXT                ; 3133  A9 1F
        sta  PTR1H                      ; 3135  85 FC
        lda  #$1E                       ; 3137  A9 1E
        cmp  RESULT                     ; 3139  C5 28
        beq  L3144                      ; 313B  F0 07
        bcs  L3144                      ; 313D  B0 05
        bcc  L3141                      ; 313F  90 00

L3141:
        jmp  L31F9                      ; 3141  4C F9 31

L3144:
        ldy  #$00                       ; 3144  A0 00

L3146:
        lda  (PTR1),y                   ; 3146  B1 FB
        cmp  K_A,y                      ; 3148  D9 A8 0F
        beq  L3151                      ; 314B  F0 04
        bcs  L3158                      ; 314D  B0 09
        bcc  L316C                      ; 314F  90 1B

L3151:
        iny                             ; 3151  C8
        cpy  #$01                       ; 3152  C0 01
        bne  L3146                      ; 3154  D0 F0
        beq  L316F                      ; 3156  F0 17

L3158:
        ldy  #$00                       ; 3158  A0 00

L315A:
        lda  (PTR1),y                   ; 315A  B1 FB
        cmp  K_Z,y                      ; 315C  D9 A9 0F
        beq  L3165                      ; 315F  F0 04
        bcs  L316C                      ; 3161  B0 09
        bcc  L316F                      ; 3163  90 0A

L3165:
        iny                             ; 3165  C8
        cpy  #$01                       ; 3166  C0 01
        bne  L315A                      ; 3168  D0 F0
        beq  L316F                      ; 316A  F0 03

L316C:
        jmp  L3205                      ; 316C  4C 05 32

L316F:
        dec  RESULT                     ; 316F  C6 28
        lda  #$00                       ; 3171  A9 00
        cmp  RESULT                     ; 3173  C5 28
        beq  L31E5                      ; 3175  F0 6E
        bcs  L317B                      ; 3177  B0 02
        bcc  L317B                      ; 3179  90 00

L317B:
        inc  PTR1                       ; 317B  E6 FB
        bne  L3181                      ; 317D  D0 02
        inc  PTR1H                      ; 317F  E6 FC

L3181:
        ldy  #$00                       ; 3181  A0 00

L3183:
        lda  (PTR1),y                   ; 3183  B1 FB
        cmp  K_A,y                      ; 3185  D9 A8 0F
        beq  L318E                      ; 3188  F0 04
        bcs  L3195                      ; 318A  B0 09
        bcc  L31A9                      ; 318C  90 1B

L318E:
        iny                             ; 318E  C8
        cpy  #$01                       ; 318F  C0 01
        bne  L3183                      ; 3191  D0 F0
        beq  L316F                      ; 3193  F0 DA

L3195:
        ldy  #$00                       ; 3195  A0 00

L3197:
        lda  (PTR1),y                   ; 3197  B1 FB
        cmp  K_Z,y                      ; 3199  D9 A9 0F
        beq  L31A2                      ; 319C  F0 04
        bcs  L31F9                      ; 319E  B0 59
        bcc  L316F                      ; 31A0  90 CD

L31A2:
        iny                             ; 31A2  C8
        cpy  #$01                       ; 31A3  C0 01
        bne  L3197                      ; 31A5  D0 F0
        beq  L316F                      ; 31A7  F0 C6

L31A9:
        ldy  #$00                       ; 31A9  A0 00

L31AB:
        lda  (PTR1),y                   ; 31AB  B1 FB
        cmp  K_ZERO,y                   ; 31AD  D9 A2 0F
        beq  L31B6                      ; 31B0  F0 04
        bcs  L31BD                      ; 31B2  B0 09
        bcc  L31D1                      ; 31B4  90 1B

L31B6:
        iny                             ; 31B6  C8
        cpy  #$01                       ; 31B7  C0 01
        bne  L31AB                      ; 31B9  D0 F0
        beq  L316F                      ; 31BB  F0 B2

L31BD:
        ldy  #$00                       ; 31BD  A0 00

L31BF:
        lda  (PTR1),y                   ; 31BF  B1 FB
        cmp  K_NINE,y                   ; 31C1  D9 A4 0F
        beq  L31CA                      ; 31C4  F0 04
        bcs  L31F9                      ; 31C6  B0 31
        bcc  L316F                      ; 31C8  90 A5

L31CA:
        iny                             ; 31CA  C8
        cpy  #$01                       ; 31CB  C0 01
        bne  L31BF                      ; 31CD  D0 F0
        beq  L316F                      ; 31CF  F0 9E

L31D1:
        ldy  #$00                       ; 31D1  A0 00

L31D3:
        lda  (PTR1),y                   ; 31D3  B1 FB
        cmp  K_MINUS,y                  ; 31D5  D9 97 0F
        beq  L31DE                      ; 31D8  F0 04
        bcs  L31F9                      ; 31DA  B0 1D
        bcc  L31F9                      ; 31DC  90 1B

L31DE:
        iny                             ; 31DE  C8
        cpy  #$01                       ; 31DF  C0 01
        bne  L31D3                      ; 31E1  D0 F0
        beq  L316F                      ; 31E3  F0 8A

L31E5:
        ldy  #$00                       ; 31E5  A0 00

L31E7:
        lda  (PTR1),y                   ; 31E7  B1 FB
        cmp  K_MINUS,y                  ; 31E9  D9 97 0F
        beq  L31F2                      ; 31EC  F0 04
        bcs  L31FF                      ; 31EE  B0 0F
        bcc  L31FF                      ; 31F0  90 0D

L31F2:
        iny                             ; 31F2  C8
        cpy  #$01                       ; 31F3  C0 01
        bne  L31E7                      ; 31F5  D0 F0
        beq  L31F9                      ; 31F7  F0 00

L31F9:
        lda  #$01                       ; 31F9  A9 01
        sta  TK_CLASS                   ; 31FB  8D 37 20
        rts                             ; 31FE  60

L31FF:
        lda  #$08                       ; 31FF  A9 08
        sta  TK_CLASS                   ; 3201  8D 37 20
        rts                             ; 3204  60

L3205:
        ldy  #$00                       ; 3205  A0 00

L3207:
        lda  (PTR1),y                   ; 3207  B1 FB
        cmp  K_PERIOD,y                 ; 3209  D9 9C 0F
        beq  L3212                      ; 320C  F0 04
        bcs  L3219                      ; 320E  B0 09
        bcc  L3219                      ; 3210  90 07

L3212:
        iny                             ; 3212  C8
        cpy  #$01                       ; 3213  C0 01
        bne  L3207                      ; 3215  D0 F0
        beq  L3257                      ; 3217  F0 3E

L3219:
        inc  TK_INT_DIGITS              ; 3219  EE 3B 20
        ldy  #$00                       ; 321C  A0 00

L321E:
        lda  (PTR1),y                   ; 321E  B1 FB
        cmp  K_ZERO,y                   ; 3220  D9 A2 0F
        beq  L3229                      ; 3223  F0 04
        bcs  L3230                      ; 3225  B0 09
        bcc  L3244                      ; 3227  90 1B

L3229:
        iny                             ; 3229  C8
        cpy  #$01                       ; 322A  C0 01
        bne  L321E                      ; 322C  D0 F0
        beq  L324A                      ; 322E  F0 1A

L3230:
        ldy  #$00                       ; 3230  A0 00

L3232:
        lda  (PTR1),y                   ; 3232  B1 FB
        cmp  K_NINE,y                   ; 3234  D9 A4 0F
        beq  L323D                      ; 3237  F0 04
        bcs  L3244                      ; 3239  B0 09
        bcc  L324A                      ; 323B  90 0D

L323D:
        iny                             ; 323D  C8
        cpy  #$01                       ; 323E  C0 01
        bne  L3232                      ; 3240  D0 F0
        beq  L324A                      ; 3242  F0 06

L3244:
        lda  #$01                       ; 3244  A9 01
        sta  TK_CLASS                   ; 3246  8D 37 20
        rts                             ; 3249  60

L324A:
        inc  PTR1                       ; 324A  E6 FB
        bne  L3250                      ; 324C  D0 02
        inc  PTR1H                      ; 324E  E6 FC

L3250:
        dec  RESULT                     ; 3250  C6 28
        bne  L3205                      ; 3252  D0 B1
        jmp  L328F                      ; 3254  4C 8F 32

L3257:
        inc  PTR1                       ; 3257  E6 FB
        bne  L325D                      ; 3259  D0 02
        inc  PTR1H                      ; 325B  E6 FC

L325D:
        dec  RESULT                     ; 325D  C6 28
        bne  L3264                      ; 325F  D0 03
        jmp  L328F                      ; 3261  4C 8F 32

L3264:
        inc  TK_FRAC_DIGITS             ; 3264  EE 3C 20
        ldy  #$00                       ; 3267  A0 00

L3269:
        lda  (PTR1),y                   ; 3269  B1 FB
        cmp  K_ZERO,y                   ; 326B  D9 A2 0F
        beq  L3274                      ; 326E  F0 04
        bcs  L327B                      ; 3270  B0 09
        bcc  L3244                      ; 3272  90 D0

L3274:
        iny                             ; 3274  C8
        cpy  #$01                       ; 3275  C0 01
        bne  L3269                      ; 3277  D0 F0
        beq  L3257                      ; 3279  F0 DC

L327B:
        ldy  #$00                       ; 327B  A0 00

L327D:
        lda  (PTR1),y                   ; 327D  B1 FB
        cmp  K_NINE,y                   ; 327F  D9 A4 0F
        beq  L3288                      ; 3282  F0 04
        bcs  L3244                      ; 3284  B0 BE
        bcc  L3257                      ; 3286  90 CF

L3288:
        iny                             ; 3288  C8
        cpy  #$01                       ; 3289  C0 01
        bne  L327D                      ; 328B  D0 F0
        beq  L3257                      ; 328D  F0 C8

L328F:
        lda  TK_FRAC_DIGITS             ; 328F  AD 3C 20
        sta  RESULT                     ; 3292  85 28
        clc                             ; 3294  18
        lda  TK_INT_DIGITS              ; 3295  AD 3B 20
        adc  RESULT                     ; 3298  65 28
        sta  RESULT                     ; 329A  85 28
        lda  #$12                       ; 329C  A9 12
        cmp  RESULT                     ; 329E  C5 28
        beq  L32A6                      ; 32A0  F0 04
        bcs  L32A6                      ; 32A2  B0 02
        bcc  L3244                      ; 32A4  90 9E

L32A6:
        lda  #$02                       ; 32A6  A9 02
        sta  TK_CLASS                   ; 32A8  8D 37 20
        rts                             ; 32AB  60

; TK_FIND_RESERVED: look NAME_TEXT up in RESERVED_WORDS; TK_CLASS = token
TK_FIND_RESERVED:
        lda  NAME_LEN                   ; 32AC  AD E6 1F
        sta  TMP29                      ; 32AF  85 29
        lda  #<RESERVED_WORDS           ; 32B1  A9 8D
        sta  PTR1                       ; 32B3  85 FB
        lda  #>RESERVED_WORDS           ; 32B5  A9 1B
        sta  PTR1H                      ; 32B7  85 FC

L32B9:
        ldy  #$00                       ; 32B9  A0 00

L32BB:
        lda  a:TMP29,y                  ; 32BB  B9 29 00
        cmp  (PTR1),y                   ; 32BE  D1 FB
        beq  L32C6                      ; 32C0  F0 04
        bcs  L32CD                      ; 32C2  B0 09
        bcc  L32CD                      ; 32C4  90 07

L32C6:
        iny                             ; 32C6  C8
        cpy  #$01                       ; 32C7  C0 01
        bne  L32BB                      ; 32C9  D0 F0
        beq  L3302                      ; 32CB  F0 35

L32CD:
        ldy  #$00                       ; 32CD  A0 00

L32CF:
        lda  RW_TABLE_END,y             ; 32CF  B9 59 1F
        cmp  (PTR1),y                   ; 32D2  D1 FB
        beq  L32DA                      ; 32D4  F0 04
        bcs  L32E1                      ; 32D6  B0 09
        bcc  L32E1                      ; 32D8  90 07

L32DA:
        iny                             ; 32DA  C8
        cpy  #$01                       ; 32DB  C0 01
        bne  L32CF                      ; 32DD  D0 F0
        beq  L332F                      ; 32DF  F0 4E

L32E1:
        ldy  #$00                       ; 32E1  A0 00

L32E3:
        lda  (PTR1),y                   ; 32E3  B1 FB
        sta  a:TMP2A,y                  ; 32E5  99 2A 00
        iny                             ; 32E8  C8
        cpy  #$01                       ; 32E9  C0 01
        bne  L32E3                      ; 32EB  D0 F6
        clc                             ; 32ED  18
        lda  #$02                       ; 32EE  A9 02
        adc  TMP2A                      ; 32F0  65 2A
        sta  TMP2A                      ; 32F2  85 2A
        clc                             ; 32F4  18
        lda  TMP2A                      ; 32F5  A5 2A
        adc  PTR1                       ; 32F7  65 FB
        sta  PTR1                       ; 32F9  85 FB
        bcc  L32FF                      ; 32FB  90 02
        inc  PTR1H                      ; 32FD  E6 FC

L32FF:
        jmp  L32B9                      ; 32FF  4C B9 32

L3302:
        clc                             ; 3302  18
        lda  #$02                       ; 3303  A9 02
        adc  PTR1                       ; 3305  65 FB
        sta  PTR1                       ; 3307  85 FB
        bcc  L330D                      ; 3309  90 02
        inc  PTR1H                      ; 330B  E6 FC

L330D:
        ldy  #$00                       ; 330D  A0 00

L330F:
        lda  (PTR1),y                   ; 330F  B1 FB
        cmp  NAME_TEXT,y                ; 3311  D9 E7 1F
        beq  L331A                      ; 3314  F0 04
        bcs  L3321                      ; 3316  B0 09
        bcc  L3321                      ; 3318  90 07

L331A:
        iny                             ; 331A  C8
        cpy  TMP29                      ; 331B  C4 29
        bne  L330F                      ; 331D  D0 F0
        beq  L3330                      ; 331F  F0 0F

L3321:
        clc                             ; 3321  18
        lda  TMP29                      ; 3322  A5 29
        adc  PTR1                       ; 3324  65 FB
        sta  PTR1                       ; 3326  85 FB
        bcc  L332C                      ; 3328  90 02
        inc  PTR1H                      ; 332A  E6 FC

L332C:
        jmp  L32B9                      ; 332C  4C B9 32

L332F:
        rts                             ; 332F  60

L3330:
        lda  PTR1                       ; 3330  A5 FB
        bne  L3336                      ; 3332  D0 02
        dec  PTR1H                      ; 3334  C6 FC

L3336:
        dec  PTR1                       ; 3336  C6 FB
        ldy  #$00                       ; 3338  A0 00

L333A:
        lda  (PTR1),y                   ; 333A  B1 FB
        sta  TK_CLASS,y                 ; 333C  99 37 20
        iny                             ; 333F  C8
        cpy  #$01                       ; 3340  C0 01
        bne  L333A                      ; 3342  D0 F6
        rts                             ; 3344  60

L3345:
        lda  #$00                       ; 3345  A9 00
        sta  TK_PIC_NEXT                ; 3347  8D 3F 20
        lda  SCAN_PTR                   ; 334A  AD 18 17
        sta  PTR1                       ; 334D  85 FB
        lda  SCAN_PTR+1                 ; 334F  AD 19 17
        sta  PTR1H                      ; 3352  85 FC
        jsr  L2858                      ; 3354  20 58 28
        lda  #$02                       ; 3357  A9 02
        cmp  TK_CLASS                   ; 3359  CD 37 20
        beq  L338B                      ; 335C  F0 2D
        bcs  L3362                      ; 335E  B0 02
        bcc  L3362                      ; 3360  90 00

L3362:
        lda  #$00                       ; 3362  A9 00
        cmp  TK_CLASS                   ; 3364  CD 37 20
        beq  L3375                      ; 3367  F0 0C
        bcs  L336D                      ; 3369  B0 02
        bcc  L336D                      ; 336B  90 00

L336D:
        jsr  ED_INVALID_ENTRY           ; 336D  20 F7 24
        lda  #$00                       ; 3370  A9 00
        sta  RESULT                     ; 3372  85 28
        rts                             ; 3374  60

L3375:
        ldy  #$00                       ; 3375  A0 00
        lda  #$00                       ; 3377  A9 00

L3379:
        sta  LINE_BODY_LEN+1,y          ; 3379  99 08 17
        iny                             ; 337C  C8
        cpy  #$03                       ; 337D  C0 03
        bne  L3379                      ; 337F  D0 F8
        lda  #$F0                       ; 3381  A9 F0
        sta  LINE_BODY_LEN+4            ; 3383  8D 0B 17
        lda  #$01                       ; 3386  A9 01
        sta  RESULT                     ; 3388  85 28
        rts                             ; 338A  60

L338B:
        lda  #$06                       ; 338B  A9 06
        cmp  NAME_LEN                   ; 338D  CD E6 1F
        beq  L3396                      ; 3390  F0 04
        bcs  L3396                      ; 3392  B0 02
        bcc  L336D                      ; 3394  90 D7

L3396:
        lda  #$00                       ; 3396  A9 00
        cmp  TK_FRAC_DIGITS             ; 3398  CD 3C 20
        beq  L33A1                      ; 339B  F0 04
        bcs  L336D                      ; 339D  B0 CE
        bcc  L336D                      ; 339F  90 CC

L33A1:
        jsr  L3441                      ; 33A1  20 41 34
        ldy  #$00                       ; 33A4  A0 00

L33A6:
        lda  LINE_NUM,y                 ; 33A6  B9 9E 16
        sta  LINE_BODY_LEN+1,y          ; 33A9  99 08 17
        iny                             ; 33AC  C8
        cpy  #$03                       ; 33AD  C0 03
        bne  L33A6                      ; 33AF  D0 F5
        lda  SCAN_PTR                   ; 33B1  AD 18 17
        sta  PTR1                       ; 33B4  85 FB
        lda  SCAN_PTR+1                 ; 33B6  AD 19 17
        sta  PTR1H                      ; 33B9  85 FC
        jsr  L2858                      ; 33BB  20 58 28
        lda  #$02                       ; 33BE  A9 02
        cmp  TK_CLASS                   ; 33C0  CD 37 20
        beq  L33C9                      ; 33C3  F0 04
        bcs  L33DF                      ; 33C5  B0 18
        bcc  L33DF                      ; 33C7  90 16

L33C9:
        lda  #$06                       ; 33C9  A9 06
        cmp  NAME_LEN                   ; 33CB  CD E6 1F
        beq  L33D4                      ; 33CE  F0 04
        bcs  L33D4                      ; 33D0  B0 02
        bcc  L33FC                      ; 33D2  90 28

L33D4:
        lda  #$00                       ; 33D4  A9 00
        cmp  TK_FRAC_DIGITS             ; 33D6  CD 3C 20
        beq  L33FF                      ; 33D9  F0 24
        bcs  L33FC                      ; 33DB  B0 1F
        bcc  L33FC                      ; 33DD  90 1D

L33DF:
        lda  #$00                       ; 33DF  A9 00
        cmp  TK_CLASS                   ; 33E1  CD 37 20
        beq  L33EA                      ; 33E4  F0 04
        bcs  L33FC                      ; 33E6  B0 14
        bcc  L33FC                      ; 33E8  90 12

L33EA:
        ldy  #$00                       ; 33EA  A0 00

L33EC:
        lda  LINE_BODY_LEN+1,y          ; 33EC  B9 08 17
        sta  LINE_BODY_LEN+4,y          ; 33EF  99 0B 17
        iny                             ; 33F2  C8
        cpy  #$03                       ; 33F3  C0 03
        bne  L33EC                      ; 33F5  D0 F5
        lda  #$01                       ; 33F7  A9 01
        sta  RESULT                     ; 33F9  85 28
        rts                             ; 33FB  60

L33FC:
        jmp  L336D                      ; 33FC  4C 6D 33

L33FF:
        jsr  L3441                      ; 33FF  20 41 34
        ldy  #$00                       ; 3402  A0 00

L3404:
        lda  LINE_NUM,y                 ; 3404  B9 9E 16
        sta  LINE_BODY_LEN+4,y          ; 3407  99 0B 17
        iny                             ; 340A  C8
        cpy  #$03                       ; 340B  C0 03
        bne  L3404                      ; 340D  D0 F5
        lda  SCAN_PTR                   ; 340F  AD 18 17
        sta  PTR1                       ; 3412  85 FB
        lda  SCAN_PTR+1                 ; 3414  AD 19 17
        sta  PTR1H                      ; 3417  85 FC
        jsr  L2858                      ; 3419  20 58 28
        lda  #$00                       ; 341C  A9 00
        cmp  TK_CLASS                   ; 341E  CD 37 20
        beq  L3427                      ; 3421  F0 04
        bcs  L33FC                      ; 3423  B0 D7
        bcc  L33FC                      ; 3425  90 D5

L3427:
        ldy  #$00                       ; 3427  A0 00

L3429:
        lda  LINE_BODY_LEN+1,y          ; 3429  B9 08 17
        cmp  LINE_BODY_LEN+4,y          ; 342C  D9 0B 17
        beq  L3435                      ; 342F  F0 04
        bcs  L33FC                      ; 3431  B0 C9
        bcc  L343C                      ; 3433  90 07

L3435:
        iny                             ; 3435  C8
        cpy  #$03                       ; 3436  C0 03
        bne  L3429                      ; 3438  D0 EF
        beq  L343C                      ; 343A  F0 00

L343C:
        lda  #$01                       ; 343C  A9 01
        sta  RESULT                     ; 343E  85 28
        rts                             ; 3440  60

L3441:
        ldy  #$00                       ; 3441  A0 00
        lda  #$30                       ; 3443  A9 30

L3445:
        sta  LINE_BODY,y                ; 3445  99 A3 16
        iny                             ; 3448  C8
        cpy  #$06                       ; 3449  C0 06
        bne  L3445                      ; 344B  D0 F8
        lda  #<LINE_BODY                ; 344D  A9 A3
        sta  PTR2                       ; 344F  85 FD
        lda  #>LINE_BODY                ; 3451  A9 16
        sta  PTR2H                      ; 3453  85 FE
        clc                             ; 3455  18
        lda  #$05                       ; 3456  A9 05
        adc  PTR2                       ; 3458  65 FD
        sta  PTR2                       ; 345A  85 FD
        bcc  L3460                      ; 345C  90 02
        inc  PTR2H                      ; 345E  E6 FE

L3460:
        lda  #<NAME_TEXT                ; 3460  A9 E7
        sta  PTR1                       ; 3462  85 FB
        lda  #>NAME_TEXT                ; 3464  A9 1F
        sta  PTR1H                      ; 3466  85 FC
        clc                             ; 3468  18
        lda  NAME_LEN                   ; 3469  AD E6 1F
        adc  PTR1                       ; 346C  65 FB
        sta  PTR1                       ; 346E  85 FB
        bcc  L3474                      ; 3470  90 02
        inc  PTR1H                      ; 3472  E6 FC

L3474:
        lda  PTR1                       ; 3474  A5 FB
        bne  L347A                      ; 3476  D0 02
        dec  PTR1H                      ; 3478  C6 FC

L347A:
        dec  PTR1                       ; 347A  C6 FB

L347C:
        ldy  #$00                       ; 347C  A0 00

L347E:
        lda  (PTR1),y                   ; 347E  B1 FB
        sta  (PTR2),y                   ; 3480  91 FD
        iny                             ; 3482  C8
        cpy  #$01                       ; 3483  C0 01
        bne  L347E                      ; 3485  D0 F7
        lda  PTR1                       ; 3487  A5 FB
        bne  L348D                      ; 3489  D0 02
        dec  PTR1H                      ; 348B  C6 FC

L348D:
        dec  PTR1                       ; 348D  C6 FB
        lda  PTR2                       ; 348F  A5 FD
        bne  L3495                      ; 3491  D0 02
        dec  PTR2H                      ; 3493  C6 FE

L3495:
        dec  PTR2                       ; 3495  C6 FD
        dec  NAME_LEN                   ; 3497  CE E6 1F
        bne  L347C                      ; 349A  D0 E0
        lda  #<LINE_BODY                ; 349C  A9 A3
        sta  PTR1                       ; 349E  85 FB
        lda  #>LINE_BODY                ; 34A0  A9 16
        sta  PTR1H                      ; 34A2  85 FC
        lda  #<LINE_NUM                 ; 34A4  A9 9E
        sta  PTR2                       ; 34A6  85 FD
        lda  #>LINE_NUM                 ; 34A8  A9 16
        sta  PTR2H                      ; 34AA  85 FE
        jsr  PACK_BCD3                  ; 34AC  20 5D 1A
        rts                             ; 34AF  60

; ----------------------------------------------------------------------
;  SYM_ADD: append NAME_LEN/NAME_TEXT to the entry being built in TK_ENTRY
;  (at (PTR1)), then move PH_TAB_START down by its size and copy it there.
;  Out: PTR1 = new entry.  The low nibble of the entry's type byte is the
;  offset of its length byte.
; ----------------------------------------------------------------------
SYM_ADD:
        ldy  #$00                       ; 34B0  A0 00

L34B2:
        lda  NAME_LEN,y                 ; 34B2  B9 E6 1F
        sta  (PTR1),y                   ; 34B5  91 FB
        iny                             ; 34B7  C8
        cpy  #$01                       ; 34B8  C0 01
        bne  L34B2                      ; 34BA  D0 F6
        inc  PTR1                       ; 34BC  E6 FB
        bne  L34C2                      ; 34BE  D0 02
        inc  PTR1H                      ; 34C0  E6 FC

L34C2:
        ldy  #$00                       ; 34C2  A0 00

L34C4:
        lda  NAME_TEXT,y                ; 34C4  B9 E7 1F
        sta  (PTR1),y                   ; 34C7  91 FB
        iny                             ; 34C9  C8
        cpy  NAME_LEN                   ; 34CA  CC E6 1F
        bne  L34C4                      ; 34CD  D0 F5
        lda  NAME_LEN                   ; 34CF  AD E6 1F
        sta  TMP29                      ; 34D2  85 29
        inc  TMP29                      ; 34D4  E6 29
        lda  TK_ENTRY                   ; 34D6  AD 5D 1F
        sta  RESULT                     ; 34D9  85 28
        lda  #$0F                       ; 34DB  A9 0F
        and  RESULT                     ; 34DD  25 28
        sta  RESULT                     ; 34DF  85 28
        clc                             ; 34E1  18
        lda  RESULT                     ; 34E2  A5 28
        adc  TMP29                      ; 34E4  65 29
        sta  TMP29                      ; 34E6  85 29
        lda  PH_TAB_START               ; 34E8  AD 06 65
        sta  PTR1                       ; 34EB  85 FB
        lda  PH_TAB_START+1             ; 34ED  AD 07 65
        sta  PTR1H                      ; 34F0  85 FC
        sec                             ; 34F2  38
        lda  PTR1                       ; 34F3  A5 FB
        sbc  TMP29                      ; 34F5  E5 29
        sta  PTR1                       ; 34F7  85 FB
        bcs  L34FD                      ; 34F9  B0 02
        dec  PTR1H                      ; 34FB  C6 FC

L34FD:
        lda  PTR1                       ; 34FD  A5 FB
        sta  PH_TAB_START               ; 34FF  8D 06 65
        lda  PTR1H                      ; 3502  A5 FC
        sta  PH_TAB_START+1             ; 3504  8D 07 65
        ldy  #$00                       ; 3507  A0 00

L3509:
        lda  TK_ENTRY,y                 ; 3509  B9 5D 1F
        sta  (PTR1),y                   ; 350C  91 FB
        iny                             ; 350E  C8
        cpy  TMP29                      ; 350F  C4 29
        bne  L3509                      ; 3511  D0 F6
        rts                             ; 3513  60

; TK_EMIT_REF: append $0A + PTR1 (symbol entry address) to LINE_BODY
TK_EMIT_REF:
        lda  #<LINE_BODY                ; 3514  A9 A3
        sta  PTR2                       ; 3516  85 FD
        lda  #>LINE_BODY                ; 3518  A9 16
        sta  PTR2H                      ; 351A  85 FE
        clc                             ; 351C  18
        lda  LINE_BODY_LEN              ; 351D  AD 07 17
        adc  PTR2                       ; 3520  65 FD
        sta  PTR2                       ; 3522  85 FD
        bcc  L3528                      ; 3524  90 02
        inc  PTR2H                      ; 3526  E6 FE

L3528:
        jsr  TK_INDENT                  ; 3528  20 B9 38
        lda  #$0A                       ; 352B  A9 0A
        sta  RESULT                     ; 352D  85 28
        ldy  #$00                       ; 352F  A0 00

L3531:
        lda  a:RESULT,y                 ; 3531  B9 28 00
        sta  (PTR2),y                   ; 3534  91 FD
        iny                             ; 3536  C8
        cpy  #$01                       ; 3537  C0 01
        bne  L3531                      ; 3539  D0 F6
        inc  PTR2                       ; 353B  E6 FD
        bne  L3541                      ; 353D  D0 02
        inc  PTR2H                      ; 353F  E6 FE

L3541:
        inc  LINE_BODY_LEN              ; 3541  EE 07 17
        ldy  #$00                       ; 3544  A0 00

L3546:
        lda  a:PTR1,y                   ; 3546  B9 FB 00
        sta  (PTR2),y                   ; 3549  91 FD
        iny                             ; 354B  C8
        cpy  #$02                       ; 354C  C0 02
        bne  L3546                      ; 354E  D0 F6
        clc                             ; 3550  18
        lda  #$02                       ; 3551  A9 02
        adc  LINE_BODY_LEN              ; 3553  6D 07 17
        sta  LINE_BODY_LEN              ; 3556  8D 07 17
        bcc  L355E                      ; 3559  90 03
        inc  LINE_BODY_LEN+1            ; 355B  EE 08 17

L355E:
        rts                             ; 355E  60

; SYM_FIND: linear search from PH_TAB_START for an entry whose name equals
; NAME_LEN/NAME_TEXT ($FF at $CFFF ends the table).  RESULT=1, PTR1 = entry
; if found.
SYM_FIND:
        lda  PH_TAB_START               ; 355F  AD 06 65
        sta  PTR1                       ; 3562  85 FB
        lda  PH_TAB_START+1             ; 3564  AD 07 65
        sta  PTR1H                      ; 3567  85 FC

L3569:
        ldy  #$00                       ; 3569  A0 00

L356B:
        lda  K_FF,y                     ; 356B  B9 A6 0F
        cmp  (PTR1),y                   ; 356E  D1 FB
        beq  L3576                      ; 3570  F0 04
        bcs  L3582                      ; 3572  B0 0E
        bcc  L3582                      ; 3574  90 0C

L3576:
        iny                             ; 3576  C8
        cpy  #$01                       ; 3577  C0 01
        bne  L356B                      ; 3579  D0 F0
        beq  L357D                      ; 357B  F0 00

L357D:
        lda  #$00                       ; 357D  A9 00
        sta  RESULT                     ; 357F  85 28
        rts                             ; 3581  60

L3582:
        ldy  #$00                       ; 3582  A0 00

L3584:
        lda  (PTR1),y                   ; 3584  B1 FB
        sta  a:RESULT,y                 ; 3586  99 28 00
        iny                             ; 3589  C8
        cpy  #$01                       ; 358A  C0 01
        bne  L3584                      ; 358C  D0 F6
        lda  #$0F                       ; 358E  A9 0F
        and  RESULT                     ; 3590  25 28
        sta  RESULT                     ; 3592  85 28
        clc                             ; 3594  18
        lda  RESULT                     ; 3595  A5 28
        adc  PTR1                       ; 3597  65 FB
        sta  PTR1                       ; 3599  85 FB
        bcc  L359F                      ; 359B  90 02
        inc  PTR1H                      ; 359D  E6 FC

L359F:
        ldy  #$00                       ; 359F  A0 00

L35A1:
        lda  NAME_LEN,y                 ; 35A1  B9 E6 1F
        cmp  (PTR1),y                   ; 35A4  D1 FB
        beq  L35AC                      ; 35A6  F0 04
        bcs  L35B3                      ; 35A8  B0 09
        bcc  L35B3                      ; 35AA  90 07

L35AC:
        iny                             ; 35AC  C8
        cpy  #$01                       ; 35AD  C0 01
        bne  L35A1                      ; 35AF  D0 F0
        beq  L35CF                      ; 35B1  F0 1C

L35B3:
        ldy  #$00                       ; 35B3  A0 00

L35B5:
        lda  (PTR1),y                   ; 35B5  B1 FB
        sta  a:TMP29,y                  ; 35B7  99 29 00
        iny                             ; 35BA  C8
        cpy  #$01                       ; 35BB  C0 01
        bne  L35B5                      ; 35BD  D0 F6
        inc  TMP29                      ; 35BF  E6 29
        clc                             ; 35C1  18
        lda  TMP29                      ; 35C2  A5 29
        adc  PTR1                       ; 35C4  65 FB
        sta  PTR1                       ; 35C6  85 FB
        bcc  L35CC                      ; 35C8  90 02
        inc  PTR1H                      ; 35CA  E6 FC

L35CC:
        jmp  L3569                      ; 35CC  4C 69 35

L35CF:
        inc  PTR1                       ; 35CF  E6 FB
        bne  L35D5                      ; 35D1  D0 02
        inc  PTR1H                      ; 35D3  E6 FC

L35D5:
        ldy  #$00                       ; 35D5  A0 00

L35D7:
        lda  NAME_TEXT,y                ; 35D7  B9 E7 1F
        cmp  (PTR1),y                   ; 35DA  D1 FB
        beq  L35E2                      ; 35DC  F0 04
        bcs  L35EA                      ; 35DE  B0 0A
        bcc  L35EA                      ; 35E0  90 08

L35E2:
        iny                             ; 35E2  C8
        cpy  NAME_LEN                   ; 35E3  CC E6 1F
        bne  L35D7                      ; 35E6  D0 EF
        beq  L35F9                      ; 35E8  F0 0F

L35EA:
        clc                             ; 35EA  18
        lda  NAME_LEN                   ; 35EB  AD E6 1F
        adc  PTR1                       ; 35EE  65 FB
        sta  PTR1                       ; 35F0  85 FB
        bcc  L35F6                      ; 35F2  90 02
        inc  PTR1H                      ; 35F4  E6 FC

L35F6:
        jmp  L3569                      ; 35F6  4C 69 35

L35F9:
        lda  PTR1                       ; 35F9  A5 FB
        bne  L35FF                      ; 35FB  D0 02
        dec  PTR1H                      ; 35FD  C6 FC

L35FF:
        dec  PTR1                       ; 35FF  C6 FB
        sec                             ; 3601  38
        lda  PTR1                       ; 3602  A5 FB
        sbc  RESULT                     ; 3604  E5 28
        sta  PTR1                       ; 3606  85 FB
        bcs  L360C                      ; 3608  B0 02
        dec  PTR1H                      ; 360A  C6 FC

L360C:
        lda  #$04                       ; 360C  A9 04
        cmp  TK_CLASS                   ; 360E  CD 37 20
        beq  L3617                      ; 3611  F0 04
        bcs  L3661                      ; 3613  B0 4C
        bcc  L3661                      ; 3615  90 4A

L3617:
        inc  PTR1                       ; 3617  E6 FB
        bne  L361D                      ; 3619  D0 02
        inc  PTR1H                      ; 361B  E6 FC

L361D:
        ldy  #$00                       ; 361D  A0 00

L361F:
        lda  TK_LIT_FLAG,y              ; 361F  B9 3D 20
        cmp  (PTR1),y                   ; 3622  D1 FB
        beq  L362A                      ; 3624  F0 04
        bcs  L3631                      ; 3626  B0 09
        bcc  L3631                      ; 3628  90 07

L362A:
        iny                             ; 362A  C8
        cpy  #$01                       ; 362B  C0 01
        bne  L361F                      ; 362D  D0 F0
        beq  L3659                      ; 362F  F0 28

L3631:
        lda  PTR1                       ; 3631  A5 FB
        bne  L3637                      ; 3633  D0 02
        dec  PTR1H                      ; 3635  C6 FC

L3637:
        dec  PTR1                       ; 3637  C6 FB
        clc                             ; 3639  18
        lda  RESULT                     ; 363A  A5 28
        adc  PTR1                       ; 363C  65 FB
        sta  PTR1                       ; 363E  85 FB
        bcc  L3644                      ; 3640  90 02
        inc  PTR1H                      ; 3642  E6 FC

L3644:
        inc  PTR1                       ; 3644  E6 FB
        bne  L364A                      ; 3646  D0 02
        inc  PTR1H                      ; 3648  E6 FC

L364A:
        clc                             ; 364A  18
        lda  NAME_LEN                   ; 364B  AD E6 1F
        adc  PTR1                       ; 364E  65 FB
        sta  PTR1                       ; 3650  85 FB
        bcc  L3656                      ; 3652  90 02
        inc  PTR1H                      ; 3654  E6 FC

L3656:
        jmp  L3569                      ; 3656  4C 69 35

L3659:
        lda  PTR1                       ; 3659  A5 FB
        bne  L365F                      ; 365B  D0 02
        dec  PTR1H                      ; 365D  C6 FC

L365F:
        dec  PTR1                       ; 365F  C6 FB

L3661:
        lda  #$01                       ; 3661  A9 01
        sta  RESULT                     ; 3663  85 28
        rts                             ; 3665  60

; LN_MARK_DELETED (PTR2 = record): set its type to 07.  If the line
; started a paragraph ($10 $0A <entry>) and the new line does not define
; the same paragraph (TK_PARA_ENTRY), turn that entry into a plain
; name ($35), so the paragraph no longer exists.
LN_MARK_DELETED:
        lda  PTR2                       ; 3666  A5 FD
        sta  D36F7                      ; 3668  8D F7 36
        lda  PTR2H                      ; 366B  A5 FE
        sta  D36F8                      ; 366D  8D F8 36
        lda  #$07                       ; 3670  A9 07
        sta  RESULT                     ; 3672  85 28
        ldy  #$00                       ; 3674  A0 00

L3676:
        lda  a:RESULT,y                 ; 3676  B9 28 00
        sta  (PTR2),y                   ; 3679  91 FD
        iny                             ; 367B  C8
        cpy  #$01                       ; 367C  C0 01
        bne  L3676                      ; 367E  D0 F6
        clc                             ; 3680  18
        lda  #$06                       ; 3681  A9 06
        adc  PTR2                       ; 3683  65 FD
        sta  PTR2                       ; 3685  85 FD
        bcc  L368B                      ; 3687  90 02
        inc  PTR2H                      ; 3689  E6 FE

L368B:
        lda  #$10                       ; 368B  A9 10
        sta  RESULT                     ; 368D  85 28
        ldy  #$00                       ; 368F  A0 00

L3691:
        lda  a:RESULT,y                 ; 3691  B9 28 00
        cmp  (PTR2),y                   ; 3694  D1 FD
        beq  L369C                      ; 3696  F0 04
        bcs  L36EA                      ; 3698  B0 50
        bcc  L36EA                      ; 369A  90 4E

L369C:
        iny                             ; 369C  C8
        cpy  #$01                       ; 369D  C0 01
        bne  L3691                      ; 369F  D0 F0
        beq  L36A3                      ; 36A1  F0 00

L36A3:
        clc                             ; 36A3  18
        lda  #$02                       ; 36A4  A9 02
        adc  PTR2                       ; 36A6  65 FD
        sta  PTR2                       ; 36A8  85 FD
        bcc  L36AE                      ; 36AA  90 02
        inc  PTR2H                      ; 36AC  E6 FE

L36AE:
        ldy  #$00                       ; 36AE  A0 00

L36B0:
        lda  (PTR2),y                   ; 36B0  B1 FD
        sta  D36F9,y                    ; 36B2  99 F9 36
        iny                             ; 36B5  C8
        cpy  #$02                       ; 36B6  C0 02
        bne  L36B0                      ; 36B8  D0 F6
        lda  D36F9                      ; 36BA  AD F9 36
        sta  PTR2                       ; 36BD  85 FD
        lda  D36FA                      ; 36BF  AD FA 36
        sta  PTR2H                      ; 36C2  85 FE
        lda  D36F6                      ; 36C4  AD F6 36
        cmp  PTR2H                      ; 36C7  C5 FE
        beq  L36CF                      ; 36C9  F0 04
        bcs  L36DA                      ; 36CB  B0 0D
        bcc  L36DA                      ; 36CD  90 0B

L36CF:
        lda  TK_PARA_ENTRY              ; 36CF  AD F5 36
        cmp  PTR2                       ; 36D2  C5 FD
        beq  L36EA                      ; 36D4  F0 14
        bcs  L36DA                      ; 36D6  B0 02
        bcc  L36DA                      ; 36D8  90 00

L36DA:
        lda  #$35                       ; 36DA  A9 35
        sta  RESULT                     ; 36DC  85 28
        ldy  #$00                       ; 36DE  A0 00

L36E0:
        lda  a:RESULT,y                 ; 36E0  B9 28 00
        sta  (PTR2),y                   ; 36E3  91 FD
        iny                             ; 36E5  C8
        cpy  #$01                       ; 36E6  C0 01
        bne  L36E0                      ; 36E8  D0 F6

L36EA:
        lda  D36F7                      ; 36EA  AD F7 36
        sta  PTR2                       ; 36ED  85 FD
        lda  D36F8                      ; 36EF  AD F8 36
        sta  PTR2H                      ; 36F2  85 FE
        rts                             ; 36F4  60

; Paragraph entry defined by the line being tokenised ($0000 = none)
TK_PARA_ENTRY:
        .byte $00                       ; 36F5
D36F6:
        .byte $00                       ; 36F6
D36F7:
        .byte $00                       ; 36F7
D36F8:
        .byte $00                       ; 36F8
D36F9:
        .byte $00                       ; 36F9
D36FA:
        .byte $00                       ; 36FA
D36FB:
        .byte $30                       ; 36FB
D36FC:
        .byte $52,$45,$20               ; 36FC
D36FF:
        .byte $28,$31,$46               ; 36FF
D3702:
        .byte $30                       ; 3702
D3703:
        .byte $52,$44,$45,$4C,$27,$81,$20,$20,$20,$20,$20,$71; 3703
D370F:
        .byte $31,$30,$30               ; 370F
D3712:
        .byte $0C                       ; 3712
D3713:
        .byte $00                       ; 3713

EC_RESEQUENCE:
        lda  #$02                       ; 3714  A9 02
        sta  PH_STATE                   ; 3716  8D 0E 65
        ldy  #$00                       ; 3719  A0 00
        lda  #$30                       ; 371B  A9 30

L371D:
        sta  ED_SIGNATURE,y             ; 371D  99 D8 20
        iny                             ; 3720  C8
        cpy  #$06                       ; 3721  C0 06
        bne  L371D                      ; 3723  D0 F8
        lda  PH_FIRST_REC+4             ; 3725  AD 18 65
        sta  LINE_LINK                  ; 3728  8D A1 16
        lda  PH_FIRST_REC+5             ; 372B  AD 19 65
        sta  LINE_LINK+1                ; 372E  8D A2 16

L3731:
        lda  LINE_LINK                  ; 3731  AD A1 16
        sta  K_WORD_9999+3              ; 3734  8D 16 17
        lda  LINE_LINK+1                ; 3737  AD A2 16
        sta  K_WORD_9999+4              ; 373A  8D 17 17
        lda  LINE_LINK                  ; 373D  AD A1 16
        sta  PTR1                       ; 3740  85 FB
        lda  LINE_LINK+1                ; 3742  AD A2 16
        sta  PTR1H                      ; 3745  85 FC
        ldy  #$00                       ; 3747  A0 00

L3749:
        lda  (PTR1),y                   ; 3749  B1 FB
        sta  LINE_HDR,y                 ; 374B  99 9D 16
        iny                             ; 374E  C8
        cpy  #$06                       ; 374F  C0 06
        bne  L3749                      ; 3751  D0 F6
        lda  #$03                       ; 3753  A9 03
        cmp  LINE_HDR                   ; 3755  CD 9D 16
        beq  L375E                      ; 3758  F0 04
        bcs  L375F                      ; 375A  B0 03
        bcc  L375F                      ; 375C  90 01

L375E:
        rts                             ; 375E  60

L375F:
        ldy  #$04                       ; 375F  A0 04
        ldx  #$04                       ; 3761  A2 04
        sed                             ; 3763  F8
        clc                             ; 3764  18
        dey                             ; 3765  88
        lda  ED_SIGNATURE,y             ; 3766  B9 D8 20
        eor  #$50                       ; 3769  49 50
        adc  #$31                       ; 376B  69 31
        and  #$0F                       ; 376D  29 0F
        ora  #$30                       ; 376F  09 30
        sta  ED_SIGNATURE,y             ; 3771  99 D8 20
        dex                             ; 3774  CA
        beq  L3789                      ; 3775  F0 12

L3777:
        dey                             ; 3777  88
        lda  ED_SIGNATURE,y             ; 3778  B9 D8 20
        eor  #$50                       ; 377B  49 50
        adc  #$30                       ; 377D  69 30
        and  #$0F                       ; 377F  29 0F
        ora  #$30                       ; 3781  09 30
        sta  ED_SIGNATURE,y             ; 3783  99 D8 20
        dex                             ; 3786  CA
        bne  L3777                      ; 3787  D0 EE

L3789:
        cld                             ; 3789  D8
        lda  #<ED_SIGNATURE             ; 378A  A9 D8
        sta  PTR1                       ; 378C  85 FB
        lda  #>ED_SIGNATURE             ; 378E  A9 20
        sta  PTR1H                      ; 3790  85 FC
        lda  #<LINE_NUM                 ; 3792  A9 9E
        sta  PTR2                       ; 3794  85 FD
        lda  #>LINE_NUM                 ; 3796  A9 16
        sta  PTR2H                      ; 3798  85 FE
        jsr  PACK_BCD3                  ; 379A  20 5D 1A
        lda  K_WORD_9999+3              ; 379D  AD 16 17
        sta  PTR2                       ; 37A0  85 FD
        lda  K_WORD_9999+4              ; 37A2  AD 17 17
        sta  PTR2H                      ; 37A5  85 FE
        ldy  #$00                       ; 37A7  A0 00

L37A9:
        lda  LINE_HDR,y                 ; 37A9  B9 9D 16
        sta  (PTR2),y                   ; 37AC  91 FD
        iny                             ; 37AE  C8
        cpy  #$06                       ; 37AF  C0 06
        bne  L37A9                      ; 37B1  D0 F6
        jmp  L3731                      ; 37B3  4C 31 37

EC_AUTO:
        lda  #$00                       ; 37B6  A9 00
        sta  EDIT_DIRTY                 ; 37B8  8D 9C 0E
        ldy  #$00                       ; 37BB  A0 00
        lda  #$30                       ; 37BD  A9 30

L37BF:
        sta  D36FB,y                    ; 37BF  99 FB 36
        iny                             ; 37C2  C8
        cpy  #$0E                       ; 37C3  C0 0E
        bne  L37BF                      ; 37C5  D0 F8
        lda  #$00                       ; 37C7  A9 00
        sta  TK_PIC_NEXT                ; 37C9  8D 3F 20
        lda  SCAN_PTR                   ; 37CC  AD 18 17
        sta  PTR1                       ; 37CF  85 FB
        lda  SCAN_PTR+1                 ; 37D1  AD 19 17
        sta  PTR1H                      ; 37D4  85 FC
        jsr  L2858                      ; 37D6  20 58 28
        lda  #$02                       ; 37D9  A9 02
        cmp  TK_CLASS                   ; 37DB  CD 37 20
        beq  L37F3                      ; 37DE  F0 13
        bcs  L37E4                      ; 37E0  B0 02
        bcc  L37E4                      ; 37E2  90 00

L37E4:
        lda  #$00                       ; 37E4  A9 00
        cmp  TK_CLASS                   ; 37E6  CD 37 20
        beq  L37F2                      ; 37E9  F0 07
        bcs  L37EF                      ; 37EB  B0 02
        bcc  L37EF                      ; 37ED  90 00

L37EF:
        jsr  ED_INVALID_ENTRY           ; 37EF  20 F7 24

L37F2:
        rts                             ; 37F2  60

L37F3:
        lda  #$03                       ; 37F3  A9 03
        cmp  NAME_LEN                   ; 37F5  CD E6 1F
        beq  L37FE                      ; 37F8  F0 04
        bcs  L37FE                      ; 37FA  B0 02
        bcc  L37EF                      ; 37FC  90 F1

L37FE:
        lda  #$00                       ; 37FE  A9 00
        cmp  TK_FRAC_DIGITS             ; 3800  CD 3C 20
        beq  L3809                      ; 3803  F0 04
        bcs  L37EF                      ; 3805  B0 E8
        bcc  L37EF                      ; 3807  90 E6

L3809:
        jsr  L3441                      ; 3809  20 41 34
        lda  SCAN_PTR                   ; 380C  AD 18 17
        sta  PTR1                       ; 380F  85 FB
        lda  SCAN_PTR+1                 ; 3811  AD 19 17
        sta  PTR1H                      ; 3814  85 FC
        jsr  L2858                      ; 3816  20 58 28
        lda  #$00                       ; 3819  A9 00
        cmp  TK_CLASS                   ; 381B  CD 37 20
        beq  L3824                      ; 381E  F0 04
        bcs  L37EF                      ; 3820  B0 CD
        bcc  L37EF                      ; 3822  90 CB

L3824:
        lda  #<LINE_NUM                 ; 3824  A9 9E
        sta  PTR1                       ; 3826  85 FB
        lda  #>LINE_NUM                 ; 3828  A9 16
        sta  PTR1H                      ; 382A  85 FC
        lda  #<D36FC                    ; 382C  A9 FC
        sta  PTR2                       ; 382E  85 FD
        lda  #>D36FC                    ; 3830  A9 36
        sta  PTR2H                      ; 3832  85 FE
        jsr  UNPACK_BCD3                ; 3834  20 AC 1A
        ldy  #$00                       ; 3837  A0 00

L3839:
        lda  D370F,y                    ; 3839  B9 0F 37
        cmp  D36FF,y                    ; 383C  D9 FF 36
        beq  L3845                      ; 383F  F0 04
        bcs  L384C                      ; 3841  B0 09
        bcc  L37EF                      ; 3843  90 AA

L3845:
        iny                             ; 3845  C8
        cpy  #$03                       ; 3846  C0 03
        bne  L3839                      ; 3848  D0 EF
        beq  L3861                      ; 384A  F0 15

L384C:
        ldy  #$00                       ; 384C  A0 00

L384E:
        lda  NUMBUF,y                   ; 384E  B9 7B 0F
        cmp  D36FF,y                    ; 3851  D9 FF 36
        beq  L385A                      ; 3854  F0 04
        bcs  L3861                      ; 3856  B0 09
        bcc  L3861                      ; 3858  90 07

L385A:
        iny                             ; 385A  C8
        cpy  #$03                       ; 385B  C0 03
        bne  L384E                      ; 385D  D0 EF
        beq  L37EF                      ; 385F  F0 8E

L3861:
        lda  #$01                       ; 3861  A9 01
        sta  EDIT_DIRTY                 ; 3863  8D 9C 0E
        rts                             ; 3866  60

; TK_C3_COMMENT: store the whole line as a type-01 text record (ends in CR)
TK_C3_COMMENT:
        lda  #$01                       ; 3867  A9 01
        sta  LINE_HDR                   ; 3869  8D 9D 16
        lda  #<LINE_BODY                ; 386C  A9 A3
        sta  PTR2                       ; 386E  85 FD
        lda  #>LINE_BODY                ; 3870  A9 16
        sta  PTR2H                      ; 3872  85 FE
        lda  #<INBUF                    ; 3874  A9 D9
        sta  PTR1                       ; 3876  85 FB
        lda  #>INBUF                    ; 3878  A9 0E
        sta  PTR1H                      ; 387A  85 FC
        clc                             ; 387C  18
        lda  #$06                       ; 387D  A9 06
        adc  PTR1                       ; 387F  65 FB
        sta  PTR1                       ; 3881  85 FB
        bcc  L3887                      ; 3883  90 02
        inc  PTR1H                      ; 3885  E6 FC

L3887:
        inc  LINE_BODY_LEN              ; 3887  EE 07 17
        ldy  #$00                       ; 388A  A0 00

L388C:
        lda  (PTR1),y                   ; 388C  B1 FB
        sta  (PTR2),y                   ; 388E  91 FD
        iny                             ; 3890  C8
        cpy  #$01                       ; 3891  C0 01
        bne  L388C                      ; 3893  D0 F7
        ldy  #$00                       ; 3895  A0 00

L3897:
        lda  K_CR,y                     ; 3897  B9 A5 0F
        cmp  (PTR1),y                   ; 389A  D1 FB
        beq  L38A2                      ; 389C  F0 04
        bcs  L38A9                      ; 389E  B0 09
        bcc  L38A9                      ; 38A0  90 07

L38A2:
        iny                             ; 38A2  C8
        cpy  #$01                       ; 38A3  C0 01
        bne  L3897                      ; 38A5  D0 F0
        beq  L38B8                      ; 38A7  F0 0F

L38A9:
        inc  PTR1                       ; 38A9  E6 FB
        bne  L38AF                      ; 38AB  D0 02
        inc  PTR1H                      ; 38AD  E6 FC

L38AF:
        inc  PTR2                       ; 38AF  E6 FD
        bne  L38B5                      ; 38B1  D0 02
        inc  PTR2H                      ; 38B3  E6 FE

L38B5:
        jmp  L3887                      ; 38B5  4C 87 38

L38B8:
        rts                             ; 38B8  60

; TK_INDENT: a word in Area B after 2+ spaces gets $Dn bytes (n = spaces,
; $DF per 15), so the listing keeps the indentation
TK_INDENT:
        lda  #$0C                       ; 38B9  A9 0C
        cmp  TK_WORD_COL                ; 38BB  CD 39 20
        beq  L38C4                      ; 38BE  F0 04
        bcs  L38C4                      ; 38C0  B0 02
        bcc  L38C5                      ; 38C2  90 01

L38C4:
        rts                             ; 38C4  60

L38C5:
        lda  #$01                       ; 38C5  A9 01
        cmp  TK_CLASS+1                 ; 38C7  CD 38 20
        beq  L38C4                      ; 38CA  F0 F8
        bcs  L38C4                      ; 38CC  B0 F6
        bcc  L38D0                      ; 38CE  90 00

L38D0:
        lda  TK_CLASS+1                 ; 38D0  AD 38 20
        sta  RESULT                     ; 38D3  85 28

L38D5:
        lda  #$D0                       ; 38D5  A9 D0
        sta  TMP29                      ; 38D7  85 29
        lda  #$0F                       ; 38D9  A9 0F
        cmp  RESULT                     ; 38DB  C5 28
        beq  L3909                      ; 38DD  F0 2A
        bcs  L3909                      ; 38DF  B0 28
        bcc  L38E3                      ; 38E1  90 00

L38E3:
        sec                             ; 38E3  38
        lda  RESULT                     ; 38E4  A5 28
        sbc  #$0F                       ; 38E6  E9 0F
        sta  RESULT                     ; 38E8  85 28
        clc                             ; 38EA  18
        lda  #$0F                       ; 38EB  A9 0F
        adc  TMP29                      ; 38ED  65 29
        sta  TMP29                      ; 38EF  85 29
        ldy  #$00                       ; 38F1  A0 00

L38F3:
        lda  a:TMP29,y                  ; 38F3  B9 29 00
        sta  (PTR2),y                   ; 38F6  91 FD
        iny                             ; 38F8  C8
        cpy  #$01                       ; 38F9  C0 01
        bne  L38F3                      ; 38FB  D0 F6
        inc  LINE_BODY_LEN              ; 38FD  EE 07 17
        inc  PTR2                       ; 3900  E6 FD
        bne  L3906                      ; 3902  D0 02
        inc  PTR2H                      ; 3904  E6 FE

L3906:
        jmp  L38D5                      ; 3906  4C D5 38

L3909:
        clc                             ; 3909  18
        lda  RESULT                     ; 390A  A5 28
        adc  TMP29                      ; 390C  65 29
        sta  TMP29                      ; 390E  85 29
        ldy  #$00                       ; 3910  A0 00

L3912:
        lda  a:TMP29,y                  ; 3912  B9 29 00
        sta  (PTR2),y                   ; 3915  91 FD
        iny                             ; 3917  C8
        cpy  #$01                       ; 3918  C0 01
        bne  L3912                      ; 391A  D0 F6
        inc  LINE_BODY_LEN              ; 391C  EE 07 17
        inc  PTR2                       ; 391F  E6 FD
        bne  L3925                      ; 3921  D0 02
        inc  PTR2H                      ; 3923  E6 FE

L3925:
        rts                             ; 3925  60
D3926:
        .byte $08,$0A,$32,$39,$4A,$00,$F3,$11,$00,$00,$53,$08; 3926
M3932:
        .byte "SR32 W",$15,"GSR34 WD"   ; 3932
M3941:
        .byte "GSR35 W",$8E,"GSR36 W",$A8,"GSR37 W",$B3,"GSR38 W",$CD,"GSR39 W",$D8,"GSR40 W",$F2,"GSR41 X",$04,"GSR",$0D; 3941

L397D:
        nop                             ; 397D  EA
        ldx  #$10                       ; 397E  A2 10
        jsr  CHKOUT                     ; 3980  20 C9 FF
        lda  #$53                       ; 3983  A9 53
        jsr  CHROUT                     ; 3985  20 D2 FF
        lda  #$08                       ; 3988  A9 08
        jsr  CHROUT                     ; 398A  20 D2 FF
        lda  #$3A                       ; 398D  A9 3A
        jsr  CHROUT                     ; 398F  20 D2 FF
        ldy  #$00                       ; 3992  A0 00

L3994:
        lda  DOSNAME,y                  ; 3994  B9 F3 11
        jsr  CHROUT                     ; 3997  20 D2 FF
        iny                             ; 399A  C8
        cpy  DOSNAME_LEN                ; 399B  CC F2 11
        bne  L3994                      ; 399E  D0 F4
        jsr  CLRCHN                     ; 39A0  20 CC FF
        lda  #$08                       ; 39A3  A9 08
        sta  IOB                        ; 39A5  8D 35 0B
        lda  #$08                       ; 39A8  A9 08
        sta  IOB_DRIVE                  ; 39AA  8D 40 0B
        jsr  IO_DONE                    ; 39AD  20 40 0D
        bcs  L39B8                      ; 39B0  B0 06
        lda  #$00                       ; 39B2  A9 00
        sta  RESULT                     ; 39B4  85 28
        nop                             ; 39B6  EA
        rts                             ; 39B7  60

L39B8:
        lda  #$01                       ; 39B8  A9 01
        sta  RESULT                     ; 39BA  85 28
        nop                             ; 39BC  EA
        rts                             ; 39BD  60
ED_KEYWORDS:
        .byte 4,"LIST"                  ; 39BE
        .word EC_LIST_L
        .byte 1,"L"                     ; 39C5
        .word EC_LIST_L
        .byte 4,"EXIT"                  ; 39C9
        .word EC_EXIT
        .byte 6,"DELETE"                ; 39D0
        .word EC_DELETE
        .byte 5,"PDESC"                 ; 39D9
        .word EC_PDESC
        .byte 4,"PSYM"                  ; 39E1
        .word EC_PSYM
        .byte 4,"EBRK"                  ; 39E8
        .word FATAL_SCREEN+1
        .byte 6,"SYNTAX"                ; 39EF
        .word EDIT_COMPILE
        .byte 4,"AUTO"                  ; 39F8
        .word EC_AUTO
        .byte 10,"RESEQUENCE"           ; 39FF
        .word EC_RESEQUENCE
        .byte 8,"PRINT-ON"              ; 3A0C
        .word CMD_PRINT_ON
        .byte 9,"PRINT-OFF"             ; 3A17
        .word CMD_PRINT_OFF
        .byte 4,"SAVE"                  ; 3A23
        .word CMD_SAVE
        .byte 9,"DIRECTORY"             ; 3A2A
        .word EC_DIRECTORY_DIR
        .byte 3,"DIR"                   ; 3A36
        .word EC_DIRECTORY_DIR
K3A3C:
        .byte $FF                       ; 3A3C
D3A3D:
        .byte $00                       ; 3A3D
D3A3E:
        .byte $00                       ; 3A3E
D3A3F:
        .byte $58                       ; 3A3F
D3A40:
        .byte "0123456789ABCDEF"        ; 3A40

L3A50:
        lda  #<OUTBUF                   ; 3A50  A9 2A
        sta  PTR2                       ; 3A52  85 FD
        lda  #>OUTBUF                   ; 3A54  A9 0F
        sta  PTR2H                      ; 3A56  85 FE
        lda  #<D3A3D                    ; 3A58  A9 3D
        sta  PTR1                       ; 3A5A  85 FB
        lda  #>D3A3D                    ; 3A5C  A9 3A
        sta  PTR1H                      ; 3A5E  85 FC
        jsr  L3AA6                      ; 3A60  20 A6 3A
        inc  PTR1                       ; 3A63  E6 FB
        bne  L3A69                      ; 3A65  D0 02
        inc  PTR1H                      ; 3A67  E6 FC

L3A69:
        jsr  L3AA6                      ; 3A69  20 A6 3A
        ldy  #$00                       ; 3A6C  A0 00

L3A6E:
        lda  K_SPACE,y                  ; 3A6E  B9 92 0F
        sta  (PTR2),y                   ; 3A71  91 FD
        iny                             ; 3A73  C8
        cpy  #$01                       ; 3A74  C0 01
        bne  L3A6E                      ; 3A76  D0 F6
        inc  PTR2                       ; 3A78  E6 FD
        bne  L3A7E                      ; 3A7A  D0 02
        inc  PTR2H                      ; 3A7C  E6 FE

L3A7E:
        lda  D3A3D                      ; 3A7E  AD 3D 3A
        sta  PTR1                       ; 3A81  85 FB
        lda  D3A3E                      ; 3A83  AD 3E 3A
        sta  PTR1H                      ; 3A86  85 FC

L3A88:
        jsr  L3AA6                      ; 3A88  20 A6 3A
        inc  PTR1                       ; 3A8B  E6 FB
        bne  L3A91                      ; 3A8D  D0 02
        inc  PTR1H                      ; 3A8F  E6 FC

L3A91:
        dec  D3A3F                      ; 3A91  CE 3F 3A
        bne  L3A88                      ; 3A94  D0 F2
        ldy  #$00                       ; 3A96  A0 00

L3A98:
        lda  K_CR,y                     ; 3A98  B9 A5 0F
        sta  (PTR2),y                   ; 3A9B  91 FD
        iny                             ; 3A9D  C8
        cpy  #$01                       ; 3A9E  C0 01
        bne  L3A98                      ; 3AA0  D0 F6
        jsr  PRINT_OUTBUF               ; 3AA2  20 17 1B
        rts                             ; 3AA5  60

L3AA6:
        ldy  #$00                       ; 3AA6  A0 00

L3AA8:
        lda  (PTR1),y                   ; 3AA8  B1 FB
        sta  a:RESULT,y                 ; 3AAA  99 28 00
        iny                             ; 3AAD  C8
        cpy  #$01                       ; 3AAE  C0 01
        bne  L3AA8                      ; 3AB0  D0 F6
        lsr  RESULT                     ; 3AB2  46 28
        lsr  RESULT                     ; 3AB4  46 28
        lsr  RESULT                     ; 3AB6  46 28
        lsr  RESULT                     ; 3AB8  46 28
        lda  #<D3A40                    ; 3ABA  A9 40
        sta  W62                        ; 3ABC  85 62
        lda  #>D3A40                    ; 3ABE  A9 3A
        sta  W63                        ; 3AC0  85 63
        clc                             ; 3AC2  18
        lda  RESULT                     ; 3AC3  A5 28
        adc  W62                        ; 3AC5  65 62
        sta  W62                        ; 3AC7  85 62
        bcc  L3ACD                      ; 3AC9  90 02
        inc  W63                        ; 3ACB  E6 63

L3ACD:
        ldy  #$00                       ; 3ACD  A0 00

L3ACF:
        lda  (W62),y                    ; 3ACF  B1 62
        sta  (PTR2),y                   ; 3AD1  91 FD
        iny                             ; 3AD3  C8
        cpy  #$01                       ; 3AD4  C0 01
        bne  L3ACF                      ; 3AD6  D0 F7
        inc  PTR2                       ; 3AD8  E6 FD
        bne  L3ADE                      ; 3ADA  D0 02
        inc  PTR2H                      ; 3ADC  E6 FE

L3ADE:
        ldy  #$00                       ; 3ADE  A0 00

L3AE0:
        lda  (PTR1),y                   ; 3AE0  B1 FB
        sta  a:RESULT,y                 ; 3AE2  99 28 00
        iny                             ; 3AE5  C8
        cpy  #$01                       ; 3AE6  C0 01
        bne  L3AE0                      ; 3AE8  D0 F6
        lda  #$0F                       ; 3AEA  A9 0F
        and  RESULT                     ; 3AEC  25 28
        sta  RESULT                     ; 3AEE  85 28
        lda  #<D3A40                    ; 3AF0  A9 40
        sta  W62                        ; 3AF2  85 62
        lda  #>D3A40                    ; 3AF4  A9 3A
        sta  W63                        ; 3AF6  85 63
        clc                             ; 3AF8  18
        lda  RESULT                     ; 3AF9  A5 28
        adc  W62                        ; 3AFB  65 62
        sta  W62                        ; 3AFD  85 62
        bcc  L3B03                      ; 3AFF  90 02
        inc  W63                        ; 3B01  E6 63

L3B03:
        ldy  #$00                       ; 3B03  A0 00

L3B05:
        lda  (W62),y                    ; 3B05  B1 62
        sta  (PTR2),y                   ; 3B07  91 FD
        iny                             ; 3B09  C8
        cpy  #$01                       ; 3B0A  C0 01
        bne  L3B05                      ; 3B0C  D0 F7
        inc  PTR2                       ; 3B0E  E6 FD
        bne  L3B14                      ; 3B10  D0 02
        inc  PTR2H                      ; 3B12  E6 FE

L3B14:
        rts                             ; 3B14  60

EC_PDESC:
        lda  #$01                       ; 3B15  A9 01
        cmp  LIB_FLAG_171A              ; 3B17  CD 1A 17
        beq  L3B20                      ; 3B1A  F0 04
        bcs  L3B24                      ; 3B1C  B0 06
        bcc  L3B24                      ; 3B1E  90 04

L3B20:
        dec  LIB_FLAG_171A              ; 3B20  CE 1A 17
        rts                             ; 3B23  60

L3B24:
        inc  LIB_FLAG_171A              ; 3B24  EE 1A 17
        rts                             ; 3B27  60
D3B28:
        .byte $00                       ; 3B28
D3B29:
        .byte $00                       ; 3B29

L3B2A:
        lda  D3B28                      ; 3B2A  AD 28 3B
        sta  D3A3D                      ; 3B2D  8D 3D 3A
        lda  D3B29                      ; 3B30  AD 29 3B
        sta  D3A3E                      ; 3B33  8D 3E 3A
        lda  #$06                       ; 3B36  A9 06
        sta  D3A3F                      ; 3B38  8D 3F 3A
        jsr  L3A50                      ; 3B3B  20 50 3A
        clc                             ; 3B3E  18
        lda  #$06                       ; 3B3F  A9 06
        adc  D3B28                      ; 3B41  6D 28 3B
        sta  D3B28                      ; 3B44  8D 28 3B
        bcc  L3B4C                      ; 3B47  90 03
        inc  D3B29                      ; 3B49  EE 29 3B

L3B4C:
        lda  D3B28                      ; 3B4C  AD 28 3B
        sta  PTR1                       ; 3B4F  85 FB
        lda  D3B29                      ; 3B51  AD 29 3B
        sta  PTR1H                      ; 3B54  85 FC
        ldy  #$00                       ; 3B56  A0 00

L3B58:
        lda  (PTR1),y                   ; 3B58  B1 FB
        sta  a:RESULT,y                 ; 3B5A  99 28 00
        iny                             ; 3B5D  C8
        cpy  #$01                       ; 3B5E  C0 01
        bne  L3B58                      ; 3B60  D0 F6
        lda  #$08                       ; 3B62  A9 08
        cmp  RESULT                     ; 3B64  C5 28
        beq  L3B6D                      ; 3B66  F0 05
        bcs  L3B6C                      ; 3B68  B0 02
        bcc  L3B6D                      ; 3B6A  90 01

L3B6C:
        rts                             ; 3B6C  60

L3B6D:
        lda  #$0A                       ; 3B6D  A9 0A
        cmp  RESULT                     ; 3B6F  C5 28
        beq  L3B77                      ; 3B71  F0 04
        bcs  L3BA1                      ; 3B73  B0 2C
        bcc  L3BA1                      ; 3B75  90 2A

L3B77:
        lda  PTR1                       ; 3B77  A5 FB
        sta  D3A3D                      ; 3B79  8D 3D 3A
        lda  PTR1H                      ; 3B7C  A5 FC
        sta  D3A3E                      ; 3B7E  8D 3E 3A
        lda  #$03                       ; 3B81  A9 03
        sta  D3A3F                      ; 3B83  8D 3F 3A
        clc                             ; 3B86  18
        lda  #$03                       ; 3B87  A9 03
        adc  PTR1                       ; 3B89  65 FB
        sta  PTR1                       ; 3B8B  85 FB
        bcc  L3B91                      ; 3B8D  90 02
        inc  PTR1H                      ; 3B8F  E6 FC

L3B91:
        lda  PTR1                       ; 3B91  A5 FB
        sta  D3B28                      ; 3B93  8D 28 3B
        lda  PTR1H                      ; 3B96  A5 FC
        sta  D3B29                      ; 3B98  8D 29 3B
        jsr  L3A50                      ; 3B9B  20 50 3A
        jmp  L3B4C                      ; 3B9E  4C 4C 3B

L3BA1:
        lda  PTR1                       ; 3BA1  A5 FB
        sta  D3A3D                      ; 3BA3  8D 3D 3A
        lda  PTR1H                      ; 3BA6  A5 FC
        sta  D3A3E                      ; 3BA8  8D 3E 3A
        lda  #$01                       ; 3BAB  A9 01
        sta  D3A3F                      ; 3BAD  8D 3F 3A
        inc  PTR1                       ; 3BB0  E6 FB
        bne  L3BB6                      ; 3BB2  D0 02
        inc  PTR1H                      ; 3BB4  E6 FC

L3BB6:
        jmp  L3B91                      ; 3BB6  4C 91 3B

EC_PSYM:
        lda  PH_TAB_START               ; 3BB9  AD 06 65
        sta  D3B28                      ; 3BBC  8D 28 3B
        lda  PH_TAB_START+1             ; 3BBF  AD 07 65
        sta  D3B29                      ; 3BC2  8D 29 3B

L3BC5:
        lda  D3B28                      ; 3BC5  AD 28 3B
        sta  PTR1                       ; 3BC8  85 FB
        lda  D3B29                      ; 3BCA  AD 29 3B
        sta  PTR1H                      ; 3BCD  85 FC
        ldy  #$00                       ; 3BCF  A0 00

L3BD1:
        lda  K_FF,y                     ; 3BD1  B9 A6 0F
        cmp  (PTR1),y                   ; 3BD4  D1 FB
        beq  L3BDC                      ; 3BD6  F0 04
        bcs  L3BE4                      ; 3BD8  B0 0A
        bcc  L3BE4                      ; 3BDA  90 08

L3BDC:
        iny                             ; 3BDC  C8
        cpy  #$01                       ; 3BDD  C0 01
        bne  L3BD1                      ; 3BDF  D0 F0
        beq  L3BE3                      ; 3BE1  F0 00

L3BE3:
        rts                             ; 3BE3  60

L3BE4:
        lda  PTR1                       ; 3BE4  A5 FB
        sta  D3A3D                      ; 3BE6  8D 3D 3A
        lda  PTR1H                      ; 3BE9  A5 FC
        sta  D3A3E                      ; 3BEB  8D 3E 3A
        ldy  #$00                       ; 3BEE  A0 00

L3BF0:
        lda  (PTR1),y                   ; 3BF0  B1 FB
        sta  D3A3F,y                    ; 3BF2  99 3F 3A
        iny                             ; 3BF5  C8
        cpy  #$01                       ; 3BF6  C0 01
        bne  L3BF0                      ; 3BF8  D0 F6
        lda  #$0F                       ; 3BFA  A9 0F
        and  D3A3F                      ; 3BFC  2D 3F 3A
        sta  D3A3F                      ; 3BFF  8D 3F 3A
        clc                             ; 3C02  18
        lda  D3A3F                      ; 3C03  AD 3F 3A
        adc  PTR1                       ; 3C06  65 FB
        sta  PTR1                       ; 3C08  85 FB
        bcc  L3C0E                      ; 3C0A  90 02
        inc  PTR1H                      ; 3C0C  E6 FC

L3C0E:
        lda  PTR1                       ; 3C0E  A5 FB
        sta  D3B28                      ; 3C10  8D 28 3B
        lda  PTR1H                      ; 3C13  A5 FC
        sta  D3B29                      ; 3C15  8D 29 3B
        jsr  L3A50                      ; 3C18  20 50 3A
        lda  D3B28                      ; 3C1B  AD 28 3B
        sta  PTR1                       ; 3C1E  85 FB
        lda  D3B29                      ; 3C20  AD 29 3B
        sta  PTR1H                      ; 3C23  85 FC
        ldy  #$00                       ; 3C25  A0 00

L3C27:
        lda  (PTR1),y                   ; 3C27  B1 FB
        sta  D3A3F,y                    ; 3C29  99 3F 3A
        iny                             ; 3C2C  C8
        cpy  #$01                       ; 3C2D  C0 01
        bne  L3C27                      ; 3C2F  D0 F6
        inc  D3A3F                      ; 3C31  EE 3F 3A
        lda  PTR1                       ; 3C34  A5 FB
        sta  D3A3D                      ; 3C36  8D 3D 3A
        lda  PTR1H                      ; 3C39  A5 FC
        sta  D3A3E                      ; 3C3B  8D 3E 3A
        clc                             ; 3C3E  18
        lda  D3A3F                      ; 3C3F  AD 3F 3A
        adc  PTR1                       ; 3C42  65 FB
        sta  PTR1                       ; 3C44  85 FB
        bcc  L3C4A                      ; 3C46  90 02
        inc  PTR1H                      ; 3C48  E6 FC

L3C4A:
        lda  PTR1                       ; 3C4A  A5 FB
        sta  D3B28                      ; 3C4C  8D 28 3B
        lda  PTR1H                      ; 3C4F  A5 FC
        sta  D3B29                      ; 3C51  8D 29 3B
        jsr  L3A50                      ; 3C54  20 50 3A
        jmp  L3BC5                      ; 3C57  4C C5 3B
M3C5A:
        .byte "**REMOVE VS64COBOL DISK AND INSERT YOUR DISK ENTER ANY KEY TO CONTINUE",$0D; 3C5A

ED_SWAP_PROMPT:
        lda  #<M3C5A                    ; 3CA1  A9 5A
        sta  PTR1                       ; 3CA3  85 FB
        lda  #>M3C5A                    ; 3CA5  A9 3C
        sta  PTR1H                      ; 3CA7  85 FC
        jsr  PRINT_LINE                 ; 3CA9  20 0B 1B
        ldx  #<FCB_KBD                  ; 3CAC  A2 B5
        ldy  #>FCB_KBD                  ; 3CAE  A0 0E
        jsr  IO_GETKEY                  ; 3CB0  20 7A 0D
        bcs  L3CB6                      ; 3CB3  B0 01
        rts                             ; 3CB5  60

L3CB6:
        brk                             ; 3CB6  00
D3CB7:
        .byte $08,$0A,$C3,$3C,$FE,$00,$F3,$11,$00,$00,$53,$08; 3CB7
D3CC3:
        .byte $43,$52,$49,$50,$18,$7B,$49,$53,$44,$45,$43,$50,$32,$57,$49,$53; 3CC3
        .byte $4C,$49,$54,$31,$33,$8B,$49,$53,$4C,$49,$54,$32,$33,$C9,$49,$53; 3CD3
        .byte $4E,$4C,$32,$20,$33,$DF,$49,$53,$4E,$4C,$49,$54,$33,$62,$49,$53; 3CE3
        .byte $50,$45,$52,$20,$2A,$C4,$49,$53,$50,$45,$52,$45,$2B,$B3,$49,$53; 3CF3
        .byte $52,$45,$50,$20,$11,$D8,$49,$53,$52,$57,$44,$20,$33,$30,$49,$53; 3D03
        .byte $53,$50,$20,$20,$29,$DD,$4A,$41,$44,$50,$31,$20,$47,$84,$4A,$43; 3D13
        .byte $41,$4C,$45,$52,$33,$FC,$4A,$43,$4D,$44,$31,$20,$2A,$66,$4A,$43; 3D23
        .byte $54,$31,$35,$20,$53,$22,$4A,$43,$54,$34,$20,$20,$52,$A7,$4A,$43; 3D33
        .byte $54,$4C,$50,$20,$53,$25,$4A,$45,$44,$4C,$50,$20,$23,$93; 3D43
D3D51:
        .byte $4A,$45,$44,$4F,$43,$45,$22,$B1,$4A,$45,$53,$54,$52,$20,$2B,$3B; 3D51
        .byte $4A,$45,$53,$54,$52,$31,$2B,$66,$4A,$45,$53,$54,$52,$32,$2B,$B0; 3D61
        .byte $4A,$49,$45,$4E,$44,$20,$25,$A1,$4A,$49,$53,$38,$31,$20,$29,$F2; 3D71
        .byte $4A,$4A,$53,$54,$20,$20,$22,$A5,$4A,$4D,$4B,$49,$4E,$20,$31,$41; 3D81
        .byte $4A,$4D,$4B,$49,$4E,$56,$32,$44,$4A,$4E,$43,$4F,$4C,$20,$28,$DB; 3D91
        .byte $4A,$50,$44,$34,$20,$20,$3E,$98,$4A,$50,$44,$35,$20,$20,$3E,$9B; 3DA1
        .byte $4A,$50,$49,$43,$32,$35,$43,$B0,$4A,$50,$50,$51,$31,$30,$2C,$6B; 3DB1
D3DC1:
        .byte $4A,$50,$50               ; 3DC1
D3DC4:
        .byte $51,$38,$20,$2C,$4F,$4A,$50,$52,$54,$44,$20,$54,$0C,$4A,$53,$50; 3DC4
        .byte $49,$43,$45,$4A,$80,$4A,$53,$50,$56; 3DD4
D3DDD:
        .byte $31                       ; 3DDD
D3DDE:
        .byte $35                       ; 3DDE
M3DDF:
        .byte "**DIRECTORY",$0D         ; 3DDF
D3DEB:
        .byte $54,$4F,$54,$41,$4C,$20,$42,$4C,$4F,$43,$4B,$53,$0D; 3DEB
D3DF8:
        .byte $42,$4C,$4F,$43,$4B,$53,$20,$46,$52,$45,$45,$0D; 3DF8
D3E04:
        .byte "SEQ "                    ; 3E04
D3E08:
        .byte "PROG"                    ; 3E08
D3E0C:
        .byte "USER"                    ; 3E0C
D3E10:
        .byte "REL "                    ; 3E10
D3E14:
        .byte $52,$4C                   ; 3E14
D3E16:
        .byte $50,$2B,$F3               ; 3E16
D3E19:
        .byte $4A,$53,$54               ; 3E19
D3E1C:
        .byte $58,$20,$20               ; 3E1C

EC_DIRECTORY_DIR:
        jsr  IO_RESET                   ; 3E1F  20 1E 17
        lda  #<(L2400+1)                ; 3E22  A9 01
        sta  DOSNAME_LEN                ; 3E24  8D F2 11
        lda  #>(L2400+1)                ; 3E27  A9 24
        sta  DOSNAME                    ; 3E29  8D F3 11
        lda  #$52                       ; 3E2C  A9 52
        sta  RESULT                     ; 3E2E  85 28
        lda  #<D3CB7                    ; 3E30  A9 B7
        sta  PTR1                       ; 3E32  85 FB
        lda  #>D3CB7                    ; 3E34  A9 3C
        sta  PTR1H                      ; 3E36  85 FC
        jsr  BUILD_SEQ_FCB              ; 3E38  20 93 15
        ldx  #<SEQ_FCB                  ; 3E3B  A2 E3
        ldy  #>SEQ_FCB                  ; 3E3D  A0 19
        jsr  IO_OPEN                    ; 3E3F  20 BB 0B
        bcs  L3E9B                      ; 3E42  B0 57
        ldy  #$00                       ; 3E44  A0 00
        lda  K_ZERO                     ; 3E46  AD A2 0F

L3E49:
        sta  D3E19,y                    ; 3E49  99 19 3E
        iny                             ; 3E4C  C8
        cpy  #$03                       ; 3E4D  C0 03
        bne  L3E49                      ; 3E4F  D0 F8
        lda  #<M3DDF                    ; 3E51  A9 DF
        sta  PTR1                       ; 3E53  85 FB
        lda  #>M3DDF                    ; 3E55  A9 3D
        sta  PTR1H                      ; 3E57  85 FC
        jsr  PRINT_LINE                 ; 3E59  20 0B 1B
        lda  #<K_CR                     ; 3E5C  A9 A5
        sta  PTR1                       ; 3E5E  85 FB
        lda  #>K_CR                     ; 3E60  A9 0F
        sta  PTR1H                      ; 3E62  85 FC
        jsr  PRINT_LINE                 ; 3E64  20 0B 1B
        ldx  #<SEQ_FCB                  ; 3E67  A2 E3
        ldy  #>SEQ_FCB                  ; 3E69  A0 19
        jsr  IO_READ                    ; 3E6B  20 12 0C
        bcs  L3E9B                      ; 3E6E  B0 2B
        ldy  #$00                       ; 3E70  A0 00

L3E72:
        lda  D3D51,y                    ; 3E72  B9 51 3D
        sta  OUTBUF,y                   ; 3E75  99 2A 0F
        iny                             ; 3E78  C8
        cpy  #$17                       ; 3E79  C0 17
        bne  L3E72                      ; 3E7B  D0 F5
        lda  K_CR                       ; 3E7D  AD A5 0F
        sta  OUTBUF+23                  ; 3E80  8D 41 0F
        jsr  L3FB7                      ; 3E83  20 B7 3F
        jsr  L4091                      ; 3E86  20 91 40

L3E89:
        ldx  #<SEQ_FCB                  ; 3E89  A2 E3
        ldy  #>SEQ_FCB                  ; 3E8B  A0 19
        jsr  IO_READ                    ; 3E8D  20 12 0C
        bcs  L3E98                      ; 3E90  B0 06
        jsr  L3F0B                      ; 3E92  20 0B 3F
        jmp  L3E89                      ; 3E95  4C 89 3E

L3E98:
        jmp  L3EF9                      ; 3E98  4C F9 3E

L3E9B:
        jmp  L3F04                      ; 3E9B  4C 04 3F

L3E9E:
        lda  K_CR                       ; 3E9E  AD A5 0F
        sta  OUTBUF                     ; 3EA1  8D 2A 0F
        jsr  L3FB7                      ; 3EA4  20 B7 3F
        ldy  #$00                       ; 3EA7  A0 00

L3EA9:
        lda  D3E19,y                    ; 3EA9  B9 19 3E
        sta  OUTBUF,y                   ; 3EAC  99 2A 0F
        iny                             ; 3EAF  C8
        cpy  #$03                       ; 3EB0  C0 03
        bne  L3EA9                      ; 3EB2  D0 F5
        ldy  #$00                       ; 3EB4  A0 00

L3EB6:
        lda  D3DEB,y                    ; 3EB6  B9 EB 3D
        sta  OUTBUF+4,y                 ; 3EB9  99 2E 0F
        iny                             ; 3EBC  C8
        cpy  #$0D                       ; 3EBD  C0 0D
        bne  L3EB6                      ; 3EBF  D0 F5
        jsr  L3FB7                      ; 3EC1  20 B7 3F
        ldy  #$00                       ; 3EC4  A0 00

L3EC6:
        lda  D3E1C,y                    ; 3EC6  B9 1C 3E
        sta  OUTBUF,y                   ; 3EC9  99 2A 0F
        iny                             ; 3ECC  C8
        cpy  #$03                       ; 3ECD  C0 03
        bne  L3EC6                      ; 3ECF  D0 F5
        ldy  #$00                       ; 3ED1  A0 00

L3ED3:
        lda  D3DF8,y                    ; 3ED3  B9 F8 3D
        sta  OUTBUF+4,y                 ; 3ED6  99 2E 0F
        iny                             ; 3ED9  C8
        cpy  #$0C                       ; 3EDA  C0 0C
        bne  L3ED3                      ; 3EDC  D0 F5
        jsr  L3FB7                      ; 3EDE  20 B7 3F
        ldx  #<SEQ_FCB                  ; 3EE1  A2 E3
        ldy  #>SEQ_FCB                  ; 3EE3  A0 19
        jsr  IO_CLOSE                   ; 3EE5  20 0F 0D
        bcs  L3F04                      ; 3EE8  B0 1A
        lda  #<K_CR                     ; 3EEA  A9 A5
        sta  PTR1                       ; 3EEC  85 FB
        lda  #>K_CR                     ; 3EEE  A9 0F
        sta  PTR1H                      ; 3EF0  85 FC
        jsr  PRINT_LINE                 ; 3EF2  20 0B 1B
        jsr  IO_RESET                   ; 3EF5  20 1E 17
        rts                             ; 3EF8  60

L3EF9:
        lda  #$FF                       ; 3EF9  A9 FF
        cmp  IO_ERR_A                   ; 3EFB  CD 44 0B
        beq  L3E9E                      ; 3EFE  F0 9E
        bcs  L3F04                      ; 3F00  B0 02
        bcc  L3F04                      ; 3F02  90 00

L3F04:
        jsr  DISK_ERROR                 ; 3F04  20 33 19
        jsr  IO_RESET                   ; 3F07  20 1E 17
        rts                             ; 3F0A  60

L3F0B:
        lda  #$08                       ; 3F0B  A9 08
        sta  TMP2A                      ; 3F0D  85 2A
        lda  #<D3CC3                    ; 3F0F  A9 C3
        sta  WORK_1698+1                ; 3F11  8D 99 16
        lda  #>D3CC3                    ; 3F14  A9 3C
        sta  WORK_1698+2                ; 3F16  8D 9A 16

L3F19:
        jsr  L3F21                      ; 3F19  20 21 3F
        dec  TMP2A                      ; 3F1C  C6 2A
        bne  L3F19                      ; 3F1E  D0 F9
        rts                             ; 3F20  60

L3F21:
        lda  WORK_1698+1                ; 3F21  AD 99 16
        sta  PTR1                       ; 3F24  85 FB
        lda  WORK_1698+2                ; 3F26  AD 9A 16
        sta  PTR1H                      ; 3F29  85 FC
        ldy  #$00                       ; 3F2B  A0 00

L3F2D:
        lda  (PTR1),y                   ; 3F2D  B1 FB
        sta  D3DC1,y                    ; 3F2F  99 C1 3D
        iny                             ; 3F32  C8
        cpy  #$1E                       ; 3F33  C0 1E
        bne  L3F2D                      ; 3F35  D0 F6
        clc                             ; 3F37  18
        lda  #$20                       ; 3F38  A9 20
        adc  WORK_1698+1                ; 3F3A  6D 99 16
        sta  WORK_1698+1                ; 3F3D  8D 99 16
        bcc  L3F45                      ; 3F40  90 03
        inc  WORK_1698+2                ; 3F42  EE 9A 16

L3F45:
        lda  #$00                       ; 3F45  A9 00
        cmp  D3DC4                      ; 3F47  CD C4 3D
        beq  L3F50                      ; 3F4A  F0 04
        bcs  L3F51                      ; 3F4C  B0 03
        bcc  L3F51                      ; 3F4E  90 01

L3F50:
        rts                             ; 3F50  60

L3F51:
        lda  #$0F                       ; 3F51  A9 0F
        and  D3DC1                      ; 3F53  2D C1 3D
        sta  D3DC1                      ; 3F56  8D C1 3D
        lda  #$01                       ; 3F59  A9 01
        cmp  D3DC1                      ; 3F5B  CD C1 3D
        beq  L3F87                      ; 3F5E  F0 27
        bcs  L3F85                      ; 3F60  B0 23
        bcc  L3F64                      ; 3F62  90 00

L3F64:
        lda  #$02                       ; 3F64  A9 02
        cmp  D3DC1                      ; 3F66  CD C1 3D
        beq  L3F93                      ; 3F69  F0 28
        bcs  L3F6F                      ; 3F6B  B0 02
        bcc  L3F6F                      ; 3F6D  90 00

L3F6F:
        lda  #$03                       ; 3F6F  A9 03
        cmp  D3DC1                      ; 3F71  CD C1 3D
        beq  L3F9F                      ; 3F74  F0 29
        bcs  L3F7A                      ; 3F76  B0 02
        bcc  L3F7A                      ; 3F78  90 00

L3F7A:
        lda  #$04                       ; 3F7A  A9 04
        cmp  D3DC1                      ; 3F7C  CD C1 3D
        beq  L3FAB                      ; 3F7F  F0 2A
        bcs  L3F86                      ; 3F81  B0 03
        bcc  L3F86                      ; 3F83  90 01

L3F85:
        rts                             ; 3F85  60

L3F86:
        brk                             ; 3F86  00

L3F87:
        lda  #<D3E04                    ; 3F87  A9 04
        sta  PTR1                       ; 3F89  85 FB
        lda  #>D3E04                    ; 3F8B  A9 3E
        sta  PTR1H                      ; 3F8D  85 FC
        jsr  L3FC8                      ; 3F8F  20 C8 3F
        rts                             ; 3F92  60

L3F93:
        lda  #<D3E08                    ; 3F93  A9 08
        sta  PTR1                       ; 3F95  85 FB
        lda  #>D3E08                    ; 3F97  A9 3E
        sta  PTR1H                      ; 3F99  85 FC
        jsr  L3FC8                      ; 3F9B  20 C8 3F
        rts                             ; 3F9E  60

L3F9F:
        lda  #<D3E0C                    ; 3F9F  A9 0C
        sta  PTR1                       ; 3FA1  85 FB
        lda  #>D3E0C                    ; 3FA3  A9 3E
        sta  PTR1H                      ; 3FA5  85 FC
        jsr  L3FC8                      ; 3FA7  20 C8 3F
        rts                             ; 3FAA  60

L3FAB:
        lda  #<D3E10                    ; 3FAB  A9 10
        sta  PTR1                       ; 3FAD  85 FB
        lda  #>D3E10                    ; 3FAF  A9 3E
        sta  PTR1H                      ; 3FB1  85 FC
        jsr  L3FC8                      ; 3FB3  20 C8 3F
        rts                             ; 3FB6  60

L3FB7:
        jsr  PRINT_OUTBUF               ; 3FB7  20 17 1B
        ldy  #$00                       ; 3FBA  A0 00
        lda  K_SPACE                    ; 3FBC  AD 92 0F

L3FBF:
        sta  OUTBUF,y                   ; 3FBF  99 2A 0F
        iny                             ; 3FC2  C8
        cpy  #$28                       ; 3FC3  C0 28
        bne  L3FBF                      ; 3FC5  D0 F8
        rts                             ; 3FC7  60

L3FC8:
        ldy  #$00                       ; 3FC8  A0 00

L3FCA:
        lda  (PTR1),y                   ; 3FCA  B1 FB
        sta  OUTBUF+23,y                ; 3FCC  99 41 0F
        iny                             ; 3FCF  C8
        cpy  #$04                       ; 3FD0  C0 04
        bne  L3FCA                      ; 3FD2  D0 F6
        lda  K_CR                       ; 3FD4  AD A5 0F
        sta  OUTBUF+27                  ; 3FD7  8D 45 0F
        jsr  L4021                      ; 3FDA  20 21 40
        jsr  L3FE4                      ; 3FDD  20 E4 3F
        jsr  L3FB7                      ; 3FE0  20 B7 3F
        rts                             ; 3FE3  60

L3FE4:
        lda  D3DDD                      ; 3FE4  AD DD 3D
        sta  PTR2                       ; 3FE7  85 FD
        lda  D3DDE                      ; 3FE9  AD DE 3D
        sta  PTR2H                      ; 3FEC  85 FE
        lda  #<D3E14                    ; 3FEE  A9 14
        sta  PTR1                       ; 3FF0  85 FB
        lda  #>D3E14                    ; 3FF2  A9 3E
        sta  PTR1H                      ; 3FF4  85 FC
        jsr  L5AA2                      ; 3FF6  20 A2 5A
        ldy  #$00                       ; 3FF9  A0 00

L3FFB:
        lda  D3E16,y                    ; 3FFB  B9 16 3E
        sta  OUTBUF,y                   ; 3FFE  99 2A 0F
        iny                             ; 4001  C8
        cpy  #$03                       ; 4002  C0 03
        bne  L3FFB                      ; 4004  D0 F5
        ldy  #$03                       ; 4006  A0 03
        ldx  #$03                       ; 4008  A2 03
        sed                             ; 400A  F8
        clc                             ; 400B  18

L400C:
        dey                             ; 400C  88
        lda  D3E16,y                    ; 400D  B9 16 3E
        eor  #$50                       ; 4010  49 50
        adc  D3E19,y                    ; 4012  79 19 3E
        and  #$0F                       ; 4015  29 0F
        ora  #$30                       ; 4017  09 30
        sta  D3E19,y                    ; 4019  99 19 3E
        dex                             ; 401C  CA
        bne  L400C                      ; 401D  D0 ED
        cld                             ; 401F  D8
        rts                             ; 4020  60

L4021:
        lda  #<D3DC1                    ; 4021  A9 C1
        sta  PTR1                       ; 4023  85 FB
        lda  #>D3DC1                    ; 4025  A9 3D
        sta  PTR1H                      ; 4027  85 FC
        clc                             ; 4029  18
        lda  #$03                       ; 402A  A9 03
        adc  PTR1                       ; 402C  65 FB
        sta  PTR1                       ; 402E  85 FB
        bcc  L4034                      ; 4030  90 02
        inc  PTR1H                      ; 4032  E6 FC

L4034:
        lda  K_QUOTE                    ; 4034  AD 9E 0F
        sta  OUTBUF+4                   ; 4037  8D 2E 0F
        lda  #<OUTBUF                   ; 403A  A9 2A
        sta  PTR2                       ; 403C  85 FD
        lda  #>OUTBUF                   ; 403E  A9 0F
        sta  PTR2H                      ; 4040  85 FE
        clc                             ; 4042  18
        lda  #$05                       ; 4043  A9 05
        adc  PTR2                       ; 4045  65 FD
        sta  PTR2                       ; 4047  85 FD
        bcc  L404D                      ; 4049  90 02
        inc  PTR2H                      ; 404B  E6 FE

L404D:
        lda  #$10                       ; 404D  A9 10
        sta  TMP29                      ; 404F  85 29
        lda  #$A0                       ; 4051  A9 A0
        sta  RESULT                     ; 4053  85 28

L4055:
        ldy  #$00                       ; 4055  A0 00

L4057:
        lda  a:RESULT,y                 ; 4057  B9 28 00
        cmp  (PTR1),y                   ; 405A  D1 FB
        beq  L4062                      ; 405C  F0 04
        bcs  L4069                      ; 405E  B0 09
        bcc  L4069                      ; 4060  90 07

L4062:
        iny                             ; 4062  C8
        cpy  #$01                       ; 4063  C0 01
        bne  L4057                      ; 4065  D0 F0
        beq  L4084                      ; 4067  F0 1B

L4069:
        ldy  #$00                       ; 4069  A0 00

L406B:
        lda  (PTR1),y                   ; 406B  B1 FB
        sta  (PTR2),y                   ; 406D  91 FD
        iny                             ; 406F  C8
        cpy  #$01                       ; 4070  C0 01
        bne  L406B                      ; 4072  D0 F7
        inc  PTR1                       ; 4074  E6 FB
        bne  L407A                      ; 4076  D0 02
        inc  PTR1H                      ; 4078  E6 FC

L407A:
        inc  PTR2                       ; 407A  E6 FD
        bne  L4080                      ; 407C  D0 02
        inc  PTR2H                      ; 407E  E6 FE

L4080:
        dec  TMP29                      ; 4080  C6 29
        bne  L4055                      ; 4082  D0 D1

L4084:
        ldy  #$00                       ; 4084  A0 00

L4086:
        lda  K_QUOTE,y                  ; 4086  B9 9E 0F
        sta  (PTR2),y                   ; 4089  91 FD
        iny                             ; 408B  C8
        cpy  #$01                       ; 408C  C0 01
        bne  L4086                      ; 408E  D0 F6
        rts                             ; 4090  60

L4091:
        lda  K_WORD_0                   ; 4091  AD 0F 17
        sta  PTR2                       ; 4094  85 FD
        lda  K_WORD_0+1                 ; 4096  AD 10 17
        sta  PTR2H                      ; 4099  85 FE
        lda  #$00                       ; 409B  A9 00
        sta  RESULT                     ; 409D  85 28
        lda  #<D3CC3                    ; 409F  A9 C3
        sta  PTR1                       ; 40A1  85 FB
        lda  #>D3CC3                    ; 40A3  A9 3C
        sta  PTR1H                      ; 40A5  85 FC
        clc                             ; 40A7  18
        lda  #$02                       ; 40A8  A9 02
        adc  PTR1                       ; 40AA  65 FB
        sta  PTR1                       ; 40AC  85 FB
        bcc  L40B2                      ; 40AE  90 02
        inc  PTR1H                      ; 40B0  E6 FC

L40B2:
        ldy  #$00                       ; 40B2  A0 00

L40B4:
        lda  (PTR1),y                   ; 40B4  B1 FB
        sta  a:TMP29,y                  ; 40B6  99 29 00
        iny                             ; 40B9  C8
        cpy  #$01                       ; 40BA  C0 01
        bne  L40B4                      ; 40BC  D0 F6
        clc                             ; 40BE  18
        lda  #$04                       ; 40BF  A9 04
        adc  PTR1                       ; 40C1  65 FB
        sta  PTR1                       ; 40C3  85 FB
        bcc  L40C9                      ; 40C5  90 02
        inc  PTR1H                      ; 40C7  E6 FC

L40C9:
        clc                             ; 40C9  18
        lda  #$01                       ; 40CA  A9 01
        adc  RESULT                     ; 40CC  65 28
        sta  RESULT                     ; 40CE  85 28
        lda  #$12                       ; 40D0  A9 12
        cmp  RESULT                     ; 40D2  C5 28
        beq  L40B2                      ; 40D4  F0 DC
        bcs  L40DA                      ; 40D6  B0 02
        bcc  L40DA                      ; 40D8  90 00

L40DA:
        clc                             ; 40DA  18
        lda  TMP29                      ; 40DB  A5 29
        adc  PTR2                       ; 40DD  65 FD
        sta  PTR2                       ; 40DF  85 FD
        bcc  L40E5                      ; 40E1  90 02
        inc  PTR2H                      ; 40E3  E6 FE

L40E5:
        lda  #$23                       ; 40E5  A9 23
        cmp  RESULT                     ; 40E7  C5 28
        beq  L40EF                      ; 40E9  F0 04
        bcs  L40B2                      ; 40EB  B0 C5
        bcc  L40B2                      ; 40ED  90 C3

L40EF:
        lda  #<D3E14                    ; 40EF  A9 14
        sta  PTR1                       ; 40F1  85 FB
        lda  #>D3E14                    ; 40F3  A9 3E
        sta  PTR1H                      ; 40F5  85 FC
        jsr  L5AA2                      ; 40F7  20 A2 5A
        ldy  #$00                       ; 40FA  A0 00

L40FC:
        lda  D3E16,y                    ; 40FC  B9 16 3E
        sta  D3E1C,y                    ; 40FF  99 1C 3E
        iny                             ; 4102  C8
        cpy  #$03                       ; 4103  C0 03
        bne  L40FC                      ; 4105  D0 F5
        rts                             ; 4107  60
PIC_LEN:
        .byte $A1                       ; 4108
PIC_TEXT:
        .byte $4C,$30,$36,$39,$20,$20,$15,$CB,$4C,$30,$37,$30,$20,$20,$15,$CD; 4109
        .byte $4C,$30,$37,$31,$20,$20,$15,$DD,$4C,$30,$37,$32,$20,$20,$15; 4119
D4128:
        .byte $00                       ; 4128
D4129:
        .byte $00                       ; 4129
D412A:
        .byte $30                       ; 412A
D412B:
        .byte $37                       ; 412B
D412C:
        .byte $33,$20,$20,$15,$EF,$4C   ; 412C
D4132:
        .byte $30                       ; 4132
D4133:
        .byte $37,$34,$20,$20,$15,$F1   ; 4133
D4139:
        .byte $4C,$30,$37               ; 4139
D413C:
        .byte $35,$00,$00,$00,$00,$4C,$30,$37; 413C
D4144:
        .byte $36,$20,$30,$30,$30,$30,$30,$06,$55,$35; 4144
D414E:
        .byte $00                       ; 414E
D414F:
        .byte $00                       ; 414F
D4150:
        .byte $00                       ; 4150
D4151:
        .byte $00                       ; 4151
D4152:
        .byte $30                       ; 4152
D4153:
        .byte $00                       ; 4153
D4154:
        .byte $00                       ; 4154
D4155:
        .byte $00                       ; 4155
D4156:
        .byte $00                       ; 4156
D4157:
        .byte $00                       ; 4157
D4158:
        .byte $00                       ; 4158
D4159:
        .byte $43,$52                   ; 4159
D415B:
        .byte $44,$42                   ; 415B
D415D:
        .byte $00                       ; 415D
D415E:
        .byte $00                       ; 415E
D415F:
        .byte $00                       ; 415F
D4160:
        .byte $00                       ; 4160
PIC_SYMBOLS:
        .byte $56,$00,$00,$00,$00,$00,$30,$00,$00,$39,$00,$00,$42,$00,$00,$2F; 4161
        .byte $00,$00,$5A,$00,$00,$2A,$00,$00,$2B,$00,$00,$2D,$00,$00,$2C,$00; 4171
        .byte $00                       ; 4181
D4182:
        .byte $2E,$00,$00,$24,$00,$00   ; 4182
D4188:
        .byte $41                       ; 4188
D4189:
        .byte $00                       ; 4189
D418A:
        .byte $00,$00                   ; 418A
D418C:
        .byte $00                       ; 418C
D418D:
        .byte $00                       ; 418D
D418E:
        .byte $41                       ; 418E
D418F:
        .byte $00                       ; 418F
D4190:
        .byte $00,$58                   ; 4190
D4192:
        .byte $00                       ; 4192
D4193:
        .byte $00,$39                   ; 4193
D4195:
        .byte $00                       ; 4195
D4196:
        .byte $00                       ; 4196
D4197:
        .byte $39                       ; 4197
D4198:
        .byte $00                       ; 4198
D4199:
        .byte $00,$00                   ; 4199
D419B:
        .byte $00                       ; 419B
D419C:
        .byte $00,$53                   ; 419C
D419E:
        .byte $00                       ; 419E
D419F:
        .byte $00,$56                   ; 419F
D41A1:
        .byte $00                       ; 41A1
D41A2:
        .byte $00                       ; 41A2
D41A3:
        .byte $41                       ; 41A3
D41A4:
        .byte $00                       ; 41A4
D41A5:
        .byte $00,$58                   ; 41A5
D41A7:
        .byte $00                       ; 41A7
D41A8:
        .byte $00,$39                   ; 41A8
D41AA:
        .byte $00                       ; 41AA
D41AB:
        .byte $00,$42                   ; 41AB
D41AD:
        .byte $00                       ; 41AD
D41AE:
        .byte $00,$30                   ; 41AE
D41B0:
        .byte $00                       ; 41B0
D41B1:
        .byte $00,$2F                   ; 41B1
D41B3:
        .byte $00                       ; 41B3
D41B4:
        .byte $00                       ; 41B4

; ----------------------------------------------------------------------
;  PIC_PARSE: the word after PIC [IS] (TK_PIC_NEXT = 1).  1-30 chars,
;  else TK_CLASS = 1.  Copies it to PIC_TEXT/PIC_LEN, storing (n) as '('
;  plus n as a binary word (n = 1-9999, at most 4 digits) and ending with
;  $FF.  PIC_CLASSIFY then counts the characters (PIC_COUNT, with (n)
;  adding n-1 to the character before it) against PIC_SYMBOLS:
;    only A           -> $A4 {size word, 0}
;    only 9 S V       -> $B5 {size, int digits, frac digits, 1 if S}:
;                        1-18 9s, S only first, at most one S and one V
;    only A X 9       -> $D3 {size word}, not all A and not all 9
;    only A X 9 B 0 / -> $E3 {size word}, with at least one A or X
;    anything else    -> $C5 {0,0,0,0}: COSYN's PIC_EDIT_CHECK validates it
;  'CR' or 'DB' makes every test fail.  Other errors -> TK_CLASS = 1.
;  docs/TOKENISER.md section 7; tools/cobtok.py pic_parse().
; ----------------------------------------------------------------------
PIC_PARSE:
        ldy  #$00                       ; 41B5  A0 00
        lda  #$00                       ; 41B7  A9 00

L41B9:
        sta  PIC_LEN,y                  ; 41B9  99 08 41
        iny                             ; 41BC  C8
        cpy  #$3E                       ; 41BD  C0 3E
        bne  L41B9                      ; 41BF  D0 F8
        lda  #$00                       ; 41C1  A9 00
        cmp  NAME_LEN                   ; 41C3  CD E6 1F
        beq  L41D7                      ; 41C6  F0 0F
        bcs  L41CC                      ; 41C8  B0 02
        bcc  L41CC                      ; 41CA  90 00

L41CC:
        lda  #$1E                       ; 41CC  A9 1E
        cmp  NAME_LEN                   ; 41CE  CD E6 1F
        beq  L41DD                      ; 41D1  F0 0A
        bcs  L41DD                      ; 41D3  B0 08
        bcc  L41D7                      ; 41D5  90 00

L41D7:
        lda  #$01                       ; 41D7  A9 01
        sta  TK_CLASS                   ; 41D9  8D 37 20
        rts                             ; 41DC  60

L41DD:
        lda  NAME_LEN                   ; 41DD  AD E6 1F
        sta  TMP2A                      ; 41E0  85 2A
        lda  #<NAME_TEXT                ; 41E2  A9 E7
        sta  PTR1                       ; 41E4  85 FB
        lda  #>NAME_TEXT                ; 41E6  A9 1F
        sta  PTR1H                      ; 41E8  85 FC
        lda  #<PIC_TEXT                 ; 41EA  A9 09
        sta  PTR2                       ; 41EC  85 FD
        lda  #>PIC_TEXT                 ; 41EE  A9 41
        sta  PTR2H                      ; 41F0  85 FE

L41F2:
        ldy  #$00                       ; 41F2  A0 00

L41F4:
        lda  (PTR1),y                   ; 41F4  B1 FB
        sta  (PTR2),y                   ; 41F6  91 FD
        iny                             ; 41F8  C8
        cpy  #$01                       ; 41F9  C0 01
        bne  L41F4                      ; 41FB  D0 F7
        inc  PTR2                       ; 41FD  E6 FD
        bne  L4203                      ; 41FF  D0 02
        inc  PTR2H                      ; 4201  E6 FE

L4203:
        inc  PIC_LEN                    ; 4203  EE 08 41
        ldy  #$00                       ; 4206  A0 00

L4208:
        lda  K_LPAREN,y                 ; 4208  B9 9A 0F
        cmp  (PTR1),y                   ; 420B  D1 FB
        beq  L4213                      ; 420D  F0 04
        bcs  L421A                      ; 420F  B0 09
        bcc  L421A                      ; 4211  90 07

L4213:
        iny                             ; 4213  C8
        cpy  #$01                       ; 4214  C0 01
        bne  L4208                      ; 4216  D0 F0
        beq  L4227                      ; 4218  F0 0D

L421A:
        inc  PTR1                       ; 421A  E6 FB
        bne  L4220                      ; 421C  D0 02
        inc  PTR1H                      ; 421E  E6 FC

L4220:
        dec  TMP2A                      ; 4220  C6 2A
        bne  L41F2                      ; 4222  D0 CE
        jmp  PIC_CLASSIFY               ; 4224  4C 4D 43

L4227:
        inc  PTR1                       ; 4227  E6 FB
        bne  L422D                      ; 4229  D0 02
        inc  PTR1H                      ; 422B  E6 FC

L422D:
        dec  TMP2A                      ; 422D  C6 2A
        bne  L4234                      ; 422F  D0 03
        jmp  L41D7                      ; 4231  4C D7 41

L4234:
        lda  PTR2                       ; 4234  A5 FD
        sta  D4150                      ; 4236  8D 50 41
        lda  PTR2H                      ; 4239  A5 FE
        sta  D4151                      ; 423B  8D 51 41
        lda  #<D412C                    ; 423E  A9 2C
        sta  PTR2                       ; 4240  85 FD
        lda  #>D412C                    ; 4242  A9 41
        sta  PTR2H                      ; 4244  85 FE

L4246:
        ldy  #$00                       ; 4246  A0 00

L4248:
        lda  K_RPAREN,y                 ; 4248  B9 9B 0F
        cmp  (PTR1),y                   ; 424B  D1 FB
        beq  L4253                      ; 424D  F0 04
        bcs  L425A                      ; 424F  B0 09
        bcc  L425A                      ; 4251  90 07

L4253:
        iny                             ; 4253  C8
        cpy  #$01                       ; 4254  C0 01
        bne  L4248                      ; 4256  D0 F0
        beq  L4286                      ; 4258  F0 2C

L425A:
        ldy  #$00                       ; 425A  A0 00

L425C:
        lda  (PTR1),y                   ; 425C  B1 FB
        sta  (PTR2),y                   ; 425E  91 FD
        iny                             ; 4260  C8
        cpy  #$01                       ; 4261  C0 01
        bne  L425C                      ; 4263  D0 F7
        inc  PTR2                       ; 4265  E6 FD
        bne  L426B                      ; 4267  D0 02
        inc  PTR2H                      ; 4269  E6 FE

L426B:
        inc  D4132                      ; 426B  EE 32 41
        lda  #$04                       ; 426E  A9 04
        cmp  D4132                      ; 4270  CD 32 41
        beq  L4279                      ; 4273  F0 04
        bcs  L4279                      ; 4275  B0 02
        bcc  L4283                      ; 4277  90 0A

L4279:
        inc  PTR1                       ; 4279  E6 FB
        bne  L427F                      ; 427B  D0 02
        inc  PTR1H                      ; 427D  E6 FC

L427F:
        dec  TMP2A                      ; 427F  C6 2A
        bne  L4246                      ; 4281  D0 C3

L4283:
        jmp  L41D7                      ; 4283  4C D7 41

L4286:
        lda  #$00                       ; 4286  A9 00
        cmp  D4132                      ; 4288  CD 32 41
        beq  L4283                      ; 428B  F0 F6
        bcs  L4291                      ; 428D  B0 02
        bcc  L4291                      ; 428F  90 00

L4291:
        lda  PTR1                       ; 4291  A5 FB
        sta  D414E                      ; 4293  8D 4E 41
        lda  PTR1H                      ; 4296  A5 FC
        sta  D414F                      ; 4298  8D 4F 41
        lda  TMP2A                      ; 429B  A5 2A
        sta  D4152                      ; 429D  8D 52 41
        lda  #<D412C                    ; 42A0  A9 2C
        sta  PTR1                       ; 42A2  85 FB
        lda  #>D412C                    ; 42A4  A9 41
        sta  PTR1H                      ; 42A6  85 FC
        lda  D4132                      ; 42A8  AD 32 41
        sta  RESULT                     ; 42AB  85 28
        lda  #<D4133                    ; 42AD  A9 33
        sta  PTR2                       ; 42AF  85 FD
        lda  #>D4133                    ; 42B1  A9 41
        sta  PTR2H                      ; 42B3  85 FE
        jsr  RJUST_DIGITS               ; 42B5  20 14 1A
        lda  #<D4133                    ; 42B8  A9 33
        sta  PTR1                       ; 42BA  85 FB
        lda  #>D4133                    ; 42BC  A9 41
        sta  PTR1H                      ; 42BE  85 FC
        jsr  CHECK_6_DIGITS             ; 42C0  20 AE 1F
        lda  #$00                       ; 42C3  A9 00
        cmp  RESULT                     ; 42C5  C5 28
        beq  L42CD                      ; 42C7  F0 04
        bcs  L4283                      ; 42C9  B0 B8
        bcc  L4283                      ; 42CB  90 B6

L42CD:
        lda  #<D4133                    ; 42CD  A9 33
        sta  PTR1                       ; 42CF  85 FB
        lda  #>D4133                    ; 42D1  A9 41
        sta  PTR1H                      ; 42D3  85 FC
        lda  #<D4139                    ; 42D5  A9 39
        sta  PTR2                       ; 42D7  85 FD
        lda  #>D4139                    ; 42D9  A9 41
        sta  PTR2H                      ; 42DB  85 FE
        jsr  PACK_BCD3                  ; 42DD  20 5D 1A
        lda  #<D4139                    ; 42E0  A9 39
        sta  PTR1                       ; 42E2  85 FB
        lda  #>D4139                    ; 42E4  A9 41
        sta  PTR1H                      ; 42E6  85 FC
        jsr  BCD_TO_BIN                 ; 42E8  20 0A 08
        lda  K_WORD_0+1                 ; 42EB  AD 10 17
        cmp  PTR2H                      ; 42EE  C5 FE
        beq  L42F6                      ; 42F0  F0 04
        bcs  L4304                      ; 42F2  B0 10
        bcc  L4304                      ; 42F4  90 0E

L42F6:
        lda  K_WORD_0                   ; 42F6  AD 0F 17
        cmp  PTR2                       ; 42F9  C5 FD
        beq  L4301                      ; 42FB  F0 04
        bcs  L4304                      ; 42FD  B0 05
        bcc  L4304                      ; 42FF  90 03

L4301:
        jmp  L41D7                      ; 4301  4C D7 41

L4304:
        lda  D4150                      ; 4304  AD 50 41
        sta  PTR1                       ; 4307  85 FB
        lda  D4151                      ; 4309  AD 51 41
        sta  PTR1H                      ; 430C  85 FC
        ldy  #$00                       ; 430E  A0 00

L4310:
        lda  a:PTR2,y                   ; 4310  B9 FD 00
        sta  (PTR1),y                   ; 4313  91 FB
        iny                             ; 4315  C8
        cpy  #$02                       ; 4316  C0 02
        bne  L4310                      ; 4318  D0 F6
        clc                             ; 431A  18
        lda  #$02                       ; 431B  A9 02
        adc  PTR1                       ; 431D  65 FB
        sta  PTR1                       ; 431F  85 FB
        bcc  L4325                      ; 4321  90 02
        inc  PTR1H                      ; 4323  E6 FC

L4325:
        clc                             ; 4325  18
        lda  #$02                       ; 4326  A9 02
        adc  PIC_LEN                    ; 4328  6D 08 41
        sta  PIC_LEN                    ; 432B  8D 08 41
        lda  PTR1                       ; 432E  A5 FB
        sta  PTR2                       ; 4330  85 FD
        lda  PTR1H                      ; 4332  A5 FC
        sta  PTR2H                      ; 4334  85 FE
        lda  D414E                      ; 4336  AD 4E 41
        sta  PTR1                       ; 4339  85 FB
        lda  D414F                      ; 433B  AD 4F 41
        sta  PTR1H                      ; 433E  85 FC
        lda  D4152                      ; 4340  AD 52 41
        sta  TMP2A                      ; 4343  85 2A
        lda  #$00                       ; 4345  A9 00
        sta  D4132                      ; 4347  8D 32 41
        jmp  L421A                      ; 434A  4C 1A 42

PIC_CLASSIFY:
        lda  #$05                       ; 434D  A9 05
        sta  TK_CLASS                   ; 434F  8D 37 20
        ldy  #$00                       ; 4352  A0 00

L4354:
        lda  K_FF,y                     ; 4354  B9 A6 0F
        sta  (PTR2),y                   ; 4357  91 FD
        iny                             ; 4359  C8
        cpy  #$01                       ; 435A  C0 01
        bne  L4354                      ; 435C  D0 F6
        inc  PIC_LEN                    ; 435E  EE 08 41
        jsr  PIC_RESET                  ; 4361  20 C0 48
        lda  #<D4188                    ; 4364  A9 88
        sta  PTR2                       ; 4366  85 FD
        lda  #>D4188                    ; 4368  A9 41
        sta  PTR2H                      ; 436A  85 FE
        lda  #$02                       ; 436C  A9 02
        sta  RESULT                     ; 436E  85 28
        jsr  PIC_COUNT                  ; 4370  20 B8 46
        jsr  PIC_NO_CR_DB               ; 4373  20 06 49
        lda  #$00                       ; 4376  A9 00
        cmp  RESULT                     ; 4378  C5 28
        beq  L4383                      ; 437A  F0 07
        bcs  L4380                      ; 437C  B0 02
        bcc  L4380                      ; 437E  90 00

L4380:
        jmp  L4572                      ; 4380  4C 72 45

L4383:
        lda  #$01                       ; 4383  A9 01
        cmp  D413C                      ; 4385  CD 3C 41
        beq  L438E                      ; 4388  F0 04
        bcs  L4391                      ; 438A  B0 05
        bcc  L4391                      ; 438C  90 03

L438E:
        jmp  L41D7                      ; 438E  4C D7 41

L4391:
        jsr  PIC_RESET                  ; 4391  20 C0 48
        lda  #<D4197                    ; 4394  A9 97
        sta  PTR2                       ; 4396  85 FD
        lda  #>D4197                    ; 4398  A9 41
        sta  PTR2H                      ; 439A  85 FE
        lda  #$04                       ; 439C  A9 04
        sta  RESULT                     ; 439E  85 28
        jsr  PIC_COUNT                  ; 43A0  20 B8 46
        jsr  PIC_NO_CR_DB               ; 43A3  20 06 49
        lda  #$00                       ; 43A6  A9 00
        cmp  RESULT                     ; 43A8  C5 28
        beq  L43B3                      ; 43AA  F0 07
        bcs  L43B0                      ; 43AC  B0 02
        bcc  L43B0                      ; 43AE  90 00

L43B0:
        jmp  L447A                      ; 43B0  4C 7A 44

L43B3:
        jsr  PIC_RESET                  ; 43B3  20 C0 48
        lda  #<D418E                    ; 43B6  A9 8E
        sta  PTR2                       ; 43B8  85 FD
        lda  #>D418E                    ; 43BA  A9 41
        sta  PTR2H                      ; 43BC  85 FE
        lda  #$03                       ; 43BE  A9 03
        sta  RESULT                     ; 43C0  85 28
        jsr  PIC_COUNT                  ; 43C2  20 B8 46
        jsr  PIC_NO_CR_DB               ; 43C5  20 06 49
        lda  #$00                       ; 43C8  A9 00
        cmp  RESULT                     ; 43CA  C5 28
        beq  L43D2                      ; 43CC  F0 04
        bcs  L43FC                      ; 43CE  B0 2C
        bcc  L43FC                      ; 43D0  90 2A

L43D2:
        jsr  PIC_RESET                  ; 43D2  20 C0 48
        lda  #<D41A3                    ; 43D5  A9 A3
        sta  PTR2                       ; 43D7  85 FD
        lda  #>D41A3                    ; 43D9  A9 41
        sta  PTR2H                      ; 43DB  85 FE
        lda  #$06                       ; 43DD  A9 06
        sta  RESULT                     ; 43DF  85 28
        jsr  PIC_COUNT                  ; 43E1  20 B8 46
        jsr  PIC_NO_CR_DB               ; 43E4  20 06 49
        lda  #$00                       ; 43E7  A9 00
        cmp  RESULT                     ; 43E9  C5 28
        beq  L43F4                      ; 43EB  F0 07
        bcs  L43F1                      ; 43ED  B0 02
        bcc  L43F1                      ; 43EF  90 00

L43F1:
        jmp  L460E                      ; 43F1  4C 0E 46

L43F4:
        lda  #$C5                       ; 43F4  A9 C5
        sta  TK_ENTRY                   ; 43F6  8D 5D 1F
        jmp  L4559                      ; 43F9  4C 59 45

L43FC:
        lda  #$D3                       ; 43FC  A9 D3
        sta  TK_ENTRY                   ; 43FE  8D 5D 1F
        clc                             ; 4401  18
        lda  D418F                      ; 4402  AD 8F 41
        adc  D4128                      ; 4405  6D 28 41
        sta  D4128                      ; 4408  8D 28 41
        lda  D4190                      ; 440B  AD 90 41
        adc  D4129                      ; 440E  6D 29 41
        sta  D4129                      ; 4411  8D 29 41
        clc                             ; 4414  18
        lda  D4192                      ; 4415  AD 92 41
        adc  D4128                      ; 4418  6D 28 41
        sta  D4128                      ; 441B  8D 28 41
        lda  D4193                      ; 441E  AD 93 41
        adc  D4129                      ; 4421  6D 29 41
        sta  D4129                      ; 4424  8D 29 41
        clc                             ; 4427  18
        lda  D4195                      ; 4428  AD 95 41
        adc  D4128                      ; 442B  6D 28 41
        sta  D4128                      ; 442E  8D 28 41
        lda  D4196                      ; 4431  AD 96 41
        adc  D4129                      ; 4434  6D 29 41
        sta  D4129                      ; 4437  8D 29 41
        lda  D4129                      ; 443A  AD 29 41
        cmp  D4190                      ; 443D  CD 90 41
        beq  L4446                      ; 4440  F0 04
        bcs  L4452                      ; 4442  B0 0E
        bcc  L4452                      ; 4444  90 0C

L4446:
        lda  D4128                      ; 4446  AD 28 41
        cmp  D418F                      ; 4449  CD 8F 41
        beq  L446A                      ; 444C  F0 1C
        bcs  L4452                      ; 444E  B0 02
        bcc  L4452                      ; 4450  90 00

L4452:
        lda  D4129                      ; 4452  AD 29 41
        cmp  D4196                      ; 4455  CD 96 41
        beq  L445E                      ; 4458  F0 04
        bcs  L446D                      ; 445A  B0 11
        bcc  L446D                      ; 445C  90 0F

L445E:
        lda  D4128                      ; 445E  AD 28 41
        cmp  D4195                      ; 4461  CD 95 41
        beq  L446A                      ; 4464  F0 04
        bcs  L446D                      ; 4466  B0 05
        bcc  L446D                      ; 4468  90 03

L446A:
        jmp  L41D7                      ; 446A  4C D7 41

L446D:
        lda  D4128                      ; 446D  AD 28 41
        sta  TK_ENTRY+1                 ; 4470  8D 5E 1F
        lda  D4129                      ; 4473  AD 29 41
        sta  TK_ENTRY+2                 ; 4476  8D 5F 1F
        rts                             ; 4479  60

L447A:
        lda  #$B5                       ; 447A  A9 B5
        sta  TK_ENTRY                   ; 447C  8D 5D 1F
        lda  K_WORD_0+1                 ; 447F  AD 10 17
        cmp  D419C                      ; 4482  CD 9C 41
        beq  L448B                      ; 4485  F0 04
        bcs  L4497                      ; 4487  B0 0E
        bcc  L4497                      ; 4489  90 0C

L448B:
        lda  K_WORD_0                   ; 448B  AD 0F 17
        cmp  D419B                      ; 448E  CD 9B 41
        beq  L44B2                      ; 4491  F0 1F
        bcs  L4497                      ; 4493  B0 02
        bcc  L4497                      ; 4495  90 00

L4497:
        jsr  PIC_COUNT_P                ; 4497  20 41 4E
        lda  D4156                      ; 449A  AD 56 41
        cmp  D419C                      ; 449D  CD 9C 41
        beq  L44A6                      ; 44A0  F0 04
        bcs  L446A                      ; 44A2  B0 C6
        bcc  L446A                      ; 44A4  90 C4

L44A6:
        lda  D4155                      ; 44A6  AD 55 41
        cmp  D419B                      ; 44A9  CD 9B 41
        beq  L44B2                      ; 44AC  F0 04
        bcs  L446A                      ; 44AE  B0 BA
        bcc  L446A                      ; 44B0  90 B8

L44B2:
        lda  K_WORD_0+1                 ; 44B2  AD 10 17
        cmp  D4199                      ; 44B5  CD 99 41
        beq  L44BE                      ; 44B8  F0 04
        bcs  L44CA                      ; 44BA  B0 0E
        bcc  L44CA                      ; 44BC  90 0C

L44BE:
        lda  K_WORD_0                   ; 44BE  AD 0F 17
        cmp  D4198                      ; 44C1  CD 98 41
        beq  L446A                      ; 44C4  F0 A4
        bcs  L44CA                      ; 44C6  B0 02
        bcc  L44CA                      ; 44C8  90 00

L44CA:
        lda  K_WORD_1+1                 ; 44CA  AD 12 17
        cmp  D419F                      ; 44CD  CD 9F 41
        beq  L44D6                      ; 44D0  F0 04
        bcs  L44F2                      ; 44D2  B0 1E
        bcc  L446A                      ; 44D4  90 94

L44D6:
        lda  K_WORD_1                   ; 44D6  AD 11 17
        cmp  D419E                      ; 44D9  CD 9E 41
        beq  L44E2                      ; 44DC  F0 04
        bcs  L44F2                      ; 44DE  B0 12
        bcc  L446A                      ; 44E0  90 88

L44E2:
        lda  #$53                       ; 44E2  A9 53
        cmp  PIC_TEXT                   ; 44E4  CD 09 41
        beq  L44ED                      ; 44E7  F0 04
        bcs  L452E                      ; 44E9  B0 43
        bcc  L452E                      ; 44EB  90 41

L44ED:
        lda  #$01                       ; 44ED  A9 01
        sta  D412A                      ; 44EF  8D 2A 41

L44F2:
        lda  END_REC_TYPE+2             ; 44F2  AD 5C 1F
        cmp  D4199                      ; 44F5  CD 99 41
        beq  L44FE                      ; 44F8  F0 04
        bcs  L450A                      ; 44FA  B0 0E
        bcc  L452E                      ; 44FC  90 30

L44FE:
        lda  END_REC_TYPE+1             ; 44FE  AD 5B 1F
        cmp  D4198                      ; 4501  CD 98 41
        beq  L450A                      ; 4504  F0 04
        bcs  L450A                      ; 4506  B0 02
        bcc  L452E                      ; 4508  90 24

L450A:
        lda  D4198                      ; 450A  AD 98 41
        sta  D4128                      ; 450D  8D 28 41
        lda  D4198                      ; 4510  AD 98 41
        sta  TK_INT_DIGITS              ; 4513  8D 3B 20
        lda  K_WORD_1+1                 ; 4516  AD 12 17
        cmp  D41A2                      ; 4519  CD A2 41
        beq  L4522                      ; 451C  F0 04
        bcs  L4559                      ; 451E  B0 39
        bcc  L452E                      ; 4520  90 0C

L4522:
        lda  K_WORD_1                   ; 4522  AD 11 17
        cmp  D41A1                      ; 4525  CD A1 41
        beq  L4531                      ; 4528  F0 07
        bcs  L4559                      ; 452A  B0 2D
        bcc  L452E                      ; 452C  90 00

L452E:
        jmp  L41D7                      ; 452E  4C D7 41

L4531:
        jsr  PIC_RESET                  ; 4531  20 C0 48
        lda  #<D4197                    ; 4534  A9 97
        sta  PTR2                       ; 4536  85 FD
        lda  #>D4197                    ; 4538  A9 41
        sta  PTR2H                      ; 453A  85 FE
        jsr  PIC_COUNT_INT              ; 453C  20 A5 48
        lda  D4198                      ; 453F  AD 98 41
        sta  TK_INT_DIGITS              ; 4542  8D 3B 20
        jsr  PIC_RESET                  ; 4545  20 C0 48
        lda  #<D4197                    ; 4548  A9 97
        sta  PTR2                       ; 454A  85 FD
        lda  #>D4197                    ; 454C  A9 41
        sta  PTR2H                      ; 454E  85 FE
        jsr  PIC_COUNT_FRAC             ; 4550  20 B2 48
        lda  D4198                      ; 4553  AD 98 41
        sta  TK_FRAC_DIGITS             ; 4556  8D 3C 20

L4559:
        lda  D4128                      ; 4559  AD 28 41
        sta  TK_ENTRY+1                 ; 455C  8D 5E 1F
        lda  TK_INT_DIGITS              ; 455F  AD 3B 20
        sta  TK_ENTRY+2                 ; 4562  8D 5F 1F
        lda  TK_FRAC_DIGITS             ; 4565  AD 3C 20
        sta  TK_ENTRY+3                 ; 4568  8D 60 1F
        lda  D412A                      ; 456B  AD 2A 41
        sta  TK_ENTRY+4                 ; 456E  8D 61 1F
        rts                             ; 4571  60

L4572:
        lda  #$A4                       ; 4572  A9 A4
        sta  TK_ENTRY                   ; 4574  8D 5D 1F
        lda  K_WORD_1+1                 ; 4577  AD 12 17
        cmp  D418A                      ; 457A  CD 8A 41
        beq  L4583                      ; 457D  F0 04
        bcs  L452E                      ; 457F  B0 AD
        bcc  L458F                      ; 4581  90 0C

L4583:
        lda  K_WORD_1                   ; 4583  AD 11 17
        cmp  D4189                      ; 4586  CD 89 41
        beq  L458F                      ; 4589  F0 04
        bcs  L452E                      ; 458B  B0 A1
        bcc  L458F                      ; 458D  90 00

L458F:
        clc                             ; 458F  18
        lda  D4189                      ; 4590  AD 89 41
        adc  D4128                      ; 4593  6D 28 41
        sta  D4128                      ; 4596  8D 28 41
        lda  D418A                      ; 4599  AD 8A 41
        adc  D4129                      ; 459C  6D 29 41
        sta  D4129                      ; 459F  8D 29 41
        clc                             ; 45A2  18
        lda  D418C                      ; 45A3  AD 8C 41
        adc  D4128                      ; 45A6  6D 28 41
        sta  D4128                      ; 45A9  8D 28 41
        lda  D418D                      ; 45AC  AD 8D 41
        adc  D4129                      ; 45AF  6D 29 41
        sta  D4129                      ; 45B2  8D 29 41
        lda  #<TK_ENTRY                 ; 45B5  A9 5D
        sta  PTR2                       ; 45B7  85 FD
        lda  #>TK_ENTRY                 ; 45B9  A9 1F
        sta  PTR2H                      ; 45BB  85 FE
        inc  PTR2                       ; 45BD  E6 FD
        bne  L45C3                      ; 45BF  D0 02
        inc  PTR2H                      ; 45C1  E6 FE

L45C3:
        ldy  #$00                       ; 45C3  A0 00

L45C5:
        lda  D4128,y                    ; 45C5  B9 28 41
        sta  (PTR2),y                   ; 45C8  91 FD
        iny                             ; 45CA  C8
        cpy  #$02                       ; 45CB  C0 02
        bne  L45C5                      ; 45CD  D0 F6
        clc                             ; 45CF  18
        lda  #$02                       ; 45D0  A9 02
        adc  PTR2                       ; 45D2  65 FD
        sta  PTR2                       ; 45D4  85 FD
        bcc  L45DA                      ; 45D6  90 02
        inc  PTR2H                      ; 45D8  E6 FE

L45DA:
        ldy  #$00                       ; 45DA  A0 00

L45DC:
        lda  K_WORD_0,y                 ; 45DC  B9 0F 17
        sta  (PTR2),y                   ; 45DF  91 FD
        iny                             ; 45E1  C8
        cpy  #$01                       ; 45E2  C0 01
        bne  L45DC                      ; 45E4  D0 F6
        lda  K_WORD_1+1                 ; 45E6  AD 12 17
        cmp  D418D                      ; 45E9  CD 8D 41
        beq  L45F2                      ; 45EC  F0 04
        bcs  L460A                      ; 45EE  B0 1A
        bcc  L45FE                      ; 45F0  90 0C

L45F2:
        lda  K_WORD_1                   ; 45F2  AD 11 17
        cmp  D418C                      ; 45F5  CD 8C 41
        beq  L45FE                      ; 45F8  F0 04
        bcs  L460A                      ; 45FA  B0 0E
        bcc  L45FE                      ; 45FC  90 00

L45FE:
        ldy  #$00                       ; 45FE  A0 00

L4600:
        lda  K_01,y                     ; 4600  B9 AE 0F
        sta  (PTR2),y                   ; 4603  91 FD
        iny                             ; 4605  C8
        cpy  #$01                       ; 4606  C0 01
        bne  L4600                      ; 4608  D0 F6

L460A:
        rts                             ; 460A  60

L460B:
        jmp  L43F4                      ; 460B  4C F4 43

L460E:
        lda  #$E3                       ; 460E  A9 E3
        sta  TK_ENTRY                   ; 4610  8D 5D 1F
        lda  K_WORD_1+1                 ; 4613  AD 12 17
        cmp  D41A5                      ; 4616  CD A5 41
        beq  L461F                      ; 4619  F0 04
        bcs  L462B                      ; 461B  B0 0E
        bcc  L4643                      ; 461D  90 24

L461F:
        lda  K_WORD_1                   ; 461F  AD 11 17
        cmp  D41A4                      ; 4622  CD A4 41
        beq  L4643                      ; 4625  F0 1C
        bcs  L462B                      ; 4627  B0 02
        bcc  L4643                      ; 4629  90 18

L462B:
        lda  K_WORD_1+1                 ; 462B  AD 12 17
        cmp  D41A8                      ; 462E  CD A8 41
        beq  L4637                      ; 4631  F0 04
        bcs  L460B                      ; 4633  B0 D6
        bcc  L4643                      ; 4635  90 0C

L4637:
        lda  K_WORD_1                   ; 4637  AD 11 17
        cmp  D41A7                      ; 463A  CD A7 41
        beq  L4643                      ; 463D  F0 04
        bcs  L460B                      ; 463F  B0 CA
        bcc  L4643                      ; 4641  90 00

L4643:
        clc                             ; 4643  18
        lda  D41A4                      ; 4644  AD A4 41
        adc  D4128                      ; 4647  6D 28 41
        sta  D4128                      ; 464A  8D 28 41
        lda  D41A5                      ; 464D  AD A5 41
        adc  D4129                      ; 4650  6D 29 41
        sta  D4129                      ; 4653  8D 29 41
        clc                             ; 4656  18
        lda  D41A7                      ; 4657  AD A7 41
        adc  D4128                      ; 465A  6D 28 41
        sta  D4128                      ; 465D  8D 28 41
        lda  D41A8                      ; 4660  AD A8 41
        adc  D4129                      ; 4663  6D 29 41
        sta  D4129                      ; 4666  8D 29 41
        clc                             ; 4669  18
        lda  D41AA                      ; 466A  AD AA 41
        adc  D4128                      ; 466D  6D 28 41
        sta  D4128                      ; 4670  8D 28 41
        lda  D41AB                      ; 4673  AD AB 41
        adc  D4129                      ; 4676  6D 29 41
        sta  D4129                      ; 4679  8D 29 41
        clc                             ; 467C  18
        lda  D41AD                      ; 467D  AD AD 41
        adc  D4128                      ; 4680  6D 28 41
        sta  D4128                      ; 4683  8D 28 41
        lda  D41AE                      ; 4686  AD AE 41
        adc  D4129                      ; 4689  6D 29 41
        sta  D4129                      ; 468C  8D 29 41
        clc                             ; 468F  18
        lda  D41B0                      ; 4690  AD B0 41
        adc  D4128                      ; 4693  6D 28 41
        sta  D4128                      ; 4696  8D 28 41
        lda  D41B1                      ; 4699  AD B1 41
        adc  D4129                      ; 469C  6D 29 41
        sta  D4129                      ; 469F  8D 29 41
        clc                             ; 46A2  18
        lda  D41B3                      ; 46A3  AD B3 41
        adc  D4128                      ; 46A6  6D 28 41
        sta  D4128                      ; 46A9  8D 28 41
        lda  D41B4                      ; 46AC  AD B4 41
        adc  D4129                      ; 46AF  6D 29 41
        sta  D4129                      ; 46B2  8D 29 41
        jmp  L446D                      ; 46B5  4C 6D 44

; PIC_COUNT (PTR2 = first PIC_SYMBOLS entry, RESULT = entries): count
; PIC_TEXT against the entries.  RESULT = 1 at the $FF end, 0 at a
; character not in the list.  PIC_COUNT_INT stops at V or '.'.
PIC_COUNT:
        lda  #<PIC_TEXT                 ; 46B8  A9 09
        sta  PTR1                       ; 46BA  85 FB
        lda  #>PIC_TEXT                 ; 46BC  A9 41
        sta  PTR1H                      ; 46BE  85 FC

PIC_COUNT_FROM:
        lda  $00                        ; 46C0  A5 00  should be lda #$00: reads the 6510 port ($2F), see TOKENISER.md 6
        sta  TMP2A                      ; 46C2  85 2A
        lda  PTR2                       ; 46C4  A5 FD
        sta  D4150                      ; 46C6  8D 50 41
        lda  PTR2H                      ; 46C9  A5 FE
        sta  D4151                      ; 46CB  8D 51 41
        lda  RESULT                     ; 46CE  A5 28
        sta  TMP29                      ; 46D0  85 29

L46D2:
        ldy  #$00                       ; 46D2  A0 00

L46D4:
        lda  K_FF,y                     ; 46D4  B9 A6 0F
        cmp  (PTR1),y                   ; 46D7  D1 FB
        beq  L46DF                      ; 46D9  F0 04
        bcs  L46EB                      ; 46DB  B0 0E
        bcc  L46EB                      ; 46DD  90 0C

L46DF:
        iny                             ; 46DF  C8
        cpy  #$01                       ; 46E0  C0 01
        bne  L46D4                      ; 46E2  D0 F0
        beq  L46E6                      ; 46E4  F0 00

L46E6:
        lda  #$01                       ; 46E6  A9 01
        sta  RESULT                     ; 46E8  85 28
        rts                             ; 46EA  60

L46EB:
        ldy  #$00                       ; 46EB  A0 00

L46ED:
        lda  D4159,y                    ; 46ED  B9 59 41
        cmp  (PTR1),y                   ; 46F0  D1 FB
        beq  L46F8                      ; 46F2  F0 04
        bcs  L4734                      ; 46F4  B0 3E
        bcc  L4734                      ; 46F6  90 3C

L46F8:
        iny                             ; 46F8  C8
        cpy  #$02                       ; 46F9  C0 02
        bne  L46ED                      ; 46FB  D0 F0
        beq  L46FF                      ; 46FD  F0 00

L46FF:
        clc                             ; 46FF  18
        lda  #$01                       ; 4700  A9 01
        adc  D415D                      ; 4702  6D 5D 41
        sta  D415D                      ; 4705  8D 5D 41
        bcc  L470D                      ; 4708  90 03
        inc  D415E                      ; 470A  EE 5E 41

L470D:
        lda  #<D415D                    ; 470D  A9 5D
        sta  D4153                      ; 470F  8D 53 41
        lda  #>D415D                    ; 4712  A9 41
        sta  D4154                      ; 4714  8D 54 41
        ldy  #$00                       ; 4717  A0 00

L4719:
        lda  D4159,y                    ; 4719  B9 59 41
        sta  D4144,y                    ; 471C  99 44 41
        iny                             ; 471F  C8
        cpy  #$02                       ; 4720  C0 02
        bne  L4719                      ; 4722  D0 F5

L4724:
        inc  TMP2A                      ; 4724  E6 2A
        clc                             ; 4726  18
        lda  #$02                       ; 4727  A9 02
        adc  PTR1                       ; 4729  65 FB
        sta  PTR1                       ; 472B  85 FB
        bcc  L4731                      ; 472D  90 02
        inc  PTR1H                      ; 472F  E6 FC

L4731:
        jmp  L46D2                      ; 4731  4C D2 46

L4734:
        ldy  #$00                       ; 4734  A0 00

L4736:
        lda  D415B,y                    ; 4736  B9 5B 41
        cmp  (PTR1),y                   ; 4739  D1 FB
        beq  L4741                      ; 473B  F0 04
        bcs  L4770                      ; 473D  B0 31
        bcc  L4770                      ; 473F  90 2F

L4741:
        iny                             ; 4741  C8
        cpy  #$02                       ; 4742  C0 02
        bne  L4736                      ; 4744  D0 F0
        beq  L4748                      ; 4746  F0 00

L4748:
        clc                             ; 4748  18
        lda  #$01                       ; 4749  A9 01
        adc  D415F                      ; 474B  6D 5F 41
        sta  D415F                      ; 474E  8D 5F 41
        bcc  L4756                      ; 4751  90 03
        inc  D4160                      ; 4753  EE 60 41

L4756:
        lda  #<D415F                    ; 4756  A9 5F
        sta  D4153                      ; 4758  8D 53 41
        lda  #>D415F                    ; 475B  A9 41
        sta  D4154                      ; 475D  8D 54 41
        ldy  #$00                       ; 4760  A0 00

L4762:
        lda  D415B,y                    ; 4762  B9 5B 41
        sta  D4144,y                    ; 4765  99 44 41
        iny                             ; 4768  C8
        cpy  #$02                       ; 4769  C0 02
        bne  L4762                      ; 476B  D0 F5
        jmp  L4724                      ; 476D  4C 24 47

L4770:
        ldy  #$00                       ; 4770  A0 00

L4772:
        lda  K_LPAREN,y                 ; 4772  B9 9A 0F
        cmp  (PTR1),y                   ; 4775  D1 FB
        beq  L477D                      ; 4777  F0 04
        bcs  L4784                      ; 4779  B0 09
        bcc  L4784                      ; 477B  90 07

L477D:
        iny                             ; 477D  C8
        cpy  #$01                       ; 477E  C0 01
        bne  L4772                      ; 4780  D0 F0
        beq  L4787                      ; 4782  F0 03

L4784:
        jmp  L47FF                      ; 4784  4C FF 47

L4787:
        lda  #$00                       ; 4787  A9 00
        cmp  TMP2A                      ; 4789  C5 2A
        beq  L4791                      ; 478B  F0 04
        bcs  L479B                      ; 478D  B0 0C
        bcc  L479B                      ; 478F  90 0A

L4791:
        lda  #$00                       ; 4791  A9 00
        sta  RESULT                     ; 4793  85 28
        lda  #$01                       ; 4795  A9 01
        sta  D413C                      ; 4797  8D 3C 41
        rts                             ; 479A  60

L479B:
        lda  #$00                       ; 479B  A9 00
        sta  TMP2A                      ; 479D  85 2A
        lda  D4153                      ; 479F  AD 53 41
        sta  PTR2                       ; 47A2  85 FD
        lda  D4154                      ; 47A4  AD 54 41
        sta  PTR2H                      ; 47A7  85 FE
        ldy  #$00                       ; 47A9  A0 00

L47AB:
        lda  (PTR2),y                   ; 47AB  B1 FD
        sta  D4155,y                    ; 47AD  99 55 41
        iny                             ; 47B0  C8
        cpy  #$02                       ; 47B1  C0 02
        bne  L47AB                      ; 47B3  D0 F6
        inc  PTR1                       ; 47B5  E6 FB
        bne  L47BB                      ; 47B7  D0 02
        inc  PTR1H                      ; 47B9  E6 FC

L47BB:
        ldy  #$00                       ; 47BB  A0 00

L47BD:
        lda  (PTR1),y                   ; 47BD  B1 FB
        sta  D4157,y                    ; 47BF  99 57 41
        iny                             ; 47C2  C8
        cpy  #$02                       ; 47C3  C0 02
        bne  L47BD                      ; 47C5  D0 F6
        clc                             ; 47C7  18
        lda  #$02                       ; 47C8  A9 02
        adc  PTR1                       ; 47CA  65 FB
        sta  PTR1                       ; 47CC  85 FB
        bcc  L47D2                      ; 47CE  90 02
        inc  PTR1H                      ; 47D0  E6 FC

L47D2:
        clc                             ; 47D2  18
        lda  D4155                      ; 47D3  AD 55 41
        adc  D4157                      ; 47D6  6D 57 41
        sta  D4157                      ; 47D9  8D 57 41
        lda  D4156                      ; 47DC  AD 56 41
        adc  D4158                      ; 47DF  6D 58 41
        sta  D4158                      ; 47E2  8D 58 41
        lda  D4157                      ; 47E5  AD 57 41
        bne  L47ED                      ; 47E8  D0 03
        dec  D4158                      ; 47EA  CE 58 41

L47ED:
        dec  D4157                      ; 47ED  CE 57 41

L47F0:
        ldy  #$00                       ; 47F0  A0 00

L47F2:
        lda  D4157,y                    ; 47F2  B9 57 41
        sta  (PTR2),y                   ; 47F5  91 FD
        iny                             ; 47F7  C8
        cpy  #$02                       ; 47F8  C0 02
        bne  L47F2                      ; 47FA  D0 F6
        jmp  L46D2                      ; 47FC  4C D2 46

L47FF:
        ldy  #$00                       ; 47FF  A0 00

L4801:
        lda  D4182,y                    ; 4801  B9 82 41
        cmp  (PTR1),y                   ; 4804  D1 FB
        beq  L480C                      ; 4806  F0 04
        bcs  L4813                      ; 4808  B0 09
        bcc  L4813                      ; 480A  90 07

L480C:
        iny                             ; 480C  C8
        cpy  #$01                       ; 480D  C0 01
        bne  L4801                      ; 480F  D0 F0
        beq  L4827                      ; 4811  F0 14

L4813:
        ldy  #$00                       ; 4813  A0 00

L4815:
        lda  K_01+1,y                   ; 4815  B9 AF 0F
        cmp  (PTR1),y                   ; 4818  D1 FB
        beq  L4820                      ; 481A  F0 04
        bcs  L4833                      ; 481C  B0 15
        bcc  L4833                      ; 481E  90 13

L4820:
        iny                             ; 4820  C8
        cpy  #$01                       ; 4821  C0 01
        bne  L4815                      ; 4823  D0 F0
        beq  L4827                      ; 4825  F0 00

L4827:
        lda  #$01                       ; 4827  A9 01
        cmp  D412B                      ; 4829  CD 2B 41
        beq  L4832                      ; 482C  F0 04
        bcs  L4833                      ; 482E  B0 03
        bcc  L4833                      ; 4830  90 01

L4832:
        rts                             ; 4832  60

L4833:
        lda  D4150                      ; 4833  AD 50 41
        sta  PTR2                       ; 4836  85 FD
        lda  D4151                      ; 4838  AD 51 41
        sta  PTR2H                      ; 483B  85 FE
        lda  TMP29                      ; 483D  A5 29
        sta  RESULT                     ; 483F  85 28

L4841:
        ldy  #$00                       ; 4841  A0 00

L4843:
        lda  (PTR1),y                   ; 4843  B1 FB
        cmp  (PTR2),y                   ; 4845  D1 FD
        beq  L484D                      ; 4847  F0 04
        bcs  L4854                      ; 4849  B0 09
        bcc  L4854                      ; 484B  90 07

L484D:
        iny                             ; 484D  C8
        cpy  #$01                       ; 484E  C0 01
        bne  L4843                      ; 4850  D0 F1
        beq  L486A                      ; 4852  F0 16

L4854:
        inc  PTR2                       ; 4854  E6 FD
        bne  L485A                      ; 4856  D0 02
        inc  PTR2H                      ; 4858  E6 FE

L485A:
        clc                             ; 485A  18
        lda  #$02                       ; 485B  A9 02
        adc  PTR2                       ; 485D  65 FD
        sta  PTR2                       ; 485F  85 FD
        bcc  L4865                      ; 4861  90 02
        inc  PTR2H                      ; 4863  E6 FE

L4865:
        dec  RESULT                     ; 4865  C6 28
        bne  L4841                      ; 4867  D0 D8
        rts                             ; 4869  60

L486A:
        inc  PTR1                       ; 486A  E6 FB
        bne  L4870                      ; 486C  D0 02
        inc  PTR1H                      ; 486E  E6 FC

L4870:
        inc  TMP2A                      ; 4870  E6 2A
        ldy  #$00                       ; 4872  A0 00

L4874:
        lda  (PTR2),y                   ; 4874  B1 FD
        sta  D4144,y                    ; 4876  99 44 41
        iny                             ; 4879  C8
        cpy  #$01                       ; 487A  C0 01
        bne  L4874                      ; 487C  D0 F6
        inc  PTR2                       ; 487E  E6 FD
        bne  L4884                      ; 4880  D0 02
        inc  PTR2H                      ; 4882  E6 FE

L4884:
        lda  PTR2                       ; 4884  A5 FD
        sta  D4153                      ; 4886  8D 53 41
        lda  PTR2H                      ; 4889  A5 FE
        sta  D4154                      ; 488B  8D 54 41
        ldy  #$00                       ; 488E  A0 00

L4890:
        lda  (PTR2),y                   ; 4890  B1 FD
        sta  D4157,y                    ; 4892  99 57 41
        iny                             ; 4895  C8
        cpy  #$02                       ; 4896  C0 02
        bne  L4890                      ; 4898  D0 F6
        inc  D4157                      ; 489A  EE 57 41
        bne  L48A2                      ; 489D  D0 03
        inc  D4158                      ; 489F  EE 58 41

L48A2:
        jmp  L47F0                      ; 48A2  4C F0 47

PIC_COUNT_INT:
        lda  #$0D                       ; 48A5  A9 0D
        sta  RESULT                     ; 48A7  85 28
        lda  #$01                       ; 48A9  A9 01
        sta  D412B                      ; 48AB  8D 2B 41
        jsr  PIC_COUNT                  ; 48AE  20 B8 46
        rts                             ; 48B1  60

PIC_COUNT_FRAC:
        inc  PTR1                       ; 48B2  E6 FB
        bne  L48B8                      ; 48B4  D0 02
        inc  PTR1H                      ; 48B6  E6 FC

L48B8:
        lda  #$0D                       ; 48B8  A9 0D
        sta  RESULT                     ; 48BA  85 28
        jsr  PIC_COUNT_FROM             ; 48BC  20 C0 46
        rts                             ; 48BF  60

PIC_RESET:
        lda  #$1C                       ; 48C0  A9 1C
        sta  RESULT                     ; 48C2  85 28
        lda  #<PIC_SYMBOLS              ; 48C4  A9 61
        sta  PTR2                       ; 48C6  85 FD
        lda  #>PIC_SYMBOLS              ; 48C8  A9 41
        sta  PTR2H                      ; 48CA  85 FE
        lda  K_WORD_0                   ; 48CC  AD 0F 17
        sta  D415D                      ; 48CF  8D 5D 41
        lda  K_WORD_0+1                 ; 48D2  AD 10 17
        sta  D415E                      ; 48D5  8D 5E 41
        lda  K_WORD_0                   ; 48D8  AD 0F 17
        sta  D415F                      ; 48DB  8D 5F 41
        lda  K_WORD_0+1                 ; 48DE  AD 10 17
        sta  D4160                      ; 48E1  8D 60 41

L48E4:
        inc  PTR2                       ; 48E4  E6 FD
        bne  L48EA                      ; 48E6  D0 02
        inc  PTR2H                      ; 48E8  E6 FE

L48EA:
        ldy  #$00                       ; 48EA  A0 00

L48EC:
        lda  K_WORD_0,y                 ; 48EC  B9 0F 17
        sta  (PTR2),y                   ; 48EF  91 FD
        iny                             ; 48F1  C8
        cpy  #$02                       ; 48F2  C0 02
        bne  L48EC                      ; 48F4  D0 F6
        clc                             ; 48F6  18
        lda  #$02                       ; 48F7  A9 02
        adc  PTR2                       ; 48F9  65 FD
        sta  PTR2                       ; 48FB  85 FD
        bcc  L4901                      ; 48FD  90 02
        inc  PTR2H                      ; 48FF  E6 FE

L4901:
        dec  RESULT                     ; 4901  C6 28
        bne  L48E4                      ; 4903  D0 DF
        rts                             ; 4905  60

PIC_NO_CR_DB:
        clc                             ; 4906  18
        lda  D415D                      ; 4907  AD 5D 41
        adc  D415F                      ; 490A  6D 5F 41
        sta  D415F                      ; 490D  8D 5F 41
        lda  D415E                      ; 4910  AD 5E 41
        adc  D4160                      ; 4913  6D 60 41
        sta  D4160                      ; 4916  8D 60 41
        lda  D4160                      ; 4919  AD 60 41
        cmp  K_WORD_0+1                 ; 491C  CD 10 17
        beq  L4925                      ; 491F  F0 04
        bcs  L4931                      ; 4921  B0 0E
        bcc  L4931                      ; 4923  90 0C

L4925:
        lda  D415F                      ; 4925  AD 5F 41
        cmp  K_WORD_0                   ; 4928  CD 0F 17
        beq  L4935                      ; 492B  F0 08
        bcs  L4931                      ; 492D  B0 02
        bcc  L4931                      ; 492F  90 00

L4931:
        lda  #$00                       ; 4931  A9 00
        sta  RESULT                     ; 4933  85 28

L4935:
        rts                             ; 4935  60
        .byte $00,$00,$1A,$FF,$00,$00,$00,$A5,$FB,$8D,$36,$49,$A5,$FC,$8D,$37; 4936
        .byte $49,$A0,$00,$A9,$00,$99,$08,$41,$C8,$C0,$3E,$D0,$F8,$A0,$00,$B1; 4946
        .byte $FB,$99,$28,$00,$C8,$C0,$01,$D0,$F6,$A9,$0F,$25,$28,$85,$28,$A5; 4956
        .byte $28,$8D,$38,$49,$A0,$00,$B1,$FB,$99,$5D,$1F,$C8,$C4,$28,$D0,$F6; 4966
        .byte $18,$A5,$28,$65,$FB,$85,$FB,$90,$02,$E6,$FC,$A0,$00,$B1,$FB,$99; 4976
        .byte $08,$41,$C8,$C0,$20,$D0,$F6,$A9,$00,$8D,$98,$16,$20,$C0,$48,$A9; 4986
        .byte $61,$85,$FD,$A9,$41,$85,$FE,$A9,$0D,$85,$28,$20,$B8,$46,$A9,$00; 4996
        .byte $C5,$28,$F0,$04,$B0,$07,$90,$05,$A9,$00,$85,$28,$60,$AD,$6B,$41; 49A6
        .byte $85,$FB,$AD,$6C,$41,$85,$FC,$AD,$12,$17,$C5,$FC,$F0,$04,$B0,$16; 49B6
        .byte $90,$0B,$AD,$11,$17,$C5,$FB,$F0,$04,$B0,$0B,$90,$00,$18,$A9,$04; 49C6
        .byte $6D,$98,$16,$8D,$98,$16,$18,$AD,$74,$41,$65,$FB,$85,$FB,$AD,$75; 49D6
        .byte $41,$65,$FC,$85,$FC,$18,$AD,$77,$41,$65,$FB,$85,$FB,$AD,$78,$41; 49E6
        .byte $65,$FC,$85,$FC,$AD,$12,$17,$C5,$FC,$F0,$04,$B0,$0D,$90,$53,$AD; 49F6
        .byte $11,$17,$C5,$FB,$F0,$4C,$B0,$02,$90,$48,$AD,$12,$17,$CD,$7B,$41; 4A06
        .byte $F0,$04,$B0,$0E,$90,$3C,$AD,$11,$17,$CD,$7A,$41,$F0,$04,$B0,$02; 4A16
        .byte $90,$30,$AD,$12,$17,$CD,$7E,$41,$F0,$04,$B0,$0E,$90,$24,$AD,$11; 4A26
        .byte $17,$CD,$7D,$41,$F0,$04,$B0,$02,$90,$18,$AD,$12,$17,$CD,$87,$41; 4A36
        .byte $F0,$04,$B0,$36,$90,$0C,$AD,$11,$17,$CD,$86,$41,$F0,$2C,$B0,$2A; 4A46
        .byte $90,$00,$20,$0F,$4D,$A9,$00,$C5,$28,$F0,$1F,$B0,$02,$90,$00,$20; 4A56
        .byte $88,$4C,$AD,$3A,$49,$CD,$29,$41,$F0,$04,$B0,$11,$90,$0C,$AD,$39; 4A66
        .byte $49,$CD,$28,$41,$F0,$07,$B0,$05,$90,$00,$4C,$AE,$49,$20,$C0,$48; 4A76
        .byte $A9,$61,$85,$FD,$A9,$41,$85,$FE,$20,$A5,$48,$AD,$74,$41,$85,$FD; 4A86
        .byte $AD,$75,$41,$85,$FE,$18,$AD,$6B,$41,$65,$FD,$85,$FD,$AD,$6C,$41; 4A96
        .byte $65,$FE,$85,$FE,$18,$AD,$77,$41,$65,$FD,$85,$FD,$AD,$78,$41,$65; 4AA6
        .byte $FE,$85,$FE,$A9,$01,$CD,$41,$41,$F0,$04,$B0,$7F,$90,$7D,$AD,$12; 4AB6
        .byte $17,$CD,$87,$41,$F0,$04,$B0,$1D,$90,$0C,$AD,$11,$17,$CD,$86,$41; 4AC6
        .byte $F0,$13,$B0,$11,$90,$00,$18,$AD,$86,$41,$65,$FD,$85,$FD,$AD,$87; 4AD6
        .byte $41,$65,$FE,$85,$FE,$AD,$12,$17,$CD,$7B,$41,$F0,$04,$B0,$1D,$90; 4AE6
        .byte $0C,$AD,$11,$17,$CD,$7A,$41,$F0,$13,$B0,$11,$90,$00,$18,$AD,$7A; 4AF6
        .byte $41,$65,$FD,$85,$FD,$AD,$7B,$41,$65,$FE,$85,$FE,$AD,$12,$17,$CD; 4B06
        .byte $7E,$41,$F0,$04,$B0,$1D,$90,$0C,$AD,$11,$17,$CD,$7D,$41,$F0,$13; 4B16
        .byte $B0,$11,$90,$00,$18,$AD,$7D,$41,$65,$FD,$85,$FD,$AD,$7E,$41,$65; 4B26
        .byte $FE,$85,$FE,$A5,$FD,$D0,$02,$C6,$FE,$C6,$FD,$A5,$FD,$8D,$3D,$41; 4B36
        .byte $A5,$FE,$8D,$3E,$41,$20,$C0,$48,$A9,$61,$85,$FD,$A9,$41,$85,$FE; 4B46
        .byte $20,$B2,$48,$AD,$74,$41,$85,$FD,$AD,$75,$41,$85,$FE,$18,$AD,$6B; 4B56
        .byte $41,$65,$FD,$85,$FD,$AD,$6C,$41,$65,$FE,$85,$FE,$18,$AD,$77,$41; 4B66
        .byte $65,$FD,$85,$FD,$AD,$78,$41,$65,$FE,$85,$FE,$A9,$01,$CD,$41,$41; 4B76
        .byte $F0,$04,$B0,$2F,$90,$2D,$18,$AD,$86,$41,$65,$FD,$85,$FD,$AD,$87; 4B86
        .byte $41,$65,$FE,$85,$FE,$18,$AD,$7A,$41,$65,$FD,$85,$FD,$AD,$7B,$41; 4B96
        .byte $65,$FE,$85,$FE,$18,$AD,$7D,$41,$65,$FD,$85,$FD,$AD,$7E,$41,$65; 4BA6
        .byte $FE,$85,$FE,$A5,$FD,$8D,$3F,$41,$A5,$FE,$8D,$40,$41,$18,$AD,$3D; 4BB6
        .byte $41,$65,$FD,$85,$FD,$AD,$3E,$41,$65,$FE,$85,$FE,$AD,$5C,$1F,$C5; 4BC6
        .byte $FE,$F0,$04,$B0,$10,$90,$0B,$AD,$5B,$1F,$C5,$FD,$F0,$07,$B0,$05; 4BD6
        .byte $90,$00,$4C,$AE,$49,$AD,$28,$41,$8D,$5E,$1F,$AD,$3D,$41,$8D,$5F; 4BE6
        .byte $1F,$AD,$3F,$41,$8D,$60,$1F,$AD,$96,$0F,$CD,$09,$41,$F0,$1C,$B0; 4BF6
        .byte $02,$90,$00,$AD,$97,$0F,$CD,$09,$41,$F0,$10,$B0,$02,$90,$00,$AD; 4C06
        .byte $85,$41,$CD,$09,$41,$F0,$04,$B0,$47,$90,$45,$AD,$96,$0F,$CD,$0A; 4C16
        .byte $41,$F0,$28,$B0,$02,$90,$00,$AD,$97,$0F,$CD,$0A,$41,$F0,$1C,$B0; 4C26
        .byte $02,$90,$00,$AD,$85,$41,$CD,$0A,$41,$F0,$10,$B0,$02,$90,$00,$18; 4C36
        .byte $A9,$01,$6D,$98,$16,$8D,$98,$16,$4C,$66,$4C,$AD,$09,$41,$CD,$0A; 4C46
        .byte $41,$F0,$EC,$B0,$02,$90,$00,$18,$A9,$02,$6D,$98,$16,$8D,$98,$16; 4C56
        .byte $AD,$98,$16,$8D,$61,$1F,$AD,$36,$49,$85,$FB,$AD,$37,$49,$85,$FC; 4C66
        .byte $A0,$00,$B9,$5D,$1F,$91,$FB,$C8,$CC,$38,$49,$D0,$F5,$A9,$01,$85; 4C76
        .byte $28,$60,$A9,$0C,$85,$28,$A9,$64,$85,$FB,$A9,$41,$85,$FC,$E6,$FB; 4C86
        .byte $D0,$02,$E6,$FC,$A0,$00,$B1,$FB,$99,$FD,$00,$C8,$C0,$02,$D0,$F6; 4C96
        .byte $18,$A5,$FD,$6D,$28,$41,$8D,$28,$41,$A5,$FE,$6D,$29,$41,$8D,$29; 4CA6
        .byte $41,$18,$A9,$02,$65,$FB,$85,$FB,$90,$02,$E6,$FC,$C6,$28,$D0,$CE; 4CB6
        .byte $AD,$5D,$41,$85,$FD,$AD,$5E,$41,$85,$FE,$18,$AD,$5F,$41,$65,$FD; 4CC6
        .byte $85,$FD,$AD,$60,$41,$65,$FE,$85,$FE,$18,$A5,$FD,$6D,$28,$41,$8D; 4CD6
        .byte $28,$41,$A5,$FE,$6D,$29,$41,$8D,$29,$41,$AD,$12,$17,$C5,$FE,$F0; 4CE6
        .byte $04,$B0,$15,$90,$13,$AD,$11,$17,$C5,$FD,$F0,$04,$B0,$0A,$90,$08; 4CF6
        .byte $EE,$28,$41,$D0,$03,$EE,$29,$41,$60,$AD,$74,$41,$8D,$3B,$49,$AD; 4D06
        .byte $75,$41,$8D,$3C,$49,$18,$AD,$77,$41,$6D,$3B,$49,$8D,$3B,$49,$AD; 4D16
        .byte $78,$41,$6D,$3C,$49,$8D,$3C,$49,$AD,$12,$17,$CD,$5E,$41,$F0,$04; 4D26
        .byte $B0,$70,$90,$0C,$AD,$11,$17,$CD,$5D,$41,$F0,$09,$B0,$64,$90,$00; 4D36
        .byte $A9,$00,$85,$28,$60,$AD,$10,$17,$CD,$7B,$41,$F0,$04,$B0,$F1,$90; 4D46
        .byte $EF,$AD,$0F,$17,$CD,$7A,$41,$F0,$04,$B0,$E5,$90,$E3,$AD,$10,$17; 4D56
        .byte $CD,$7E,$41,$F0,$04,$B0,$D9,$90,$D7,$AD,$0F,$17,$CD,$7D,$41,$F0; 4D66
        .byte $04,$B0,$CD,$90,$CB,$AD,$10,$17,$CD,$60,$41,$F0,$04,$B0,$C1,$90; 4D76
        .byte $BF,$AD,$0F,$17,$CD,$5F,$41,$F0,$04,$B0,$B5,$90,$B3,$A0,$00,$B9; 4D86
        .byte $59,$41,$D9,$44,$41,$F0,$04,$B0,$A7,$90,$A5,$C8,$C0,$02,$D0,$EF; 4D96
        .byte $F0,$00,$AD,$12,$17,$CD,$60,$41,$F0,$04,$B0,$56,$90,$92,$AD,$11; 4DA6
        .byte $17,$CD,$5F,$41,$F0,$04,$B0,$4A,$90,$86,$AD,$10,$17,$CD,$7B,$41; 4DB6
        .byte $F0,$04,$B0,$3B,$90,$39,$AD,$0F,$17,$CD,$7A,$41,$F0,$04,$B0,$2F; 4DC6
        .byte $90,$2D,$AD,$10,$17,$CD,$7E,$41,$F0,$04,$B0,$23,$90,$21,$AD,$0F; 4DD6
        .byte $17,$CD,$7D,$41,$F0,$04,$B0,$17,$90,$15,$A0,$00,$B9,$5B,$41,$D9; 4DE6
        .byte $44,$41,$F0,$04,$B0,$09,$90,$07,$C8,$C0,$02,$D0,$EF,$F0,$03,$4C; 4DF6
        .byte $46,$4D,$AD,$10,$17,$CD,$66,$41,$F0,$04,$B0,$11,$90,$0F,$AD,$0F; 4E06
        .byte $17,$CD,$65,$41,$F0,$04,$B0,$05,$90,$03,$4C,$30,$4F,$AD,$10,$17; 4E16
        .byte $CD,$84,$41,$F0,$04,$B0,$D8,$90,$D6,$AD,$0F,$17,$CD,$83,$41,$F0; 4E26
        .byte $04,$B0,$CC,$90,$CA,$20,$41,$4E,$4C,$18,$4F; 4E36

PIC_COUNT_P:
        lda  #<PIC_TEXT                 ; 4E41  A9 09
        sta  PTR1                       ; 4E43  85 FB
        lda  #>PIC_TEXT                 ; 4E45  A9 41
        sta  PTR1H                      ; 4E47  85 FC
        lda  K_WORD_0                   ; 4E49  AD 0F 17
        sta  D4155                      ; 4E4C  8D 55 41
        lda  K_WORD_0+1                 ; 4E4F  AD 10 17
        sta  D4156                      ; 4E52  8D 56 41

L4E55:
        ldy  #$00                       ; 4E55  A0 00

L4E57:
        lda  K_P,y                      ; 4E57  B9 9D 0F
        cmp  (PTR1),y                   ; 4E5A  D1 FB
        beq  L4E62                      ; 4E5C  F0 04
        bcs  L4E69                      ; 4E5E  B0 09
        bcc  L4E69                      ; 4E60  90 07

L4E62:
        iny                             ; 4E62  C8
        cpy  #$01                       ; 4E63  C0 01
        bne  L4E57                      ; 4E65  D0 F0
        beq  L4E91                      ; 4E67  F0 28

L4E69:
        ldy  #$00                       ; 4E69  A0 00

L4E6B:
        lda  K_LPAREN,y                 ; 4E6B  B9 9A 0F
        cmp  (PTR1),y                   ; 4E6E  D1 FB
        beq  L4E76                      ; 4E70  F0 04
        bcs  L4E88                      ; 4E72  B0 14
        bcc  L4E88                      ; 4E74  90 12

L4E76:
        iny                             ; 4E76  C8
        cpy  #$01                       ; 4E77  C0 01
        bne  L4E6B                      ; 4E79  D0 F0
        beq  L4E7D                      ; 4E7B  F0 00

L4E7D:
        clc                             ; 4E7D  18
        lda  #$02                       ; 4E7E  A9 02
        adc  PTR1                       ; 4E80  65 FB
        sta  PTR1                       ; 4E82  85 FB
        bcc  L4E88                      ; 4E84  90 02
        inc  PTR1H                      ; 4E86  E6 FC

L4E88:
        inc  PTR1                       ; 4E88  E6 FB
        bne  L4E8E                      ; 4E8A  D0 02
        inc  PTR1H                      ; 4E8C  E6 FC

L4E8E:
        jmp  L4E55                      ; 4E8E  4C 55 4E

L4E91:
        inc  D4155                      ; 4E91  EE 55 41
        bne  L4E99                      ; 4E94  D0 03
        inc  D4156                      ; 4E96  EE 56 41

L4E99:
        inc  PTR1                       ; 4E99  E6 FB
        bne  L4E9F                      ; 4E9B  D0 02
        inc  PTR1H                      ; 4E9D  E6 FC

L4E9F:
        ldy  #$00                       ; 4E9F  A0 00

L4EA1:
        lda  K_LPAREN,y                 ; 4EA1  B9 9A 0F
        cmp  (PTR1),y                   ; 4EA4  D1 FB
        beq  L4EAC                      ; 4EA6  F0 04
        bcs  L4EEC                      ; 4EA8  B0 42
        bcc  L4EEC                      ; 4EAA  90 40

L4EAC:
        iny                             ; 4EAC  C8
        cpy  #$01                       ; 4EAD  C0 01
        bne  L4EA1                      ; 4EAF  D0 F0
        beq  L4EB3                      ; 4EB1  F0 00

L4EB3:
        inc  PTR1                       ; 4EB3  E6 FB
        bne  L4EB9                      ; 4EB5  D0 02
        inc  PTR1H                      ; 4EB7  E6 FC

L4EB9:
        ldy  #$00                       ; 4EB9  A0 00

L4EBB:
        lda  (PTR1),y                   ; 4EBB  B1 FB
        sta  a:PTR2,y                   ; 4EBD  99 FD 00
        iny                             ; 4EC0  C8
        cpy  #$02                       ; 4EC1  C0 02
        bne  L4EBB                      ; 4EC3  D0 F6
        clc                             ; 4EC5  18
        lda  PTR2                       ; 4EC6  A5 FD
        adc  D4155                      ; 4EC8  6D 55 41
        sta  D4155                      ; 4ECB  8D 55 41
        lda  PTR2H                      ; 4ECE  A5 FE
        adc  D4156                      ; 4ED0  6D 56 41
        sta  D4156                      ; 4ED3  8D 56 41
        lda  D4155                      ; 4ED6  AD 55 41
        bne  L4EDE                      ; 4ED9  D0 03
        dec  D4156                      ; 4EDB  CE 56 41

L4EDE:
        dec  D4155                      ; 4EDE  CE 55 41
        clc                             ; 4EE1  18
        lda  #$02                       ; 4EE2  A9 02
        adc  PTR1                       ; 4EE4  65 FB
        sta  PTR1                       ; 4EE6  85 FB
        bcc  L4EEC                      ; 4EE8  90 02
        inc  PTR1H                      ; 4EEA  E6 FC

L4EEC:
        ldy  #$00                       ; 4EEC  A0 00

L4EEE:
        lda  K_FF,y                     ; 4EEE  B9 A6 0F
        cmp  (PTR1),y                   ; 4EF1  D1 FB
        beq  L4EF9                      ; 4EF3  F0 04
        bcs  L4F00                      ; 4EF5  B0 09
        bcc  L4F00                      ; 4EF7  90 07

L4EF9:
        iny                             ; 4EF9  C8
        cpy  #$01                       ; 4EFA  C0 01
        bne  L4EEE                      ; 4EFC  D0 F0
        beq  L4F17                      ; 4EFE  F0 17

L4F00:
        ldy  #$00                       ; 4F00  A0 00

L4F02:
        lda  K_P,y                      ; 4F02  B9 9D 0F
        cmp  (PTR1),y                   ; 4F05  D1 FB
        beq  L4F0D                      ; 4F07  F0 04
        bcs  L4F17                      ; 4F09  B0 0C
        bcc  L4F17                      ; 4F0B  90 0A

L4F0D:
        iny                             ; 4F0D  C8
        cpy  #$01                       ; 4F0E  C0 01
        bne  L4F02                      ; 4F10  D0 F0
        beq  L4F14                      ; 4F12  F0 00

L4F14:
        jmp  L4E91                      ; 4F14  4C 91 4E

L4F17:
        rts                             ; 4F17  60
        .byte $AD,$56,$41,$CD,$66,$41,$F0,$04,$B0,$32,$90,$30,$AD,$55,$41,$CD; 4F18
        .byte $65,$41,$F0,$04,$B0,$26,$90,$24,$AD,$10,$17,$CD,$81,$41,$F0,$04; 4F28
        .byte $B0,$0E,$90,$0C,$AD,$0F,$17,$CD,$80,$41,$F0,$13,$B0,$02,$90,$00; 4F38
        .byte $AD,$7F,$41,$CD,$44,$41,$F0,$04,$B0,$05,$90,$03,$4C,$46,$4D,$AD; 4F48
        .byte $12,$17,$CD,$84,$41,$F0,$04,$B0,$32,$90,$F1,$AD,$11,$17,$CD,$83; 4F58
        .byte $41,$F0,$04,$B0,$26,$90,$E5,$AD,$10,$17,$CD,$63,$41,$F0,$04,$B0; 4F68
        .byte $DB,$90,$D9,$AD,$0F,$17,$CD,$62,$41,$F0,$04,$B0,$CF,$90,$CD,$AD; 4F78
        .byte $82,$41,$CD,$44,$41,$F0,$C5,$B0,$02,$90,$00,$AD,$12,$17,$CD,$63; 4F88
        .byte $41,$F0,$04,$B0,$0E,$90,$7D,$AD,$11,$17,$CD,$62,$41,$F0,$04,$B0; 4F98
        .byte $02,$90,$71,$AD,$12,$17,$CD,$87,$41,$F0,$04,$B0,$0E,$90,$0F,$AD; 4FA8
        .byte $11,$17,$CD,$86,$41,$F0,$60,$B0,$02,$90,$03,$4C,$66,$50,$A9,$01; 4FB8
        .byte $8D,$41,$41,$18,$A9,$20,$6D,$98,$16,$8D,$98,$16,$AD,$10,$17,$CD; 4FC8
        .byte $3C,$49,$F0,$04,$B0,$3E,$90,$3C,$AD,$0F,$17,$CD,$3B,$49,$F0,$04; 4FD8
        .byte $B0,$32,$90,$30,$AD,$12,$17,$CD,$7B,$41,$F0,$04,$B0,$0E,$90,$24; 4FE8
        .byte $AD,$11,$17,$CD,$7A,$41,$F0,$04,$B0,$02,$90,$18,$AD,$12,$17,$CD; 4FF8
        .byte $7E,$41,$F0,$04,$B0,$11,$90,$0C,$AD,$11,$17,$CD,$7D,$41,$F0,$07; 5008
        .byte $B0,$05,$90,$00,$4C,$46,$4D,$A9,$09,$85,$FB,$A9,$41,$85,$FC,$AD; 5018
        .byte $96,$0F,$CD,$09,$41,$F0,$10,$B0,$02,$90,$00,$AD,$97,$0F,$CD,$09; 5028
        .byte $41,$F0,$04,$B0,$08,$90,$06,$E6,$FB,$D0,$02,$E6,$FC,$AD,$85,$41; 5038
        .byte $85,$28,$AD,$86,$41,$8D,$57,$41,$AD,$87,$41,$8D,$58,$41,$20,$89; 5048
        .byte $52,$A9,$00,$C5,$28,$F0,$04,$B0,$05,$90,$03,$4C,$46,$4D,$AD,$12; 5058
        .byte $17,$CD,$7B,$41,$F0,$04,$B0,$0E,$90,$0F,$AD,$11,$17,$CD,$7A,$41; 5068
        .byte $F0,$2D,$B0,$02,$90,$03,$4C,$1A,$51,$A9,$01,$8D,$41,$41,$18,$A9; 5078
        .byte $80,$6D,$98,$16,$8D,$98,$16,$AD,$10,$17,$CD,$3C,$49,$F0,$04,$B0; 5088
        .byte $CA,$90,$C8,$AD,$0F,$17,$CD,$3B,$49,$F0,$04,$B0,$BE,$90,$BC,$AD; 5098
        .byte $10,$17,$CD,$7E,$41,$F0,$04,$B0,$B2,$90,$B0,$AD,$0F,$17,$CD,$7D; 50A8
        .byte $41,$F0,$04,$B0,$A6,$90,$A4,$A9,$01,$CD,$41,$41,$F0,$1C,$B0,$02; 50B8
        .byte $90,$00,$AD,$96,$0F,$CD,$09,$41,$F0,$48,$B0,$02,$90,$00,$AD,$96; 50C8
        .byte $0F,$CD,$44,$41,$F0,$3C,$B0,$83,$90,$81,$A9,$09,$85,$FB,$A9,$41; 50D8
        .byte $85,$FC,$AD,$85,$41,$CD,$09,$41,$F0,$04,$B0,$08,$90,$06,$E6,$FB; 50E8
        .byte $D0,$02,$E6,$FC,$AD,$96,$0F,$85,$28,$AD,$7A,$41,$8D,$57,$41,$AD; 50F8
        .byte $7B,$41,$8D,$58,$41,$20,$89,$52,$A9,$00,$C5,$28,$F0,$45,$B0,$02; 5108
        .byte $90,$00,$AD,$12,$17,$CD,$7E,$41,$F0,$04,$B0,$0E,$90,$0F,$AD,$11; 5118
        .byte $17,$CD,$7D,$41,$F0,$30,$B0,$02,$90,$03,$4C,$B9,$51,$A9,$01,$8D; 5128
        .byte $41,$41,$18,$A9,$40,$6D,$98,$16,$8D,$98,$16,$AD,$10,$17,$CD,$3C; 5138
        .byte $49,$F0,$04,$B0,$0E,$90,$0C,$AD,$0F,$17,$CD,$3B,$49,$F0,$07,$B0; 5148
        .byte $02,$90,$00,$4C,$46,$4D,$A9,$01,$CD,$41,$41,$F0,$1C,$B0,$02,$90; 5158
        .byte $00,$AD,$97,$0F,$CD,$09,$41,$F0,$48,$B0,$02,$90,$00,$AD,$97,$0F; 5168
        .byte $CD,$44,$41,$F0,$3C,$B0,$DC,$90,$DA,$A9,$09,$85,$FB,$A9,$41,$85; 5178
        .byte $FC,$AD,$85,$41,$CD,$09,$41,$F0,$04,$B0,$08,$90,$06,$E6,$FB,$D0; 5188
        .byte $02,$E6,$FC,$AD,$97,$0F,$85,$28,$AD,$7D,$41,$8D,$57,$41,$AD,$7E; 5198
        .byte $41,$8D,$58,$41,$20,$89,$52,$A9,$00,$C5,$28,$F0,$A6,$B0,$02,$90; 51A8
        .byte $00,$AD,$10,$17,$CD,$75,$41,$F0,$04,$B0,$0E,$90,$0C,$AD,$0F,$17; 51B8
        .byte $CD,$74,$41,$F0,$46,$B0,$02,$90,$00,$18,$A9,$10,$6D,$98,$16,$8D; 51C8
        .byte $98,$16,$AD,$10,$17,$CD,$78,$41,$F0,$04,$B0,$0E,$90,$0C,$AD,$0F; 51D8
        .byte $17,$CD,$77,$41,$F0,$07,$B0,$02,$90,$00,$4C,$46,$4D,$AD,$A9,$0F; 51E8
        .byte $85,$28,$AD,$74,$41,$8D,$57,$41,$AD,$75,$41,$8D,$58,$41,$20,$53; 51F8
        .byte $52,$A9,$00,$C5,$28,$F0,$E3,$B0,$02,$90,$00,$AD,$10,$17,$CD,$78; 5208
        .byte $41,$F0,$04,$B0,$0E,$90,$0C,$AD,$0F,$17,$CD,$77,$41,$F0,$2B,$B0; 5218
        .byte $02,$90,$00,$18,$A9,$08,$6D,$98,$16,$8D,$98,$16,$AD,$94,$0F,$85; 5228
        .byte $28,$AD,$77,$41,$8D,$57,$41,$AD,$78,$41,$8D,$58,$41,$20,$53,$52; 5238
        .byte $A9,$00,$C5,$28,$F0,$A4,$B0,$02,$90,$00,$60,$A9,$09,$85,$FB,$A9; 5248
        .byte $41,$85,$FC,$AD,$85,$41,$CD,$09,$41,$F0,$1C,$B0,$02,$90,$00,$AD; 5258
        .byte $96,$0F,$CD,$09,$41,$F0,$10,$B0,$02,$90,$00,$AD,$97,$0F,$CD,$09; 5268
        .byte $41,$F0,$04,$B0,$08,$90,$06,$E6,$FB,$D0,$02,$E6,$FC,$20,$89,$52; 5278
        .byte $60,$AD,$0F,$17,$85,$FD,$AD,$10,$17,$85,$FE,$A0,$00,$B9,$28,$00; 5288
        .byte $D1,$FB,$F0,$04,$B0,$09,$90,$07,$C8,$C0,$01,$D0,$F0,$F0,$03,$4C; 5298
        .byte $28,$53,$E6,$FD,$D0,$02,$E6,$FE,$E6,$FB,$D0,$02,$E6,$FC,$A9,$01; 52A8
        .byte $CD,$42,$41,$F0,$04,$B0,$07,$90,$05,$A9,$01,$8D,$43,$41,$A0,$00; 52B8
        .byte $B9,$9A,$0F,$D1,$FB,$F0,$04,$B0,$3D,$90,$3B,$C8,$C0,$01,$D0,$F0; 52C8
        .byte $F0,$00,$E6,$FB,$D0,$02,$E6,$FC,$A0,$00,$B1,$FB,$99,$55,$41,$C8; 52D8
        .byte $C0,$02,$D0,$F6,$18,$AD,$55,$41,$65,$FD,$85,$FD,$AD,$56,$41,$65; 52E8
        .byte $FE,$85,$FE,$A5,$FD,$D0,$02,$C6,$FE,$C6,$FD,$18,$A9,$02,$65,$FB; 52F8
        .byte $85,$FB,$90,$02,$E6,$FC,$A0,$00,$B9,$A6,$0F,$D1,$FB,$F0,$04,$B0; 5308
        .byte $0C,$90,$0A,$C8,$C0,$01,$D0,$F0,$F0,$00,$4C,$BC,$53,$4C,$93,$52; 5318
        .byte $A0,$00,$B1,$FB,$99,$29,$00,$C8,$C0,$01,$D0,$F6,$A5,$29,$CD,$7F; 5328
        .byte $41,$F0,$25,$B0,$02,$90,$00,$A5,$29,$CD,$A2,$0F,$F0,$1A,$B0,$02; 5338
        .byte $90,$00,$A5,$29,$CD,$B0,$0F,$F0,$0F,$B0,$02,$90,$00,$A5,$29,$CD; 5348
        .byte $93,$0F,$F0,$04,$B0,$30,$90,$2E,$E6,$FB,$D0,$02,$E6,$FC,$A0,$00; 5358
        .byte $B9,$9A,$0F,$D1,$FB,$F0,$04,$B0,$9D,$90,$9B,$C8,$C0,$01,$D0,$F0; 5368
        .byte $F0,$00,$18,$A9,$02,$65,$FB,$85,$FB,$90,$02,$E6,$FC,$E6,$FB,$D0; 5378
        .byte $02,$E6,$FC,$4C,$0E,$53,$A5,$29,$CD,$AF,$0F,$F0,$0F,$B0,$02,$90; 5388
        .byte $00,$A5,$29,$CD,$82,$41,$F0,$04,$B0,$0A,$90,$08,$A9,$01,$8D,$42; 5398
        .byte $41,$4C,$60,$53,$A9,$01,$CD,$43,$41,$F0,$04,$B0,$07,$90,$05,$A9; 53A8
        .byte $00,$85,$28,$60,$A5,$FE,$CD,$58,$41,$F0,$04,$B0,$F2,$90,$F0,$A5; 53B8
        .byte $FD,$CD,$57,$41,$F0,$ED,$B0,$E7,$90,$E5,$EA; 53C8

; ----------------------------------------------------------------------
;  DT_LINE: de-tokenise one line record into OUTBUF (used by LIST and CRUNCH).
;  Byte < $08 ends the line, $0A = symbol reference, $11 = period,
;  $Dn = n extra blank columns, a reserved-word token prints its word,
;  anything else is printed as the character itself.
; ----------------------------------------------------------------------
DT_LINE:
        lda  #<LINE_BODY                ; 53D3  A9 A3
        sta  D5419                      ; 53D5  8D 19 54
        lda  #>LINE_BODY                ; 53D8  A9 16
        sta  D541A                      ; 53DA  8D 1A 54
        jsr  L5425                      ; 53DD  20 25 54
        lda  #<LINE_NUM                 ; 53E0  A9 9E
        sta  PTR1                       ; 53E2  85 FB
        lda  #>LINE_NUM                 ; 53E4  A9 16
        sta  PTR1H                      ; 53E6  85 FC
        lda  #<OUTBUF                   ; 53E8  A9 2A
        sta  PTR2                       ; 53EA  85 FD
        lda  #>OUTBUF                   ; 53EC  A9 0F
        sta  PTR2H                      ; 53EE  85 FE
        jsr  UNPACK_BCD3                ; 53F0  20 AC 1A
        jsr  PRINT_OUTBUF               ; 53F3  20 17 1B
        lda  #$45                       ; 53F6  A9 45
        cmp  CUR_OVERLAY                ; 53F8  CD AF 0E
        beq  L5401                      ; 53FB  F0 04
        bcs  L540F                      ; 53FD  B0 10
        bcc  L540F                      ; 53FF  90 0E

L5401:
        lda  #$01                       ; 5401  A9 01
        cmp  LIB_FLAG_171A              ; 5403  CD 1A 17
        beq  L540C                      ; 5406  F0 04
        bcs  L540F                      ; 5408  B0 05
        bcc  L540F                      ; 540A  90 03

L540C:
        jsr  L3B2A                      ; 540C  20 2A 3B

L540F:
        rts                             ; 540F  60
D5410:
        .byte $CC                       ; 5410
D5411:
        .byte $4C                       ; 5411
D5412:
        .byte $36                       ; 5412
D5413:
        .byte $37                       ; 5413
D5414:
        .byte $35                       ; 5414
D5415:
        .byte $20                       ; 5415
D5416:
        .byte $00                       ; 5416
D5417:
        .byte $00                       ; 5417
D5418:
        .byte $DB                       ; 5418
D5419:
        .byte $00                       ; 5419
D541A:
        .byte $00                       ; 541A
D541B:
        .byte $00                       ; 541B
D541C:
        .byte $00                       ; 541C
D541D:
        .byte $00                       ; 541D
D541E:
        .byte $00                       ; 541E
D541F:
        .byte $00                       ; 541F
D5420:
        .byte $00                       ; 5420
D5421:
        .word OUTBUF+11                 ; 5421
D5423:
        .word OUTBUF+6                  ; 5423

L5425:
        lda  #$00                       ; 5425  A9 00
        sta  D5418                      ; 5427  8D 18 54
        lda  D5423                      ; 542A  AD 23 54
        sta  PTR2                       ; 542D  85 FD
        lda  D5423+1                    ; 542F  AD 24 54
        sta  PTR2H                      ; 5432  85 FE
        lda  #$01                       ; 5434  A9 01
        cmp  LINE_HDR                   ; 5436  CD 9D 16
        beq  L543F                      ; 5439  F0 04
        bcs  L5455                      ; 543B  B0 18
        bcc  L5455                      ; 543D  90 16

L543F:
        lda  D5419                      ; 543F  AD 19 54
        sta  PTR1                       ; 5442  85 FB
        lda  D541A                      ; 5444  AD 1A 54
        sta  PTR1H                      ; 5447  85 FC
        ldy  #$00                       ; 5449  A0 00

L544B:
        lda  (PTR1),y                   ; 544B  B1 FB
        sta  (PTR2),y                   ; 544D  91 FD
        iny                             ; 544F  C8
        cpy  #$4A                       ; 5450  C0 4A
        bne  L544B                      ; 5452  D0 F7
        rts                             ; 5454  60

L5455:
        ldy  #$00                       ; 5455  A0 00
        lda  K_SPACE                    ; 5457  AD 92 0F

L545A:
        sta  (PTR2),y                   ; 545A  91 FD
        iny                             ; 545C  C8
        cpy  #$4A                       ; 545D  C0 4A
        bne  L545A                      ; 545F  D0 F9
        inc  PTR2                       ; 5461  E6 FD
        bne  L5467                      ; 5463  D0 02
        inc  PTR2H                      ; 5465  E6 FE

L5467:
        lda  PTR2                       ; 5467  A5 FD
        sta  D541B                      ; 5469  8D 1B 54
        lda  PTR2H                      ; 546C  A5 FE
        sta  D541C                      ; 546E  8D 1C 54
        jsr  DT_SKIP_TOKEN              ; 5471  20 74 58
        lda  #$10                       ; 5474  A9 10
        cmp  RESULT                     ; 5476  C5 28
        beq  L547E                      ; 5478  F0 04
        bcs  L54B4                      ; 547A  B0 38
        bcc  L54B4                      ; 547C  90 36

L547E:
        jsr  DT_SKIP_TOKEN              ; 547E  20 74 58
        jsr  DT_SYMREF                  ; 5481  20 85 55
        jsr  DT_SKIP_TOKEN              ; 5484  20 74 58
        lda  #$11                       ; 5487  A9 11
        cmp  RESULT                     ; 5489  C5 28
        beq  L5491                      ; 548B  F0 04
        bcs  L549A                      ; 548D  B0 0B
        bcc  L549A                      ; 548F  90 09

L5491:
        jsr  DT_PERIOD                  ; 5491  20 7B 5A
        jsr  L59FA                      ; 5494  20 FA 59
        jmp  L5824                      ; 5497  4C 24 58

L549A:
        lda  RESULT                     ; 549A  A5 28
        sta  TMP29                      ; 549C  85 29
        lda  #$F0                       ; 549E  A9 F0
        and  TMP29                      ; 54A0  25 29
        sta  TMP29                      ; 54A2  85 29
        lda  #$D0                       ; 54A4  A9 D0
        cmp  TMP29                      ; 54A6  C5 29
        beq  L54B1                      ; 54A8  F0 07
        bcs  L54AE                      ; 54AA  B0 02
        bcc  L54AE                      ; 54AC  90 00

L54AE:
        jsr  L5A24                      ; 54AE  20 24 5A

L54B1:
        jmp  L5827                      ; 54B1  4C 27 58

L54B4:
        lda  RESULT                     ; 54B4  A5 28
        sta  TMP29                      ; 54B6  85 29
        lda  #$F0                       ; 54B8  A9 F0
        and  TMP29                      ; 54BA  25 29
        sta  TMP29                      ; 54BC  85 29
        lda  #$D0                       ; 54BE  A9 D0
        cmp  TMP29                      ; 54C0  C5 29
        beq  L54C8                      ; 54C2  F0 04
        bcs  L54CE                      ; 54C4  B0 08
        bcc  L54CE                      ; 54C6  90 06

L54C8:
        jsr  DT_SPACES                  ; 54C8  20 70 55
        jmp  L5824                      ; 54CB  4C 24 58

L54CE:
        lda  #$09                       ; 54CE  A9 09
        cmp  RESULT                     ; 54D0  C5 28
        beq  L551D                      ; 54D2  F0 49
        bcs  L54D8                      ; 54D4  B0 02
        bcc  L54D8                      ; 54D6  90 00

L54D8:
        lda  #$08                       ; 54D8  A9 08
        cmp  RESULT                     ; 54DA  C5 28
        beq  L553D                      ; 54DC  F0 5F
        bcs  L5500                      ; 54DE  B0 20
        bcc  L54E2                      ; 54E0  90 00

L54E2:
        lda  #$0A                       ; 54E2  A9 0A
        cmp  RESULT                     ; 54E4  C5 28
        beq  L554C                      ; 54E6  F0 64
        bcs  L54EC                      ; 54E8  B0 02
        bcc  L54EC                      ; 54EA  90 00

L54EC:
        lda  #$11                       ; 54EC  A9 11
        cmp  RESULT                     ; 54EE  C5 28
        beq  L555E                      ; 54F0  F0 6C
        bcs  L54F6                      ; 54F2  B0 02
        bcc  L54F6                      ; 54F4  90 00

L54F6:
        lda  #$03                       ; 54F6  A9 03
        cmp  RESULT                     ; 54F8  C5 28
        beq  L5500                      ; 54FA  F0 04
        bcs  L5517                      ; 54FC  B0 19
        bcc  L5517                      ; 54FE  90 17

L5500:
        lda  D541B                      ; 5500  AD 1B 54
        sta  PTR2                       ; 5503  85 FD
        lda  D541C                      ; 5505  AD 1C 54
        sta  PTR2H                      ; 5508  85 FE
        ldy  #$00                       ; 550A  A0 00

L550C:
        lda  K_CR,y                     ; 550C  B9 A5 0F
        sta  (PTR2),y                   ; 550F  91 FD
        iny                             ; 5511  C8
        cpy  #$01                       ; 5512  C0 01
        bne  L550C                      ; 5514  D0 F6
        rts                             ; 5516  60

L5517:
        jsr  L590E                      ; 5517  20 0E 59
        jmp  L5824                      ; 551A  4C 24 58

L551D:
        ldy  #$00                       ; 551D  A0 00

L551F:
        lda  K_ZERO2,y                  ; 551F  B9 AC 0F
        sta  (PTR2),y                   ; 5522  91 FD
        iny                             ; 5524  C8
        cpy  #$02                       ; 5525  C0 02
        bne  L551F                      ; 5527  D0 F6

L5529:
        clc                             ; 5529  18
        lda  #$02                       ; 552A  A9 02
        adc  D541B                      ; 552C  6D 1B 54
        sta  D541B                      ; 552F  8D 1B 54
        bcc  L5537                      ; 5532  90 03
        inc  D541C                      ; 5534  EE 1C 54

L5537:
        jsr  L59FA                      ; 5537  20 FA 59
        jmp  L5824                      ; 553A  4C 24 58

L553D:
        ldy  #$00                       ; 553D  A0 00

L553F:
        lda  K_SEVEN,y                  ; 553F  B9 AA 0F
        sta  (PTR2),y                   ; 5542  91 FD
        iny                             ; 5544  C8
        cpy  #$02                       ; 5545  C0 02
        bne  L553F                      ; 5547  D0 F6
        jmp  L5529                      ; 5549  4C 29 55

L554C:
        lda  D5421                      ; 554C  AD 21 54
        sta  D541B                      ; 554F  8D 1B 54
        lda  D5421+1                    ; 5552  AD 22 54
        sta  D541C                      ; 5555  8D 1C 54
        jsr  DT_SYMREF                  ; 5558  20 85 55
        jmp  L5824                      ; 555B  4C 24 58

L555E:
        lda  D5421                      ; 555E  AD 21 54
        sta  D541B                      ; 5561  8D 1B 54
        lda  D5421+1                    ; 5564  AD 22 54
        sta  D541C                      ; 5567  8D 1C 54
        jsr  DT_PERIOD                  ; 556A  20 7B 5A
        jmp  L5824                      ; 556D  4C 24 58

DT_SPACES:
        lda  #$0F                       ; 5570  A9 0F
        and  RESULT                     ; 5572  25 28
        sta  RESULT                     ; 5574  85 28
        clc                             ; 5576  18
        lda  RESULT                     ; 5577  A5 28
        adc  D541B                      ; 5579  6D 1B 54
        sta  D541B                      ; 557C  8D 1B 54
        bcc  L5584                      ; 557F  90 03
        inc  D541C                      ; 5581  EE 1C 54

L5584:
        rts                             ; 5584  60

DT_SYMREF:
        lda  D5416                      ; 5585  AD 16 54
        sta  PTR2                       ; 5588  85 FD
        lda  D5417                      ; 558A  AD 17 54
        sta  PTR2H                      ; 558D  85 FE
        ldy  #$00                       ; 558F  A0 00

L5591:
        lda  (PTR2),y                   ; 5591  B1 FD
        sta  a:RESULT,y                 ; 5593  99 28 00
        iny                             ; 5596  C8
        cpy  #$01                       ; 5597  C0 01
        bne  L5591                      ; 5599  D0 F6
        lda  RESULT                     ; 559B  A5 28
        sta  TMP29                      ; 559D  85 29
        lda  #$0F                       ; 559F  A9 0F
        and  TMP29                      ; 55A1  25 29
        sta  TMP29                      ; 55A3  85 29
        inc  PTR2                       ; 55A5  E6 FD
        bne  L55AB                      ; 55A7  D0 02
        inc  PTR2H                      ; 55A9  E6 FE

L55AB:
        ldy  #$00                       ; 55AB  A0 00

L55AD:
        lda  (PTR2),y                   ; 55AD  B1 FD
        sta  TK_LIT_FLAG,y              ; 55AF  99 3D 20
        iny                             ; 55B2  C8
        cpy  #$01                       ; 55B3  C0 01
        bne  L55AD                      ; 55B5  D0 F6
        dec  TMP29                      ; 55B7  C6 29
        clc                             ; 55B9  18
        lda  TMP29                      ; 55BA  A5 29
        adc  PTR2                       ; 55BC  65 FD
        sta  PTR2                       ; 55BE  85 FD
        bcc  L55C4                      ; 55C0  90 02
        inc  PTR2H                      ; 55C2  E6 FE

L55C4:
        ldy  #$00                       ; 55C4  A0 00

L55C6:
        lda  (PTR2),y                   ; 55C6  B1 FD
        sta  a:TMP2A,y                  ; 55C8  99 2A 00
        iny                             ; 55CB  C8
        cpy  #$01                       ; 55CC  C0 01
        bne  L55C6                      ; 55CE  D0 F6
        inc  PTR2                       ; 55D0  E6 FD
        bne  L55D6                      ; 55D2  D0 02
        inc  PTR2H                      ; 55D4  E6 FE

L55D6:
        lda  PTR2                       ; 55D6  A5 FD
        sta  PTR1                       ; 55D8  85 FB
        lda  PTR2H                      ; 55DA  A5 FE
        sta  PTR1H                      ; 55DC  85 FC
        lda  #$03                       ; 55DE  A9 03
        cmp  RESULT                     ; 55E0  C5 28
        beq  L55F8                      ; 55E2  F0 14
        bcs  L55E8                      ; 55E4  B0 02
        bcc  L55E8                      ; 55E6  90 00

L55E8:
        lda  #$A4                       ; 55E8  A9 A4
        cmp  RESULT                     ; 55EA  C5 28
        beq  L55F2                      ; 55EC  F0 04
        bcs  L55F5                      ; 55EE  B0 05
        bcc  L55F2                      ; 55F0  90 00

L55F2:
        jmp  L56E9                      ; 55F2  4C E9 56

L55F5:
        jmp  L5688                      ; 55F5  4C 88 56

L55F8:
        lda  #$02                       ; 55F8  A9 02
        cmp  TK_LIT_FLAG                ; 55FA  CD 3D 20
        beq  L5603                      ; 55FD  F0 04
        bcs  L5619                      ; 55FF  B0 18
        bcc  L5603                      ; 5601  90 00

L5603:
        lda  D5423                      ; 5603  AD 23 54
        sta  PTR2                       ; 5606  85 FD
        lda  D5423+1                    ; 5608  AD 24 54
        sta  PTR2H                      ; 560B  85 FE
        ldy  #$00                       ; 560D  A0 00

L560F:
        lda  K_MINUS,y                  ; 560F  B9 97 0F
        sta  (PTR2),y                   ; 5612  91 FD
        iny                             ; 5614  C8
        cpy  #$01                       ; 5615  C0 01
        bne  L560F                      ; 5617  D0 F6

L5619:
        jsr  L5A4C                      ; 5619  20 4C 5A
        lda  D541B                      ; 561C  AD 1B 54
        sta  PTR2                       ; 561F  85 FD
        lda  D541C                      ; 5621  AD 1C 54
        sta  PTR2H                      ; 5624  85 FE
        dec  TMP2A                      ; 5626  C6 2A
        ldy  #$00                       ; 5628  A0 00

L562A:
        lda  (PTR1),y                   ; 562A  B1 FB
        sta  (PTR2),y                   ; 562C  91 FD
        iny                             ; 562E  C8
        cpy  #$01                       ; 562F  C0 01
        bne  L562A                      ; 5631  D0 F7

L5633:
        inc  PTR1                       ; 5633  E6 FB
        bne  L5639                      ; 5635  D0 02
        inc  PTR1H                      ; 5637  E6 FC

L5639:
        inc  PTR2                       ; 5639  E6 FD
        bne  L563F                      ; 563B  D0 02
        inc  PTR2H                      ; 563D  E6 FE

L563F:
        ldy  #$00                       ; 563F  A0 00

L5641:
        lda  (PTR1),y                   ; 5641  B1 FB
        sta  (PTR2),y                   ; 5643  91 FD
        iny                             ; 5645  C8
        cpy  #$01                       ; 5646  C0 01
        bne  L5641                      ; 5648  D0 F7
        dec  TMP2A                      ; 564A  C6 2A
        bne  L565F                      ; 564C  D0 11
        inc  PTR2                       ; 564E  E6 FD
        bne  L5654                      ; 5650  D0 02
        inc  PTR2H                      ; 5652  E6 FE

L5654:
        lda  PTR2                       ; 5654  A5 FD
        sta  D541B                      ; 5656  8D 1B 54
        lda  PTR2H                      ; 5659  A5 FE
        sta  D541C                      ; 565B  8D 1C 54
        rts                             ; 565E  60

L565F:
        ldy  #$00                       ; 565F  A0 00

L5661:
        lda  K_QUOTE,y                  ; 5661  B9 9E 0F
        cmp  (PTR1),y                   ; 5664  D1 FB
        beq  L566C                      ; 5666  F0 04
        bcs  L5633                      ; 5668  B0 C9
        bcc  L5633                      ; 566A  90 C7

L566C:
        iny                             ; 566C  C8
        cpy  #$01                       ; 566D  C0 01
        bne  L5661                      ; 566F  D0 F0
        beq  L5673                      ; 5671  F0 00

L5673:
        inc  PTR2                       ; 5673  E6 FD
        bne  L5679                      ; 5675  D0 02
        inc  PTR2H                      ; 5677  E6 FE

L5679:
        ldy  #$00                       ; 5679  A0 00

L567B:
        lda  K_QUOTE,y                  ; 567B  B9 9E 0F
        sta  (PTR2),y                   ; 567E  91 FD
        iny                             ; 5680  C8
        cpy  #$01                       ; 5681  C0 01
        bne  L567B                      ; 5683  D0 F6
        jmp  L5633                      ; 5685  4C 33 56

L5688:
        lda  #$13                       ; 5688  A9 13
        cmp  RESULT                     ; 568A  C5 28
        beq  L56C5                      ; 568C  F0 37
        bcs  L5692                      ; 568E  B0 02
        bcc  L5692                      ; 5690  90 00

L5692:
        lda  D5418                      ; 5692  AD 18 54
        cmp  K_LPAREN                   ; 5695  CD 9A 0F
        beq  L56A1                      ; 5698  F0 07
        bcs  L569E                      ; 569A  B0 02
        bcc  L569E                      ; 569C  90 00

L569E:
        jsr  L5A4C                      ; 569E  20 4C 5A

L56A1:
        lda  D541B                      ; 56A1  AD 1B 54
        sta  PTR2                       ; 56A4  85 FD
        lda  D541C                      ; 56A6  AD 1C 54
        sta  PTR2H                      ; 56A9  85 FE
        ldy  #$00                       ; 56AB  A0 00

L56AD:
        lda  (PTR1),y                   ; 56AD  B1 FB
        sta  (PTR2),y                   ; 56AF  91 FD
        iny                             ; 56B1  C8
        cpy  TMP2A                      ; 56B2  C4 2A
        bne  L56AD                      ; 56B4  D0 F7
        clc                             ; 56B6  18
        lda  TMP2A                      ; 56B7  A5 2A
        adc  D541B                      ; 56B9  6D 1B 54
        sta  D541B                      ; 56BC  8D 1B 54
        bcc  L56C4                      ; 56BF  90 03
        inc  D541C                      ; 56C1  EE 1C 54

L56C4:
        rts                             ; 56C4  60

L56C5:
        lda  D5418                      ; 56C5  AD 18 54
        cmp  K_LPAREN                   ; 56C8  CD 9A 0F
        beq  L56A1                      ; 56CB  F0 D4
        bcs  L56D1                      ; 56CD  B0 02
        bcc  L56D1                      ; 56CF  90 00

L56D1:
        lda  D5418                      ; 56D1  AD 18 54
        cmp  K_PLUS                     ; 56D4  CD 96 0F
        beq  L56A1                      ; 56D7  F0 C8
        bcs  L56DD                      ; 56D9  B0 02
        bcc  L56DD                      ; 56DB  90 00

L56DD:
        lda  D5418                      ; 56DD  AD 18 54
        cmp  K_MINUS                    ; 56E0  CD 97 0F
        beq  L56A1                      ; 56E3  F0 BC
        bcs  L569E                      ; 56E5  B0 B7
        bcc  L569E                      ; 56E7  90 B5

L56E9:
        jsr  L5A4C                      ; 56E9  20 4C 5A
        lda  D541B                      ; 56EC  AD 1B 54
        sta  PTR2                       ; 56EF  85 FD
        lda  D541C                      ; 56F1  AD 1C 54
        sta  PTR2H                      ; 56F4  85 FE

L56F6:
        ldy  #$00                       ; 56F6  A0 00

L56F8:
        lda  (PTR1),y                   ; 56F8  B1 FB
        cmp  K_FF,y                     ; 56FA  D9 A6 0F
        beq  L5703                      ; 56FD  F0 04
        bcs  L5715                      ; 56FF  B0 14
        bcc  L5715                      ; 5701  90 12

L5703:
        iny                             ; 5703  C8
        cpy  #$01                       ; 5704  C0 01
        bne  L56F8                      ; 5706  D0 F0
        beq  L570A                      ; 5708  F0 00

L570A:
        lda  PTR2                       ; 570A  A5 FD
        sta  D541B                      ; 570C  8D 1B 54
        lda  PTR2H                      ; 570F  A5 FE
        sta  D541C                      ; 5711  8D 1C 54
        rts                             ; 5714  60

L5715:
        ldy  #$00                       ; 5715  A0 00

L5717:
        lda  (PTR1),y                   ; 5717  B1 FB
        sta  a:RESULT,y                 ; 5719  99 28 00
        iny                             ; 571C  C8
        cpy  #$01                       ; 571D  C0 01
        bne  L5717                      ; 571F  D0 F6
        ldy  #$00                       ; 5721  A0 00

L5723:
        lda  a:RESULT,y                 ; 5723  B9 28 00
        sta  (PTR2),y                   ; 5726  91 FD
        iny                             ; 5728  C8
        cpy  #$01                       ; 5729  C0 01
        bne  L5723                      ; 572B  D0 F6
        inc  PTR2                       ; 572D  E6 FD
        bne  L5733                      ; 572F  D0 02
        inc  PTR2H                      ; 5731  E6 FE

L5733:
        inc  PTR1                       ; 5733  E6 FB
        bne  L5739                      ; 5735  D0 02
        inc  PTR1H                      ; 5737  E6 FC

L5739:
        lda  RESULT                     ; 5739  A5 28
        cmp  K_LPAREN                   ; 573B  CD 9A 0F
        beq  L5744                      ; 573E  F0 04
        bcs  L56F6                      ; 5740  B0 B4
        bcc  L56F6                      ; 5742  90 B2

L5744:
        lda  PTR1                       ; 5744  A5 FB
        sta  D541D                      ; 5746  8D 1D 54
        lda  PTR1H                      ; 5749  A5 FC
        sta  D541E                      ; 574B  8D 1E 54
        lda  PTR2                       ; 574E  A5 FD
        sta  D541F                      ; 5750  8D 1F 54
        lda  PTR2H                      ; 5753  A5 FE
        sta  D5420                      ; 5755  8D 20 54
        ldy  #$00                       ; 5758  A0 00

L575A:
        lda  (PTR1),y                   ; 575A  B1 FB
        sta  a:PTR2,y                   ; 575C  99 FD 00
        iny                             ; 575F  C8
        cpy  #$02                       ; 5760  C0 02
        bne  L575A                      ; 5762  D0 F6
        lda  #<D5410                    ; 5764  A9 10
        sta  PTR1                       ; 5766  85 FB
        lda  #>D5410                    ; 5768  A9 54
        sta  PTR1H                      ; 576A  85 FC
        jsr  L5AA2                      ; 576C  20 A2 5A
        lda  D541D                      ; 576F  AD 1D 54
        sta  PTR1                       ; 5772  85 FB
        lda  D541E                      ; 5774  AD 1E 54
        sta  PTR1H                      ; 5777  85 FC
        lda  D541F                      ; 5779  AD 1F 54
        sta  PTR2                       ; 577C  85 FD
        lda  D5420                      ; 577E  AD 20 54
        sta  PTR2H                      ; 5781  85 FE
        lda  #$30                       ; 5783  A9 30
        cmp  D5411                      ; 5785  CD 11 54
        beq  L57A8                      ; 5788  F0 1E
        bcs  L578E                      ; 578A  B0 02
        bcc  L578E                      ; 578C  90 00

L578E:
        ldy  #$00                       ; 578E  A0 00

L5790:
        lda  D5411,y                    ; 5790  B9 11 54
        sta  (PTR2),y                   ; 5793  91 FD
        iny                             ; 5795  C8
        cpy  #$04                       ; 5796  C0 04
        bne  L5790                      ; 5798  D0 F6
        clc                             ; 579A  18
        lda  #$04                       ; 579B  A9 04
        adc  PTR2                       ; 579D  65 FD
        sta  PTR2                       ; 579F  85 FD
        bcc  L57A5                      ; 57A1  90 02
        inc  PTR2H                      ; 57A3  E6 FE

L57A5:
        jmp  L5804                      ; 57A5  4C 04 58

L57A8:
        lda  #$30                       ; 57A8  A9 30
        cmp  D5412                      ; 57AA  CD 12 54
        beq  L57CD                      ; 57AD  F0 1E
        bcs  L57B3                      ; 57AF  B0 02
        bcc  L57B3                      ; 57B1  90 00

L57B3:
        ldy  #$00                       ; 57B3  A0 00

L57B5:
        lda  D5412,y                    ; 57B5  B9 12 54
        sta  (PTR2),y                   ; 57B8  91 FD
        iny                             ; 57BA  C8
        cpy  #$03                       ; 57BB  C0 03
        bne  L57B5                      ; 57BD  D0 F6
        clc                             ; 57BF  18
        lda  #$03                       ; 57C0  A9 03
        adc  PTR2                       ; 57C2  65 FD
        sta  PTR2                       ; 57C4  85 FD
        bcc  L57CA                      ; 57C6  90 02
        inc  PTR2H                      ; 57C8  E6 FE

L57CA:
        jmp  L5804                      ; 57CA  4C 04 58

L57CD:
        lda  #$30                       ; 57CD  A9 30
        cmp  D5413                      ; 57CF  CD 13 54
        beq  L57F2                      ; 57D2  F0 1E
        bcs  L57D8                      ; 57D4  B0 02
        bcc  L57D8                      ; 57D6  90 00

L57D8:
        ldy  #$00                       ; 57D8  A0 00

L57DA:
        lda  D5413,y                    ; 57DA  B9 13 54
        sta  (PTR2),y                   ; 57DD  91 FD
        iny                             ; 57DF  C8
        cpy  #$02                       ; 57E0  C0 02
        bne  L57DA                      ; 57E2  D0 F6
        clc                             ; 57E4  18
        lda  #$02                       ; 57E5  A9 02
        adc  PTR2                       ; 57E7  65 FD
        sta  PTR2                       ; 57E9  85 FD
        bcc  L57EF                      ; 57EB  90 02
        inc  PTR2H                      ; 57ED  E6 FE

L57EF:
        jmp  L5804                      ; 57EF  4C 04 58

L57F2:
        ldy  #$00                       ; 57F2  A0 00

L57F4:
        lda  D5414,y                    ; 57F4  B9 14 54
        sta  (PTR2),y                   ; 57F7  91 FD
        iny                             ; 57F9  C8
        cpy  #$01                       ; 57FA  C0 01
        bne  L57F4                      ; 57FC  D0 F6
        inc  PTR2                       ; 57FE  E6 FD
        bne  L5804                      ; 5800  D0 02
        inc  PTR2H                      ; 5802  E6 FE

L5804:
        ldy  #$00                       ; 5804  A0 00

L5806:
        lda  K_RPAREN,y                 ; 5806  B9 9B 0F
        sta  (PTR2),y                   ; 5809  91 FD
        iny                             ; 580B  C8
        cpy  #$01                       ; 580C  C0 01
        bne  L5806                      ; 580E  D0 F6
        inc  PTR2                       ; 5810  E6 FD
        bne  L5816                      ; 5812  D0 02
        inc  PTR2H                      ; 5814  E6 FE

L5816:
        clc                             ; 5816  18
        lda  #$02                       ; 5817  A9 02
        adc  PTR1                       ; 5819  65 FB
        sta  PTR1                       ; 581B  85 FB
        bcc  L5821                      ; 581D  90 02
        inc  PTR1H                      ; 581F  E6 FC

L5821:
        jmp  L56F6                      ; 5821  4C F6 56

L5824:
        jsr  DT_SKIP_TOKEN              ; 5824  20 74 58

L5827:
        lda  #$08                       ; 5827  A9 08
        cmp  RESULT                     ; 5829  C5 28
        beq  L5834                      ; 582B  F0 07
        bcs  L5831                      ; 582D  B0 02
        bcc  L5834                      ; 582F  90 03

L5831:
        jmp  L5500                      ; 5831  4C 00 55

L5834:
        lda  #$0A                       ; 5834  A9 0A
        cmp  RESULT                     ; 5836  C5 28
        beq  L585C                      ; 5838  F0 22
        bcs  L583E                      ; 583A  B0 02
        bcc  L583E                      ; 583C  90 00

L583E:
        lda  #$11                       ; 583E  A9 11
        cmp  RESULT                     ; 5840  C5 28
        beq  L5862                      ; 5842  F0 1E
        bcs  L5848                      ; 5844  B0 02
        bcc  L5848                      ; 5846  90 00

L5848:
        lda  RESULT                     ; 5848  A5 28
        sta  TMP29                      ; 584A  85 29
        lda  #$F0                       ; 584C  A9 F0
        and  TMP29                      ; 584E  25 29
        sta  TMP29                      ; 5850  85 29
        lda  #$D0                       ; 5852  A9 D0
        cmp  TMP29                      ; 5854  C5 29
        beq  L5868                      ; 5856  F0 10
        bcs  L586E                      ; 5858  B0 14
        bcc  L586E                      ; 585A  90 12

L585C:
        jsr  DT_SYMREF                  ; 585C  20 85 55
        jmp  L5824                      ; 585F  4C 24 58

L5862:
        jsr  DT_PERIOD                  ; 5862  20 7B 5A
        jmp  L5824                      ; 5865  4C 24 58

L5868:
        jsr  DT_SPACES                  ; 5868  20 70 55
        jmp  L5824                      ; 586B  4C 24 58

L586E:
        jsr  DT_WORD                    ; 586E  20 30 59
        jmp  L5824                      ; 5871  4C 24 58

; DT_SKIP_TOKEN: advance past a token: $0A +3, GO +3, IF/ELSE/ERROR/END/INVALID +5, else +1
DT_SKIP_TOKEN:
        lda  D5415                      ; 5874  AD 15 54
        sta  D5418                      ; 5877  8D 18 54
        lda  D5419                      ; 587A  AD 19 54
        sta  PTR1                       ; 587D  85 FB
        lda  D541A                      ; 587F  AD 1A 54
        sta  PTR1H                      ; 5882  85 FC
        ldy  #$00                       ; 5884  A0 00

L5886:
        lda  (PTR1),y                   ; 5886  B1 FB
        sta  D5415,y                    ; 5888  99 15 54
        iny                             ; 588B  C8
        cpy  #$03                       ; 588C  C0 03
        bne  L5886                      ; 588E  D0 F6
        lda  D5415                      ; 5890  AD 15 54
        sta  RESULT                     ; 5893  85 28
        lda  #$0A                       ; 5895  A9 0A
        cmp  RESULT                     ; 5897  C5 28
        beq  L589F                      ; 5899  F0 04
        bcs  L58AD                      ; 589B  B0 10
        bcc  L58AD                      ; 589D  90 0E

L589F:
        clc                             ; 589F  18
        lda  #$03                       ; 58A0  A9 03
        adc  PTR1                       ; 58A2  65 FB
        sta  PTR1                       ; 58A4  85 FB
        bcc  L58AA                      ; 58A6  90 02
        inc  PTR1H                      ; 58A8  E6 FC

L58AA:
        jmp  L5903                      ; 58AA  4C 03 59

L58AD:
        lda  RW_GO                      ; 58AD  AD FA 1C
        cmp  RESULT                     ; 58B0  C5 28
        beq  L589F                      ; 58B2  F0 EB
        bcs  L58B8                      ; 58B4  B0 02
        bcc  L58B8                      ; 58B6  90 00

L58B8:
        lda  RW_IF                      ; 58B8  AD 4D 1D
        cmp  RESULT                     ; 58BB  C5 28
        beq  DT_SKIP_SLOT               ; 58BD  F0 30
        bcs  L58C3                      ; 58BF  B0 02
        bcc  L58C3                      ; 58C1  90 00

L58C3:
        lda  RW_ELSE                    ; 58C3  AD 92 1C
        cmp  RESULT                     ; 58C6  C5 28
        beq  DT_SKIP_SLOT               ; 58C8  F0 25
        bcs  L58CE                      ; 58CA  B0 02
        bcc  L58CE                      ; 58CC  90 00

L58CE:
        lda  RW_ERROR                   ; 58CE  AD B1 1C
        cmp  RESULT                     ; 58D1  C5 28
        beq  DT_SKIP_SLOT               ; 58D3  F0 1A
        bcs  L58D9                      ; 58D5  B0 02
        bcc  L58D9                      ; 58D7  90 00

L58D9:
        lda  RW_END                     ; 58D9  AD 98 1C
        cmp  RESULT                     ; 58DC  C5 28
        beq  DT_SKIP_SLOT               ; 58DE  F0 0F
        bcs  L58E4                      ; 58E0  B0 02
        bcc  L58E4                      ; 58E2  90 00

L58E4:
        lda  RW_INVALID                 ; 58E4  AD 8A 1D
        cmp  RESULT                     ; 58E7  C5 28
        beq  DT_SKIP_SLOT               ; 58E9  F0 04
        bcs  DT_SKIP_ONE                ; 58EB  B0 10
        bcc  DT_SKIP_ONE                ; 58ED  90 0E

DT_SKIP_SLOT:
        clc                             ; 58EF  18
        lda  #$05                       ; 58F0  A9 05
        adc  PTR1                       ; 58F2  65 FB
        sta  PTR1                       ; 58F4  85 FB
        bcc  L58FA                      ; 58F6  90 02
        inc  PTR1H                      ; 58F8  E6 FC

L58FA:
        jmp  L5903                      ; 58FA  4C 03 59

DT_SKIP_ONE:
        inc  PTR1                       ; 58FD  E6 FB
        bne  L5903                      ; 58FF  D0 02
        inc  PTR1H                      ; 5901  E6 FC

L5903:
        lda  PTR1                       ; 5903  A5 FB
        sta  D5419                      ; 5905  8D 19 54
        lda  PTR1H                      ; 5908  A5 FC
        sta  D541A                      ; 590A  8D 1A 54
        rts                             ; 590D  60

L590E:
        lda  RESULT                     ; 590E  A5 28
        sta  TMP2A                      ; 5910  85 2A
        lda  #$E0                       ; 5912  A9 E0
        and  TMP2A                      ; 5914  25 2A
        sta  TMP2A                      ; 5916  85 2A
        lda  #$E0                       ; 5918  A9 E0
        cmp  TMP2A                      ; 591A  C5 2A
        beq  L5929                      ; 591C  F0 0B
        bcs  L5922                      ; 591E  B0 02
        bcc  L5922                      ; 5920  90 00

L5922:
        jsr  L5A24                      ; 5922  20 24 5A
        jsr  DT_WORD                    ; 5925  20 30 59
        rts                             ; 5928  60

L5929:
        jsr  DT_WORD                    ; 5929  20 30 59
        jsr  L59FA                      ; 592C  20 FA 59
        rts                             ; 592F  60

DT_WORD:
        lda  #<RESERVED_WORDS           ; 5930  A9 8D
        sta  PTR1                       ; 5932  85 FB
        lda  #>RESERVED_WORDS           ; 5934  A9 1B
        sta  PTR1H                      ; 5936  85 FC

L5938:
        ldy  #$00                       ; 5938  A0 00

L593A:
        lda  RW_TABLE_END,y             ; 593A  B9 59 1F
        cmp  (PTR1),y                   ; 593D  D1 FB
        beq  L5945                      ; 593F  F0 04
        bcs  L5990                      ; 5941  B0 4D
        bcc  L5990                      ; 5943  90 4B

L5945:
        iny                             ; 5945  C8
        cpy  #$01                       ; 5946  C0 01
        bne  L593A                      ; 5948  D0 F0
        beq  L594C                      ; 594A  F0 00

L594C:
        lda  K_PLUS                     ; 594C  AD 96 0F
        cmp  RESULT                     ; 594F  C5 28
        beq  L5962                      ; 5951  F0 0F
        bcs  L5957                      ; 5953  B0 02
        bcc  L5957                      ; 5955  90 00

L5957:
        lda  K_MINUS                    ; 5957  AD 97 0F
        cmp  RESULT                     ; 595A  C5 28
        beq  L5962                      ; 595C  F0 04
        bcs  L5971                      ; 595E  B0 11
        bcc  L5971                      ; 5960  90 0F

L5962:
        lda  D5418                      ; 5962  AD 18 54
        cmp  K_LPAREN                   ; 5965  CD 9A 0F
        beq  L5971                      ; 5968  F0 07
        bcs  L596E                      ; 596A  B0 02
        bcc  L596E                      ; 596C  90 00

L596E:
        jsr  L5A4C                      ; 596E  20 4C 5A

L5971:
        lda  D541B                      ; 5971  AD 1B 54
        sta  PTR2                       ; 5974  85 FD
        lda  D541C                      ; 5976  AD 1C 54
        sta  PTR2H                      ; 5979  85 FE
        ldy  #$00                       ; 597B  A0 00

L597D:
        lda  a:RESULT,y                 ; 597D  B9 28 00
        sta  (PTR2),y                   ; 5980  91 FD
        iny                             ; 5982  C8
        cpy  #$01                       ; 5983  C0 01
        bne  L597D                      ; 5985  D0 F6
        inc  PTR2                       ; 5987  E6 FD
        bne  L598D                      ; 5989  D0 02
        inc  PTR2H                      ; 598B  E6 FE

L598D:
        jmp  L59EF                      ; 598D  4C EF 59

L5990:
        ldy  #$00                       ; 5990  A0 00

L5992:
        lda  (PTR1),y                   ; 5992  B1 FB
        sta  a:TMP29,y                  ; 5994  99 29 00
        iny                             ; 5997  C8
        cpy  #$01                       ; 5998  C0 01
        bne  L5992                      ; 599A  D0 F6
        inc  PTR1                       ; 599C  E6 FB
        bne  L59A2                      ; 599E  D0 02
        inc  PTR1H                      ; 59A0  E6 FC

L59A2:
        ldy  #$00                       ; 59A2  A0 00

L59A4:
        lda  a:RESULT,y                 ; 59A4  B9 28 00
        cmp  (PTR1),y                   ; 59A7  D1 FB
        beq  L59AF                      ; 59A9  F0 04
        bcs  L59B6                      ; 59AB  B0 09
        bcc  L59B6                      ; 59AD  90 07

L59AF:
        iny                             ; 59AF  C8
        cpy  #$01                       ; 59B0  C0 01
        bne  L59A4                      ; 59B2  D0 F0
        beq  L59C6                      ; 59B4  F0 10

L59B6:
        inc  TMP29                      ; 59B6  E6 29
        clc                             ; 59B8  18
        lda  TMP29                      ; 59B9  A5 29
        adc  PTR1                       ; 59BB  65 FB
        sta  PTR1                       ; 59BD  85 FB
        bcc  L59C3                      ; 59BF  90 02
        inc  PTR1H                      ; 59C1  E6 FC

L59C3:
        jmp  L5938                      ; 59C3  4C 38 59

L59C6:
        inc  PTR1                       ; 59C6  E6 FB
        bne  L59CC                      ; 59C8  D0 02
        inc  PTR1H                      ; 59CA  E6 FC

L59CC:
        jsr  L5A4C                      ; 59CC  20 4C 5A
        lda  D541B                      ; 59CF  AD 1B 54
        sta  PTR2                       ; 59D2  85 FD
        lda  D541C                      ; 59D4  AD 1C 54
        sta  PTR2H                      ; 59D7  85 FE
        ldy  #$00                       ; 59D9  A0 00

L59DB:
        lda  (PTR1),y                   ; 59DB  B1 FB
        sta  (PTR2),y                   ; 59DD  91 FD
        iny                             ; 59DF  C8
        cpy  TMP29                      ; 59E0  C4 29
        bne  L59DB                      ; 59E2  D0 F7
        clc                             ; 59E4  18
        lda  TMP29                      ; 59E5  A5 29
        adc  PTR2                       ; 59E7  65 FD
        sta  PTR2                       ; 59E9  85 FD
        bcc  L59EF                      ; 59EB  90 02
        inc  PTR2H                      ; 59ED  E6 FE

L59EF:
        lda  PTR2                       ; 59EF  A5 FD
        sta  D541B                      ; 59F1  8D 1B 54
        lda  PTR2H                      ; 59F4  A5 FE
        sta  D541C                      ; 59F6  8D 1C 54
        rts                             ; 59F9  60

L59FA:
        lda  D5419                      ; 59FA  AD 19 54
        sta  PTR1                       ; 59FD  85 FB
        lda  D541A                      ; 59FF  AD 1A 54
        sta  PTR1H                      ; 5A02  85 FC
        ldy  #$00                       ; 5A04  A0 00

L5A06:
        lda  (PTR1),y                   ; 5A06  B1 FB
        sta  a:RESULT,y                 ; 5A08  99 28 00
        iny                             ; 5A0B  C8
        cpy  #$01                       ; 5A0C  C0 01
        bne  L5A06                      ; 5A0E  D0 F6
        lda  RESULT                     ; 5A10  A5 28
        sta  TMP29                      ; 5A12  85 29
        lda  #$F0                       ; 5A14  A9 F0
        and  TMP29                      ; 5A16  25 29
        sta  TMP29                      ; 5A18  85 29
        lda  #$D0                       ; 5A1A  A9 D0
        cmp  TMP29                      ; 5A1C  C5 29
        beq  L5A4B                      ; 5A1E  F0 2B
        bcs  L5A24                      ; 5A20  B0 02
        bcc  L5A24                      ; 5A22  90 00

L5A24:
        lda  D5421+1                    ; 5A24  AD 22 54
        cmp  D541C                      ; 5A27  CD 1C 54
        beq  L5A30                      ; 5A2A  F0 04
        bcs  L5A3C                      ; 5A2C  B0 0E
        bcc  L5A4B                      ; 5A2E  90 1B

L5A30:
        lda  D5421                      ; 5A30  AD 21 54
        cmp  D541B                      ; 5A33  CD 1B 54
        beq  L5A48                      ; 5A36  F0 10
        bcs  L5A3C                      ; 5A38  B0 02
        bcc  L5A4B                      ; 5A3A  90 0F

L5A3C:
        lda  D5421                      ; 5A3C  AD 21 54
        sta  D541B                      ; 5A3F  8D 1B 54
        lda  D5421+1                    ; 5A42  AD 22 54
        sta  D541C                      ; 5A45  8D 1C 54

L5A48:
        jsr  L5A4C                      ; 5A48  20 4C 5A

L5A4B:
        rts                             ; 5A4B  60

L5A4C:
        lda  D541B                      ; 5A4C  AD 1B 54
        sta  PTR2                       ; 5A4F  85 FD
        lda  D541C                      ; 5A51  AD 1C 54
        sta  PTR2H                      ; 5A54  85 FE
        lda  PTR2                       ; 5A56  A5 FD
        bne  L5A5C                      ; 5A58  D0 02
        dec  PTR2H                      ; 5A5A  C6 FE

L5A5C:
        dec  PTR2                       ; 5A5C  C6 FD
        ldy  #$00                       ; 5A5E  A0 00

L5A60:
        lda  K_SPACE,y                  ; 5A60  B9 92 0F
        cmp  (PTR2),y                   ; 5A63  D1 FD
        beq  L5A6B                      ; 5A65  F0 04
        bcs  L5A72                      ; 5A67  B0 09
        bcc  L5A72                      ; 5A69  90 07

L5A6B:
        iny                             ; 5A6B  C8
        cpy  #$01                       ; 5A6C  C0 01
        bne  L5A60                      ; 5A6E  D0 F0
        beq  L5A7A                      ; 5A70  F0 08

L5A72:
        inc  D541B                      ; 5A72  EE 1B 54
        bne  L5A7A                      ; 5A75  D0 03
        inc  D541C                      ; 5A77  EE 1C 54

L5A7A:
        rts                             ; 5A7A  60

DT_PERIOD:
        lda  D541B                      ; 5A7B  AD 1B 54
        sta  PTR2                       ; 5A7E  85 FD
        lda  D541C                      ; 5A80  AD 1C 54
        sta  PTR2H                      ; 5A83  85 FE
        ldy  #$00                       ; 5A85  A0 00

L5A87:
        lda  K_PERIOD,y                 ; 5A87  B9 9C 0F
        sta  (PTR2),y                   ; 5A8A  91 FD
        iny                             ; 5A8C  C8
        cpy  #$01                       ; 5A8D  C0 01
        bne  L5A87                      ; 5A8F  D0 F6
        inc  PTR2                       ; 5A91  E6 FD
        bne  L5A97                      ; 5A93  D0 02
        inc  PTR2H                      ; 5A95  E6 FE

L5A97:
        lda  PTR2                       ; 5A97  A5 FD
        sta  D541B                      ; 5A99  8D 1B 54
        lda  PTR2H                      ; 5A9C  A5 FE
        sta  D541C                      ; 5A9E  8D 1C 54
        rts                             ; 5AA1  60

L5AA2:
        ldy  #$00                       ; 5AA2  A0 00
        lda  #$30                       ; 5AA4  A9 30

L5AA6:
        sta  (PTR1),y                   ; 5AA6  91 FB
        iny                             ; 5AA8  C8
        cpy  #$05                       ; 5AA9  C0 05
        bne  L5AA6                      ; 5AAB  D0 F9
        lda  PTR2H                      ; 5AAD  A5 FE
        beq  L5B29                      ; 5AAF  F0 78
        asl  PTR2H                      ; 5AB1  06 FE
        bcc  L5AC0                      ; 5AB3  90 0B
        lda  #<D5BBE                    ; 5AB5  A9 BE
        sta  W62                        ; 5AB7  85 62
        lda  #>D5BBE                    ; 5AB9  A9 5B
        sta  W63                        ; 5ABB  85 63
        jsr  L5BA6                      ; 5ABD  20 A6 5B

L5AC0:
        asl  PTR2H                      ; 5AC0  06 FE
        bcc  L5ACF                      ; 5AC2  90 0B
        lda  #<D5BC3                    ; 5AC4  A9 C3
        sta  W62                        ; 5AC6  85 62
        lda  #>D5BC3                    ; 5AC8  A9 5B
        sta  W63                        ; 5ACA  85 63
        jsr  L5BA6                      ; 5ACC  20 A6 5B

L5ACF:
        asl  PTR2H                      ; 5ACF  06 FE
        bcc  L5ADE                      ; 5AD1  90 0B
        lda  #<D5BC8                    ; 5AD3  A9 C8
        sta  W62                        ; 5AD5  85 62
        lda  #>D5BC8                    ; 5AD7  A9 5B
        sta  W63                        ; 5AD9  85 63
        jsr  L5BA6                      ; 5ADB  20 A6 5B

L5ADE:
        asl  PTR2H                      ; 5ADE  06 FE
        bcc  L5AED                      ; 5AE0  90 0B
        lda  #<D5BCD                    ; 5AE2  A9 CD
        sta  W62                        ; 5AE4  85 62
        lda  #>D5BCD                    ; 5AE6  A9 5B
        sta  W63                        ; 5AE8  85 63
        jsr  L5BA6                      ; 5AEA  20 A6 5B

L5AED:
        asl  PTR2H                      ; 5AED  06 FE
        bcc  L5AFC                      ; 5AEF  90 0B
        lda  #<D5BD2                    ; 5AF1  A9 D2
        sta  W62                        ; 5AF3  85 62
        lda  #>D5BD2                    ; 5AF5  A9 5B
        sta  W63                        ; 5AF7  85 63
        jsr  L5BA6                      ; 5AF9  20 A6 5B

L5AFC:
        asl  PTR2H                      ; 5AFC  06 FE
        bcc  L5B0B                      ; 5AFE  90 0B
        lda  #<D5BD7                    ; 5B00  A9 D7
        sta  W62                        ; 5B02  85 62
        lda  #>D5BD7                    ; 5B04  A9 5B
        sta  W63                        ; 5B06  85 63
        jsr  L5BA6                      ; 5B08  20 A6 5B

L5B0B:
        asl  PTR2H                      ; 5B0B  06 FE
        bcc  L5B1A                      ; 5B0D  90 0B
        lda  #<D5BDC                    ; 5B0F  A9 DC
        sta  W62                        ; 5B11  85 62
        lda  #>D5BDC                    ; 5B13  A9 5B
        sta  W63                        ; 5B15  85 63
        jsr  L5BA6                      ; 5B17  20 A6 5B

L5B1A:
        asl  PTR2H                      ; 5B1A  06 FE
        bcc  L5B29                      ; 5B1C  90 0B
        lda  #<D5BE1                    ; 5B1E  A9 E1
        sta  W62                        ; 5B20  85 62
        lda  #>D5BE1                    ; 5B22  A9 5B
        sta  W63                        ; 5B24  85 63
        jsr  L5BA6                      ; 5B26  20 A6 5B

L5B29:
        lda  PTR2                       ; 5B29  A5 FD
        beq  L5BA5                      ; 5B2B  F0 78
        asl  PTR2                       ; 5B2D  06 FD
        bcc  L5B3C                      ; 5B2F  90 0B
        lda  #<D5BE6                    ; 5B31  A9 E6
        sta  W62                        ; 5B33  85 62
        lda  #>D5BE6                    ; 5B35  A9 5B
        sta  W63                        ; 5B37  85 63
        jsr  L5BA6                      ; 5B39  20 A6 5B

L5B3C:
        asl  PTR2                       ; 5B3C  06 FD
        bcc  L5B4B                      ; 5B3E  90 0B
        lda  #<D5BEB                    ; 5B40  A9 EB
        sta  W62                        ; 5B42  85 62
        lda  #>D5BEB                    ; 5B44  A9 5B
        sta  W63                        ; 5B46  85 63
        jsr  L5BA6                      ; 5B48  20 A6 5B

L5B4B:
        asl  PTR2                       ; 5B4B  06 FD
        bcc  L5B5A                      ; 5B4D  90 0B
        lda  #<D5BF0                    ; 5B4F  A9 F0
        sta  W62                        ; 5B51  85 62
        lda  #>D5BF0                    ; 5B53  A9 5B
        sta  W63                        ; 5B55  85 63
        jsr  L5BA6                      ; 5B57  20 A6 5B

L5B5A:
        asl  PTR2                       ; 5B5A  06 FD
        bcc  L5B69                      ; 5B5C  90 0B
        lda  #<D5BF5                    ; 5B5E  A9 F5
        sta  W62                        ; 5B60  85 62
        lda  #>D5BF5                    ; 5B62  A9 5B
        sta  W63                        ; 5B64  85 63
        jsr  L5BA6                      ; 5B66  20 A6 5B

L5B69:
        asl  PTR2                       ; 5B69  06 FD
        bcc  L5B78                      ; 5B6B  90 0B
        lda  #<D5BFA                    ; 5B6D  A9 FA
        sta  W62                        ; 5B6F  85 62
        lda  #>D5BFA                    ; 5B71  A9 5B
        sta  W63                        ; 5B73  85 63
        jsr  L5BA6                      ; 5B75  20 A6 5B

L5B78:
        asl  PTR2                       ; 5B78  06 FD
        bcc  L5B87                      ; 5B7A  90 0B
        lda  #<D5BFF                    ; 5B7C  A9 FF
        sta  W62                        ; 5B7E  85 62
        lda  #>D5BFF                    ; 5B80  A9 5B
        sta  W63                        ; 5B82  85 63
        jsr  L5BA6                      ; 5B84  20 A6 5B

L5B87:
        asl  PTR2                       ; 5B87  06 FD
        bcc  L5B96                      ; 5B89  90 0B
        lda  #<D5C04                    ; 5B8B  A9 04
        sta  W62                        ; 5B8D  85 62
        lda  #>D5C04                    ; 5B8F  A9 5C
        sta  W63                        ; 5B91  85 63
        jsr  L5BA6                      ; 5B93  20 A6 5B

L5B96:
        asl  PTR2                       ; 5B96  06 FD
        bcc  L5BA5                      ; 5B98  90 0B
        lda  #<D5C09                    ; 5B9A  A9 09
        sta  W62                        ; 5B9C  85 62
        lda  #>D5C09                    ; 5B9E  A9 5C
        sta  W63                        ; 5BA0  85 63
        jsr  L5BA6                      ; 5BA2  20 A6 5B

L5BA5:
        rts                             ; 5BA5  60

L5BA6:
        ldy  #$05                       ; 5BA6  A0 05
        ldx  #$05                       ; 5BA8  A2 05
        sed                             ; 5BAA  F8
        clc                             ; 5BAB  18

L5BAC:
        dey                             ; 5BAC  88
        lda  (W62),y                    ; 5BAD  B1 62
        eor  #$50                       ; 5BAF  49 50
        adc  (PTR1),y                   ; 5BB1  71 FB
        and  #$0F                       ; 5BB3  29 0F
        ora  #$30                       ; 5BB5  09 30
        sta  (PTR1),y                   ; 5BB7  91 FB
        dex                             ; 5BB9  CA
        bne  L5BAC                      ; 5BBA  D0 F0
        cld                             ; 5BBC  D8
        rts                             ; 5BBD  60
D5BBE:
        .byte "32768"                   ; 5BBE
D5BC3:
        .byte "16384"                   ; 5BC3
D5BC8:
        .byte "08192"                   ; 5BC8
D5BCD:
        .byte "04096"                   ; 5BCD
D5BD2:
        .byte "02048"                   ; 5BD2
D5BD7:
        .byte "01024"                   ; 5BD7
D5BDC:
        .byte "00512"                   ; 5BDC
D5BE1:
        .byte "00256"                   ; 5BE1
D5BE6:
        .byte "00128"                   ; 5BE6
D5BEB:
        .byte "00064"                   ; 5BEB
D5BF0:
        .byte "00032"                   ; 5BF0
D5BF5:
        .byte "00016"                   ; 5BF5
D5BFA:
        .byte "00008"                   ; 5BFA
D5BFF:
        .byte "00004"                   ; 5BFF
D5C04:
        .byte "00002"                   ; 5C04
D5C09:
        .byte $30,$30,$30,$30,$31,$20,$0E; 5C09

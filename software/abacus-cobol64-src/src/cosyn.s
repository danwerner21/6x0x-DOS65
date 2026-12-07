; ----------------------------------------------------------------------
; COSYN.prg
; load address $20D8, length $3EBA
; ----------------------------------------------------------------------

        .setcpu "6502"

RESULT              = $28
TMP29               = $29
TMP2A               = $2A
W62                 = $62
W63                 = $63
IP                  = $65
IPH                 = $66
VERB                = $67
OPND                = $68
OPNDH               = $69
PTR1                = $FB
PTR1H               = $FC
PTR2                = $FD
PTR2H               = $FE
BCD_TO_BIN          = $080A
LINE_HIST           = $0E9D
LINE_HIST_IDX       = $0EAD
LINE_HIST_CNT       = $0EAE
CUR_OVERLAY         = $0EAF
CMP_FLAG1           = $0EB1
CMP_FLAG2           = $0EB2
CMP_ABORT           = $0EB3
CMP_FLAG4           = $0EB4
OUTBUF              = $0F2A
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
K_CR                = $0FA5
K_FF                = $0FA6
K_COMMA             = $0FA7
K_Z                 = $0FA9
K_SEVEN             = $0FAA
K_ZERO2             = $0FAC
K_01                = $0FAE
MSG_INVALID         = $1069
MSG_MEM_EXCEEDED    = $10D4
ERR_COUNT           = $11DD
WORK_1698           = $1698
LINE_HDR            = $169D
LINE_NUM            = $169E
LINE_LINK           = $16A1
LINE_BODY           = $16A3
K_WORD_0            = $170F
K_WORD_1            = $1711
LIB_FLAG_171A       = $171A
COMPILE_NEXT        = $18DF
SEQ_FCB             = $19E3
SEQ_FCB_MODE        = $19E7
SEQ_FCB_TYPE        = $19ED
SEQ_FCB_NAMEBUF     = $19FB
RJUST_DIGITS        = $1A14
PACK_BCD            = $1A61
UNPACK_BCD3         = $1AAC
PRINT_LINE          = $1B0B
PRINT_OUTBUF        = $1B17
RESERVED_WORDS      = $1B8D
RW_ACCESS           = $1BA4
RW_ARE              = $1BCF
RW_ASSIGN           = $1BD4
RW_AUTHOR           = $1BE0
RW_BY               = $1BF0
RW_COMMA            = $1BFB
RW_CONFIGURATION    = $1C02
RW_CURRENCY         = $1C11
RW_DATA             = $1C1B
RW_DATE_WRITTEN     = $1C21
RW_DECIMAL_POINT    = $1C5D
RW_DIVISION         = $1C88
RW_ELSE             = $1C92
RW_END              = $1C98
RW_ENVIRONMENT      = $1C9D
RW_ERROR            = $1CB1
RW_FD               = $1CBE
RW_FILE_70          = $1CC2
RW_FILE_FD          = $1CC8
RW_FILE_CONTROL     = $1CCE
RW_FILLER           = $1CDC
RW_GO               = $1CFA
RW_IDENTIFICATION   = $1D3D
RW_IF               = $1D4D
RW_INDEX            = $1D51
RW_INDEXED          = $1D58
RW_INPUT_OUTPUT     = $1D68
RW_INSTALLATION     = $1D76
RW_INVALID          = $1D8A
RW_IS               = $1D93
RW_KEY              = $1D9C
RW_LABEL            = $1DA1
RW_MODE             = $1DBB
RW_OBJECT_COMPUTER  = $1DE5
RW_OCCURS           = $1DF6
RW_OF               = $1DFE
RW_OMITTED          = $1E02
RW_ORGANIZATION     = $1E15
RW_PIC              = $1E34
RW_PROGRAM_ID       = $1E4D
RW_RANDOM           = $1E59
RW_RECORD           = $1E67
RW_RECORDS          = $1E6F
RW_RELATIVE         = $1E78
RW_SECTION          = $1E90
RW_SECURITY         = $1E99
RW_SELECT           = $1EA3
RW_SEQUENTIAL       = $1EB5
RW_SIGN             = $1EC6
RW_SOURCE_COMPUTER  = $1ED2
RW_SPECIAL_NAMES    = $1EE3
RW_STANDARD         = $1EF2
RW_STATUS           = $1EFC
RW_TIMES            = $1F29
RW_TO               = $1F30
RW_USAGE            = $1F34
RW_VALUE            = $1F3B
RW_WORKING_STORAGE  = $1F42
RW_TABLE_END        = $1F59
END_REC_TYPE        = $1F5A
TK_ENTRY            = $1F5D
TK_LIT_FLAG         = $203D
PH                  = $6500
PH_STATUS           = $6503
PH_CODE_END         = $6504
PH_TAB_START        = $6506
PH_TAB_PTR          = $6508
PH_SRC_END          = $650C
PH_ERRORS           = $650F
PH_ALLOC            = $6510
PH_DATA_DIV         = $6512
PH_FIRST_REC        = $6514

; build setting: the including file may define COMPUTER_NAME first
.ifndef COMPUTER_NAME
COMPUTER_NAME       = K_COMPUTER_NAME
.endif

; build setting: the including file may define COMPUTER_NAME_SIZE first
.ifndef COMPUTER_NAME_SIZE
COMPUTER_NAME_SIZE  = 4
.endif

        .segment "LOADADDR"
        .word $20D8
        .segment "CODE"
        .org $20D8


; ======================================================================
;  COSYN - compiler pass 1 (overlay, loaded at $20D8)
;  Checks the IDENTIFICATION, ENVIRONMENT and DATA DIVISIONs of the
;  tokenised program and completes their symbol-table entries:
;    - SELECT: a 49-byte FCB per file, allocated after the source
;      (PH_CODE_END follows it); the file name becomes a $65 entry.
;    - FD: record entries ($75) share the FCB's record buffer; the FCB's
;      record length is the longest record.
;    - WORKING-STORAGE: storage allocated in source order from PH_ALLOC.
;    - Data entries get address + PIC pointer or group length; OCCURS
;      descriptors and INDEXED BY cells are allocated below the table
;      (PH_TAB_PTR).
;  Also sets PH+0..2 (SPECIAL-NAMES) and PH_DATA_DIV.  Sets PH_STATUS
;  and continues with COMPILE_NEXT (COSYNP).
;  See docs/PROGRAM_FORMAT.md section 6.
; ======================================================================
L20D8:
        jmp  COSYN_MAIN                 ; 20D8  4C 25 21
NEXT_DISK_LFN:
        .byte $49                       ; 20DB
K_DISK_1541:
        .byte $09,$44,$49,$53,$4B,$2D,$31,$35,$34,$31; 20DC
K_PRINTER_1525:
        .byte $0C,$50,$52,$49,$4E,$54,$45,$52,$2D,$31,$35,$32,$35; 20E6
K_DRIVE_8:
        .byte $07,$44,$52,$49,$56,$45,$2D,$38; 20F3
K_DRIVE_9:
        .byte $07,$44,$52,$49,$56,$45,$2D,$39; 20FB
K_DRIVE_10:
        .byte $08,$44,$52,$49,$56,$45,$2D,$31,$30; 2103
K_DRIVE_11:
        .byte $08,$44,$52,$49,$56,$45,$2D,$31,$31; 210C
FD_SEEN_VALUE:
        .byte $A9                       ; 2115
FD_SEEN_LABEL:
        .byte $39                       ; 2116
D2117:
        .byte $85                       ; 2117
K_FILE_ID:
        .byte $07,$46,$49,$4C,$45,$2D,$49,$44; 2118
SEL_SEEN_ASSIGN:
        .byte $20                       ; 2120
SEL_SEEN_ORG:
        .byte $BB                       ; 2121
SEL_SEEN_ACCESS:
        .byte $0B                       ; 2122
SEL_SEEN_STATUS:
        .byte $B0                       ; 2123
SEL_RANDOM:
        .byte $21                       ; 2124

; ----------------------------------------------------------------------
;  COSYN_MAIN: run the phases in order; after each, CMP_ABORT = 1 ends
;  the pass.  IDENTIFICATION, PROGRAM-ID, AUTHOR, INSTALLATION,
;  DATE-WRITTEN, SECURITY, ENVIRONMENT, CONFIGURATION, SOURCE-COMPUTER,
;  OBJECT-COMPUTER, SPECIAL-NAMES, INPUT-OUTPUT/FILE-CONTROL, DATA,
;  FILE SECTION, WORKING-STORAGE.  The procedure division is not looked
;  at (COSYNP).
; ----------------------------------------------------------------------
COSYN_MAIN:
        jsr  SYN_INIT                   ; 2125  20 03 22
        lda  #$01                       ; 2128  A9 01
        cmp  PH_ERRORS                  ; 212A  CD 0F 65
        beq  L2133                      ; 212D  F0 04
        bcs  L2136                      ; 212F  B0 05
        bcc  L2136                      ; 2131  90 03

L2133:
        jmp  COSYN_DONE                 ; 2133  4C 9D 43

L2136:
        jsr  SYN_IDENTIFICATION         ; 2136  20 5B 43
        lda  #$01                       ; 2139  A9 01
        cmp  CMP_ABORT                  ; 213B  CD B3 0E
        beq  L2198                      ; 213E  F0 58
        bcs  L2144                      ; 2140  B0 02
        bcc  L2144                      ; 2142  90 00

L2144:
        jsr  SYN_PROGRAM_ID             ; 2144  20 54 23
        lda  #$01                       ; 2147  A9 01
        cmp  CMP_ABORT                  ; 2149  CD B3 0E
        beq  L2198                      ; 214C  F0 4A
        bcs  L2152                      ; 214E  B0 02
        bcc  L2152                      ; 2150  90 00

L2152:
        jsr  SYN_AUTHOR                 ; 2152  20 9A 23
        lda  #$01                       ; 2155  A9 01
        cmp  CMP_ABORT                  ; 2157  CD B3 0E
        beq  L2198                      ; 215A  F0 3C
        bcs  L2160                      ; 215C  B0 02
        bcc  L2160                      ; 215E  90 00

L2160:
        jsr  SYN_INSTALLATION           ; 2160  20 B3 23
        lda  #$01                       ; 2163  A9 01
        cmp  CMP_ABORT                  ; 2165  CD B3 0E
        beq  L2198                      ; 2168  F0 2E
        bcs  L216E                      ; 216A  B0 02
        bcc  L216E                      ; 216C  90 00

L216E:
        jsr  SYN_DATE_WRITTEN           ; 216E  20 BE 23
        lda  #$01                       ; 2171  A9 01
        cmp  CMP_ABORT                  ; 2173  CD B3 0E
        beq  L2198                      ; 2176  F0 20
        bcs  L217C                      ; 2178  B0 02
        bcc  L217C                      ; 217A  90 00

L217C:
        jsr  SYN_SECURITY               ; 217C  20 C9 23
        lda  #$01                       ; 217F  A9 01
        cmp  CMP_ABORT                  ; 2181  CD B3 0E
        beq  L2198                      ; 2184  F0 12
        bcs  L218A                      ; 2186  B0 02
        bcc  L218A                      ; 2188  90 00

L218A:
        jsr  SYN_ENVIRONMENT            ; 218A  20 D4 23
        lda  #$01                       ; 218D  A9 01
        cmp  CMP_ABORT                  ; 218F  CD B3 0E
        beq  L2198                      ; 2192  F0 04
        bcs  L219B                      ; 2194  B0 05
        bcc  L219B                      ; 2196  90 03

L2198:
        jmp  COSYN_DONE                 ; 2198  4C 9D 43

L219B:
        jsr  SYN_CONFIGURATION          ; 219B  20 E7 23
        lda  #$01                       ; 219E  A9 01
        cmp  CMP_ABORT                  ; 21A0  CD B3 0E
        beq  L2198                      ; 21A3  F0 F3
        bcs  L21A9                      ; 21A5  B0 02
        bcc  L21A9                      ; 21A7  90 00

L21A9:
        jsr  SYN_SOURCE_COMPUTER        ; 21A9  20 04 24
        lda  #$01                       ; 21AC  A9 01
        cmp  CMP_ABORT                  ; 21AE  CD B3 0E
        beq  L2198                      ; 21B1  F0 E5
        bcs  L21B7                      ; 21B3  B0 02
        bcc  L21B7                      ; 21B5  90 00

L21B7:
        jsr  SYN_OBJECT_COMPUTER        ; 21B7  20 4F 24
        lda  #$01                       ; 21BA  A9 01
        cmp  CMP_ABORT                  ; 21BC  CD B3 0E
        beq  L2198                      ; 21BF  F0 D7
        bcs  L21C5                      ; 21C1  B0 02
        bcc  L21C5                      ; 21C3  90 00

L21C5:
        jsr  SYN_SPECIAL_NAMES          ; 21C5  20 5E 24
        lda  #$01                       ; 21C8  A9 01
        cmp  CMP_ABORT                  ; 21CA  CD B3 0E
        beq  L2198                      ; 21CD  F0 C9
        bcs  L21D3                      ; 21CF  B0 02
        bcc  L21D3                      ; 21D1  90 00

L21D3:
        jsr  SYN_FILE_CONTROL           ; 21D3  20 8C 25
        lda  #$01                       ; 21D6  A9 01
        cmp  CMP_ABORT                  ; 21D8  CD B3 0E
        beq  L2198                      ; 21DB  F0 BB
        bcs  L21E1                      ; 21DD  B0 02
        bcc  L21E1                      ; 21DF  90 00

L21E1:
        jsr  SYN_DATA_DIVISION          ; 21E1  20 93 2C
        lda  #$01                       ; 21E4  A9 01
        cmp  CMP_ABORT                  ; 21E6  CD B3 0E
        beq  L2198                      ; 21E9  F0 AD
        bcs  L21EF                      ; 21EB  B0 02
        bcc  L21EF                      ; 21ED  90 00

L21EF:
        jsr  SYN_FILE_SECTION           ; 21EF  20 B2 2C
        lda  #$01                       ; 21F2  A9 01
        cmp  CMP_ABORT                  ; 21F4  CD B3 0E
        beq  L2198                      ; 21F7  F0 9F
        bcs  L21FD                      ; 21F9  B0 02
        bcc  L21FD                      ; 21FB  90 00

L21FD:
        jsr  SYN_WORKING_STORAGE        ; 21FD  20 48 3E
        jmp  L2198                      ; 2200  4C 98 21

; SYN_INIT: print **START SYNTAX, PH_ALLOC = PH_SRC_END+1, start at the
; first line, SYM_RESET, PH_TAB_PTR = PH_TAB_START, defaults
; PH = '.' '$' ',', NEXT_DISK_LFN = 8, clear error state.
SYN_INIT:
        lda  #<M41FE                    ; 2203  A9 FE
        sta  PTR1                       ; 2205  85 FB
        lda  #>M41FE                    ; 2207  A9 41
        sta  PTR1H                      ; 2209  85 FC
        jsr  PRINT_LINE                 ; 220B  20 0B 1B
        lda  PH_SRC_END                 ; 220E  AD 0C 65
        sta  PH_ALLOC                   ; 2211  8D 10 65
        lda  PH_SRC_END+1               ; 2214  AD 0D 65
        sta  PH_ALLOC+1                 ; 2217  8D 11 65
        inc  PH_ALLOC                   ; 221A  EE 10 65
        bne  L2222                      ; 221D  D0 03
        inc  PH_ALLOC+1                 ; 221F  EE 11 65

L2222:
        lda  PH_FIRST_REC+4             ; 2222  AD 18 65
        sta  LINE_LINK                  ; 2225  8D A1 16
        lda  PH_FIRST_REC+5             ; 2228  AD 19 65
        sta  LINE_LINK+1                ; 222B  8D A2 16
        jsr  HIST_CLEAR                 ; 222E  20 C6 43
        jsr  NEXT_LINE                  ; 2231  20 50 3F
        lda  PH_TAB_START               ; 2234  AD 06 65
        sta  PH_TAB_PTR                 ; 2237  8D 08 65
        lda  PH_TAB_START+1             ; 223A  AD 07 65
        sta  PH_TAB_PTR+1               ; 223D  8D 09 65
        jsr  SYM_RESET                  ; 2240  20 A0 22
        lda  K_COMMA                    ; 2243  AD A7 0F
        sta  D4503                      ; 2246  8D 03 45
        lda  K_COMMA                    ; 2249  AD A7 0F
        sta  PH+2                       ; 224C  8D 02 65
        lda  K_PERIOD                   ; 224F  AD 9C 0F
        sta  D4506                      ; 2252  8D 06 45
        lda  K_PERIOD                   ; 2255  AD 9C 0F
        sta  PH                         ; 2258  8D 00 65
        lda  #$24                       ; 225B  A9 24
        sta  D4509                      ; 225D  8D 09 45
        lda  #$24                       ; 2260  A9 24
        sta  PH+1                       ; 2262  8D 01 65
        lda  #$08                       ; 2265  A9 08
        sta  NEXT_DISK_LFN              ; 2267  8D DB 20
        lda  #$00                       ; 226A  A9 00
        sta  ERR_COUNT                  ; 226C  8D DD 11
        lda  #$00                       ; 226F  A9 00
        sta  CMP_ABORT                  ; 2271  8D B3 0E
        lda  #$00                       ; 2274  A9 00
        sta  CMP_FLAG4                  ; 2276  8D B4 0E
        lda  #$00                       ; 2279  A9 00
        sta  CMP_FLAG1                  ; 227B  8D B1 0E
        lda  #$00                       ; 227E  A9 00
        sta  CMP_FLAG2                  ; 2280  8D B2 0E
        jmp  L229F                      ; 2283  4C 9F 22
        .byte $20,$49,$1B,$A0,$00,$B9,$0C,$12,$D9,$D9,$0E,$F0,$04,$B0,$09,$90; 2286
        .byte $07,$C8,$C0,$02,$D0,$EF,$F0,$01,$00; 2296

L229F:
        rts                             ; 229F  60

; SYM_RESET: walk the symbol table and clear the results of an earlier
; compile: paragraph entries ($25) keep their type, every other name
; ($35..$95) becomes $35; address and info fields are set to 0.
; Literal and PIC entries are left alone.
SYM_RESET:
        lda  PH_TAB_START               ; 22A0  AD 06 65
        sta  PTR1                       ; 22A3  85 FB
        lda  PH_TAB_START+1             ; 22A5  AD 07 65
        sta  PTR1H                      ; 22A8  85 FC

L22AA:
        ldy  #$00                       ; 22AA  A0 00

L22AC:
        lda  K_FF,y                     ; 22AC  B9 A6 0F
        cmp  (PTR1),y                   ; 22AF  D1 FB
        beq  L22B7                      ; 22B1  F0 04
        bcs  L22BF                      ; 22B3  B0 0A
        bcc  L22BF                      ; 22B5  90 08

L22B7:
        iny                             ; 22B7  C8
        cpy  #$01                       ; 22B8  C0 01
        bne  L22AC                      ; 22BA  D0 F0
        beq  L22BE                      ; 22BC  F0 00

L22BE:
        rts                             ; 22BE  60

L22BF:
        ldy  #$00                       ; 22BF  A0 00

L22C1:
        lda  (PTR1),y                   ; 22C1  B1 FB
        sta  ENT,y                      ; 22C3  99 8B 40
        iny                             ; 22C6  C8
        cpy  #$06                       ; 22C7  C0 06
        bne  L22C1                      ; 22C9  D0 F6
        lda  #$25                       ; 22CB  A9 25
        cmp  ENT                        ; 22CD  CD 8B 40
        beq  L2316                      ; 22D0  F0 44
        bcs  L22E1                      ; 22D2  B0 0D
        bcc  L22D6                      ; 22D4  90 00

L22D6:
        lda  #$95                       ; 22D6  A9 95
        cmp  ENT                        ; 22D8  CD 8B 40
        beq  L2311                      ; 22DB  F0 34
        bcs  L2311                      ; 22DD  B0 32
        bcc  L22E1                      ; 22DF  90 00

L22E1:
        lda  #$0F                       ; 22E1  A9 0F
        and  ENT                        ; 22E3  2D 8B 40
        sta  ENT                        ; 22E6  8D 8B 40
        clc                             ; 22E9  18
        lda  ENT                        ; 22EA  AD 8B 40
        adc  PTR1                       ; 22ED  65 FB
        sta  PTR1                       ; 22EF  85 FB
        bcc  L22F5                      ; 22F1  90 02
        inc  PTR1H                      ; 22F3  E6 FC

L22F5:
        ldy  #$00                       ; 22F5  A0 00

L22F7:
        lda  (PTR1),y                   ; 22F7  B1 FB
        sta  a:RESULT,y                 ; 22F9  99 28 00
        iny                             ; 22FC  C8
        cpy  #$01                       ; 22FD  C0 01
        bne  L22F7                      ; 22FF  D0 F6
        inc  RESULT                     ; 2301  E6 28
        clc                             ; 2303  18
        lda  RESULT                     ; 2304  A5 28
        adc  PTR1                       ; 2306  65 FB
        sta  PTR1                       ; 2308  85 FB
        bcc  L230E                      ; 230A  90 02
        inc  PTR1H                      ; 230C  E6 FC

L230E:
        jmp  L22AA                      ; 230E  4C AA 22

L2311:
        lda  #$35                       ; 2311  A9 35
        sta  ENT                        ; 2313  8D 8B 40

L2316:
        lda  K_WORD_0                   ; 2316  AD 0F 17
        sta  ENT_ADDR                   ; 2319  8D 8C 40
        lda  K_WORD_0+1                 ; 231C  AD 10 17
        sta  D408D                      ; 231F  8D 8D 40
        lda  K_WORD_0                   ; 2322  AD 0F 17
        sta  ENT_INFO                   ; 2325  8D 8E 40
        lda  K_WORD_0+1                 ; 2328  AD 10 17
        sta  D408F                      ; 232B  8D 8F 40
        ldy  #$00                       ; 232E  A0 00

L2330:
        lda  ENT,y                      ; 2330  B9 8B 40
        sta  (PTR1),y                   ; 2333  91 FB
        iny                             ; 2335  C8
        cpy  #$06                       ; 2336  C0 06
        bne  L2330                      ; 2338  D0 F6
        jmp  L22E1                      ; 233A  4C E1 22

; FCB_STORE: copy SEQ_FCB (49 bytes) to the file's FCB at FCB_ADDR
FCB_STORE:
        lda  FCB_ADDR                   ; 233D  AD 7A 42
        sta  PTR2                       ; 2340  85 FD
        lda  D427B                      ; 2342  AD 7B 42
        sta  PTR2H                      ; 2345  85 FE
        ldy  #$00                       ; 2347  A0 00

L2349:
        lda  SEQ_FCB,y                  ; 2349  B9 E3 19
        sta  (PTR2),y                   ; 234C  91 FD
        iny                             ; 234E  C8
        cpy  #$31                       ; 234F  C0 31
        bne  L2349                      ; 2351  D0 F6
        rts                             ; 2353  60

SYN_PROGRAM_ID:
        lda  RW_PROGRAM_ID              ; 2354  AD 4D 1E
        cmp  VERB                       ; 2357  C5 67
        beq  L2363                      ; 2359  F0 08
        bcs  L235F                      ; 235B  B0 02
        bcc  L235F                      ; 235D  90 00

L235F:
        jsr  ERR_MISSING_WORD           ; 235F  20 85 43
        rts                             ; 2362  60

L2363:
        jsr  SKIP_EXPECT_PERIOD         ; 2363  20 74 43
        lda  #$0A                       ; 2366  A9 0A
        cmp  VERB                       ; 2368  C5 67
        beq  L2370                      ; 236A  F0 04
        bcs  L2382                      ; 236C  B0 14
        bcc  L2382                      ; 236E  90 12

L2370:
        jsr  GET_ENTRY                  ; 2370  20 DA 42
        lda  #$35                       ; 2373  A9 35
        cmp  ENT                        ; 2375  CD 8B 40
        beq  L237E                      ; 2378  F0 04
        bcs  L2382                      ; 237A  B0 06
        bcc  L2382                      ; 237C  90 04

L237E:
        jsr  SKIP_EXPECT_PERIOD         ; 237E  20 74 43
        rts                             ; 2381  60

L2382:
        lda  #<D4243                    ; 2382  A9 43
        sta  PTR1                       ; 2384  85 FB
        lda  #>D4243                    ; 2386  A9 42
        sta  PTR1H                      ; 2388  85 FC

L238A:
        jsr  SYN_ERROR                  ; 238A  20 06 43
        rts                             ; 238D  60

ERR_INVALID:
        lda  #<MSG_INVALID              ; 238E  A9 69
        sta  PTR1                       ; 2390  85 FB
        lda  #>MSG_INVALID              ; 2392  A9 10
        sta  PTR1H                      ; 2394  85 FC
        jsr  L238A                      ; 2396  20 8A 23
        rts                             ; 2399  60

SYN_AUTHOR:
        lda  RW_AUTHOR                  ; 239A  AD E0 1B
        cmp  VERB                       ; 239D  C5 67
        beq  L23A5                      ; 239F  F0 04
        bcs  L23AB                      ; 23A1  B0 08
        bcc  L23AB                      ; 23A3  90 06

L23A5:
        jsr  SKIP_EXPECT_PERIOD         ; 23A5  20 74 43
        jsr  SKIP_LINE                  ; 23A8  20 AF 23

L23AB:
        rts                             ; 23AB  60
        .byte $20,$ED,$3E               ; 23AC

; SKIP_LINE: ignore the rest of the line (AUTHOR etc. paragraphs)
SKIP_LINE:
        jsr  NEXT_LINE                  ; 23AF  20 50 3F
        rts                             ; 23B2  60

SYN_INSTALLATION:
        lda  RW_INSTALLATION            ; 23B3  AD 76 1D
        cmp  VERB                       ; 23B6  C5 67
        beq  L23A5                      ; 23B8  F0 EB
        bcs  L23AB                      ; 23BA  B0 EF
        bcc  L23AB                      ; 23BC  90 ED

SYN_DATE_WRITTEN:
        lda  RW_DATE_WRITTEN            ; 23BE  AD 21 1C
        cmp  VERB                       ; 23C1  C5 67
        beq  L23A5                      ; 23C3  F0 E0
        bcs  L23AB                      ; 23C5  B0 E4
        bcc  L23AB                      ; 23C7  90 E2

SYN_SECURITY:
        lda  RW_SECURITY                ; 23C9  AD 99 1E
        cmp  VERB                       ; 23CC  C5 67
        beq  L23A5                      ; 23CE  F0 D5
        bcs  L23AB                      ; 23D0  B0 D9
        bcc  L23AB                      ; 23D2  90 D7

SYN_ENVIRONMENT:
        lda  RW_ENVIRONMENT             ; 23D4  AD 9D 1C
        cmp  VERB                       ; 23D7  C5 67
        beq  L23DF                      ; 23D9  F0 04
        bcs  L23E3                      ; 23DB  B0 06
        bcc  L23E3                      ; 23DD  90 04

L23DF:
        jsr  EXPECT_DIVISION            ; 23DF  20 66 43
        rts                             ; 23E2  60

L23E3:
        jsr  ERR_MISSING_WORD           ; 23E3  20 85 43
        rts                             ; 23E6  60

SYN_CONFIGURATION:
        lda  RW_CONFIGURATION           ; 23E7  AD 02 1C
        cmp  VERB                       ; 23EA  C5 67
        beq  EXPECT_SECTION             ; 23EC  F0 04
        bcs  L23E3                      ; 23EE  B0 F3
        bcc  L23E3                      ; 23F0  90 F1

EXPECT_SECTION:
        jsr  NEXT_TOKEN                 ; 23F2  20 ED 3E
        lda  RW_SECTION                 ; 23F5  AD 90 1E
        cmp  VERB                       ; 23F8  C5 67
        beq  L2400                      ; 23FA  F0 04
        bcs  L23E3                      ; 23FC  B0 E5
        bcc  L23E3                      ; 23FE  90 E3

L2400:
        jsr  SKIP_EXPECT_PERIOD         ; 2400  20 74 43
        rts                             ; 2403  60

SYN_SOURCE_COMPUTER:
        lda  RW_SOURCE_COMPUTER         ; 2404  AD D2 1E
        cmp  VERB                       ; 2407  C5 67
        beq  L240F                      ; 2409  F0 04
        bcs  L23E3                      ; 240B  B0 D6
        bcc  L23E3                      ; 240D  90 D4

L240F:
        jsr  SKIP_EXPECT_PERIOD         ; 240F  20 74 43
        lda  #$0A                       ; 2412  A9 0A
        cmp  VERB                       ; 2414  C5 67
        beq  L241C                      ; 2416  F0 04
        bcs  L244B                      ; 2418  B0 31
        bcc  L244B                      ; 241A  90 2F

L241C:
        jsr  GET_ENTRY                  ; 241C  20 DA 42
        lda  #$0F                       ; 241F  A9 0F
        and  ENT                        ; 2421  2D 8B 40
        sta  ENT                        ; 2424  8D 8B 40
        clc                             ; 2427  18
        lda  ENT                        ; 2428  AD 8B 40
        adc  PTR1                       ; 242B  65 FB
        sta  PTR1                       ; 242D  85 FB
        bcc  L2433                      ; 242F  90 02
        inc  PTR1H                      ; 2431  E6 FC

L2433:
        ldy  #$00                       ; 2433  A0 00

L2435:
        lda  COMPUTER_NAME,y            ; 2435  B9 76 42  name must be COMPUTER_NAME (C64: 3,"C64")
        cmp  (PTR1),y                   ; 2438  D1 FB
        beq  L2440                      ; 243A  F0 04
        bcs  L244B                      ; 243C  B0 0D
        bcc  L244B                      ; 243E  90 0B

L2440:
        iny                             ; 2440  C8
        cpy  #COMPUTER_NAME_SIZE        ; 2441  C0 04
        bne  L2435                      ; 2443  D0 F0
        beq  L2447                      ; 2445  F0 00

L2447:
        jsr  SKIP_EXPECT_PERIOD         ; 2447  20 74 43
        rts                             ; 244A  60

L244B:
        jsr  ERR_INVALID                ; 244B  20 8E 23
        rts                             ; 244E  60

SYN_OBJECT_COMPUTER:
        lda  RW_OBJECT_COMPUTER         ; 244F  AD E5 1D
        cmp  VERB                       ; 2452  C5 67
        beq  L240F                      ; 2454  F0 B9
        bcs  L245A                      ; 2456  B0 02
        bcc  L245A                      ; 2458  90 00

L245A:
        jsr  ERR_MISSING_WORD           ; 245A  20 85 43
        rts                             ; 245D  60

SYN_SPECIAL_NAMES:
        lda  RW_SPECIAL_NAMES           ; 245E  AD E3 1E
        cmp  VERB                       ; 2461  C5 67
        beq  L246A                      ; 2463  F0 05
        bcs  L2469                      ; 2465  B0 02
        bcc  L2469                      ; 2467  90 00

L2469:
        rts                             ; 2469  60

L246A:
        jsr  SKIP_EXPECT_PERIOD         ; 246A  20 74 43
        lda  RW_CURRENCY                ; 246D  AD 11 1C
        cmp  VERB                       ; 2470  C5 67
        beq  L2478                      ; 2472  F0 04
        bcs  L2489                      ; 2474  B0 13
        bcc  L2489                      ; 2476  90 11

L2478:
        jsr  NEXT_TOKEN                 ; 2478  20 ED 3E
        lda  RW_SIGN                    ; 247B  AD C6 1E
        cmp  VERB                       ; 247E  C5 67
        beq  L248C                      ; 2480  F0 0A
        bcs  L248F                      ; 2482  B0 0B
        bcc  L248F                      ; 2484  90 09

L2486:
        jsr  ERR_MISSING_WORD           ; 2486  20 85 43

L2489:
        jmp  L2542                      ; 2489  4C 42 25

L248C:
        jsr  NEXT_TOKEN                 ; 248C  20 ED 3E

L248F:
        lda  RW_IS                      ; 248F  AD 93 1D
        cmp  VERB                       ; 2492  C5 67
        beq  L249A                      ; 2494  F0 04
        bcs  L2486                      ; 2496  B0 EE
        bcc  L2486                      ; 2498  90 EC

L249A:
        jsr  NEXT_TOKEN                 ; 249A  20 ED 3E
        lda  #$0A                       ; 249D  A9 0A
        cmp  VERB                       ; 249F  C5 67
        beq  L24A7                      ; 24A1  F0 04
        bcs  L24E1                      ; 24A3  B0 3C
        bcc  L24E1                      ; 24A5  90 3A

L24A7:
        jsr  GET_ENTRY                  ; 24A7  20 DA 42
        lda  #$03                       ; 24AA  A9 03
        cmp  ENT                        ; 24AC  CD 8B 40
        beq  L24B5                      ; 24AF  F0 04
        bcs  L24E1                      ; 24B1  B0 2E
        bcc  L24E1                      ; 24B3  90 2C

L24B5:
        lda  #$0F                       ; 24B5  A9 0F
        and  ENT                        ; 24B7  2D 8B 40
        sta  ENT                        ; 24BA  8D 8B 40
        clc                             ; 24BD  18
        lda  ENT                        ; 24BE  AD 8B 40
        adc  PTR1                       ; 24C1  65 FB
        sta  PTR1                       ; 24C3  85 FB
        bcc  L24C9                      ; 24C5  90 02
        inc  PTR1H                      ; 24C7  E6 FC

L24C9:
        lda  #$03                       ; 24C9  A9 03
        sta  RESULT                     ; 24CB  85 28
        ldy  #$00                       ; 24CD  A0 00

L24CF:
        lda  a:RESULT,y                 ; 24CF  B9 28 00
        cmp  (PTR1),y                   ; 24D2  D1 FB
        beq  L24DA                      ; 24D4  F0 04
        bcs  L24E1                      ; 24D6  B0 09
        bcc  L24E1                      ; 24D8  90 07

L24DA:
        iny                             ; 24DA  C8
        cpy  #$01                       ; 24DB  C0 01
        bne  L24CF                      ; 24DD  D0 F0
        beq  L24E5                      ; 24DF  F0 04

L24E1:
        jsr  ERR_INVALID                ; 24E1  20 8E 23
        rts                             ; 24E4  60

L24E5:
        clc                             ; 24E5  18
        lda  #$02                       ; 24E6  A9 02
        adc  PTR1                       ; 24E8  65 FB
        sta  PTR1                       ; 24EA  85 FB
        bcc  L24F0                      ; 24EC  90 02
        inc  PTR1H                      ; 24EE  E6 FC

L24F0:
        ldy  #$00                       ; 24F0  A0 00

L24F2:
        lda  (PTR1),y                   ; 24F2  B1 FB
        sta  a:RESULT,y                 ; 24F4  99 28 00
        iny                             ; 24F7  C8
        cpy  #$01                       ; 24F8  C0 01
        bne  L24F2                      ; 24FA  D0 F6
        lda  #<D427C                    ; 24FC  A9 7C
        sta  PTR1                       ; 24FE  85 FB
        lda  #>D427C                    ; 2500  A9 42
        sta  PTR1H                      ; 2502  85 FC

L2504:
        ldy  #$00                       ; 2504  A0 00

L2506:
        lda  K_FF,y                     ; 2506  B9 A6 0F
        cmp  (PTR1),y                   ; 2509  D1 FB
        beq  L2511                      ; 250B  F0 04
        bcs  L2518                      ; 250D  B0 09
        bcc  L2518                      ; 250F  90 07

L2511:
        iny                             ; 2511  C8
        cpy  #$01                       ; 2512  C0 01
        bne  L2506                      ; 2514  D0 F0
        beq  L2535                      ; 2516  F0 1D

L2518:
        ldy  #$00                       ; 2518  A0 00

L251A:
        lda  a:RESULT,y                 ; 251A  B9 28 00
        cmp  (PTR1),y                   ; 251D  D1 FB
        beq  L2525                      ; 251F  F0 04
        bcs  L252C                      ; 2521  B0 09
        bcc  L252C                      ; 2523  90 07

L2525:
        iny                             ; 2525  C8
        cpy  #$01                       ; 2526  C0 01
        bne  L251A                      ; 2528  D0 F0
        beq  L24E1                      ; 252A  F0 B5

L252C:
        inc  PTR1                       ; 252C  E6 FB
        bne  L2532                      ; 252E  D0 02
        inc  PTR1H                      ; 2530  E6 FC

L2532:
        jmp  L2504                      ; 2532  4C 04 25

L2535:
        lda  RESULT                     ; 2535  A5 28
        sta  D4509                      ; 2537  8D 09 45
        lda  RESULT                     ; 253A  A5 28
        sta  PH+1                       ; 253C  8D 01 65
        jsr  NEXT_TOKEN                 ; 253F  20 ED 3E

L2542:
        lda  RW_DECIMAL_POINT           ; 2542  AD 5D 1C
        cmp  VERB                       ; 2545  C5 67
        beq  L254D                      ; 2547  F0 04
        bcs  L2584                      ; 2549  B0 39
        bcc  L2584                      ; 254B  90 37

L254D:
        jsr  NEXT_TOKEN                 ; 254D  20 ED 3E
        lda  RW_IS                      ; 2550  AD 93 1D
        cmp  VERB                       ; 2553  C5 67
        beq  L255B                      ; 2555  F0 04
        bcs  L2588                      ; 2557  B0 2F
        bcc  L2588                      ; 2559  90 2D

L255B:
        jsr  NEXT_TOKEN                 ; 255B  20 ED 3E
        lda  RW_COMMA                   ; 255E  AD FB 1B
        cmp  VERB                       ; 2561  C5 67
        beq  L2569                      ; 2563  F0 04
        bcs  L2588                      ; 2565  B0 21
        bcc  L2588                      ; 2567  90 1F

L2569:
        lda  K_COMMA                    ; 2569  AD A7 0F
        sta  PH                         ; 256C  8D 00 65
        lda  K_COMMA                    ; 256F  AD A7 0F
        sta  D4506                      ; 2572  8D 06 45
        lda  K_PERIOD                   ; 2575  AD 9C 0F
        sta  D4503                      ; 2578  8D 03 45
        lda  K_PERIOD                   ; 257B  AD 9C 0F
        sta  PH+2                       ; 257E  8D 02 65
        jsr  NEXT_TOKEN                 ; 2581  20 ED 3E

L2584:
        jsr  EXPECT_PERIOD              ; 2584  20 77 43
        rts                             ; 2587  60

L2588:
        jsr  ERR_MISSING_WORD           ; 2588  20 85 43
        rts                             ; 258B  60

; SYN_FILE_CONTROL: PH_CODE_END = PH_ALLOC, then optional
; INPUT-OUTPUT SECTION. FILE-CONTROL. and its SELECT entries.
SYN_FILE_CONTROL:
        lda  PH_ALLOC                   ; 258C  AD 10 65
        sta  PH_CODE_END                ; 258F  8D 04 65
        lda  PH_ALLOC+1                 ; 2592  AD 11 65
        sta  PH_CODE_END+1              ; 2595  8D 05 65
        lda  RW_INPUT_OUTPUT            ; 2598  AD 68 1D
        cmp  VERB                       ; 259B  C5 67
        beq  L25A4                      ; 259D  F0 05
        bcs  L25A3                      ; 259F  B0 02
        bcc  L25A3                      ; 25A1  90 00

L25A3:
        rts                             ; 25A3  60

L25A4:
        jsr  EXPECT_SECTION             ; 25A4  20 F2 23
        lda  RW_FILE_CONTROL            ; 25A7  AD CE 1C
        cmp  VERB                       ; 25AA  C5 67
        beq  L25B2                      ; 25AC  F0 04
        bcs  L2588                      ; 25AE  B0 D8
        bcc  L2588                      ; 25B0  90 D6

L25B2:
        jsr  SKIP_EXPECT_PERIOD         ; 25B2  20 74 43
        lda  #$00                       ; 25B5  A9 00
        sta  SELECT_COUNT               ; 25B7  8D B0 42

; ----------------------------------------------------------------------
;  SYN_SELECT:  SELECT file
;                 ASSIGN TO DISK-1541 DRIVE-8|9|10|11 | PRINTER-1525
;                 [ORGANIZATION IS SEQUENTIAL|RELATIVE]
;                 [ACCESS MODE IS SEQUENTIAL|RANDOM [RELATIVE KEY IS name]]
;                 [FILE STATUS IS name]
;  The device names are ordinary user words compared as text.  The
;  file name ($35, unused) becomes {$65, FCB address, 0}; the FCB is
;  built in SEQ_FCB and copied out by FCB_STORE.  Disk files get LFN
;  8..14 from NEXT_DISK_LFN (max 7); the printer gets LFN 4.
; ----------------------------------------------------------------------
SYN_SELECT:
        lda  RW_SELECT                  ; 25BA  AD A3 1E
        cmp  VERB                       ; 25BD  C5 67
        beq  L25D8                      ; 25BF  F0 17
        bcs  L25C5                      ; 25C1  B0 02
        bcc  L25C5                      ; 25C3  90 00

L25C5:
        lda  #$00                       ; 25C5  A9 00
        cmp  SELECT_COUNT               ; 25C7  CD B0 42
        beq  L25D0                      ; 25CA  F0 04
        bcs  L25D4                      ; 25CC  B0 06
        bcc  L25D4                      ; 25CE  90 04

L25D0:
        jsr  ERR_MISSING_WORD           ; 25D0  20 85 43

L25D3:
        rts                             ; 25D3  60

L25D4:
        jsr  SELECT_CHECK               ; 25D4  20 AD 29
        rts                             ; 25D7  60

L25D8:
        inc  SELECT_COUNT               ; 25D8  EE B0 42
        lda  SELECT_COUNT               ; 25DB  AD B0 42
        cmp  #$01                       ; 25DE  C9 01
        beq  L25F4                      ; 25E0  F0 12
        bcs  L25E6                      ; 25E2  B0 02
        bcc  L25E6                      ; 25E4  90 00

L25E6:
        jsr  SELECT_CHECK               ; 25E6  20 AD 29
        lda  #$01                       ; 25E9  A9 01
        cmp  CMP_ABORT                  ; 25EB  CD B3 0E
        beq  L25D3                      ; 25EE  F0 E3
        bcs  L25F4                      ; 25F0  B0 02
        bcc  L25F4                      ; 25F2  90 00

L25F4:
        lda  #$00                       ; 25F4  A9 00
        sta  SEL_SEEN_ASSIGN            ; 25F6  8D 20 21
        lda  #$00                       ; 25F9  A9 00
        sta  SEL_SEEN_ORG               ; 25FB  8D 21 21
        lda  #$00                       ; 25FE  A9 00
        sta  SEL_SEEN_ACCESS            ; 2600  8D 22 21
        lda  #$00                       ; 2603  A9 00
        sta  SEL_SEEN_STATUS            ; 2605  8D 23 21
        lda  #$00                       ; 2608  A9 00
        sta  SEL_RANDOM                 ; 260A  8D 24 21
        jsr  NEXT_TOKEN                 ; 260D  20 ED 3E
        lda  #$0A                       ; 2610  A9 0A
        cmp  VERB                       ; 2612  C5 67
        beq  L261A                      ; 2614  F0 04
        bcs  L2671                      ; 2616  B0 59
        bcc  L2671                      ; 2618  90 57

L261A:
        jsr  GET_ENTRY                  ; 261A  20 DA 42
        lda  #$35                       ; 261D  A9 35
        cmp  ENT                        ; 261F  CD 8B 40
        beq  ALLOC_FILE_FCB             ; 2622  F0 04
        bcs  L2671                      ; 2624  B0 4B
        bcc  L2671                      ; 2626  90 49

ALLOC_FILE_FCB:
        lda  PH_ALLOC                   ; 2628  AD 10 65
        sta  ENT_ADDR                   ; 262B  8D 8C 40
        lda  PH_ALLOC+1                 ; 262E  AD 11 65
        sta  D408D                      ; 2631  8D 8D 40
        clc                             ; 2634  18
        lda  #$31                       ; 2635  A9 31
        adc  PH_ALLOC                   ; 2637  6D 10 65
        sta  PH_ALLOC                   ; 263A  8D 10 65
        bcc  L2642                      ; 263D  90 03
        inc  PH_ALLOC+1                 ; 263F  EE 11 65

L2642:
        lda  PH_ALLOC                   ; 2642  AD 10 65
        sta  PH_CODE_END                ; 2645  8D 04 65
        lda  PH_ALLOC+1                 ; 2648  AD 11 65
        sta  PH_CODE_END+1              ; 264B  8D 05 65
        lda  PH_ALLOC+1                 ; 264E  AD 11 65
        cmp  PH_TAB_PTR+1               ; 2651  CD 09 65
        beq  L265A                      ; 2654  F0 04
        bcs  L2666                      ; 2656  B0 0E
        bcc  L2675                      ; 2658  90 1B

L265A:
        lda  PH_ALLOC                   ; 265A  AD 10 65
        cmp  PH_TAB_PTR                 ; 265D  CD 08 65
        beq  L2666                      ; 2660  F0 04
        bcs  L2666                      ; 2662  B0 02
        bcc  L2675                      ; 2664  90 0F

L2666:
        lda  #$01                       ; 2666  A9 01
        sta  PH_ERRORS                  ; 2668  8D 0F 65
        lda  #$01                       ; 266B  A9 01
        sta  CMP_ABORT                  ; 266D  8D B3 0E
        rts                             ; 2670  60

L2671:
        jsr  ERR_INVALID                ; 2671  20 8E 23
        rts                             ; 2674  60

L2675:
        lda  #$65                       ; 2675  A9 65
        sta  ENT                        ; 2677  8D 8B 40
        lda  ENT_ADDR                   ; 267A  AD 8C 40
        sta  FCB_ADDR                   ; 267D  8D 7A 42
        lda  D408D                      ; 2680  AD 8D 40
        sta  D427B                      ; 2683  8D 7B 42
        ldy  #$00                       ; 2686  A0 00

L2688:
        lda  ENT,y                      ; 2688  B9 8B 40
        sta  (PTR1),y                   ; 268B  91 FB
        iny                             ; 268D  C8
        cpy  #$06                       ; 268E  C0 06
        bne  L2688                      ; 2690  D0 F6
        ldy  #$00                       ; 2692  A0 00
        lda  #$00                       ; 2694  A9 00

L2696:
        sta  SEQ_FCB,y                  ; 2696  99 E3 19
        iny                             ; 2699  C8
        cpy  #$31                       ; 269A  C0 31
        bne  L2696                      ; 269C  D0 F8
        jsr  NEXT_TOKEN                 ; 269E  20 ED 3E

L26A1:
        lda  RW_ASSIGN                  ; 26A1  AD D4 1B
        cmp  VERB                       ; 26A4  C5 67
        beq  L26AF                      ; 26A6  F0 07
        bcs  L26AC                      ; 26A8  B0 02
        bcc  L26AC                      ; 26AA  90 00

L26AC:
        jmp  L27D8                      ; 26AC  4C D8 27

L26AF:
        inc  SEL_SEEN_ASSIGN            ; 26AF  EE 20 21
        lda  #$01                       ; 26B2  A9 01
        cmp  SEL_SEEN_ASSIGN            ; 26B4  CD 20 21
        beq  L26BD                      ; 26B7  F0 04
        bcs  L2671                      ; 26B9  B0 B6
        bcc  L2671                      ; 26BB  90 B4

L26BD:
        jsr  NEXT_TOKEN                 ; 26BD  20 ED 3E
        lda  RW_TO                      ; 26C0  AD 30 1F
        cmp  VERB                       ; 26C3  C5 67
        beq  L26CB                      ; 26C5  F0 04
        bcs  L26CE                      ; 26C7  B0 05
        bcc  L26CE                      ; 26C9  90 03

L26CB:
        jsr  NEXT_TOKEN                 ; 26CB  20 ED 3E

L26CE:
        lda  #$0A                       ; 26CE  A9 0A
        cmp  VERB                       ; 26D0  C5 67
        beq  L26D8                      ; 26D2  F0 04
        bcs  L2717                      ; 26D4  B0 41
        bcc  L2717                      ; 26D6  90 3F

L26D8:
        jsr  GET_ENTRY                  ; 26D8  20 DA 42
        lda  #$0F                       ; 26DB  A9 0F
        and  ENT                        ; 26DD  2D 8B 40
        sta  ENT                        ; 26E0  8D 8B 40
        clc                             ; 26E3  18
        lda  ENT                        ; 26E4  AD 8B 40
        adc  PTR1                       ; 26E7  65 FB
        sta  PTR1                       ; 26E9  85 FB
        bcc  L26EF                      ; 26EB  90 02
        inc  PTR1H                      ; 26ED  E6 FC

L26EF:
        ldy  #$00                       ; 26EF  A0 00

L26F1:
        lda  K_DISK_1541,y              ; 26F1  B9 DC 20
        cmp  (PTR1),y                   ; 26F4  D1 FB
        beq  L26FC                      ; 26F6  F0 04
        bcs  L2703                      ; 26F8  B0 09
        bcc  L2703                      ; 26FA  90 07

L26FC:
        iny                             ; 26FC  C8
        cpy  #$0A                       ; 26FD  C0 0A
        bne  L26F1                      ; 26FF  D0 F0
        beq  L2728                      ; 2701  F0 25

L2703:
        ldy  #$00                       ; 2703  A0 00

L2705:
        lda  K_PRINTER_1525,y           ; 2705  B9 E6 20
        cmp  (PTR1),y                   ; 2708  D1 FB
        beq  L2710                      ; 270A  F0 04
        bcs  L2717                      ; 270C  B0 09
        bcc  L2717                      ; 270E  90 07

L2710:
        iny                             ; 2710  C8
        cpy  #$0D                       ; 2711  C0 0D
        bne  L2705                      ; 2713  D0 F0
        beq  L271B                      ; 2715  F0 04

L2717:
        jsr  ERR_INVALID                ; 2717  20 8E 23
        rts                             ; 271A  60

L271B:
        lda  #$04                       ; 271B  A9 04
        sta  SEQ_FCB                    ; 271D  8D E3 19
        lda  #$04                       ; 2720  A9 04
        sta  SEQ_FCB+1                  ; 2722  8D E4 19
        jmp  L27D5                      ; 2725  4C D5 27

L2728:
        lda  #$08                       ; 2728  A9 08
        sta  SEQ_FCB                    ; 272A  8D E3 19
        lda  #$0E                       ; 272D  A9 0E
        cmp  NEXT_DISK_LFN              ; 272F  CD DB 20
        beq  L2738                      ; 2732  F0 04
        bcs  L2738                      ; 2734  B0 02
        bcc  L2717                      ; 2736  90 DF

L2738:
        lda  NEXT_DISK_LFN              ; 2738  AD DB 20
        sta  SEQ_FCB+1                  ; 273B  8D E4 19
        inc  NEXT_DISK_LFN              ; 273E  EE DB 20
        jsr  NEXT_TOKEN                 ; 2741  20 ED 3E
        lda  #$0A                       ; 2744  A9 0A
        cmp  VERB                       ; 2746  C5 67
        beq  L274E                      ; 2748  F0 04
        bcs  L2717                      ; 274A  B0 CB
        bcc  L2717                      ; 274C  90 C9

L274E:
        jsr  GET_ENTRY                  ; 274E  20 DA 42
        lda  #$0F                       ; 2751  A9 0F
        and  ENT                        ; 2753  2D 8B 40
        sta  ENT                        ; 2756  8D 8B 40
        clc                             ; 2759  18
        lda  ENT                        ; 275A  AD 8B 40
        adc  PTR1                       ; 275D  65 FB
        sta  PTR1                       ; 275F  85 FB
        bcc  L2765                      ; 2761  90 02
        inc  PTR1H                      ; 2763  E6 FC

L2765:
        ldy  #$00                       ; 2765  A0 00

L2767:
        lda  K_DRIVE_8,y                ; 2767  B9 F3 20
        cmp  (PTR1),y                   ; 276A  D1 FB
        beq  L2772                      ; 276C  F0 04
        bcs  L2779                      ; 276E  B0 09
        bcc  L2779                      ; 2770  90 07

L2772:
        iny                             ; 2772  C8
        cpy  #$08                       ; 2773  C0 08
        bne  L2767                      ; 2775  D0 F0
        beq  L27B8                      ; 2777  F0 3F

L2779:
        ldy  #$00                       ; 2779  A0 00

L277B:
        lda  K_DRIVE_9,y                ; 277B  B9 FB 20
        cmp  (PTR1),y                   ; 277E  D1 FB
        beq  L2786                      ; 2780  F0 04
        bcs  L278D                      ; 2782  B0 09
        bcc  L278D                      ; 2784  90 07

L2786:
        iny                             ; 2786  C8
        cpy  #$08                       ; 2787  C0 08
        bne  L277B                      ; 2789  D0 F0
        beq  L27C0                      ; 278B  F0 33

L278D:
        ldy  #$00                       ; 278D  A0 00

L278F:
        lda  K_DRIVE_10,y               ; 278F  B9 03 21
        cmp  (PTR1),y                   ; 2792  D1 FB
        beq  L279A                      ; 2794  F0 04
        bcs  L27A1                      ; 2796  B0 09
        bcc  L27A1                      ; 2798  90 07

L279A:
        iny                             ; 279A  C8
        cpy  #$09                       ; 279B  C0 09
        bne  L278F                      ; 279D  D0 F0
        beq  L27C8                      ; 279F  F0 27

L27A1:
        ldy  #$00                       ; 27A1  A0 00

L27A3:
        lda  K_DRIVE_11,y               ; 27A3  B9 0C 21
        cmp  (PTR1),y                   ; 27A6  D1 FB
        beq  L27AE                      ; 27A8  F0 04
        bcs  L27B5                      ; 27AA  B0 09
        bcc  L27B5                      ; 27AC  90 07

L27AE:
        iny                             ; 27AE  C8
        cpy  #$09                       ; 27AF  C0 09
        bne  L27A3                      ; 27B1  D0 F0
        beq  L27D0                      ; 27B3  F0 1B

L27B5:
        jmp  L2717                      ; 27B5  4C 17 27

L27B8:
        lda  #$08                       ; 27B8  A9 08
        sta  SEQ_FCB_TYPE+1             ; 27BA  8D EE 19
        jmp  L27D5                      ; 27BD  4C D5 27

L27C0:
        lda  #$09                       ; 27C0  A9 09
        sta  SEQ_FCB_TYPE+1             ; 27C2  8D EE 19
        jmp  L27D5                      ; 27C5  4C D5 27

L27C8:
        lda  #$0A                       ; 27C8  A9 0A
        sta  SEQ_FCB_TYPE+1             ; 27CA  8D EE 19
        jmp  L27D5                      ; 27CD  4C D5 27

L27D0:
        lda  #$0B                       ; 27D0  A9 0B
        sta  SEQ_FCB_TYPE+1             ; 27D2  8D EE 19

L27D5:
        jsr  NEXT_TOKEN                 ; 27D5  20 ED 3E

L27D8:
        lda  #$53                       ; 27D8  A9 53
        sta  SEQ_FCB_TYPE               ; 27DA  8D ED 19

L27DD:
        lda  RW_ORGANIZATION            ; 27DD  AD 15 1E
        cmp  VERB                       ; 27E0  C5 67
        beq  L27E8                      ; 27E2  F0 04
        bcs  L281C                      ; 27E4  B0 36
        bcc  L281C                      ; 27E6  90 34

L27E8:
        inc  SEL_SEEN_ORG               ; 27E8  EE 21 21
        lda  #$01                       ; 27EB  A9 01
        cmp  SEL_SEEN_ORG               ; 27ED  CD 21 21
        beq  L27FA                      ; 27F0  F0 08
        bcs  L27F6                      ; 27F2  B0 02
        bcc  L27F6                      ; 27F4  90 00

L27F6:
        jsr  ERR_INVALID                ; 27F6  20 8E 23
        rts                             ; 27F9  60

L27FA:
        jsr  NEXT_TOKEN                 ; 27FA  20 ED 3E
        lda  RW_IS                      ; 27FD  AD 93 1D
        cmp  VERB                       ; 2800  C5 67
        beq  L2808                      ; 2802  F0 04
        bcs  L280B                      ; 2804  B0 05
        bcc  L280B                      ; 2806  90 03

L2808:
        jsr  NEXT_TOKEN                 ; 2808  20 ED 3E

L280B:
        lda  RW_SEQUENTIAL              ; 280B  AD B5 1E
        cmp  VERB                       ; 280E  C5 67
        beq  L2816                      ; 2810  F0 04
        bcs  L2869                      ; 2812  B0 55
        bcc  L2869                      ; 2814  90 53

L2816:
        jsr  NEXT_TOKEN                 ; 2816  20 ED 3E
        jmp  L27DD                      ; 2819  4C DD 27

L281C:
        lda  RW_ACCESS                  ; 281C  AD A4 1B
        cmp  VERB                       ; 281F  C5 67
        beq  L282A                      ; 2821  F0 07
        bcs  L2827                      ; 2823  B0 02
        bcc  L2827                      ; 2825  90 00

L2827:
        jmp  L291C                      ; 2827  4C 1C 29

L282A:
        inc  SEL_SEEN_ACCESS            ; 282A  EE 22 21
        lda  #$01                       ; 282D  A9 01
        cmp  SEL_SEEN_ACCESS            ; 282F  CD 22 21
        beq  L283C                      ; 2832  F0 08
        bcs  L2838                      ; 2834  B0 02
        bcc  L2838                      ; 2836  90 00

L2838:
        jsr  ERR_INVALID                ; 2838  20 8E 23
        rts                             ; 283B  60

L283C:
        jsr  NEXT_TOKEN                 ; 283C  20 ED 3E
        lda  RW_MODE                    ; 283F  AD BB 1D
        cmp  VERB                       ; 2842  C5 67
        beq  L284A                      ; 2844  F0 04
        bcs  L284D                      ; 2846  B0 05
        bcc  L284D                      ; 2848  90 03

L284A:
        jsr  NEXT_TOKEN                 ; 284A  20 ED 3E

L284D:
        lda  RW_IS                      ; 284D  AD 93 1D
        cmp  VERB                       ; 2850  C5 67
        beq  L2858                      ; 2852  F0 04
        bcs  L285B                      ; 2854  B0 05
        bcc  L285B                      ; 2856  90 03

L2858:
        jsr  NEXT_TOKEN                 ; 2858  20 ED 3E

L285B:
        lda  RW_SEQUENTIAL              ; 285B  AD B5 1E
        cmp  VERB                       ; 285E  C5 67
        beq  L2883                      ; 2860  F0 21
        bcs  L2866                      ; 2862  B0 02
        bcc  L2866                      ; 2864  90 00

L2866:
        jmp  L2901                      ; 2866  4C 01 29

L2869:
        lda  RW_RELATIVE                ; 2869  AD 78 1E
        cmp  VERB                       ; 286C  C5 67
        beq  L2878                      ; 286E  F0 08
        bcs  L2874                      ; 2870  B0 02
        bcc  L2874                      ; 2872  90 00

L2874:
        jsr  ERR_MISSING_WORD           ; 2874  20 85 43
        rts                             ; 2877  60

L2878:
        lda  #$4C                       ; 2878  A9 4C
        sta  SEQ_FCB_TYPE               ; 287A  8D ED 19
        jsr  NEXT_TOKEN                 ; 287D  20 ED 3E
        jmp  L27DD                      ; 2880  4C DD 27

L2883:
        jsr  NEXT_TOKEN                 ; 2883  20 ED 3E
        lda  RW_RELATIVE                ; 2886  AD 78 1E
        cmp  VERB                       ; 2889  C5 67
        beq  L28A2                      ; 288B  F0 15
        bcs  L2891                      ; 288D  B0 02
        bcc  L2891                      ; 288F  90 00

L2891:
        lda  #$01                       ; 2891  A9 01
        cmp  SEL_RANDOM                 ; 2893  CD 24 21
        beq  L289F                      ; 2896  F0 07
        bcs  L289C                      ; 2898  B0 02
        bcc  L289C                      ; 289A  90 00

L289C:
        jmp  L26A1                      ; 289C  4C A1 26

L289F:
        jmp  L2918                      ; 289F  4C 18 29

L28A2:
        jsr  NEXT_TOKEN                 ; 28A2  20 ED 3E
        lda  RW_KEY                     ; 28A5  AD 9C 1D
        cmp  VERB                       ; 28A8  C5 67
        beq  L28B0                      ; 28AA  F0 04
        bcs  L28B3                      ; 28AC  B0 05
        bcc  L28B3                      ; 28AE  90 03

L28B0:
        jsr  NEXT_TOKEN                 ; 28B0  20 ED 3E

L28B3:
        lda  RW_IS                      ; 28B3  AD 93 1D
        cmp  VERB                       ; 28B6  C5 67
        beq  L28BE                      ; 28B8  F0 04
        bcs  L28C1                      ; 28BA  B0 05
        bcc  L28C1                      ; 28BC  90 03

L28BE:
        jsr  NEXT_TOKEN                 ; 28BE  20 ED 3E

L28C1:
        lda  #$0A                       ; 28C1  A9 0A
        cmp  VERB                       ; 28C3  C5 67
        beq  L28CB                      ; 28C5  F0 04
        bcs  L2914                      ; 28C7  B0 4B
        bcc  L2914                      ; 28C9  90 49

L28CB:
        jsr  GET_ENTRY                  ; 28CB  20 DA 42
        lda  #$35                       ; 28CE  A9 35
        cmp  ENT                        ; 28D0  CD 8B 40
        beq  L28D9                      ; 28D3  F0 04
        bcs  L2914                      ; 28D5  B0 3D
        bcc  L2914                      ; 28D7  90 3B

L28D9:
        lda  OPND                       ; 28D9  A5 68
        sta  SEQ_FCB_TYPE+8             ; 28DB  8D F5 19
        lda  OPNDH                      ; 28DE  A5 69
        sta  SEQ_FCB_TYPE+9             ; 28E0  8D F6 19
        lda  D35E4                      ; 28E3  AD E4 35
        sta  ENT_INFO                   ; 28E6  8D 8E 40
        lda  D35E5                      ; 28E9  AD E5 35
        sta  D408F                      ; 28EC  8D 8F 40
        ldy  #$00                       ; 28EF  A0 00

L28F1:
        lda  ENT,y                      ; 28F1  B9 8B 40
        sta  (PTR1),y                   ; 28F4  91 FB
        iny                             ; 28F6  C8
        cpy  #$06                       ; 28F7  C0 06
        bne  L28F1                      ; 28F9  D0 F6
        jsr  NEXT_TOKEN                 ; 28FB  20 ED 3E
        jmp  L27DD                      ; 28FE  4C DD 27

L2901:
        lda  RW_RANDOM                  ; 2901  AD 59 1E
        cmp  VERB                       ; 2904  C5 67
        beq  L290C                      ; 2906  F0 04
        bcs  L2918                      ; 2908  B0 0E
        bcc  L2918                      ; 290A  90 0C

L290C:
        lda  #$01                       ; 290C  A9 01
        sta  SEL_RANDOM                 ; 290E  8D 24 21
        jmp  L2883                      ; 2911  4C 83 28

L2914:
        jsr  ERR_INVALID                ; 2914  20 8E 23
        rts                             ; 2917  60

L2918:
        jsr  ERR_MISSING_WORD           ; 2918  20 85 43
        rts                             ; 291B  60

L291C:
        lda  RW_FILE_70                 ; 291C  AD C2 1C
        cmp  VERB                       ; 291F  C5 67
        beq  L2938                      ; 2921  F0 15
        bcs  L2927                      ; 2923  B0 02
        bcc  L2927                      ; 2925  90 00

L2927:
        lda  RW_STATUS                  ; 2927  AD FC 1E
        cmp  VERB                       ; 292A  C5 67
        beq  L2946                      ; 292C  F0 18
        bcs  L2932                      ; 292E  B0 02
        bcc  L2932                      ; 2930  90 00

L2932:
        jsr  EXPECT_PERIOD              ; 2932  20 77 43
        jmp  SYN_SELECT                 ; 2935  4C BA 25

L2938:
        jsr  NEXT_TOKEN                 ; 2938  20 ED 3E
        lda  RW_STATUS                  ; 293B  AD FC 1E
        cmp  VERB                       ; 293E  C5 67
        beq  L2946                      ; 2940  F0 04
        bcs  L29A5                      ; 2942  B0 61
        bcc  L29A5                      ; 2944  90 5F

L2946:
        inc  SEL_SEEN_STATUS            ; 2946  EE 23 21
        lda  #$01                       ; 2949  A9 01
        cmp  SEL_SEEN_STATUS            ; 294B  CD 23 21
        beq  L2954                      ; 294E  F0 04
        bcs  L29A9                      ; 2950  B0 57
        bcc  L29A9                      ; 2952  90 55

L2954:
        jsr  NEXT_TOKEN                 ; 2954  20 ED 3E
        lda  RW_IS                      ; 2957  AD 93 1D
        cmp  VERB                       ; 295A  C5 67
        beq  L2962                      ; 295C  F0 04
        bcs  L2965                      ; 295E  B0 05
        bcc  L2965                      ; 2960  90 03

L2962:
        jsr  NEXT_TOKEN                 ; 2962  20 ED 3E

L2965:
        lda  #$0A                       ; 2965  A9 0A
        cmp  VERB                       ; 2967  C5 67
        beq  L296F                      ; 2969  F0 04
        bcs  L29A9                      ; 296B  B0 3C
        bcc  L29A9                      ; 296D  90 3A

L296F:
        jsr  GET_ENTRY                  ; 296F  20 DA 42
        lda  #$35                       ; 2972  A9 35
        cmp  ENT                        ; 2974  CD 8B 40
        beq  L297D                      ; 2977  F0 04
        bcs  L29A9                      ; 2979  B0 2E
        bcc  L29A9                      ; 297B  90 2C

L297D:
        lda  OPND                       ; 297D  A5 68
        sta  SEQ_FCB_TYPE+6             ; 297F  8D F3 19
        lda  OPNDH                      ; 2982  A5 69
        sta  SEQ_FCB_TYPE+7             ; 2984  8D F4 19
        lda  K_WORD_1                   ; 2987  AD 11 17
        sta  ENT_INFO                   ; 298A  8D 8E 40
        lda  K_WORD_1+1                 ; 298D  AD 12 17
        sta  D408F                      ; 2990  8D 8F 40
        ldy  #$00                       ; 2993  A0 00

L2995:
        lda  ENT,y                      ; 2995  B9 8B 40
        sta  (PTR1),y                   ; 2998  91 FB
        iny                             ; 299A  C8
        cpy  #$06                       ; 299B  C0 06
        bne  L2995                      ; 299D  D0 F6
        jsr  NEXT_TOKEN                 ; 299F  20 ED 3E
        jmp  L27DD                      ; 29A2  4C DD 27

L29A5:
        jsr  ERR_MISSING_WORD           ; 29A5  20 85 43
        rts                             ; 29A8  60

L29A9:
        jsr  ERR_INVALID                ; 29A9  20 8E 23
        rts                             ; 29AC  60

; SELECT_CHECK: ASSIGN is required; sequential files may not have a
; RELATIVE KEY; relative files may not go to the printer.  FCB+22 =
; 2 (random, key required), 1 (sequential with key) or 0.
SELECT_CHECK:
        lda  #$01                       ; 29AD  A9 01
        cmp  SEL_SEEN_ASSIGN            ; 29AF  CD 20 21
        beq  L29B8                      ; 29B2  F0 04
        bcs  L29E6                      ; 29B4  B0 30
        bcc  L29E6                      ; 29B6  90 2E

L29B8:
        lda  #$53                       ; 29B8  A9 53
        cmp  SEQ_FCB_TYPE               ; 29BA  CD ED 19
        beq  L29C3                      ; 29BD  F0 04
        bcs  L29DB                      ; 29BF  B0 1A
        bcc  L29DB                      ; 29C1  90 18

L29C3:
        lda  K_WORD_0+1                 ; 29C3  AD 10 17
        cmp  SEQ_FCB_TYPE+9             ; 29C6  CD F6 19
        beq  L29CF                      ; 29C9  F0 04
        bcs  L29E6                      ; 29CB  B0 19
        bcc  L29E6                      ; 29CD  90 17

L29CF:
        lda  K_WORD_0                   ; 29CF  AD 0F 17
        cmp  SEQ_FCB_TYPE+8             ; 29D2  CD F5 19
        beq  L29EA                      ; 29D5  F0 13
        bcs  L29E6                      ; 29D7  B0 0D
        bcc  L29E6                      ; 29D9  90 0B

L29DB:
        lda  SEQ_FCB                    ; 29DB  AD E3 19
        cmp  #$04                       ; 29DE  C9 04
        beq  L29E6                      ; 29E0  F0 04
        bcs  L29EE                      ; 29E2  B0 0A
        bcc  L29EE                      ; 29E4  90 08

L29E6:
        jsr  ERR_INVALID                ; 29E6  20 8E 23
        rts                             ; 29E9  60

L29EA:
        jsr  FCB_STORE                  ; 29EA  20 3D 23
        rts                             ; 29ED  60

L29EE:
        lda  #$01                       ; 29EE  A9 01
        cmp  SEL_RANDOM                 ; 29F0  CD 24 21
        beq  L2A19                      ; 29F3  F0 24
        bcs  L29F9                      ; 29F5  B0 02
        bcc  L29F9                      ; 29F7  90 00

L29F9:
        lda  K_WORD_0+1                 ; 29F9  AD 10 17
        cmp  SEQ_FCB_TYPE+9             ; 29FC  CD F6 19
        beq  L2A05                      ; 29FF  F0 04
        bcs  L2A11                      ; 2A01  B0 0E
        bcc  L2A11                      ; 2A03  90 0C

L2A05:
        lda  K_WORD_0                   ; 2A05  AD 0F 17
        cmp  SEQ_FCB_TYPE+8             ; 2A08  CD F5 19
        beq  L29EA                      ; 2A0B  F0 DD
        bcs  L2A11                      ; 2A0D  B0 02
        bcc  L2A11                      ; 2A0F  90 00

L2A11:
        lda  #$01                       ; 2A11  A9 01
        sta  SEQ_FCB_TYPE+12            ; 2A13  8D F9 19

L2A16:
        jmp  L29EA                      ; 2A16  4C EA 29

L2A19:
        lda  K_WORD_0+1                 ; 2A19  AD 10 17
        cmp  SEQ_FCB_TYPE+9             ; 2A1C  CD F6 19
        beq  L2A25                      ; 2A1F  F0 04
        bcs  L2A31                      ; 2A21  B0 0E
        bcc  L2A31                      ; 2A23  90 0C

L2A25:
        lda  K_WORD_0                   ; 2A25  AD 0F 17
        cmp  SEQ_FCB_TYPE+8             ; 2A28  CD F5 19
        beq  L29E6                      ; 2A2B  F0 B9
        bcs  L2A31                      ; 2A2D  B0 02
        bcc  L2A31                      ; 2A2F  90 00

L2A31:
        lda  #$02                       ; 2A31  A9 02
        sta  SEQ_FCB_TYPE+12            ; 2A33  8D F9 19
        jmp  L29EA                      ; 2A36  4C EA 29

; ----------------------------------------------------------------------
;  SYN_FD:  FD file  [VALUE OF FILE-ID IS "name"]  [LABEL RECORD(S)
;           IS|ARE STANDARD|OMITTED] .   01 records...
;  Loads the file's FCB into SEQ_FCB.  FILE-ID: single literal of at most
;  19 characters, copied without quotes to FCB+24, length in FCB+23.
;  LABEL is required; disk files also need FILE-ID.  Every 01 record starts at the same
;  address (FCB+2 = record buffer = PH_ALLOC); FCB+4 = longest record.
; ----------------------------------------------------------------------
SYN_FD:
        lda  #$00                       ; 2A39  A9 00
        sta  FD_SEEN_VALUE              ; 2A3B  8D 15 21
        lda  #$00                       ; 2A3E  A9 00
        sta  FD_SEEN_LABEL              ; 2A40  8D 16 21
        lda  #$00                       ; 2A43  A9 00
        sta  D2117                      ; 2A45  8D 17 21
        lda  #$0A                       ; 2A48  A9 0A
        cmp  VERB                       ; 2A4A  C5 67
        beq  L2A5A                      ; 2A4C  F0 0C
        bcs  L2A52                      ; 2A4E  B0 02
        bcc  L2A52                      ; 2A50  90 00

L2A52:
        jsr  ERR_INVALID                ; 2A52  20 8E 23
        rts                             ; 2A55  60

L2A56:
        jsr  ERR_MISSING_WORD           ; 2A56  20 85 43
        rts                             ; 2A59  60

L2A5A:
        jsr  GET_ENTRY                  ; 2A5A  20 DA 42
        lda  #$65                       ; 2A5D  A9 65
        cmp  ENT                        ; 2A5F  CD 8B 40
        beq  L2A68                      ; 2A62  F0 04
        bcs  L2A52                      ; 2A64  B0 EC
        bcc  L2A52                      ; 2A66  90 EA

L2A68:
        lda  ENT_ADDR                   ; 2A68  AD 8C 40
        sta  PTR2                       ; 2A6B  85 FD
        lda  D408D                      ; 2A6D  AD 8D 40
        sta  PTR2H                      ; 2A70  85 FE
        lda  PTR2                       ; 2A72  A5 FD
        sta  FCB_ADDR                   ; 2A74  8D 7A 42
        lda  PTR2H                      ; 2A77  A5 FE
        sta  D427B                      ; 2A79  8D 7B 42
        ldy  #$00                       ; 2A7C  A0 00

L2A7E:
        lda  (PTR2),y                   ; 2A7E  B1 FD
        sta  SEQ_FCB,y                  ; 2A80  99 E3 19
        iny                             ; 2A83  C8
        cpy  #$31                       ; 2A84  C0 31
        bne  L2A7E                      ; 2A86  D0 F6
        lda  K_WORD_1+1                 ; 2A88  AD 12 17
        cmp  D408F                      ; 2A8B  CD 8F 40
        beq  L2A94                      ; 2A8E  F0 04
        bcs  L2AA0                      ; 2A90  B0 0E
        bcc  L2AA0                      ; 2A92  90 0C

L2A94:
        lda  K_WORD_1                   ; 2A94  AD 11 17
        cmp  ENT_INFO                   ; 2A97  CD 8E 40
        beq  L2A52                      ; 2A9A  F0 B6
        bcs  L2AA0                      ; 2A9C  B0 02
        bcc  L2AA0                      ; 2A9E  90 00

L2AA0:
        lda  K_WORD_1                   ; 2AA0  AD 11 17
        sta  ENT_INFO                   ; 2AA3  8D 8E 40
        lda  K_WORD_1+1                 ; 2AA6  AD 12 17
        sta  D408F                      ; 2AA9  8D 8F 40
        ldy  #$00                       ; 2AAC  A0 00

L2AAE:
        lda  ENT,y                      ; 2AAE  B9 8B 40
        sta  (PTR1),y                   ; 2AB1  91 FB
        iny                             ; 2AB3  C8
        cpy  #$06                       ; 2AB4  C0 06
        bne  L2AAE                      ; 2AB6  D0 F6

L2AB8:
        jsr  NEXT_TOKEN                 ; 2AB8  20 ED 3E
        lda  RW_VALUE                   ; 2ABB  AD 3B 1F
        cmp  VERB                       ; 2ABE  C5 67
        beq  L2ACC                      ; 2AC0  F0 0A
        bcs  L2AC9                      ; 2AC2  B0 05
        bcc  L2AC9                      ; 2AC4  90 03

L2AC6:
        jmp  L2A52                      ; 2AC6  4C 52 2A

L2AC9:
        jmp  L2B92                      ; 2AC9  4C 92 2B

L2ACC:
        inc  FD_SEEN_VALUE              ; 2ACC  EE 15 21
        lda  FD_SEEN_VALUE              ; 2ACF  AD 15 21
        cmp  #$01                       ; 2AD2  C9 01
        beq  L2ADA                      ; 2AD4  F0 04
        bcs  L2AC6                      ; 2AD6  B0 EE
        bcc  L2AC6                      ; 2AD8  90 EC

L2ADA:
        jsr  NEXT_TOKEN                 ; 2ADA  20 ED 3E
        lda  RW_OF                      ; 2ADD  AD FE 1D
        cmp  VERB                       ; 2AE0  C5 67
        beq  L2AEB                      ; 2AE2  F0 07
        bcs  L2AE8                      ; 2AE4  B0 02
        bcc  L2AE8                      ; 2AE6  90 00

L2AE8:
        jmp  L2A56                      ; 2AE8  4C 56 2A

L2AEB:
        jsr  NEXT_TOKEN                 ; 2AEB  20 ED 3E
        lda  #$0A                       ; 2AEE  A9 0A
        cmp  VERB                       ; 2AF0  C5 67
        beq  L2AF8                      ; 2AF2  F0 04
        bcs  L2AC6                      ; 2AF4  B0 D0
        bcc  L2AC6                      ; 2AF6  90 CE

L2AF8:
        jsr  GET_ENTRY                  ; 2AF8  20 DA 42
        lda  #$0F                       ; 2AFB  A9 0F
        and  ENT                        ; 2AFD  2D 8B 40
        sta  ENT                        ; 2B00  8D 8B 40
        clc                             ; 2B03  18
        lda  ENT                        ; 2B04  AD 8B 40
        adc  PTR1                       ; 2B07  65 FB
        sta  PTR1                       ; 2B09  85 FB
        bcc  L2B0F                      ; 2B0B  90 02
        inc  PTR1H                      ; 2B0D  E6 FC

L2B0F:
        ldy  #$00                       ; 2B0F  A0 00

L2B11:
        lda  K_FILE_ID,y                ; 2B11  B9 18 21
        cmp  (PTR1),y                   ; 2B14  D1 FB
        beq  L2B1C                      ; 2B16  F0 04
        bcs  L2AC6                      ; 2B18  B0 AC
        bcc  L2AC6                      ; 2B1A  90 AA

L2B1C:
        iny                             ; 2B1C  C8
        cpy  #$08                       ; 2B1D  C0 08
        bne  L2B11                      ; 2B1F  D0 F0
        beq  L2B23                      ; 2B21  F0 00

L2B23:
        jsr  NEXT_TOKEN                 ; 2B23  20 ED 3E
        lda  RW_IS                      ; 2B26  AD 93 1D
        cmp  VERB                       ; 2B29  C5 67
        beq  L2B34                      ; 2B2B  F0 07
        bcs  L2B37                      ; 2B2D  B0 08
        bcc  L2B37                      ; 2B2F  90 06

L2B31:
        jmp  L2AC6                      ; 2B31  4C C6 2A

L2B34:
        jsr  NEXT_TOKEN                 ; 2B34  20 ED 3E

L2B37:
        lda  #$0A                       ; 2B37  A9 0A
        cmp  VERB                       ; 2B39  C5 67
        beq  L2B41                      ; 2B3B  F0 04
        bcs  L2B31                      ; 2B3D  B0 F2
        bcc  L2B31                      ; 2B3F  90 F0

L2B41:
        jsr  GET_ENTRY                  ; 2B41  20 DA 42
        lda  #$03                       ; 2B44  A9 03
        cmp  ENT                        ; 2B46  CD 8B 40
        beq  L2B4F                      ; 2B49  F0 04
        bcs  L2B31                      ; 2B4B  B0 E4
        bcc  L2B31                      ; 2B4D  90 E2

L2B4F:
        ldy  #$00                       ; 2B4F  A0 00

L2B51:
        lda  (PTR1),y                   ; 2B51  B1 FB
        sta  LIT_ENT,y                  ; 2B53  99 96 40
        iny                             ; 2B56  C8
        cpy  #$03                       ; 2B57  C0 03
        bne  L2B51                      ; 2B59  D0 F6
        clc                             ; 2B5B  18
        lda  #$05                       ; 2B5C  A9 05
        adc  PTR1                       ; 2B5E  65 FB
        sta  PTR1                       ; 2B60  85 FB
        bcc  L2B66                      ; 2B62  90 02
        inc  PTR1H                      ; 2B64  E6 FC

L2B66:
        lda  #$01                       ; 2B66  A9 01
        cmp  D4097                      ; 2B68  CD 97 40
        beq  L2B71                      ; 2B6B  F0 04
        bcs  L2B31                      ; 2B6D  B0 C2
        bcc  L2B31                      ; 2B6F  90 C0

L2B71:
        lda  #$13                       ; 2B71  A9 13
        cmp  D4098                      ; 2B73  CD 98 40
        beq  L2B7C                      ; 2B76  F0 04
        bcs  L2B7C                      ; 2B78  B0 02
        bcc  L2B31                      ; 2B7A  90 B5

L2B7C:
        lda  D4098                      ; 2B7C  AD 98 40
        sta  SEQ_FCB_TYPE+13            ; 2B7F  8D FA 19
        ldy  #$00                       ; 2B82  A0 00

L2B84:
        lda  (PTR1),y                   ; 2B84  B1 FB
        sta  SEQ_FCB_NAMEBUF,y          ; 2B86  99 FB 19
        iny                             ; 2B89  C8
        cpy  SEQ_FCB_TYPE+13            ; 2B8A  CC FA 19
        bne  L2B84                      ; 2B8D  D0 F5
        jmp  L2AB8                      ; 2B8F  4C B8 2A

L2B92:
        lda  RW_LABEL                   ; 2B92  AD A1 1D
        cmp  VERB                       ; 2B95  C5 67
        beq  L2BA0                      ; 2B97  F0 07
        bcs  L2B9D                      ; 2B99  B0 02
        bcc  L2B9D                      ; 2B9B  90 00

L2B9D:
        jmp  L2C05                      ; 2B9D  4C 05 2C

L2BA0:
        inc  FD_SEEN_LABEL              ; 2BA0  EE 16 21
        lda  FD_SEEN_LABEL              ; 2BA3  AD 16 21
        cmp  #$01                       ; 2BA6  C9 01
        beq  L2BAE                      ; 2BA8  F0 04
        bcs  L2BBC                      ; 2BAA  B0 10
        bcc  L2BBC                      ; 2BAC  90 0E

L2BAE:
        jsr  NEXT_TOKEN                 ; 2BAE  20 ED 3E
        lda  RW_RECORD                  ; 2BB1  AD 67 1E
        cmp  VERB                       ; 2BB4  C5 67
        beq  L2BCD                      ; 2BB6  F0 15
        bcs  L2BBF                      ; 2BB8  B0 05
        bcc  L2BBF                      ; 2BBA  90 03

L2BBC:
        jmp  L2A52                      ; 2BBC  4C 52 2A

L2BBF:
        lda  RW_RECORDS                 ; 2BBF  AD 6F 1E
        cmp  VERB                       ; 2BC2  C5 67
        beq  L2BDB                      ; 2BC4  F0 15
        bcs  L2BCA                      ; 2BC6  B0 02
        bcc  L2BCA                      ; 2BC8  90 00

L2BCA:
        jmp  L2A56                      ; 2BCA  4C 56 2A

L2BCD:
        jsr  NEXT_TOKEN                 ; 2BCD  20 ED 3E
        lda  RW_IS                      ; 2BD0  AD 93 1D
        cmp  VERB                       ; 2BD3  C5 67
        beq  L2BE9                      ; 2BD5  F0 12
        bcs  L2BEC                      ; 2BD7  B0 13
        bcc  L2BEC                      ; 2BD9  90 11

L2BDB:
        jsr  NEXT_TOKEN                 ; 2BDB  20 ED 3E
        lda  RW_ARE                     ; 2BDE  AD CF 1B
        cmp  VERB                       ; 2BE1  C5 67
        beq  L2BE9                      ; 2BE3  F0 04
        bcs  L2BEC                      ; 2BE5  B0 05
        bcc  L2BEC                      ; 2BE7  90 03

L2BE9:
        jsr  NEXT_TOKEN                 ; 2BE9  20 ED 3E

L2BEC:
        lda  RW_STANDARD                ; 2BEC  AD F2 1E
        cmp  VERB                       ; 2BEF  C5 67
        beq  L2C02                      ; 2BF1  F0 0F
        bcs  L2BF7                      ; 2BF3  B0 02
        bcc  L2BF7                      ; 2BF5  90 00

L2BF7:
        lda  RW_OMITTED                 ; 2BF7  AD 02 1E
        cmp  VERB                       ; 2BFA  C5 67
        beq  L2C02                      ; 2BFC  F0 04
        bcs  L2BCA                      ; 2BFE  B0 CA
        bcc  L2BCA                      ; 2C00  90 C8

L2C02:
        jmp  L2AB8                      ; 2C02  4C B8 2A

L2C05:
        lda  SEQ_FCB                    ; 2C05  AD E3 19
        cmp  #$08                       ; 2C08  C9 08
        beq  L2C10                      ; 2C0A  F0 04
        bcs  L2C1E                      ; 2C0C  B0 10
        bcc  L2C1E                      ; 2C0E  90 0E

L2C10:
        lda  #$01                       ; 2C10  A9 01
        cmp  FD_SEEN_VALUE              ; 2C12  CD 15 21
        beq  L2C1E                      ; 2C15  F0 07
        bcs  L2C1B                      ; 2C17  B0 02
        bcc  L2C1B                      ; 2C19  90 00

L2C1B:
        jmp  L2A52                      ; 2C1B  4C 52 2A

L2C1E:
        lda  #$01                       ; 2C1E  A9 01
        cmp  FD_SEEN_LABEL              ; 2C20  CD 16 21
        beq  L2C29                      ; 2C23  F0 04
        bcs  L2C1B                      ; 2C25  B0 F4
        bcc  L2C1B                      ; 2C27  90 F2

L2C29:
        jsr  EXPECT_PERIOD              ; 2C29  20 77 43
        lda  #$09                       ; 2C2C  A9 09
        cmp  VERB                       ; 2C2E  C5 67
        beq  L2C36                      ; 2C30  F0 04
        bcs  L2C1B                      ; 2C32  B0 E7
        bcc  L2C1B                      ; 2C34  90 E5

L2C36:
        lda  #$01                       ; 2C36  A9 01
        sta  IN_FILE_SECTION            ; 2C38  8D BA 35
        lda  PH_ALLOC                   ; 2C3B  AD 10 65
        sta  SEQ_FCB+2                  ; 2C3E  8D E5 19
        lda  PH_ALLOC+1                 ; 2C41  AD 11 65
        sta  SEQ_FCB+3                  ; 2C44  8D E6 19
        jsr  SYN_RECORD                 ; 2C47  20 B7 37

L2C4A:
        lda  REC_SIZE                   ; 2C4A  AD B8 35
        sta  SEQ_FCB_MODE               ; 2C4D  8D E7 19
        lda  D35B9                      ; 2C50  AD B9 35
        sta  SEQ_FCB_MODE+1             ; 2C53  8D E8 19

L2C56:
        lda  #$01                       ; 2C56  A9 01
        cmp  CMP_ABORT                  ; 2C58  CD B3 0E
        beq  L2CCE                      ; 2C5B  F0 71
        bcs  L2C61                      ; 2C5D  B0 02
        bcc  L2C61                      ; 2C5F  90 00

L2C61:
        lda  #$09                       ; 2C61  A9 09
        cmp  VERB                       ; 2C63  C5 67
        beq  L2C6B                      ; 2C65  F0 04
        bcs  L2C92                      ; 2C67  B0 29
        bcc  L2C92                      ; 2C69  90 27

L2C6B:
        lda  SEQ_FCB+2                  ; 2C6B  AD E5 19
        sta  PH_ALLOC                   ; 2C6E  8D 10 65
        lda  SEQ_FCB+3                  ; 2C71  AD E6 19
        sta  PH_ALLOC+1                 ; 2C74  8D 11 65
        jsr  SYN_RECORD                 ; 2C77  20 B7 37
        lda  SEQ_FCB_MODE+1             ; 2C7A  AD E8 19
        cmp  D35B9                      ; 2C7D  CD B9 35
        beq  L2C86                      ; 2C80  F0 04
        bcs  L2C56                      ; 2C82  B0 D2
        bcc  L2C4A                      ; 2C84  90 C4

L2C86:
        lda  SEQ_FCB_MODE               ; 2C86  AD E7 19
        cmp  REC_SIZE                   ; 2C89  CD B8 35
        beq  L2C56                      ; 2C8C  F0 C8
        bcs  L2C56                      ; 2C8E  B0 C6
        bcc  L2C4A                      ; 2C90  90 B8

L2C92:
        rts                             ; 2C92  60

; SYN_DATA_DIVISION: PH_DATA_DIV = the DATA DIVISION line record
SYN_DATA_DIVISION:
        lda  RW_DATA                    ; 2C93  AD 1B 1C
        cmp  VERB                       ; 2C96  C5 67
        beq  L2C9E                      ; 2C98  F0 04
        bcs  L2CAE                      ; 2C9A  B0 12
        bcc  L2CAE                      ; 2C9C  90 10

L2C9E:
        lda  CUR_LINE                   ; 2C9E  AD E8 3E
        sta  PH_DATA_DIV                ; 2CA1  8D 12 65
        lda  D3EE9                      ; 2CA4  AD E9 3E
        sta  PH_DATA_DIV+1              ; 2CA7  8D 13 65
        jsr  EXPECT_DIVISION            ; 2CAA  20 66 43
        rts                             ; 2CAD  60

L2CAE:
        jsr  ERR_MISSING_WORD           ; 2CAE  20 85 43

L2CB1:
        rts                             ; 2CB1  60

; SYN_FILE_SECTION: FD entries; PH_ALLOC moves past each record buffer.
; Relative files: record length at most 254 (**RELATIVE FILE SIZE ERROR).
SYN_FILE_SECTION:
        lda  RW_FILE_FD                 ; 2CB2  AD C8 1C
        cmp  VERB                       ; 2CB5  C5 67
        beq  L2CBD                      ; 2CB7  F0 04
        bcs  L2CB1                      ; 2CB9  B0 F6
        bcc  L2CB1                      ; 2CBB  90 F4

L2CBD:
        jsr  EXPECT_SECTION             ; 2CBD  20 F2 23
        lda  RW_FD                      ; 2CC0  AD BE 1C
        cmp  VERB                       ; 2CC3  C5 67
        beq  L2CCF                      ; 2CC5  F0 08
        bcs  L2CCB                      ; 2CC7  B0 02
        bcc  L2CCB                      ; 2CC9  90 00

L2CCB:
        jsr  DE_INVALID                 ; 2CCB  20 C3 2E

L2CCE:
        rts                             ; 2CCE  60

L2CCF:
        jsr  NEXT_TOKEN                 ; 2CCF  20 ED 3E
        jsr  SYN_FD                     ; 2CD2  20 39 2A
        lda  #$01                       ; 2CD5  A9 01
        cmp  CMP_ABORT                  ; 2CD7  CD B3 0E
        beq  L2CCE                      ; 2CDA  F0 F2
        bcs  L2CE0                      ; 2CDC  B0 02
        bcc  L2CE0                      ; 2CDE  90 00

L2CE0:
        clc                             ; 2CE0  18
        lda  SEQ_FCB_MODE               ; 2CE1  AD E7 19
        adc  PH_ALLOC                   ; 2CE4  6D 10 65
        sta  PH_ALLOC                   ; 2CE7  8D 10 65
        lda  SEQ_FCB_MODE+1             ; 2CEA  AD E8 19
        adc  PH_ALLOC+1                 ; 2CED  6D 11 65
        sta  PH_ALLOC+1                 ; 2CF0  8D 11 65
        lda  PH_ALLOC+1                 ; 2CF3  AD 11 65
        cmp  PH_TAB_PTR+1               ; 2CF6  CD 09 65
        beq  L2CFF                      ; 2CF9  F0 04
        bcs  L2D0B                      ; 2CFB  B0 0E
        bcc  L2D16                      ; 2CFD  90 17

L2CFF:
        lda  PH_ALLOC                   ; 2CFF  AD 10 65
        cmp  PH_TAB_PTR                 ; 2D02  CD 08 65
        beq  L2D0B                      ; 2D05  F0 04
        bcs  L2D0B                      ; 2D07  B0 02
        bcc  L2D16                      ; 2D09  90 0B

L2D0B:
        lda  #$01                       ; 2D0B  A9 01
        sta  PH_ERRORS                  ; 2D0D  8D 0F 65
        lda  #$01                       ; 2D10  A9 01
        sta  CMP_ABORT                  ; 2D12  8D B3 0E

L2D15:
        rts                             ; 2D15  60

L2D16:
        lda  #$4C                       ; 2D16  A9 4C
        cmp  SEQ_FCB_TYPE               ; 2D18  CD ED 19
        beq  L2D21                      ; 2D1B  F0 04
        bcs  L2D45                      ; 2D1D  B0 26
        bcc  L2D45                      ; 2D1F  90 24

L2D21:
        lda  D3604                      ; 2D21  AD 04 36
        cmp  SEQ_FCB_MODE+1             ; 2D24  CD E8 19
        beq  L2D2D                      ; 2D27  F0 04
        bcs  L2D45                      ; 2D29  B0 1A
        bcc  L2D39                      ; 2D2B  90 0C

L2D2D:
        lda  D3603                      ; 2D2D  AD 03 36
        cmp  SEQ_FCB_MODE               ; 2D30  CD E7 19
        beq  L2D45                      ; 2D33  F0 10
        bcs  L2D45                      ; 2D35  B0 0E
        bcc  L2D39                      ; 2D37  90 00

L2D39:
        lda  #<D35E8                    ; 2D39  A9 E8
        sta  PTR1                       ; 2D3B  85 FB
        lda  #>D35E8                    ; 2D3D  A9 35
        sta  PTR1H                      ; 2D3F  85 FC
        jsr  SYN_ERROR                  ; 2D41  20 06 43
        rts                             ; 2D44  60

L2D45:
        jsr  FCB_STORE                  ; 2D45  20 3D 23
        lda  RW_FD                      ; 2D48  AD BE 1C
        cmp  VERB                       ; 2D4B  C5 67
        beq  L2D53                      ; 2D4D  F0 04
        bcs  L2D15                      ; 2D4F  B0 C4
        bcc  L2D15                      ; 2D51  90 C2

L2D53:
        jmp  L2CCF                      ; 2D53  4C CF 2C

; ----------------------------------------------------------------------
;  SYN_DATA_ENTRY: one data description entry (level already read):
;    name|FILLER [USAGE IS INDEX] [OCCURS n TIMES [INDEXED BY i...]]
;    [VALUE IS [+|-] literal | CHR n] [PIC IS picture] .   (any order)
;  The name must be an unused $35 entry (else **DUPLICATE IDENTIFIER).
;  It is stored as {$35, PH_ALLOC, 0} (01 under an FD: {$75, FCB, 0});
;  DE_CHECK validates the combination and adds the size to EF_SIZE.
; ----------------------------------------------------------------------
SYN_DATA_ENTRY:
        ldy  #$00                       ; 2D56  A0 00
        lda  #$00                       ; 2D58  A9 00

L2D5A:
        sta  ENTRY_FRAME,y              ; 2D5A  99 0C 36
        iny                             ; 2D5D  C8
        cpy  #$1A                       ; 2D5E  C0 1A
        bne  L2D5A                      ; 2D60  D0 F8
        ldy  #$00                       ; 2D62  A0 00
        lda  #$00                       ; 2D64  A9 00

L2D66:
        sta  OCC_DESC,y                 ; 2D66  99 ED 41
        iny                             ; 2D69  C8
        cpy  #$0A                       ; 2D6A  C0 0A
        bne  L2D66                      ; 2D6C  D0 F8
        jsr  NEXT_TOKEN                 ; 2D6E  20 ED 3E
        lda  RW_FILLER                  ; 2D71  AD DC 1C
        cmp  VERB                       ; 2D74  C5 67
        beq  L2D7C                      ; 2D76  F0 04
        bcs  L2D7F                      ; 2D78  B0 05
        bcc  L2D7F                      ; 2D7A  90 03

L2D7C:
        jmp  DE_NEXT_CLAUSE             ; 2D7C  4C 10 2E

L2D7F:
        lda  #$0A                       ; 2D7F  A9 0A
        cmp  VERB                       ; 2D81  C5 67
        beq  L2D92                      ; 2D83  F0 0D
        bcs  L2D89                      ; 2D85  B0 02
        bcc  L2D89                      ; 2D87  90 00

L2D89:
        jmp  DE_INVALID                 ; 2D89  4C C3 2E

L2D8C:
        jmp  L2EC7                      ; 2D8C  4C C7 2E

L2D8F:
        jmp  ERR_DUPLICATE              ; 2D8F  4C DD 2E

L2D92:
        jsr  GET_ENTRY                  ; 2D92  20 DA 42
        lda  #$35                       ; 2D95  A9 35
        cmp  ENT                        ; 2D97  CD 8B 40
        beq  L2DA0                      ; 2D9A  F0 04
        bcs  L2D8C                      ; 2D9C  B0 EE
        bcc  L2D8C                      ; 2D9E  90 EC

L2DA0:
        lda  K_WORD_0+1                 ; 2DA0  AD 10 17
        cmp  D408D                      ; 2DA3  CD 8D 40
        beq  L2DAC                      ; 2DA6  F0 04
        bcs  L2D8F                      ; 2DA8  B0 E5
        bcc  L2D8F                      ; 2DAA  90 E3

L2DAC:
        lda  K_WORD_0                   ; 2DAC  AD 0F 17
        cmp  ENT_ADDR                   ; 2DAF  CD 8C 40
        beq  L2DB8                      ; 2DB2  F0 04
        bcs  L2D8F                      ; 2DB4  B0 D9
        bcc  L2D8F                      ; 2DB6  90 D7

L2DB8:
        lda  #$01                       ; 2DB8  A9 01
        cmp  CUR_LEVEL                  ; 2DBA  CD B3 35
        beq  L2DC3                      ; 2DBD  F0 04
        bcs  L2DE2                      ; 2DBF  B0 21
        bcc  L2DE2                      ; 2DC1  90 1F

L2DC3:
        lda  #$01                       ; 2DC3  A9 01
        cmp  IN_FILE_SECTION            ; 2DC5  CD BA 35
        beq  L2DCE                      ; 2DC8  F0 04
        bcs  L2DE2                      ; 2DCA  B0 16
        bcc  L2DE2                      ; 2DCC  90 14

L2DCE:
        lda  FCB_ADDR                   ; 2DCE  AD 7A 42
        sta  ENT_ADDR                   ; 2DD1  8D 8C 40
        lda  D427B                      ; 2DD4  AD 7B 42
        sta  D408D                      ; 2DD7  8D 8D 40
        lda  #$75                       ; 2DDA  A9 75
        sta  ENT                        ; 2DDC  8D 8B 40
        jmp  L2DEE                      ; 2DDF  4C EE 2D

L2DE2:
        lda  PH_ALLOC                   ; 2DE2  AD 10 65
        sta  ENT_ADDR                   ; 2DE5  8D 8C 40
        lda  PH_ALLOC+1                 ; 2DE8  AD 11 65
        sta  D408D                      ; 2DEB  8D 8D 40

L2DEE:
        lda  PTR1                       ; 2DEE  A5 FB
        sta  EF_ENTRY                   ; 2DF0  8D 18 36
        lda  PTR1H                      ; 2DF3  A5 FC
        sta  D3619                      ; 2DF5  8D 19 36
        ldy  #$00                       ; 2DF8  A0 00

L2DFA:
        lda  ENT,y                      ; 2DFA  B9 8B 40
        sta  (PTR1),y                   ; 2DFD  91 FB
        iny                             ; 2DFF  C8
        cpy  #$06                       ; 2E00  C0 06
        bne  L2DFA                      ; 2E02  D0 F6
        lda  ENT_INFO                   ; 2E04  AD 8E 40
        sta  D35E6                      ; 2E07  8D E6 35
        lda  D408F                      ; 2E0A  AD 8F 40
        sta  D35E7                      ; 2E0D  8D E7 35

DE_NEXT_CLAUSE:
        jsr  NEXT_TOKEN                 ; 2E10  20 ED 3E

L2E13:
        lda  #$11                       ; 2E13  A9 11
        cmp  VERB                       ; 2E15  C5 67
        beq  L2E20                      ; 2E17  F0 07
        bcs  L2E1D                      ; 2E19  B0 02
        bcc  L2E1D                      ; 2E1B  90 00

L2E1D:
        jmp  DE_USAGE                   ; 2E1D  4C EB 2E

L2E20:
        jsr  DE_CHECK                   ; 2E20  20 F1 32
        lda  #$01                       ; 2E23  A9 01
        cmp  CMP_ABORT                  ; 2E25  CD B3 0E
        beq  L2E8A                      ; 2E28  F0 60
        bcs  L2E2E                      ; 2E2A  B0 02
        bcc  L2E2E                      ; 2E2C  90 00

L2E2E:
        lda  K_WORD_1+1                 ; 2E2E  AD 12 17
        cmp  D35E7                      ; 2E31  CD E7 35
        beq  L2E3A                      ; 2E34  F0 04
        bcs  L2E8A                      ; 2E36  B0 52
        bcc  L2E8B                      ; 2E38  90 51

L2E3A:
        lda  K_WORD_1                   ; 2E3A  AD 11 17
        cmp  D35E6                      ; 2E3D  CD E6 35
        beq  L2E46                      ; 2E40  F0 04
        bcs  L2E8A                      ; 2E42  B0 46
        bcc  L2E8B                      ; 2E44  90 45

L2E46:
        lda  #$35                       ; 2E46  A9 35
        cmp  ENT                        ; 2E48  CD 8B 40
        beq  L2E51                      ; 2E4B  F0 04
        bcs  L2E7F                      ; 2E4D  B0 30
        bcc  L2E7F                      ; 2E4F  90 2E

L2E51:
        lda  #$01                       ; 2E51  A9 01
        cmp  EF_PIC                     ; 2E53  CD 0F 36
        beq  L2E5C                      ; 2E56  F0 04
        bcs  L2E7F                      ; 2E58  B0 25
        bcc  L2E7F                      ; 2E5A  90 23

L2E5C:
        lda  #$D3                       ; 2E5C  A9 D3
        cmp  PIC_ENT                    ; 2E5E  CD 91 40
        beq  L2E67                      ; 2E61  F0 04
        bcs  L2E7F                      ; 2E63  B0 1A
        bcc  L2E7F                      ; 2E65  90 18

L2E67:
        lda  D35E5                      ; 2E67  AD E5 35
        cmp  D4093                      ; 2E6A  CD 93 40
        beq  L2E73                      ; 2E6D  F0 04
        bcs  L2E7F                      ; 2E6F  B0 0E
        bcc  L2E7F                      ; 2E71  90 0C

L2E73:
        lda  D35E4                      ; 2E73  AD E4 35
        cmp  D4092                      ; 2E76  CD 92 40
        beq  L2E8A                      ; 2E79  F0 0F
        bcs  L2E7F                      ; 2E7B  B0 02
        bcc  L2E7F                      ; 2E7D  90 00

L2E7F:
        lda  #<D35D0                    ; 2E7F  A9 D0
        sta  PTR1                       ; 2E81  85 FB
        lda  #>D35D0                    ; 2E83  A9 35
        sta  PTR1H                      ; 2E85  85 FC
        jsr  SYN_ERROR                  ; 2E87  20 06 43

L2E8A:
        rts                             ; 2E8A  60

L2E8B:
        lda  #$35                       ; 2E8B  A9 35
        cmp  ENT                        ; 2E8D  CD 8B 40
        beq  L2E96                      ; 2E90  F0 04
        bcs  L2EB7                      ; 2E92  B0 23
        bcc  L2EB7                      ; 2E94  90 21

L2E96:
        lda  #$B5                       ; 2E96  A9 B5
        cmp  PIC_ENT                    ; 2E98  CD 91 40
        beq  L2EA1                      ; 2E9B  F0 04
        bcs  L2EB7                      ; 2E9D  B0 18
        bcc  L2EB7                      ; 2E9F  90 16

L2EA1:
        lda  D4095                      ; 2EA1  AD 95 40
        cmp  #$01                       ; 2EA4  C9 01
        beq  L2EB7                      ; 2EA6  F0 0F
        bcs  L2EAC                      ; 2EA8  B0 02
        bcc  L2EAC                      ; 2EAA  90 00

L2EAC:
        lda  D4094                      ; 2EAC  AD 94 40
        cmp  #$00                       ; 2EAF  C9 00
        beq  L2E8A                      ; 2EB1  F0 D7
        bcs  L2EB7                      ; 2EB3  B0 02
        bcc  L2EB7                      ; 2EB5  90 00

L2EB7:
        lda  #<D35BB                    ; 2EB7  A9 BB
        sta  PTR1                       ; 2EB9  85 FB
        lda  #>D35BB                    ; 2EBB  A9 35
        sta  PTR1H                      ; 2EBD  85 FC
        jsr  SYN_ERROR                  ; 2EBF  20 06 43
        rts                             ; 2EC2  60

DE_INVALID:
        jsr  ERR_INVALID                ; 2EC3  20 8E 23

L2EC6:
        rts                             ; 2EC6  60

L2EC7:
        lda  #$25                       ; 2EC7  A9 25
        cmp  ENT                        ; 2EC9  CD 8B 40
        beq  ERR_DUPLICATE              ; 2ECC  F0 0F
        bcs  DE_INVALID                 ; 2ECE  B0 F3
        bcc  L2ED2                      ; 2ED0  90 00

L2ED2:
        lda  #$95                       ; 2ED2  A9 95
        cmp  ENT                        ; 2ED4  CD 8B 40
        beq  ERR_DUPLICATE              ; 2ED7  F0 04
        bcs  ERR_DUPLICATE              ; 2ED9  B0 02
        bcc  DE_INVALID                 ; 2EDB  90 E6

ERR_DUPLICATE:
        lda  #<D3744                    ; 2EDD  A9 44
        sta  PTR1                       ; 2EDF  85 FB
        lda  #>D3744                    ; 2EE1  A9 37
        sta  PTR1H                      ; 2EE3  85 FC
        jsr  SYN_ERROR                  ; 2EE5  20 06 43
        jmp  L2EC6                      ; 2EE8  4C C6 2E

; DE_USAGE: USAGE IS INDEX -> type $95, info 0, size 6
DE_USAGE:
        lda  RW_USAGE                   ; 2EEB  AD 34 1F
        cmp  VERB                       ; 2EEE  C5 67
        beq  L2EF6                      ; 2EF0  F0 04
        bcs  L2F12                      ; 2EF2  B0 1E
        bcc  L2F12                      ; 2EF4  90 1C

L2EF6:
        jsr  NEXT_TOKEN                 ; 2EF6  20 ED 3E
        lda  RW_IS                      ; 2EF9  AD 93 1D
        cmp  VERB                       ; 2EFC  C5 67
        beq  L2F04                      ; 2EFE  F0 04
        bcs  L2F07                      ; 2F00  B0 05
        bcc  L2F07                      ; 2F02  90 03

L2F04:
        jsr  NEXT_TOKEN                 ; 2F04  20 ED 3E

L2F07:
        lda  RW_INDEX                   ; 2F07  AD 51 1D
        cmp  VERB                       ; 2F0A  C5 67
        beq  L2F1D                      ; 2F0C  F0 0F
        bcs  L2F2B                      ; 2F0E  B0 1B
        bcc  L2F2B                      ; 2F10  90 19

L2F12:
        lda  RW_INDEX                   ; 2F12  AD 51 1D
        cmp  VERB                       ; 2F15  C5 67
        beq  L2F1D                      ; 2F17  F0 04
        bcs  DE_OCCURS                  ; 2F19  B0 13
        bcc  DE_OCCURS                  ; 2F1B  90 11

L2F1D:
        inc  EF_INDEX                   ; 2F1D  EE 10 36
        lda  #$01                       ; 2F20  A9 01
        cmp  EF_INDEX                   ; 2F22  CD 10 36
        beq  L2F57                      ; 2F25  F0 30
        bcs  L2F2B                      ; 2F27  B0 02
        bcc  L2F2B                      ; 2F29  90 00

L2F2B:
        jmp  DE_INVALID                 ; 2F2B  4C C3 2E

; DE_OCCURS: OCCURS n [TIMES]: n = numeric literal, no fraction, max 4
; digits, not 0.  Allocates a 10-byte descriptor below the table:
;   +0 base address   +2 enclosing descriptor (0)   +4 n as 4 ASCII digits
;   +8 element size (filled in later)
; INDEXED BY: each name must be unused; ALLOC_INDEX gives it 6 bytes
; (FF..) below the table and it becomes {$85, cell, descriptor}.
DE_OCCURS:
        lda  RW_OCCURS                  ; 2F2E  AD F6 1D
        cmp  VERB                       ; 2F31  C5 67
        beq  L2F3C                      ; 2F33  F0 07
        bcs  L2F39                      ; 2F35  B0 02
        bcc  L2F39                      ; 2F37  90 00

L2F39:
        jmp  DE_VALUE                   ; 2F39  4C 0B 31

L2F3C:
        inc  EF_OCCURS                  ; 2F3C  EE 12 36
        lda  #$01                       ; 2F3F  A9 01
        cmp  EF_OCCURS                  ; 2F41  CD 12 36
        beq  L2F4A                      ; 2F44  F0 04
        bcs  L2F2B                      ; 2F46  B0 E3
        bcc  L2F2B                      ; 2F48  90 E1

L2F4A:
        jsr  NEXT_TOKEN                 ; 2F4A  20 ED 3E
        lda  #$0A                       ; 2F4D  A9 0A
        cmp  VERB                       ; 2F4F  C5 67
        beq  L2F8D                      ; 2F51  F0 3A
        bcs  L2F2B                      ; 2F53  B0 D6
        bcc  L2F2B                      ; 2F55  90 D4

L2F57:
        lda  EF_ENTRY                   ; 2F57  AD 18 36
        sta  PTR1                       ; 2F5A  85 FB
        lda  D3619                      ; 2F5C  AD 19 36
        sta  PTR1H                      ; 2F5F  85 FC
        ldy  #$00                       ; 2F61  A0 00

L2F63:
        lda  (PTR1),y                   ; 2F63  B1 FB
        sta  ENT,y                      ; 2F65  99 8B 40
        iny                             ; 2F68  C8
        cpy  #$06                       ; 2F69  C0 06
        bne  L2F63                      ; 2F6B  D0 F6
        lda  K_WORD_0                   ; 2F6D  AD 0F 17
        sta  ENT_INFO                   ; 2F70  8D 8E 40
        lda  K_WORD_0+1                 ; 2F73  AD 10 17
        sta  D408F                      ; 2F76  8D 8F 40
        lda  #$95                       ; 2F79  A9 95
        sta  ENT                        ; 2F7B  8D 8B 40
        ldy  #$00                       ; 2F7E  A0 00

L2F80:
        lda  ENT,y                      ; 2F80  B9 8B 40
        sta  (PTR1),y                   ; 2F83  91 FB
        iny                             ; 2F85  C8
        cpy  #$06                       ; 2F86  C0 06
        bne  L2F80                      ; 2F88  D0 F6
        jmp  DE_NEXT_CLAUSE             ; 2F8A  4C 10 2E

L2F8D:
        jsr  GET_ENTRY                  ; 2F8D  20 DA 42
        lda  #$13                       ; 2F90  A9 13
        cmp  ENT                        ; 2F92  CD 8B 40
        beq  L2F9B                      ; 2F95  F0 04
        bcs  L2F2B                      ; 2F97  B0 92
        bcc  L2F2B                      ; 2F99  90 90

L2F9B:
        lda  D408D                      ; 2F9B  AD 8D 40
        cmp  #$00                       ; 2F9E  C9 00
        beq  L2FA6                      ; 2FA0  F0 04
        bcs  L2F2B                      ; 2FA2  B0 87
        bcc  L2F2B                      ; 2FA4  90 85

L2FA6:
        lda  ENT_INFO                   ; 2FA6  AD 8E 40
        sta  RESULT                     ; 2FA9  85 28
        lda  #$04                       ; 2FAB  A9 04
        cmp  RESULT                     ; 2FAD  C5 28
        beq  L2FB5                      ; 2FAF  F0 04
        bcs  L2FB5                      ; 2FB1  B0 02
        bcc  L3010                      ; 2FB3  90 5B

L2FB5:
        clc                             ; 2FB5  18
        lda  #$04                       ; 2FB6  A9 04
        adc  PTR1                       ; 2FB8  65 FB
        sta  PTR1                       ; 2FBA  85 FB
        bcc  L2FC0                      ; 2FBC  90 02
        inc  PTR1H                      ; 2FBE  E6 FC

L2FC0:
        lda  #<D4149                    ; 2FC0  A9 49
        sta  PTR2                       ; 2FC2  85 FD
        lda  #>D4149                    ; 2FC4  A9 41
        sta  PTR2H                      ; 2FC6  85 FE
        jsr  RJUST_DIGITS               ; 2FC8  20 14 1A
        ldy  #$00                       ; 2FCB  A0 00

L2FCD:
        lda  D414B,y                    ; 2FCD  B9 4B 41
        sta  D41F1,y                    ; 2FD0  99 F1 41
        iny                             ; 2FD3  C8
        cpy  #$04                       ; 2FD4  C0 04
        bne  L2FCD                      ; 2FD6  D0 F5
        lda  #<D41F1                    ; 2FD8  A9 F1
        sta  PTR1                       ; 2FDA  85 FB
        lda  #>D41F1                    ; 2FDC  A9 41
        sta  PTR1H                      ; 2FDE  85 FC
        lda  #<D41FA                    ; 2FE0  A9 FA
        sta  PTR2                       ; 2FE2  85 FD
        lda  #>D41FA                    ; 2FE4  A9 41
        sta  PTR2H                      ; 2FE6  85 FE
        lda  #$02                       ; 2FE8  A9 02
        sta  TMP2A                      ; 2FEA  85 2A
        jsr  PACK_BCD                   ; 2FEC  20 61 1A
        lda  #<D41F9                    ; 2FEF  A9 F9
        sta  PTR1                       ; 2FF1  85 FB
        lda  #>D41F9                    ; 2FF3  A9 41
        sta  PTR1H                      ; 2FF5  85 FC
        jsr  BCD_TO_BIN                 ; 2FF7  20 0A 08
        lda  K_WORD_0+1                 ; 2FFA  AD 10 17
        cmp  PTR2H                      ; 2FFD  C5 FE
        beq  L3005                      ; 2FFF  F0 04
        bcs  L3013                      ; 3001  B0 10
        bcc  L3013                      ; 3003  90 0E

L3005:
        lda  K_WORD_0                   ; 3005  AD 0F 17
        cmp  PTR2                       ; 3008  C5 FD
        beq  L3010                      ; 300A  F0 04
        bcs  L3013                      ; 300C  B0 05
        bcc  L3013                      ; 300E  90 03

L3010:
        jmp  DE_INVALID                 ; 3010  4C C3 2E

L3013:
        lda  PTR2                       ; 3013  A5 FD
        sta  D41F5                      ; 3015  8D F5 41
        lda  PTR2H                      ; 3018  A5 FE
        sta  D41F6                      ; 301A  8D F6 41
        sec                             ; 301D  38
        lda  PH_TAB_PTR                 ; 301E  AD 08 65
        sbc  #$0A                       ; 3021  E9 0A
        sta  PH_TAB_PTR                 ; 3023  8D 08 65
        bcs  L302B                      ; 3026  B0 03
        dec  PH_TAB_PTR+1               ; 3028  CE 09 65

L302B:
        lda  PH_TAB_PTR                 ; 302B  AD 08 65
        sta  EF_DESC                    ; 302E  8D 16 36
        lda  PH_TAB_PTR+1               ; 3031  AD 09 65
        sta  D3617                      ; 3034  8D 17 36
        ldy  #$00                       ; 3037  A0 00

L3039:
        lda  OCC_DESC,y                 ; 3039  B9 ED 41
        sta  EF_OCC_COPY,y              ; 303C  99 1C 36
        iny                             ; 303F  C8
        cpy  #$0A                       ; 3040  C0 0A
        bne  L3039                      ; 3042  D0 F5
        jsr  NEXT_TOKEN                 ; 3044  20 ED 3E
        lda  RW_TIMES                   ; 3047  AD 29 1F
        cmp  VERB                       ; 304A  C5 67
        beq  L3052                      ; 304C  F0 04
        bcs  L3055                      ; 304E  B0 05
        bcc  L3055                      ; 3050  90 03

L3052:
        jsr  NEXT_TOKEN                 ; 3052  20 ED 3E

L3055:
        lda  RW_INDEXED                 ; 3055  AD 58 1D
        cmp  VERB                       ; 3058  C5 67
        beq  L3063                      ; 305A  F0 07
        bcs  L3060                      ; 305C  B0 02
        bcc  L3060                      ; 305E  90 00

L3060:
        jmp  L2E13                      ; 3060  4C 13 2E

L3063:
        jsr  NEXT_TOKEN                 ; 3063  20 ED 3E
        lda  RW_BY                      ; 3066  AD F0 1B
        cmp  VERB                       ; 3069  C5 67
        beq  L3071                      ; 306B  F0 04
        bcs  L3074                      ; 306D  B0 05
        bcc  L3074                      ; 306F  90 03

L3071:
        jsr  NEXT_TOKEN                 ; 3071  20 ED 3E

L3074:
        lda  #$0A                       ; 3074  A9 0A
        cmp  VERB                       ; 3076  C5 67
        beq  L3081                      ; 3078  F0 07
        bcs  L307E                      ; 307A  B0 02
        bcc  L307E                      ; 307C  90 00

L307E:
        jmp  DE_INVALID                 ; 307E  4C C3 2E

L3081:
        jsr  GET_ENTRY                  ; 3081  20 DA 42
        lda  #$35                       ; 3084  A9 35
        cmp  ENT                        ; 3086  CD 8B 40
        beq  L308F                      ; 3089  F0 04
        bcs  L30A7                      ; 308B  B0 1A
        bcc  L30A7                      ; 308D  90 18

L308F:
        lda  K_WORD_0+1                 ; 308F  AD 10 17
        cmp  D408D                      ; 3092  CD 8D 40
        beq  L309B                      ; 3095  F0 04
        bcs  L30A7                      ; 3097  B0 0E
        bcc  L30A7                      ; 3099  90 0C

L309B:
        lda  K_WORD_0                   ; 309B  AD 0F 17
        cmp  ENT_ADDR                   ; 309E  CD 8C 40
        beq  L30AA                      ; 30A1  F0 07
        bcs  L30A7                      ; 30A3  B0 02
        bcc  L30A7                      ; 30A5  90 00

L30A7:
        jmp  L2EC7                      ; 30A7  4C C7 2E

L30AA:
        jsr  ALLOC_INDEX                ; 30AA  20 DA 30
        lda  EF_DESC                    ; 30AD  AD 16 36
        sta  ENT_INFO                   ; 30B0  8D 8E 40
        lda  D3617                      ; 30B3  AD 17 36
        sta  D408F                      ; 30B6  8D 8F 40
        lda  #$85                       ; 30B9  A9 85
        sta  ENT                        ; 30BB  8D 8B 40
        ldy  #$00                       ; 30BE  A0 00

L30C0:
        lda  ENT,y                      ; 30C0  B9 8B 40
        sta  (PTR1),y                   ; 30C3  91 FB
        iny                             ; 30C5  C8
        cpy  #$06                       ; 30C6  C0 06
        bne  L30C0                      ; 30C8  D0 F6
        jsr  NEXT_TOKEN                 ; 30CA  20 ED 3E
        lda  #$0A                       ; 30CD  A9 0A
        cmp  VERB                       ; 30CF  C5 67
        beq  L3081                      ; 30D1  F0 AE
        bcs  L30D7                      ; 30D3  B0 02
        bcc  L30D7                      ; 30D5  90 00

L30D7:
        jmp  L2E13                      ; 30D7  4C 13 2E

ALLOC_INDEX:
        sec                             ; 30DA  38
        lda  PH_TAB_PTR                 ; 30DB  AD 08 65
        sbc  #$06                       ; 30DE  E9 06
        sta  PH_TAB_PTR                 ; 30E0  8D 08 65
        bcs  L30E8                      ; 30E3  B0 03
        dec  PH_TAB_PTR+1               ; 30E5  CE 09 65

L30E8:
        lda  PH_TAB_PTR                 ; 30E8  AD 08 65
        sta  ENT_ADDR                   ; 30EB  8D 8C 40
        lda  PH_TAB_PTR+1               ; 30EE  AD 09 65
        sta  D408D                      ; 30F1  8D 8D 40
        lda  PH_TAB_PTR                 ; 30F4  AD 08 65
        sta  PTR2                       ; 30F7  85 FD
        lda  PH_TAB_PTR+1               ; 30F9  AD 09 65
        sta  PTR2H                      ; 30FC  85 FE
        ldy  #$00                       ; 30FE  A0 00
        lda  K_FF                       ; 3100  AD A6 0F

L3103:
        sta  (PTR2),y                   ; 3103  91 FD
        iny                             ; 3105  C8
        cpy  #$06                       ; 3106  C0 06
        bne  L3103                      ; 3108  D0 F9
        rts                             ; 310A  60

; DE_VALUE: VALUE IS [+|-] literal, or VALUE CHR n.  Not allowed in the
; FILE SECTION.  A long alphanumeric literal may continue as several
; $03 literals (flag 0/2/3), total at most 120 characters.
DE_VALUE:
        lda  RW_VALUE                   ; 310B  AD 3B 1F
        cmp  VERB                       ; 310E  C5 67
        beq  L3119                      ; 3110  F0 07
        bcs  L3116                      ; 3112  B0 02
        bcc  L3116                      ; 3114  90 00

L3116:
        jmp  DE_PIC                     ; 3116  4C 63 32

L3119:
        lda  #$00                       ; 3119  A9 00
        sta  VAL_SIGN                   ; 311B  8D AC 35
        lda  #$00                       ; 311E  A9 00
        sta  VAL_CHR                    ; 3120  8D AD 35
        inc  EF_VALUE                   ; 3123  EE 0E 36
        lda  #$01                       ; 3126  A9 01
        cmp  EF_VALUE                   ; 3128  CD 0E 36
        beq  L3131                      ; 312B  F0 04
        bcs  L316D                      ; 312D  B0 3E
        bcc  L316D                      ; 312F  90 3C

L3131:
        lda  #$01                       ; 3131  A9 01
        cmp  IN_FILE_SECTION            ; 3133  CD BA 35
        beq  L316D                      ; 3136  F0 35
        bcs  L313C                      ; 3138  B0 02
        bcc  L313C                      ; 313A  90 00

L313C:
        jsr  NEXT_TOKEN                 ; 313C  20 ED 3E
        lda  RW_IS                      ; 313F  AD 93 1D
        cmp  VERB                       ; 3142  C5 67
        beq  L314A                      ; 3144  F0 04
        bcs  L314D                      ; 3146  B0 05
        bcc  L314D                      ; 3148  90 03

L314A:
        jsr  NEXT_TOKEN                 ; 314A  20 ED 3E

L314D:
        lda  #$0A                       ; 314D  A9 0A
        cmp  VERB                       ; 314F  C5 67
        beq  L3180                      ; 3151  F0 2D
        bcs  L3157                      ; 3153  B0 02
        bcc  L3157                      ; 3155  90 00

L3157:
        lda  K_PLUS                     ; 3157  AD 96 0F
        cmp  VERB                       ; 315A  C5 67
        beq  L3170                      ; 315C  F0 12
        bcs  L3162                      ; 315E  B0 02
        bcc  L3162                      ; 3160  90 00

L3162:
        lda  K_MINUS                    ; 3162  AD 97 0F
        cmp  VERB                       ; 3165  C5 67
        beq  L3170                      ; 3167  F0 07
        bcs  L316D                      ; 3169  B0 02
        bcc  L316D                      ; 316B  90 00

L316D:
        jmp  DE_INVALID                 ; 316D  4C C3 2E

L3170:
        inc  VAL_SIGN                   ; 3170  EE AC 35
        jsr  NEXT_TOKEN                 ; 3173  20 ED 3E
        lda  #$0A                       ; 3176  A9 0A
        cmp  VERB                       ; 3178  C5 67
        beq  L3180                      ; 317A  F0 04
        bcs  L316D                      ; 317C  B0 EF
        bcc  L316D                      ; 317E  90 ED

L3180:
        jsr  GET_ENTRY                  ; 3180  20 DA 42
        lda  ENT                        ; 3183  AD 8B 40
        sta  RESULT                     ; 3186  85 28
        lda  #$0F                       ; 3188  A9 0F
        and  RESULT                     ; 318A  25 28
        sta  RESULT                     ; 318C  85 28
        clc                             ; 318E  18
        lda  RESULT                     ; 318F  A5 28
        adc  PTR1                       ; 3191  65 FB
        sta  PTR1                       ; 3193  85 FB
        bcc  L3199                      ; 3195  90 02
        inc  PTR1H                      ; 3197  E6 FC

L3199:
        ldy  #$00                       ; 3199  A0 00

L319B:
        lda  D3608,y                    ; 319B  B9 08 36
        cmp  (PTR1),y                   ; 319E  D1 FB
        beq  L31A6                      ; 31A0  F0 04
        bcs  L31BB                      ; 31A2  B0 17
        bcc  L31BB                      ; 31A4  90 15

L31A6:
        iny                             ; 31A6  C8
        cpy  #$04                       ; 31A7  C0 04
        bne  L319B                      ; 31A9  D0 F0
        beq  L31AD                      ; 31AB  F0 00

L31AD:
        inc  VAL_CHR                    ; 31AD  EE AD 35
        lda  #$01                       ; 31B0  A9 01
        cmp  VAL_CHR                    ; 31B2  CD AD 35
        beq  L314A                      ; 31B5  F0 93
        bcs  L316D                      ; 31B7  B0 B4
        bcc  L316D                      ; 31B9  90 B2

L31BB:
        lda  ENT                        ; 31BB  AD 8B 40
        sta  VAL_TYPE                   ; 31BE  8D AE 35
        lda  #$03                       ; 31C1  A9 03
        cmp  ENT                        ; 31C3  CD 8B 40
        beq  L31F0                      ; 31C6  F0 28
        bcs  L31CC                      ; 31C8  B0 02
        bcc  L31CC                      ; 31CA  90 00

L31CC:
        lda  #$13                       ; 31CC  A9 13
        cmp  ENT                        ; 31CE  CD 8B 40
        beq  L31D7                      ; 31D1  F0 04
        bcs  L316D                      ; 31D3  B0 98
        bcc  L316D                      ; 31D5  90 96

L31D7:
        lda  ENT_ADDR                   ; 31D7  AD 8C 40
        sta  VAL_INT                    ; 31DA  8D AF 35
        lda  D408D                      ; 31DD  AD 8D 40
        sta  VAL_FRAC                   ; 31E0  8D B0 35
        lda  PTR1                       ; 31E3  A5 FB
        sta  VAL_PTR                    ; 31E5  8D B1 35
        lda  PTR1H                      ; 31E8  A5 FC
        sta  D35B2                      ; 31EA  8D B2 35
        jmp  DE_NEXT_CLAUSE             ; 31ED  4C 10 2E

L31F0:
        lda  #$01                       ; 31F0  A9 01
        cmp  VAL_SIGN                   ; 31F2  CD AC 35
        beq  L3217                      ; 31F5  F0 20
        bcs  L31FB                      ; 31F7  B0 02
        bcc  L31FB                      ; 31F9  90 00

L31FB:
        lda  D408D                      ; 31FB  AD 8D 40
        sta  D4098                      ; 31FE  8D 98 40
        lda  ENT_ADDR                   ; 3201  AD 8C 40
        cmp  #$01                       ; 3204  C9 01
        beq  L3255                      ; 3206  F0 4D
        bcs  L320C                      ; 3208  B0 02
        bcc  L320C                      ; 320A  90 00

L320C:
        lda  ENT_ADDR                   ; 320C  AD 8C 40
        cmp  #$00                       ; 320F  C9 00
        beq  L321A                      ; 3211  F0 07
        bcs  L3217                      ; 3213  B0 02
        bcc  L3217                      ; 3215  90 00

L3217:
        jmp  DE_INVALID                 ; 3217  4C C3 2E

L321A:
        jsr  NEXT_TOKEN                 ; 321A  20 ED 3E
        lda  #$0A                       ; 321D  A9 0A
        cmp  VERB                       ; 321F  C5 67
        beq  L3227                      ; 3221  F0 04
        bcs  L3217                      ; 3223  B0 F2
        bcc  L3217                      ; 3225  90 F0

L3227:
        jsr  GET_ENTRY                  ; 3227  20 DA 42
        lda  #$03                       ; 322A  A9 03
        cmp  ENT                        ; 322C  CD 8B 40
        beq  L3235                      ; 322F  F0 04
        bcs  L3217                      ; 3231  B0 E4
        bcc  L3217                      ; 3233  90 E2

L3235:
        clc                             ; 3235  18
        lda  D408D                      ; 3236  AD 8D 40
        adc  D4098                      ; 3239  6D 98 40
        sta  D4098                      ; 323C  8D 98 40
        lda  D4098                      ; 323F  AD 98 40
        cmp  #$78                       ; 3242  C9 78
        beq  L324A                      ; 3244  F0 04
        bcs  L3217                      ; 3246  B0 CF
        bcc  L324A                      ; 3248  90 00

L324A:
        lda  ENT_ADDR                   ; 324A  AD 8C 40
        cmp  #$03                       ; 324D  C9 03
        beq  L3255                      ; 324F  F0 04
        bcs  L3258                      ; 3251  B0 05
        bcc  L3258                      ; 3253  90 03

L3255:
        jmp  DE_NEXT_CLAUSE             ; 3255  4C 10 2E

L3258:
        lda  ENT_ADDR                   ; 3258  AD 8C 40
        cmp  #$02                       ; 325B  C9 02
        beq  L321A                      ; 325D  F0 BB
        bcs  L3217                      ; 325F  B0 B6
        bcc  L3217                      ; 3261  90 B4

; DE_PIC: PIC IS <picture entry>; C5 (edited) pictures are checked.
; The 5-byte PIC entry header is copied to PIC_ENT.
DE_PIC:
        lda  RW_PIC                     ; 3263  AD 34 1E
        cmp  VERB                       ; 3266  C5 67
        beq  L3271                      ; 3268  F0 07
        bcs  L326E                      ; 326A  B0 02
        bcc  L326E                      ; 326C  90 00

L326E:
        jmp  DE_INVALID                 ; 326E  4C C3 2E

L3271:
        inc  EF_PIC                     ; 3271  EE 0F 36
        lda  EF_PIC                     ; 3274  AD 0F 36
        cmp  #$01                       ; 3277  C9 01
        beq  L327F                      ; 3279  F0 04
        bcs  L326E                      ; 327B  B0 F1
        bcc  L326E                      ; 327D  90 EF

L327F:
        jsr  NEXT_TOKEN                 ; 327F  20 ED 3E
        lda  RW_IS                      ; 3282  AD 93 1D
        cmp  VERB                       ; 3285  C5 67
        beq  L328D                      ; 3287  F0 04
        bcs  L3290                      ; 3289  B0 05
        bcc  L3290                      ; 328B  90 03

L328D:
        jsr  NEXT_TOKEN                 ; 328D  20 ED 3E

L3290:
        lda  #$0A                       ; 3290  A9 0A
        cmp  VERB                       ; 3292  C5 67
        beq  L329A                      ; 3294  F0 04
        bcs  L326E                      ; 3296  B0 D6
        bcc  L326E                      ; 3298  90 D4

L329A:
        jsr  GET_ENTRY                  ; 329A  20 DA 42
        lda  PTR1                       ; 329D  A5 FB
        sta  CUR_PIC                    ; 329F  8D B4 35
        lda  PTR1H                      ; 32A2  A5 FC
        sta  D35B5                      ; 32A4  8D B5 35
        lda  #$A4                       ; 32A7  A9 A4
        cmp  ENT                        ; 32A9  CD 8B 40
        beq  L32D8                      ; 32AC  F0 2A
        bcs  L326E                      ; 32AE  B0 BE
        bcc  L32B2                      ; 32B0  90 00

L32B2:
        lda  #$E3                       ; 32B2  A9 E3
        cmp  ENT                        ; 32B4  CD 8B 40
        beq  L32D8                      ; 32B7  F0 1F
        bcs  L32BD                      ; 32B9  B0 02
        bcc  L326E                      ; 32BB  90 B1

L32BD:
        lda  #$C5                       ; 32BD  A9 C5
        cmp  ENT                        ; 32BF  CD 8B 40
        beq  L32C8                      ; 32C2  F0 04
        bcs  L32D8                      ; 32C4  B0 12
        bcc  L32D8                      ; 32C6  90 10

L32C8:
        jsr  PIC_EDIT_CHECK             ; 32C8  20 C1 4C
        lda  #$00                       ; 32CB  A9 00
        cmp  RESULT                     ; 32CD  C5 28
        beq  L32D5                      ; 32CF  F0 04
        bcs  L32D8                      ; 32D1  B0 05
        bcc  L32D8                      ; 32D3  90 03

L32D5:
        jmp  DE_INVALID                 ; 32D5  4C C3 2E

L32D8:
        lda  CUR_PIC                    ; 32D8  AD B4 35
        sta  PTR1                       ; 32DB  85 FB
        lda  D35B5                      ; 32DD  AD B5 35
        sta  PTR1H                      ; 32E0  85 FC
        ldy  #$00                       ; 32E2  A0 00

L32E4:
        lda  (PTR1),y                   ; 32E4  B1 FB
        sta  PIC_ENT,y                  ; 32E6  99 91 40
        iny                             ; 32E9  C8
        cpy  #$05                       ; 32EA  C0 05
        bne  L32E4                      ; 32EC  D0 F6
        jmp  DE_NEXT_CLAUSE             ; 32EE  4C 10 2E

; ----------------------------------------------------------------------
;  DE_CHECK: validate an entry and add its size to EF_SIZE.
;    FILLER: needs PIC, no VALUE, not at level 77.
;    VALUE needs PIC and no OCCURS/INDEX.  OCCURS not allowed at 01/77.
;    VALUE CHR n: n <= 255, PIC X.  Numeric VALUE: PIC $B5, sign only if
;    PIC is signed, digits must fit.  Alphanumeric VALUE: not with $B5;
;    $C5 needs exactly the picture size, others at most the size.
;    INDEX items: no PIC/OCCURS, size 6.
;    Elementary: entry+3 = PIC entry; size = PIC size (byte for B5/C5,
;    word otherwise).
;  Also checks FILE STATUS (PIC XX) and RELATIVE KEY (unsigned integer
;  $B5) items marked during SELECT.
; ----------------------------------------------------------------------
DE_CHECK:
        lda  K_WORD_0+1                 ; 32F1  AD 10 17
        cmp  D3619                      ; 32F4  CD 19 36
        beq  L32FD                      ; 32F7  F0 04
        bcs  L332A                      ; 32F9  B0 2F
        bcc  L332A                      ; 32FB  90 2D

L32FD:
        lda  K_WORD_0                   ; 32FD  AD 0F 17
        cmp  EF_ENTRY                   ; 3300  CD 18 36
        beq  L3309                      ; 3303  F0 04
        bcs  L332A                      ; 3305  B0 23
        bcc  L332A                      ; 3307  90 21

L3309:
        lda  #$01                       ; 3309  A9 01
        cmp  EF_PIC                     ; 330B  CD 0F 36
        beq  L3314                      ; 330E  F0 04
        bcs  L3359                      ; 3310  B0 47
        bcc  L3359                      ; 3312  90 45

L3314:
        lda  #$77                       ; 3314  A9 77
        cmp  CUR_LEVEL                  ; 3316  CD B3 35
        beq  L3359                      ; 3319  F0 3E
        bcs  L331F                      ; 331B  B0 02
        bcc  L331F                      ; 331D  90 00

L331F:
        lda  #$01                       ; 331F  A9 01
        cmp  EF_VALUE                   ; 3321  CD 0E 36
        beq  L3359                      ; 3324  F0 33
        bcs  L332A                      ; 3326  B0 02
        bcc  L332A                      ; 3328  90 00

L332A:
        lda  #$01                       ; 332A  A9 01
        cmp  EF_VALUE                   ; 332C  CD 0E 36
        beq  L3338                      ; 332F  F0 07
        bcs  L3335                      ; 3331  B0 02
        bcc  L3335                      ; 3333  90 00

L3335:
        jmp  L346B                      ; 3335  4C 6B 34

L3338:
        lda  #$01                       ; 3338  A9 01
        cmp  EF_PIC                     ; 333A  CD 0F 36
        beq  L3343                      ; 333D  F0 04
        bcs  L3359                      ; 333F  B0 18
        bcc  L3359                      ; 3341  90 16

L3343:
        lda  #$01                       ; 3343  A9 01
        cmp  EF_OCCURS                  ; 3345  CD 12 36
        beq  L3359                      ; 3348  F0 0F
        bcs  L334E                      ; 334A  B0 02
        bcc  L334E                      ; 334C  90 00

L334E:
        lda  #$01                       ; 334E  A9 01
        cmp  EF_INDEX                   ; 3350  CD 10 36
        beq  L3359                      ; 3353  F0 04
        bcs  L335D                      ; 3355  B0 06
        bcc  L335D                      ; 3357  90 04

L3359:
        jsr  ERR_INVALID                ; 3359  20 8E 23
        rts                             ; 335C  60

L335D:
        lda  #$01                       ; 335D  A9 01
        cmp  VAL_CHR                    ; 335F  CD AD 35
        beq  L3368                      ; 3362  F0 04
        bcs  L33DE                      ; 3364  B0 78
        bcc  L33DE                      ; 3366  90 76

L3368:
        lda  #$13                       ; 3368  A9 13
        cmp  VAL_TYPE                   ; 336A  CD AE 35
        beq  L3373                      ; 336D  F0 04
        bcs  L3359                      ; 336F  B0 E8
        bcc  L3359                      ; 3371  90 E6

L3373:
        lda  #$01                       ; 3373  A9 01
        cmp  VAL_SIGN                   ; 3375  CD AC 35
        beq  L3359                      ; 3378  F0 DF
        bcs  L337E                      ; 337A  B0 02
        bcc  L337E                      ; 337C  90 00

L337E:
        lda  #$00                       ; 337E  A9 00
        cmp  VAL_FRAC                   ; 3380  CD B0 35
        beq  L3389                      ; 3383  F0 04
        bcs  L3359                      ; 3385  B0 D2
        bcc  L3359                      ; 3387  90 D0

L3389:
        lda  #$03                       ; 3389  A9 03
        cmp  VAL_INT                    ; 338B  CD AF 35
        beq  L3394                      ; 338E  F0 04
        bcs  L33B8                      ; 3390  B0 26
        bcc  L3359                      ; 3392  90 C5

L3394:
        lda  VAL_PTR                    ; 3394  AD B1 35
        sta  PTR1                       ; 3397  85 FB
        lda  D35B2                      ; 3399  AD B2 35
        sta  PTR1H                      ; 339C  85 FC
        inc  PTR1                       ; 339E  E6 FB
        bne  L33A4                      ; 33A0  D0 02
        inc  PTR1H                      ; 33A2  E6 FC

L33A4:
        ldy  #$00                       ; 33A4  A0 00

L33A6:
        lda  D3605,y                    ; 33A6  B9 05 36
        cmp  (PTR1),y                   ; 33A9  D1 FB
        beq  L33B1                      ; 33AB  F0 04
        bcs  L33B8                      ; 33AD  B0 09
        bcc  L3359                      ; 33AF  90 A8

L33B1:
        iny                             ; 33B1  C8
        cpy  #$03                       ; 33B2  C0 03
        bne  L33A6                      ; 33B4  D0 F0
        beq  L33B8                      ; 33B6  F0 00

L33B8:
        lda  #$D3                       ; 33B8  A9 D3
        cmp  PIC_ENT                    ; 33BA  CD 91 40
        beq  L33C3                      ; 33BD  F0 04
        bcs  L3359                      ; 33BF  B0 98
        bcc  L3359                      ; 33C1  90 96

L33C3:
        lda  K_WORD_1+1                 ; 33C3  AD 12 17
        cmp  D4093                      ; 33C6  CD 93 40
        beq  L33CF                      ; 33C9  F0 04
        bcs  L33DB                      ; 33CB  B0 0E
        bcc  L33DB                      ; 33CD  90 0C

L33CF:
        lda  K_WORD_1                   ; 33CF  AD 11 17
        cmp  D4092                      ; 33D2  CD 92 40
        beq  L3417                      ; 33D5  F0 40
        bcs  L33DB                      ; 33D7  B0 02
        bcc  L33DB                      ; 33D9  90 00

L33DB:
        jmp  L3359                      ; 33DB  4C 59 33

L33DE:
        lda  #$13                       ; 33DE  A9 13
        cmp  VAL_TYPE                   ; 33E0  CD AE 35
        beq  L33E9                      ; 33E3  F0 04
        bcs  L341A                      ; 33E5  B0 33
        bcc  L341A                      ; 33E7  90 31

L33E9:
        lda  #$01                       ; 33E9  A9 01
        cmp  VAL_SIGN                   ; 33EB  CD AC 35
        beq  L33F4                      ; 33EE  F0 04
        bcs  L33FF                      ; 33F0  B0 0D
        bcc  L33FF                      ; 33F2  90 0B

L33F4:
        lda  D4095                      ; 33F4  AD 95 40
        cmp  #$01                       ; 33F7  C9 01
        beq  L33FF                      ; 33F9  F0 04
        bcs  L33DB                      ; 33FB  B0 DE
        bcc  L33DB                      ; 33FD  90 DC

L33FF:
        lda  VAL_INT                    ; 33FF  AD AF 35
        cmp  D4093                      ; 3402  CD 93 40
        beq  L340B                      ; 3405  F0 04
        bcs  L343C                      ; 3407  B0 33
        bcc  L340B                      ; 3409  90 00

L340B:
        lda  VAL_FRAC                   ; 340B  AD B0 35
        cmp  D4094                      ; 340E  CD 94 40
        beq  L3417                      ; 3411  F0 04
        bcs  L343C                      ; 3413  B0 27
        bcc  L3417                      ; 3415  90 00

L3417:
        jmp  L346B                      ; 3417  4C 6B 34

L341A:
        lda  #$B5                       ; 341A  A9 B5
        cmp  PIC_ENT                    ; 341C  CD 91 40
        beq  L343C                      ; 341F  F0 1B
        bcs  L3425                      ; 3421  B0 02
        bcc  L3425                      ; 3423  90 00

L3425:
        lda  #$C5                       ; 3425  A9 C5
        cmp  PIC_ENT                    ; 3427  CD 91 40
        beq  L3430                      ; 342A  F0 04
        bcs  L343F                      ; 342C  B0 11
        bcc  L343F                      ; 342E  90 0F

L3430:
        lda  D4098                      ; 3430  AD 98 40
        cmp  D4092                      ; 3433  CD 92 40
        beq  L346B                      ; 3436  F0 33
        bcs  L343C                      ; 3438  B0 02
        bcc  L346B                      ; 343A  90 2F

L343C:
        jmp  L3359                      ; 343C  4C 59 33

L343F:
        lda  K_WORD_0                   ; 343F  AD 0F 17
        sta  PTR2                       ; 3442  85 FD
        lda  K_WORD_0+1                 ; 3444  AD 10 17
        sta  PTR2H                      ; 3447  85 FE
        clc                             ; 3449  18
        lda  D4098                      ; 344A  AD 98 40
        adc  PTR2                       ; 344D  65 FD
        sta  PTR2                       ; 344F  85 FD
        bcc  L3455                      ; 3451  90 02
        inc  PTR2H                      ; 3453  E6 FE

L3455:
        lda  PTR2H                      ; 3455  A5 FE
        cmp  D4093                      ; 3457  CD 93 40
        beq  L3460                      ; 345A  F0 04
        bcs  L343C                      ; 345C  B0 DE
        bcc  L346B                      ; 345E  90 0B

L3460:
        lda  PTR2                       ; 3460  A5 FD
        cmp  D4092                      ; 3462  CD 92 40
        beq  L346B                      ; 3465  F0 04
        bcs  L343C                      ; 3467  B0 D3
        bcc  L346B                      ; 3469  90 00

L346B:
        lda  #$01                       ; 346B  A9 01
        cmp  EF_OCCURS                  ; 346D  CD 12 36
        beq  L3476                      ; 3470  F0 04
        bcs  L348C                      ; 3472  B0 18
        bcc  L348C                      ; 3474  90 16

L3476:
        lda  #$01                       ; 3476  A9 01
        cmp  CUR_LEVEL                  ; 3478  CD B3 35
        beq  L343C                      ; 347B  F0 BF
        bcs  L3481                      ; 347D  B0 02
        bcc  L3481                      ; 347F  90 00

L3481:
        lda  #$77                       ; 3481  A9 77
        cmp  CUR_LEVEL                  ; 3483  CD B3 35
        beq  L343C                      ; 3486  F0 B4
        bcs  L348C                      ; 3488  B0 02
        bcc  L348C                      ; 348A  90 00

L348C:
        lda  #$01                       ; 348C  A9 01
        cmp  EF_INDEX                   ; 348E  CD 10 36
        beq  L3497                      ; 3491  F0 04
        bcs  L34C5                      ; 3493  B0 30
        bcc  L34C5                      ; 3495  90 2E

L3497:
        lda  #$01                       ; 3497  A9 01
        cmp  EF_PIC                     ; 3499  CD 0F 36
        beq  L343C                      ; 349C  F0 9E
        bcs  L34A2                      ; 349E  B0 02
        bcc  L34A2                      ; 34A0  90 00

L34A2:
        lda  #$01                       ; 34A2  A9 01
        cmp  EF_OCCURS                  ; 34A4  CD 12 36
        beq  L343C                      ; 34A7  F0 93
        bcs  L34AD                      ; 34A9  B0 02
        bcc  L34AD                      ; 34AB  90 00

L34AD:
        lda  K_WORD_0                   ; 34AD  AD 0F 17
        sta  PTR1                       ; 34B0  85 FB
        lda  K_WORD_0+1                 ; 34B2  AD 10 17
        sta  PTR1H                      ; 34B5  85 FC
        clc                             ; 34B7  18
        lda  #$06                       ; 34B8  A9 06
        adc  PTR1                       ; 34BA  65 FB
        sta  PTR1                       ; 34BC  85 FB
        bcc  L34C2                      ; 34BE  90 02
        inc  PTR1H                      ; 34C0  E6 FC

L34C2:
        jmp  L3550                      ; 34C2  4C 50 35

L34C5:
        lda  #$01                       ; 34C5  A9 01
        cmp  EF_PIC                     ; 34C7  CD 0F 36
        beq  L34D1                      ; 34CA  F0 05
        bcs  L34D0                      ; 34CC  B0 02
        bcc  L34D0                      ; 34CE  90 00

L34D0:
        rts                             ; 34D0  60

L34D1:
        lda  K_WORD_0+1                 ; 34D1  AD 10 17
        cmp  D3619                      ; 34D4  CD 19 36
        beq  L34DD                      ; 34D7  F0 04
        bcs  L34E9                      ; 34D9  B0 0E
        bcc  L34E9                      ; 34DB  90 0C

L34DD:
        lda  K_WORD_0                   ; 34DD  AD 0F 17
        cmp  EF_ENTRY                   ; 34E0  CD 18 36
        beq  L3517                      ; 34E3  F0 32
        bcs  L34E9                      ; 34E5  B0 02
        bcc  L34E9                      ; 34E7  90 00

L34E9:
        lda  EF_ENTRY                   ; 34E9  AD 18 36
        sta  PTR1                       ; 34EC  85 FB
        lda  D3619                      ; 34EE  AD 19 36
        sta  PTR1H                      ; 34F1  85 FC
        ldy  #$00                       ; 34F3  A0 00

L34F5:
        lda  (PTR1),y                   ; 34F5  B1 FB
        sta  ENT,y                      ; 34F7  99 8B 40
        iny                             ; 34FA  C8
        cpy  #$06                       ; 34FB  C0 06
        bne  L34F5                      ; 34FD  D0 F6
        lda  CUR_PIC                    ; 34FF  AD B4 35
        sta  ENT_INFO                   ; 3502  8D 8E 40
        lda  D35B5                      ; 3505  AD B5 35
        sta  D408F                      ; 3508  8D 8F 40
        ldy  #$00                       ; 350B  A0 00

L350D:
        lda  ENT,y                      ; 350D  B9 8B 40
        sta  (PTR1),y                   ; 3510  91 FB
        iny                             ; 3512  C8
        cpy  #$06                       ; 3513  C0 06
        bne  L350D                      ; 3515  D0 F6

L3517:
        lda  #$B5                       ; 3517  A9 B5
        cmp  PIC_ENT                    ; 3519  CD 91 40
        beq  L352D                      ; 351C  F0 0F
        bcs  L3522                      ; 351E  B0 02
        bcc  L3522                      ; 3520  90 00

L3522:
        lda  #$C5                       ; 3522  A9 C5
        cmp  PIC_ENT                    ; 3524  CD 91 40
        beq  L352D                      ; 3527  F0 04
        bcs  L3546                      ; 3529  B0 1B
        bcc  L3546                      ; 352B  90 19

L352D:
        lda  K_WORD_0                   ; 352D  AD 0F 17
        sta  PTR1                       ; 3530  85 FB
        lda  K_WORD_0+1                 ; 3532  AD 10 17
        sta  PTR1H                      ; 3535  85 FC
        clc                             ; 3537  18
        lda  D4092                      ; 3538  AD 92 40
        adc  PTR1                       ; 353B  65 FB
        sta  PTR1                       ; 353D  85 FB
        bcc  L3543                      ; 353F  90 02
        inc  PTR1H                      ; 3541  E6 FC

L3543:
        jmp  L3550                      ; 3543  4C 50 35

L3546:
        lda  D4092                      ; 3546  AD 92 40
        sta  PTR1                       ; 3549  85 FB
        lda  D4093                      ; 354B  AD 93 40
        sta  PTR1H                      ; 354E  85 FC

L3550:
        clc                             ; 3550  18
        lda  PTR1                       ; 3551  A5 FB
        adc  EF_SIZE                    ; 3553  6D 14 36
        sta  EF_SIZE                    ; 3556  8D 14 36
        lda  PTR1H                      ; 3559  A5 FC
        adc  D3615                      ; 355B  6D 15 36
        sta  D3615                      ; 355E  8D 15 36
        rts                             ; 3561  60

; LVL_INIT: clear LVL_STACK; frame i gets level number i
LVL_INIT:
        lda  #$00                       ; 3562  A9 00
        sta  RESULT                     ; 3564  85 28
        lda  #<LVL_STACK                ; 3566  A9 26
        sta  PTR2                       ; 3568  85 FD
        lda  #>LVL_STACK                ; 356A  A9 36
        sta  PTR2H                      ; 356C  85 FE

L356E:
        ldy  #$00                       ; 356E  A0 00
        lda  #$00                       ; 3570  A9 00

L3572:
        sta  (PTR2),y                   ; 3572  91 FD
        iny                             ; 3574  C8
        cpy  #$1A                       ; 3575  C0 1A
        bne  L3572                      ; 3577  D0 F9
        ldy  #$00                       ; 3579  A0 00

L357B:
        lda  a:RESULT,y                 ; 357B  B9 28 00
        sta  (PTR2),y                   ; 357E  91 FD
        iny                             ; 3580  C8
        cpy  #$01                       ; 3581  C0 01
        bne  L357B                      ; 3583  D0 F6
        lda  PTR2                       ; 3585  A5 FD
        sta  LVL_TOP                    ; 3587  8D B6 35
        lda  PTR2H                      ; 358A  A5 FE
        sta  D35B7                      ; 358C  8D B7 35
        clc                             ; 358F  18
        lda  #$1A                       ; 3590  A9 1A
        adc  PTR2                       ; 3592  65 FD
        sta  PTR2                       ; 3594  85 FD
        bcc  L359A                      ; 3596  90 02
        inc  PTR2H                      ; 3598  E6 FE

L359A:
        inc  RESULT                     ; 359A  E6 28
        lda  #$0B                       ; 359C  A9 0B
        cmp  RESULT                     ; 359E  C5 28
        beq  L35A6                      ; 35A0  F0 04
        bcs  L356E                      ; 35A2  B0 CA
        bcc  L356E                      ; 35A4  90 C8

L35A6:
        lda  #$01                       ; 35A6  A9 01
        sta  D3627                      ; 35A8  8D 27 36
        rts                             ; 35AB  60
VAL_SIGN:
        .byte $C8                       ; 35AC
VAL_CHR:
        .byte $C0                       ; 35AD
VAL_TYPE:
        .byte $01                       ; 35AE
VAL_INT:
        .byte $D0                       ; 35AF
VAL_FRAC:
        .byte $F0                       ; 35B0
VAL_PTR:
        .byte $00                       ; 35B1
D35B2:
        .byte $00                       ; 35B2
CUR_LEVEL:
        .byte $A0                       ; 35B3
CUR_PIC:
        .byte $00                       ; 35B4
D35B5:
        .byte $00                       ; 35B5
LVL_TOP:
        .byte $00                       ; 35B6
D35B7:
        .byte $00                       ; 35B7
REC_SIZE:
        .byte $00                       ; 35B8
D35B9:
        .byte $00                       ; 35B9
IN_FILE_SECTION:
        .byte $C8                       ; 35BA
D35BB:
        .byte "**RELATIVE KEY E"        ; 35BB
        .byte $52,$52,$4F,$52,$0D       ; 35CB
D35D0:
        .byte "**FILE STATUS ER"        ; 35D0
        .byte $52,$4F,$52,$0D           ; 35E0
D35E4:
        .byte $02                       ; 35E4
D35E5:
        .byte $00                       ; 35E5
D35E6:
        .byte $00                       ; 35E6
D35E7:
        .byte $00                       ; 35E7
D35E8:
        .byte "**RELATIVE FILE "        ; 35E8
        .byte $53,$49,$5A,$45,$20,$45,$52,$52,$4F,$52,$0D; 35F8
D3603:
        .byte $FE                       ; 3603
D3604:
        .byte $00                       ; 3604
D3605:
        .byte $32,$35,$35               ; 3605
D3608:
        .byte $03,$43,$48,$52           ; 3608
ENTRY_FRAME:
        .byte $A9                       ; 360C
D360D:
        .byte $04                       ; 360D
EF_VALUE:
        .byte $CD                       ; 360E
EF_PIC:
        .byte $37                       ; 360F
EF_INDEX:
        .byte $20,$F0                   ; 3610
EF_OCCURS:
        .byte $04,$B0                   ; 3612
EF_SIZE:
        .byte $00                       ; 3614
D3615:
        .byte $00                       ; 3615
EF_DESC:
        .byte $00                       ; 3616
D3617:
        .byte $00                       ; 3617
EF_ENTRY:
        .byte $00                       ; 3618
D3619:
        .byte $00,$00,$00               ; 3619
EF_OCC_COPY:
        .byte $FC,$A0,$00,$B9,$3D,$20,$D1,$FB,$F0,$04; 361C
LVL_STACK:
        .byte $B0                       ; 3626
D3627:
        .byte $09,$90,$07,$C8,$C0,$01,$D0,$F0,$F0,$28,$A5,$FB,$D0,$02,$C6,$FC; 3627
        .byte $C6,$FB,$18,$A5,$28,$65,$FB,$85,$FB; 3637
D3640:
        .byte $90,$02,$E6,$FC,$E6,$FB,$D0,$02,$E6,$FC,$18,$AD,$E6,$1F,$65,$FB; 3640
        .byte $85,$FB,$90,$02,$E6,$FC,$4C,$82,$35,$A5,$FB,$D0,$02,$C6,$FC,$C6; 3650
        .byte $FB,$A9,$01,$85,$28,$60,$A5,$FD,$8D,$F7,$36,$A5,$FE,$8D,$F8,$36; 3660
        .byte $A9,$07,$85,$28,$A0,$00,$B9,$28,$00,$91,$FD,$C8,$C0,$01,$D0,$F6; 3670
        .byte $18,$A9,$06,$65,$FD,$85,$FD,$90,$02,$E6,$FE,$A9,$10,$85,$28,$A0; 3680
        .byte $00,$B9,$28,$00,$D1,$FD,$F0,$04,$B0,$50,$90,$4E,$C8,$C0,$01,$D0; 3690
        .byte $F0,$F0,$00,$18,$A9,$02,$65,$FD,$85,$FD,$90,$02,$E6,$FE,$A0,$00; 36A0
        .byte $B1,$FD,$99,$F9,$36,$C8,$C0,$02,$D0,$F6,$AD,$F9,$36,$85,$FD,$AD; 36B0
        .byte $FA,$36,$85,$FE,$AD,$F6,$36,$C5,$FE,$F0,$04,$B0,$0D,$90,$0B,$AD; 36C0
        .byte $F5,$36,$C5,$FD,$F0,$14,$B0,$02,$90,$00,$A9,$35,$85,$28,$A0,$00; 36D0
        .byte $B9,$28,$00,$91,$FD,$C8,$C0,$01,$D0,$F6,$AD,$F7,$36,$85,$FD,$AD; 36E0
        .byte $F8,$36,$85,$FE,$60,$00,$00,$00,$00,$00,$00,$30,$42,$53,$20,$32; 36F0
        .byte $7E,$44,$30,$55,$42,$53,$31,$32,$8E,$20,$20,$20,$20,$20,$71,$31; 3700
        .byte $30,$30,$0C,$00,$A9,$02,$8D,$0E,$65,$A0,$00,$A9,$30,$99,$D8,$20; 3710
        .byte $C8,$C0,$06,$D0,$F8,$AD,$18,$65,$8D,$A1,$16,$AD,$19,$65,$8D,$A2; 3720
        .byte $16,$AD,$A1,$16,$8D,$16,$17,$AD,$A2,$16,$8D,$17,$17,$AD,$A1,$16; 3730
        .byte $85,$FB,$AD,$A2           ; 3740
D3744:
        .byte "**DUPLICATE IDEN"        ; 3744
        .byte "TIFIER"                  ; 3754
D375A:
        .byte $B0                       ; 375A
D375B:
        .byte $03                       ; 375B
D375C:
        .byte $90                       ; 375C
D375D:
        .byte $01                       ; 375D
D375E:
        .byte $60                       ; 375E
D375F:
        .byte $A0                       ; 375F
D3760:
        .byte $04                       ; 3760
D3761:
        .byte $A2                       ; 3761
D3762:
        .byte $00                       ; 3762
D3763:
        .byte $00                       ; 3763
D3764:
        .byte $00                       ; 3764
D3765:
        .byte $00                       ; 3765
D3766:
        .byte $00                       ; 3766
D3767:
        .byte $00                       ; 3767
D3768:
        .byte $00                       ; 3768
D3769:
        .byte $00                       ; 3769
D376A:
        .byte $50,$69,$31,$29,$0F,$09,$30,$99,$D8,$20; 376A
D3774:
        .byte $00                       ; 3774
D3775:
        .byte $00                       ; 3775
D3776:
        .byte $00                       ; 3776
D3777:
        .byte $00                       ; 3777
D3778:
        .byte $B9                       ; 3778
D3779:
        .byte $D8,$20,$49,$50,$69       ; 3779
D377E:
        .byte $30,$29                   ; 377E
D3780:
        .byte $00                       ; 3780
D3781:
        .byte $00                       ; 3781
D3782:
        .byte $00                       ; 3782
D3783:
        .byte $00,$00,$00,$00,$00,$EE,$D8,$A9,$D8,$85,$FB,$A9,$20,$85,$FC; 3783
LEVEL_TABLE:
        .byte $30,$32,$02,$30,$33,$03,$30,$34,$04,$30,$35,$05,$30,$36,$06,$30; 3792
        .byte $37,$07,$30,$38,$08,$30,$39,$09,$31,$30,$0A; 37A2
D37AD:
        .byte $00                       ; 37AD
D37AE:
        .byte $00                       ; 37AE
D37AF:
        .byte $00                       ; 37AF
D37B0:
        .byte $00                       ; 37B0
D37B1:
        .byte $00                       ; 37B1
D37B2:
        .byte $00                       ; 37B2
D37B3:
        .byte $00                       ; 37B3
D37B4:
        .byte $00                       ; 37B4
D37B5:
        .byte $00                       ; 37B5
D37B6:
        .byte $00                       ; 37B6

; ----------------------------------------------------------------------
;  SYN_RECORD: an 01 entry and all its subordinate entries (levels
;  02-10, read through LEVEL_TABLE), using LVL_STACK to close groups.
;  When a group closes its size is the sum of its children and is stored
;  in entry+3; OCCURS multiplies the element size (OCCURS_SIZE).
;  Items under an OCCURS become $55 with a 4-byte cell {offset in
;  element, descriptor} below the table.  Out: REC_SIZE; PH_ALLOC moves
;  past the record.
; ----------------------------------------------------------------------
SYN_RECORD:
        jsr  LVL_INIT                   ; 37B7  20 62 35
        lda  #$01                       ; 37BA  A9 01
        sta  CUR_LEVEL                  ; 37BC  8D B3 35

L37BF:
        jsr  SYN_DATA_ENTRY             ; 37BF  20 56 2D
        lda  #$01                       ; 37C2  A9 01
        cmp  CMP_ABORT                  ; 37C4  CD B3 0E
        beq  L37CD                      ; 37C7  F0 04
        bcs  L37CE                      ; 37C9  B0 03
        bcc  L37CE                      ; 37CB  90 01

L37CD:
        rts                             ; 37CD  60

L37CE:
        jsr  LVL_PUSH                   ; 37CE  20 34 39
        lda  #$01                       ; 37D1  A9 01
        cmp  CMP_ABORT                  ; 37D3  CD B3 0E
        beq  L37CD                      ; 37D6  F0 F5
        bcs  L37DC                      ; 37D8  B0 02
        bcc  L37DC                      ; 37DA  90 00

L37DC:
        jsr  NEXT_TOKEN                 ; 37DC  20 ED 3E
        lda  #$0A                       ; 37DF  A9 0A
        cmp  VERB                       ; 37E1  C5 67
        beq  L37E9                      ; 37E3  F0 04
        bcs  L380D                      ; 37E5  B0 26
        bcc  L380D                      ; 37E7  90 24

L37E9:
        jsr  GET_ENTRY                  ; 37E9  20 DA 42
        lda  #$13                       ; 37EC  A9 13
        cmp  ENT                        ; 37EE  CD 8B 40
        beq  L37F7                      ; 37F1  F0 04
        bcs  L380D                      ; 37F3  B0 18
        bcc  L380D                      ; 37F5  90 16

L37F7:
        lda  ENT_ADDR                   ; 37F7  AD 8C 40
        cmp  #$02                       ; 37FA  C9 02
        beq  L3802                      ; 37FC  F0 04
        bcs  L380D                      ; 37FE  B0 0D
        bcc  L380D                      ; 3800  90 0B

L3802:
        lda  ENT_INFO                   ; 3802  AD 8E 40
        cmp  #$02                       ; 3805  C9 02
        beq  L3810                      ; 3807  F0 07
        bcs  L380D                      ; 3809  B0 02
        bcc  L380D                      ; 380B  90 00

L380D:
        jmp  L3863                      ; 380D  4C 63 38

L3810:
        clc                             ; 3810  18
        lda  #$04                       ; 3811  A9 04
        adc  PTR1                       ; 3813  65 FB
        sta  PTR1                       ; 3815  85 FB
        bcc  L381B                      ; 3817  90 02
        inc  PTR1H                      ; 3819  E6 FC

L381B:
        lda  #<LEVEL_TABLE              ; 381B  A9 92
        sta  PTR2                       ; 381D  85 FD
        lda  #>LEVEL_TABLE              ; 381F  A9 37
        sta  PTR2H                      ; 3821  85 FE
        lda  #$09                       ; 3823  A9 09
        sta  RESULT                     ; 3825  85 28

L3827:
        ldy  #$00                       ; 3827  A0 00

L3829:
        lda  (PTR2),y                   ; 3829  B1 FD
        cmp  (PTR1),y                   ; 382B  D1 FB
        beq  L3833                      ; 382D  F0 04
        bcs  L3854                      ; 382F  B0 23
        bcc  L3854                      ; 3831  90 21

L3833:
        iny                             ; 3833  C8
        cpy  #$02                       ; 3834  C0 02
        bne  L3829                      ; 3836  D0 F1
        beq  L383A                      ; 3838  F0 00

L383A:
        clc                             ; 383A  18
        lda  #$02                       ; 383B  A9 02
        adc  PTR2                       ; 383D  65 FD
        sta  PTR2                       ; 383F  85 FD
        bcc  L3845                      ; 3841  90 02
        inc  PTR2H                      ; 3843  E6 FE

L3845:
        ldy  #$00                       ; 3845  A0 00

L3847:
        lda  (PTR2),y                   ; 3847  B1 FD
        sta  CUR_LEVEL,y                ; 3849  99 B3 35
        iny                             ; 384C  C8
        cpy  #$01                       ; 384D  C0 01
        bne  L3847                      ; 384F  D0 F6
        jmp  L37BF                      ; 3851  4C BF 37

L3854:
        clc                             ; 3854  18
        lda  #$03                       ; 3855  A9 03
        adc  PTR2                       ; 3857  65 FD
        sta  PTR2                       ; 3859  85 FD
        bcc  L385F                      ; 385B  90 02
        inc  PTR2H                      ; 385D  E6 FE

L385F:
        dec  RESULT                     ; 385F  C6 28
        bne  L3827                      ; 3861  D0 C4

L3863:
        lda  #$00                       ; 3863  A9 00
        sta  CUR_LEVEL                  ; 3865  8D B3 35
        jsr  LVL_PUSH                   ; 3868  20 34 39
        ldy  #$00                       ; 386B  A0 00

L386D:
        lda  D3640,y                    ; 386D  B9 40 36
        sta  D3778,y                    ; 3870  99 78 37
        iny                             ; 3873  C8
        cpy  #$1A                       ; 3874  C0 1A
        bne  L386D                      ; 3876  D0 F5
        clc                             ; 3878  18
        lda  D3780                      ; 3879  AD 80 37
        adc  PH_ALLOC                   ; 387C  6D 10 65
        sta  PH_ALLOC                   ; 387F  8D 10 65
        lda  D3781                      ; 3882  AD 81 37
        adc  PH_ALLOC+1                 ; 3885  6D 11 65
        sta  PH_ALLOC+1                 ; 3888  8D 11 65
        lda  D3780                      ; 388B  AD 80 37
        sta  REC_SIZE                   ; 388E  8D B8 35
        lda  D3781                      ; 3891  AD 81 37
        sta  D35B9                      ; 3894  8D B9 35
        rts                             ; 3897  60

; OCCURS_SIZE: element size -> descriptor+8, size = element * n
OCCURS_SIZE:
        lda  #$01                       ; 3898  A9 01
        cmp  D3760                      ; 389A  CD 60 37
        beq  L38A4                      ; 389D  F0 05
        bcs  L38A3                      ; 389F  B0 02
        bcc  L38A3                      ; 38A1  90 00

L38A3:
        rts                             ; 38A3  60

L38A4:
        lda  D3762                      ; 38A4  AD 62 37
        sta  PTR1                       ; 38A7  85 FB
        lda  D3763                      ; 38A9  AD 63 37
        sta  PTR1H                      ; 38AC  85 FC
        ldy  #$00                       ; 38AE  A0 00

L38B0:
        lda  D376A,y                    ; 38B0  B9 6A 37
        sta  OCC_DESC,y                 ; 38B3  99 ED 41
        iny                             ; 38B6  C8
        cpy  #$0A                       ; 38B7  C0 0A
        bne  L38B0                      ; 38B9  D0 F5
        lda  D41F5                      ; 38BB  AD F5 41
        sta  D37AD                      ; 38BE  8D AD 37
        lda  D41F6                      ; 38C1  AD F6 41
        sta  D37AE                      ; 38C4  8D AE 37
        lda  PTR1                       ; 38C7  A5 FB
        sta  D41F5                      ; 38C9  8D F5 41
        lda  PTR1H                      ; 38CC  A5 FC
        sta  D41F6                      ; 38CE  8D F6 41
        ldy  #$00                       ; 38D1  A0 00

L38D3:
        lda  OCC_DESC,y                 ; 38D3  B9 ED 41
        sta  D376A,y                    ; 38D6  99 6A 37
        iny                             ; 38D9  C8
        cpy  #$0A                       ; 38DA  C0 0A
        bne  L38D3                      ; 38DC  D0 F5
        lda  K_WORD_0                   ; 38DE  AD 0F 17
        sta  PTR2                       ; 38E1  85 FD
        lda  K_WORD_0+1                 ; 38E3  AD 10 17
        sta  PTR2H                      ; 38E6  85 FE

L38E8:
        clc                             ; 38E8  18
        lda  PTR1                       ; 38E9  A5 FB
        adc  PTR2                       ; 38EB  65 FD
        sta  PTR2                       ; 38ED  85 FD
        lda  PTR1H                      ; 38EF  A5 FC
        adc  PTR2H                      ; 38F1  65 FE
        sta  PTR2H                      ; 38F3  85 FE
        lda  PTR1H                      ; 38F5  A5 FC
        cmp  PTR2H                      ; 38F7  C5 FE
        beq  L38FF                      ; 38F9  F0 04
        bcs  ERR_MEMORY                 ; 38FB  B0 2C
        bcc  L3909                      ; 38FD  90 0A

L38FF:
        lda  PTR1                       ; 38FF  A5 FB
        cmp  PTR2                       ; 3901  C5 FD
        beq  L3909                      ; 3903  F0 04
        bcs  ERR_MEMORY                 ; 3905  B0 22
        bcc  L3909                      ; 3907  90 00

L3909:
        lda  D37AD                      ; 3909  AD AD 37
        bne  L3911                      ; 390C  D0 03
        dec  D37AE                      ; 390E  CE AE 37

L3911:
        dec  D37AD                      ; 3911  CE AD 37
        lda  D37AD                      ; 3914  AD AD 37
        bne  L38E8                      ; 3917  D0 CF
        lda  D37AE                      ; 3919  AD AE 37
        bne  L38E8                      ; 391C  D0 CA
        lda  PTR2                       ; 391E  A5 FD
        sta  D3762                      ; 3920  8D 62 37
        lda  PTR2H                      ; 3923  A5 FE
        sta  D3763                      ; 3925  8D 63 37
        rts                             ; 3928  60

; ERR_MEMORY: PH_ERRORS = 1, CMP_ABORT = 1
ERR_MEMORY:
        lda  #$01                       ; 3929  A9 01
        sta  PH_ERRORS                  ; 392B  8D 0F 65
        lda  #$01                       ; 392E  A9 01
        sta  CMP_ABORT                  ; 3930  8D B3 0E
        rts                             ; 3933  60

LVL_PUSH:
        lda  LVL_TOP                    ; 3934  AD B6 35
        sta  PTR1                       ; 3937  85 FB
        lda  D35B7                      ; 3939  AD B7 35
        sta  PTR1H                      ; 393C  85 FC
        lda  CUR_LEVEL                  ; 393E  AD B3 35
        sta  ENTRY_FRAME                ; 3941  8D 0C 36
        lda  #$01                       ; 3944  A9 01
        sta  D360D                      ; 3946  8D 0D 36
        lda  #$00                       ; 3949  A9 00
        sta  RESULT                     ; 394B  85 28

L394D:
        ldy  #$00                       ; 394D  A0 00

L394F:
        lda  (PTR1),y                   ; 394F  B1 FB
        sta  D375A,y                    ; 3951  99 5A 37
        iny                             ; 3954  C8
        cpy  #$1A                       ; 3955  C0 1A
        bne  L394F                      ; 3957  D0 F6
        lda  PTR1                       ; 3959  A5 FB
        sta  D3774                      ; 395B  8D 74 37
        lda  PTR1H                      ; 395E  A5 FC
        sta  D3775                      ; 3960  8D 75 37
        lda  #$00                       ; 3963  A9 00
        cmp  D375B                      ; 3965  CD 5B 37
        beq  L396E                      ; 3968  F0 04
        bcs  L3994                      ; 396A  B0 28
        bcc  L3994                      ; 396C  90 26

L396E:
        lda  ENTRY_FRAME                ; 396E  AD 0C 36
        cmp  D375A                      ; 3971  CD 5A 37
        beq  L397A                      ; 3974  F0 04
        bcs  L3986                      ; 3976  B0 0E
        bcc  L3986                      ; 3978  90 0C

L397A:
        ldy  #$00                       ; 397A  A0 00

L397C:
        lda  ENTRY_FRAME,y              ; 397C  B9 0C 36
        sta  (PTR1),y                   ; 397F  91 FB
        iny                             ; 3981  C8
        cpy  #$1A                       ; 3982  C0 1A
        bne  L397C                      ; 3984  D0 F6

L3986:
        sec                             ; 3986  38
        lda  PTR1                       ; 3987  A5 FB
        sbc  #$1A                       ; 3989  E9 1A
        sta  PTR1                       ; 398B  85 FB
        bcs  L3991                      ; 398D  B0 02
        dec  PTR1H                      ; 398F  C6 FC

L3991:
        jmp  L394D                      ; 3991  4C 4D 39

L3994:
        lda  ENTRY_FRAME                ; 3994  AD 0C 36
        cmp  D375A                      ; 3997  CD 5A 37
        beq  L39A3                      ; 399A  F0 07
        bcs  L39A6                      ; 399C  B0 08
        bcc  L39A0                      ; 399E  90 00

L39A0:
        jmp  L3A03                      ; 39A0  4C 03 3A

L39A3:
        jmp  L39F3                      ; 39A3  4C F3 39

L39A6:
        lda  #$01                       ; 39A6  A9 01
        sta  D3761                      ; 39A8  8D 61 37
        ldy  #$00                       ; 39AB  A0 00

L39AD:
        lda  D375A,y                    ; 39AD  B9 5A 37
        sta  (PTR1),y                   ; 39B0  91 FB
        iny                             ; 39B2  C8
        cpy  #$1A                       ; 39B3  C0 1A
        bne  L39AD                      ; 39B5  D0 F6
        lda  #$01                       ; 39B7  A9 01
        cmp  D375C                      ; 39B9  CD 5C 37
        beq  L39D8                      ; 39BC  F0 1A
        bcs  L39C2                      ; 39BE  B0 02
        bcc  L39C2                      ; 39C0  90 00

L39C2:
        lda  #$01                       ; 39C2  A9 01
        cmp  D375D                      ; 39C4  CD 5D 37
        beq  L39D8                      ; 39C7  F0 0F
        bcs  L39CD                      ; 39C9  B0 02
        bcc  L39CD                      ; 39CB  90 00

L39CD:
        lda  #$01                       ; 39CD  A9 01
        cmp  D375E                      ; 39CF  CD 5E 37
        beq  L39D8                      ; 39D2  F0 04
        bcs  L39DB                      ; 39D4  B0 05
        bcc  L39DB                      ; 39D6  90 03

L39D8:
        jsr  DE_INVALID                 ; 39D8  20 C3 2E

L39DB:
        rts                             ; 39DB  60

L39DC:
        lda  D3776                      ; 39DC  AD 76 37
        sta  PTR1                       ; 39DF  85 FB
        lda  D3777                      ; 39E1  AD 77 37
        sta  PTR1H                      ; 39E4  85 FC
        ldy  #$00                       ; 39E6  A0 00

L39E8:
        lda  ENTRY_FRAME,y              ; 39E8  B9 0C 36
        sta  (PTR1),y                   ; 39EB  91 FB
        iny                             ; 39ED  C8
        cpy  #$1A                       ; 39EE  C0 1A
        bne  L39E8                      ; 39F0  D0 F6
        rts                             ; 39F2  60

L39F3:
        lda  PTR1                       ; 39F3  A5 FB
        sta  D3776                      ; 39F5  8D 76 37
        lda  PTR1H                      ; 39F8  A5 FC
        sta  D3777                      ; 39FA  8D 77 37
        jsr  L3A24                      ; 39FD  20 24 3A
        jmp  L39DC                      ; 3A00  4C DC 39

L3A03:
        jsr  L3A24                      ; 3A03  20 24 3A
        lda  #$00                       ; 3A06  A9 00
        sta  D375B                      ; 3A08  8D 5B 37
        lda  D3774                      ; 3A0B  AD 74 37
        sta  PTR1                       ; 3A0E  85 FB
        lda  D3775                      ; 3A10  AD 75 37
        sta  PTR1H                      ; 3A13  85 FC
        ldy  #$00                       ; 3A15  A0 00

L3A17:
        lda  D375A,y                    ; 3A17  B9 5A 37
        sta  (PTR1),y                   ; 3A1A  91 FB
        iny                             ; 3A1C  C8
        cpy  #$1A                       ; 3A1D  C0 1A
        bne  L3A17                      ; 3A1F  D0 F6
        jmp  L3986                      ; 3A21  4C 86 39

L3A24:
        jsr  ASSIGN_ADDRS               ; 3A24  20 EB 3D
        lda  #$01                       ; 3A27  A9 01
        cmp  D3761                      ; 3A29  CD 61 37
        beq  L3A4C                      ; 3A2C  F0 1E
        bcs  L3A32                      ; 3A2E  B0 02
        bcc  L3A32                      ; 3A30  90 00

L3A32:
        lda  #$01                       ; 3A32  A9 01
        cmp  D375D                      ; 3A34  CD 5D 37
        beq  L3A4C                      ; 3A37  F0 13
        bcs  L3A3D                      ; 3A39  B0 02
        bcc  L3A3D                      ; 3A3B  90 00

L3A3D:
        lda  #$01                       ; 3A3D  A9 01
        cmp  D375E                      ; 3A3F  CD 5E 37
        beq  L3A4C                      ; 3A42  F0 08
        bcs  L3A48                      ; 3A44  B0 02
        bcc  L3A48                      ; 3A46  90 00

L3A48:
        jsr  DE_INVALID                 ; 3A48  20 C3 2E
        rts                             ; 3A4B  60

L3A4C:
        jsr  OCCURS_SIZE                ; 3A4C  20 98 38
        lda  D3774                      ; 3A4F  AD 74 37
        sta  PTR1                       ; 3A52  85 FB
        lda  D3775                      ; 3A54  AD 75 37
        sta  PTR1H                      ; 3A57  85 FC

L3A59:
        sec                             ; 3A59  38
        lda  PTR1                       ; 3A5A  A5 FB
        sbc  #$1A                       ; 3A5C  E9 1A
        sta  PTR1                       ; 3A5E  85 FB
        bcs  L3A64                      ; 3A60  B0 02
        dec  PTR1H                      ; 3A62  C6 FC

L3A64:
        lda  PTR1                       ; 3A64  A5 FB
        sta  D37B3                      ; 3A66  8D B3 37
        lda  PTR1H                      ; 3A69  A5 FC
        sta  D37B4                      ; 3A6B  8D B4 37
        ldy  #$00                       ; 3A6E  A0 00

L3A70:
        lda  (PTR1),y                   ; 3A70  B1 FB
        sta  D3778,y                    ; 3A72  99 78 37
        iny                             ; 3A75  C8
        cpy  #$1A                       ; 3A76  C0 1A
        bne  L3A70                      ; 3A78  D0 F6
        lda  #$00                       ; 3A7A  A9 00
        cmp  D3778                      ; 3A7C  CD 78 37
        beq  L3A90                      ; 3A7F  F0 0F
        bcs  L3A85                      ; 3A81  B0 02
        bcc  L3A85                      ; 3A83  90 00

L3A85:
        lda  #$01                       ; 3A85  A9 01
        cmp  D3779                      ; 3A87  CD 79 37
        beq  L3A93                      ; 3A8A  F0 07
        bcs  L3A59                      ; 3A8C  B0 CB
        bcc  L3A59                      ; 3A8E  90 C9

L3A90:
        jmp  L3C36                      ; 3A90  4C 36 3C

L3A93:
        lda  D37B3                      ; 3A93  AD B3 37
        sta  D37B5                      ; 3A96  8D B5 37
        lda  D37B4                      ; 3A99  AD B4 37
        sta  D37B6                      ; 3A9C  8D B6 37
        jsr  L3AF3                      ; 3A9F  20 F3 3A
        lda  D37B5                      ; 3AA2  AD B5 37
        sta  PTR1                       ; 3AA5  85 FB
        lda  D37B6                      ; 3AA7  AD B6 37
        sta  PTR1H                      ; 3AAA  85 FC
        ldy  #$00                       ; 3AAC  A0 00

L3AAE:
        lda  (PTR1),y                   ; 3AAE  B1 FB
        sta  D3778,y                    ; 3AB0  99 78 37
        iny                             ; 3AB3  C8
        cpy  #$1A                       ; 3AB4  C0 1A
        bne  L3AAE                      ; 3AB6  D0 F6
        clc                             ; 3AB8  18
        lda  D3762                      ; 3AB9  AD 62 37
        adc  D3780                      ; 3ABC  6D 80 37
        sta  D3780                      ; 3ABF  8D 80 37
        lda  D3763                      ; 3AC2  AD 63 37
        adc  D3781                      ; 3AC5  6D 81 37
        sta  D3781                      ; 3AC8  8D 81 37
        lda  D3763                      ; 3ACB  AD 63 37
        cmp  D3781                      ; 3ACE  CD 81 37
        beq  L3AD7                      ; 3AD1  F0 04
        bcs  L3AE3                      ; 3AD3  B0 0E
        bcc  L3AE6                      ; 3AD5  90 0F

L3AD7:
        lda  D3762                      ; 3AD7  AD 62 37
        cmp  D3780                      ; 3ADA  CD 80 37
        beq  L3AE6                      ; 3ADD  F0 07
        bcs  L3AE3                      ; 3ADF  B0 02
        bcc  L3AE6                      ; 3AE1  90 03

L3AE3:
        jmp  ERR_MEMORY                 ; 3AE3  4C 29 39

L3AE6:
        ldy  #$00                       ; 3AE6  A0 00

L3AE8:
        lda  D3778,y                    ; 3AE8  B9 78 37
        sta  (PTR1),y                   ; 3AEB  91 FB
        iny                             ; 3AED  C8
        cpy  #$1A                       ; 3AEE  C0 1A
        bne  L3AE8                      ; 3AF0  D0 F6
        rts                             ; 3AF2  60

L3AF3:
        lda  #$01                       ; 3AF3  A9 01
        cmp  D377E                      ; 3AF5  CD 7E 37
        beq  L3B01                      ; 3AF8  F0 07
        bcs  L3AFE                      ; 3AFA  B0 02
        bcc  L3AFE                      ; 3AFC  90 00

L3AFE:
        jmp  L3B9E                      ; 3AFE  4C 9E 3B

L3B01:
        lda  D37B3                      ; 3B01  AD B3 37
        sta  D3768                      ; 3B04  8D 68 37
        lda  D37B4                      ; 3B07  AD B4 37
        sta  D3769                      ; 3B0A  8D 69 37
        lda  #$01                       ; 3B0D  A9 01
        cmp  D3760                      ; 3B0F  CD 60 37
        beq  L3B42                      ; 3B12  F0 2E
        bcs  L3B18                      ; 3B14  B0 02
        bcc  L3B18                      ; 3B16  90 00

L3B18:
        jmp  L3BF0                      ; 3B18  4C F0 3B

L3B1B:
        ldy  #$00                       ; 3B1B  A0 00

L3B1D:
        lda  D376A,y                    ; 3B1D  B9 6A 37
        sta  OCC_DESC,y                 ; 3B20  99 ED 41
        iny                             ; 3B23  C8
        cpy  #$0A                       ; 3B24  C0 0A
        bne  L3B1D                      ; 3B26  D0 F5
        lda  D3782                      ; 3B28  AD 82 37
        sta  D41EF                      ; 3B2B  8D EF 41
        lda  D3783                      ; 3B2E  AD 83 37
        sta  D41F0                      ; 3B31  8D F0 41
        ldy  #$00                       ; 3B34  A0 00

L3B36:
        lda  OCC_DESC,y                 ; 3B36  B9 ED 41
        sta  D376A,y                    ; 3B39  99 6A 37
        iny                             ; 3B3C  C8
        cpy  #$0A                       ; 3B3D  C0 0A
        bne  L3B36                      ; 3B3F  D0 F5
        rts                             ; 3B41  60

L3B42:
        jsr  L3B1B                      ; 3B42  20 1B 3B
        lda  #$00                       ; 3B45  A9 00
        sta  RESULT                     ; 3B47  85 28
        lda  D37B3                      ; 3B49  AD B3 37
        sta  PTR1                       ; 3B4C  85 FB
        lda  D37B4                      ; 3B4E  AD B4 37
        sta  PTR1H                      ; 3B51  85 FC

L3B53:
        sec                             ; 3B53  38
        lda  PTR1                       ; 3B54  A5 FB
        sbc  #$1A                       ; 3B56  E9 1A
        sta  PTR1                       ; 3B58  85 FB
        bcs  L3B5E                      ; 3B5A  B0 02
        dec  PTR1H                      ; 3B5C  C6 FC

L3B5E:
        ldy  #$00                       ; 3B5E  A0 00

L3B60:
        lda  (PTR1),y                   ; 3B60  B1 FB
        sta  D3778,y                    ; 3B62  99 78 37
        iny                             ; 3B65  C8
        cpy  #$1A                       ; 3B66  C0 1A
        bne  L3B60                      ; 3B68  D0 F6
        lda  #$00                       ; 3B6A  A9 00
        cmp  D3778                      ; 3B6C  CD 78 37
        beq  L3B90                      ; 3B6F  F0 1F
        bcs  L3B75                      ; 3B71  B0 02
        bcc  L3B75                      ; 3B73  90 00

L3B75:
        lda  #$01                       ; 3B75  A9 01
        cmp  D3779                      ; 3B77  CD 79 37
        beq  L3B80                      ; 3B7A  F0 04
        bcs  L3B53                      ; 3B7C  B0 D5
        bcc  L3B53                      ; 3B7E  90 D3

L3B80:
        lda  #$01                       ; 3B80  A9 01
        cmp  D377E                      ; 3B82  CD 7E 37
        beq  L3B8B                      ; 3B85  F0 04
        bcs  L3B53                      ; 3B87  B0 CA
        bcc  L3B53                      ; 3B89  90 C8

L3B8B:
        inc  RESULT                     ; 3B8B  E6 28
        jmp  L3B53                      ; 3B8D  4C 53 3B

L3B90:
        lda  #$01                       ; 3B90  A9 01
        cmp  RESULT                     ; 3B92  C5 28
        beq  L3BED                      ; 3B94  F0 57
        bcs  L3BED                      ; 3B96  B0 55
        bcc  L3B9A                      ; 3B98  90 00

L3B9A:
        jsr  DE_INVALID                 ; 3B9A  20 C3 2E
        rts                             ; 3B9D  60

L3B9E:
        lda  D37B3                      ; 3B9E  AD B3 37
        sta  PTR1                       ; 3BA1  85 FB
        lda  D37B4                      ; 3BA3  AD B4 37
        sta  PTR1H                      ; 3BA6  85 FC

L3BA8:
        sec                             ; 3BA8  38
        lda  PTR1                       ; 3BA9  A5 FB
        sbc  #$1A                       ; 3BAB  E9 1A
        sta  PTR1                       ; 3BAD  85 FB
        bcs  L3BB3                      ; 3BAF  B0 02
        dec  PTR1H                      ; 3BB1  C6 FC

L3BB3:
        ldy  #$00                       ; 3BB3  A0 00

L3BB5:
        lda  (PTR1),y                   ; 3BB5  B1 FB
        sta  D3778,y                    ; 3BB7  99 78 37
        iny                             ; 3BBA  C8
        cpy  #$1A                       ; 3BBB  C0 1A
        bne  L3BB5                      ; 3BBD  D0 F6
        lda  PTR1                       ; 3BBF  A5 FB
        sta  D37B3                      ; 3BC1  8D B3 37
        lda  PTR1H                      ; 3BC4  A5 FC
        sta  D37B4                      ; 3BC6  8D B4 37
        lda  #$00                       ; 3BC9  A9 00
        cmp  D3778                      ; 3BCB  CD 78 37
        beq  L3BED                      ; 3BCE  F0 1D
        bcs  L3BD4                      ; 3BD0  B0 02
        bcc  L3BD4                      ; 3BD2  90 00

L3BD4:
        lda  #$01                       ; 3BD4  A9 01
        cmp  D3779                      ; 3BD6  CD 79 37
        beq  L3BDF                      ; 3BD9  F0 04
        bcs  L3BA8                      ; 3BDB  B0 CB
        bcc  L3BA8                      ; 3BDD  90 C9

L3BDF:
        lda  #$01                       ; 3BDF  A9 01
        cmp  D377E                      ; 3BE1  CD 7E 37
        beq  L3BEA                      ; 3BE4  F0 04
        bcs  L3BA8                      ; 3BE6  B0 C0
        bcc  L3BA8                      ; 3BE8  90 BE

L3BEA:
        jmp  L3B01                      ; 3BEA  4C 01 3B

L3BED:
        jmp  L3C36                      ; 3BED  4C 36 3C

L3BF0:
        lda  #$01                       ; 3BF0  A9 01
        cmp  D375C                      ; 3BF2  CD 5C 37
        beq  L3BFB                      ; 3BF5  F0 04
        bcs  L3BFE                      ; 3BF7  B0 05
        bcc  L3BFE                      ; 3BF9  90 03

L3BFB:
        jmp  L3B9A                      ; 3BFB  4C 9A 3B

L3BFE:
        sec                             ; 3BFE  38
        lda  PH_TAB_PTR                 ; 3BFF  AD 08 65
        sbc  #$04                       ; 3C02  E9 04
        sta  PH_TAB_PTR                 ; 3C04  8D 08 65
        bcs  L3C0C                      ; 3C07  B0 03
        dec  PH_TAB_PTR+1               ; 3C09  CE 09 65

L3C0C:
        lda  PH_TAB_PTR                 ; 3C0C  AD 08 65
        sta  D3764                      ; 3C0F  8D 64 37
        lda  PH_TAB_PTR+1               ; 3C12  AD 09 65
        sta  D3765                      ; 3C15  8D 65 37
        lda  #$01                       ; 3C18  A9 01
        sta  D375F                      ; 3C1A  8D 5F 37
        lda  D3782                      ; 3C1D  AD 82 37
        sta  D41EF                      ; 3C20  8D EF 41
        lda  D3783                      ; 3C23  AD 83 37
        sta  D41F0                      ; 3C26  8D F0 41
        ldy  #$00                       ; 3C29  A0 00

L3C2B:
        lda  OCC_DESC,y                 ; 3C2B  B9 ED 41
        sta  D376A,y                    ; 3C2E  99 6A 37
        iny                             ; 3C31  C8
        cpy  #$04                       ; 3C32  C0 04
        bne  L3C2B                      ; 3C34  D0 F5

L3C36:
        ldy  #$00                       ; 3C36  A0 00

L3C38:
        lda  D376A,y                    ; 3C38  B9 6A 37
        sta  OCC_DESC,y                 ; 3C3B  99 ED 41
        iny                             ; 3C3E  C8
        cpy  #$0A                       ; 3C3F  C0 0A
        bne  L3C38                      ; 3C41  D0 F5
        lda  #$01                       ; 3C43  A9 01
        cmp  D375F                      ; 3C45  CD 5F 37
        beq  L3C74                      ; 3C48  F0 2A
        bcs  L3C4E                      ; 3C4A  B0 02
        bcc  L3C4E                      ; 3C4C  90 00

L3C4E:
        lda  #$01                       ; 3C4E  A9 01
        cmp  D3760                      ; 3C50  CD 60 37
        beq  L3C59                      ; 3C53  F0 04
        bcs  L3C71                      ; 3C55  B0 1A
        bcc  L3C71                      ; 3C57  90 18

L3C59:
        lda  K_WORD_0+1                 ; 3C59  AD 10 17
        cmp  D41F0                      ; 3C5C  CD F0 41
        beq  L3C65                      ; 3C5F  F0 04
        bcs  L3C74                      ; 3C61  B0 11
        bcc  L3C74                      ; 3C63  90 0F

L3C65:
        lda  K_WORD_0                   ; 3C65  AD 0F 17
        cmp  D41EF                      ; 3C68  CD EF 41
        beq  L3C71                      ; 3C6B  F0 04
        bcs  L3C74                      ; 3C6D  B0 05
        bcc  L3C74                      ; 3C6F  90 03

L3C71:
        jmp  L3CCE                      ; 3C71  4C CE 3C

L3C74:
        lda  K_WORD_0                   ; 3C74  AD 0F 17
        sta  D37B1                      ; 3C77  8D B1 37
        lda  K_WORD_0+1                 ; 3C7A  AD 10 17
        sta  D37B2                      ; 3C7D  8D B2 37
        lda  D3768                      ; 3C80  AD 68 37
        sta  PTR1                       ; 3C83  85 FB
        lda  D3769                      ; 3C85  AD 69 37
        sta  PTR1H                      ; 3C88  85 FC

L3C8A:
        ldy  #$00                       ; 3C8A  A0 00

L3C8C:
        lda  (PTR1),y                   ; 3C8C  B1 FB
        sta  D3778,y                    ; 3C8E  99 78 37
        iny                             ; 3C91  C8
        cpy  #$1A                       ; 3C92  C0 1A
        bne  L3C8C                      ; 3C94  D0 F6
        lda  #$01                       ; 3C96  A9 01
        cmp  D3779                      ; 3C98  CD 79 37
        beq  L3CA1                      ; 3C9B  F0 04
        bcs  L3CC0                      ; 3C9D  B0 21
        bcc  L3CC0                      ; 3C9F  90 1F

L3CA1:
        lda  D3778                      ; 3CA1  AD 78 37
        cmp  D375A                      ; 3CA4  CD 5A 37
        beq  L3CCE                      ; 3CA7  F0 25
        bcs  L3CCE                      ; 3CA9  B0 23
        bcc  L3CAD                      ; 3CAB  90 00

L3CAD:
        clc                             ; 3CAD  18
        lda  D3780                      ; 3CAE  AD 80 37
        adc  D37B1                      ; 3CB1  6D B1 37
        sta  D37B1                      ; 3CB4  8D B1 37
        lda  D3781                      ; 3CB7  AD 81 37
        adc  D37B2                      ; 3CBA  6D B2 37
        sta  D37B2                      ; 3CBD  8D B2 37

L3CC0:
        clc                             ; 3CC0  18
        lda  #$1A                       ; 3CC1  A9 1A
        adc  PTR1                       ; 3CC3  65 FB
        sta  PTR1                       ; 3CC5  85 FB
        bcc  L3CCB                      ; 3CC7  90 02
        inc  PTR1H                      ; 3CC9  E6 FC

L3CCB:
        jmp  L3C8A                      ; 3CCB  4C 8A 3C

L3CCE:
        lda  D3767                      ; 3CCE  AD 67 37
        cmp  K_WORD_0+1                 ; 3CD1  CD 10 17
        beq  L3CDA                      ; 3CD4  F0 04
        bcs  L3CE6                      ; 3CD6  B0 0E
        bcc  L3CE6                      ; 3CD8  90 0C

L3CDA:
        lda  D3766                      ; 3CDA  AD 66 37
        cmp  K_WORD_0                   ; 3CDD  CD 0F 17
        beq  L3D07                      ; 3CE0  F0 25
        bcs  L3CE6                      ; 3CE2  B0 02
        bcc  L3CE6                      ; 3CE4  90 00

L3CE6:
        lda  D3766                      ; 3CE6  AD 66 37
        sta  PTR1                       ; 3CE9  85 FB
        lda  D3767                      ; 3CEB  AD 67 37
        sta  PTR1H                      ; 3CEE  85 FC
        ldy  #$00                       ; 3CF0  A0 00

L3CF2:
        lda  (PTR1),y                   ; 3CF2  B1 FB
        sta  ENT,y                      ; 3CF4  99 8B 40
        iny                             ; 3CF7  C8
        cpy  #$06                       ; 3CF8  C0 06
        bne  L3CF2                      ; 3CFA  D0 F6
        lda  #$75                       ; 3CFC  A9 75
        cmp  ENT                        ; 3CFE  CD 8B 40
        beq  L3D07                      ; 3D01  F0 04
        bcs  L3D08                      ; 3D03  B0 03
        bcc  L3D08                      ; 3D05  90 01

L3D07:
        rts                             ; 3D07  60

L3D08:
        ldy  #$00                       ; 3D08  A0 00

L3D0A:
        lda  D376A,y                    ; 3D0A  B9 6A 37
        sta  OCC_DESC,y                 ; 3D0D  99 ED 41
        iny                             ; 3D10  C8
        cpy  #$0A                       ; 3D11  C0 0A
        bne  L3D0A                      ; 3D13  D0 F5
        lda  D3764                      ; 3D15  AD 64 37
        sta  PTR2                       ; 3D18  85 FD
        lda  D3765                      ; 3D1A  AD 65 37
        sta  PTR2H                      ; 3D1D  85 FE
        lda  D37B1                      ; 3D1F  AD B1 37
        sta  OCC_DESC                   ; 3D22  8D ED 41
        lda  D37B2                      ; 3D25  AD B2 37
        sta  D41EE                      ; 3D28  8D EE 41
        lda  #$01                       ; 3D2B  A9 01
        cmp  D3760                      ; 3D2D  CD 60 37
        beq  L3D36                      ; 3D30  F0 04
        bcs  L3D56                      ; 3D32  B0 22
        bcc  L3D56                      ; 3D34  90 20

L3D36:
        lda  #$45                       ; 3D36  A9 45
        sta  ENT                        ; 3D38  8D 8B 40
        lda  D41F5                      ; 3D3B  AD F5 41
        sta  ENT_INFO                   ; 3D3E  8D 8E 40
        lda  D41F6                      ; 3D41  AD F6 41
        sta  D408F                      ; 3D44  8D 8F 40
        ldy  #$00                       ; 3D47  A0 00

L3D49:
        lda  OCC_DESC,y                 ; 3D49  B9 ED 41
        sta  (PTR2),y                   ; 3D4C  91 FD
        iny                             ; 3D4E  C8
        cpy  #$0A                       ; 3D4F  C0 0A
        bne  L3D49                      ; 3D51  D0 F6
        jmp  L3D72                      ; 3D53  4C 72 3D

L3D56:
        lda  #$01                       ; 3D56  A9 01
        cmp  D375F                      ; 3D58  CD 5F 37
        beq  L3D61                      ; 3D5B  F0 04
        bcs  L3D81                      ; 3D5D  B0 22
        bcc  L3D81                      ; 3D5F  90 20

L3D61:
        lda  #$55                       ; 3D61  A9 55
        sta  ENT                        ; 3D63  8D 8B 40
        ldy  #$00                       ; 3D66  A0 00

L3D68:
        lda  OCC_DESC,y                 ; 3D68  B9 ED 41
        sta  (PTR2),y                   ; 3D6B  91 FD
        iny                             ; 3D6D  C8
        cpy  #$04                       ; 3D6E  C0 04
        bne  L3D68                      ; 3D70  D0 F6

L3D72:
        lda  D3764                      ; 3D72  AD 64 37
        sta  ENT_ADDR                   ; 3D75  8D 8C 40
        lda  D3765                      ; 3D78  AD 65 37
        sta  D408D                      ; 3D7B  8D 8D 40
        jmp  L3D8D                      ; 3D7E  4C 8D 3D

L3D81:
        lda  D37B1                      ; 3D81  AD B1 37
        sta  ENT_ADDR                   ; 3D84  8D 8C 40
        lda  D37B2                      ; 3D87  AD B2 37
        sta  D408D                      ; 3D8A  8D 8D 40

L3D8D:
        lda  #$01                       ; 3D8D  A9 01
        cmp  D3761                      ; 3D8F  CD 61 37
        beq  L3D98                      ; 3D92  F0 04
        bcs  L3DAF                      ; 3D94  B0 19
        bcc  L3DAF                      ; 3D96  90 17

L3D98:
        lda  #$45                       ; 3D98  A9 45
        cmp  ENT                        ; 3D9A  CD 8B 40
        beq  L3DAF                      ; 3D9D  F0 10
        bcs  L3DA3                      ; 3D9F  B0 02
        bcc  L3DA3                      ; 3DA1  90 00

L3DA3:
        lda  D3762                      ; 3DA3  AD 62 37
        sta  ENT_INFO                   ; 3DA6  8D 8E 40
        lda  D3763                      ; 3DA9  AD 63 37
        sta  D408F                      ; 3DAC  8D 8F 40

L3DAF:
        ldy  #$00                       ; 3DAF  A0 00

L3DB1:
        lda  ENT,y                      ; 3DB1  B9 8B 40
        sta  (PTR1),y                   ; 3DB4  91 FB
        iny                             ; 3DB6  C8
        cpy  #$06                       ; 3DB7  C0 06
        bne  L3DB1                      ; 3DB9  D0 F6
        rts                             ; 3DBB  60

ADVANCE_ADDR:
        clc                             ; 3DBC  18
        lda  D3780                      ; 3DBD  AD 80 37
        adc  D37B1                      ; 3DC0  6D B1 37
        sta  D37B1                      ; 3DC3  8D B1 37
        lda  D3781                      ; 3DC6  AD 81 37
        adc  D37B2                      ; 3DC9  6D B2 37
        sta  D37B2                      ; 3DCC  8D B2 37
        lda  D3781                      ; 3DCF  AD 81 37
        cmp  D37B2                      ; 3DD2  CD B2 37
        beq  L3DDB                      ; 3DD5  F0 04
        bcs  L3DE7                      ; 3DD7  B0 0E
        bcc  L3DEA                      ; 3DD9  90 0F

L3DDB:
        lda  D3780                      ; 3DDB  AD 80 37
        cmp  D37B1                      ; 3DDE  CD B1 37
        beq  L3DEA                      ; 3DE1  F0 07
        bcs  L3DE7                      ; 3DE3  B0 02
        bcc  L3DEA                      ; 3DE5  90 03

L3DE7:
        jsr  ERR_MEMORY                 ; 3DE7  20 29 39

L3DEA:
        rts                             ; 3DEA  60

; ASSIGN_ADDRS: give the entries of the closing frames consecutive addresses from PH_ALLOC
ASSIGN_ADDRS:
        lda  PH_ALLOC                   ; 3DEB  AD 10 65
        sta  D37B1                      ; 3DEE  8D B1 37
        lda  PH_ALLOC+1                 ; 3DF1  AD 11 65
        sta  D37B2                      ; 3DF4  8D B2 37
        lda  #<LVL_STACK                ; 3DF7  A9 26
        sta  PTR1                       ; 3DF9  85 FB
        lda  #>LVL_STACK                ; 3DFB  A9 36
        sta  PTR1H                      ; 3DFD  85 FC

L3DFF:
        clc                             ; 3DFF  18
        lda  #$1A                       ; 3E00  A9 1A
        adc  PTR1                       ; 3E02  65 FB
        sta  PTR1                       ; 3E04  85 FB
        bcc  L3E0A                      ; 3E06  90 02
        inc  PTR1H                      ; 3E08  E6 FC

L3E0A:
        ldy  #$00                       ; 3E0A  A0 00

L3E0C:
        lda  (PTR1),y                   ; 3E0C  B1 FB
        sta  D3778,y                    ; 3E0E  99 78 37
        iny                             ; 3E11  C8
        cpy  #$1A                       ; 3E12  C0 1A
        bne  L3E0C                      ; 3E14  D0 F6
        lda  D3778                      ; 3E16  AD 78 37
        cmp  D375A                      ; 3E19  CD 5A 37
        beq  L3E47                      ; 3E1C  F0 29
        bcs  L3E47                      ; 3E1E  B0 27
        bcc  L3E22                      ; 3E20  90 00

L3E22:
        lda  #$01                       ; 3E22  A9 01
        cmp  D3779                      ; 3E24  CD 79 37
        beq  L3E2D                      ; 3E27  F0 04
        bcs  L3DFF                      ; 3E29  B0 D4
        bcc  L3DFF                      ; 3E2B  90 D2

L3E2D:
        lda  PTR1                       ; 3E2D  A5 FB
        sta  D37AF                      ; 3E2F  8D AF 37
        lda  PTR1H                      ; 3E32  A5 FC
        sta  D37B0                      ; 3E34  8D B0 37
        jsr  ADVANCE_ADDR               ; 3E37  20 BC 3D
        lda  D37AF                      ; 3E3A  AD AF 37
        sta  PTR1                       ; 3E3D  85 FB
        lda  D37B0                      ; 3E3F  AD B0 37
        sta  PTR1H                      ; 3E42  85 FC
        jmp  L3DFF                      ; 3E44  4C FF 3D

L3E47:
        rts                             ; 3E47  60

; SYN_WORKING_STORAGE: 01 records (SYN_RECORD) and 77 items (SYN_DATA_ENTRY)
; in any order, allocated from PH_ALLOC; stops at the first other line
; start.  PH_ALLOC must stay below PH_TAB_PTR.
SYN_WORKING_STORAGE:
        lda  RW_WORKING_STORAGE         ; 3E48  AD 42 1F
        cmp  VERB                       ; 3E4B  C5 67
        beq  L3E54                      ; 3E4D  F0 05
        bcs  L3E53                      ; 3E4F  B0 02
        bcc  L3E53                      ; 3E51  90 00

L3E53:
        rts                             ; 3E53  60

L3E54:
        jsr  EXPECT_SECTION             ; 3E54  20 F2 23
        lda  #$00                       ; 3E57  A9 00
        sta  IN_FILE_SECTION            ; 3E59  8D BA 35

L3E5C:
        lda  #$09                       ; 3E5C  A9 09
        cmp  VERB                       ; 3E5E  C5 67
        beq  L3E66                      ; 3E60  F0 04
        bcs  L3E97                      ; 3E62  B0 33
        bcc  L3E97                      ; 3E64  90 31

L3E66:
        jsr  SYN_RECORD                 ; 3E66  20 B7 37

L3E69:
        lda  #$01                       ; 3E69  A9 01
        cmp  CMP_ABORT                  ; 3E6B  CD B3 0E
        beq  L3E96                      ; 3E6E  F0 26
        bcs  L3E74                      ; 3E70  B0 02
        bcc  L3E74                      ; 3E72  90 00

L3E74:
        lda  PH_ALLOC+1                 ; 3E74  AD 11 65
        cmp  PH_TAB_PTR+1               ; 3E77  CD 09 65
        beq  L3E80                      ; 3E7A  F0 04
        bcs  L3E8C                      ; 3E7C  B0 0E
        bcc  L3E5C                      ; 3E7E  90 DC

L3E80:
        lda  PH_ALLOC                   ; 3E80  AD 10 65
        cmp  PH_TAB_PTR                 ; 3E83  CD 08 65
        beq  L3E8C                      ; 3E86  F0 04
        bcs  L3E8C                      ; 3E88  B0 02
        bcc  L3E5C                      ; 3E8A  90 D0

L3E8C:
        lda  #$01                       ; 3E8C  A9 01
        sta  PH_ERRORS                  ; 3E8E  8D 0F 65
        lda  #$01                       ; 3E91  A9 01
        sta  CMP_ABORT                  ; 3E93  8D B3 0E

L3E96:
        rts                             ; 3E96  60

L3E97:
        lda  #$08                       ; 3E97  A9 08
        cmp  VERB                       ; 3E99  C5 67
        beq  L3EA1                      ; 3E9B  F0 04
        bcs  L3E96                      ; 3E9D  B0 F7
        bcc  L3E96                      ; 3E9F  90 F5

L3EA1:
        lda  #$77                       ; 3EA1  A9 77
        sta  CUR_LEVEL                  ; 3EA3  8D B3 35
        jsr  SYN_DATA_ENTRY             ; 3EA6  20 56 2D
        lda  PH_ALLOC                   ; 3EA9  AD 10 65
        sta  D37B1                      ; 3EAC  8D B1 37
        lda  PH_ALLOC+1                 ; 3EAF  AD 11 65
        sta  D37B2                      ; 3EB2  8D B2 37
        lda  EF_SIZE                    ; 3EB5  AD 14 36
        sta  D3780                      ; 3EB8  8D 80 37
        lda  D3615                      ; 3EBB  AD 15 36
        sta  D3781                      ; 3EBE  8D 81 37
        jsr  ADVANCE_ADDR               ; 3EC1  20 BC 3D
        lda  D37B1                      ; 3EC4  AD B1 37
        sta  PH_ALLOC                   ; 3EC7  8D 10 65
        lda  D37B2                      ; 3ECA  AD B2 37
        sta  PH_ALLOC+1                 ; 3ECD  8D 11 65
        jsr  NEXT_TOKEN                 ; 3ED0  20 ED 3E
        jmp  L3E69                      ; 3ED3  4C 69 3E
D3ED6:
        .byte "**LAST LINE ERRO"        ; 3ED6
        .byte $52,$0D                   ; 3EE6
CUR_LINE:
        .byte $00                       ; 3EE8
D3EE9:
        .byte $00                       ; 3EE9
D3EEA:
        .byte $A0                       ; 3EEA
D3EEB:
        .byte $00                       ; 3EEB
D3EEC:
        .byte $00                       ; 3EEC

; ----------------------------------------------------------------------
;  NEXT_TOKEN: like CORD's X_FETCH: copy 3 bytes from IP to VERB/OPND,
;  advance IP by 1 (3 for $0A), skip $Dn spacing.  A byte < $08 ends the
;  line: NEXT_LINE follows LINE_LINK, skips comment records and stops at
;  the end record (**LAST LINE ERROR unless CMP_FLAG4).  Every new line
;  is pushed on LINE_HIST.
; ----------------------------------------------------------------------
NEXT_TOKEN:
        lda  VERB                       ; 3EED  A5 67
        sta  D3EEA                      ; 3EEF  8D EA 3E

L3EF2:
        lda  IP                         ; 3EF2  A5 65
        sta  PTR1                       ; 3EF4  85 FB
        lda  IPH                        ; 3EF6  A5 66
        sta  PTR1H                      ; 3EF8  85 FC
        ldy  #$00                       ; 3EFA  A0 00

L3EFC:
        lda  (PTR1),y                   ; 3EFC  B1 FB
        sta  a:VERB,y                   ; 3EFE  99 67 00
        iny                             ; 3F01  C8
        cpy  #$03                       ; 3F02  C0 03
        bne  L3EFC                      ; 3F04  D0 F6
        lda  #$08                       ; 3F06  A9 08
        cmp  VERB                       ; 3F08  C5 67
        beq  L3F10                      ; 3F0A  F0 04
        bcs  NEXT_LINE                  ; 3F0C  B0 42
        bcc  L3F10                      ; 3F0E  90 00

L3F10:
        lda  #$00                       ; 3F10  A9 00
        sta  CMP_FLAG4                  ; 3F12  8D B4 0E
        lda  IP                         ; 3F15  A5 65
        sta  D3EEB                      ; 3F17  8D EB 3E
        lda  IPH                        ; 3F1A  A5 66
        sta  D3EEC                      ; 3F1C  8D EC 3E
        lda  #$0A                       ; 3F1F  A9 0A
        cmp  VERB                       ; 3F21  C5 67
        beq  L3F29                      ; 3F23  F0 04
        bcs  L3F35                      ; 3F25  B0 0E
        bcc  L3F35                      ; 3F27  90 0C

L3F29:
        clc                             ; 3F29  18
        lda  #$03                       ; 3F2A  A9 03
        adc  IP                         ; 3F2C  65 65
        sta  IP                         ; 3F2E  85 65
        bcc  L3F34                      ; 3F30  90 02
        inc  IPH                        ; 3F32  E6 66

L3F34:
        rts                             ; 3F34  60

L3F35:
        inc  IP                         ; 3F35  E6 65
        bne  L3F3B                      ; 3F37  D0 02
        inc  IPH                        ; 3F39  E6 66

L3F3B:
        lda  VERB                       ; 3F3B  A5 67
        sta  RESULT                     ; 3F3D  85 28
        lda  #$F0                       ; 3F3F  A9 F0
        and  RESULT                     ; 3F41  25 28
        sta  RESULT                     ; 3F43  85 28
        lda  #$D0                       ; 3F45  A9 D0
        cmp  RESULT                     ; 3F47  C5 28
        beq  L3EF2                      ; 3F49  F0 A7
        bcs  L3F4F                      ; 3F4B  B0 02
        bcc  L3F4F                      ; 3F4D  90 00

L3F4F:
        rts                             ; 3F4F  60

NEXT_LINE:
        lda  LINE_LINK                  ; 3F50  AD A1 16
        sta  PTR1                       ; 3F53  85 FB
        lda  LINE_LINK+1                ; 3F55  AD A2 16
        sta  PTR1H                      ; 3F58  85 FC
        lda  PTR1                       ; 3F5A  A5 FB
        sta  CUR_LINE                   ; 3F5C  8D E8 3E
        lda  PTR1H                      ; 3F5F  A5 FC
        sta  D3EE9                      ; 3F61  8D E9 3E
        ldy  #$00                       ; 3F64  A0 00

L3F66:
        lda  (PTR1),y                   ; 3F66  B1 FB
        sta  LINE_HDR,y                 ; 3F68  99 9D 16
        iny                             ; 3F6B  C8
        cpy  #$06                       ; 3F6C  C0 06
        bne  L3F66                      ; 3F6E  D0 F6
        clc                             ; 3F70  18
        lda  #$06                       ; 3F71  A9 06
        adc  PTR1                       ; 3F73  65 FB
        sta  PTR1                       ; 3F75  85 FB
        bcc  L3F7B                      ; 3F77  90 02
        inc  PTR1H                      ; 3F79  E6 FC

L3F7B:
        lda  PTR1                       ; 3F7B  A5 FB
        sta  IP                         ; 3F7D  85 65
        lda  PTR1H                      ; 3F7F  A5 FC
        sta  IPH                        ; 3F81  85 66
        lda  LINE_HDR                   ; 3F83  AD 9D 16
        cmp  #$03                       ; 3F86  C9 03
        beq  L3FBF                      ; 3F88  F0 35
        bcs  L3F8E                      ; 3F8A  B0 02
        bcc  L3F8E                      ; 3F8C  90 00

L3F8E:
        lda  LINE_HDR                   ; 3F8E  AD 9D 16
        cmp  #$01                       ; 3F91  C9 01
        beq  NEXT_LINE                  ; 3F93  F0 BB
        bcs  L3F99                      ; 3F95  B0 02
        bcc  L3F99                      ; 3F97  90 00

L3F99:
        ldy  #$00                       ; 3F99  A0 00

L3F9B:
        lda  (PTR1),y                   ; 3F9B  B1 FB
        sta  a:VERB,y                   ; 3F9D  99 67 00
        iny                             ; 3FA0  C8
        cpy  #$03                       ; 3FA1  C0 03
        bne  L3F9B                      ; 3FA3  D0 F6
        lda  IP                         ; 3FA5  A5 65
        sta  D579D                      ; 3FA7  8D 9D 57
        lda  IPH                        ; 3FAA  A5 66
        sta  D579E                      ; 3FAC  8D 9E 57
        jsr  HIST_PUSH                  ; 3FAF  20 D3 43
        lda  #$08                       ; 3FB2  A9 08
        cmp  VERB                       ; 3FB4  C5 67
        beq  L3FBC                      ; 3FB6  F0 04
        bcs  NEXT_LINE                  ; 3FB8  B0 96
        bcc  L3FBC                      ; 3FBA  90 00

L3FBC:
        jmp  L3F10                      ; 3FBC  4C 10 3F

L3FBF:
        lda  #$01                       ; 3FBF  A9 01
        cmp  CMP_FLAG4                  ; 3FC1  CD B4 0E
        beq  L3FCA                      ; 3FC4  F0 04
        bcs  L3FCD                      ; 3FC6  B0 05
        bcc  L3FCD                      ; 3FC8  90 03

L3FCA:
        jmp  COSYN_DONE                 ; 3FCA  4C 9D 43

L3FCD:
        lda  #<D3ED6                    ; 3FCD  A9 D6
        sta  PTR1                       ; 3FCF  85 FB
        lda  #>D3ED6                    ; 3FD1  A9 3E
        sta  PTR1H                      ; 3FD3  85 FC
        jsr  SYN_ERROR                  ; 3FD5  20 06 43
        jmp  COSYN_DONE                 ; 3FD8  4C 9D 43

L3FDB:
        lda  #<D402F                    ; 3FDB  A9 2F
        sta  PTR1                       ; 3FDD  85 FB
        lda  #>D402F                    ; 3FDF  A9 40
        sta  PTR1H                      ; 3FE1  85 FC
        lda  VERB                       ; 3FE3  A5 67
        sta  RESULT                     ; 3FE5  85 28
        lda  #$10                       ; 3FE7  A9 10
        cmp  RESULT                     ; 3FE9  C5 28
        beq  L3FFE                      ; 3FEB  F0 11
        bcs  L3FFB                      ; 3FED  B0 0C
        bcc  L3FF1                      ; 3FEF  90 00

L3FF1:
        lda  #$2F                       ; 3FF1  A9 2F
        cmp  RESULT                     ; 3FF3  C5 28
        beq  L3FFE                      ; 3FF5  F0 07
        bcs  L3FFE                      ; 3FF7  B0 05
        bcc  L3FFB                      ; 3FF9  90 00

L3FFB:
        jmp  $04F0                      ; 3FFB  4C F0 04

L3FFE:
        sec                             ; 3FFE  38
        lda  RESULT                     ; 3FFF  A5 28
        sbc  #$10                       ; 4001  E9 10
        sta  RESULT                     ; 4003  85 28
        clc                             ; 4005  18
        lda  RESULT                     ; 4006  A5 28
        adc  RESULT                     ; 4008  65 28
        sta  RESULT                     ; 400A  85 28
        clc                             ; 400C  18
        lda  RESULT                     ; 400D  A5 28
        adc  PTR1                       ; 400F  65 FB
        sta  PTR1                       ; 4011  85 FB
        bcc  L4017                      ; 4013  90 02
        inc  PTR1H                      ; 4015  E6 FC

L4017:
        ldy  #$00                       ; 4017  A0 00

L4019:
        lda  (PTR1),y                   ; 4019  B1 FB
        sta  a:PTR2,y                   ; 401B  99 FD 00
        iny                             ; 401E  C8
        cpy  #$02                       ; 401F  C0 02
        bne  L4019                      ; 4021  D0 F6
        jmp  (PTR2)                     ; 4023  6C FD 00
        .byte $4C,$DB,$3F,$20,$ED,$3E,$4C,$DB,$3F; 4026
D402F:
        .byte $20,$D9,$49,$AD,$EE,$3C,$CD,$34,$3D,$F0,$04,$B0,$C6,$90,$C4,$AD; 402F
        .byte $ED,$3C,$6F,$40,$3D,$F0,$04,$B0,$BA,$90,$B8,$AD,$10,$17,$CD,$31; 403F
        .byte $3D,$F0,$04,$B0,$0E,$90,$0C,$AD,$0F,$17,$CD,$30,$3D,$F0,$A4,$B0; 404F
        .byte $6F,$40,$6F,$40,$6F,$40,$6F,$40,$29,$40,$6F,$40,$29,$40,$29,$40; 405F
        .byte $20,$ED,$3E,$4C,$3D,$F0,$04,$00,$00,$00,$00,$A9,$53,$CD,$A1,$3C; 406F
        .byte $F0,$04,$00,$00,$00,$00,$A9,$01,$8D,$C2,$3C,$AD; 407F
ENT:
        .byte $5C                       ; 408B
ENT_ADDR:
        .byte $00                       ; 408C
D408D:
        .byte $00                       ; 408D
ENT_INFO:
        .byte $00                       ; 408E
D408F:
        .byte $00,$F0                   ; 408F
PIC_ENT:
        .byte $04                       ; 4091
D4092:
        .byte $B0                       ; 4092
D4093:
        .byte $0E                       ; 4093
D4094:
        .byte $90                       ; 4094
D4095:
        .byte $30                       ; 4095
LIT_ENT:
        .byte $AD                       ; 4096
D4097:
        .byte $5B                       ; 4097
D4098:
        .byte $1F,$00,$00,$3D,$F0,$04,$B0,$02,$90,$24,$AD,$30,$3D,$8D,$C0,$3C; 4098
        .byte $AD,$30,$3D,$8D,$3B,$20,$AD,$12,$17,$CD,$3A,$3D,$F0,$04,$B0,$39; 40A8
        .byte $90,$0C,$AD,$11,$17,$CD,$39,$3D,$F0,$07,$B0,$2D,$90,$00,$4C,$6F; 40B8
        .byte $3D,$20,$58,$44,$A9,$2F,$85,$FD,$A9,$3D,$85,$FE,$20,$3D,$44,$AD; 40C8
        .byte $30,$3D,$8D,$3B,$20,$20,$58,$44,$A9,$2F,$85,$FD,$A9,$3D,$85,$FE; 40D8
        .byte $20,$4A,$44,$AD,$30,$3D,$8D,$3C,$20,$AD,$C0,$3C,$8D,$5E,$1F,$AD; 40E8
        .byte $3B,$20,$8D,$5F,$1F,$AD,$3C,$20,$8D,$60,$1F,$AD,$C2,$3C,$8D,$61; 40F8
        .byte $1F,$60,$A9,$A4,$8D,$5D,$1F,$AD,$12,$17,$CD,$22,$3D,$F0,$04,$B0; 4108
        .byte $AD,$90,$0C,$AD,$11,$17,$CD,$21,$3D,$F0,$04,$B0,$A1,$90,$00,$18; 4118
        .byte $AD,$21,$3D,$6D,$C0,$3C,$8D,$C0,$3C,$AD,$22,$3D,$6D,$C1,$3C,$8D; 4128
        .byte $C1,$3C,$18,$AD,$24,$3D,$6D,$C0,$3C,$8D,$C0,$3C,$AD,$25,$3D,$6D; 4138
        .byte $C1                       ; 4148
D4149:
        .byte $3C,$8D                   ; 4149
D414B:
        .byte $C1,$3C,$A9,$5D,$85,$FD,$A9,$1F,$85,$FE,$E6,$FD,$D0,$02,$E6,$FE; 414B
        .byte $A0,$00,$B9,$C0,$3C,$91,$FD,$C8,$C0,$02,$D0,$F6,$18,$A9,$02,$65; 415B
        .byte $FD,$85,$FD,$90,$02,$E6,$FE,$A0,$00,$B9,$0F,$17,$91,$FD,$C8,$C0; 416B
        .byte $01,$D0,$F6,$AD,$12,$17,$CD,$25,$3D,$F0,$04,$B0,$1A,$90,$0C,$AD; 417B
        .byte $11,$17,$CD,$24,$3D,$F0,$00,$00,$00,$00,$00,$00,$00,$B9,$AE,$0F; 418B
        .byte $91,$FD,$C8,$C0,$01,$D0,$F6,$60,$4C,$8C,$3F,$A9,$E3,$8D,$5D,$1F; 419B
        .byte $AD,$12,$17,$CD,$3D,$3D,$F0,$04,$B0,$0E,$90,$24,$AD,$11,$17,$CD; 41AB
        .byte $3C,$3D,$F0,$1C,$B0,$02,$90,$18,$AD,$12,$17,$CD,$40,$3D,$F0,$04; 41BB
        .byte $B0,$D6,$90,$0C,$AD,$11,$17,$CD,$3F,$3D,$F0,$04,$B0,$CA,$90,$00; 41CB
        .byte $18,$AD,$3C,$3D,$6D,$C0,$3C,$8D,$C0,$3C,$AD,$3D,$3D,$6D,$C1,$00; 41DB
        .byte $00,$C1                   ; 41EB
OCC_DESC:
        .byte $00                       ; 41ED
D41EE:
        .byte $00                       ; 41EE
D41EF:
        .byte $00                       ; 41EF
D41F0:
        .byte $00                       ; 41F0
D41F1:
        .byte $3D,$6D,$C0,$3C           ; 41F1
D41F5:
        .byte $00                       ; 41F5
D41F6:
        .byte $00,$00,$00               ; 41F6
D41F9:
        .byte $00                       ; 41F9
D41FA:
        .byte $3D,$6D                   ; 41FA
D41FC:
        .byte $00                       ; 41FC
D41FD:
        .byte $00                       ; 41FD
M41FE:
        .byte "**START SYNTAX",$0D      ; 41FE
        .byte $2A,$2A,$45,$4E,$44,$20,$53,$59,$4E,$54,$41,$58,$0D; 420D
D421A:
        .byte "**MISSING RESERV"        ; 421A
        .byte $45,$44,$20,$57,$4F,$52,$44,$0D; 422A
D4232:
        .byte "**MISSING PERIOD"        ; 4232
        .byte $0D                       ; 4242
D4243:
        .byte "**MISSING PROG N"        ; 4243
        .byte $41,$4D,$45,$0D,$2A,$2A,$49,$4E,$56,$41,$4C,$49,$44,$20,$55,$53; 4253
        .byte "E OF RESERVED WO"        ; 4263
        .byte $52,$44,$0D               ; 4273
K_COMPUTER_NAME:
        .byte $03,$43,$36,$34           ; 4276
FCB_ADDR:
        .byte $00                       ; 427A
D427B:
        .byte $00                       ; 427B
D427C:
        .byte "0123456789ABCDLP"        ; 427C
        .byte $52,$53,$56,$58,$5A,$20,$2A,$2B,$2D,$2C,$2E,$3B,$28,$29,$22,$2F; 428C
        .byte $3D,$FF                   ; 429C
D429E:
        .byte "**TOO MANY ERROR"        ; 429E
        .byte $53,$0D                   ; 42AE
SELECT_COUNT:
        .byte $00,$B9,$F1,$3C           ; 42B0
M42B4:
        .byte "**SYNTAX ABORTED",$0D    ; 42B4
        .byte "**LAST LINE SYNT"        ; 42C5
        .byte $41,$58,$45,$44,$0D       ; 42D5

; GET_ENTRY: PTR1 = OPND, copy its 6 bytes to ENT
GET_ENTRY:
        lda  OPND                       ; 42DA  A5 68
        sta  PTR1                       ; 42DC  85 FB
        lda  OPNDH                      ; 42DE  A5 69
        sta  PTR1H                      ; 42E0  85 FC
        ldy  #$00                       ; 42E2  A0 00

L42E4:
        lda  (PTR1),y                   ; 42E4  B1 FB
        sta  ENT,y                      ; 42E6  99 8B 40
        iny                             ; 42E9  C8
        cpy  #$06                       ; 42EA  C0 06
        bne  L42E4                      ; 42EC  D0 F6
        rts                             ; 42EE  60

L42EF:
        lda  #<(MSG_MEM_EXCEEDED+2)     ; 42EF  A9 D6
        sta  PTR1                       ; 42F1  85 FB
        lda  #>(MSG_MEM_EXCEEDED+2)     ; 42F3  A9 10
        sta  PTR1H                      ; 42F5  85 FC

L42F7:
        jsr  PRINT_LINE                 ; 42F7  20 0B 1B
        lda  #<M42B4                    ; 42FA  A9 B4
        sta  PTR1                       ; 42FC  85 FB
        lda  #>M42B4                    ; 42FE  A9 42
        sta  PTR1H                      ; 4300  85 FC
        jsr  PRINT_LINE                 ; 4302  20 0B 1B
        rts                             ; 4305  60

; SYN_ERROR: CMP_ABORT = 1, then SYN_REPORT: list the recent lines
; (LIST_RECENT_LINES), print '******' + the message, count the error;
; the 50th error prints **TOO MANY ERRORS and ends the pass.
SYN_ERROR:
        lda  #$01                       ; 4306  A9 01
        sta  CMP_ABORT                  ; 4308  8D B3 0E

SYN_REPORT:
        lda  PTR1                       ; 430B  A5 FB
        sta  D41FC                      ; 430D  8D FC 41
        lda  PTR1H                      ; 4310  A5 FC
        sta  D41FD                      ; 4312  8D FD 41
        jsr  LIST_RECENT_LINES          ; 4315  20 0C 44
        lda  D41FC                      ; 4318  AD FC 41
        sta  PTR1                       ; 431B  85 FB
        lda  D41FD                      ; 431D  AD FD 41
        sta  PTR1H                      ; 4320  85 FC
        ldy  #$00                       ; 4322  A0 00
        lda  K_STAR                     ; 4324  AD 94 0F

L4327:
        sta  OUTBUF,y                   ; 4327  99 2A 0F
        iny                             ; 432A  C8
        cpy  #$06                       ; 432B  C0 06
        bne  L4327                      ; 432D  D0 F8
        ldy  #$00                       ; 432F  A0 00

L4331:
        lda  (PTR1),y                   ; 4331  B1 FB
        sta  OUTBUF+6,y                 ; 4333  99 30 0F
        iny                             ; 4336  C8
        cpy  #$4A                       ; 4337  C0 4A
        bne  L4331                      ; 4339  D0 F6
        jsr  PRINT_OUTBUF               ; 433B  20 17 1B
        inc  ERR_COUNT                  ; 433E  EE DD 11
        lda  ERR_COUNT                  ; 4341  AD DD 11
        cmp  #$32                       ; 4344  C9 32
        beq  L434C                      ; 4346  F0 04
        bcs  L435A                      ; 4348  B0 10
        bcc  L435A                      ; 434A  90 0E

L434C:
        lda  #<D429E                    ; 434C  A9 9E
        sta  PTR1                       ; 434E  85 FB
        lda  #>D429E                    ; 4350  A9 42
        sta  PTR1H                      ; 4352  85 FC
        jsr  L42F7                      ; 4354  20 F7 42
        jmp  COSYN_DONE                 ; 4357  4C 9D 43

L435A:
        rts                             ; 435A  60

SYN_IDENTIFICATION:
        lda  RW_IDENTIFICATION          ; 435B  AD 3D 1D
        cmp  VERB                       ; 435E  C5 67
        beq  EXPECT_DIVISION            ; 4360  F0 04
        bcs  ERR_MISSING_WORD           ; 4362  B0 21
        bcc  ERR_MISSING_WORD           ; 4364  90 1F

EXPECT_DIVISION:
        jsr  NEXT_TOKEN                 ; 4366  20 ED 3E
        lda  RW_DIVISION                ; 4369  AD 88 1C
        cmp  VERB                       ; 436C  C5 67
        beq  SKIP_EXPECT_PERIOD         ; 436E  F0 04
        bcs  ERR_MISSING_WORD           ; 4370  B0 13
        bcc  ERR_MISSING_WORD           ; 4372  90 11

SKIP_EXPECT_PERIOD:
        jsr  NEXT_TOKEN                 ; 4374  20 ED 3E

EXPECT_PERIOD:
        lda  #$11                       ; 4377  A9 11
        cmp  VERB                       ; 4379  C5 67
        beq  L4381                      ; 437B  F0 04
        bcs  ERR_MISSING_PERIOD         ; 437D  B0 12
        bcc  ERR_MISSING_PERIOD         ; 437F  90 10

L4381:
        jsr  NEXT_TOKEN                 ; 4381  20 ED 3E
        rts                             ; 4384  60

ERR_MISSING_WORD:
        lda  #<D421A                    ; 4385  A9 1A
        sta  PTR1                       ; 4387  85 FB
        lda  #>D421A                    ; 4389  A9 42
        sta  PTR1H                      ; 438B  85 FC
        jsr  SYN_ERROR                  ; 438D  20 06 43
        rts                             ; 4390  60

ERR_MISSING_PERIOD:
        lda  #<D4232                    ; 4391  A9 32
        sta  PTR1                       ; 4393  85 FB
        lda  #>D4232                    ; 4395  A9 42
        sta  PTR1H                      ; 4397  85 FC
        jsr  SYN_REPORT                 ; 4399  20 0B 43
        rts                             ; 439C  60

; COSYN_DONE: PH_STATUS = 1 if PH_ERRORS (memory full) or CMP_ABORT is set,
; else 2; continue with COMPILE_NEXT (which runs COSYNP).
COSYN_DONE:
        lda  #$01                       ; 439D  A9 01
        cmp  PH_ERRORS                  ; 439F  CD 0F 65
        beq  L43A8                      ; 43A2  F0 04
        bcs  L43B3                      ; 43A4  B0 0D
        bcc  L43B3                      ; 43A6  90 0B

L43A8:
        jsr  L42EF                      ; 43A8  20 EF 42

L43AB:
        lda  #$01                       ; 43AB  A9 01
        sta  PH_STATUS                  ; 43AD  8D 03 65

L43B0:
        jmp  COMPILE_NEXT               ; 43B0  4C DF 18

L43B3:
        lda  #$01                       ; 43B3  A9 01
        cmp  CMP_ABORT                  ; 43B5  CD B3 0E
        beq  L43AB                      ; 43B8  F0 F1
        bcs  L43BE                      ; 43BA  B0 02
        bcc  L43BE                      ; 43BC  90 00

L43BE:
        lda  #$02                       ; 43BE  A9 02
        sta  PH_STATUS                  ; 43C0  8D 03 65
        jmp  L43B0                      ; 43C3  4C B0 43

HIST_CLEAR:
        ldy  #$00                       ; 43C6  A0 00
        lda  #$00                       ; 43C8  A9 00

L43CA:
        sta  LINE_HIST,y                ; 43CA  99 9D 0E
        iny                             ; 43CD  C8
        cpy  #$10                       ; 43CE  C0 10
        bne  L43CA                      ; 43D0  D0 F8
        rts                             ; 43D2  60

HIST_PUSH:
        inc  LINE_HIST_IDX              ; 43D3  EE AD 0E
        lda  LINE_HIST_IDX              ; 43D6  AD AD 0E
        sta  RESULT                     ; 43D9  85 28
        lda  #$07                       ; 43DB  A9 07
        and  RESULT                     ; 43DD  25 28
        sta  RESULT                     ; 43DF  85 28
        lda  #<LINE_HIST                ; 43E1  A9 9D
        sta  PTR2                       ; 43E3  85 FD
        lda  #>LINE_HIST                ; 43E5  A9 0E
        sta  PTR2H                      ; 43E7  85 FE
        lda  RESULT                     ; 43E9  A5 28
        sta  TMP29                      ; 43EB  85 29
        clc                             ; 43ED  18
        lda  RESULT                     ; 43EE  A5 28
        adc  TMP29                      ; 43F0  65 29
        sta  TMP29                      ; 43F2  85 29
        clc                             ; 43F4  18
        lda  TMP29                      ; 43F5  A5 29
        adc  PTR2                       ; 43F7  65 FD
        sta  PTR2                       ; 43F9  85 FD
        bcc  L43FF                      ; 43FB  90 02
        inc  PTR2H                      ; 43FD  E6 FE

L43FF:
        ldy  #$00                       ; 43FF  A0 00

L4401:
        lda  CUR_LINE,y                 ; 4401  B9 E8 3E
        sta  (PTR2),y                   ; 4404  91 FD
        iny                             ; 4406  C8
        cpy  #$02                       ; 4407  C0 02
        bne  L4401                      ; 4409  D0 F6
        rts                             ; 440B  60

LIST_RECENT_LINES:
        lda  #$08                       ; 440C  A9 08
        sta  LINE_HIST_CNT              ; 440E  8D AE 0E

L4411:
        inc  LINE_HIST_IDX              ; 4411  EE AD 0E
        lda  LINE_HIST_IDX              ; 4414  AD AD 0E
        sta  RESULT                     ; 4417  85 28
        lda  #$07                       ; 4419  A9 07
        and  RESULT                     ; 441B  25 28
        sta  RESULT                     ; 441D  85 28
        lda  #<LINE_HIST                ; 441F  A9 9D
        sta  PTR2                       ; 4421  85 FD
        lda  #>LINE_HIST                ; 4423  A9 0E
        sta  PTR2H                      ; 4425  85 FE
        lda  RESULT                     ; 4427  A5 28
        sta  TMP29                      ; 4429  85 29
        clc                             ; 442B  18
        lda  RESULT                     ; 442C  A5 28
        adc  TMP29                      ; 442E  65 29
        sta  TMP29                      ; 4430  85 29
        clc                             ; 4432  18
        lda  TMP29                      ; 4433  A5 29
        adc  PTR2                       ; 4435  65 FD
        sta  PTR2                       ; 4437  85 FD
        bcc  L443D                      ; 4439  90 02
        inc  PTR2H                      ; 443B  E6 FE

L443D:
        ldy  #$00                       ; 443D  A0 00

L443F:
        lda  (PTR2),y                   ; 443F  B1 FD
        sta  a:PTR1,y                   ; 4441  99 FB 00
        iny                             ; 4444  C8
        cpy  #$02                       ; 4445  C0 02
        bne  L443F                      ; 4447  D0 F6
        lda  K_WORD_0+1                 ; 4449  AD 10 17
        cmp  PTR1H                      ; 444C  C5 FC
        beq  L4454                      ; 444E  F0 04
        bcs  L445F                      ; 4450  B0 0D
        bcc  L445F                      ; 4452  90 0B

L4454:
        lda  K_WORD_0                   ; 4454  AD 0F 17
        cmp  PTR1                       ; 4457  C5 FB
        beq  L4483                      ; 4459  F0 28
        bcs  L445F                      ; 445B  B0 02
        bcc  L445F                      ; 445D  90 00

L445F:
        ldy  #$00                       ; 445F  A0 00

L4461:
        lda  (PTR1),y                   ; 4461  B1 FB
        sta  LINE_HDR,y                 ; 4463  99 9D 16
        iny                             ; 4466  C8
        cpy  #$06                       ; 4467  C0 06
        bne  L4461                      ; 4469  D0 F6
        clc                             ; 446B  18
        lda  #$06                       ; 446C  A9 06
        adc  PTR1                       ; 446E  65 FB
        sta  PTR1                       ; 4470  85 FB
        bcc  L4476                      ; 4472  90 02
        inc  PTR1H                      ; 4474  E6 FC

L4476:
        lda  PTR1                       ; 4476  A5 FB
        sta  D579D                      ; 4478  8D 9D 57
        lda  PTR1H                      ; 447B  A5 FC
        sta  D579E                      ; 447D  8D 9E 57
        jsr  L5761                      ; 4480  20 61 57

L4483:
        dec  LINE_HIST_CNT              ; 4483  CE AE 0E
        bne  L4411                      ; 4486  D0 89
        jsr  HIST_CLEAR                 ; 4488  20 C6 43
        rts                             ; 448B  60
D448C:
        .byte $D0                       ; 448C
D448D:
        .byte $F6                       ; 448D
D448E:
        .byte $18,$A9,$02,$65,$FD,$85,$FD,$90,$02,$E6,$FE,$C6,$28,$D0,$DF,$60; 448E
        .byte $18,$AD,$F5,$3C,$6D,$F7,$3C,$8D,$F7,$3C,$AD,$F6,$3C,$6D; 449E
D44AC:
        .byte $00                       ; 44AC
D44AD:
        .byte $00,$8D                   ; 44AD
D44AF:
        .byte $F8,$3C,$AD,$F8,$3C,$CD,$10,$17,$F0,$04,$B0,$0E,$90,$0C,$AD,$F7; 44AF
        .byte $3C                       ; 44BF
D44C0:
        .byte $CD                       ; 44C0
D44C1:
        .byte $00                       ; 44C1
D44C2:
        .byte $00                       ; 44C2
D44C3:
        .byte $00                       ; 44C3
D44C4:
        .byte $00                       ; 44C4
D44C5:
        .byte $B0                       ; 44C5
D44C6:
        .byte $02                       ; 44C6
D44C7:
        .byte $90                       ; 44C7
D44C8:
        .byte $00,$A9,$30,$30,$30,$30,$30,$06,$55,$35,$00,$00; 44C8
D44D4:
        .byte $00                       ; 44D4
D44D5:
        .byte $00,$FB                   ; 44D5
D44D7:
        .byte $00                       ; 44D7
D44D8:
        .byte $00                       ; 44D8
D44D9:
        .byte $00                       ; 44D9
D44DA:
        .byte $00                       ; 44DA
D44DB:
        .byte $00                       ; 44DB
D44DC:
        .byte $00                       ; 44DC
D44DD:
        .byte $43,$52                   ; 44DD
D44DF:
        .byte $44,$42                   ; 44DF
D44E1:
        .byte $00                       ; 44E1
D44E2:
        .byte $00                       ; 44E2
D44E3:
        .byte $00                       ; 44E3
D44E4:
        .byte $00                       ; 44E4
EDIT_CHAR_COUNTS:
        .byte $56                       ; 44E5
D44E6:
        .byte $00                       ; 44E6
D44E7:
        .byte $00                       ; 44E7
D44E8:
        .byte $00                       ; 44E8
D44E9:
        .byte $00                       ; 44E9
D44EA:
        .byte $00,$30,$00,$00,$39       ; 44EA
D44EF:
        .byte $00                       ; 44EF
D44F0:
        .byte $00,$42,$00,$00,$2F,$00,$00,$5A; 44F0
D44F8:
        .byte $00                       ; 44F8
D44F9:
        .byte $00,$2A                   ; 44F9
D44FB:
        .byte $00                       ; 44FB
D44FC:
        .byte $00,$2B                   ; 44FC
D44FE:
        .byte $00                       ; 44FE
D44FF:
        .byte $00,$2D                   ; 44FF
D4501:
        .byte $00                       ; 4501
D4502:
        .byte $00                       ; 4502
D4503:
        .byte $2C                       ; 4503
D4504:
        .byte $00                       ; 4504
D4505:
        .byte $00                       ; 4505
D4506:
        .byte $2E                       ; 4506
D4507:
        .byte $00                       ; 4507
D4508:
        .byte $00                       ; 4508
D4509:
        .byte $24                       ; 4509
D450A:
        .byte $00                       ; 450A
D450B:
        .byte $00,$41,$00,$00,$00,$00,$00,$41,$00,$00,$58,$00,$00,$39,$00,$00; 450B
        .byte $39,$00,$00,$00,$00,$00,$53,$00,$00,$56,$00,$00,$41,$00,$00,$58; 451B
        .byte $00,$00,$39,$00,$00,$42,$00,$00,$30,$00,$00,$2F,$00,$00,$A0,$00; 452B
        .byte $A9,$00,$99,$8C,$44,$C8,$C0,$3E,$D0,$F8,$A9,$00,$CD,$E6,$1F,$F0; 453B
        .byte $0F,$B0,$02,$90,$00,$A9,$1E,$CD,$E6,$1F,$F0,$0A,$B0,$08,$90,$00; 454B
        .byte $A9,$01,$8D,$37,$20,$60,$AD,$E6,$1F,$85,$2A,$A9,$E7,$85,$FB,$A9; 455B
        .byte $1F,$85,$FC,$A9,$8D,$85,$FD,$A9,$44,$85,$FE,$A0,$00,$B1,$FB,$91; 456B
        .byte $FD,$C8,$C0,$01,$D0,$F7,$E6,$FD,$D0,$02,$E6,$FE,$EE,$8C,$44,$A0; 457B
        .byte $00,$B9,$9A,$0F,$D1,$FB,$F0,$04,$B0,$09,$90,$07,$C8,$C0,$01,$D0; 458B
        .byte $F0,$F0,$0D,$E6,$FB,$D0,$02,$E6,$FC,$C6,$2A,$D0,$CE,$4C,$D1,$46; 459B
        .byte $E6,$FB,$D0,$02,$E6,$FC,$C6,$2A,$D0,$03,$4C,$5B,$45,$A5,$FD,$8D; 45AB
        .byte $D4,$44,$A5,$FE,$8D,$D5,$44,$A9,$B0,$85,$FD,$A9,$44,$85,$FE,$A0; 45BB
        .byte $00,$B9,$9B,$0F,$D1,$FB,$F0,$04,$B0,$09,$90,$07,$C8,$C0,$01,$D0; 45CB
        .byte $F0,$F0,$2C,$A0,$00,$B1,$FB,$91,$FD,$C8,$C0,$01,$D0,$F7,$E6,$FD; 45DB
        .byte $D0,$02,$E6,$FE,$EE,$B6,$44,$A9,$04,$CD,$B6,$44,$F0,$04,$B0,$02; 45EB
        .byte $90,$0A,$E6,$FB,$D0,$02,$E6,$FC,$C6,$2A,$D0,$C3,$4C,$5B,$45,$A9; 45FB
        .byte $00,$CD,$B6,$44,$F0,$F6,$B0,$02,$90,$00,$A5,$FB,$8D,$D2,$44,$A5; 460B
        .byte $FC,$8D,$D3,$44,$A5,$2A,$8D,$D6,$44,$A9,$B0,$85,$FB,$A9,$44,$85; 461B
        .byte $FC,$AD,$B6,$44,$85,$28,$A9,$B7,$85,$FD,$A9,$44,$85,$FE,$20,$14; 462B
        .byte $1A,$A9,$B7,$85,$FB,$A9,$44,$85,$FC,$20,$AE,$1F,$A9,$00,$C5,$28; 463B
        .byte $F0,$04,$B0,$B8,$90,$B6,$A9,$B7,$85,$FB,$A9,$44,$85,$FC,$A9,$BD; 464B
        .byte $85,$FD,$A9,$44,$85,$FE,$20,$5D,$1A,$A9,$BD,$85,$FB,$A9,$44,$85; 465B
        .byte $FC,$20,$0A,$08,$AD,$10,$17,$C5,$FE,$F0,$04,$B0,$10,$90,$0E,$AD; 466B
        .byte $0F,$17,$C5,$FD,$F0,$04,$B0,$05,$90,$03,$4C,$5B,$45,$AD,$D4,$44; 467B
        .byte $85,$FB,$AD,$D5,$44,$85,$FC,$A0,$00,$B9,$FD,$00,$91,$FB,$C8,$C0; 468B
        .byte $02,$D0,$F6,$18,$A9,$02,$65,$FB,$85,$FB,$90,$02,$E6,$FC,$18,$A9; 469B
        .byte $02,$6D,$8C,$44,$8D,$8C,$44,$A5,$FB,$85,$FD,$A5,$FC,$85,$FE,$AD; 46AB
        .byte $D2,$44,$85,$FB,$AD,$D3,$44,$85,$FC,$AD,$D6,$44,$85,$2A,$A9,$00; 46BB
        .byte $8D,$B6,$44,$4C,$9E,$45,$A9,$05,$8D,$37,$20,$A0,$00,$B9,$A6,$0F; 46CB
        .byte $91,$FD,$C8,$C0,$01,$D0,$F6,$EE,$8C,$44,$20,$44,$4C,$A9,$0C,$85; 46DB
        .byte $FD,$A9,$45,$85,$FE,$A9,$02,$85,$28,$20,$3C,$4A,$20,$8A,$4C,$A9; 46EB
        .byte $00,$C5,$28,$F0,$07,$B0,$02,$90,$00,$4C,$F6,$48,$A9,$01,$CD,$C0; 46FB
        .byte $44,$F0,$04,$B0,$05,$90,$03,$4C,$5B,$45,$20,$44,$4C,$A9,$1B,$85; 470B
        .byte $FD,$A9,$45,$85,$FE,$A9,$04,$85,$28,$20,$3C,$4A,$20,$8A,$4C,$A9; 471B
        .byte $00,$C5,$28,$F0,$07,$B0,$02,$90,$00,$4C,$FE,$47,$20,$44,$4C,$A9; 472B
        .byte $12,$85,$FD,$A9,$45,$85,$FE,$A9,$03,$85,$28,$20,$3C,$4A,$20,$8A; 473B
        .byte $4C,$A9,$00,$C5,$28,$F0,$04,$B0,$2C,$90,$2A,$20,$44,$4C,$A9,$27; 474B
        .byte $85,$FD,$A9,$45,$85,$FE,$A9,$06,$85,$28,$20,$3C,$4A,$20,$8A,$4C; 475B
        .byte $A9,$00,$C5,$28,$F0,$07,$B0,$02,$90,$00,$4C,$92,$49,$A9,$C5,$8D; 476B
        .byte $5D,$1F,$4C,$DD,$48,$A9,$D3,$8D,$5D,$1F,$18,$AD,$13,$45,$6D,$AC; 477B
        .byte $44,$8D,$AC,$44,$AD,$14,$45,$6D,$AD,$44,$8D,$AD,$44,$18,$AD,$16; 478B
        .byte $45,$6D,$AC,$44,$8D,$AC,$44,$AD,$17,$45,$6D,$AD,$44,$8D,$AD,$44; 479B
        .byte $18,$AD,$19,$45,$6D,$AC,$44,$8D,$AC,$44,$AD,$1A,$45,$6D,$AD,$44; 47AB
        .byte $8D,$AD,$44,$AD,$AD,$44,$CD,$14,$45,$F0,$04,$B0,$0E,$90,$0C,$AD; 47BB
        .byte $AC,$44,$CD,$13,$45,$F0,$1C,$B0,$02,$90,$00,$AD,$AD,$44,$CD,$1A; 47CB
        .byte $45,$F0,$04,$B0,$11,$90,$0F,$AD,$AC,$44,$CD,$19,$45,$F0,$04,$B0; 47DB
        .byte $05,$90,$03,$4C,$5B,$45,$AD,$AC,$44,$8D,$5E,$1F,$AD,$AD,$44,$8D; 47EB
        .byte $5F,$1F,$60,$A9,$B5,$8D,$5D,$1F,$AD,$10,$17,$CD,$20,$45,$F0,$04; 47FB
        .byte $B0,$0E,$90,$0C,$AD,$0F,$17,$CD,$1F,$45,$F0,$1F,$B0,$02,$90,$00; 480B
        .byte $20,$C5,$51,$AD,$DA,$44,$CD,$20,$45,$F0,$04,$B0,$C6,$90,$C4,$AD; 481B
        .byte $D9,$44,$CD,$1F,$45,$F0,$04,$B0,$BA,$90,$B8,$AD,$10,$17,$CD,$1D; 482B
        .byte $45,$F0,$04,$B0,$0E,$90,$0C,$AD,$0F,$17,$CD,$1C,$45,$F0,$A4,$B0; 483B
        .byte $02,$90,$00,$AD,$12,$17,$CD,$23,$45,$F0,$04,$B0,$1E,$90,$94,$AD; 484B
        .byte $11,$17,$CD,$22,$45,$F0,$04,$B0,$12,$90,$88,$A9,$53,$CD,$8D,$44; 485B
        .byte $F0,$04,$B0,$43,$90,$41,$A9,$01,$8D,$AE,$44,$AD,$5C,$1F,$CD,$1D; 486B
        .byte $45,$F0,$04,$B0,$0E,$90,$30,$AD,$5B,$1F,$CD,$1C,$45,$F0,$04,$B0; 487B
        .byte $02,$90,$24,$AD,$1C,$45,$8D,$AC,$44,$AD,$1C,$45,$8D,$3B,$20,$AD; 488B
        .byte $12,$17,$CD,$26,$45,$F0,$04,$B0,$39,$90,$0C,$AD,$11,$17,$CD,$25; 489B
        .byte $45,$F0,$07,$B0,$2D,$90,$00,$4C,$5B,$45,$20,$44,$4C,$A9,$1B,$85; 48AB
        .byte $FD,$A9,$45,$85,$FE,$20,$29,$4C,$AD,$1C,$45,$8D,$3B,$20,$20,$44; 48BB
        .byte $4C,$A9,$1B,$85,$FD,$A9,$45,$85,$FE,$20,$36,$4C,$AD,$1C,$45,$8D; 48CB
        .byte $3C,$20,$AD,$AC,$44,$8D,$5E,$1F,$AD,$3B,$20,$8D,$5F,$1F,$AD,$3C; 48DB
        .byte $20,$8D,$60,$1F,$AD,$AE,$44,$8D,$61,$1F,$60,$A9,$A4,$8D,$5D,$1F; 48EB
        .byte $AD,$12,$17,$CD,$0E,$45,$F0,$04,$B0,$AD,$90,$0C,$AD,$11,$17,$CD; 48FB
        .byte $0D,$45,$F0,$04,$B0,$A1,$90,$00,$18,$AD,$0D,$45,$6D,$AC,$44,$8D; 490B
        .byte $AC,$44,$AD,$0E,$45,$6D,$AD,$44,$8D,$AD,$44,$18,$AD,$10,$45,$6D; 491B
        .byte $AC,$44,$8D,$AC,$44,$AD,$11,$45,$6D,$AD,$44,$8D,$AD,$44,$A9,$5D; 492B
        .byte $85,$FD,$A9,$1F,$85,$FE,$E6,$FD,$D0,$02,$E6,$FE,$A0,$00,$B9,$AC; 493B
        .byte $44,$91,$FD,$C8,$C0,$02,$D0,$F6,$18,$A9,$02,$65,$FD,$85,$FD,$90; 494B
        .byte $02,$E6,$FE,$A0,$00,$B9,$0F,$17,$91,$FD,$C8,$C0,$01,$D0,$F6,$AD; 495B
        .byte $12,$17,$CD,$11,$45,$F0,$04,$B0,$1A,$90,$0C,$AD,$11,$17,$CD,$10; 496B
        .byte $45,$F0,$04,$B0,$0E,$90,$00,$A0,$00,$B9,$AE,$0F,$91,$FD,$C8,$C0; 497B
        .byte $01,$D0,$F6,$60,$4C,$78,$47,$A9,$E3,$8D,$5D,$1F,$AD,$12,$17,$CD; 498B
        .byte $29,$45,$F0,$04,$B0,$0E,$90,$24,$AD,$11,$17,$CD,$28,$45,$F0,$1C; 499B
        .byte $B0,$02,$90,$18,$AD,$12,$17,$CD,$2C,$45,$F0,$04,$B0,$D6,$90,$0C; 49AB
        .byte $AD,$11,$17,$CD,$2B,$45,$F0,$04,$B0,$CA,$90,$00,$18,$AD,$28,$45; 49BB
        .byte $6D,$AC,$44,$8D,$AC,$44,$AD,$29,$45,$6D,$AD,$44,$8D,$AD,$44,$18; 49CB
        .byte $AD,$2B,$45,$6D,$AC,$44,$8D,$AC,$44,$AD,$2C,$45,$6D,$AD,$44,$8D; 49DB
        .byte $AD,$44,$18,$AD,$2E,$45,$6D,$AC,$44,$8D,$AC,$44,$AD,$2F,$45,$6D; 49EB
        .byte $AD,$44,$8D,$AD,$44,$18,$AD,$31,$45,$6D,$AC,$44,$8D,$AC,$44,$AD; 49FB
        .byte $32,$45,$6D,$AD,$44,$8D,$AD,$44,$18,$AD,$34,$45,$6D,$AC,$44,$8D; 4A0B
        .byte $AC,$44,$AD,$35,$45,$6D,$AD,$44,$8D,$AD,$44,$18,$AD,$37,$45,$6D; 4A1B
        .byte $AC,$44,$8D,$AC,$44,$AD,$38,$45,$6D,$AD,$44,$8D,$AD,$44,$4C,$F1; 4A2B
        .byte $47                       ; 4A3B

L4A3C:
        lda  #<D448D                    ; 4A3C  A9 8D
        sta  PTR1                       ; 4A3E  85 FB
        lda  #>D448D                    ; 4A40  A9 44
        sta  PTR1H                      ; 4A42  85 FC

L4A44:
        lda  $00                        ; 4A44  A5 00
        sta  TMP2A                      ; 4A46  85 2A
        lda  PTR2                       ; 4A48  A5 FD
        sta  D44D4                      ; 4A4A  8D D4 44
        lda  PTR2H                      ; 4A4D  A5 FE
        sta  D44D5                      ; 4A4F  8D D5 44
        lda  RESULT                     ; 4A52  A5 28
        sta  TMP29                      ; 4A54  85 29

L4A56:
        ldy  #$00                       ; 4A56  A0 00

L4A58:
        lda  K_FF,y                     ; 4A58  B9 A6 0F
        cmp  (PTR1),y                   ; 4A5B  D1 FB
        beq  L4A63                      ; 4A5D  F0 04
        bcs  L4A6F                      ; 4A5F  B0 0E
        bcc  L4A6F                      ; 4A61  90 0C

L4A63:
        iny                             ; 4A63  C8
        cpy  #$01                       ; 4A64  C0 01
        bne  L4A58                      ; 4A66  D0 F0
        beq  L4A6A                      ; 4A68  F0 00

L4A6A:
        lda  #$01                       ; 4A6A  A9 01
        sta  RESULT                     ; 4A6C  85 28
        rts                             ; 4A6E  60

L4A6F:
        ldy  #$00                       ; 4A6F  A0 00

L4A71:
        lda  D44DD,y                    ; 4A71  B9 DD 44
        cmp  (PTR1),y                   ; 4A74  D1 FB
        beq  L4A7C                      ; 4A76  F0 04
        bcs  L4AB8                      ; 4A78  B0 3E
        bcc  L4AB8                      ; 4A7A  90 3C

L4A7C:
        iny                             ; 4A7C  C8
        cpy  #$02                       ; 4A7D  C0 02
        bne  L4A71                      ; 4A7F  D0 F0
        beq  L4A83                      ; 4A81  F0 00

L4A83:
        clc                             ; 4A83  18
        lda  #$01                       ; 4A84  A9 01
        adc  D44E1                      ; 4A86  6D E1 44
        sta  D44E1                      ; 4A89  8D E1 44
        bcc  L4A91                      ; 4A8C  90 03
        inc  D44E2                      ; 4A8E  EE E2 44

L4A91:
        lda  #<D44E1                    ; 4A91  A9 E1
        sta  D44D7                      ; 4A93  8D D7 44
        lda  #>D44E1                    ; 4A96  A9 44
        sta  D44D8                      ; 4A98  8D D8 44
        ldy  #$00                       ; 4A9B  A0 00

L4A9D:
        lda  D44DD,y                    ; 4A9D  B9 DD 44
        sta  D44C8,y                    ; 4AA0  99 C8 44
        iny                             ; 4AA3  C8
        cpy  #$02                       ; 4AA4  C0 02
        bne  L4A9D                      ; 4AA6  D0 F5

L4AA8:
        inc  TMP2A                      ; 4AA8  E6 2A
        clc                             ; 4AAA  18
        lda  #$02                       ; 4AAB  A9 02
        adc  PTR1                       ; 4AAD  65 FB
        sta  PTR1                       ; 4AAF  85 FB
        bcc  L4AB5                      ; 4AB1  90 02
        inc  PTR1H                      ; 4AB3  E6 FC

L4AB5:
        jmp  L4A56                      ; 4AB5  4C 56 4A

L4AB8:
        ldy  #$00                       ; 4AB8  A0 00

L4ABA:
        lda  D44DF,y                    ; 4ABA  B9 DF 44
        cmp  (PTR1),y                   ; 4ABD  D1 FB
        beq  L4AC5                      ; 4ABF  F0 04
        bcs  L4AF4                      ; 4AC1  B0 31
        bcc  L4AF4                      ; 4AC3  90 2F

L4AC5:
        iny                             ; 4AC5  C8
        cpy  #$02                       ; 4AC6  C0 02
        bne  L4ABA                      ; 4AC8  D0 F0
        beq  L4ACC                      ; 4ACA  F0 00

L4ACC:
        clc                             ; 4ACC  18
        lda  #$01                       ; 4ACD  A9 01
        adc  D44E3                      ; 4ACF  6D E3 44
        sta  D44E3                      ; 4AD2  8D E3 44
        bcc  L4ADA                      ; 4AD5  90 03
        inc  D44E4                      ; 4AD7  EE E4 44

L4ADA:
        lda  #<D44E3                    ; 4ADA  A9 E3
        sta  D44D7                      ; 4ADC  8D D7 44
        lda  #>D44E3                    ; 4ADF  A9 44
        sta  D44D8                      ; 4AE1  8D D8 44
        ldy  #$00                       ; 4AE4  A0 00

L4AE6:
        lda  D44DF,y                    ; 4AE6  B9 DF 44
        sta  D44C8,y                    ; 4AE9  99 C8 44
        iny                             ; 4AEC  C8
        cpy  #$02                       ; 4AED  C0 02
        bne  L4AE6                      ; 4AEF  D0 F5
        jmp  L4AA8                      ; 4AF1  4C A8 4A

L4AF4:
        ldy  #$00                       ; 4AF4  A0 00

L4AF6:
        lda  K_LPAREN,y                 ; 4AF6  B9 9A 0F
        cmp  (PTR1),y                   ; 4AF9  D1 FB
        beq  L4B01                      ; 4AFB  F0 04
        bcs  L4B08                      ; 4AFD  B0 09
        bcc  L4B08                      ; 4AFF  90 07

L4B01:
        iny                             ; 4B01  C8
        cpy  #$01                       ; 4B02  C0 01
        bne  L4AF6                      ; 4B04  D0 F0
        beq  L4B0B                      ; 4B06  F0 03

L4B08:
        jmp  L4B83                      ; 4B08  4C 83 4B

L4B0B:
        lda  #$00                       ; 4B0B  A9 00
        cmp  TMP2A                      ; 4B0D  C5 2A
        beq  L4B15                      ; 4B0F  F0 04
        bcs  L4B1F                      ; 4B11  B0 0C
        bcc  L4B1F                      ; 4B13  90 0A

L4B15:
        lda  #$00                       ; 4B15  A9 00
        sta  RESULT                     ; 4B17  85 28
        lda  #$01                       ; 4B19  A9 01
        sta  D44C0                      ; 4B1B  8D C0 44
        rts                             ; 4B1E  60

L4B1F:
        lda  #$00                       ; 4B1F  A9 00
        sta  TMP2A                      ; 4B21  85 2A
        lda  D44D7                      ; 4B23  AD D7 44
        sta  PTR2                       ; 4B26  85 FD
        lda  D44D8                      ; 4B28  AD D8 44
        sta  PTR2H                      ; 4B2B  85 FE
        ldy  #$00                       ; 4B2D  A0 00

L4B2F:
        lda  (PTR2),y                   ; 4B2F  B1 FD
        sta  D44D9,y                    ; 4B31  99 D9 44
        iny                             ; 4B34  C8
        cpy  #$02                       ; 4B35  C0 02
        bne  L4B2F                      ; 4B37  D0 F6
        inc  PTR1                       ; 4B39  E6 FB
        bne  L4B3F                      ; 4B3B  D0 02
        inc  PTR1H                      ; 4B3D  E6 FC

L4B3F:
        ldy  #$00                       ; 4B3F  A0 00

L4B41:
        lda  (PTR1),y                   ; 4B41  B1 FB
        sta  D44DB,y                    ; 4B43  99 DB 44
        iny                             ; 4B46  C8
        cpy  #$02                       ; 4B47  C0 02
        bne  L4B41                      ; 4B49  D0 F6
        clc                             ; 4B4B  18
        lda  #$02                       ; 4B4C  A9 02
        adc  PTR1                       ; 4B4E  65 FB
        sta  PTR1                       ; 4B50  85 FB
        bcc  L4B56                      ; 4B52  90 02
        inc  PTR1H                      ; 4B54  E6 FC

L4B56:
        clc                             ; 4B56  18
        lda  D44D9                      ; 4B57  AD D9 44
        adc  D44DB                      ; 4B5A  6D DB 44
        sta  D44DB                      ; 4B5D  8D DB 44
        lda  D44DA                      ; 4B60  AD DA 44
        adc  D44DC                      ; 4B63  6D DC 44
        sta  D44DC                      ; 4B66  8D DC 44
        lda  D44DB                      ; 4B69  AD DB 44
        bne  L4B71                      ; 4B6C  D0 03
        dec  D44DC                      ; 4B6E  CE DC 44

L4B71:
        dec  D44DB                      ; 4B71  CE DB 44

L4B74:
        ldy  #$00                       ; 4B74  A0 00

L4B76:
        lda  D44DB,y                    ; 4B76  B9 DB 44
        sta  (PTR2),y                   ; 4B79  91 FD
        iny                             ; 4B7B  C8
        cpy  #$02                       ; 4B7C  C0 02
        bne  L4B76                      ; 4B7E  D0 F6
        jmp  L4A56                      ; 4B80  4C 56 4A

L4B83:
        ldy  #$00                       ; 4B83  A0 00

L4B85:
        lda  D4506,y                    ; 4B85  B9 06 45
        cmp  (PTR1),y                   ; 4B88  D1 FB
        beq  L4B90                      ; 4B8A  F0 04
        bcs  L4B97                      ; 4B8C  B0 09
        bcc  L4B97                      ; 4B8E  90 07

L4B90:
        iny                             ; 4B90  C8
        cpy  #$01                       ; 4B91  C0 01
        bne  L4B85                      ; 4B93  D0 F0
        beq  L4BAB                      ; 4B95  F0 14

L4B97:
        ldy  #$00                       ; 4B97  A0 00

L4B99:
        lda  K_01+1,y                   ; 4B99  B9 AF 0F
        cmp  (PTR1),y                   ; 4B9C  D1 FB
        beq  L4BA4                      ; 4B9E  F0 04
        bcs  L4BB7                      ; 4BA0  B0 15
        bcc  L4BB7                      ; 4BA2  90 13

L4BA4:
        iny                             ; 4BA4  C8
        cpy  #$01                       ; 4BA5  C0 01
        bne  L4B99                      ; 4BA7  D0 F0
        beq  L4BAB                      ; 4BA9  F0 00

L4BAB:
        lda  #$01                       ; 4BAB  A9 01
        cmp  D44AF                      ; 4BAD  CD AF 44
        beq  L4BB6                      ; 4BB0  F0 04
        bcs  L4BB7                      ; 4BB2  B0 03
        bcc  L4BB7                      ; 4BB4  90 01

L4BB6:
        rts                             ; 4BB6  60

L4BB7:
        lda  D44D4                      ; 4BB7  AD D4 44
        sta  PTR2                       ; 4BBA  85 FD
        lda  D44D5                      ; 4BBC  AD D5 44
        sta  PTR2H                      ; 4BBF  85 FE
        lda  TMP29                      ; 4BC1  A5 29
        sta  RESULT                     ; 4BC3  85 28

L4BC5:
        ldy  #$00                       ; 4BC5  A0 00

L4BC7:
        lda  (PTR1),y                   ; 4BC7  B1 FB
        cmp  (PTR2),y                   ; 4BC9  D1 FD
        beq  L4BD1                      ; 4BCB  F0 04
        bcs  L4BD8                      ; 4BCD  B0 09
        bcc  L4BD8                      ; 4BCF  90 07

L4BD1:
        iny                             ; 4BD1  C8
        cpy  #$01                       ; 4BD2  C0 01
        bne  L4BC7                      ; 4BD4  D0 F1
        beq  L4BEE                      ; 4BD6  F0 16

L4BD8:
        inc  PTR2                       ; 4BD8  E6 FD
        bne  L4BDE                      ; 4BDA  D0 02
        inc  PTR2H                      ; 4BDC  E6 FE

L4BDE:
        clc                             ; 4BDE  18
        lda  #$02                       ; 4BDF  A9 02
        adc  PTR2                       ; 4BE1  65 FD
        sta  PTR2                       ; 4BE3  85 FD
        bcc  L4BE9                      ; 4BE5  90 02
        inc  PTR2H                      ; 4BE7  E6 FE

L4BE9:
        dec  RESULT                     ; 4BE9  C6 28
        bne  L4BC5                      ; 4BEB  D0 D8
        rts                             ; 4BED  60

L4BEE:
        inc  PTR1                       ; 4BEE  E6 FB
        bne  L4BF4                      ; 4BF0  D0 02
        inc  PTR1H                      ; 4BF2  E6 FC

L4BF4:
        inc  TMP2A                      ; 4BF4  E6 2A
        ldy  #$00                       ; 4BF6  A0 00

L4BF8:
        lda  (PTR2),y                   ; 4BF8  B1 FD
        sta  D44C8,y                    ; 4BFA  99 C8 44
        iny                             ; 4BFD  C8
        cpy  #$01                       ; 4BFE  C0 01
        bne  L4BF8                      ; 4C00  D0 F6
        inc  PTR2                       ; 4C02  E6 FD
        bne  L4C08                      ; 4C04  D0 02
        inc  PTR2H                      ; 4C06  E6 FE

L4C08:
        lda  PTR2                       ; 4C08  A5 FD
        sta  D44D7                      ; 4C0A  8D D7 44
        lda  PTR2H                      ; 4C0D  A5 FE
        sta  D44D8                      ; 4C0F  8D D8 44
        ldy  #$00                       ; 4C12  A0 00

L4C14:
        lda  (PTR2),y                   ; 4C14  B1 FD
        sta  D44DB,y                    ; 4C16  99 DB 44
        iny                             ; 4C19  C8
        cpy  #$02                       ; 4C1A  C0 02
        bne  L4C14                      ; 4C1C  D0 F6
        inc  D44DB                      ; 4C1E  EE DB 44
        bne  L4C26                      ; 4C21  D0 03
        inc  D44DC                      ; 4C23  EE DC 44

L4C26:
        jmp  L4B74                      ; 4C26  4C 74 4B

L4C29:
        lda  #$0D                       ; 4C29  A9 0D
        sta  RESULT                     ; 4C2B  85 28
        lda  #$01                       ; 4C2D  A9 01
        sta  D44AF                      ; 4C2F  8D AF 44
        jsr  L4A3C                      ; 4C32  20 3C 4A
        rts                             ; 4C35  60

L4C36:
        inc  PTR1                       ; 4C36  E6 FB
        bne  L4C3C                      ; 4C38  D0 02
        inc  PTR1H                      ; 4C3A  E6 FC

L4C3C:
        lda  #$0D                       ; 4C3C  A9 0D
        sta  RESULT                     ; 4C3E  85 28
        jsr  L4A44                      ; 4C40  20 44 4A
        rts                             ; 4C43  60

L4C44:
        lda  #$1C                       ; 4C44  A9 1C
        sta  RESULT                     ; 4C46  85 28
        lda  #<EDIT_CHAR_COUNTS         ; 4C48  A9 E5
        sta  PTR2                       ; 4C4A  85 FD
        lda  #>EDIT_CHAR_COUNTS         ; 4C4C  A9 44
        sta  PTR2H                      ; 4C4E  85 FE
        lda  K_WORD_0                   ; 4C50  AD 0F 17
        sta  D44E1                      ; 4C53  8D E1 44
        lda  K_WORD_0+1                 ; 4C56  AD 10 17
        sta  D44E2                      ; 4C59  8D E2 44
        lda  K_WORD_0                   ; 4C5C  AD 0F 17
        sta  D44E3                      ; 4C5F  8D E3 44
        lda  K_WORD_0+1                 ; 4C62  AD 10 17
        sta  D44E4                      ; 4C65  8D E4 44

L4C68:
        inc  PTR2                       ; 4C68  E6 FD
        bne  L4C6E                      ; 4C6A  D0 02
        inc  PTR2H                      ; 4C6C  E6 FE

L4C6E:
        ldy  #$00                       ; 4C6E  A0 00

L4C70:
        lda  K_WORD_0,y                 ; 4C70  B9 0F 17
        sta  (PTR2),y                   ; 4C73  91 FD
        iny                             ; 4C75  C8
        cpy  #$02                       ; 4C76  C0 02
        bne  L4C70                      ; 4C78  D0 F6
        clc                             ; 4C7A  18
        lda  #$02                       ; 4C7B  A9 02
        adc  PTR2                       ; 4C7D  65 FD
        sta  PTR2                       ; 4C7F  85 FD
        bcc  L4C85                      ; 4C81  90 02
        inc  PTR2H                      ; 4C83  E6 FE

L4C85:
        dec  RESULT                     ; 4C85  C6 28
        bne  L4C68                      ; 4C87  D0 DF
        rts                             ; 4C89  60
        .byte $18,$AD,$E1,$44,$6D,$E3,$44,$8D,$E3,$44,$AD,$E2,$44,$6D,$E4,$44; 4C8A
        .byte $8D,$E4,$44,$AD,$E4,$44,$CD,$10,$17,$F0,$04,$B0,$0E,$90,$0C,$AD; 4C9A
        .byte $E3,$44,$CD,$0F,$17,$F0,$08,$B0,$02,$90,$00,$A9,$00,$85,$28,$60; 4CAA
D4CBA:
        .byte $00                       ; 4CBA
D4CBB:
        .byte $00                       ; 4CBB
D4CBC:
        .byte $90                       ; 4CBC
D4CBD:
        .byte $FF                       ; 4CBD
D4CBE:
        .byte $00                       ; 4CBE
D4CBF:
        .byte $00                       ; 4CBF
D4CC0:
        .byte $00                       ; 4CC0

; PIC_EDIT_CHECK: validate a $C5 picture (character counts in
; EDIT_CHAR_COUNTS, positions of + - $ . ,) and compute its flag byte
; (PIC header +4): $01 leading symbol, $02 two different leading symbols,
; $04 has 9, $08 has *, $10 has Z, $20/$40/$80 floating $ / - / +.
; RESULT = 0: invalid picture.
PIC_EDIT_CHECK:
        lda  PTR1                       ; 4CC1  A5 FB
        sta  D4CBA                      ; 4CC3  8D BA 4C
        lda  PTR1H                      ; 4CC6  A5 FC
        sta  D4CBB                      ; 4CC8  8D BB 4C
        ldy  #$00                       ; 4CCB  A0 00
        lda  #$00                       ; 4CCD  A9 00

L4CCF:
        sta  D448C,y                    ; 4CCF  99 8C 44
        iny                             ; 4CD2  C8
        cpy  #$3E                       ; 4CD3  C0 3E
        bne  L4CCF                      ; 4CD5  D0 F8
        ldy  #$00                       ; 4CD7  A0 00

L4CD9:
        lda  (PTR1),y                   ; 4CD9  B1 FB
        sta  a:RESULT,y                 ; 4CDB  99 28 00
        iny                             ; 4CDE  C8
        cpy  #$01                       ; 4CDF  C0 01
        bne  L4CD9                      ; 4CE1  D0 F6
        lda  #$0F                       ; 4CE3  A9 0F
        and  RESULT                     ; 4CE5  25 28
        sta  RESULT                     ; 4CE7  85 28
        lda  RESULT                     ; 4CE9  A5 28
        sta  D4CBC                      ; 4CEB  8D BC 4C
        ldy  #$00                       ; 4CEE  A0 00

L4CF0:
        lda  (PTR1),y                   ; 4CF0  B1 FB
        sta  TK_ENTRY,y                 ; 4CF2  99 5D 1F
        iny                             ; 4CF5  C8
        cpy  RESULT                     ; 4CF6  C4 28
        bne  L4CF0                      ; 4CF8  D0 F6
        clc                             ; 4CFA  18
        lda  RESULT                     ; 4CFB  A5 28
        adc  PTR1                       ; 4CFD  65 FB
        sta  PTR1                       ; 4CFF  85 FB
        bcc  L4D05                      ; 4D01  90 02
        inc  PTR1H                      ; 4D03  E6 FC

L4D05:
        ldy  #$00                       ; 4D05  A0 00

L4D07:
        lda  (PTR1),y                   ; 4D07  B1 FB
        sta  D448C,y                    ; 4D09  99 8C 44
        iny                             ; 4D0C  C8
        cpy  #$20                       ; 4D0D  C0 20
        bne  L4D07                      ; 4D0F  D0 F6
        lda  #$00                       ; 4D11  A9 00
        sta  WORK_1698                  ; 4D13  8D 98 16
        jsr  L4C44                      ; 4D16  20 44 4C
        lda  #<EDIT_CHAR_COUNTS         ; 4D19  A9 E5
        sta  PTR2                       ; 4D1B  85 FD
        lda  #>EDIT_CHAR_COUNTS         ; 4D1D  A9 44
        sta  PTR2H                      ; 4D1F  85 FE
        lda  #$0D                       ; 4D21  A9 0D
        sta  RESULT                     ; 4D23  85 28
        jsr  L4A3C                      ; 4D25  20 3C 4A
        lda  #$00                       ; 4D28  A9 00
        cmp  RESULT                     ; 4D2A  C5 28
        beq  L4D32                      ; 4D2C  F0 04
        bcs  L4D37                      ; 4D2E  B0 07
        bcc  L4D37                      ; 4D30  90 05

L4D32:
        lda  #$00                       ; 4D32  A9 00
        sta  RESULT                     ; 4D34  85 28
        rts                             ; 4D36  60

L4D37:
        lda  D44EF                      ; 4D37  AD EF 44
        sta  PTR1                       ; 4D3A  85 FB
        lda  D44F0                      ; 4D3C  AD F0 44
        sta  PTR1H                      ; 4D3F  85 FC
        lda  K_WORD_1+1                 ; 4D41  AD 12 17
        cmp  PTR1H                      ; 4D44  C5 FC
        beq  L4D4C                      ; 4D46  F0 04
        bcs  L4D60                      ; 4D48  B0 16
        bcc  L4D57                      ; 4D4A  90 0B

L4D4C:
        lda  K_WORD_1                   ; 4D4C  AD 11 17
        cmp  PTR1                       ; 4D4F  C5 FB
        beq  L4D57                      ; 4D51  F0 04
        bcs  L4D60                      ; 4D53  B0 0B
        bcc  L4D57                      ; 4D55  90 00

L4D57:
        clc                             ; 4D57  18
        lda  #$04                       ; 4D58  A9 04
        adc  WORK_1698                  ; 4D5A  6D 98 16
        sta  WORK_1698                  ; 4D5D  8D 98 16

L4D60:
        clc                             ; 4D60  18
        lda  D44F8                      ; 4D61  AD F8 44
        adc  PTR1                       ; 4D64  65 FB
        sta  PTR1                       ; 4D66  85 FB
        lda  D44F9                      ; 4D68  AD F9 44
        adc  PTR1H                      ; 4D6B  65 FC
        sta  PTR1H                      ; 4D6D  85 FC
        clc                             ; 4D6F  18
        lda  D44FB                      ; 4D70  AD FB 44
        adc  PTR1                       ; 4D73  65 FB
        sta  PTR1                       ; 4D75  85 FB
        lda  D44FC                      ; 4D77  AD FC 44
        adc  PTR1H                      ; 4D7A  65 FC
        sta  PTR1H                      ; 4D7C  85 FC
        lda  K_WORD_1+1                 ; 4D7E  AD 12 17
        cmp  PTR1H                      ; 4D81  C5 FC
        beq  L4D89                      ; 4D83  F0 04
        bcs  L4D94                      ; 4D85  B0 0D
        bcc  L4DDC                      ; 4D87  90 53

L4D89:
        lda  K_WORD_1                   ; 4D89  AD 11 17
        cmp  PTR1                       ; 4D8C  C5 FB
        beq  L4DDC                      ; 4D8E  F0 4C
        bcs  L4D94                      ; 4D90  B0 02
        bcc  L4DDC                      ; 4D92  90 48

L4D94:
        lda  K_WORD_1+1                 ; 4D94  AD 12 17
        cmp  D44FF                      ; 4D97  CD FF 44
        beq  L4DA0                      ; 4D9A  F0 04
        bcs  L4DAC                      ; 4D9C  B0 0E
        bcc  L4DDC                      ; 4D9E  90 3C

L4DA0:
        lda  K_WORD_1                   ; 4DA0  AD 11 17
        cmp  D44FE                      ; 4DA3  CD FE 44
        beq  L4DAC                      ; 4DA6  F0 04
        bcs  L4DAC                      ; 4DA8  B0 02
        bcc  L4DDC                      ; 4DAA  90 30

L4DAC:
        lda  K_WORD_1+1                 ; 4DAC  AD 12 17
        cmp  D4502                      ; 4DAF  CD 02 45
        beq  L4DB8                      ; 4DB2  F0 04
        bcs  L4DC4                      ; 4DB4  B0 0E
        bcc  L4DDC                      ; 4DB6  90 24

L4DB8:
        lda  K_WORD_1                   ; 4DB8  AD 11 17
        cmp  D4501                      ; 4DBB  CD 01 45
        beq  L4DC4                      ; 4DBE  F0 04
        bcs  L4DC4                      ; 4DC0  B0 02
        bcc  L4DDC                      ; 4DC2  90 18

L4DC4:
        lda  K_WORD_1+1                 ; 4DC4  AD 12 17
        cmp  D450B                      ; 4DC7  CD 0B 45
        beq  L4DD0                      ; 4DCA  F0 04
        bcs  L4E04                      ; 4DCC  B0 36
        bcc  L4DDC                      ; 4DCE  90 0C

L4DD0:
        lda  K_WORD_1                   ; 4DD0  AD 11 17
        cmp  D450A                      ; 4DD3  CD 0A 45
        beq  L4E04                      ; 4DD6  F0 2C
        bcs  L4E04                      ; 4DD8  B0 2A
        bcc  L4DDC                      ; 4DDA  90 00

L4DDC:
        jsr  L5093                      ; 4DDC  20 93 50
        lda  #$00                       ; 4DDF  A9 00
        cmp  RESULT                     ; 4DE1  C5 28
        beq  L4E04                      ; 4DE3  F0 1F
        bcs  L4DE9                      ; 4DE5  B0 02
        bcc  L4DE9                      ; 4DE7  90 00

L4DE9:
        jsr  L500C                      ; 4DE9  20 0C 50
        lda  D4CBE                      ; 4DEC  AD BE 4C
        cmp  D44AD                      ; 4DEF  CD AD 44
        beq  L4DF8                      ; 4DF2  F0 04
        bcs  L4E07                      ; 4DF4  B0 11
        bcc  L4E04                      ; 4DF6  90 0C

L4DF8:
        lda  D4CBD                      ; 4DF8  AD BD 4C
        cmp  D44AC                      ; 4DFB  CD AC 44
        beq  L4E07                      ; 4DFE  F0 07
        bcs  L4E07                      ; 4E00  B0 05
        bcc  L4E04                      ; 4E02  90 00

L4E04:
        jmp  L4D32                      ; 4E04  4C 32 4D

L4E07:
        jsr  L4C44                      ; 4E07  20 44 4C
        lda  #<EDIT_CHAR_COUNTS         ; 4E0A  A9 E5
        sta  PTR2                       ; 4E0C  85 FD
        lda  #>EDIT_CHAR_COUNTS         ; 4E0E  A9 44
        sta  PTR2H                      ; 4E10  85 FE
        jsr  L4C29                      ; 4E12  20 29 4C
        lda  D44F8                      ; 4E15  AD F8 44
        sta  PTR2                       ; 4E18  85 FD
        lda  D44F9                      ; 4E1A  AD F9 44
        sta  PTR2H                      ; 4E1D  85 FE
        clc                             ; 4E1F  18
        lda  D44EF                      ; 4E20  AD EF 44
        adc  PTR2                       ; 4E23  65 FD
        sta  PTR2                       ; 4E25  85 FD
        lda  D44F0                      ; 4E27  AD F0 44
        adc  PTR2H                      ; 4E2A  65 FE
        sta  PTR2H                      ; 4E2C  85 FE
        clc                             ; 4E2E  18
        lda  D44FB                      ; 4E2F  AD FB 44
        adc  PTR2                       ; 4E32  65 FD
        sta  PTR2                       ; 4E34  85 FD
        lda  D44FC                      ; 4E36  AD FC 44
        adc  PTR2H                      ; 4E39  65 FE
        sta  PTR2H                      ; 4E3B  85 FE
        lda  #$01                       ; 4E3D  A9 01
        cmp  D44C5                      ; 4E3F  CD C5 44
        beq  L4E48                      ; 4E42  F0 04
        bcs  L4EC5                      ; 4E44  B0 7F
        bcc  L4EC5                      ; 4E46  90 7D

L4E48:
        lda  K_WORD_1+1                 ; 4E48  AD 12 17
        cmp  D450B                      ; 4E4B  CD 0B 45
        beq  L4E54                      ; 4E4E  F0 04
        bcs  L4E6F                      ; 4E50  B0 1D
        bcc  L4E60                      ; 4E52  90 0C

L4E54:
        lda  K_WORD_1                   ; 4E54  AD 11 17
        cmp  D450A                      ; 4E57  CD 0A 45
        beq  L4E6F                      ; 4E5A  F0 13
        bcs  L4E6F                      ; 4E5C  B0 11
        bcc  L4E60                      ; 4E5E  90 00

L4E60:
        clc                             ; 4E60  18
        lda  D450A                      ; 4E61  AD 0A 45
        adc  PTR2                       ; 4E64  65 FD
        sta  PTR2                       ; 4E66  85 FD
        lda  D450B                      ; 4E68  AD 0B 45
        adc  PTR2H                      ; 4E6B  65 FE
        sta  PTR2H                      ; 4E6D  85 FE

L4E6F:
        lda  K_WORD_1+1                 ; 4E6F  AD 12 17
        cmp  D44FF                      ; 4E72  CD FF 44
        beq  L4E7B                      ; 4E75  F0 04
        bcs  L4E96                      ; 4E77  B0 1D
        bcc  L4E87                      ; 4E79  90 0C

L4E7B:
        lda  K_WORD_1                   ; 4E7B  AD 11 17
        cmp  D44FE                      ; 4E7E  CD FE 44
        beq  L4E96                      ; 4E81  F0 13
        bcs  L4E96                      ; 4E83  B0 11
        bcc  L4E87                      ; 4E85  90 00

L4E87:
        clc                             ; 4E87  18
        lda  D44FE                      ; 4E88  AD FE 44
        adc  PTR2                       ; 4E8B  65 FD
        sta  PTR2                       ; 4E8D  85 FD
        lda  D44FF                      ; 4E8F  AD FF 44
        adc  PTR2H                      ; 4E92  65 FE
        sta  PTR2H                      ; 4E94  85 FE

L4E96:
        lda  K_WORD_1+1                 ; 4E96  AD 12 17
        cmp  D4502                      ; 4E99  CD 02 45
        beq  L4EA2                      ; 4E9C  F0 04
        bcs  L4EBD                      ; 4E9E  B0 1D
        bcc  L4EAE                      ; 4EA0  90 0C

L4EA2:
        lda  K_WORD_1                   ; 4EA2  AD 11 17
        cmp  D4501                      ; 4EA5  CD 01 45
        beq  L4EBD                      ; 4EA8  F0 13
        bcs  L4EBD                      ; 4EAA  B0 11
        bcc  L4EAE                      ; 4EAC  90 00

L4EAE:
        clc                             ; 4EAE  18
        lda  D4501                      ; 4EAF  AD 01 45
        adc  PTR2                       ; 4EB2  65 FD
        sta  PTR2                       ; 4EB4  85 FD
        lda  D4502                      ; 4EB6  AD 02 45
        adc  PTR2H                      ; 4EB9  65 FE
        sta  PTR2H                      ; 4EBB  85 FE

L4EBD:
        lda  PTR2                       ; 4EBD  A5 FD
        bne  L4EC3                      ; 4EBF  D0 02
        dec  PTR2H                      ; 4EC1  C6 FE

L4EC3:
        dec  PTR2                       ; 4EC3  C6 FD

L4EC5:
        lda  PTR2                       ; 4EC5  A5 FD
        sta  D44C1                      ; 4EC7  8D C1 44
        lda  PTR2H                      ; 4ECA  A5 FE
        sta  D44C2                      ; 4ECC  8D C2 44
        jsr  L4C44                      ; 4ECF  20 44 4C
        lda  #<EDIT_CHAR_COUNTS         ; 4ED2  A9 E5
        sta  PTR2                       ; 4ED4  85 FD
        lda  #>EDIT_CHAR_COUNTS         ; 4ED6  A9 44
        sta  PTR2H                      ; 4ED8  85 FE
        jsr  L4C36                      ; 4EDA  20 36 4C
        lda  D44F8                      ; 4EDD  AD F8 44
        sta  PTR2                       ; 4EE0  85 FD
        lda  D44F9                      ; 4EE2  AD F9 44
        sta  PTR2H                      ; 4EE5  85 FE
        clc                             ; 4EE7  18
        lda  D44EF                      ; 4EE8  AD EF 44
        adc  PTR2                       ; 4EEB  65 FD
        sta  PTR2                       ; 4EED  85 FD
        lda  D44F0                      ; 4EEF  AD F0 44
        adc  PTR2H                      ; 4EF2  65 FE
        sta  PTR2H                      ; 4EF4  85 FE
        clc                             ; 4EF6  18
        lda  D44FB                      ; 4EF7  AD FB 44
        adc  PTR2                       ; 4EFA  65 FD
        sta  PTR2                       ; 4EFC  85 FD
        lda  D44FC                      ; 4EFE  AD FC 44
        adc  PTR2H                      ; 4F01  65 FE
        sta  PTR2H                      ; 4F03  85 FE
        lda  #$01                       ; 4F05  A9 01
        cmp  D44C5                      ; 4F07  CD C5 44
        beq  L4F10                      ; 4F0A  F0 04
        bcs  L4F3D                      ; 4F0C  B0 2F
        bcc  L4F3D                      ; 4F0E  90 2D

L4F10:
        clc                             ; 4F10  18
        lda  D450A                      ; 4F11  AD 0A 45
        adc  PTR2                       ; 4F14  65 FD
        sta  PTR2                       ; 4F16  85 FD
        lda  D450B                      ; 4F18  AD 0B 45
        adc  PTR2H                      ; 4F1B  65 FE
        sta  PTR2H                      ; 4F1D  85 FE
        clc                             ; 4F1F  18
        lda  D44FE                      ; 4F20  AD FE 44
        adc  PTR2                       ; 4F23  65 FD
        sta  PTR2                       ; 4F25  85 FD
        lda  D44FF                      ; 4F27  AD FF 44
        adc  PTR2H                      ; 4F2A  65 FE
        sta  PTR2H                      ; 4F2C  85 FE
        clc                             ; 4F2E  18
        lda  D4501                      ; 4F2F  AD 01 45
        adc  PTR2                       ; 4F32  65 FD
        sta  PTR2                       ; 4F34  85 FD
        lda  D4502                      ; 4F36  AD 02 45
        adc  PTR2H                      ; 4F39  65 FE
        sta  PTR2H                      ; 4F3B  85 FE

L4F3D:
        lda  PTR2                       ; 4F3D  A5 FD
        sta  D44C3                      ; 4F3F  8D C3 44
        lda  PTR2H                      ; 4F42  A5 FE
        sta  D44C4                      ; 4F44  8D C4 44
        clc                             ; 4F47  18
        lda  D44C1                      ; 4F48  AD C1 44
        adc  PTR2                       ; 4F4B  65 FD
        sta  PTR2                       ; 4F4D  85 FD
        lda  D44C2                      ; 4F4F  AD C2 44
        adc  PTR2H                      ; 4F52  65 FE
        sta  PTR2H                      ; 4F54  85 FE
        lda  END_REC_TYPE+2             ; 4F56  AD 5C 1F
        cmp  PTR2H                      ; 4F59  C5 FE
        beq  L4F61                      ; 4F5B  F0 04
        bcs  L4F6F                      ; 4F5D  B0 10
        bcc  L4F6C                      ; 4F5F  90 0B

L4F61:
        lda  END_REC_TYPE+1             ; 4F61  AD 5B 1F
        cmp  PTR2                       ; 4F64  C5 FD
        beq  L4F6F                      ; 4F66  F0 07
        bcs  L4F6F                      ; 4F68  B0 05
        bcc  L4F6C                      ; 4F6A  90 00

L4F6C:
        jmp  L4D32                      ; 4F6C  4C 32 4D

L4F6F:
        lda  D44AC                      ; 4F6F  AD AC 44
        sta  TK_ENTRY+1                 ; 4F72  8D 5E 1F
        lda  D44C1                      ; 4F75  AD C1 44
        sta  TK_ENTRY+2                 ; 4F78  8D 5F 1F
        lda  D44C3                      ; 4F7B  AD C3 44
        sta  TK_ENTRY+3                 ; 4F7E  8D 60 1F
        lda  K_PLUS                     ; 4F81  AD 96 0F
        cmp  D448D                      ; 4F84  CD 8D 44
        beq  L4FA5                      ; 4F87  F0 1C
        bcs  L4F8D                      ; 4F89  B0 02
        bcc  L4F8D                      ; 4F8B  90 00

L4F8D:
        lda  K_MINUS                    ; 4F8D  AD 97 0F
        cmp  D448D                      ; 4F90  CD 8D 44
        beq  L4FA5                      ; 4F93  F0 10
        bcs  L4F99                      ; 4F95  B0 02
        bcc  L4F99                      ; 4F97  90 00

L4F99:
        lda  D4509                      ; 4F99  AD 09 45
        cmp  D448D                      ; 4F9C  CD 8D 44
        beq  L4FA5                      ; 4F9F  F0 04
        bcs  L4FEA                      ; 4FA1  B0 47
        bcc  L4FEA                      ; 4FA3  90 45

L4FA5:
        lda  K_PLUS                     ; 4FA5  AD 96 0F
        cmp  D448E                      ; 4FA8  CD 8E 44
        beq  L4FD5                      ; 4FAB  F0 28
        bcs  L4FB1                      ; 4FAD  B0 02
        bcc  L4FB1                      ; 4FAF  90 00

L4FB1:
        lda  K_MINUS                    ; 4FB1  AD 97 0F
        cmp  D448E                      ; 4FB4  CD 8E 44
        beq  L4FD5                      ; 4FB7  F0 1C
        bcs  L4FBD                      ; 4FB9  B0 02
        bcc  L4FBD                      ; 4FBB  90 00

L4FBD:
        lda  D4509                      ; 4FBD  AD 09 45
        cmp  D448E                      ; 4FC0  CD 8E 44
        beq  L4FD5                      ; 4FC3  F0 10
        bcs  L4FC9                      ; 4FC5  B0 02
        bcc  L4FC9                      ; 4FC7  90 00

L4FC9:
        clc                             ; 4FC9  18
        lda  #$01                       ; 4FCA  A9 01
        adc  WORK_1698                  ; 4FCC  6D 98 16
        sta  WORK_1698                  ; 4FCF  8D 98 16
        jmp  L4FEA                      ; 4FD2  4C EA 4F

L4FD5:
        lda  D448D                      ; 4FD5  AD 8D 44
        cmp  D448E                      ; 4FD8  CD 8E 44
        beq  L4FC9                      ; 4FDB  F0 EC
        bcs  L4FE1                      ; 4FDD  B0 02
        bcc  L4FE1                      ; 4FDF  90 00

L4FE1:
        clc                             ; 4FE1  18
        lda  #$02                       ; 4FE2  A9 02
        adc  WORK_1698                  ; 4FE4  6D 98 16
        sta  WORK_1698                  ; 4FE7  8D 98 16

L4FEA:
        lda  WORK_1698                  ; 4FEA  AD 98 16
        sta  TK_ENTRY+4                 ; 4FED  8D 61 1F
        lda  D4CBA                      ; 4FF0  AD BA 4C
        sta  PTR1                       ; 4FF3  85 FB
        lda  D4CBB                      ; 4FF5  AD BB 4C
        sta  PTR1H                      ; 4FF8  85 FC
        ldy  #$00                       ; 4FFA  A0 00

L4FFC:
        lda  TK_ENTRY,y                 ; 4FFC  B9 5D 1F
        sta  (PTR1),y                   ; 4FFF  91 FB
        iny                             ; 5001  C8
        cpy  D4CBC                      ; 5002  CC BC 4C
        bne  L4FFC                      ; 5005  D0 F5
        lda  #$01                       ; 5007  A9 01
        sta  RESULT                     ; 5009  85 28
        rts                             ; 500B  60

L500C:
        lda  #$0C                       ; 500C  A9 0C
        sta  RESULT                     ; 500E  85 28
        lda  #<D44E8                    ; 5010  A9 E8
        sta  PTR1                       ; 5012  85 FB
        lda  #>D44E8                    ; 5014  A9 44
        sta  PTR1H                      ; 5016  85 FC

L5018:
        inc  PTR1                       ; 5018  E6 FB
        bne  L501E                      ; 501A  D0 02
        inc  PTR1H                      ; 501C  E6 FC

L501E:
        ldy  #$00                       ; 501E  A0 00

L5020:
        lda  (PTR1),y                   ; 5020  B1 FB
        sta  a:PTR2,y                   ; 5022  99 FD 00
        iny                             ; 5025  C8
        cpy  #$02                       ; 5026  C0 02
        bne  L5020                      ; 5028  D0 F6
        clc                             ; 502A  18
        lda  PTR2                       ; 502B  A5 FD
        adc  D44AC                      ; 502D  6D AC 44
        sta  D44AC                      ; 5030  8D AC 44
        lda  PTR2H                      ; 5033  A5 FE
        adc  D44AD                      ; 5035  6D AD 44
        sta  D44AD                      ; 5038  8D AD 44
        clc                             ; 503B  18
        lda  #$02                       ; 503C  A9 02
        adc  PTR1                       ; 503E  65 FB
        sta  PTR1                       ; 5040  85 FB
        bcc  L5046                      ; 5042  90 02
        inc  PTR1H                      ; 5044  E6 FC

L5046:
        dec  RESULT                     ; 5046  C6 28
        bne  L5018                      ; 5048  D0 CE
        lda  D44E1                      ; 504A  AD E1 44
        sta  PTR2                       ; 504D  85 FD
        lda  D44E2                      ; 504F  AD E2 44
        sta  PTR2H                      ; 5052  85 FE
        clc                             ; 5054  18
        lda  D44E3                      ; 5055  AD E3 44
        adc  PTR2                       ; 5058  65 FD
        sta  PTR2                       ; 505A  85 FD
        lda  D44E4                      ; 505C  AD E4 44
        adc  PTR2H                      ; 505F  65 FE
        sta  PTR2H                      ; 5061  85 FE
        clc                             ; 5063  18
        lda  PTR2                       ; 5064  A5 FD
        adc  D44AC                      ; 5066  6D AC 44
        sta  D44AC                      ; 5069  8D AC 44
        lda  PTR2H                      ; 506C  A5 FE
        adc  D44AD                      ; 506E  6D AD 44
        sta  D44AD                      ; 5071  8D AD 44
        lda  K_WORD_1+1                 ; 5074  AD 12 17
        cmp  PTR2H                      ; 5077  C5 FE
        beq  L507F                      ; 5079  F0 04
        bcs  L5092                      ; 507B  B0 15
        bcc  L5092                      ; 507D  90 13

L507F:
        lda  K_WORD_1                   ; 507F  AD 11 17
        cmp  PTR2                       ; 5082  C5 FD
        beq  L508A                      ; 5084  F0 04
        bcs  L5092                      ; 5086  B0 0A
        bcc  L5092                      ; 5088  90 08

L508A:
        inc  D44AC                      ; 508A  EE AC 44
        bne  L5092                      ; 508D  D0 03
        inc  D44AD                      ; 508F  EE AD 44

L5092:
        rts                             ; 5092  60

L5093:
        lda  D44F8                      ; 5093  AD F8 44
        sta  D4CBF                      ; 5096  8D BF 4C
        lda  D44F9                      ; 5099  AD F9 44
        sta  D4CC0                      ; 509C  8D C0 4C
        clc                             ; 509F  18
        lda  D44FB                      ; 50A0  AD FB 44
        adc  D4CBF                      ; 50A3  6D BF 4C
        sta  D4CBF                      ; 50A6  8D BF 4C
        lda  D44FC                      ; 50A9  AD FC 44
        adc  D4CC0                      ; 50AC  6D C0 4C
        sta  D4CC0                      ; 50AF  8D C0 4C
        lda  K_WORD_1+1                 ; 50B2  AD 12 17
        cmp  D44E2                      ; 50B5  CD E2 44
        beq  L50BE                      ; 50B8  F0 04
        bcs  L512C                      ; 50BA  B0 70
        bcc  L50CA                      ; 50BC  90 0C

L50BE:
        lda  K_WORD_1                   ; 50BE  AD 11 17
        cmp  D44E1                      ; 50C1  CD E1 44
        beq  L50CF                      ; 50C4  F0 09
        bcs  L512C                      ; 50C6  B0 64
        bcc  L50CA                      ; 50C8  90 00

L50CA:
        lda  #$00                       ; 50CA  A9 00
        sta  RESULT                     ; 50CC  85 28
        rts                             ; 50CE  60

L50CF:
        lda  K_WORD_0+1                 ; 50CF  AD 10 17
        cmp  D44FF                      ; 50D2  CD FF 44
        beq  L50DB                      ; 50D5  F0 04
        bcs  L50CA                      ; 50D7  B0 F1
        bcc  L50CA                      ; 50D9  90 EF

L50DB:
        lda  K_WORD_0                   ; 50DB  AD 0F 17
        cmp  D44FE                      ; 50DE  CD FE 44
        beq  L50E7                      ; 50E1  F0 04
        bcs  L50CA                      ; 50E3  B0 E5
        bcc  L50CA                      ; 50E5  90 E3

L50E7:
        lda  K_WORD_0+1                 ; 50E7  AD 10 17
        cmp  D4502                      ; 50EA  CD 02 45
        beq  L50F3                      ; 50ED  F0 04
        bcs  L50CA                      ; 50EF  B0 D9
        bcc  L50CA                      ; 50F1  90 D7

L50F3:
        lda  K_WORD_0                   ; 50F3  AD 0F 17
        cmp  D4501                      ; 50F6  CD 01 45
        beq  L50FF                      ; 50F9  F0 04
        bcs  L50CA                      ; 50FB  B0 CD
        bcc  L50CA                      ; 50FD  90 CB

L50FF:
        lda  K_WORD_0+1                 ; 50FF  AD 10 17
        cmp  D44E4                      ; 5102  CD E4 44
        beq  L510B                      ; 5105  F0 04
        bcs  L50CA                      ; 5107  B0 C1
        bcc  L50CA                      ; 5109  90 BF

L510B:
        lda  K_WORD_0                   ; 510B  AD 0F 17
        cmp  D44E3                      ; 510E  CD E3 44
        beq  L5117                      ; 5111  F0 04
        bcs  L50CA                      ; 5113  B0 B5
        bcc  L50CA                      ; 5115  90 B3

L5117:
        ldy  #$00                       ; 5117  A0 00

L5119:
        lda  D44DD,y                    ; 5119  B9 DD 44
        cmp  D44C8,y                    ; 511C  D9 C8 44
        beq  L5125                      ; 511F  F0 04
        bcs  L50CA                      ; 5121  B0 A7
        bcc  L50CA                      ; 5123  90 A5

L5125:
        iny                             ; 5125  C8
        cpy  #$02                       ; 5126  C0 02
        bne  L5119                      ; 5128  D0 EF
        beq  L512C                      ; 512A  F0 00

L512C:
        lda  K_WORD_1+1                 ; 512C  AD 12 17
        cmp  D44E4                      ; 512F  CD E4 44
        beq  L5138                      ; 5132  F0 04
        bcs  L518C                      ; 5134  B0 56
        bcc  L50CA                      ; 5136  90 92

L5138:
        lda  K_WORD_1                   ; 5138  AD 11 17
        cmp  D44E3                      ; 513B  CD E3 44
        beq  L5144                      ; 513E  F0 04
        bcs  L518C                      ; 5140  B0 4A
        bcc  L50CA                      ; 5142  90 86

L5144:
        lda  K_WORD_0+1                 ; 5144  AD 10 17
        cmp  D44FF                      ; 5147  CD FF 44
        beq  L5150                      ; 514A  F0 04
        bcs  L5189                      ; 514C  B0 3B
        bcc  L5189                      ; 514E  90 39

L5150:
        lda  K_WORD_0                   ; 5150  AD 0F 17
        cmp  D44FE                      ; 5153  CD FE 44
        beq  L515C                      ; 5156  F0 04
        bcs  L5189                      ; 5158  B0 2F
        bcc  L5189                      ; 515A  90 2D

L515C:
        lda  K_WORD_0+1                 ; 515C  AD 10 17
        cmp  D4502                      ; 515F  CD 02 45
        beq  L5168                      ; 5162  F0 04
        bcs  L5189                      ; 5164  B0 23
        bcc  L5189                      ; 5166  90 21

L5168:
        lda  K_WORD_0                   ; 5168  AD 0F 17
        cmp  D4501                      ; 516B  CD 01 45
        beq  L5174                      ; 516E  F0 04
        bcs  L5189                      ; 5170  B0 17
        bcc  L5189                      ; 5172  90 15

L5174:
        ldy  #$00                       ; 5174  A0 00

L5176:
        lda  D44DF,y                    ; 5176  B9 DF 44
        cmp  D44C8,y                    ; 5179  D9 C8 44
        beq  L5182                      ; 517C  F0 04
        bcs  L5189                      ; 517E  B0 09
        bcc  L5189                      ; 5180  90 07

L5182:
        iny                             ; 5182  C8
        cpy  #$02                       ; 5183  C0 02
        bne  L5176                      ; 5185  D0 EF
        beq  L518C                      ; 5187  F0 03

L5189:
        jmp  L50CA                      ; 5189  4C CA 50

L518C:
        lda  K_WORD_0+1                 ; 518C  AD 10 17
        cmp  D44EA                      ; 518F  CD EA 44
        beq  L5198                      ; 5192  F0 04
        bcs  L51A7                      ; 5194  B0 11
        bcc  L51A7                      ; 5196  90 0F

L5198:
        lda  K_WORD_0                   ; 5198  AD 0F 17
        cmp  D44E9                      ; 519B  CD E9 44
        beq  L51A4                      ; 519E  F0 04
        bcs  L51A7                      ; 51A0  B0 05
        bcc  L51A7                      ; 51A2  90 03

L51A4:
        jmp  L52B4                      ; 51A4  4C B4 52

L51A7:
        lda  K_WORD_0+1                 ; 51A7  AD 10 17
        cmp  D4508                      ; 51AA  CD 08 45
        beq  L51B3                      ; 51AD  F0 04
        bcs  L5189                      ; 51AF  B0 D8
        bcc  L5189                      ; 51B1  90 D6

L51B3:
        lda  K_WORD_0                   ; 51B3  AD 0F 17
        cmp  D4507                      ; 51B6  CD 07 45
        beq  L51BF                      ; 51B9  F0 04
        bcs  L5189                      ; 51BB  B0 CC
        bcc  L5189                      ; 51BD  90 CA

L51BF:
        jsr  L51C5                      ; 51BF  20 C5 51
        jmp  L529C                      ; 51C2  4C 9C 52

L51C5:
        lda  #<D448D                    ; 51C5  A9 8D
        sta  PTR1                       ; 51C7  85 FB
        lda  #>D448D                    ; 51C9  A9 44
        sta  PTR1H                      ; 51CB  85 FC
        lda  K_WORD_0                   ; 51CD  AD 0F 17
        sta  D44D9                      ; 51D0  8D D9 44
        lda  K_WORD_0+1                 ; 51D3  AD 10 17
        sta  D44DA                      ; 51D6  8D DA 44

L51D9:
        ldy  #$00                       ; 51D9  A0 00

L51DB:
        lda  K_P,y                      ; 51DB  B9 9D 0F
        cmp  (PTR1),y                   ; 51DE  D1 FB
        beq  L51E6                      ; 51E0  F0 04
        bcs  L51ED                      ; 51E2  B0 09
        bcc  L51ED                      ; 51E4  90 07

L51E6:
        iny                             ; 51E6  C8
        cpy  #$01                       ; 51E7  C0 01
        bne  L51DB                      ; 51E9  D0 F0
        beq  L5215                      ; 51EB  F0 28

L51ED:
        ldy  #$00                       ; 51ED  A0 00

L51EF:
        lda  K_LPAREN,y                 ; 51EF  B9 9A 0F
        cmp  (PTR1),y                   ; 51F2  D1 FB
        beq  L51FA                      ; 51F4  F0 04
        bcs  L520C                      ; 51F6  B0 14
        bcc  L520C                      ; 51F8  90 12

L51FA:
        iny                             ; 51FA  C8
        cpy  #$01                       ; 51FB  C0 01
        bne  L51EF                      ; 51FD  D0 F0
        beq  L5201                      ; 51FF  F0 00

L5201:
        clc                             ; 5201  18
        lda  #$02                       ; 5202  A9 02
        adc  PTR1                       ; 5204  65 FB
        sta  PTR1                       ; 5206  85 FB
        bcc  L520C                      ; 5208  90 02
        inc  PTR1H                      ; 520A  E6 FC

L520C:
        inc  PTR1                       ; 520C  E6 FB
        bne  L5212                      ; 520E  D0 02
        inc  PTR1H                      ; 5210  E6 FC

L5212:
        jmp  L51D9                      ; 5212  4C D9 51

L5215:
        inc  D44D9                      ; 5215  EE D9 44
        bne  L521D                      ; 5218  D0 03
        inc  D44DA                      ; 521A  EE DA 44

L521D:
        inc  PTR1                       ; 521D  E6 FB
        bne  L5223                      ; 521F  D0 02
        inc  PTR1H                      ; 5221  E6 FC

L5223:
        ldy  #$00                       ; 5223  A0 00

L5225:
        lda  K_LPAREN,y                 ; 5225  B9 9A 0F
        cmp  (PTR1),y                   ; 5228  D1 FB
        beq  L5230                      ; 522A  F0 04
        bcs  L5270                      ; 522C  B0 42
        bcc  L5270                      ; 522E  90 40

L5230:
        iny                             ; 5230  C8
        cpy  #$01                       ; 5231  C0 01
        bne  L5225                      ; 5233  D0 F0
        beq  L5237                      ; 5235  F0 00

L5237:
        inc  PTR1                       ; 5237  E6 FB
        bne  L523D                      ; 5239  D0 02
        inc  PTR1H                      ; 523B  E6 FC

L523D:
        ldy  #$00                       ; 523D  A0 00

L523F:
        lda  (PTR1),y                   ; 523F  B1 FB
        sta  a:PTR2,y                   ; 5241  99 FD 00
        iny                             ; 5244  C8
        cpy  #$02                       ; 5245  C0 02
        bne  L523F                      ; 5247  D0 F6
        clc                             ; 5249  18
        lda  PTR2                       ; 524A  A5 FD
        adc  D44D9                      ; 524C  6D D9 44
        sta  D44D9                      ; 524F  8D D9 44
        lda  PTR2H                      ; 5252  A5 FE
        adc  D44DA                      ; 5254  6D DA 44
        sta  D44DA                      ; 5257  8D DA 44
        lda  D44D9                      ; 525A  AD D9 44
        bne  L5262                      ; 525D  D0 03
        dec  D44DA                      ; 525F  CE DA 44

L5262:
        dec  D44D9                      ; 5262  CE D9 44
        clc                             ; 5265  18
        lda  #$02                       ; 5266  A9 02
        adc  PTR1                       ; 5268  65 FB
        sta  PTR1                       ; 526A  85 FB
        bcc  L5270                      ; 526C  90 02
        inc  PTR1H                      ; 526E  E6 FC

L5270:
        ldy  #$00                       ; 5270  A0 00

L5272:
        lda  K_FF,y                     ; 5272  B9 A6 0F
        cmp  (PTR1),y                   ; 5275  D1 FB
        beq  L527D                      ; 5277  F0 04
        bcs  L5284                      ; 5279  B0 09
        bcc  L5284                      ; 527B  90 07

L527D:
        iny                             ; 527D  C8
        cpy  #$01                       ; 527E  C0 01
        bne  L5272                      ; 5280  D0 F0
        beq  L529B                      ; 5282  F0 17

L5284:
        ldy  #$00                       ; 5284  A0 00

L5286:
        lda  K_P,y                      ; 5286  B9 9D 0F
        cmp  (PTR1),y                   ; 5289  D1 FB
        beq  L5291                      ; 528B  F0 04
        bcs  L529B                      ; 528D  B0 0C
        bcc  L529B                      ; 528F  90 0A

L5291:
        iny                             ; 5291  C8
        cpy  #$01                       ; 5292  C0 01
        bne  L5286                      ; 5294  D0 F0
        beq  L5298                      ; 5296  F0 00

L5298:
        jmp  L5215                      ; 5298  4C 15 52

L529B:
        rts                             ; 529B  60

L529C:
        lda  D44DA                      ; 529C  AD DA 44
        cmp  D44EA                      ; 529F  CD EA 44
        beq  L52A8                      ; 52A2  F0 04
        bcs  L52D8                      ; 52A4  B0 32
        bcc  L52D8                      ; 52A6  90 30

L52A8:
        lda  D44D9                      ; 52A8  AD D9 44
        cmp  D44E9                      ; 52AB  CD E9 44
        beq  L52B4                      ; 52AE  F0 04
        bcs  L52D8                      ; 52B0  B0 26
        bcc  L52D8                      ; 52B2  90 24

L52B4:
        lda  K_WORD_0+1                 ; 52B4  AD 10 17
        cmp  D4505                      ; 52B7  CD 05 45
        beq  L52C0                      ; 52BA  F0 04
        bcs  L52CC                      ; 52BC  B0 0E
        bcc  L52CC                      ; 52BE  90 0C

L52C0:
        lda  K_WORD_0                   ; 52C0  AD 0F 17
        cmp  D4504                      ; 52C3  CD 04 45
        beq  L52DB                      ; 52C6  F0 13
        bcs  L52CC                      ; 52C8  B0 02
        bcc  L52CC                      ; 52CA  90 00

L52CC:
        lda  D4503                      ; 52CC  AD 03 45
        cmp  D44C8                      ; 52CF  CD C8 44
        beq  L52D8                      ; 52D2  F0 04
        bcs  L52DB                      ; 52D4  B0 05
        bcc  L52DB                      ; 52D6  90 03

L52D8:
        jmp  L50CA                      ; 52D8  4C CA 50

L52DB:
        lda  K_WORD_1+1                 ; 52DB  AD 12 17
        cmp  D4508                      ; 52DE  CD 08 45
        beq  L52E7                      ; 52E1  F0 04
        bcs  L5317                      ; 52E3  B0 32
        bcc  L52D8                      ; 52E5  90 F1

L52E7:
        lda  K_WORD_1                   ; 52E7  AD 11 17
        cmp  D4507                      ; 52EA  CD 07 45
        beq  L52F3                      ; 52ED  F0 04
        bcs  L5317                      ; 52EF  B0 26
        bcc  L52D8                      ; 52F1  90 E5

L52F3:
        lda  K_WORD_0+1                 ; 52F3  AD 10 17
        cmp  D44E7                      ; 52F6  CD E7 44
        beq  L52FF                      ; 52F9  F0 04
        bcs  L52D8                      ; 52FB  B0 DB
        bcc  L52D8                      ; 52FD  90 D9

L52FF:
        lda  K_WORD_0                   ; 52FF  AD 0F 17
        cmp  D44E6                      ; 5302  CD E6 44
        beq  L530B                      ; 5305  F0 04
        bcs  L52D8                      ; 5307  B0 CF
        bcc  L52D8                      ; 5309  90 CD

L530B:
        lda  D4506                      ; 530B  AD 06 45
        cmp  D44C8                      ; 530E  CD C8 44
        beq  L52D8                      ; 5311  F0 C5
        bcs  L5317                      ; 5313  B0 02
        bcc  L5317                      ; 5315  90 00

L5317:
        lda  K_WORD_1+1                 ; 5317  AD 12 17
        cmp  D44E7                      ; 531A  CD E7 44
        beq  L5323                      ; 531D  F0 04
        bcs  L532F                      ; 531F  B0 0E
        bcc  L53A0                      ; 5321  90 7D

L5323:
        lda  K_WORD_1                   ; 5323  AD 11 17
        cmp  D44E6                      ; 5326  CD E6 44
        beq  L532F                      ; 5329  F0 04
        bcs  L532F                      ; 532B  B0 02
        bcc  L53A0                      ; 532D  90 71

L532F:
        lda  K_WORD_1+1                 ; 532F  AD 12 17
        cmp  D450B                      ; 5332  CD 0B 45
        beq  L533B                      ; 5335  F0 04
        bcs  L5347                      ; 5337  B0 0E
        bcc  L534A                      ; 5339  90 0F

L533B:
        lda  K_WORD_1                   ; 533B  AD 11 17
        cmp  D450A                      ; 533E  CD 0A 45
        beq  L53A3                      ; 5341  F0 60
        bcs  L5347                      ; 5343  B0 02
        bcc  L534A                      ; 5345  90 03

L5347:
        jmp  L53EA                      ; 5347  4C EA 53

L534A:
        lda  #$01                       ; 534A  A9 01
        sta  D44C5                      ; 534C  8D C5 44
        clc                             ; 534F  18
        lda  #$20                       ; 5350  A9 20
        adc  WORK_1698                  ; 5352  6D 98 16
        sta  WORK_1698                  ; 5355  8D 98 16
        lda  K_WORD_0+1                 ; 5358  AD 10 17
        cmp  D4CC0                      ; 535B  CD C0 4C
        beq  L5364                      ; 535E  F0 04
        bcs  L53A0                      ; 5360  B0 3E
        bcc  L53A0                      ; 5362  90 3C

L5364:
        lda  K_WORD_0                   ; 5364  AD 0F 17
        cmp  D4CBF                      ; 5367  CD BF 4C
        beq  L5370                      ; 536A  F0 04
        bcs  L53A0                      ; 536C  B0 32
        bcc  L53A0                      ; 536E  90 30

L5370:
        lda  K_WORD_1+1                 ; 5370  AD 12 17
        cmp  D44FF                      ; 5373  CD FF 44
        beq  L537C                      ; 5376  F0 04
        bcs  L5388                      ; 5378  B0 0E
        bcc  L53A0                      ; 537A  90 24

L537C:
        lda  K_WORD_1                   ; 537C  AD 11 17
        cmp  D44FE                      ; 537F  CD FE 44
        beq  L5388                      ; 5382  F0 04
        bcs  L5388                      ; 5384  B0 02
        bcc  L53A0                      ; 5386  90 18

L5388:
        lda  K_WORD_1+1                 ; 5388  AD 12 17
        cmp  D4502                      ; 538B  CD 02 45
        beq  L5394                      ; 538E  F0 04
        bcs  L53A3                      ; 5390  B0 11
        bcc  L53A0                      ; 5392  90 0C

L5394:
        lda  K_WORD_1                   ; 5394  AD 11 17
        cmp  D4501                      ; 5397  CD 01 45
        beq  L53A3                      ; 539A  F0 07
        bcs  L53A3                      ; 539C  B0 05
        bcc  L53A0                      ; 539E  90 00

L53A0:
        jmp  L50CA                      ; 53A0  4C CA 50

L53A3:
        lda  #<D448D                    ; 53A3  A9 8D
        sta  PTR1                       ; 53A5  85 FB
        lda  #>D448D                    ; 53A7  A9 44
        sta  PTR1H                      ; 53A9  85 FC
        lda  K_PLUS                     ; 53AB  AD 96 0F
        cmp  D448D                      ; 53AE  CD 8D 44
        beq  L53C3                      ; 53B1  F0 10
        bcs  L53B7                      ; 53B3  B0 02
        bcc  L53B7                      ; 53B5  90 00

L53B7:
        lda  K_MINUS                    ; 53B7  AD 97 0F
        cmp  D448D                      ; 53BA  CD 8D 44
        beq  L53C3                      ; 53BD  F0 04
        bcs  L53C9                      ; 53BF  B0 08
        bcc  L53C9                      ; 53C1  90 06

L53C3:
        inc  PTR1                       ; 53C3  E6 FB
        bne  L53C9                      ; 53C5  D0 02
        inc  PTR1H                      ; 53C7  E6 FC

L53C9:
        lda  D4509                      ; 53C9  AD 09 45
        sta  RESULT                     ; 53CC  85 28
        lda  D450A                      ; 53CE  AD 0A 45
        sta  D44DB                      ; 53D1  8D DB 44
        lda  D450B                      ; 53D4  AD 0B 45
        sta  D44DC                      ; 53D7  8D DC 44
        jsr  L560D                      ; 53DA  20 0D 56
        lda  #$00                       ; 53DD  A9 00
        cmp  RESULT                     ; 53DF  C5 28
        beq  L53E7                      ; 53E1  F0 04
        bcs  L53EA                      ; 53E3  B0 05
        bcc  L53EA                      ; 53E5  90 03

L53E7:
        jmp  L50CA                      ; 53E7  4C CA 50

L53EA:
        lda  K_WORD_1+1                 ; 53EA  AD 12 17
        cmp  D44FF                      ; 53ED  CD FF 44
        beq  L53F6                      ; 53F0  F0 04
        bcs  L5402                      ; 53F2  B0 0E
        bcc  L5405                      ; 53F4  90 0F

L53F6:
        lda  K_WORD_1                   ; 53F6  AD 11 17
        cmp  D44FE                      ; 53F9  CD FE 44
        beq  L542B                      ; 53FC  F0 2D
        bcs  L5402                      ; 53FE  B0 02
        bcc  L5405                      ; 5400  90 03

L5402:
        jmp  L549E                      ; 5402  4C 9E 54

L5405:
        lda  #$01                       ; 5405  A9 01
        sta  D44C5                      ; 5407  8D C5 44
        clc                             ; 540A  18
        lda  #$80                       ; 540B  A9 80
        adc  WORK_1698                  ; 540D  6D 98 16
        sta  WORK_1698                  ; 5410  8D 98 16
        lda  K_WORD_0+1                 ; 5413  AD 10 17
        cmp  D4CC0                      ; 5416  CD C0 4C
        beq  L541F                      ; 5419  F0 04
        bcs  L53E7                      ; 541B  B0 CA
        bcc  L53E7                      ; 541D  90 C8

L541F:
        lda  K_WORD_0                   ; 541F  AD 0F 17
        cmp  D4CBF                      ; 5422  CD BF 4C
        beq  L542B                      ; 5425  F0 04
        bcs  L53E7                      ; 5427  B0 BE
        bcc  L53E7                      ; 5429  90 BC

L542B:
        lda  K_WORD_0+1                 ; 542B  AD 10 17
        cmp  D4502                      ; 542E  CD 02 45
        beq  L5437                      ; 5431  F0 04
        bcs  L53E7                      ; 5433  B0 B2
        bcc  L53E7                      ; 5435  90 B0

L5437:
        lda  K_WORD_0                   ; 5437  AD 0F 17
        cmp  D4501                      ; 543A  CD 01 45
        beq  L5443                      ; 543D  F0 04
        bcs  L53E7                      ; 543F  B0 A6
        bcc  L53E7                      ; 5441  90 A4

L5443:
        lda  #$01                       ; 5443  A9 01
        cmp  D44C5                      ; 5445  CD C5 44
        beq  L5466                      ; 5448  F0 1C
        bcs  L544E                      ; 544A  B0 02
        bcc  L544E                      ; 544C  90 00

L544E:
        lda  K_PLUS                     ; 544E  AD 96 0F
        cmp  D448D                      ; 5451  CD 8D 44
        beq  L549E                      ; 5454  F0 48
        bcs  L545A                      ; 5456  B0 02
        bcc  L545A                      ; 5458  90 00

L545A:
        lda  K_PLUS                     ; 545A  AD 96 0F
        cmp  D44C8                      ; 545D  CD C8 44
        beq  L549E                      ; 5460  F0 3C
        bcs  L53E7                      ; 5462  B0 83
        bcc  L53E7                      ; 5464  90 81

L5466:
        lda  #<D448D                    ; 5466  A9 8D
        sta  PTR1                       ; 5468  85 FB
        lda  #>D448D                    ; 546A  A9 44
        sta  PTR1H                      ; 546C  85 FC
        lda  D4509                      ; 546E  AD 09 45
        cmp  D448D                      ; 5471  CD 8D 44
        beq  L547A                      ; 5474  F0 04
        bcs  L5480                      ; 5476  B0 08
        bcc  L5480                      ; 5478  90 06

L547A:
        inc  PTR1                       ; 547A  E6 FB
        bne  L5480                      ; 547C  D0 02
        inc  PTR1H                      ; 547E  E6 FC

L5480:
        lda  K_PLUS                     ; 5480  AD 96 0F
        sta  RESULT                     ; 5483  85 28
        lda  D44FE                      ; 5485  AD FE 44
        sta  D44DB                      ; 5488  8D DB 44
        lda  D44FF                      ; 548B  AD FF 44
        sta  D44DC                      ; 548E  8D DC 44
        jsr  L560D                      ; 5491  20 0D 56
        lda  #$00                       ; 5494  A9 00
        cmp  RESULT                     ; 5496  C5 28
        beq  L54DF                      ; 5498  F0 45
        bcs  L549E                      ; 549A  B0 02
        bcc  L549E                      ; 549C  90 00

L549E:
        lda  K_WORD_1+1                 ; 549E  AD 12 17
        cmp  D4502                      ; 54A1  CD 02 45
        beq  L54AA                      ; 54A4  F0 04
        bcs  L54B6                      ; 54A6  B0 0E
        bcc  L54B9                      ; 54A8  90 0F

L54AA:
        lda  K_WORD_1                   ; 54AA  AD 11 17
        cmp  D4501                      ; 54AD  CD 01 45
        beq  L54E2                      ; 54B0  F0 30
        bcs  L54B6                      ; 54B2  B0 02
        bcc  L54B9                      ; 54B4  90 03

L54B6:
        jmp  L553D                      ; 54B6  4C 3D 55

L54B9:
        lda  #$01                       ; 54B9  A9 01
        sta  D44C5                      ; 54BB  8D C5 44
        clc                             ; 54BE  18
        lda  #$40                       ; 54BF  A9 40
        adc  WORK_1698                  ; 54C1  6D 98 16
        sta  WORK_1698                  ; 54C4  8D 98 16
        lda  K_WORD_0+1                 ; 54C7  AD 10 17
        cmp  D4CC0                      ; 54CA  CD C0 4C
        beq  L54D3                      ; 54CD  F0 04
        bcs  L54DF                      ; 54CF  B0 0E
        bcc  L54DF                      ; 54D1  90 0C

L54D3:
        lda  K_WORD_0                   ; 54D3  AD 0F 17
        cmp  D4CBF                      ; 54D6  CD BF 4C
        beq  L54E2                      ; 54D9  F0 07
        bcs  L54DF                      ; 54DB  B0 02
        bcc  L54DF                      ; 54DD  90 00

L54DF:
        jmp  L50CA                      ; 54DF  4C CA 50

L54E2:
        lda  #$01                       ; 54E2  A9 01
        cmp  D44C5                      ; 54E4  CD C5 44
        beq  L5505                      ; 54E7  F0 1C
        bcs  L54ED                      ; 54E9  B0 02
        bcc  L54ED                      ; 54EB  90 00

L54ED:
        lda  K_MINUS                    ; 54ED  AD 97 0F
        cmp  D448D                      ; 54F0  CD 8D 44
        beq  L553D                      ; 54F3  F0 48
        bcs  L54F9                      ; 54F5  B0 02
        bcc  L54F9                      ; 54F7  90 00

L54F9:
        lda  K_MINUS                    ; 54F9  AD 97 0F
        cmp  D44C8                      ; 54FC  CD C8 44
        beq  L553D                      ; 54FF  F0 3C
        bcs  L54DF                      ; 5501  B0 DC
        bcc  L54DF                      ; 5503  90 DA

L5505:
        lda  #<D448D                    ; 5505  A9 8D
        sta  PTR1                       ; 5507  85 FB
        lda  #>D448D                    ; 5509  A9 44
        sta  PTR1H                      ; 550B  85 FC
        lda  D4509                      ; 550D  AD 09 45
        cmp  D448D                      ; 5510  CD 8D 44
        beq  L5519                      ; 5513  F0 04
        bcs  L551F                      ; 5515  B0 08
        bcc  L551F                      ; 5517  90 06

L5519:
        inc  PTR1                       ; 5519  E6 FB
        bne  L551F                      ; 551B  D0 02
        inc  PTR1H                      ; 551D  E6 FC

L551F:
        lda  K_MINUS                    ; 551F  AD 97 0F
        sta  RESULT                     ; 5522  85 28
        lda  D4501                      ; 5524  AD 01 45
        sta  D44DB                      ; 5527  8D DB 44
        lda  D4502                      ; 552A  AD 02 45
        sta  D44DC                      ; 552D  8D DC 44
        jsr  L560D                      ; 5530  20 0D 56
        lda  #$00                       ; 5533  A9 00
        cmp  RESULT                     ; 5535  C5 28
        beq  L54DF                      ; 5537  F0 A6
        bcs  L553D                      ; 5539  B0 02
        bcc  L553D                      ; 553B  90 00

L553D:
        lda  K_WORD_0+1                 ; 553D  AD 10 17
        cmp  D44F9                      ; 5540  CD F9 44
        beq  L5549                      ; 5543  F0 04
        bcs  L5555                      ; 5545  B0 0E
        bcc  L5555                      ; 5547  90 0C

L5549:
        lda  K_WORD_0                   ; 5549  AD 0F 17
        cmp  D44F8                      ; 554C  CD F8 44
        beq  L5597                      ; 554F  F0 46
        bcs  L5555                      ; 5551  B0 02
        bcc  L5555                      ; 5553  90 00

L5555:
        clc                             ; 5555  18
        lda  #$10                       ; 5556  A9 10
        adc  WORK_1698                  ; 5558  6D 98 16
        sta  WORK_1698                  ; 555B  8D 98 16
        lda  K_WORD_0+1                 ; 555E  AD 10 17
        cmp  D44FC                      ; 5561  CD FC 44
        beq  L556A                      ; 5564  F0 04
        bcs  L5576                      ; 5566  B0 0E
        bcc  L5576                      ; 5568  90 0C

L556A:
        lda  K_WORD_0                   ; 556A  AD 0F 17
        cmp  D44FB                      ; 556D  CD FB 44
        beq  L5579                      ; 5570  F0 07
        bcs  L5576                      ; 5572  B0 02
        bcc  L5576                      ; 5574  90 00

L5576:
        jmp  L50CA                      ; 5576  4C CA 50

L5579:
        lda  K_Z                        ; 5579  AD A9 0F
        sta  RESULT                     ; 557C  85 28
        lda  D44F8                      ; 557E  AD F8 44
        sta  D44DB                      ; 5581  8D DB 44
        lda  D44F9                      ; 5584  AD F9 44
        sta  D44DC                      ; 5587  8D DC 44
        jsr  L55D7                      ; 558A  20 D7 55
        lda  #$00                       ; 558D  A9 00
        cmp  RESULT                     ; 558F  C5 28
        beq  L5576                      ; 5591  F0 E3
        bcs  L5597                      ; 5593  B0 02
        bcc  L5597                      ; 5595  90 00

L5597:
        lda  K_WORD_0+1                 ; 5597  AD 10 17
        cmp  D44FC                      ; 559A  CD FC 44
        beq  L55A3                      ; 559D  F0 04
        bcs  L55AF                      ; 559F  B0 0E
        bcc  L55AF                      ; 55A1  90 0C

L55A3:
        lda  K_WORD_0                   ; 55A3  AD 0F 17
        cmp  D44FB                      ; 55A6  CD FB 44
        beq  L55D6                      ; 55A9  F0 2B
        bcs  L55AF                      ; 55AB  B0 02
        bcc  L55AF                      ; 55AD  90 00

L55AF:
        clc                             ; 55AF  18
        lda  #$08                       ; 55B0  A9 08
        adc  WORK_1698                  ; 55B2  6D 98 16
        sta  WORK_1698                  ; 55B5  8D 98 16
        lda  K_STAR                     ; 55B8  AD 94 0F
        sta  RESULT                     ; 55BB  85 28
        lda  D44FB                      ; 55BD  AD FB 44
        sta  D44DB                      ; 55C0  8D DB 44
        lda  D44FC                      ; 55C3  AD FC 44
        sta  D44DC                      ; 55C6  8D DC 44
        jsr  L55D7                      ; 55C9  20 D7 55
        lda  #$00                       ; 55CC  A9 00
        cmp  RESULT                     ; 55CE  C5 28
        beq  L5576                      ; 55D0  F0 A4
        bcs  L55D6                      ; 55D2  B0 02
        bcc  L55D6                      ; 55D4  90 00

L55D6:
        rts                             ; 55D6  60

L55D7:
        lda  #<D448D                    ; 55D7  A9 8D
        sta  PTR1                       ; 55D9  85 FB
        lda  #>D448D                    ; 55DB  A9 44
        sta  PTR1H                      ; 55DD  85 FC
        lda  D4509                      ; 55DF  AD 09 45
        cmp  D448D                      ; 55E2  CD 8D 44
        beq  L5603                      ; 55E5  F0 1C
        bcs  L55EB                      ; 55E7  B0 02
        bcc  L55EB                      ; 55E9  90 00

L55EB:
        lda  K_PLUS                     ; 55EB  AD 96 0F
        cmp  D448D                      ; 55EE  CD 8D 44
        beq  L5603                      ; 55F1  F0 10
        bcs  L55F7                      ; 55F3  B0 02
        bcc  L55F7                      ; 55F5  90 00

L55F7:
        lda  K_MINUS                    ; 55F7  AD 97 0F
        cmp  D448D                      ; 55FA  CD 8D 44
        beq  L5603                      ; 55FD  F0 04
        bcs  L5609                      ; 55FF  B0 08
        bcc  L5609                      ; 5601  90 06

L5603:
        inc  PTR1                       ; 5603  E6 FB
        bne  L5609                      ; 5605  D0 02
        inc  PTR1H                      ; 5607  E6 FC

L5609:
        jsr  L560D                      ; 5609  20 0D 56
        rts                             ; 560C  60

L560D:
        lda  K_WORD_0                   ; 560D  AD 0F 17
        sta  PTR2                       ; 5610  85 FD
        lda  K_WORD_0+1                 ; 5612  AD 10 17
        sta  PTR2H                      ; 5615  85 FE

L5617:
        ldy  #$00                       ; 5617  A0 00

L5619:
        lda  a:RESULT,y                 ; 5619  B9 28 00
        cmp  (PTR1),y                   ; 561C  D1 FB
        beq  L5624                      ; 561E  F0 04
        bcs  L562B                      ; 5620  B0 09
        bcc  L562B                      ; 5622  90 07

L5624:
        iny                             ; 5624  C8
        cpy  #$01                       ; 5625  C0 01
        bne  L5619                      ; 5627  D0 F0
        beq  L562E                      ; 5629  F0 03

L562B:
        jmp  L56AC                      ; 562B  4C AC 56

L562E:
        inc  PTR2                       ; 562E  E6 FD
        bne  L5634                      ; 5630  D0 02
        inc  PTR2H                      ; 5632  E6 FE

L5634:
        inc  PTR1                       ; 5634  E6 FB
        bne  L563A                      ; 5636  D0 02
        inc  PTR1H                      ; 5638  E6 FC

L563A:
        lda  #$01                       ; 563A  A9 01
        cmp  D44C6                      ; 563C  CD C6 44
        beq  L5645                      ; 563F  F0 04
        bcs  L564A                      ; 5641  B0 07
        bcc  L564A                      ; 5643  90 05

L5645:
        lda  #$01                       ; 5645  A9 01
        sta  D44C7                      ; 5647  8D C7 44

L564A:
        ldy  #$00                       ; 564A  A0 00

L564C:
        lda  K_LPAREN,y                 ; 564C  B9 9A 0F
        cmp  (PTR1),y                   ; 564F  D1 FB
        beq  L5657                      ; 5651  F0 04
        bcs  L5692                      ; 5653  B0 3D
        bcc  L5692                      ; 5655  90 3B

L5657:
        iny                             ; 5657  C8
        cpy  #$01                       ; 5658  C0 01
        bne  L564C                      ; 565A  D0 F0
        beq  L565E                      ; 565C  F0 00

L565E:
        inc  PTR1                       ; 565E  E6 FB
        bne  L5664                      ; 5660  D0 02
        inc  PTR1H                      ; 5662  E6 FC

L5664:
        ldy  #$00                       ; 5664  A0 00

L5666:
        lda  (PTR1),y                   ; 5666  B1 FB
        sta  D44D9,y                    ; 5668  99 D9 44
        iny                             ; 566B  C8
        cpy  #$02                       ; 566C  C0 02
        bne  L5666                      ; 566E  D0 F6
        clc                             ; 5670  18
        lda  D44D9                      ; 5671  AD D9 44
        adc  PTR2                       ; 5674  65 FD
        sta  PTR2                       ; 5676  85 FD
        lda  D44DA                      ; 5678  AD DA 44
        adc  PTR2H                      ; 567B  65 FE
        sta  PTR2H                      ; 567D  85 FE
        lda  PTR2                       ; 567F  A5 FD
        bne  L5685                      ; 5681  D0 02
        dec  PTR2H                      ; 5683  C6 FE

L5685:
        dec  PTR2                       ; 5685  C6 FD
        clc                             ; 5687  18
        lda  #$02                       ; 5688  A9 02
        adc  PTR1                       ; 568A  65 FB
        sta  PTR1                       ; 568C  85 FB
        bcc  L5692                      ; 568E  90 02
        inc  PTR1H                      ; 5690  E6 FC

L5692:
        ldy  #$00                       ; 5692  A0 00

L5694:
        lda  K_FF,y                     ; 5694  B9 A6 0F
        cmp  (PTR1),y                   ; 5697  D1 FB
        beq  L569F                      ; 5699  F0 04
        bcs  L56A9                      ; 569B  B0 0C
        bcc  L56A9                      ; 569D  90 0A

L569F:
        iny                             ; 569F  C8
        cpy  #$01                       ; 56A0  C0 01
        bne  L5694                      ; 56A2  D0 F0
        beq  L56A6                      ; 56A4  F0 00

L56A6:
        jmp  L5740                      ; 56A6  4C 40 57

L56A9:
        jmp  L5617                      ; 56A9  4C 17 56

L56AC:
        ldy  #$00                       ; 56AC  A0 00

L56AE:
        lda  (PTR1),y                   ; 56AE  B1 FB
        sta  a:TMP29,y                  ; 56B0  99 29 00
        iny                             ; 56B3  C8
        cpy  #$01                       ; 56B4  C0 01
        bne  L56AE                      ; 56B6  D0 F6
        lda  TMP29                      ; 56B8  A5 29
        cmp  D4503                      ; 56BA  CD 03 45
        beq  L56E4                      ; 56BD  F0 25
        bcs  L56C3                      ; 56BF  B0 02
        bcc  L56C3                      ; 56C1  90 00

L56C3:
        lda  TMP29                      ; 56C3  A5 29
        cmp  K_ZERO                     ; 56C5  CD A2 0F
        beq  L56E4                      ; 56C8  F0 1A
        bcs  L56CE                      ; 56CA  B0 02
        bcc  L56CE                      ; 56CC  90 00

L56CE:
        lda  TMP29                      ; 56CE  A5 29
        cmp  K_01+2                     ; 56D0  CD B0 0F
        beq  L56E4                      ; 56D3  F0 0F
        bcs  L56D9                      ; 56D5  B0 02
        bcc  L56D9                      ; 56D7  90 00

L56D9:
        lda  TMP29                      ; 56D9  A5 29
        cmp  K_SLASH                    ; 56DB  CD 93 0F
        beq  L56E4                      ; 56DE  F0 04
        bcs  L5712                      ; 56E0  B0 30
        bcc  L5712                      ; 56E2  90 2E

L56E4:
        inc  PTR1                       ; 56E4  E6 FB
        bne  L56EA                      ; 56E6  D0 02
        inc  PTR1H                      ; 56E8  E6 FC

L56EA:
        ldy  #$00                       ; 56EA  A0 00

L56EC:
        lda  K_LPAREN,y                 ; 56EC  B9 9A 0F
        cmp  (PTR1),y                   ; 56EF  D1 FB
        beq  L56F7                      ; 56F1  F0 04
        bcs  L5692                      ; 56F3  B0 9D
        bcc  L5692                      ; 56F5  90 9B

L56F7:
        iny                             ; 56F7  C8
        cpy  #$01                       ; 56F8  C0 01
        bne  L56EC                      ; 56FA  D0 F0
        beq  L56FE                      ; 56FC  F0 00

L56FE:
        clc                             ; 56FE  18
        lda  #$02                       ; 56FF  A9 02
        adc  PTR1                       ; 5701  65 FB
        sta  PTR1                       ; 5703  85 FB
        bcc  L5709                      ; 5705  90 02
        inc  PTR1H                      ; 5707  E6 FC

L5709:
        inc  PTR1                       ; 5709  E6 FB
        bne  L570F                      ; 570B  D0 02
        inc  PTR1H                      ; 570D  E6 FC

L570F:
        jmp  L5692                      ; 570F  4C 92 56

L5712:
        lda  TMP29                      ; 5712  A5 29
        cmp  K_01+1                     ; 5714  CD AF 0F
        beq  L5728                      ; 5717  F0 0F
        bcs  L571D                      ; 5719  B0 02
        bcc  L571D                      ; 571B  90 00

L571D:
        lda  TMP29                      ; 571D  A5 29
        cmp  D4506                      ; 571F  CD 06 45
        beq  L5728                      ; 5722  F0 04
        bcs  L5730                      ; 5724  B0 0A
        bcc  L5730                      ; 5726  90 08

L5728:
        lda  #$01                       ; 5728  A9 01
        sta  D44C6                      ; 572A  8D C6 44
        jmp  L56E4                      ; 572D  4C E4 56

L5730:
        lda  #$01                       ; 5730  A9 01
        cmp  D44C7                      ; 5732  CD C7 44
        beq  L573B                      ; 5735  F0 04
        bcs  L5740                      ; 5737  B0 07
        bcc  L5740                      ; 5739  90 05

L573B:
        lda  #$00                       ; 573B  A9 00
        sta  RESULT                     ; 573D  85 28

L573F:
        rts                             ; 573F  60

L5740:
        lda  PTR2H                      ; 5740  A5 FE
        cmp  D44DC                      ; 5742  CD DC 44
        beq  L574B                      ; 5745  F0 04
        bcs  L573B                      ; 5747  B0 F2
        bcc  L573B                      ; 5749  90 F0

L574B:
        lda  PTR2                       ; 574B  A5 FD
        cmp  D44DB                      ; 574D  CD DB 44
        beq  L573F                      ; 5750  F0 ED
        bcs  L573B                      ; 5752  B0 E7
        bcc  L573B                      ; 5754  90 E5
        nop                             ; 5756  EA
        lda  #<LINE_BODY                ; 5757  A9 A3
        sta  D579D                      ; 5759  8D 9D 57
        lda  #>LINE_BODY                ; 575C  A9 16
        sta  D579E                      ; 575E  8D 9E 57

L5761:
        jsr  L57A9                      ; 5761  20 A9 57
        lda  #<LINE_NUM                 ; 5764  A9 9E
        sta  PTR1                       ; 5766  85 FB
        lda  #>LINE_NUM                 ; 5768  A9 16
        sta  PTR1H                      ; 576A  85 FC
        lda  #<OUTBUF                   ; 576C  A9 2A
        sta  PTR2                       ; 576E  85 FD
        lda  #>OUTBUF                   ; 5770  A9 0F
        sta  PTR2H                      ; 5772  85 FE
        jsr  UNPACK_BCD3                ; 5774  20 AC 1A
        jsr  PRINT_OUTBUF               ; 5777  20 17 1B
        lda  #$45                       ; 577A  A9 45
        cmp  CUR_OVERLAY                ; 577C  CD AF 0E
        beq  L5785                      ; 577F  F0 04
        bcs  L5793                      ; 5781  B0 10
        bcc  L5793                      ; 5783  90 0E

L5785:
        lda  #$01                       ; 5785  A9 01
        cmp  LIB_FLAG_171A              ; 5787  CD 1A 17
        beq  L5790                      ; 578A  F0 04
        bcs  L5793                      ; 578C  B0 05
        bcc  L5793                      ; 578E  90 03

L5790:
        jsr  $3036                      ; 5790  20 36 30

L5793:
        rts                             ; 5793  60
D5794:
        .byte $30                       ; 5794
D5795:
        .byte $30                       ; 5795
D5796:
        .byte $38                       ; 5796
D5797:
        .byte $30                       ; 5797
D5798:
        .byte $30                       ; 5798
D5799:
        .byte $30                       ; 5799
D579A:
        .byte $00                       ; 579A
D579B:
        .byte $00                       ; 579B
D579C:
        .byte $30                       ; 579C
D579D:
        .byte $00                       ; 579D
D579E:
        .byte $00                       ; 579E
D579F:
        .byte $00                       ; 579F
D57A0:
        .byte $00                       ; 57A0
D57A1:
        .byte $00                       ; 57A1
D57A2:
        .byte $00                       ; 57A2
D57A3:
        .byte $00                       ; 57A3
D57A4:
        .byte $00                       ; 57A4
D57A5:
        .word OUTBUF+11                 ; 57A5
D57A7:
        .word OUTBUF+6                  ; 57A7

L57A9:
        lda  #$00                       ; 57A9  A9 00
        sta  D579C                      ; 57AB  8D 9C 57
        lda  D57A7                      ; 57AE  AD A7 57
        sta  PTR2                       ; 57B1  85 FD
        lda  D57A7+1                    ; 57B3  AD A8 57
        sta  PTR2H                      ; 57B6  85 FE
        lda  #$01                       ; 57B8  A9 01
        cmp  LINE_HDR                   ; 57BA  CD 9D 16
        beq  L57C3                      ; 57BD  F0 04
        bcs  L57D9                      ; 57BF  B0 18
        bcc  L57D9                      ; 57C1  90 16

L57C3:
        lda  D579D                      ; 57C3  AD 9D 57
        sta  PTR1                       ; 57C6  85 FB
        lda  D579E                      ; 57C8  AD 9E 57
        sta  PTR1H                      ; 57CB  85 FC
        ldy  #$00                       ; 57CD  A0 00

L57CF:
        lda  (PTR1),y                   ; 57CF  B1 FB
        sta  (PTR2),y                   ; 57D1  91 FD
        iny                             ; 57D3  C8
        cpy  #$4A                       ; 57D4  C0 4A
        bne  L57CF                      ; 57D6  D0 F7
        rts                             ; 57D8  60

L57D9:
        ldy  #$00                       ; 57D9  A0 00
        lda  K_SPACE                    ; 57DB  AD 92 0F

L57DE:
        sta  (PTR2),y                   ; 57DE  91 FD
        iny                             ; 57E0  C8
        cpy  #$4A                       ; 57E1  C0 4A
        bne  L57DE                      ; 57E3  D0 F9
        inc  PTR2                       ; 57E5  E6 FD
        bne  L57EB                      ; 57E7  D0 02
        inc  PTR2H                      ; 57E9  E6 FE

L57EB:
        lda  PTR2                       ; 57EB  A5 FD
        sta  D579F                      ; 57ED  8D 9F 57
        lda  PTR2H                      ; 57F0  A5 FE
        sta  D57A0                      ; 57F2  8D A0 57
        jsr  L5BF8                      ; 57F5  20 F8 5B
        lda  #$10                       ; 57F8  A9 10
        cmp  RESULT                     ; 57FA  C5 28
        beq  L5802                      ; 57FC  F0 04
        bcs  L5838                      ; 57FE  B0 38
        bcc  L5838                      ; 5800  90 36

L5802:
        jsr  L5BF8                      ; 5802  20 F8 5B
        jsr  L5909                      ; 5805  20 09 59
        jsr  L5BF8                      ; 5808  20 F8 5B
        lda  #$11                       ; 580B  A9 11
        cmp  RESULT                     ; 580D  C5 28
        beq  L5815                      ; 580F  F0 04
        bcs  L581E                      ; 5811  B0 0B
        bcc  L581E                      ; 5813  90 09

L5815:
        jsr  L5DFF                      ; 5815  20 FF 5D
        jsr  L5D7E                      ; 5818  20 7E 5D
        jmp  L5BA8                      ; 581B  4C A8 5B

L581E:
        lda  RESULT                     ; 581E  A5 28
        sta  TMP29                      ; 5820  85 29
        lda  #$F0                       ; 5822  A9 F0
        and  TMP29                      ; 5824  25 29
        sta  TMP29                      ; 5826  85 29
        lda  #$D0                       ; 5828  A9 D0
        cmp  TMP29                      ; 582A  C5 29
        beq  L5835                      ; 582C  F0 07
        bcs  L5832                      ; 582E  B0 02
        bcc  L5832                      ; 5830  90 00

L5832:
        jsr  L5DA8                      ; 5832  20 A8 5D

L5835:
        jmp  L5BAB                      ; 5835  4C AB 5B

L5838:
        lda  RESULT                     ; 5838  A5 28
        sta  TMP29                      ; 583A  85 29
        lda  #$F0                       ; 583C  A9 F0
        and  TMP29                      ; 583E  25 29
        sta  TMP29                      ; 5840  85 29
        lda  #$D0                       ; 5842  A9 D0
        cmp  TMP29                      ; 5844  C5 29
        beq  L584C                      ; 5846  F0 04
        bcs  L5852                      ; 5848  B0 08
        bcc  L5852                      ; 584A  90 06

L584C:
        jsr  L58F4                      ; 584C  20 F4 58
        jmp  L5BA8                      ; 584F  4C A8 5B

L5852:
        lda  #$09                       ; 5852  A9 09
        cmp  RESULT                     ; 5854  C5 28
        beq  L58A1                      ; 5856  F0 49
        bcs  L585C                      ; 5858  B0 02
        bcc  L585C                      ; 585A  90 00

L585C:
        lda  #$08                       ; 585C  A9 08
        cmp  RESULT                     ; 585E  C5 28
        beq  L58C1                      ; 5860  F0 5F
        bcs  L5884                      ; 5862  B0 20
        bcc  L5866                      ; 5864  90 00

L5866:
        lda  #$0A                       ; 5866  A9 0A
        cmp  RESULT                     ; 5868  C5 28
        beq  L58D0                      ; 586A  F0 64
        bcs  L5870                      ; 586C  B0 02
        bcc  L5870                      ; 586E  90 00

L5870:
        lda  #$11                       ; 5870  A9 11
        cmp  RESULT                     ; 5872  C5 28
        beq  L58E2                      ; 5874  F0 6C
        bcs  L587A                      ; 5876  B0 02
        bcc  L587A                      ; 5878  90 00

L587A:
        lda  #$03                       ; 587A  A9 03
        cmp  RESULT                     ; 587C  C5 28
        beq  L5884                      ; 587E  F0 04
        bcs  L589B                      ; 5880  B0 19
        bcc  L589B                      ; 5882  90 17

L5884:
        lda  D579F                      ; 5884  AD 9F 57
        sta  PTR2                       ; 5887  85 FD
        lda  D57A0                      ; 5889  AD A0 57
        sta  PTR2H                      ; 588C  85 FE
        ldy  #$00                       ; 588E  A0 00

L5890:
        lda  K_CR,y                     ; 5890  B9 A5 0F
        sta  (PTR2),y                   ; 5893  91 FD
        iny                             ; 5895  C8
        cpy  #$01                       ; 5896  C0 01
        bne  L5890                      ; 5898  D0 F6
        rts                             ; 589A  60

L589B:
        jsr  L5C92                      ; 589B  20 92 5C
        jmp  L5BA8                      ; 589E  4C A8 5B

L58A1:
        ldy  #$00                       ; 58A1  A0 00

L58A3:
        lda  K_ZERO2,y                  ; 58A3  B9 AC 0F
        sta  (PTR2),y                   ; 58A6  91 FD
        iny                             ; 58A8  C8
        cpy  #$02                       ; 58A9  C0 02
        bne  L58A3                      ; 58AB  D0 F6

L58AD:
        clc                             ; 58AD  18
        lda  #$02                       ; 58AE  A9 02
        adc  D579F                      ; 58B0  6D 9F 57
        sta  D579F                      ; 58B3  8D 9F 57
        bcc  L58BB                      ; 58B6  90 03
        inc  D57A0                      ; 58B8  EE A0 57

L58BB:
        jsr  L5D7E                      ; 58BB  20 7E 5D
        jmp  L5BA8                      ; 58BE  4C A8 5B

L58C1:
        ldy  #$00                       ; 58C1  A0 00

L58C3:
        lda  K_SEVEN,y                  ; 58C3  B9 AA 0F
        sta  (PTR2),y                   ; 58C6  91 FD
        iny                             ; 58C8  C8
        cpy  #$02                       ; 58C9  C0 02
        bne  L58C3                      ; 58CB  D0 F6
        jmp  L58AD                      ; 58CD  4C AD 58

L58D0:
        lda  D57A5                      ; 58D0  AD A5 57
        sta  D579F                      ; 58D3  8D 9F 57
        lda  D57A5+1                    ; 58D6  AD A6 57
        sta  D57A0                      ; 58D9  8D A0 57
        jsr  L5909                      ; 58DC  20 09 59
        jmp  L5BA8                      ; 58DF  4C A8 5B

L58E2:
        lda  D57A5                      ; 58E2  AD A5 57
        sta  D579F                      ; 58E5  8D 9F 57
        lda  D57A5+1                    ; 58E8  AD A6 57
        sta  D57A0                      ; 58EB  8D A0 57
        jsr  L5DFF                      ; 58EE  20 FF 5D
        jmp  L5BA8                      ; 58F1  4C A8 5B

L58F4:
        lda  #$0F                       ; 58F4  A9 0F
        and  RESULT                     ; 58F6  25 28
        sta  RESULT                     ; 58F8  85 28
        clc                             ; 58FA  18
        lda  RESULT                     ; 58FB  A5 28
        adc  D579F                      ; 58FD  6D 9F 57
        sta  D579F                      ; 5900  8D 9F 57
        bcc  L5908                      ; 5903  90 03
        inc  D57A0                      ; 5905  EE A0 57

L5908:
        rts                             ; 5908  60

L5909:
        lda  D579A                      ; 5909  AD 9A 57
        sta  PTR2                       ; 590C  85 FD
        lda  D579B                      ; 590E  AD 9B 57
        sta  PTR2H                      ; 5911  85 FE
        ldy  #$00                       ; 5913  A0 00

L5915:
        lda  (PTR2),y                   ; 5915  B1 FD
        sta  a:RESULT,y                 ; 5917  99 28 00
        iny                             ; 591A  C8
        cpy  #$01                       ; 591B  C0 01
        bne  L5915                      ; 591D  D0 F6
        lda  RESULT                     ; 591F  A5 28
        sta  TMP29                      ; 5921  85 29
        lda  #$0F                       ; 5923  A9 0F
        and  TMP29                      ; 5925  25 29
        sta  TMP29                      ; 5927  85 29
        inc  PTR2                       ; 5929  E6 FD
        bne  L592F                      ; 592B  D0 02
        inc  PTR2H                      ; 592D  E6 FE

L592F:
        ldy  #$00                       ; 592F  A0 00

L5931:
        lda  (PTR2),y                   ; 5931  B1 FD
        sta  TK_LIT_FLAG,y              ; 5933  99 3D 20
        iny                             ; 5936  C8
        cpy  #$01                       ; 5937  C0 01
        bne  L5931                      ; 5939  D0 F6
        dec  TMP29                      ; 593B  C6 29
        clc                             ; 593D  18
        lda  TMP29                      ; 593E  A5 29
        adc  PTR2                       ; 5940  65 FD
        sta  PTR2                       ; 5942  85 FD
        bcc  L5948                      ; 5944  90 02
        inc  PTR2H                      ; 5946  E6 FE

L5948:
        ldy  #$00                       ; 5948  A0 00

L594A:
        lda  (PTR2),y                   ; 594A  B1 FD
        sta  a:TMP2A,y                  ; 594C  99 2A 00
        iny                             ; 594F  C8
        cpy  #$01                       ; 5950  C0 01
        bne  L594A                      ; 5952  D0 F6
        inc  PTR2                       ; 5954  E6 FD
        bne  L595A                      ; 5956  D0 02
        inc  PTR2H                      ; 5958  E6 FE

L595A:
        lda  PTR2                       ; 595A  A5 FD
        sta  PTR1                       ; 595C  85 FB
        lda  PTR2H                      ; 595E  A5 FE
        sta  PTR1H                      ; 5960  85 FC
        lda  #$03                       ; 5962  A9 03
        cmp  RESULT                     ; 5964  C5 28
        beq  L597C                      ; 5966  F0 14
        bcs  L596C                      ; 5968  B0 02
        bcc  L596C                      ; 596A  90 00

L596C:
        lda  #$A4                       ; 596C  A9 A4
        cmp  RESULT                     ; 596E  C5 28
        beq  L5976                      ; 5970  F0 04
        bcs  L5979                      ; 5972  B0 05
        bcc  L5976                      ; 5974  90 00

L5976:
        jmp  L5A6D                      ; 5976  4C 6D 5A

L5979:
        jmp  L5A0C                      ; 5979  4C 0C 5A

L597C:
        lda  #$02                       ; 597C  A9 02
        cmp  TK_LIT_FLAG                ; 597E  CD 3D 20
        beq  L5987                      ; 5981  F0 04
        bcs  L599D                      ; 5983  B0 18
        bcc  L5987                      ; 5985  90 00

L5987:
        lda  D57A7                      ; 5987  AD A7 57
        sta  PTR2                       ; 598A  85 FD
        lda  D57A7+1                    ; 598C  AD A8 57
        sta  PTR2H                      ; 598F  85 FE
        ldy  #$00                       ; 5991  A0 00

L5993:
        lda  K_MINUS,y                  ; 5993  B9 97 0F
        sta  (PTR2),y                   ; 5996  91 FD
        iny                             ; 5998  C8
        cpy  #$01                       ; 5999  C0 01
        bne  L5993                      ; 599B  D0 F6

L599D:
        jsr  L5DD0                      ; 599D  20 D0 5D
        lda  D579F                      ; 59A0  AD 9F 57
        sta  PTR2                       ; 59A3  85 FD
        lda  D57A0                      ; 59A5  AD A0 57
        sta  PTR2H                      ; 59A8  85 FE
        dec  TMP2A                      ; 59AA  C6 2A
        ldy  #$00                       ; 59AC  A0 00

L59AE:
        lda  (PTR1),y                   ; 59AE  B1 FB
        sta  (PTR2),y                   ; 59B0  91 FD
        iny                             ; 59B2  C8
        cpy  #$01                       ; 59B3  C0 01
        bne  L59AE                      ; 59B5  D0 F7

L59B7:
        inc  PTR1                       ; 59B7  E6 FB
        bne  L59BD                      ; 59B9  D0 02
        inc  PTR1H                      ; 59BB  E6 FC

L59BD:
        inc  PTR2                       ; 59BD  E6 FD
        bne  L59C3                      ; 59BF  D0 02
        inc  PTR2H                      ; 59C1  E6 FE

L59C3:
        ldy  #$00                       ; 59C3  A0 00

L59C5:
        lda  (PTR1),y                   ; 59C5  B1 FB
        sta  (PTR2),y                   ; 59C7  91 FD
        iny                             ; 59C9  C8
        cpy  #$01                       ; 59CA  C0 01
        bne  L59C5                      ; 59CC  D0 F7
        dec  TMP2A                      ; 59CE  C6 2A
        bne  L59E3                      ; 59D0  D0 11
        inc  PTR2                       ; 59D2  E6 FD
        bne  L59D8                      ; 59D4  D0 02
        inc  PTR2H                      ; 59D6  E6 FE

L59D8:
        lda  PTR2                       ; 59D8  A5 FD
        sta  D579F                      ; 59DA  8D 9F 57
        lda  PTR2H                      ; 59DD  A5 FE
        sta  D57A0                      ; 59DF  8D A0 57
        rts                             ; 59E2  60

L59E3:
        ldy  #$00                       ; 59E3  A0 00

L59E5:
        lda  K_QUOTE,y                  ; 59E5  B9 9E 0F
        cmp  (PTR1),y                   ; 59E8  D1 FB
        beq  L59F0                      ; 59EA  F0 04
        bcs  L59B7                      ; 59EC  B0 C9
        bcc  L59B7                      ; 59EE  90 C7

L59F0:
        iny                             ; 59F0  C8
        cpy  #$01                       ; 59F1  C0 01
        bne  L59E5                      ; 59F3  D0 F0
        beq  L59F7                      ; 59F5  F0 00

L59F7:
        inc  PTR2                       ; 59F7  E6 FD
        bne  L59FD                      ; 59F9  D0 02
        inc  PTR2H                      ; 59FB  E6 FE

L59FD:
        ldy  #$00                       ; 59FD  A0 00

L59FF:
        lda  K_QUOTE,y                  ; 59FF  B9 9E 0F
        sta  (PTR2),y                   ; 5A02  91 FD
        iny                             ; 5A04  C8
        cpy  #$01                       ; 5A05  C0 01
        bne  L59FF                      ; 5A07  D0 F6
        jmp  L59B7                      ; 5A09  4C B7 59

L5A0C:
        lda  #$13                       ; 5A0C  A9 13
        cmp  RESULT                     ; 5A0E  C5 28
        beq  L5A49                      ; 5A10  F0 37
        bcs  L5A16                      ; 5A12  B0 02
        bcc  L5A16                      ; 5A14  90 00

L5A16:
        lda  D579C                      ; 5A16  AD 9C 57
        cmp  K_LPAREN                   ; 5A19  CD 9A 0F
        beq  L5A25                      ; 5A1C  F0 07
        bcs  L5A22                      ; 5A1E  B0 02
        bcc  L5A22                      ; 5A20  90 00

L5A22:
        jsr  L5DD0                      ; 5A22  20 D0 5D

L5A25:
        lda  D579F                      ; 5A25  AD 9F 57
        sta  PTR2                       ; 5A28  85 FD
        lda  D57A0                      ; 5A2A  AD A0 57
        sta  PTR2H                      ; 5A2D  85 FE
        ldy  #$00                       ; 5A2F  A0 00

L5A31:
        lda  (PTR1),y                   ; 5A31  B1 FB
        sta  (PTR2),y                   ; 5A33  91 FD
        iny                             ; 5A35  C8
        cpy  TMP2A                      ; 5A36  C4 2A
        bne  L5A31                      ; 5A38  D0 F7
        clc                             ; 5A3A  18
        lda  TMP2A                      ; 5A3B  A5 2A
        adc  D579F                      ; 5A3D  6D 9F 57
        sta  D579F                      ; 5A40  8D 9F 57
        bcc  L5A48                      ; 5A43  90 03
        inc  D57A0                      ; 5A45  EE A0 57

L5A48:
        rts                             ; 5A48  60

L5A49:
        lda  D579C                      ; 5A49  AD 9C 57
        cmp  K_LPAREN                   ; 5A4C  CD 9A 0F
        beq  L5A25                      ; 5A4F  F0 D4
        bcs  L5A55                      ; 5A51  B0 02
        bcc  L5A55                      ; 5A53  90 00

L5A55:
        lda  D579C                      ; 5A55  AD 9C 57
        cmp  K_PLUS                     ; 5A58  CD 96 0F
        beq  L5A25                      ; 5A5B  F0 C8
        bcs  L5A61                      ; 5A5D  B0 02
        bcc  L5A61                      ; 5A5F  90 00

L5A61:
        lda  D579C                      ; 5A61  AD 9C 57
        cmp  K_MINUS                    ; 5A64  CD 97 0F
        beq  L5A25                      ; 5A67  F0 BC
        bcs  L5A22                      ; 5A69  B0 B7
        bcc  L5A22                      ; 5A6B  90 B5

L5A6D:
        jsr  L5DD0                      ; 5A6D  20 D0 5D
        lda  D579F                      ; 5A70  AD 9F 57
        sta  PTR2                       ; 5A73  85 FD
        lda  D57A0                      ; 5A75  AD A0 57
        sta  PTR2H                      ; 5A78  85 FE

L5A7A:
        ldy  #$00                       ; 5A7A  A0 00

L5A7C:
        lda  (PTR1),y                   ; 5A7C  B1 FB
        cmp  K_FF,y                     ; 5A7E  D9 A6 0F
        beq  L5A87                      ; 5A81  F0 04
        bcs  L5A99                      ; 5A83  B0 14
        bcc  L5A99                      ; 5A85  90 12

L5A87:
        iny                             ; 5A87  C8
        cpy  #$01                       ; 5A88  C0 01
        bne  L5A7C                      ; 5A8A  D0 F0
        beq  L5A8E                      ; 5A8C  F0 00

L5A8E:
        lda  PTR2                       ; 5A8E  A5 FD
        sta  D579F                      ; 5A90  8D 9F 57
        lda  PTR2H                      ; 5A93  A5 FE
        sta  D57A0                      ; 5A95  8D A0 57
        rts                             ; 5A98  60

L5A99:
        ldy  #$00                       ; 5A99  A0 00

L5A9B:
        lda  (PTR1),y                   ; 5A9B  B1 FB
        sta  a:RESULT,y                 ; 5A9D  99 28 00
        iny                             ; 5AA0  C8
        cpy  #$01                       ; 5AA1  C0 01
        bne  L5A9B                      ; 5AA3  D0 F6
        ldy  #$00                       ; 5AA5  A0 00

L5AA7:
        lda  a:RESULT,y                 ; 5AA7  B9 28 00
        sta  (PTR2),y                   ; 5AAA  91 FD
        iny                             ; 5AAC  C8
        cpy  #$01                       ; 5AAD  C0 01
        bne  L5AA7                      ; 5AAF  D0 F6
        inc  PTR2                       ; 5AB1  E6 FD
        bne  L5AB7                      ; 5AB3  D0 02
        inc  PTR2H                      ; 5AB5  E6 FE

L5AB7:
        inc  PTR1                       ; 5AB7  E6 FB
        bne  L5ABD                      ; 5AB9  D0 02
        inc  PTR1H                      ; 5ABB  E6 FC

L5ABD:
        lda  RESULT                     ; 5ABD  A5 28
        cmp  K_LPAREN                   ; 5ABF  CD 9A 0F
        beq  L5AC8                      ; 5AC2  F0 04
        bcs  L5A7A                      ; 5AC4  B0 B4
        bcc  L5A7A                      ; 5AC6  90 B2

L5AC8:
        lda  PTR1                       ; 5AC8  A5 FB
        sta  D57A1                      ; 5ACA  8D A1 57
        lda  PTR1H                      ; 5ACD  A5 FC
        sta  D57A2                      ; 5ACF  8D A2 57
        lda  PTR2                       ; 5AD2  A5 FD
        sta  D57A3                      ; 5AD4  8D A3 57
        lda  PTR2H                      ; 5AD7  A5 FE
        sta  D57A4                      ; 5AD9  8D A4 57
        ldy  #$00                       ; 5ADC  A0 00

L5ADE:
        lda  (PTR1),y                   ; 5ADE  B1 FB
        sta  a:PTR2,y                   ; 5AE0  99 FD 00
        iny                             ; 5AE3  C8
        cpy  #$02                       ; 5AE4  C0 02
        bne  L5ADE                      ; 5AE6  D0 F6
        lda  #<D5794                    ; 5AE8  A9 94
        sta  PTR1                       ; 5AEA  85 FB
        lda  #>D5794                    ; 5AEC  A9 57
        sta  PTR1H                      ; 5AEE  85 FC
        jsr  L5E26                      ; 5AF0  20 26 5E
        lda  D57A1                      ; 5AF3  AD A1 57
        sta  PTR1                       ; 5AF6  85 FB
        lda  D57A2                      ; 5AF8  AD A2 57
        sta  PTR1H                      ; 5AFB  85 FC
        lda  D57A3                      ; 5AFD  AD A3 57
        sta  PTR2                       ; 5B00  85 FD
        lda  D57A4                      ; 5B02  AD A4 57
        sta  PTR2H                      ; 5B05  85 FE
        lda  #$30                       ; 5B07  A9 30
        cmp  D5795                      ; 5B09  CD 95 57
        beq  L5B2C                      ; 5B0C  F0 1E
        bcs  L5B12                      ; 5B0E  B0 02
        bcc  L5B12                      ; 5B10  90 00

L5B12:
        ldy  #$00                       ; 5B12  A0 00

L5B14:
        lda  D5795,y                    ; 5B14  B9 95 57
        sta  (PTR2),y                   ; 5B17  91 FD
        iny                             ; 5B19  C8
        cpy  #$04                       ; 5B1A  C0 04
        bne  L5B14                      ; 5B1C  D0 F6
        clc                             ; 5B1E  18
        lda  #$04                       ; 5B1F  A9 04
        adc  PTR2                       ; 5B21  65 FD
        sta  PTR2                       ; 5B23  85 FD
        bcc  L5B29                      ; 5B25  90 02
        inc  PTR2H                      ; 5B27  E6 FE

L5B29:
        jmp  L5B88                      ; 5B29  4C 88 5B

L5B2C:
        lda  #$30                       ; 5B2C  A9 30
        cmp  D5796                      ; 5B2E  CD 96 57
        beq  L5B51                      ; 5B31  F0 1E
        bcs  L5B37                      ; 5B33  B0 02
        bcc  L5B37                      ; 5B35  90 00

L5B37:
        ldy  #$00                       ; 5B37  A0 00

L5B39:
        lda  D5796,y                    ; 5B39  B9 96 57
        sta  (PTR2),y                   ; 5B3C  91 FD
        iny                             ; 5B3E  C8
        cpy  #$03                       ; 5B3F  C0 03
        bne  L5B39                      ; 5B41  D0 F6
        clc                             ; 5B43  18
        lda  #$03                       ; 5B44  A9 03
        adc  PTR2                       ; 5B46  65 FD
        sta  PTR2                       ; 5B48  85 FD
        bcc  L5B4E                      ; 5B4A  90 02
        inc  PTR2H                      ; 5B4C  E6 FE

L5B4E:
        jmp  L5B88                      ; 5B4E  4C 88 5B

L5B51:
        lda  #$30                       ; 5B51  A9 30
        cmp  D5797                      ; 5B53  CD 97 57
        beq  L5B76                      ; 5B56  F0 1E
        bcs  L5B5C                      ; 5B58  B0 02
        bcc  L5B5C                      ; 5B5A  90 00

L5B5C:
        ldy  #$00                       ; 5B5C  A0 00

L5B5E:
        lda  D5797,y                    ; 5B5E  B9 97 57
        sta  (PTR2),y                   ; 5B61  91 FD
        iny                             ; 5B63  C8
        cpy  #$02                       ; 5B64  C0 02
        bne  L5B5E                      ; 5B66  D0 F6
        clc                             ; 5B68  18
        lda  #$02                       ; 5B69  A9 02
        adc  PTR2                       ; 5B6B  65 FD
        sta  PTR2                       ; 5B6D  85 FD
        bcc  L5B73                      ; 5B6F  90 02
        inc  PTR2H                      ; 5B71  E6 FE

L5B73:
        jmp  L5B88                      ; 5B73  4C 88 5B

L5B76:
        ldy  #$00                       ; 5B76  A0 00

L5B78:
        lda  D5798,y                    ; 5B78  B9 98 57
        sta  (PTR2),y                   ; 5B7B  91 FD
        iny                             ; 5B7D  C8
        cpy  #$01                       ; 5B7E  C0 01
        bne  L5B78                      ; 5B80  D0 F6
        inc  PTR2                       ; 5B82  E6 FD
        bne  L5B88                      ; 5B84  D0 02
        inc  PTR2H                      ; 5B86  E6 FE

L5B88:
        ldy  #$00                       ; 5B88  A0 00

L5B8A:
        lda  K_RPAREN,y                 ; 5B8A  B9 9B 0F
        sta  (PTR2),y                   ; 5B8D  91 FD
        iny                             ; 5B8F  C8
        cpy  #$01                       ; 5B90  C0 01
        bne  L5B8A                      ; 5B92  D0 F6
        inc  PTR2                       ; 5B94  E6 FD
        bne  L5B9A                      ; 5B96  D0 02
        inc  PTR2H                      ; 5B98  E6 FE

L5B9A:
        clc                             ; 5B9A  18
        lda  #$02                       ; 5B9B  A9 02
        adc  PTR1                       ; 5B9D  65 FB
        sta  PTR1                       ; 5B9F  85 FB
        bcc  L5BA5                      ; 5BA1  90 02
        inc  PTR1H                      ; 5BA3  E6 FC

L5BA5:
        jmp  L5A7A                      ; 5BA5  4C 7A 5A

L5BA8:
        jsr  L5BF8                      ; 5BA8  20 F8 5B

L5BAB:
        lda  #$08                       ; 5BAB  A9 08
        cmp  RESULT                     ; 5BAD  C5 28
        beq  L5BB8                      ; 5BAF  F0 07
        bcs  L5BB5                      ; 5BB1  B0 02
        bcc  L5BB8                      ; 5BB3  90 03

L5BB5:
        jmp  L5884                      ; 5BB5  4C 84 58

L5BB8:
        lda  #$0A                       ; 5BB8  A9 0A
        cmp  RESULT                     ; 5BBA  C5 28
        beq  L5BE0                      ; 5BBC  F0 22
        bcs  L5BC2                      ; 5BBE  B0 02
        bcc  L5BC2                      ; 5BC0  90 00

L5BC2:
        lda  #$11                       ; 5BC2  A9 11
        cmp  RESULT                     ; 5BC4  C5 28
        beq  L5BE6                      ; 5BC6  F0 1E
        bcs  L5BCC                      ; 5BC8  B0 02
        bcc  L5BCC                      ; 5BCA  90 00

L5BCC:
        lda  RESULT                     ; 5BCC  A5 28
        sta  TMP29                      ; 5BCE  85 29
        lda  #$F0                       ; 5BD0  A9 F0
        and  TMP29                      ; 5BD2  25 29
        sta  TMP29                      ; 5BD4  85 29
        lda  #$D0                       ; 5BD6  A9 D0
        cmp  TMP29                      ; 5BD8  C5 29
        beq  L5BEC                      ; 5BDA  F0 10
        bcs  L5BF2                      ; 5BDC  B0 14
        bcc  L5BF2                      ; 5BDE  90 12

L5BE0:
        jsr  L5909                      ; 5BE0  20 09 59
        jmp  L5BA8                      ; 5BE3  4C A8 5B

L5BE6:
        jsr  L5DFF                      ; 5BE6  20 FF 5D
        jmp  L5BA8                      ; 5BE9  4C A8 5B

L5BEC:
        jsr  L58F4                      ; 5BEC  20 F4 58
        jmp  L5BA8                      ; 5BEF  4C A8 5B

L5BF2:
        jsr  L5CB4                      ; 5BF2  20 B4 5C
        jmp  L5BA8                      ; 5BF5  4C A8 5B

L5BF8:
        lda  D5799                      ; 5BF8  AD 99 57
        sta  D579C                      ; 5BFB  8D 9C 57
        lda  D579D                      ; 5BFE  AD 9D 57
        sta  PTR1                       ; 5C01  85 FB
        lda  D579E                      ; 5C03  AD 9E 57
        sta  PTR1H                      ; 5C06  85 FC
        ldy  #$00                       ; 5C08  A0 00

L5C0A:
        lda  (PTR1),y                   ; 5C0A  B1 FB
        sta  D5799,y                    ; 5C0C  99 99 57
        iny                             ; 5C0F  C8
        cpy  #$03                       ; 5C10  C0 03
        bne  L5C0A                      ; 5C12  D0 F6
        lda  D5799                      ; 5C14  AD 99 57
        sta  RESULT                     ; 5C17  85 28
        lda  #$0A                       ; 5C19  A9 0A
        cmp  RESULT                     ; 5C1B  C5 28
        beq  L5C23                      ; 5C1D  F0 04
        bcs  L5C31                      ; 5C1F  B0 10
        bcc  L5C31                      ; 5C21  90 0E

L5C23:
        clc                             ; 5C23  18
        lda  #$03                       ; 5C24  A9 03
        adc  PTR1                       ; 5C26  65 FB
        sta  PTR1                       ; 5C28  85 FB
        bcc  L5C2E                      ; 5C2A  90 02
        inc  PTR1H                      ; 5C2C  E6 FC

L5C2E:
        jmp  L5C87                      ; 5C2E  4C 87 5C

L5C31:
        lda  RW_GO                      ; 5C31  AD FA 1C
        cmp  RESULT                     ; 5C34  C5 28
        beq  L5C23                      ; 5C36  F0 EB
        bcs  L5C3C                      ; 5C38  B0 02
        bcc  L5C3C                      ; 5C3A  90 00

L5C3C:
        lda  RW_IF                      ; 5C3C  AD 4D 1D
        cmp  RESULT                     ; 5C3F  C5 28
        beq  DT_SKIP_SLOT               ; 5C41  F0 30
        bcs  L5C47                      ; 5C43  B0 02
        bcc  L5C47                      ; 5C45  90 00

L5C47:
        lda  RW_ELSE                    ; 5C47  AD 92 1C
        cmp  RESULT                     ; 5C4A  C5 28
        beq  DT_SKIP_SLOT               ; 5C4C  F0 25
        bcs  L5C52                      ; 5C4E  B0 02
        bcc  L5C52                      ; 5C50  90 00

L5C52:
        lda  RW_ERROR                   ; 5C52  AD B1 1C
        cmp  RESULT                     ; 5C55  C5 28
        beq  DT_SKIP_SLOT               ; 5C57  F0 1A
        bcs  L5C5D                      ; 5C59  B0 02
        bcc  L5C5D                      ; 5C5B  90 00

L5C5D:
        lda  RW_END                     ; 5C5D  AD 98 1C
        cmp  RESULT                     ; 5C60  C5 28
        beq  DT_SKIP_SLOT               ; 5C62  F0 0F
        bcs  L5C68                      ; 5C64  B0 02
        bcc  L5C68                      ; 5C66  90 00

L5C68:
        lda  RW_INVALID                 ; 5C68  AD 8A 1D
        cmp  RESULT                     ; 5C6B  C5 28
        beq  DT_SKIP_SLOT               ; 5C6D  F0 04
        bcs  DT_SKIP_ONE                ; 5C6F  B0 10
        bcc  DT_SKIP_ONE                ; 5C71  90 0E

DT_SKIP_SLOT:
        clc                             ; 5C73  18
        lda  #$05                       ; 5C74  A9 05
        adc  PTR1                       ; 5C76  65 FB
        sta  PTR1                       ; 5C78  85 FB
        bcc  L5C7E                      ; 5C7A  90 02
        inc  PTR1H                      ; 5C7C  E6 FC

L5C7E:
        jmp  L5C87                      ; 5C7E  4C 87 5C

DT_SKIP_ONE:
        inc  PTR1                       ; 5C81  E6 FB
        bne  L5C87                      ; 5C83  D0 02
        inc  PTR1H                      ; 5C85  E6 FC

L5C87:
        lda  PTR1                       ; 5C87  A5 FB
        sta  D579D                      ; 5C89  8D 9D 57
        lda  PTR1H                      ; 5C8C  A5 FC
        sta  D579E                      ; 5C8E  8D 9E 57
        rts                             ; 5C91  60

L5C92:
        lda  RESULT                     ; 5C92  A5 28
        sta  TMP2A                      ; 5C94  85 2A
        lda  #$E0                       ; 5C96  A9 E0
        and  TMP2A                      ; 5C98  25 2A
        sta  TMP2A                      ; 5C9A  85 2A
        lda  #$E0                       ; 5C9C  A9 E0
        cmp  TMP2A                      ; 5C9E  C5 2A
        beq  L5CAD                      ; 5CA0  F0 0B
        bcs  L5CA6                      ; 5CA2  B0 02
        bcc  L5CA6                      ; 5CA4  90 00

L5CA6:
        jsr  L5DA8                      ; 5CA6  20 A8 5D
        jsr  L5CB4                      ; 5CA9  20 B4 5C
        rts                             ; 5CAC  60

L5CAD:
        jsr  L5CB4                      ; 5CAD  20 B4 5C
        jsr  L5D7E                      ; 5CB0  20 7E 5D
        rts                             ; 5CB3  60

L5CB4:
        lda  #<RESERVED_WORDS           ; 5CB4  A9 8D
        sta  PTR1                       ; 5CB6  85 FB
        lda  #>RESERVED_WORDS           ; 5CB8  A9 1B
        sta  PTR1H                      ; 5CBA  85 FC

L5CBC:
        ldy  #$00                       ; 5CBC  A0 00

L5CBE:
        lda  RW_TABLE_END,y             ; 5CBE  B9 59 1F
        cmp  (PTR1),y                   ; 5CC1  D1 FB
        beq  L5CC9                      ; 5CC3  F0 04
        bcs  L5D14                      ; 5CC5  B0 4D
        bcc  L5D14                      ; 5CC7  90 4B

L5CC9:
        iny                             ; 5CC9  C8
        cpy  #$01                       ; 5CCA  C0 01
        bne  L5CBE                      ; 5CCC  D0 F0
        beq  L5CD0                      ; 5CCE  F0 00

L5CD0:
        lda  K_PLUS                     ; 5CD0  AD 96 0F
        cmp  RESULT                     ; 5CD3  C5 28
        beq  L5CE6                      ; 5CD5  F0 0F
        bcs  L5CDB                      ; 5CD7  B0 02
        bcc  L5CDB                      ; 5CD9  90 00

L5CDB:
        lda  K_MINUS                    ; 5CDB  AD 97 0F
        cmp  RESULT                     ; 5CDE  C5 28
        beq  L5CE6                      ; 5CE0  F0 04
        bcs  L5CF5                      ; 5CE2  B0 11
        bcc  L5CF5                      ; 5CE4  90 0F

L5CE6:
        lda  D579C                      ; 5CE6  AD 9C 57
        cmp  K_LPAREN                   ; 5CE9  CD 9A 0F
        beq  L5CF5                      ; 5CEC  F0 07
        bcs  L5CF2                      ; 5CEE  B0 02
        bcc  L5CF2                      ; 5CF0  90 00

L5CF2:
        jsr  L5DD0                      ; 5CF2  20 D0 5D

L5CF5:
        lda  D579F                      ; 5CF5  AD 9F 57
        sta  PTR2                       ; 5CF8  85 FD
        lda  D57A0                      ; 5CFA  AD A0 57
        sta  PTR2H                      ; 5CFD  85 FE
        ldy  #$00                       ; 5CFF  A0 00

L5D01:
        lda  a:RESULT,y                 ; 5D01  B9 28 00
        sta  (PTR2),y                   ; 5D04  91 FD
        iny                             ; 5D06  C8
        cpy  #$01                       ; 5D07  C0 01
        bne  L5D01                      ; 5D09  D0 F6
        inc  PTR2                       ; 5D0B  E6 FD
        bne  L5D11                      ; 5D0D  D0 02
        inc  PTR2H                      ; 5D0F  E6 FE

L5D11:
        jmp  L5D73                      ; 5D11  4C 73 5D

L5D14:
        ldy  #$00                       ; 5D14  A0 00

L5D16:
        lda  (PTR1),y                   ; 5D16  B1 FB
        sta  a:TMP29,y                  ; 5D18  99 29 00
        iny                             ; 5D1B  C8
        cpy  #$01                       ; 5D1C  C0 01
        bne  L5D16                      ; 5D1E  D0 F6
        inc  PTR1                       ; 5D20  E6 FB
        bne  L5D26                      ; 5D22  D0 02
        inc  PTR1H                      ; 5D24  E6 FC

L5D26:
        ldy  #$00                       ; 5D26  A0 00

L5D28:
        lda  a:RESULT,y                 ; 5D28  B9 28 00
        cmp  (PTR1),y                   ; 5D2B  D1 FB
        beq  L5D33                      ; 5D2D  F0 04
        bcs  L5D3A                      ; 5D2F  B0 09
        bcc  L5D3A                      ; 5D31  90 07

L5D33:
        iny                             ; 5D33  C8
        cpy  #$01                       ; 5D34  C0 01
        bne  L5D28                      ; 5D36  D0 F0
        beq  L5D4A                      ; 5D38  F0 10

L5D3A:
        inc  TMP29                      ; 5D3A  E6 29
        clc                             ; 5D3C  18
        lda  TMP29                      ; 5D3D  A5 29
        adc  PTR1                       ; 5D3F  65 FB
        sta  PTR1                       ; 5D41  85 FB
        bcc  L5D47                      ; 5D43  90 02
        inc  PTR1H                      ; 5D45  E6 FC

L5D47:
        jmp  L5CBC                      ; 5D47  4C BC 5C

L5D4A:
        inc  PTR1                       ; 5D4A  E6 FB
        bne  L5D50                      ; 5D4C  D0 02
        inc  PTR1H                      ; 5D4E  E6 FC

L5D50:
        jsr  L5DD0                      ; 5D50  20 D0 5D
        lda  D579F                      ; 5D53  AD 9F 57
        sta  PTR2                       ; 5D56  85 FD
        lda  D57A0                      ; 5D58  AD A0 57
        sta  PTR2H                      ; 5D5B  85 FE
        ldy  #$00                       ; 5D5D  A0 00

L5D5F:
        lda  (PTR1),y                   ; 5D5F  B1 FB
        sta  (PTR2),y                   ; 5D61  91 FD
        iny                             ; 5D63  C8
        cpy  TMP29                      ; 5D64  C4 29
        bne  L5D5F                      ; 5D66  D0 F7
        clc                             ; 5D68  18
        lda  TMP29                      ; 5D69  A5 29
        adc  PTR2                       ; 5D6B  65 FD
        sta  PTR2                       ; 5D6D  85 FD
        bcc  L5D73                      ; 5D6F  90 02
        inc  PTR2H                      ; 5D71  E6 FE

L5D73:
        lda  PTR2                       ; 5D73  A5 FD
        sta  D579F                      ; 5D75  8D 9F 57
        lda  PTR2H                      ; 5D78  A5 FE
        sta  D57A0                      ; 5D7A  8D A0 57
        rts                             ; 5D7D  60

L5D7E:
        lda  D579D                      ; 5D7E  AD 9D 57
        sta  PTR1                       ; 5D81  85 FB
        lda  D579E                      ; 5D83  AD 9E 57
        sta  PTR1H                      ; 5D86  85 FC
        ldy  #$00                       ; 5D88  A0 00

L5D8A:
        lda  (PTR1),y                   ; 5D8A  B1 FB
        sta  a:RESULT,y                 ; 5D8C  99 28 00
        iny                             ; 5D8F  C8
        cpy  #$01                       ; 5D90  C0 01
        bne  L5D8A                      ; 5D92  D0 F6
        lda  RESULT                     ; 5D94  A5 28
        sta  TMP29                      ; 5D96  85 29
        lda  #$F0                       ; 5D98  A9 F0
        and  TMP29                      ; 5D9A  25 29
        sta  TMP29                      ; 5D9C  85 29
        lda  #$D0                       ; 5D9E  A9 D0
        cmp  TMP29                      ; 5DA0  C5 29
        beq  L5DCF                      ; 5DA2  F0 2B
        bcs  L5DA8                      ; 5DA4  B0 02
        bcc  L5DA8                      ; 5DA6  90 00

L5DA8:
        lda  D57A5+1                    ; 5DA8  AD A6 57
        cmp  D57A0                      ; 5DAB  CD A0 57
        beq  L5DB4                      ; 5DAE  F0 04
        bcs  L5DC0                      ; 5DB0  B0 0E
        bcc  L5DCF                      ; 5DB2  90 1B

L5DB4:
        lda  D57A5                      ; 5DB4  AD A5 57
        cmp  D579F                      ; 5DB7  CD 9F 57
        beq  L5DCC                      ; 5DBA  F0 10
        bcs  L5DC0                      ; 5DBC  B0 02
        bcc  L5DCF                      ; 5DBE  90 0F

L5DC0:
        lda  D57A5                      ; 5DC0  AD A5 57
        sta  D579F                      ; 5DC3  8D 9F 57
        lda  D57A5+1                    ; 5DC6  AD A6 57
        sta  D57A0                      ; 5DC9  8D A0 57

L5DCC:
        jsr  L5DD0                      ; 5DCC  20 D0 5D

L5DCF:
        rts                             ; 5DCF  60

L5DD0:
        lda  D579F                      ; 5DD0  AD 9F 57
        sta  PTR2                       ; 5DD3  85 FD
        lda  D57A0                      ; 5DD5  AD A0 57
        sta  PTR2H                      ; 5DD8  85 FE
        lda  PTR2                       ; 5DDA  A5 FD
        bne  L5DE0                      ; 5DDC  D0 02
        dec  PTR2H                      ; 5DDE  C6 FE

L5DE0:
        dec  PTR2                       ; 5DE0  C6 FD
        ldy  #$00                       ; 5DE2  A0 00

L5DE4:
        lda  K_SPACE,y                  ; 5DE4  B9 92 0F
        cmp  (PTR2),y                   ; 5DE7  D1 FD
        beq  L5DEF                      ; 5DE9  F0 04
        bcs  L5DF6                      ; 5DEB  B0 09
        bcc  L5DF6                      ; 5DED  90 07

L5DEF:
        iny                             ; 5DEF  C8
        cpy  #$01                       ; 5DF0  C0 01
        bne  L5DE4                      ; 5DF2  D0 F0
        beq  L5DFE                      ; 5DF4  F0 08

L5DF6:
        inc  D579F                      ; 5DF6  EE 9F 57
        bne  L5DFE                      ; 5DF9  D0 03
        inc  D57A0                      ; 5DFB  EE A0 57

L5DFE:
        rts                             ; 5DFE  60

L5DFF:
        lda  D579F                      ; 5DFF  AD 9F 57
        sta  PTR2                       ; 5E02  85 FD
        lda  D57A0                      ; 5E04  AD A0 57
        sta  PTR2H                      ; 5E07  85 FE
        ldy  #$00                       ; 5E09  A0 00

L5E0B:
        lda  K_PERIOD,y                 ; 5E0B  B9 9C 0F
        sta  (PTR2),y                   ; 5E0E  91 FD
        iny                             ; 5E10  C8
        cpy  #$01                       ; 5E11  C0 01
        bne  L5E0B                      ; 5E13  D0 F6
        inc  PTR2                       ; 5E15  E6 FD
        bne  L5E1B                      ; 5E17  D0 02
        inc  PTR2H                      ; 5E19  E6 FE

L5E1B:
        lda  PTR2                       ; 5E1B  A5 FD
        sta  D579F                      ; 5E1D  8D 9F 57
        lda  PTR2H                      ; 5E20  A5 FE
        sta  D57A0                      ; 5E22  8D A0 57
        rts                             ; 5E25  60

L5E26:
        ldy  #$00                       ; 5E26  A0 00
        lda  #$30                       ; 5E28  A9 30

L5E2A:
        sta  (PTR1),y                   ; 5E2A  91 FB
        iny                             ; 5E2C  C8
        cpy  #$05                       ; 5E2D  C0 05
        bne  L5E2A                      ; 5E2F  D0 F9
        lda  PTR2H                      ; 5E31  A5 FE
        beq  L5EAD                      ; 5E33  F0 78
        asl  PTR2H                      ; 5E35  06 FE
        bcc  L5E44                      ; 5E37  90 0B
        lda  #<D5F42                    ; 5E39  A9 42
        sta  W62                        ; 5E3B  85 62
        lda  #>D5F42                    ; 5E3D  A9 5F
        sta  W63                        ; 5E3F  85 63
        jsr  L5F2A                      ; 5E41  20 2A 5F

L5E44:
        asl  PTR2H                      ; 5E44  06 FE
        bcc  L5E53                      ; 5E46  90 0B
        lda  #<D5F47                    ; 5E48  A9 47
        sta  W62                        ; 5E4A  85 62
        lda  #>D5F47                    ; 5E4C  A9 5F
        sta  W63                        ; 5E4E  85 63
        jsr  L5F2A                      ; 5E50  20 2A 5F

L5E53:
        asl  PTR2H                      ; 5E53  06 FE
        bcc  L5E62                      ; 5E55  90 0B
        lda  #<D5F4C                    ; 5E57  A9 4C
        sta  W62                        ; 5E59  85 62
        lda  #>D5F4C                    ; 5E5B  A9 5F
        sta  W63                        ; 5E5D  85 63
        jsr  L5F2A                      ; 5E5F  20 2A 5F

L5E62:
        asl  PTR2H                      ; 5E62  06 FE
        bcc  L5E71                      ; 5E64  90 0B
        lda  #<D5F51                    ; 5E66  A9 51
        sta  W62                        ; 5E68  85 62
        lda  #>D5F51                    ; 5E6A  A9 5F
        sta  W63                        ; 5E6C  85 63
        jsr  L5F2A                      ; 5E6E  20 2A 5F

L5E71:
        asl  PTR2H                      ; 5E71  06 FE
        bcc  L5E80                      ; 5E73  90 0B
        lda  #<D5F56                    ; 5E75  A9 56
        sta  W62                        ; 5E77  85 62
        lda  #>D5F56                    ; 5E79  A9 5F
        sta  W63                        ; 5E7B  85 63
        jsr  L5F2A                      ; 5E7D  20 2A 5F

L5E80:
        asl  PTR2H                      ; 5E80  06 FE
        bcc  L5E8F                      ; 5E82  90 0B
        lda  #<D5F5B                    ; 5E84  A9 5B
        sta  W62                        ; 5E86  85 62
        lda  #>D5F5B                    ; 5E88  A9 5F
        sta  W63                        ; 5E8A  85 63
        jsr  L5F2A                      ; 5E8C  20 2A 5F

L5E8F:
        asl  PTR2H                      ; 5E8F  06 FE
        bcc  L5E9E                      ; 5E91  90 0B
        lda  #<D5F60                    ; 5E93  A9 60
        sta  W62                        ; 5E95  85 62
        lda  #>D5F60                    ; 5E97  A9 5F
        sta  W63                        ; 5E99  85 63
        jsr  L5F2A                      ; 5E9B  20 2A 5F

L5E9E:
        asl  PTR2H                      ; 5E9E  06 FE
        bcc  L5EAD                      ; 5EA0  90 0B
        lda  #<D5F65                    ; 5EA2  A9 65
        sta  W62                        ; 5EA4  85 62
        lda  #>D5F65                    ; 5EA6  A9 5F
        sta  W63                        ; 5EA8  85 63
        jsr  L5F2A                      ; 5EAA  20 2A 5F

L5EAD:
        lda  PTR2                       ; 5EAD  A5 FD
        beq  L5F29                      ; 5EAF  F0 78
        asl  PTR2                       ; 5EB1  06 FD
        bcc  L5EC0                      ; 5EB3  90 0B
        lda  #<D5F6A                    ; 5EB5  A9 6A
        sta  W62                        ; 5EB7  85 62
        lda  #>D5F6A                    ; 5EB9  A9 5F
        sta  W63                        ; 5EBB  85 63
        jsr  L5F2A                      ; 5EBD  20 2A 5F

L5EC0:
        asl  PTR2                       ; 5EC0  06 FD
        bcc  L5ECF                      ; 5EC2  90 0B
        lda  #<D5F6F                    ; 5EC4  A9 6F
        sta  W62                        ; 5EC6  85 62
        lda  #>D5F6F                    ; 5EC8  A9 5F
        sta  W63                        ; 5ECA  85 63
        jsr  L5F2A                      ; 5ECC  20 2A 5F

L5ECF:
        asl  PTR2                       ; 5ECF  06 FD
        bcc  L5EDE                      ; 5ED1  90 0B
        lda  #<D5F74                    ; 5ED3  A9 74
        sta  W62                        ; 5ED5  85 62
        lda  #>D5F74                    ; 5ED7  A9 5F
        sta  W63                        ; 5ED9  85 63
        jsr  L5F2A                      ; 5EDB  20 2A 5F

L5EDE:
        asl  PTR2                       ; 5EDE  06 FD
        bcc  L5EED                      ; 5EE0  90 0B
        lda  #<D5F79                    ; 5EE2  A9 79
        sta  W62                        ; 5EE4  85 62
        lda  #>D5F79                    ; 5EE6  A9 5F
        sta  W63                        ; 5EE8  85 63
        jsr  L5F2A                      ; 5EEA  20 2A 5F

L5EED:
        asl  PTR2                       ; 5EED  06 FD
        bcc  L5EFC                      ; 5EEF  90 0B
        lda  #<D5F7E                    ; 5EF1  A9 7E
        sta  W62                        ; 5EF3  85 62
        lda  #>D5F7E                    ; 5EF5  A9 5F
        sta  W63                        ; 5EF7  85 63
        jsr  L5F2A                      ; 5EF9  20 2A 5F

L5EFC:
        asl  PTR2                       ; 5EFC  06 FD
        bcc  L5F0B                      ; 5EFE  90 0B
        lda  #<D5F83                    ; 5F00  A9 83
        sta  W62                        ; 5F02  85 62
        lda  #>D5F83                    ; 5F04  A9 5F
        sta  W63                        ; 5F06  85 63
        jsr  L5F2A                      ; 5F08  20 2A 5F

L5F0B:
        asl  PTR2                       ; 5F0B  06 FD
        bcc  L5F1A                      ; 5F0D  90 0B
        lda  #<D5F88                    ; 5F0F  A9 88
        sta  W62                        ; 5F11  85 62
        lda  #>D5F88                    ; 5F13  A9 5F
        sta  W63                        ; 5F15  85 63
        jsr  L5F2A                      ; 5F17  20 2A 5F

L5F1A:
        asl  PTR2                       ; 5F1A  06 FD
        bcc  L5F29                      ; 5F1C  90 0B
        lda  #<D5F8D                    ; 5F1E  A9 8D
        sta  W62                        ; 5F20  85 62
        lda  #>D5F8D                    ; 5F22  A9 5F
        sta  W63                        ; 5F24  85 63
        jsr  L5F2A                      ; 5F26  20 2A 5F

L5F29:
        rts                             ; 5F29  60

L5F2A:
        ldy  #$05                       ; 5F2A  A0 05
        ldx  #$05                       ; 5F2C  A2 05
        sed                             ; 5F2E  F8
        clc                             ; 5F2F  18

L5F30:
        dey                             ; 5F30  88
        lda  (W62),y                    ; 5F31  B1 62
        eor  #$50                       ; 5F33  49 50
        adc  (PTR1),y                   ; 5F35  71 FB
        and  #$0F                       ; 5F37  29 0F
        ora  #$30                       ; 5F39  09 30
        sta  (PTR1),y                   ; 5F3B  91 FB
        dex                             ; 5F3D  CA
        bne  L5F30                      ; 5F3E  D0 F0
        cld                             ; 5F40  D8
        rts                             ; 5F41  60
D5F42:
        .byte "32768"                   ; 5F42
D5F47:
        .byte "16384"                   ; 5F47
D5F4C:
        .byte "08192"                   ; 5F4C
D5F51:
        .byte "04096"                   ; 5F51
D5F56:
        .byte "02048"                   ; 5F56
D5F5B:
        .byte "01024"                   ; 5F5B
D5F60:
        .byte "00512"                   ; 5F60
D5F65:
        .byte "00256"                   ; 5F65
D5F6A:
        .byte "00128"                   ; 5F6A
D5F6F:
        .byte "00064"                   ; 5F6F
D5F74:
        .byte "00032"                   ; 5F74
D5F79:
        .byte "00016"                   ; 5F79
D5F7E:
        .byte "00008"                   ; 5F7E
D5F83:
        .byte "00004"                   ; 5F83
D5F88:
        .byte "00002"                   ; 5F88
D5F8D:
        .byte "00001"                   ; 5F8D

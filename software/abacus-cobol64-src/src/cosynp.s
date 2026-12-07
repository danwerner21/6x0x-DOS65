; ----------------------------------------------------------------------
; COSYNP.prg
; load address $20D8, length $22A7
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
MUL16               = $0AA6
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
K_STAR              = $0F94
K_PLUS              = $0F96
K_MINUS             = $0F97
K_LPAREN            = $0F9A
K_RPAREN            = $0F9B
K_PERIOD            = $0F9C
K_QUOTE             = $0F9E
K_CR                = $0FA5
K_FF                = $0FA6
K_SEVEN             = $0FAA
K_ZERO2             = $0FAC
MSG_INVALID         = $1069
MSG_MEM_EXCEEDED    = $10D4
ERR_COUNT           = $11DD
LINE_HDR            = $169D
LINE_NUM            = $169E
LINE_LINK           = $16A1
K_WORD_0            = $170F
K_WORD_1            = $1711
K_WORD_9999         = $1713
LIB_FLAG_171A       = $171A
COMPILE_NEXT        = $18DF
SEQ_FCB             = $19E3
SEQ_FCB_MODE        = $19E7
SEQ_FCB_TYPE        = $19ED
UNPACK_BCD3         = $1AAC
PRINT_LINE          = $1B0B
PRINT_OUTBUF        = $1B17
RESERVED_WORDS      = $1B8D
RW_ADVANCING        = $1BB1
RW_AFTER            = $1BBC
RW_ALPHABETIC       = $1BC3
RW_AT               = $1BDC
RW_BEFORE           = $1BE8
RW_BY               = $1BF0
RW_DEPENDING        = $1C6C
RW_DIVISION         = $1C88
RW_ELSE             = $1C92
RW_END              = $1C98
RW_EQUAL            = $1CAA
RW_ERROR            = $1CB1
RW_EXIT             = $1CB8
RW_FROM             = $1CF4
RW_GO               = $1CFA
RW_GIVING           = $1D2C
RW_GREATER          = $1D34
RW_IF               = $1D4D
RW_INPUT            = $1D61
RW_INTO             = $1D84
RW_INVALID          = $1D8A
RW_IS               = $1D93
RW_I_O              = $1D97
RW_KEY              = $1D9C
RW_LESS             = $1DA8
RW_LINE             = $1DAE
RW_LINES            = $1DB4
RW_NEXT             = $1DD1
RW_NOT              = $1DD7
RW_NUMERIC          = $1DDC
RW_ON               = $1E0B
RW_OUTPUT           = $1E23
RW_PROCEDURE        = $1E42
RW_RECORD           = $1E67
RW_ROUNDED          = $1E82
RW_RUN              = $1E8B
RW_SENTENCE         = $1EAB
RW_SIZE             = $1ECC
RW_THAN             = $1F14
RW_THROUGH          = $1F1A
RW_THRU             = $1F23
RW_TO               = $1F30
RW_TABLE_END        = $1F59
TK_LIT_FLAG         = $203D
PH_STATUS           = $6503
PH_TAB_PTR          = $6508
PH_PROC_START       = $650A
PH_ERRORS           = $650F
PH_ALLOC            = $6510

        .segment "LOADADDR"
        .word $20D8
        .segment "CODE"
        .org $20D8


; ======================================================================
;  COSYNP - compiler pass 2: PROCEDURE DIVISION (overlay, at $20D8)
;  Checks each statement, dispatching on its verb token ($10-$2F, from the
;  reserved-word table) through G_VERB_TABLE.  There is no separate object
;  code: CORD runs the tokenised source, and COSYNP fills in the operand
;  slots the editor reserved (IF/ELSE/ON ERROR/AT END/INVALID KEY: the line
;  and address where the branch continues) and sets PH_PROC_START.
;  When finished it calls COMPILE_NEXT in the resident module.
; ======================================================================
L20D8:
        jmp  L21F8                      ; 20D8  4C F8 21

L20DB:
        lda  K_WORD_9999+1              ; 20DB  AD 14 17
        cmp  D3747                      ; 20DE  CD 47 37
        beq  L20E7                      ; 20E1  F0 04
        bcs  L2148                      ; 20E3  B0 63
        bcc  L20F3                      ; 20E5  90 0C

L20E7:
        lda  K_WORD_9999                ; 20E7  AD 13 17
        cmp  D3746                      ; 20EA  CD 46 37
        beq  L2148                      ; 20ED  F0 59
        bcs  L2148                      ; 20EF  B0 57
        bcc  L20F3                      ; 20F1  90 00

L20F3:
        lda  D3746                      ; 20F3  AD 46 37
        sta  PTR1                       ; 20F6  85 FB
        lda  D3747                      ; 20F8  AD 47 37
        sta  PTR1H                      ; 20FB  85 FC
        ldy  #$00                       ; 20FD  A0 00

L20FF:
        lda  (PTR1),y                   ; 20FF  B1 FB
        sta  D3749,y                    ; 2101  99 49 37
        iny                             ; 2104  C8
        cpy  #$05                       ; 2105  C0 05
        bne  L20FF                      ; 2107  D0 F6
        lda  #$B5                       ; 2109  A9 B5
        cmp  D3749                      ; 210B  CD 49 37
        beq  L211F                      ; 210E  F0 0F
        bcs  L2114                      ; 2110  B0 02
        bcc  L2114                      ; 2112  90 00

L2114:
        lda  #$C5                       ; 2114  A9 C5
        cmp  D3749                      ; 2116  CD 49 37
        beq  L211F                      ; 2119  F0 04
        bcs  L213B                      ; 211B  B0 1E
        bcc  L213B                      ; 211D  90 1C

L211F:
        lda  K_WORD_0                   ; 211F  AD 0F 17
        sta  D3746                      ; 2122  8D 46 37
        lda  K_WORD_0+1                 ; 2125  AD 10 17
        sta  D3747                      ; 2128  8D 47 37
        clc                             ; 212B  18
        lda  D374A                      ; 212C  AD 4A 37
        adc  D3746                      ; 212F  6D 46 37
        sta  D3746                      ; 2132  8D 46 37
        bcc  L213A                      ; 2135  90 03
        inc  D3747                      ; 2137  EE 47 37

L213A:
        rts                             ; 213A  60

L213B:
        lda  D374A                      ; 213B  AD 4A 37
        sta  D3746                      ; 213E  8D 46 37
        lda  D374B                      ; 2141  AD 4B 37
        sta  D3747                      ; 2144  8D 47 37
        rts                             ; 2147  60

L2148:
        lda  #$00                       ; 2148  A9 00
        sta  D3749                      ; 214A  8D 49 37
        rts                             ; 214D  60
D214E:
        .byte $00,$00,$00,$00,$00,$00,$00,$00; 214E
D2156:
        .byte "**SUBSCRIPT ERRO"        ; 2156
        .byte $52,$0D                   ; 2166
OPND_ERROR:
        .byte $F0                       ; 2168
D2169:
        .byte "**DUPLICATE PARA"        ; 2169
        .byte $47,$52,$41,$50,$48,$20,$4E,$41,$4D,$45,$0D; 2179
D2184:
        .byte $F0                       ; 2184
D2185:
        .byte $12                       ; 2185
D2186:
        .byte "**PARAGRAPH MUST"        ; 2186
        .byte $20,$45,$4E,$44,$20,$49,$4E,$20,$50,$45,$52,$49,$4F,$44,$0D; 2196
D21A5:
        .byte "**IMPERATIVE STA"        ; 21A5
        .byte $54,$45,$4D,$45,$4E,$54,$20,$45,$52,$52,$4F,$52,$0D; 21B5
D21C2:
        .byte "**UNDEFINED DATA"        ; 21C2
        .byte $20,$4E,$41,$4D,$45,$20,$45,$52,$52,$4F,$52,$0D; 21D2
D21DE:
        .byte $00                       ; 21DE
D21DF:
        .byte $00                       ; 21DF
D21E0:
        .byte "**ELSE WITHOUT I"        ; 21E0
        .byte $46,$20,$45,$52,$52,$4F,$52,$0D; 21F0

L21F8:
        jmp  L2214                      ; 21F8  4C 14 22
        .byte $20,$49,$1B,$A0,$00,$B9,$0C,$12,$D9,$D9,$0E,$F0,$04,$B0,$09,$90; 21FB
        .byte $07,$C8,$C0,$02,$D0,$EF,$F0,$01,$00; 220B

L2214:
        lda  RW_PROCEDURE               ; 2214  AD 42 1E
        cmp  VERB                       ; 2217  C5 67
        beq  L2225                      ; 2219  F0 0A
        bcs  L221F                      ; 221B  B0 02
        bcc  L221F                      ; 221D  90 00

L221F:
        jsr  L3A3D                      ; 221F  20 3D 3A

L2222:
        jmp  L3A55                      ; 2222  4C 55 3A

L2225:
        jsr  L3A1E                      ; 2225  20 1E 3A
        lda  #$01                       ; 2228  A9 01
        cmp  CMP_ABORT                  ; 222A  CD B3 0E
        beq  L2222                      ; 222D  F0 F3
        bcs  L2233                      ; 222F  B0 02
        bcc  L2233                      ; 2231  90 00

L2233:
        lda  D35A0                      ; 2233  AD A0 35
        sta  PH_PROC_START              ; 2236  8D 0A 65
        lda  D35A1                      ; 2239  AD A1 35
        sta  PH_PROC_START+1            ; 223C  8D 0B 65
        lda  #$10                       ; 223F  A9 10
        cmp  VERB                       ; 2241  C5 67
        beq  L2249                      ; 2243  F0 04
        bcs  L229A                      ; 2245  B0 53
        bcc  L229A                      ; 2247  90 51

L2249:
        jsr  P_NEXT_TOKEN               ; 2249  20 A5 35
        jsr  L3992                      ; 224C  20 92 39
        jsr  L27DB                      ; 224F  20 DB 27
        jsr  P_NEXT_TOKEN               ; 2252  20 A5 35
        lda  #$11                       ; 2255  A9 11
        cmp  VERB                       ; 2257  C5 67
        beq  L225F                      ; 2259  F0 04
        bcs  L2294                      ; 225B  B0 37
        bcc  L2294                      ; 225D  90 35

L225F:
        lda  #$01                       ; 225F  A9 01
        sta  CMP_FLAG4                  ; 2261  8D B4 0E
        jsr  P_NEXT_TOKEN               ; 2264  20 A5 35
        lda  RW_EXIT                    ; 2267  AD B8 1C
        cmp  VERB                       ; 226A  C5 67
        beq  L2272                      ; 226C  F0 04
        bcs  L227F                      ; 226E  B0 0F
        bcc  L227F                      ; 2270  90 0D

L2272:
        jsr  P_NEXT_TOKEN               ; 2272  20 A5 35
        lda  #$11                       ; 2275  A9 11
        cmp  VERB                       ; 2277  C5 67
        beq  L2282                      ; 2279  F0 07
        bcs  L229A                      ; 227B  B0 1D
        bcc  L229A                      ; 227D  90 1B

L227F:
        jmp  NEXT_STATEMENT             ; 227F  4C DE 36

L2282:
        lda  #$01                       ; 2282  A9 01
        sta  CMP_FLAG4                  ; 2284  8D B4 0E
        jsr  P_NEXT_TOKEN               ; 2287  20 A5 35
        lda  #$10                       ; 228A  A9 10
        cmp  VERB                       ; 228C  C5 67
        beq  L2249                      ; 228E  F0 B9
        bcs  L229A                      ; 2290  B0 08
        bcc  L229A                      ; 2292  90 06

L2294:
        jsr  L3A49                      ; 2294  20 49 3A
        jmp  NEXT_STATEMENT             ; 2297  4C DE 36

L229A:
        jsr  PRINT_INVALID              ; 229A  20 A3 22

SKIP_STATEMENT:
        jsr  L22C8                      ; 229D  20 C8 22
        jmp  L3693                      ; 22A0  4C 93 36

PRINT_INVALID:
        lda  #<MSG_INVALID              ; 22A3  A9 69
        sta  PTR1                       ; 22A5  85 FB
        lda  #>MSG_INVALID              ; 22A7  A9 10
        sta  PTR1H                      ; 22A9  85 FC
        jsr  L39BE                      ; 22AB  20 BE 39
        rts                             ; 22AE  60

TAKE_SLOT:
        lda  IP                         ; 22AF  A5 65
        sta  D21DE                      ; 22B1  8D DE 21
        lda  IPH                        ; 22B4  A5 66
        sta  D21DF                      ; 22B6  8D DF 21
        clc                             ; 22B9  18
        lda  #$04                       ; 22BA  A9 04
        adc  IP                         ; 22BC  65 65
        sta  IP                         ; 22BE  85 65
        bcc  L22C4                      ; 22C0  90 02
        inc  IPH                        ; 22C2  E6 66

L22C4:
        jsr  P_NEXT_TOKEN               ; 22C4  20 A5 35
        rts                             ; 22C7  60

L22C8:
        lda  #$00                       ; 22C8  A9 00
        sta  CMP_FLAG2                  ; 22CA  8D B2 0E
        lda  #$00                       ; 22CD  A9 00
        sta  CMP_FLAG1                  ; 22CF  8D B1 0E
        lda  #$01                       ; 22D2  A9 01
        sta  CMP_FLAG4                  ; 22D4  8D B4 0E
        lda  #$10                       ; 22D7  A9 10
        cmp  VERB                       ; 22D9  C5 67
        beq  L22EB                      ; 22DB  F0 0E
        bcs  L2312                      ; 22DD  B0 33
        bcc  L22E1                      ; 22DF  90 00

L22E1:
        lda  #$27                       ; 22E1  A9 27
        cmp  VERB                       ; 22E3  C5 67
        beq  L22EB                      ; 22E5  F0 04
        bcs  L22EB                      ; 22E7  B0 02
        bcc  L2312                      ; 22E9  90 27

L22EB:
        lda  RW_NEXT                    ; 22EB  AD D1 1D
        cmp  VERB                       ; 22EE  C5 67
        beq  SKIP_NEXT_TOKEN            ; 22F0  F0 1A
        bcs  L22F6                      ; 22F2  B0 02
        bcc  L22F6                      ; 22F4  90 00

L22F6:
        lda  #$11                       ; 22F6  A9 11
        cmp  VERB                       ; 22F8  C5 67
        beq  SKIP_NEXT_TOKEN            ; 22FA  F0 10
        bcs  L2300                      ; 22FC  B0 02
        bcc  L2300                      ; 22FE  90 00

L2300:
        lda  RW_ELSE                    ; 2300  AD 92 1C
        cmp  VERB                       ; 2303  C5 67
        beq  SKIP_SLOT                  ; 2305  F0 15
        bcs  L230B                      ; 2307  B0 02
        bcc  L230B                      ; 2309  90 00

L230B:
        rts                             ; 230B  60

SKIP_NEXT_TOKEN:
        jsr  P_NEXT_TOKEN               ; 230C  20 A5 35
        jmp  L22C8                      ; 230F  4C C8 22

L2312:
        lda  #$0A                       ; 2312  A9 0A
        cmp  VERB                       ; 2314  C5 67
        beq  SKIP_NEXT_TOKEN            ; 2316  F0 F4
        bcs  L2335                      ; 2318  B0 1B
        bcc  L2335                      ; 231A  90 19

SKIP_SLOT:
        clc                             ; 231C  18
        lda  #$02                       ; 231D  A9 02
        adc  IP                         ; 231F  65 65
        sta  IP                         ; 2321  85 65
        bcc  L2327                      ; 2323  90 02
        inc  IPH                        ; 2325  E6 66

L2327:
        clc                             ; 2327  18
        lda  #$02                       ; 2328  A9 02
        adc  IP                         ; 232A  65 65
        sta  IP                         ; 232C  85 65
        bcc  L2332                      ; 232E  90 02
        inc  IPH                        ; 2330  E6 66

L2332:
        jmp  SKIP_NEXT_TOKEN            ; 2332  4C 0C 23

L2335:
        lda  RW_ERROR                   ; 2335  AD B1 1C
        cmp  VERB                       ; 2338  C5 67
        beq  SKIP_SLOT                  ; 233A  F0 E0
        bcs  L2340                      ; 233C  B0 02
        bcc  L2340                      ; 233E  90 00

L2340:
        lda  RW_END                     ; 2340  AD 98 1C
        cmp  VERB                       ; 2343  C5 67
        beq  SKIP_SLOT                  ; 2345  F0 D5
        bcs  L234B                      ; 2347  B0 02
        bcc  L234B                      ; 2349  90 00

L234B:
        lda  RW_INVALID                 ; 234B  AD 8A 1D
        cmp  VERB                       ; 234E  C5 67
        beq  SKIP_SLOT                  ; 2350  F0 CA
        bcs  SKIP_NEXT_TOKEN            ; 2352  B0 B8
        bcc  SKIP_NEXT_TOKEN            ; 2354  90 B6

IS_DECIMAL_OPND:
        lda  #$00                       ; 2356  A9 00
        sta  RESULT                     ; 2358  85 28
        lda  #$B5                       ; 235A  A9 B5
        cmp  D3749                      ; 235C  CD 49 37
        beq  L2365                      ; 235F  F0 04
        bcs  L2374                      ; 2361  B0 11
        bcc  L2374                      ; 2363  90 0F

L2365:
        lda  #$00                       ; 2365  A9 00
        cmp  D374C                      ; 2367  CD 4C 37
        beq  L2374                      ; 236A  F0 08
        bcs  L2370                      ; 236C  B0 02
        bcc  L2370                      ; 236E  90 00

L2370:
        lda  #$01                       ; 2370  A9 01
        sta  RESULT                     ; 2372  85 28

L2374:
        rts                             ; 2374  60

L2375:
        lda  #$00                       ; 2375  A9 00
        sta  RESULT                     ; 2377  85 28
        lda  #$B5                       ; 2379  A9 B5
        cmp  D3733                      ; 237B  CD 33 37
        beq  L2384                      ; 237E  F0 04
        bcs  L2374                      ; 2380  B0 F2
        bcc  L2374                      ; 2382  90 F0

L2384:
        lda  #$00                       ; 2384  A9 00
        cmp  D3736                      ; 2386  CD 36 37
        beq  L2374                      ; 2389  F0 E9
        bcs  L2370                      ; 238B  B0 E3
        bcc  L2370                      ; 238D  90 E1

IS_INTEGER_OPND:
        lda  #$00                       ; 238F  A9 00
        sta  RESULT                     ; 2391  85 28
        lda  #$B5                       ; 2393  A9 B5
        cmp  D3749                      ; 2395  CD 49 37
        beq  L239E                      ; 2398  F0 04
        bcs  L2374                      ; 239A  B0 D8
        bcc  L2374                      ; 239C  90 D6

L239E:
        lda  #$00                       ; 239E  A9 00
        cmp  D374C                      ; 23A0  CD 4C 37
        beq  L2370                      ; 23A3  F0 CB
        bcs  L2374                      ; 23A5  B0 CD
        bcc  L2374                      ; 23A7  90 CB

L23A9:
        lda  #$00                       ; 23A9  A9 00
        sta  RESULT                     ; 23AB  85 28
        lda  #$B5                       ; 23AD  A9 B5
        cmp  D3733                      ; 23AF  CD 33 37
        beq  L23B8                      ; 23B2  F0 04
        bcs  L2374                      ; 23B4  B0 BE
        bcc  L2374                      ; 23B6  90 BC

L23B8:
        lda  #$00                       ; 23B8  A9 00
        cmp  D3736                      ; 23BA  CD 36 37
        beq  L2370                      ; 23BD  F0 B1
        bcs  L2374                      ; 23BF  B0 B3
        bcc  L2374                      ; 23C1  90 B1

L23C3:
        lda  #$13                       ; 23C3  A9 13
        cmp  OPND_TYPE                  ; 23C5  CD 43 37
        beq  L23D9                      ; 23C8  F0 0F
        bcs  L23CE                      ; 23CA  B0 02
        bcc  L23CE                      ; 23CC  90 00

L23CE:
        lda  #$03                       ; 23CE  A9 03
        cmp  OPND_TYPE                  ; 23D0  CD 43 37
        beq  L23D9                      ; 23D3  F0 04
        bcs  L23DE                      ; 23D5  B0 07
        bcc  L23DE                      ; 23D7  90 05

L23D9:
        lda  #$35                       ; 23D9  A9 35
        sta  OPND_TYPE                  ; 23DB  8D 43 37

L23DE:
        rts                             ; 23DE  60

PARSE_OPERAND:
        lda  #$00                       ; 23DF  A9 00
        sta  OPND_ERROR                 ; 23E1  8D 68 21
        ldy  #$00                       ; 23E4  A0 00
        lda  #$00                       ; 23E6  A9 00

L23E8:
        sta  D3749,y                    ; 23E8  99 49 37
        iny                             ; 23EB  C8
        cpy  #$05                       ; 23EC  C0 05
        bne  L23E8                      ; 23EE  D0 F8
        lda  #$0A                       ; 23F0  A9 0A
        cmp  VERB                       ; 23F2  C5 67
        beq  L23FD                      ; 23F4  F0 07
        bcs  L23FA                      ; 23F6  B0 02
        bcc  L23FA                      ; 23F8  90 00

L23FA:
        jmp  L26AD                      ; 23FA  4C AD 26

L23FD:
        jsr  L3992                      ; 23FD  20 92 39
        lda  OPND_TYPE                  ; 2400  AD 43 37
        sta  RESULT                     ; 2403  85 28
        lda  #<D2436                    ; 2405  A9 36
        sta  PTR1                       ; 2407  85 FB
        lda  #>D2436                    ; 2409  A9 24
        sta  PTR1H                      ; 240B  85 FC
        lsr  RESULT                     ; 240D  46 28
        lsr  RESULT                     ; 240F  46 28
        lsr  RESULT                     ; 2411  46 28
        lsr  RESULT                     ; 2413  46 28
        clc                             ; 2415  18
        lda  RESULT                     ; 2416  A5 28
        adc  RESULT                     ; 2418  65 28
        sta  RESULT                     ; 241A  85 28
        clc                             ; 241C  18
        lda  RESULT                     ; 241D  A5 28
        adc  PTR1                       ; 241F  65 FB
        sta  PTR1                       ; 2421  85 FB
        bcc  L2427                      ; 2423  90 02
        inc  PTR1H                      ; 2425  E6 FC

L2427:
        ldy  #$00                       ; 2427  A0 00

L2429:
        lda  (PTR1),y                   ; 2429  B1 FB
        sta  a:PTR2,y                   ; 242B  99 FD 00
        iny                             ; 242E  C8
        cpy  #$02                       ; 242F  C0 02
        bne  L2429                      ; 2431  D0 F6
        jmp  (PTR2)                     ; 2433  6C FD 00
D2436:
        .word L2627                     ; 2436
        .word L26EC                     ; 2438
        .word L244A                     ; 243A
        .word L2784                     ; 243C
        .word L244B                     ; 243E
        .word L2602                     ; 2440
        .word L272A                     ; 2442
        .word L272A                     ; 2444
        .word L244A                     ; 2446
        .word L244A                     ; 2448

L244A:
        rts                             ; 244A  60

L244B:
        lda  #<D214E                    ; 244B  A9 4E
        sta  PTR2                       ; 244D  85 FD
        lda  #>D214E                    ; 244F  A9 21
        sta  PTR2H                      ; 2451  85 FE
        ldy  #$00                       ; 2453  A0 00
        lda  #$00                       ; 2455  A9 00

L2457:
        sta  D214E,y                    ; 2457  99 4E 21
        iny                             ; 245A  C8
        cpy  #$08                       ; 245B  C0 08
        bne  L2457                      ; 245D  D0 F8
        lda  D3744                      ; 245F  AD 44 37
        sta  PTR1                       ; 2462  85 FB
        lda  D3745                      ; 2464  AD 45 37
        sta  PTR1H                      ; 2467  85 FC

L2469:
        ldy  #$00                       ; 2469  A0 00

L246B:
        lda  (PTR1),y                   ; 246B  B1 FB
        sta  D38A5,y                    ; 246D  99 A5 38
        iny                             ; 2470  C8
        cpy  #$0A                       ; 2471  C0 0A
        bne  L246B                      ; 2473  D0 F6
        clc                             ; 2475  18
        lda  #$02                       ; 2476  A9 02
        adc  PTR2                       ; 2478  65 FD
        sta  PTR2                       ; 247A  85 FD
        bcc  L2480                      ; 247C  90 02
        inc  PTR2H                      ; 247E  E6 FE

L2480:
        ldy  #$00                       ; 2480  A0 00

L2482:
        lda  a:PTR1,y                   ; 2482  B9 FB 00
        sta  (PTR2),y                   ; 2485  91 FD
        iny                             ; 2487  C8
        cpy  #$02                       ; 2488  C0 02
        bne  L2482                      ; 248A  D0 F6
        lda  K_WORD_0+1                 ; 248C  AD 10 17
        cmp  D38A8                      ; 248F  CD A8 38
        beq  L2498                      ; 2492  F0 04
        bcs  L24A4                      ; 2494  B0 0E
        bcc  L24A4                      ; 2496  90 0C

L2498:
        lda  K_WORD_0                   ; 2498  AD 0F 17
        cmp  D38A7                      ; 249B  CD A7 38
        beq  L24B1                      ; 249E  F0 11
        bcs  L24A4                      ; 24A0  B0 02
        bcc  L24A4                      ; 24A2  90 00

L24A4:
        lda  D38A7                      ; 24A4  AD A7 38
        sta  PTR1                       ; 24A7  85 FB
        lda  D38A8                      ; 24A9  AD A8 38
        sta  PTR1H                      ; 24AC  85 FC
        jmp  L2469                      ; 24AE  4C 69 24

L24B1:
        jsr  P_NEXT_TOKEN               ; 24B1  20 A5 35
        lda  K_LPAREN                   ; 24B4  AD 9A 0F
        cmp  VERB                       ; 24B7  C5 67
        beq  L24BF                      ; 24B9  F0 04
        bcs  L24D0                      ; 24BB  B0 13
        bcc  L24D0                      ; 24BD  90 11

L24BF:
        jsr  P_NEXT_TOKEN               ; 24BF  20 A5 35
        lda  K_PLUS                     ; 24C2  AD 96 0F
        cmp  VERB                       ; 24C5  C5 67
        beq  L24CD                      ; 24C7  F0 04
        bcs  L24D3                      ; 24C9  B0 08
        bcc  L24D3                      ; 24CB  90 06

L24CD:
        jmp  L256D                      ; 24CD  4C 6D 25

L24D0:
        jmp  L25F1                      ; 24D0  4C F1 25

L24D3:
        lda  #$0A                       ; 24D3  A9 0A
        cmp  VERB                       ; 24D5  C5 67
        beq  L24DD                      ; 24D7  F0 04
        bcs  L24D0                      ; 24D9  B0 F5
        bcc  L24D0                      ; 24DB  90 F3

L24DD:
        lda  OPND                       ; 24DD  A5 68
        sta  PTR1                       ; 24DF  85 FB
        lda  OPNDH                      ; 24E1  A5 69
        sta  PTR1H                      ; 24E3  85 FC
        ldy  #$00                       ; 24E5  A0 00

L24E7:
        lda  (PTR1),y                   ; 24E7  B1 FB
        sta  D3738,y                    ; 24E9  99 38 37
        iny                             ; 24EC  C8
        cpy  #$06                       ; 24ED  C0 06
        bne  L24E7                      ; 24EF  D0 F6
        lda  #$13                       ; 24F1  A9 13
        cmp  D3738                      ; 24F3  CD 38 37
        beq  L24FC                      ; 24F6  F0 04
        bcs  L24FF                      ; 24F8  B0 05
        bcc  L24FF                      ; 24FA  90 03

L24FC:
        jmp  L2599                      ; 24FC  4C 99 25

L24FF:
        lda  #$85                       ; 24FF  A9 85
        cmp  D3738                      ; 2501  CD 38 37
        beq  L250A                      ; 2504  F0 04
        bcs  L250D                      ; 2506  B0 05
        bcc  L250D                      ; 2508  90 03

L250A:
        jmp  L25A4                      ; 250A  4C A4 25

L250D:
        lda  #$35                       ; 250D  A9 35
        cmp  D3738                      ; 250F  CD 38 37
        beq  L2523                      ; 2512  F0 0F
        bcs  L2518                      ; 2514  B0 02
        bcc  L2518                      ; 2516  90 00

L2518:
        lda  #$75                       ; 2518  A9 75
        cmp  D3738                      ; 251A  CD 38 37
        beq  L2523                      ; 251D  F0 04
        bcs  L24D0                      ; 251F  B0 AF
        bcc  L24D0                      ; 2521  90 AD

L2523:
        lda  K_WORD_9999+1              ; 2523  AD 14 17
        cmp  D373C                      ; 2526  CD 3C 37
        beq  L252F                      ; 2529  F0 04
        bcs  L256A                      ; 252B  B0 3D
        bcc  L253B                      ; 252D  90 0C

L252F:
        lda  K_WORD_9999                ; 252F  AD 13 17
        cmp  D373B                      ; 2532  CD 3B 37
        beq  L256A                      ; 2535  F0 33
        bcs  L256A                      ; 2537  B0 31
        bcc  L253B                      ; 2539  90 00

L253B:
        lda  D373B                      ; 253B  AD 3B 37
        sta  PTR1                       ; 253E  85 FB
        lda  D373C                      ; 2540  AD 3C 37
        sta  PTR1H                      ; 2543  85 FC
        ldy  #$00                       ; 2545  A0 00

L2547:
        lda  (PTR1),y                   ; 2547  B1 FB
        sta  D373E,y                    ; 2549  99 3E 37
        iny                             ; 254C  C8
        cpy  #$05                       ; 254D  C0 05
        bne  L2547                      ; 254F  D0 F6
        lda  #$B5                       ; 2551  A9 B5
        cmp  D373E                      ; 2553  CD 3E 37
        beq  L255C                      ; 2556  F0 04
        bcs  L256A                      ; 2558  B0 10
        bcc  L256A                      ; 255A  90 0E

L255C:
        lda  #$00                       ; 255C  A9 00
        cmp  D3741                      ; 255E  CD 41 37
        beq  L2567                      ; 2561  F0 04
        bcs  L256A                      ; 2563  B0 05
        bcc  L256A                      ; 2565  90 03

L2567:
        jmp  L25B8                      ; 2567  4C B8 25

L256A:
        jmp  L25F1                      ; 256A  4C F1 25

L256D:
        jsr  P_NEXT_TOKEN               ; 256D  20 A5 35
        lda  #$0A                       ; 2570  A9 0A
        cmp  VERB                       ; 2572  C5 67
        beq  L257A                      ; 2574  F0 04
        bcs  L256A                      ; 2576  B0 F2
        bcc  L256A                      ; 2578  90 F0

L257A:
        lda  OPND                       ; 257A  A5 68
        sta  PTR1                       ; 257C  85 FB
        lda  OPNDH                      ; 257E  A5 69
        sta  PTR1H                      ; 2580  85 FC
        ldy  #$00                       ; 2582  A0 00

L2584:
        lda  (PTR1),y                   ; 2584  B1 FB
        sta  D3738,y                    ; 2586  99 38 37
        iny                             ; 2589  C8
        cpy  #$06                       ; 258A  C0 06
        bne  L2584                      ; 258C  D0 F6
        lda  #$13                       ; 258E  A9 13
        cmp  D3738                      ; 2590  CD 38 37
        beq  L2599                      ; 2593  F0 04
        bcs  L256A                      ; 2595  B0 D3
        bcc  L256A                      ; 2597  90 D1

L2599:
        lda  #$00                       ; 2599  A9 00
        cmp  D373A                      ; 259B  CD 3A 37
        beq  L2567                      ; 259E  F0 C7
        bcs  L256A                      ; 25A0  B0 C8
        bcc  L256A                      ; 25A2  90 C6

L25A4:
        ldy  #$00                       ; 25A4  A0 00

L25A6:
        lda  (PTR2),y                   ; 25A6  B1 FD
        cmp  D373B,y                    ; 25A8  D9 3B 37
        beq  L25B1                      ; 25AB  F0 04
        bcs  L25F1                      ; 25AD  B0 42
        bcc  L25F1                      ; 25AF  90 40

L25B1:
        iny                             ; 25B1  C8
        cpy  #$02                       ; 25B2  C0 02
        bne  L25A6                      ; 25B4  D0 F0
        beq  L25B8                      ; 25B6  F0 00

L25B8:
        sec                             ; 25B8  38
        lda  PTR2                       ; 25B9  A5 FD
        sbc  #$02                       ; 25BB  E9 02
        sta  PTR2                       ; 25BD  85 FD
        bcs  L25C3                      ; 25BF  B0 02
        dec  PTR2H                      ; 25C1  C6 FE

L25C3:
        ldy  #$00                       ; 25C3  A0 00

L25C5:
        lda  K_WORD_0,y                 ; 25C5  B9 0F 17
        cmp  (PTR2),y                   ; 25C8  D1 FD
        beq  L25D0                      ; 25CA  F0 04
        bcs  L25D7                      ; 25CC  B0 09
        bcc  L25D7                      ; 25CE  90 07

L25D0:
        iny                             ; 25D0  C8
        cpy  #$02                       ; 25D1  C0 02
        bne  L25C5                      ; 25D3  D0 F0
        beq  L25DA                      ; 25D5  F0 03

L25D7:
        jmp  L24BF                      ; 25D7  4C BF 24

L25DA:
        jsr  P_NEXT_TOKEN               ; 25DA  20 A5 35
        lda  K_RPAREN                   ; 25DD  AD 9B 0F
        cmp  VERB                       ; 25E0  C5 67
        beq  L25E8                      ; 25E2  F0 04
        bcs  L25F1                      ; 25E4  B0 0B
        bcc  L25F1                      ; 25E6  90 09

L25E8:
        jsr  L20DB                      ; 25E8  20 DB 20
        lda  #$35                       ; 25EB  A9 35
        sta  OPND_TYPE                  ; 25ED  8D 43 37
        rts                             ; 25F0  60

L25F1:
        lda  #<D2156                    ; 25F1  A9 56
        sta  PTR1                       ; 25F3  85 FB
        lda  #>D2156                    ; 25F5  A9 21
        sta  PTR1H                      ; 25F7  85 FC

L25F9:
        jsr  L39BE                      ; 25F9  20 BE 39
        lda  #$01                       ; 25FC  A9 01
        sta  OPND_ERROR                 ; 25FE  8D 68 21
        rts                             ; 2601  60

L2602:
        lda  D3744                      ; 2602  AD 44 37
        sta  PTR1                       ; 2605  85 FB
        lda  D3745                      ; 2607  AD 45 37
        sta  PTR1H                      ; 260A  85 FC
        ldy  #$00                       ; 260C  A0 00

L260E:
        lda  (PTR1),y                   ; 260E  B1 FB
        sta  D38A5,y                    ; 2610  99 A5 38
        iny                             ; 2613  C8
        cpy  #$0A                       ; 2614  C0 0A
        bne  L260E                      ; 2616  D0 F6
        lda  D38A7                      ; 2618  AD A7 38
        sta  D3744                      ; 261B  8D 44 37
        lda  D38A8                      ; 261E  AD A8 38
        sta  D3745                      ; 2621  8D 45 37
        jmp  L244B                      ; 2624  4C 4B 24

L2627:
        lda  D3745                      ; 2627  AD 45 37
        sta  D3750                      ; 262A  8D 50 37
        lda  D3744                      ; 262D  AD 44 37
        cmp  #$01                       ; 2630  C9 01
        beq  L264B                      ; 2632  F0 17
        bcs  L2638                      ; 2634  B0 02
        bcc  L2638                      ; 2636  90 00

L2638:
        lda  D3744                      ; 2638  AD 44 37
        cmp  #$00                       ; 263B  C9 00
        beq  L2667                      ; 263D  F0 28
        bcs  L2643                      ; 263F  B0 02
        bcc  L2643                      ; 2641  90 00

L2643:
        jsr  PRINT_INVALID              ; 2643  20 A3 22
        lda  #$01                       ; 2646  A9 01
        sta  OPND_ERROR                 ; 2648  8D 68 21

L264B:
        lda  K_WORD_0                   ; 264B  AD 0F 17
        sta  D3746                      ; 264E  8D 46 37
        lda  K_WORD_0+1                 ; 2651  AD 10 17
        sta  D3747                      ; 2654  8D 47 37
        clc                             ; 2657  18
        lda  D3750                      ; 2658  AD 50 37
        adc  D3746                      ; 265B  6D 46 37
        sta  D3746                      ; 265E  8D 46 37
        bcc  L2666                      ; 2661  90 03
        inc  D3747                      ; 2663  EE 47 37

L2666:
        rts                             ; 2666  60

L2667:
        jsr  P_NEXT_TOKEN               ; 2667  20 A5 35
        lda  #$0A                       ; 266A  A9 0A
        cmp  VERB                       ; 266C  C5 67
        beq  L2674                      ; 266E  F0 04
        bcs  L2643                      ; 2670  B0 D1
        bcc  L2643                      ; 2672  90 CF

L2674:
        jsr  L3992                      ; 2674  20 92 39
        lda  #$03                       ; 2677  A9 03
        cmp  OPND_TYPE                  ; 2679  CD 43 37
        beq  L2682                      ; 267C  F0 04
        bcs  L2643                      ; 267E  B0 C3
        bcc  L2643                      ; 2680  90 C1

L2682:
        clc                             ; 2682  18
        lda  D3745                      ; 2683  AD 45 37
        adc  D3750                      ; 2686  6D 50 37
        sta  D3750                      ; 2689  8D 50 37
        lda  D3750                      ; 268C  AD 50 37
        cmp  #$78                       ; 268F  C9 78
        beq  L2697                      ; 2691  F0 04
        bcs  L2643                      ; 2693  B0 AE
        bcc  L2697                      ; 2695  90 00

L2697:
        lda  D3744                      ; 2697  AD 44 37
        cmp  #$03                       ; 269A  C9 03
        beq  L264B                      ; 269C  F0 AD
        bcs  L26A2                      ; 269E  B0 02
        bcc  L26A2                      ; 26A0  90 00

L26A2:
        lda  D3744                      ; 26A2  AD 44 37
        cmp  #$02                       ; 26A5  C9 02
        beq  L2667                      ; 26A7  F0 BE
        bcs  L2643                      ; 26A9  B0 98
        bcc  L2643                      ; 26AB  90 96

L26AD:
        lda  K_PLUS                     ; 26AD  AD 96 0F
        cmp  VERB                       ; 26B0  C5 67
        beq  L26C3                      ; 26B2  F0 0F
        bcs  L26B8                      ; 26B4  B0 02
        bcc  L26B8                      ; 26B6  90 00

L26B8:
        lda  K_MINUS                    ; 26B8  AD 97 0F
        cmp  VERB                       ; 26BB  C5 67
        beq  L26C3                      ; 26BD  F0 04
        bcs  L26E3                      ; 26BF  B0 22
        bcc  L26E3                      ; 26C1  90 20

L26C3:
        lda  #$01                       ; 26C3  A9 01
        sta  D374D                      ; 26C5  8D 4D 37
        jsr  P_NEXT_TOKEN               ; 26C8  20 A5 35
        lda  #$0A                       ; 26CB  A9 0A
        cmp  VERB                       ; 26CD  C5 67
        beq  L26D5                      ; 26CF  F0 04
        bcs  L26E3                      ; 26D1  B0 10
        bcc  L26E3                      ; 26D3  90 0E

L26D5:
        jsr  L3992                      ; 26D5  20 92 39
        lda  #$13                       ; 26D8  A9 13
        cmp  OPND_TYPE                  ; 26DA  CD 43 37
        beq  L26EC                      ; 26DD  F0 0D
        bcs  L26E3                      ; 26DF  B0 02
        bcc  L26E3                      ; 26E1  90 00

L26E3:
        jsr  PRINT_INVALID              ; 26E3  20 A3 22
        lda  #$01                       ; 26E6  A9 01
        sta  OPND_ERROR                 ; 26E8  8D 68 21
        rts                             ; 26EB  60

L26EC:
        ldy  #$00                       ; 26EC  A0 00

L26EE:
        lda  D3744,y                    ; 26EE  B9 44 37
        sta  D374B,y                    ; 26F1  99 4B 37
        iny                             ; 26F4  C8
        cpy  #$02                       ; 26F5  C0 02
        bne  L26EE                      ; 26F7  D0 F5
        lda  K_WORD_0                   ; 26F9  AD 0F 17
        sta  D3746                      ; 26FC  8D 46 37
        lda  K_WORD_0+1                 ; 26FF  AD 10 17
        sta  D3747                      ; 2702  8D 47 37
        lda  D374B                      ; 2705  AD 4B 37
        sta  D374A                      ; 2708  8D 4A 37
        clc                             ; 270B  18
        lda  D374C                      ; 270C  AD 4C 37
        adc  D374A                      ; 270F  6D 4A 37
        sta  D374A                      ; 2712  8D 4A 37
        clc                             ; 2715  18
        lda  D374A                      ; 2716  AD 4A 37
        adc  D3746                      ; 2719  6D 46 37
        sta  D3746                      ; 271C  8D 46 37
        bcc  L2724                      ; 271F  90 03
        inc  D3747                      ; 2721  EE 47 37

L2724:
        lda  #$B5                       ; 2724  A9 B5
        sta  D3749                      ; 2726  8D 49 37
        rts                             ; 2729  60

L272A:
        lda  D3744                      ; 272A  AD 44 37
        sta  PTR1                       ; 272D  85 FB
        lda  D3745                      ; 272F  AD 45 37
        sta  PTR1H                      ; 2732  85 FC
        ldy  #$00                       ; 2734  A0 00

L2736:
        lda  (PTR1),y                   ; 2736  B1 FB
        sta  SEQ_FCB,y                  ; 2738  99 E3 19
        iny                             ; 273B  C8
        cpy  #$31                       ; 273C  C0 31
        bne  L2736                      ; 273E  D0 F6
        lda  K_WORD_9999+1              ; 2740  AD 14 17
        cmp  D3747                      ; 2743  CD 47 37
        beq  L274C                      ; 2746  F0 04
        bcs  L2758                      ; 2748  B0 0E
        bcc  L2780                      ; 274A  90 34

L274C:
        lda  K_WORD_9999                ; 274C  AD 13 17
        cmp  D3746                      ; 274F  CD 46 37
        beq  L2780                      ; 2752  F0 2C
        bcs  L2758                      ; 2754  B0 02
        bcc  L2780                      ; 2756  90 28

L2758:
        lda  SEQ_FCB_MODE               ; 2758  AD E7 19
        sta  D3746                      ; 275B  8D 46 37
        lda  SEQ_FCB_MODE+1             ; 275E  AD E8 19
        sta  D3747                      ; 2761  8D 47 37
        lda  K_WORD_0+1                 ; 2764  AD 10 17
        cmp  D3747                      ; 2767  CD 47 37
        beq  L2770                      ; 276A  F0 04
        bcs  L277F                      ; 276C  B0 11
        bcc  L277F                      ; 276E  90 0F

L2770:
        lda  K_WORD_0                   ; 2770  AD 0F 17
        cmp  D3746                      ; 2773  CD 46 37
        beq  L277C                      ; 2776  F0 04
        bcs  L277F                      ; 2778  B0 05
        bcc  L277F                      ; 277A  90 03

L277C:
        jmp  L26E3                      ; 277C  4C E3 26

L277F:
        rts                             ; 277F  60

L2780:
        jsr  L20DB                      ; 2780  20 DB 20
        rts                             ; 2783  60

L2784:
        lda  K_WORD_0+1                 ; 2784  AD 10 17
        cmp  D3745                      ; 2787  CD 45 37
        beq  L2790                      ; 278A  F0 04
        bcs  L2780                      ; 278C  B0 F2
        bcc  L2780                      ; 278E  90 F0

L2790:
        lda  K_WORD_0                   ; 2790  AD 0F 17
        cmp  D3744                      ; 2793  CD 44 37
        beq  L279C                      ; 2796  F0 04
        bcs  L2780                      ; 2798  B0 E6
        bcc  L2780                      ; 279A  90 E4

L279C:
        lda  #<D21C2                    ; 279C  A9 C2
        sta  PTR1                       ; 279E  85 FB
        lda  #>D21C2                    ; 27A0  A9 21
        sta  PTR1H                      ; 27A2  85 FC
        jmp  L25F9                      ; 27A4  4C F9 25

L27A7:
        ldy  #$00                       ; 27A7  A0 00

L27A9:
        lda  OPND_TYPE,y                ; 27A9  B9 43 37
        sta  D372D,y                    ; 27AC  99 2D 37
        iny                             ; 27AF  C8
        cpy  #$06                       ; 27B0  C0 06
        bne  L27A9                      ; 27B2  D0 F5
        ldy  #$00                       ; 27B4  A0 00

L27B6:
        lda  D3749,y                    ; 27B6  B9 49 37
        sta  D3733,y                    ; 27B9  99 33 37
        iny                             ; 27BC  C8
        cpy  #$05                       ; 27BD  C0 05
        bne  L27B6                      ; 27BF  D0 F5
        rts                             ; 27C1  60

G_V10:
        lda  #$11                       ; 27C2  A9 11
        cmp  D35A2                      ; 27C4  CD A2 35
        beq  L27D8                      ; 27C7  F0 0F
        bcs  L27CD                      ; 27C9  B0 02
        bcc  L27CD                      ; 27CB  90 00

L27CD:
        lda  #<D2186                    ; 27CD  A9 86
        sta  PTR1                       ; 27CF  85 FB
        lda  #>D2186                    ; 27D1  A9 21
        sta  PTR1H                      ; 27D3  85 FC
        jsr  L39BE                      ; 27D5  20 BE 39

L27D8:
        jmp  L2249                      ; 27D8  4C 49 22

L27DB:
        lda  K_WORD_0+1                 ; 27DB  AD 10 17
        cmp  D3745                      ; 27DE  CD 45 37
        beq  L27E7                      ; 27E1  F0 04
        bcs  L280C                      ; 27E3  B0 27
        bcc  L280C                      ; 27E5  90 25

L27E7:
        lda  K_WORD_0                   ; 27E7  AD 0F 17
        cmp  D3744                      ; 27EA  CD 44 37
        beq  L27F3                      ; 27ED  F0 04
        bcs  L280C                      ; 27EF  B0 1B
        bcc  L280C                      ; 27F1  90 19

L27F3:
        lda  D35A0                      ; 27F3  AD A0 35
        sta  D3744                      ; 27F6  8D 44 37
        lda  D35A1                      ; 27F9  AD A1 35
        sta  D3745                      ; 27FC  8D 45 37
        ldy  #$00                       ; 27FF  A0 00

L2801:
        lda  OPND_TYPE,y                ; 2801  B9 43 37
        sta  (PTR1),y                   ; 2804  91 FB
        iny                             ; 2806  C8
        cpy  #$06                       ; 2807  C0 06
        bne  L2801                      ; 2809  D0 F6
        rts                             ; 280B  60

L280C:
        lda  #<D2169                    ; 280C  A9 69
        sta  PTR1                       ; 280E  85 FB
        lda  #>D2169                    ; 2810  A9 21
        sta  PTR1H                      ; 2812  85 FC
        jsr  L39BE                      ; 2814  20 BE 39
        rts                             ; 2817  60

G_V11:
        lda  #$01                       ; 2818  A9 01
        cmp  CMP_FLAG1                  ; 281A  CD B1 0E
        beq  L2823                      ; 281D  F0 04
        bcs  L2829                      ; 281F  B0 08
        bcc  L2829                      ; 2821  90 06

L2823:
        jsr  L283F                      ; 2823  20 3F 28
        jmp  L2837                      ; 2826  4C 37 28

L2829:
        lda  #$11                       ; 2829  A9 11
        cmp  D35A2                      ; 282B  CD A2 35
        beq  L2834                      ; 282E  F0 04
        bcs  L2837                      ; 2830  B0 05
        bcc  L2837                      ; 2832  90 03

L2834:
        jsr  PRINT_INVALID              ; 2834  20 A3 22

L2837:
        lda  #$01                       ; 2837  A9 01
        sta  CMP_FLAG4                  ; 2839  8D B4 0E
        jmp  G_DEBUG_STMT               ; 283C  4C E1 36

L283F:
        lda  #$00                       ; 283F  A9 00
        sta  CMP_FLAG1                  ; 2841  8D B1 0E
        lda  #$00                       ; 2844  A9 00
        sta  CMP_FLAG2                  ; 2846  8D B2 0E
        lda  D21DE                      ; 2849  AD DE 21
        sta  PTR2                       ; 284C  85 FD
        lda  D21DF                      ; 284E  AD DF 21
        sta  PTR2H                      ; 2851  85 FE
        ldy  #$00                       ; 2853  A0 00

L2855:
        lda  D35A0,y                    ; 2855  B9 A0 35
        sta  (PTR2),y                   ; 2858  91 FD
        iny                             ; 285A  C8
        cpy  #$02                       ; 285B  C0 02
        bne  L2855                      ; 285D  D0 F6
        clc                             ; 285F  18
        lda  #$02                       ; 2860  A9 02
        adc  PTR2                       ; 2862  65 FD
        sta  PTR2                       ; 2864  85 FD
        bcc  L286A                      ; 2866  90 02
        inc  PTR2H                      ; 2868  E6 FE

L286A:
        lda  IP                         ; 286A  A5 65
        sta  PTR1                       ; 286C  85 FB
        lda  IPH                        ; 286E  A5 66
        sta  PTR1H                      ; 2870  85 FC
        lda  PTR1                       ; 2872  A5 FB
        bne  L2878                      ; 2874  D0 02
        dec  PTR1H                      ; 2876  C6 FC

L2878:
        dec  PTR1                       ; 2878  C6 FB
        ldy  #$00                       ; 287A  A0 00

L287C:
        lda  a:PTR1,y                   ; 287C  B9 FB 00
        sta  (PTR2),y                   ; 287F  91 FD
        iny                             ; 2881  C8
        cpy  #$02                       ; 2882  C0 02
        bne  L287C                      ; 2884  D0 F6
        rts                             ; 2886  60

G_NEXT:
        jmp  L229A                      ; 2887  4C 9A 22

G_ELSE:
        lda  #$01                       ; 288A  A9 01
        cmp  CMP_FLAG2                  ; 288C  CD B2 0E
        beq  L2895                      ; 288F  F0 04
        bcs  L28DC                      ; 2891  B0 49
        bcc  L28DC                      ; 2893  90 47

L2895:
        jsr  L283F                      ; 2895  20 3F 28
        lda  #$01                       ; 2898  A9 01
        sta  CMP_FLAG1                  ; 289A  8D B1 0E
        jsr  TAKE_SLOT                  ; 289D  20 AF 22
        lda  RW_NEXT                    ; 28A0  AD D1 1D
        cmp  VERB                       ; 28A3  C5 67
        beq  L28AB                      ; 28A5  F0 04
        bcs  L28CC                      ; 28A7  B0 23
        bcc  L28CC                      ; 28A9  90 21

L28AB:
        jsr  P_NEXT_TOKEN               ; 28AB  20 A5 35
        lda  RW_SENTENCE                ; 28AE  AD AB 1E
        cmp  VERB                       ; 28B1  C5 67
        beq  L28B9                      ; 28B3  F0 04
        bcs  L28D9                      ; 28B5  B0 22
        bcc  L28D9                      ; 28B7  90 20

L28B9:
        jsr  P_NEXT_TOKEN               ; 28B9  20 A5 35
        lda  #$11                       ; 28BC  A9 11
        cmp  VERB                       ; 28BE  C5 67
        beq  L28C6                      ; 28C0  F0 04
        bcs  L28D9                      ; 28C2  B0 15
        bcc  L28D9                      ; 28C4  90 13

L28C6:
        jsr  L283F                      ; 28C6  20 3F 28
        jmp  G_DEBUG_STMT               ; 28C9  4C E1 36

L28CC:
        lda  #$11                       ; 28CC  A9 11
        cmp  VERB                       ; 28CE  C5 67
        beq  L28D9                      ; 28D0  F0 07
        bcs  L28D6                      ; 28D2  B0 02
        bcc  L28D6                      ; 28D4  90 00

L28D6:
        jmp  NEXT_STATEMENT             ; 28D6  4C DE 36

L28D9:
        jmp  L229A                      ; 28D9  4C 9A 22

L28DC:
        lda  #<D21E0                    ; 28DC  A9 E0
        sta  PTR1                       ; 28DE  85 FB
        lda  #>D21E0                    ; 28E0  A9 21
        sta  PTR1H                      ; 28E2  85 FC
        jsr  L39BE                      ; 28E4  20 BE 39
        jmp  SKIP_STATEMENT             ; 28E7  4C 9D 22

CHECK_NOT_NESTED:
        lda  #$01                       ; 28EA  A9 01
        cmp  CMP_FLAG1                  ; 28EC  CD B1 0E
        beq  L28F5                      ; 28EF  F0 04
        bcs  L2905                      ; 28F1  B0 12
        bcc  L2905                      ; 28F3  90 10

L28F5:
        lda  #$00                       ; 28F5  A9 00
        sta  CMP_FLAG1                  ; 28F7  8D B1 0E
        lda  #<D21A5                    ; 28FA  A9 A5
        sta  PTR1                       ; 28FC  85 FB
        lda  #>D21A5                    ; 28FE  A9 21
        sta  PTR1H                      ; 2900  85 FC
        jsr  L39BE                      ; 2902  20 BE 39

L2905:
        rts                             ; 2905  60

G_IF:
        jsr  CHECK_NOT_NESTED           ; 2906  20 EA 28
        lda  #$01                       ; 2909  A9 01
        sta  CMP_FLAG1                  ; 290B  8D B1 0E
        lda  #$01                       ; 290E  A9 01
        sta  CMP_FLAG2                  ; 2910  8D B2 0E
        jsr  TAKE_SLOT                  ; 2913  20 AF 22
        jsr  PARSE_OPERAND              ; 2916  20 DF 23
        lda  #$01                       ; 2919  A9 01
        cmp  OPND_ERROR                 ; 291B  CD 68 21
        beq  L293D                      ; 291E  F0 1D
        bcs  L2924                      ; 2920  B0 02
        bcc  L2924                      ; 2922  90 00

L2924:
        lda  #$65                       ; 2924  A9 65
        cmp  OPND_TYPE                  ; 2926  CD 43 37
        beq  L293A                      ; 2929  F0 0F
        bcs  L292F                      ; 292B  B0 02
        bcc  L292F                      ; 292D  90 00

L292F:
        lda  #$25                       ; 292F  A9 25
        cmp  OPND_TYPE                  ; 2931  CD 43 37
        beq  L293A                      ; 2934  F0 04
        bcs  L2940                      ; 2936  B0 08
        bcc  L2940                      ; 2938  90 06

L293A:
        jsr  PRINT_INVALID              ; 293A  20 A3 22

L293D:
        jmp  SKIP_STATEMENT             ; 293D  4C 9D 22

L2940:
        jsr  L27A7                      ; 2940  20 A7 27
        jsr  P_NEXT_TOKEN               ; 2943  20 A5 35
        lda  RW_IS                      ; 2946  AD 93 1D
        cmp  VERB                       ; 2949  C5 67
        beq  L2951                      ; 294B  F0 04
        bcs  L2954                      ; 294D  B0 05
        bcc  L2954                      ; 294F  90 03

L2951:
        jsr  P_NEXT_TOKEN               ; 2951  20 A5 35

L2954:
        lda  RW_NOT                     ; 2954  AD D7 1D
        cmp  VERB                       ; 2957  C5 67
        beq  L295F                      ; 2959  F0 04
        bcs  L2962                      ; 295B  B0 05
        bcc  L2962                      ; 295D  90 03

L295F:
        jsr  P_NEXT_TOKEN               ; 295F  20 A5 35

L2962:
        lda  RW_GREATER                 ; 2962  AD 34 1D
        cmp  VERB                       ; 2965  C5 67
        beq  L299F                      ; 2967  F0 36
        bcs  L296D                      ; 2969  B0 02
        bcc  L296D                      ; 296B  90 00

L296D:
        lda  RW_LESS                    ; 296D  AD A8 1D
        cmp  VERB                       ; 2970  C5 67
        beq  L299F                      ; 2972  F0 2B
        bcs  L2978                      ; 2974  B0 02
        bcc  L2978                      ; 2976  90 00

L2978:
        lda  RW_EQUAL                   ; 2978  AD AA 1C
        cmp  VERB                       ; 297B  C5 67
        beq  L29AD                      ; 297D  F0 2E
        bcs  L2983                      ; 297F  B0 02
        bcc  L2983                      ; 2981  90 00

L2983:
        lda  RW_NUMERIC                 ; 2983  AD DC 1D
        cmp  VERB                       ; 2986  C5 67
        beq  L2999                      ; 2988  F0 0F
        bcs  L298E                      ; 298A  B0 02
        bcc  L298E                      ; 298C  90 00

L298E:
        lda  RW_ALPHABETIC              ; 298E  AD C3 1B
        cmp  VERB                       ; 2991  C5 67
        beq  L299C                      ; 2993  F0 07
        bcs  L293A                      ; 2995  B0 A3
        bcc  L293A                      ; 2997  90 A1

L2999:
        jmp  L2AEB                      ; 2999  4C EB 2A

L299C:
        jmp  L2AF6                      ; 299C  4C F6 2A

L299F:
        jsr  P_NEXT_TOKEN               ; 299F  20 A5 35
        lda  RW_THAN                    ; 29A2  AD 14 1F
        cmp  VERB                       ; 29A5  C5 67
        beq  L29BB                      ; 29A7  F0 12
        bcs  L29BE                      ; 29A9  B0 13
        bcc  L29BE                      ; 29AB  90 11

L29AD:
        jsr  P_NEXT_TOKEN               ; 29AD  20 A5 35
        lda  RW_TO                      ; 29B0  AD 30 1F
        cmp  VERB                       ; 29B3  C5 67
        beq  L29BB                      ; 29B5  F0 04
        bcs  L29BE                      ; 29B7  B0 05
        bcc  L29BE                      ; 29B9  90 03

L29BB:
        jsr  P_NEXT_TOKEN               ; 29BB  20 A5 35

L29BE:
        jsr  PARSE_OPERAND              ; 29BE  20 DF 23
        lda  #$01                       ; 29C1  A9 01
        cmp  OPND_ERROR                 ; 29C3  CD 68 21
        beq  L29CC                      ; 29C6  F0 04
        bcs  L29CF                      ; 29C8  B0 05
        bcc  L29CF                      ; 29CA  90 03

L29CC:
        jmp  SKIP_STATEMENT             ; 29CC  4C 9D 22

L29CF:
        lda  #$65                       ; 29CF  A9 65
        cmp  OPND_TYPE                  ; 29D1  CD 43 37
        beq  L29E5                      ; 29D4  F0 0F
        bcs  L29DA                      ; 29D6  B0 02
        bcc  L29DA                      ; 29D8  90 00

L29DA:
        lda  #$25                       ; 29DA  A9 25
        cmp  OPND_TYPE                  ; 29DC  CD 43 37
        beq  L29E5                      ; 29DF  F0 04
        bcs  L29E8                      ; 29E1  B0 05
        bcc  L29E8                      ; 29E3  90 03

L29E5:
        jmp  L293A                      ; 29E5  4C 3A 29

L29E8:
        lda  #$13                       ; 29E8  A9 13
        cmp  OPND_TYPE                  ; 29EA  CD 43 37
        beq  L29FE                      ; 29ED  F0 0F
        bcs  L29F3                      ; 29EF  B0 02
        bcc  L29F3                      ; 29F1  90 00

L29F3:
        lda  #$03                       ; 29F3  A9 03
        cmp  OPND_TYPE                  ; 29F5  CD 43 37
        beq  L29FE                      ; 29F8  F0 04
        bcs  L2A14                      ; 29FA  B0 18
        bcc  L2A14                      ; 29FC  90 16

L29FE:
        lda  #$13                       ; 29FE  A9 13
        cmp  D372D                      ; 2A00  CD 2D 37
        beq  L29E5                      ; 2A03  F0 E0
        bcs  L2A09                      ; 2A05  B0 02
        bcc  L2A09                      ; 2A07  90 00

L2A09:
        lda  #$03                       ; 2A09  A9 03
        cmp  D372D                      ; 2A0B  CD 2D 37
        beq  L29E5                      ; 2A0E  F0 D5
        bcs  L2A14                      ; 2A10  B0 02
        bcc  L2A14                      ; 2A12  90 00

L2A14:
        jsr  L23C3                      ; 2A14  20 C3 23
        jsr  IS_DECIMAL_OPND            ; 2A17  20 56 23
        lda  #$01                       ; 2A1A  A9 01
        cmp  RESULT                     ; 2A1C  C5 28
        beq  L2A24                      ; 2A1E  F0 04
        bcs  L2A32                      ; 2A20  B0 10
        bcc  L2A32                      ; 2A22  90 0E

L2A24:
        lda  #$B5                       ; 2A24  A9 B5
        cmp  D3733                      ; 2A26  CD 33 37
        beq  L2A4A                      ; 2A29  F0 1F
        bcs  L2A2F                      ; 2A2B  B0 02
        bcc  L2A2F                      ; 2A2D  90 00

L2A2F:
        jmp  L293A                      ; 2A2F  4C 3A 29

L2A32:
        jsr  L2375                      ; 2A32  20 75 23
        lda  #$01                       ; 2A35  A9 01
        cmp  RESULT                     ; 2A37  C5 28
        beq  L2A3F                      ; 2A39  F0 04
        bcs  L2A4D                      ; 2A3B  B0 10
        bcc  L2A4D                      ; 2A3D  90 0E

L2A3F:
        lda  #$B5                       ; 2A3F  A9 B5
        cmp  D3749                      ; 2A41  CD 49 37
        beq  L2A4A                      ; 2A44  F0 04
        bcs  L2A2F                      ; 2A46  B0 E7
        bcc  L2A2F                      ; 2A48  90 E5

L2A4A:
        jmp  L2B17                      ; 2A4A  4C 17 2B

L2A4D:
        lda  #$85                       ; 2A4D  A9 85
        cmp  OPND_TYPE                  ; 2A4F  CD 43 37
        beq  L2A7C                      ; 2A52  F0 28
        bcs  L2A58                      ; 2A54  B0 02
        bcc  L2A58                      ; 2A56  90 00

L2A58:
        lda  #$95                       ; 2A58  A9 95
        cmp  OPND_TYPE                  ; 2A5A  CD 43 37
        beq  L2AA5                      ; 2A5D  F0 46
        bcs  L2A63                      ; 2A5F  B0 02
        bcc  L2A63                      ; 2A61  90 00

L2A63:
        lda  #$85                       ; 2A63  A9 85
        cmp  D372D                      ; 2A65  CD 2D 37
        beq  L2AB0                      ; 2A68  F0 46
        bcs  L2A6E                      ; 2A6A  B0 02
        bcc  L2A6E                      ; 2A6C  90 00

L2A6E:
        lda  #$95                       ; 2A6E  A9 95
        cmp  D372D                      ; 2A70  CD 2D 37
        beq  L2AB0                      ; 2A73  F0 3B
        bcs  L2A79                      ; 2A75  B0 02
        bcc  L2A79                      ; 2A77  90 00

L2A79:
        jmp  L2ABD                      ; 2A79  4C BD 2A

L2A7C:
        lda  #$95                       ; 2A7C  A9 95
        cmp  D372D                      ; 2A7E  CD 2D 37
        beq  L2A9F                      ; 2A81  F0 1C
        bcs  L2A87                      ; 2A83  B0 02
        bcc  L2A87                      ; 2A85  90 00

L2A87:
        lda  #$85                       ; 2A87  A9 85
        cmp  D372D                      ; 2A89  CD 2D 37
        beq  L2A9F                      ; 2A8C  F0 11
        bcs  L2A92                      ; 2A8E  B0 02
        bcc  L2A92                      ; 2A90  90 00

L2A92:
        jsr  L23A9                      ; 2A92  20 A9 23
        lda  #$01                       ; 2A95  A9 01
        cmp  RESULT                     ; 2A97  C5 28
        beq  L2A9F                      ; 2A99  F0 04
        bcs  L2AA2                      ; 2A9B  B0 05
        bcc  L2AA2                      ; 2A9D  90 03

L2A9F:
        jmp  L2B17                      ; 2A9F  4C 17 2B

L2AA2:
        jmp  L293A                      ; 2AA2  4C 3A 29

L2AA5:
        lda  #$85                       ; 2AA5  A9 85
        cmp  D372D                      ; 2AA7  CD 2D 37
        beq  L2A9F                      ; 2AAA  F0 F3
        bcs  L2A7C                      ; 2AAC  B0 CE
        bcc  L2A7C                      ; 2AAE  90 CC

L2AB0:
        jsr  IS_INTEGER_OPND            ; 2AB0  20 8F 23
        lda  #$01                       ; 2AB3  A9 01
        cmp  RESULT                     ; 2AB5  C5 28
        beq  L2A9F                      ; 2AB7  F0 E6
        bcs  L2AA2                      ; 2AB9  B0 E7
        bcc  L2AA2                      ; 2ABB  90 E5

L2ABD:
        lda  #$B5                       ; 2ABD  A9 B5
        cmp  D3749                      ; 2ABF  CD 49 37
        beq  L2AC8                      ; 2AC2  F0 04
        bcs  L2AD3                      ; 2AC4  B0 0D
        bcc  L2AD3                      ; 2AC6  90 0B

L2AC8:
        lda  #$B5                       ; 2AC8  A9 B5
        cmp  D3733                      ; 2ACA  CD 33 37
        beq  L2A9F                      ; 2ACD  F0 D0
        bcs  L2AD3                      ; 2ACF  B0 02
        bcc  L2AD3                      ; 2AD1  90 00

L2AD3:
        lda  D3747                      ; 2AD3  AD 47 37
        cmp  D3731                      ; 2AD6  CD 31 37
        beq  L2ADF                      ; 2AD9  F0 04
        bcs  L2AA2                      ; 2ADB  B0 C5
        bcc  L2AA2                      ; 2ADD  90 C3

L2ADF:
        lda  D3746                      ; 2ADF  AD 46 37
        cmp  D3730                      ; 2AE2  CD 30 37
        beq  L2A9F                      ; 2AE5  F0 B8
        bcs  L2AA2                      ; 2AE7  B0 B9
        bcc  L2AA2                      ; 2AE9  90 B7

L2AEB:
        lda  #$A4                       ; 2AEB  A9 A4
        cmp  D3733                      ; 2AED  CD 33 37
        beq  L2AA2                      ; 2AF0  F0 B0
        bcs  L2B01                      ; 2AF2  B0 0D
        bcc  L2B01                      ; 2AF4  90 0B

L2AF6:
        lda  #$B5                       ; 2AF6  A9 B5
        cmp  D3733                      ; 2AF8  CD 33 37
        beq  L2AA2                      ; 2AFB  F0 A5
        bcs  L2B01                      ; 2AFD  B0 02
        bcc  L2B01                      ; 2AFF  90 00

L2B01:
        lda  #$85                       ; 2B01  A9 85
        cmp  D372D                      ; 2B03  CD 2D 37
        beq  L2AA2                      ; 2B06  F0 9A
        bcs  L2B0C                      ; 2B08  B0 02
        bcc  L2B0C                      ; 2B0A  90 00

L2B0C:
        lda  #$95                       ; 2B0C  A9 95
        cmp  D372D                      ; 2B0E  CD 2D 37
        beq  L2AA2                      ; 2B11  F0 8F
        bcs  L2A9F                      ; 2B13  B0 8A
        bcc  L2A9F                      ; 2B15  90 88

L2B17:
        jsr  P_NEXT_TOKEN               ; 2B17  20 A5 35
        lda  #$11                       ; 2B1A  A9 11
        cmp  VERB                       ; 2B1C  C5 67
        beq  L2B4E                      ; 2B1E  F0 2E
        bcs  L2B24                      ; 2B20  B0 02
        bcc  L2B24                      ; 2B22  90 00

L2B24:
        lda  RW_NEXT                    ; 2B24  AD D1 1D
        cmp  VERB                       ; 2B27  C5 67
        beq  L2B2F                      ; 2B29  F0 04
        bcs  L2B4B                      ; 2B2B  B0 1E
        bcc  L2B4B                      ; 2B2D  90 1C

L2B2F:
        jsr  P_NEXT_TOKEN               ; 2B2F  20 A5 35
        lda  RW_SENTENCE                ; 2B32  AD AB 1E
        cmp  VERB                       ; 2B35  C5 67
        beq  L2B3D                      ; 2B37  F0 04
        bcs  L2B4E                      ; 2B39  B0 13
        bcc  L2B4E                      ; 2B3B  90 11

L2B3D:
        jsr  P_NEXT_TOKEN               ; 2B3D  20 A5 35
        lda  RW_ELSE                    ; 2B40  AD 92 1C
        cmp  VERB                       ; 2B43  C5 67
        beq  L2B4B                      ; 2B45  F0 04
        bcs  L2B4E                      ; 2B47  B0 05
        bcc  L2B4E                      ; 2B49  90 03

L2B4B:
        jmp  NEXT_STATEMENT             ; 2B4B  4C DE 36

L2B4E:
        jmp  L293A                      ; 2B4E  4C 3A 29

L2B51:
        lda  #$00                       ; 2B51  A9 00
        sta  RESULT                     ; 2B53  85 28
        lda  #$65                       ; 2B55  A9 65
        cmp  OPND_TYPE                  ; 2B57  CD 43 37
        beq  L2B81                      ; 2B5A  F0 25
        bcs  L2B60                      ; 2B5C  B0 02
        bcc  L2B60                      ; 2B5E  90 00

L2B60:
        lda  #$25                       ; 2B60  A9 25
        cmp  OPND_TYPE                  ; 2B62  CD 43 37
        beq  L2B81                      ; 2B65  F0 1A
        bcs  L2B6B                      ; 2B67  B0 02
        bcc  L2B6B                      ; 2B69  90 00

L2B6B:
        lda  #$85                       ; 2B6B  A9 85
        cmp  OPND_TYPE                  ; 2B6D  CD 43 37
        beq  L2B81                      ; 2B70  F0 0F
        bcs  L2B76                      ; 2B72  B0 02
        bcc  L2B76                      ; 2B74  90 00

L2B76:
        lda  #$95                       ; 2B76  A9 95
        cmp  OPND_TYPE                  ; 2B78  CD 43 37
        beq  L2B81                      ; 2B7B  F0 04
        bcs  L2B85                      ; 2B7D  B0 06
        bcc  L2B85                      ; 2B7F  90 04

L2B81:
        lda  #$01                       ; 2B81  A9 01
        sta  RESULT                     ; 2B83  85 28

L2B85:
        rts                             ; 2B85  60

G_ACCEPT_1_KEY:
        jmp  G_ACCEPT                   ; 2B86  4C 8C 2B

G_V25:
        jmp  G_DEBUG_STMT               ; 2B89  4C E1 36

G_ACCEPT:
        jsr  P_NEXT_TOKEN               ; 2B8C  20 A5 35

G_ACCEPT_OPND:
        jsr  PARSE_OPERAND              ; 2B8F  20 DF 23
        lda  #$01                       ; 2B92  A9 01
        cmp  OPND_ERROR                 ; 2B94  CD 68 21
        beq  L2BA0                      ; 2B97  F0 07
        bcs  L2BA3                      ; 2B99  B0 08
        bcc  L2BA3                      ; 2B9B  90 06

L2B9D:
        jsr  PRINT_INVALID              ; 2B9D  20 A3 22

L2BA0:
        jmp  SKIP_STATEMENT             ; 2BA0  4C 9D 22

L2BA3:
        jsr  L2B51                      ; 2BA3  20 51 2B
        lda  #$00                       ; 2BA6  A9 00
        cmp  RESULT                     ; 2BA8  C5 28
        beq  L2BB0                      ; 2BAA  F0 04
        bcs  L2B9D                      ; 2BAC  B0 EF
        bcc  L2B9D                      ; 2BAE  90 ED

L2BB0:
        lda  #$03                       ; 2BB0  A9 03
        cmp  OPND_TYPE                  ; 2BB2  CD 43 37
        beq  L2B9D                      ; 2BB5  F0 E6
        bcs  L2BBB                      ; 2BB7  B0 02
        bcc  L2BBB                      ; 2BB9  90 00

L2BBB:
        lda  #$13                       ; 2BBB  A9 13
        cmp  OPND_TYPE                  ; 2BBD  CD 43 37
        beq  L2B9D                      ; 2BC0  F0 DB
        bcs  L2BC6                      ; 2BC2  B0 02
        bcc  L2BC6                      ; 2BC4  90 00

L2BC6:
        jsr  IS_DECIMAL_OPND            ; 2BC6  20 56 23
        lda  #$01                       ; 2BC9  A9 01
        cmp  RESULT                     ; 2BCB  C5 28
        beq  L2B9D                      ; 2BCD  F0 CE
        bcs  L2BD3                      ; 2BCF  B0 02
        bcc  L2BD3                      ; 2BD1  90 00

L2BD3:
        jmp  G_DEBUG_STMT               ; 2BD3  4C E1 36

G_STOP:
        jsr  P_NEXT_TOKEN               ; 2BD6  20 A5 35
        lda  RW_RUN                     ; 2BD9  AD 8B 1E
        cmp  VERB                       ; 2BDC  C5 67
        beq  L2BD3                      ; 2BDE  F0 F3
        bcs  L2B9D                      ; 2BE0  B0 BB
        bcc  L2B9D                      ; 2BE2  90 B9

G_DISPLAY:
        jsr  P_NEXT_TOKEN               ; 2BE4  20 A5 35

G_DISPLAY_ITEM:
        jsr  PARSE_OPERAND              ; 2BE7  20 DF 23
        lda  #$01                       ; 2BEA  A9 01
        cmp  OPND_ERROR                 ; 2BEC  CD 68 21
        beq  L2BF8                      ; 2BEF  F0 07
        bcs  L2BFB                      ; 2BF1  B0 08
        bcc  L2BFB                      ; 2BF3  90 06

L2BF5:
        jsr  PRINT_INVALID              ; 2BF5  20 A3 22

L2BF8:
        jmp  SKIP_STATEMENT             ; 2BF8  4C 9D 22

L2BFB:
        lda  #$13                       ; 2BFB  A9 13
        cmp  OPND_TYPE                  ; 2BFD  CD 43 37
        beq  L2C06                      ; 2C00  F0 04
        bcs  L2C1E                      ; 2C02  B0 1A
        bcc  L2C1E                      ; 2C04  90 18

L2C06:
        jsr  IS_INTEGER_OPND            ; 2C06  20 8F 23
        lda  #$01                       ; 2C09  A9 01
        cmp  RESULT                     ; 2C0B  C5 28
        beq  L2C13                      ; 2C0D  F0 04
        bcs  L2BF5                      ; 2C0F  B0 E4
        bcc  L2BF5                      ; 2C11  90 E2

L2C13:
        lda  #$00                       ; 2C13  A9 00
        cmp  D374D                      ; 2C15  CD 4D 37
        beq  L2C2B                      ; 2C18  F0 11
        bcs  L2BF5                      ; 2C1A  B0 D9
        bcc  L2BF5                      ; 2C1C  90 D7

L2C1E:
        jsr  L2B51                      ; 2C1E  20 51 2B
        lda  #$00                       ; 2C21  A9 00
        cmp  RESULT                     ; 2C23  C5 28
        beq  L2C2B                      ; 2C25  F0 04
        bcs  L2BF5                      ; 2C27  B0 CC
        bcc  L2BF5                      ; 2C29  90 CA

L2C2B:
        jsr  P_NEXT_TOKEN               ; 2C2B  20 A5 35
        lda  #$0A                       ; 2C2E  A9 0A
        cmp  VERB                       ; 2C30  C5 67
        beq  G_DISPLAY_ITEM             ; 2C32  F0 B3
        bcs  L2C38                      ; 2C34  B0 02
        bcc  L2C38                      ; 2C36  90 00

L2C38:
        jmp  NEXT_STATEMENT             ; 2C38  4C DE 36

G_MOVE:
        jsr  P_NEXT_TOKEN               ; 2C3B  20 A5 35
        jsr  PARSE_OPERAND              ; 2C3E  20 DF 23
        lda  #$01                       ; 2C41  A9 01
        cmp  OPND_ERROR                 ; 2C43  CD 68 21
        beq  L2C4F                      ; 2C46  F0 07
        bcs  L2C52                      ; 2C48  B0 08
        bcc  L2C52                      ; 2C4A  90 06

L2C4C:
        jsr  PRINT_INVALID              ; 2C4C  20 A3 22

L2C4F:
        jmp  SKIP_STATEMENT             ; 2C4F  4C 9D 22

L2C52:
        jsr  L2B51                      ; 2C52  20 51 2B
        lda  #$00                       ; 2C55  A9 00
        cmp  RESULT                     ; 2C57  C5 28
        beq  L2C5F                      ; 2C59  F0 04
        bcs  L2C4C                      ; 2C5B  B0 EF
        bcc  L2C4C                      ; 2C5D  90 ED

L2C5F:
        jsr  L27A7                      ; 2C5F  20 A7 27
        jsr  P_NEXT_TOKEN               ; 2C62  20 A5 35
        lda  RW_TO                      ; 2C65  AD 30 1F
        cmp  VERB                       ; 2C68  C5 67
        beq  L2C70                      ; 2C6A  F0 04
        bcs  L2C4C                      ; 2C6C  B0 DE
        bcc  L2C4C                      ; 2C6E  90 DC

L2C70:
        jsr  P_NEXT_TOKEN               ; 2C70  20 A5 35

L2C73:
        jsr  PARSE_OPERAND              ; 2C73  20 DF 23
        lda  #$01                       ; 2C76  A9 01
        cmp  OPND_ERROR                 ; 2C78  CD 68 21
        beq  L2C4F                      ; 2C7B  F0 D2
        bcs  L2C81                      ; 2C7D  B0 02
        bcc  L2C81                      ; 2C7F  90 00

L2C81:
        lda  #$03                       ; 2C81  A9 03
        cmp  OPND_TYPE                  ; 2C83  CD 43 37
        beq  L2C4C                      ; 2C86  F0 C4
        bcs  L2C8C                      ; 2C88  B0 02
        bcc  L2C8C                      ; 2C8A  90 00

L2C8C:
        lda  #$13                       ; 2C8C  A9 13
        cmp  OPND_TYPE                  ; 2C8E  CD 43 37
        beq  L2C4C                      ; 2C91  F0 B9
        bcs  L2C97                      ; 2C93  B0 02
        bcc  L2C97                      ; 2C95  90 00

L2C97:
        jsr  L2B51                      ; 2C97  20 51 2B
        lda  #$00                       ; 2C9A  A9 00
        cmp  RESULT                     ; 2C9C  C5 28
        beq  L2CA4                      ; 2C9E  F0 04
        bcs  L2C4C                      ; 2CA0  B0 AA
        bcc  L2C4C                      ; 2CA2  90 A8

L2CA4:
        lda  #$A4                       ; 2CA4  A9 A4
        cmp  D3733                      ; 2CA6  CD 33 37
        beq  L2CF8                      ; 2CA9  F0 4D
        bcs  L2CAF                      ; 2CAB  B0 02
        bcc  L2CAF                      ; 2CAD  90 00

L2CAF:
        lda  #$D3                       ; 2CAF  A9 D3
        cmp  D3733                      ; 2CB1  CD 33 37
        beq  L2CFB                      ; 2CB4  F0 45
        bcs  L2CBA                      ; 2CB6  B0 02
        bcc  L2CBA                      ; 2CB8  90 00

L2CBA:
        lda  #$00                       ; 2CBA  A9 00
        cmp  D3733                      ; 2CBC  CD 33 37
        beq  L2CFB                      ; 2CBF  F0 3A
        bcs  L2CC5                      ; 2CC1  B0 02
        bcc  L2CC5                      ; 2CC3  90 00

L2CC5:
        lda  #$E3                       ; 2CC5  A9 E3
        cmp  D3733                      ; 2CC7  CD 33 37
        beq  L2CFE                      ; 2CCA  F0 32
        bcs  L2CD0                      ; 2CCC  B0 02
        bcc  L2CD0                      ; 2CCE  90 00

L2CD0:
        lda  #$B5                       ; 2CD0  A9 B5
        cmp  D3733                      ; 2CD2  CD 33 37
        beq  L2CE7                      ; 2CD5  F0 10
        bcs  L2CDB                      ; 2CD7  B0 02
        bcc  L2CDB                      ; 2CD9  90 00

L2CDB:
        lda  #$C5                       ; 2CDB  A9 C5
        cmp  D3733                      ; 2CDD  CD 33 37
        beq  L2D01                      ; 2CE0  F0 1F
        bcs  L2CE6                      ; 2CE2  B0 02
        bcc  L2CE6                      ; 2CE4  90 00

L2CE6:
        brk                             ; 2CE6  00

L2CE7:
        lda  #$00                       ; 2CE7  A9 00
        cmp  D3736                      ; 2CE9  CD 36 37
        beq  L2CF2                      ; 2CEC  F0 04
        bcs  L2CF5                      ; 2CEE  B0 05
        bcc  L2CF5                      ; 2CF0  90 03

L2CF2:
        jmp  L2D17                      ; 2CF2  4C 17 2D

L2CF5:
        jmp  L2D51                      ; 2CF5  4C 51 2D

L2CF8:
        jmp  L2D67                      ; 2CF8  4C 67 2D

L2CFB:
        jmp  L2D75                      ; 2CFB  4C 75 2D

L2CFE:
        jmp  L2D67                      ; 2CFE  4C 67 2D

L2D01:
        jmp  L2D2D                      ; 2D01  4C 2D 2D

L2D04:
        jsr  P_NEXT_TOKEN               ; 2D04  20 A5 35
        lda  #$0A                       ; 2D07  A9 0A
        cmp  VERB                       ; 2D09  C5 67
        beq  L2D11                      ; 2D0B  F0 04
        bcs  L2D14                      ; 2D0D  B0 05
        bcc  L2D14                      ; 2D0F  90 03

L2D11:
        jmp  L2C73                      ; 2D11  4C 73 2C

L2D14:
        jmp  NEXT_STATEMENT             ; 2D14  4C DE 36

L2D17:
        lda  #$B5                       ; 2D17  A9 B5
        cmp  D3749                      ; 2D19  CD 49 37
        beq  L2D04                      ; 2D1C  F0 E6
        bcs  L2D22                      ; 2D1E  B0 02
        bcc  L2D22                      ; 2D20  90 00

L2D22:
        lda  #$C5                       ; 2D22  A9 C5
        cmp  D3749                      ; 2D24  CD 49 37
        beq  L2D04                      ; 2D27  F0 DB
        bcs  L2D2D                      ; 2D29  B0 02
        bcc  L2D2D                      ; 2D2B  90 00

L2D2D:
        lda  #$D3                       ; 2D2D  A9 D3
        cmp  D3749                      ; 2D2F  CD 49 37
        beq  L2D04                      ; 2D32  F0 D0
        bcs  L2D38                      ; 2D34  B0 02
        bcc  L2D38                      ; 2D36  90 00

L2D38:
        lda  #$00                       ; 2D38  A9 00
        cmp  D3749                      ; 2D3A  CD 49 37
        beq  L2D04                      ; 2D3D  F0 C5
        bcs  L2D43                      ; 2D3F  B0 02
        bcc  L2D43                      ; 2D41  90 00

L2D43:
        lda  #$E3                       ; 2D43  A9 E3
        cmp  D3749                      ; 2D45  CD 49 37
        beq  L2D04                      ; 2D48  F0 BA
        bcs  L2D4E                      ; 2D4A  B0 02
        bcc  L2D4E                      ; 2D4C  90 00

L2D4E:
        jmp  L2C4C                      ; 2D4E  4C 4C 2C

L2D51:
        lda  #$B5                       ; 2D51  A9 B5
        cmp  D3749                      ; 2D53  CD 49 37
        beq  L2D72                      ; 2D56  F0 1A
        bcs  L2D5C                      ; 2D58  B0 02
        bcc  L2D5C                      ; 2D5A  90 00

L2D5C:
        lda  #$C5                       ; 2D5C  A9 C5
        cmp  D3749                      ; 2D5E  CD 49 37
        beq  L2D72                      ; 2D61  F0 0F
        bcs  L2D4E                      ; 2D63  B0 E9
        bcc  L2D4E                      ; 2D65  90 E7

L2D67:
        lda  #$A4                       ; 2D67  A9 A4
        cmp  D3749                      ; 2D69  CD 49 37
        beq  L2D72                      ; 2D6C  F0 04
        bcs  L2D2D                      ; 2D6E  B0 BD
        bcc  L2D2D                      ; 2D70  90 BB

L2D72:
        jmp  L2D04                      ; 2D72  4C 04 2D

L2D75:
        lda  #$B5                       ; 2D75  A9 B5
        cmp  D3749                      ; 2D77  CD 49 37
        beq  L2D72                      ; 2D7A  F0 F6
        bcs  L2D80                      ; 2D7C  B0 02
        bcc  L2D80                      ; 2D7E  90 00

L2D80:
        lda  #$C5                       ; 2D80  A9 C5
        cmp  D3749                      ; 2D82  CD 49 37
        beq  L2D72                      ; 2D85  F0 EB
        bcs  L2D67                      ; 2D87  B0 DE
        bcc  L2D67                      ; 2D89  90 DC

G_ADD:
        lda  #$00                       ; 2D8B  A9 00
        sta  D2185                      ; 2D8D  8D 85 21
        lda  #$00                       ; 2D90  A9 00
        sta  D2184                      ; 2D92  8D 84 21
        jsr  P_NEXT_TOKEN               ; 2D95  20 A5 35

L2D98:
        jsr  PARSE_OPERAND              ; 2D98  20 DF 23
        lda  #$01                       ; 2D9B  A9 01
        cmp  OPND_ERROR                 ; 2D9D  CD 68 21
        beq  L2DA9                      ; 2DA0  F0 07
        bcs  L2DAC                      ; 2DA2  B0 08
        bcc  L2DAC                      ; 2DA4  90 06

L2DA6:
        jsr  PRINT_INVALID              ; 2DA6  20 A3 22

L2DA9:
        jmp  SKIP_STATEMENT             ; 2DA9  4C 9D 22

L2DAC:
        lda  #$B5                       ; 2DAC  A9 B5
        cmp  D3749                      ; 2DAE  CD 49 37
        beq  L2DB7                      ; 2DB1  F0 04
        bcs  L2DA6                      ; 2DB3  B0 F1
        bcc  L2DA6                      ; 2DB5  90 EF

L2DB7:
        inc  D2184                      ; 2DB7  EE 84 21
        jsr  P_NEXT_TOKEN               ; 2DBA  20 A5 35
        lda  RW_TO                      ; 2DBD  AD 30 1F
        cmp  VERB                       ; 2DC0  C5 67
        beq  L2DE3                      ; 2DC2  F0 1F
        bcs  L2DC8                      ; 2DC4  B0 02
        bcc  L2DC8                      ; 2DC6  90 00

L2DC8:
        lda  RW_GIVING                  ; 2DC8  AD 2C 1D
        cmp  VERB                       ; 2DCB  C5 67
        beq  L2DD3                      ; 2DCD  F0 04
        bcs  L2D98                      ; 2DCF  B0 C7
        bcc  L2D98                      ; 2DD1  90 C5

L2DD3:
        lda  #$02                       ; 2DD3  A9 02
        cmp  D2184                      ; 2DD5  CD 84 21
        beq  L2DDE                      ; 2DD8  F0 04
        bcs  L2DA6                      ; 2DDA  B0 CA
        bcc  L2DDE                      ; 2DDC  90 00

L2DDE:
        lda  #$01                       ; 2DDE  A9 01
        sta  D2185                      ; 2DE0  8D 85 21

L2DE3:
        jsr  P_NEXT_TOKEN               ; 2DE3  20 A5 35
        jsr  PARSE_OPERAND              ; 2DE6  20 DF 23
        lda  #$01                       ; 2DE9  A9 01
        cmp  OPND_ERROR                 ; 2DEB  CD 68 21
        beq  L2DA9                      ; 2DEE  F0 B9
        bcs  L2DF4                      ; 2DF0  B0 02
        bcc  L2DF4                      ; 2DF2  90 00

L2DF4:
        lda  #$13                       ; 2DF4  A9 13
        cmp  OPND_TYPE                  ; 2DF6  CD 43 37
        beq  L2DA6                      ; 2DF9  F0 AB
        bcs  L2DFF                      ; 2DFB  B0 02
        bcc  L2DFF                      ; 2DFD  90 00

L2DFF:
        lda  #$B5                       ; 2DFF  A9 B5
        cmp  D3749                      ; 2E01  CD 49 37
        beq  L2E20                      ; 2E04  F0 1A
        bcs  L2E0A                      ; 2E06  B0 02
        bcc  L2E0A                      ; 2E08  90 00

L2E0A:
        lda  #$01                       ; 2E0A  A9 01
        cmp  D2185                      ; 2E0C  CD 85 21
        beq  L2E15                      ; 2E0F  F0 04
        bcs  L2DA6                      ; 2E11  B0 93
        bcc  L2DA6                      ; 2E13  90 91

L2E15:
        lda  #$C5                       ; 2E15  A9 C5
        cmp  D3749                      ; 2E17  CD 49 37
        beq  L2E20                      ; 2E1A  F0 04
        bcs  L2DA6                      ; 2E1C  B0 88
        bcc  L2DA6                      ; 2E1E  90 86

L2E20:
        jsr  P_NEXT_TOKEN               ; 2E20  20 A5 35
        jmp  L2F5A                      ; 2E23  4C 5A 2F

G_SUBTRACT:
        lda  #$00                       ; 2E26  A9 00
        sta  D2185                      ; 2E28  8D 85 21
        jsr  P_NEXT_TOKEN               ; 2E2B  20 A5 35

L2E2E:
        jsr  PARSE_OPERAND              ; 2E2E  20 DF 23
        lda  #$01                       ; 2E31  A9 01
        cmp  OPND_ERROR                 ; 2E33  CD 68 21
        beq  L2E3C                      ; 2E36  F0 04
        bcs  L2E42                      ; 2E38  B0 08
        bcc  L2E42                      ; 2E3A  90 06

L2E3C:
        jsr  PRINT_INVALID              ; 2E3C  20 A3 22
        jmp  SKIP_STATEMENT             ; 2E3F  4C 9D 22

L2E42:
        lda  #$B5                       ; 2E42  A9 B5
        cmp  D3749                      ; 2E44  CD 49 37
        beq  L2E4D                      ; 2E47  F0 04
        bcs  L2E3C                      ; 2E49  B0 F1
        bcc  L2E3C                      ; 2E4B  90 EF

L2E4D:
        jsr  P_NEXT_TOKEN               ; 2E4D  20 A5 35
        lda  RW_FROM                    ; 2E50  AD F4 1C
        cmp  VERB                       ; 2E53  C5 67
        beq  L2E5B                      ; 2E55  F0 04
        bcs  L2E2E                      ; 2E57  B0 D5
        bcc  L2E2E                      ; 2E59  90 D3

L2E5B:
        jsr  P_NEXT_TOKEN               ; 2E5B  20 A5 35
        jsr  PARSE_OPERAND              ; 2E5E  20 DF 23
        lda  #$01                       ; 2E61  A9 01
        cmp  OPND_ERROR                 ; 2E63  CD 68 21
        beq  L2E3C                      ; 2E66  F0 D4
        bcs  L2E6C                      ; 2E68  B0 02
        bcc  L2E6C                      ; 2E6A  90 00

L2E6C:
        lda  #$13                       ; 2E6C  A9 13
        cmp  OPND_TYPE                  ; 2E6E  CD 43 37
        beq  L2E77                      ; 2E71  F0 04
        bcs  L2E88                      ; 2E73  B0 13
        bcc  L2E88                      ; 2E75  90 11

L2E77:
        jsr  P_NEXT_TOKEN               ; 2E77  20 A5 35
        lda  RW_GIVING                  ; 2E7A  AD 2C 1D
        cmp  VERB                       ; 2E7D  C5 67
        beq  L2E85                      ; 2E7F  F0 04
        bcs  L2E3C                      ; 2E81  B0 B9
        bcc  L2E3C                      ; 2E83  90 B7

L2E85:
        jmp  L2DDE                      ; 2E85  4C DE 2D

L2E88:
        lda  #$B5                       ; 2E88  A9 B5
        cmp  D3749                      ; 2E8A  CD 49 37
        beq  L2E93                      ; 2E8D  F0 04
        bcs  L2E3C                      ; 2E8F  B0 AB
        bcc  L2E3C                      ; 2E91  90 A9

L2E93:
        jsr  P_NEXT_TOKEN               ; 2E93  20 A5 35
        lda  RW_GIVING                  ; 2E96  AD 2C 1D
        cmp  VERB                       ; 2E99  C5 67
        beq  L2E85                      ; 2E9B  F0 E8
        bcs  L2EA1                      ; 2E9D  B0 02
        bcc  L2EA1                      ; 2E9F  90 00

L2EA1:
        jmp  L2F5A                      ; 2EA1  4C 5A 2F

G_MULTIPLY:
        lda  #$00                       ; 2EA4  A9 00
        sta  D2185                      ; 2EA6  8D 85 21
        jsr  P_NEXT_TOKEN               ; 2EA9  20 A5 35
        jsr  PARSE_OPERAND              ; 2EAC  20 DF 23
        lda  #$01                       ; 2EAF  A9 01
        cmp  OPND_ERROR                 ; 2EB1  CD 68 21
        beq  L2EBD                      ; 2EB4  F0 07
        bcs  L2EC0                      ; 2EB6  B0 08
        bcc  L2EC0                      ; 2EB8  90 06

L2EBA:
        jsr  PRINT_INVALID              ; 2EBA  20 A3 22

L2EBD:
        jmp  SKIP_STATEMENT             ; 2EBD  4C 9D 22

L2EC0:
        lda  #$B5                       ; 2EC0  A9 B5
        cmp  D3749                      ; 2EC2  CD 49 37
        beq  L2ECB                      ; 2EC5  F0 04
        bcs  L2EBA                      ; 2EC7  B0 F1
        bcc  L2EBA                      ; 2EC9  90 EF

L2ECB:
        jsr  P_NEXT_TOKEN               ; 2ECB  20 A5 35
        lda  RW_BY                      ; 2ECE  AD F0 1B
        cmp  VERB                       ; 2ED1  C5 67
        beq  L2ED9                      ; 2ED3  F0 04
        bcs  L2EBA                      ; 2ED5  B0 E3
        bcc  L2EBA                      ; 2ED7  90 E1

L2ED9:
        jmp  L2E5B                      ; 2ED9  4C 5B 2E

G_DIVIDE:
        lda  #$00                       ; 2EDC  A9 00
        sta  D2185                      ; 2EDE  8D 85 21
        jsr  P_NEXT_TOKEN               ; 2EE1  20 A5 35
        jsr  PARSE_OPERAND              ; 2EE4  20 DF 23
        lda  #$01                       ; 2EE7  A9 01
        cmp  OPND_ERROR                 ; 2EE9  CD 68 21
        beq  L2EF5                      ; 2EEC  F0 07
        bcs  L2EF8                      ; 2EEE  B0 08
        bcc  L2EF8                      ; 2EF0  90 06

L2EF2:
        jsr  PRINT_INVALID              ; 2EF2  20 A3 22

L2EF5:
        jmp  SKIP_STATEMENT             ; 2EF5  4C 9D 22

L2EF8:
        lda  #$B5                       ; 2EF8  A9 B5
        cmp  D3749                      ; 2EFA  CD 49 37
        beq  L2F03                      ; 2EFD  F0 04
        bcs  L2EF2                      ; 2EFF  B0 F1
        bcc  L2EF2                      ; 2F01  90 EF

L2F03:
        jsr  P_NEXT_TOKEN               ; 2F03  20 A5 35
        lda  RW_INTO                    ; 2F06  AD 84 1D
        cmp  VERB                       ; 2F09  C5 67
        beq  L2F3B                      ; 2F0B  F0 2E
        bcs  L2F11                      ; 2F0D  B0 02
        bcc  L2F11                      ; 2F0F  90 00

L2F11:
        lda  RW_BY                      ; 2F11  AD F0 1B
        cmp  VERB                       ; 2F14  C5 67
        beq  L2F1C                      ; 2F16  F0 04
        bcs  L2EF2                      ; 2F18  B0 D8
        bcc  L2EF2                      ; 2F1A  90 D6

L2F1C:
        jsr  P_NEXT_TOKEN               ; 2F1C  20 A5 35
        jsr  PARSE_OPERAND              ; 2F1F  20 DF 23
        lda  #$01                       ; 2F22  A9 01
        cmp  OPND_ERROR                 ; 2F24  CD 68 21
        beq  L2EF5                      ; 2F27  F0 CC
        bcs  L2F2D                      ; 2F29  B0 02
        bcc  L2F2D                      ; 2F2B  90 00

L2F2D:
        lda  #$B5                       ; 2F2D  A9 B5
        cmp  D3749                      ; 2F2F  CD 49 37
        beq  L2F38                      ; 2F32  F0 04
        bcs  L2EF2                      ; 2F34  B0 BC
        bcc  L2EF2                      ; 2F36  90 BA

L2F38:
        jmp  L2E77                      ; 2F38  4C 77 2E

L2F3B:
        jsr  P_NEXT_TOKEN               ; 2F3B  20 A5 35
        jsr  PARSE_OPERAND              ; 2F3E  20 DF 23
        lda  #$01                       ; 2F41  A9 01
        cmp  OPND_ERROR                 ; 2F43  CD 68 21
        beq  L2EF5                      ; 2F46  F0 AD
        bcs  L2F4C                      ; 2F48  B0 02
        bcc  L2F4C                      ; 2F4A  90 00

L2F4C:
        lda  #$13                       ; 2F4C  A9 13
        cmp  OPND_TYPE                  ; 2F4E  CD 43 37
        beq  L2F38                      ; 2F51  F0 E5
        bcs  L2F57                      ; 2F53  B0 02
        bcc  L2F57                      ; 2F55  90 00

L2F57:
        jmp  L2E88                      ; 2F57  4C 88 2E

L2F5A:
        lda  RW_ROUNDED                 ; 2F5A  AD 82 1E
        cmp  VERB                       ; 2F5D  C5 67
        beq  L2F65                      ; 2F5F  F0 04
        bcs  L2F68                      ; 2F61  B0 05
        bcc  L2F68                      ; 2F63  90 03

L2F65:
        jsr  P_NEXT_TOKEN               ; 2F65  20 A5 35

L2F68:
        lda  RW_ON                      ; 2F68  AD 0B 1E
        cmp  VERB                       ; 2F6B  C5 67
        beq  L2F9A                      ; 2F6D  F0 2B
        bcs  L2F73                      ; 2F6F  B0 02
        bcc  L2F73                      ; 2F71  90 00

L2F73:
        lda  RW_SIZE                    ; 2F73  AD CC 1E
        cmp  VERB                       ; 2F76  C5 67
        beq  L2F7E                      ; 2F78  F0 04
        bcs  L2F97                      ; 2F7A  B0 1B
        bcc  L2F97                      ; 2F7C  90 19

L2F7E:
        jsr  CHECK_NOT_NESTED           ; 2F7E  20 EA 28
        jsr  P_NEXT_TOKEN               ; 2F81  20 A5 35
        lda  RW_ERROR                   ; 2F84  AD B1 1C
        cmp  VERB                       ; 2F87  C5 67
        beq  L2F8F                      ; 2F89  F0 04
        bcs  L2FA8                      ; 2F8B  B0 1B
        bcc  L2FA8                      ; 2F8D  90 19

L2F8F:
        lda  #$01                       ; 2F8F  A9 01
        sta  CMP_FLAG1                  ; 2F91  8D B1 0E
        jsr  TAKE_SLOT                  ; 2F94  20 AF 22

L2F97:
        jmp  NEXT_STATEMENT             ; 2F97  4C DE 36

L2F9A:
        jsr  P_NEXT_TOKEN               ; 2F9A  20 A5 35
        lda  RW_SIZE                    ; 2F9D  AD CC 1E
        cmp  VERB                       ; 2FA0  C5 67
        beq  L2F7E                      ; 2FA2  F0 DA
        bcs  L2FA8                      ; 2FA4  B0 02
        bcc  L2FA8                      ; 2FA6  90 00

L2FA8:
        jsr  PRINT_INVALID              ; 2FA8  20 A3 22
        jmp  SKIP_STATEMENT             ; 2FAB  4C 9D 22

G_PERFORM:
        jsr  P_NEXT_TOKEN               ; 2FAE  20 A5 35
        jsr  PARSE_OPERAND              ; 2FB1  20 DF 23
        lda  #$01                       ; 2FB4  A9 01
        cmp  OPND_ERROR                 ; 2FB6  CD 68 21
        beq  L2FBF                      ; 2FB9  F0 04
        bcs  L2FC5                      ; 2FBB  B0 08
        bcc  L2FC5                      ; 2FBD  90 06

L2FBF:
        jsr  PRINT_INVALID              ; 2FBF  20 A3 22
        jmp  SKIP_STATEMENT             ; 2FC2  4C 9D 22

L2FC5:
        lda  #$25                       ; 2FC5  A9 25
        cmp  OPND_TYPE                  ; 2FC7  CD 43 37
        beq  L2FD0                      ; 2FCA  F0 04
        bcs  L2FBF                      ; 2FCC  B0 F1
        bcc  L2FBF                      ; 2FCE  90 EF

L2FD0:
        jsr  P_NEXT_TOKEN               ; 2FD0  20 A5 35
        lda  RW_THRU                    ; 2FD3  AD 23 1F
        cmp  VERB                       ; 2FD6  C5 67
        beq  L2FEC                      ; 2FD8  F0 12
        bcs  L2FDE                      ; 2FDA  B0 02
        bcc  L2FDE                      ; 2FDC  90 00

L2FDE:
        lda  RW_THROUGH                 ; 2FDE  AD 1A 1F
        cmp  VERB                       ; 2FE1  C5 67
        beq  L2FEC                      ; 2FE3  F0 07
        bcs  L2FE9                      ; 2FE5  B0 02
        bcc  L2FE9                      ; 2FE7  90 00

L2FE9:
        jmp  NEXT_STATEMENT             ; 2FE9  4C DE 36

L2FEC:
        jsr  P_NEXT_TOKEN               ; 2FEC  20 A5 35
        jsr  PARSE_OPERAND              ; 2FEF  20 DF 23
        lda  #$01                       ; 2FF2  A9 01
        cmp  OPND_ERROR                 ; 2FF4  CD 68 21
        beq  L2FBF                      ; 2FF7  F0 C6
        bcs  L2FFD                      ; 2FF9  B0 02
        bcc  L2FFD                      ; 2FFB  90 00

L2FFD:
        lda  #$25                       ; 2FFD  A9 25
        cmp  OPND_TYPE                  ; 2FFF  CD 43 37
        beq  L3008                      ; 3002  F0 04
        bcs  L2FBF                      ; 3004  B0 B9
        bcc  L2FBF                      ; 3006  90 B7

L3008:
        jmp  G_DEBUG_STMT               ; 3008  4C E1 36
D300B:
        .byte $00                       ; 300B
D300C:
        .byte $00                       ; 300C
D300D:
        .byte $00                       ; 300D
D300E:
        .byte $00                       ; 300E
D300F:
        .byte $00                       ; 300F
D3010:
        .byte $00                       ; 3010
D3011:
        .byte $00                       ; 3011
D3012:
        .byte $00                       ; 3012
D3013:
        .byte $00                       ; 3013
D3014:
        .byte $00                       ; 3014
D3015:
        .byte $00                       ; 3015
D3016:
        .byte $00                       ; 3016

G_GO:
        lda  IP                         ; 3017  A5 65
        sta  D300D                      ; 3019  8D 0D 30
        lda  IPH                        ; 301C  A5 66
        sta  D300E                      ; 301E  8D 0E 30
        clc                             ; 3021  18
        lda  #$02                       ; 3022  A9 02
        adc  IP                         ; 3024  65 65
        sta  IP                         ; 3026  85 65
        bcc  L302C                      ; 3028  90 02
        inc  IPH                        ; 302A  E6 66

L302C:
        lda  K_WORD_0                   ; 302C  AD 0F 17
        sta  D300F                      ; 302F  8D 0F 30
        lda  K_WORD_0+1                 ; 3032  AD 10 17
        sta  D3010                      ; 3035  8D 10 30
        lda  PH_ALLOC                   ; 3038  AD 10 65
        sta  D3011                      ; 303B  8D 11 30
        lda  PH_ALLOC+1                 ; 303E  AD 11 65
        sta  D3012                      ; 3041  8D 12 30
        jsr  P_NEXT_TOKEN               ; 3044  20 A5 35
        lda  RW_TO                      ; 3047  AD 30 1F
        cmp  VERB                       ; 304A  C5 67
        beq  L3052                      ; 304C  F0 04
        bcs  L3055                      ; 304E  B0 05
        bcc  L3055                      ; 3050  90 03

L3052:
        jsr  P_NEXT_TOKEN               ; 3052  20 A5 35

L3055:
        jsr  PARSE_OPERAND              ; 3055  20 DF 23
        lda  #$01                       ; 3058  A9 01
        cmp  OPND_ERROR                 ; 305A  CD 68 21
        beq  L3063                      ; 305D  F0 04
        bcs  L3069                      ; 305F  B0 08
        bcc  L3069                      ; 3061  90 06

L3063:
        jsr  PRINT_INVALID              ; 3063  20 A3 22
        jmp  SKIP_STATEMENT             ; 3066  4C 9D 22

L3069:
        lda  #$25                       ; 3069  A9 25
        cmp  OPND_TYPE                  ; 306B  CD 43 37
        beq  L3074                      ; 306E  F0 04
        bcs  L3063                      ; 3070  B0 F1
        bcc  L3063                      ; 3072  90 EF

L3074:
        inc  D300F                      ; 3074  EE 0F 30
        bne  L307C                      ; 3077  D0 03
        inc  D3010                      ; 3079  EE 10 30

L307C:
        jsr  L31D4                      ; 307C  20 D4 31
        jsr  P_NEXT_TOKEN               ; 307F  20 A5 35
        lda  #$0A                       ; 3082  A9 0A
        cmp  VERB                       ; 3084  C5 67
        beq  L3055                      ; 3086  F0 CD
        bcs  L308C                      ; 3088  B0 02
        bcc  L308C                      ; 308A  90 00

L308C:
        lda  RW_DEPENDING               ; 308C  AD 6C 1C
        cmp  VERB                       ; 308F  C5 67
        beq  L30B2                      ; 3091  F0 1F
        bcs  L3097                      ; 3093  B0 02
        bcc  L3097                      ; 3095  90 00

L3097:
        lda  K_WORD_1+1                 ; 3097  AD 12 17
        cmp  D3010                      ; 309A  CD 10 30
        beq  L30A3                      ; 309D  F0 04
        bcs  L30AF                      ; 309F  B0 0E
        bcc  L3063                      ; 30A1  90 C0

L30A3:
        lda  K_WORD_1                   ; 30A3  AD 11 17
        cmp  D300F                      ; 30A6  CD 0F 30
        beq  L30AF                      ; 30A9  F0 04
        bcs  L30AF                      ; 30AB  B0 02
        bcc  L3063                      ; 30AD  90 B4

L30AF:
        jmp  NEXT_STATEMENT             ; 30AF  4C DE 36

L30B2:
        jsr  P_NEXT_TOKEN               ; 30B2  20 A5 35
        lda  RW_ON                      ; 30B5  AD 0B 1E
        cmp  VERB                       ; 30B8  C5 67
        beq  L30C0                      ; 30BA  F0 04
        bcs  L30C3                      ; 30BC  B0 05
        bcc  L30C3                      ; 30BE  90 03

L30C0:
        jsr  P_NEXT_TOKEN               ; 30C0  20 A5 35

L30C3:
        lda  D35A3                      ; 30C3  AD A3 35
        sta  D3013                      ; 30C6  8D 13 30
        lda  D35A4                      ; 30C9  AD A4 35
        sta  D3014                      ; 30CC  8D 14 30
        jsr  PARSE_OPERAND              ; 30CF  20 DF 23
        lda  #$01                       ; 30D2  A9 01
        cmp  OPND_ERROR                 ; 30D4  CD 68 21
        beq  L30FE                      ; 30D7  F0 25
        bcs  L30DD                      ; 30D9  B0 02
        bcc  L30DD                      ; 30DB  90 00

L30DD:
        lda  #$35                       ; 30DD  A9 35
        cmp  OPND_TYPE                  ; 30DF  CD 43 37
        beq  L30E8                      ; 30E2  F0 04
        bcs  L30FE                      ; 30E4  B0 18
        bcc  L30FE                      ; 30E6  90 16

L30E8:
        lda  #$B5                       ; 30E8  A9 B5
        cmp  D3749                      ; 30EA  CD 49 37
        beq  L30F3                      ; 30ED  F0 04
        bcs  L30FE                      ; 30EF  B0 0D
        bcc  L30FE                      ; 30F1  90 0B

L30F3:
        lda  #$00                       ; 30F3  A9 00
        cmp  D374C                      ; 30F5  CD 4C 37
        beq  L3101                      ; 30F8  F0 07
        bcs  L30FE                      ; 30FA  B0 02
        bcc  L30FE                      ; 30FC  90 00

L30FE:
        jmp  L3063                      ; 30FE  4C 63 30

L3101:
        lda  #$01                       ; 3101  A9 01
        cmp  PH_ERRORS                  ; 3103  CD 0F 65
        beq  L310C                      ; 3106  F0 04
        bcs  L310F                      ; 3108  B0 05
        bcc  L310F                      ; 310A  90 03

L310C:
        jmp  G_DEBUG_STMT               ; 310C  4C E1 36

L310F:
        jsr  P_NEXT_TOKEN               ; 310F  20 A5 35
        lda  D3011                      ; 3112  AD 11 30
        sta  PTR2                       ; 3115  85 FD
        lda  D3012                      ; 3117  AD 12 30
        sta  PTR2H                      ; 311A  85 FE
        ldy  #$00                       ; 311C  A0 00

L311E:
        lda  D3013,y                    ; 311E  B9 13 30
        sta  (PTR2),y                   ; 3121  91 FD
        iny                             ; 3123  C8
        cpy  #$02                       ; 3124  C0 02
        bne  L311E                      ; 3126  D0 F6
        clc                             ; 3128  18
        lda  #$02                       ; 3129  A9 02
        adc  PTR2                       ; 312B  65 FD
        sta  PTR2                       ; 312D  85 FD
        bcc  L3133                      ; 312F  90 02
        inc  PTR2H                      ; 3131  E6 FE

L3133:
        ldy  #$00                       ; 3133  A0 00

L3135:
        lda  D35A0,y                    ; 3135  B9 A0 35
        sta  (PTR2),y                   ; 3138  91 FD
        iny                             ; 313A  C8
        cpy  #$02                       ; 313B  C0 02
        bne  L3135                      ; 313D  D0 F6
        clc                             ; 313F  18
        lda  #$02                       ; 3140  A9 02
        adc  PTR2                       ; 3142  65 FD
        sta  PTR2                       ; 3144  85 FD
        bcc  L314A                      ; 3146  90 02
        inc  PTR2H                      ; 3148  E6 FE

L314A:
        ldy  #$00                       ; 314A  A0 00

L314C:
        lda  D35A3,y                    ; 314C  B9 A3 35
        sta  (PTR2),y                   ; 314F  91 FD
        iny                             ; 3151  C8
        cpy  #$02                       ; 3152  C0 02
        bne  L314C                      ; 3154  D0 F6
        clc                             ; 3156  18
        lda  #$02                       ; 3157  A9 02
        adc  PTR2                       ; 3159  65 FD
        sta  PTR2                       ; 315B  85 FD
        bcc  L3161                      ; 315D  90 02
        inc  PTR2H                      ; 315F  E6 FE

L3161:
        ldy  #$00                       ; 3161  A0 00

L3163:
        lda  D300F,y                    ; 3163  B9 0F 30
        sta  (PTR2),y                   ; 3166  91 FD
        iny                             ; 3168  C8
        cpy  #$02                       ; 3169  C0 02
        bne  L3163                      ; 316B  D0 F6
        lda  PH_TAB_PTR                 ; 316D  AD 08 65
        sta  PTR2                       ; 3170  85 FD
        lda  PH_TAB_PTR+1               ; 3172  AD 09 65
        sta  PTR2H                      ; 3175  85 FE
        lda  D3015                      ; 3177  AD 15 30
        sta  PTR1                       ; 317A  85 FB
        lda  D3016                      ; 317C  AD 16 30
        sta  PTR1H                      ; 317F  85 FC

L3181:
        lda  PTR1                       ; 3181  A5 FB
        bne  L3187                      ; 3183  D0 02
        dec  PTR1H                      ; 3185  C6 FC

L3187:
        dec  PTR1                       ; 3187  C6 FB
        lda  PTR2                       ; 3189  A5 FD
        bne  L318F                      ; 318B  D0 02
        dec  PTR2H                      ; 318D  C6 FE

L318F:
        dec  PTR2                       ; 318F  C6 FD
        ldy  #$00                       ; 3191  A0 00

L3193:
        lda  (PTR1),y                   ; 3193  B1 FB
        sta  (PTR2),y                   ; 3195  91 FD
        iny                             ; 3197  C8
        cpy  #$01                       ; 3198  C0 01
        bne  L3193                      ; 319A  D0 F7
        lda  D300B                      ; 319C  AD 0B 30
        bne  L31A4                      ; 319F  D0 03
        dec  D300C                      ; 31A1  CE 0C 30

L31A4:
        dec  D300B                      ; 31A4  CE 0B 30
        lda  D300B                      ; 31A7  AD 0B 30
        bne  L3181                      ; 31AA  D0 D5
        lda  D300C                      ; 31AC  AD 0C 30
        bne  L3181                      ; 31AF  D0 D0
        lda  PTR2                       ; 31B1  A5 FD
        sta  PH_TAB_PTR                 ; 31B3  8D 08 65
        lda  PTR2H                      ; 31B6  A5 FE
        sta  PH_TAB_PTR+1               ; 31B8  8D 09 65
        lda  D300D                      ; 31BB  AD 0D 30
        sta  PTR2                       ; 31BE  85 FD
        lda  D300E                      ; 31C0  AD 0E 30
        sta  PTR2H                      ; 31C3  85 FE
        ldy  #$00                       ; 31C5  A0 00

L31C7:
        lda  PH_TAB_PTR,y               ; 31C7  B9 08 65
        sta  (PTR2),y                   ; 31CA  91 FD
        iny                             ; 31CC  C8
        cpy  #$02                       ; 31CD  C0 02
        bne  L31C7                      ; 31CF  D0 F6
        jmp  NEXT_STATEMENT             ; 31D1  4C DE 36

L31D4:
        lda  D300F                      ; 31D4  AD 0F 30
        sta  PTR1                       ; 31D7  85 FB
        lda  D3010                      ; 31D9  AD 10 30
        sta  PTR1H                      ; 31DC  85 FC
        clc                             ; 31DE  18
        lda  #$04                       ; 31DF  A9 04
        adc  PTR1                       ; 31E1  65 FB
        sta  PTR1                       ; 31E3  85 FB
        bcc  L31E9                      ; 31E5  90 02
        inc  PTR1H                      ; 31E7  E6 FC

L31E9:
        lda  K_WORD_0                   ; 31E9  AD 0F 17
        sta  PTR2                       ; 31EC  85 FD
        lda  K_WORD_0+1                 ; 31EE  AD 10 17
        sta  PTR2H                      ; 31F1  85 FE
        clc                             ; 31F3  18
        lda  #$02                       ; 31F4  A9 02
        adc  PTR2                       ; 31F6  65 FD
        sta  PTR2                       ; 31F8  85 FD
        bcc  L31FE                      ; 31FA  90 02
        inc  PTR2H                      ; 31FC  E6 FE

L31FE:
        jsr  MUL16                      ; 31FE  20 A6 0A
        lda  PTR2                       ; 3201  A5 FD
        sta  D300B                      ; 3203  8D 0B 30
        lda  PTR2H                      ; 3206  A5 FE
        sta  D300C                      ; 3208  8D 0C 30
        clc                             ; 320B  18
        lda  D3011                      ; 320C  AD 11 30
        adc  PTR2                       ; 320F  65 FD
        sta  PTR2                       ; 3211  85 FD
        lda  D3012                      ; 3213  AD 12 30
        adc  PTR2H                      ; 3216  65 FE
        sta  PTR2H                      ; 3218  85 FE
        lda  PTR2H                      ; 321A  A5 FE
        cmp  PH_TAB_PTR+1               ; 321C  CD 09 65
        beq  L3225                      ; 321F  F0 04
        bcs  L3252                      ; 3221  B0 2F
        bcc  L3230                      ; 3223  90 0B

L3225:
        lda  PTR2                       ; 3225  A5 FD
        cmp  PH_TAB_PTR                 ; 3227  CD 08 65
        beq  L3252                      ; 322A  F0 26
        bcs  L3252                      ; 322C  B0 24
        bcc  L3230                      ; 322E  90 00

L3230:
        lda  PTR2                       ; 3230  A5 FD
        sta  D3015                      ; 3232  8D 15 30
        lda  PTR2H                      ; 3235  A5 FE
        sta  D3016                      ; 3237  8D 16 30
        sec                             ; 323A  38
        lda  PTR2                       ; 323B  A5 FD
        sbc  #$02                       ; 323D  E9 02
        sta  PTR2                       ; 323F  85 FD
        bcs  L3245                      ; 3241  B0 02
        dec  PTR2H                      ; 3243  C6 FE

L3245:
        ldy  #$00                       ; 3245  A0 00

L3247:
        lda  a:OPND,y                   ; 3247  B9 68 00
        sta  (PTR2),y                   ; 324A  91 FD
        iny                             ; 324C  C8
        cpy  #$02                       ; 324D  C0 02
        bne  L3247                      ; 324F  D0 F6
        rts                             ; 3251  60

L3252:
        lda  #$01                       ; 3252  A9 01
        sta  PH_ERRORS                  ; 3254  8D 0F 65
        rts                             ; 3257  60

G_SET:
        jsr  P_NEXT_TOKEN               ; 3258  20 A5 35
        jsr  PARSE_OPERAND              ; 325B  20 DF 23
        lda  #$01                       ; 325E  A9 01
        cmp  OPND_ERROR                 ; 3260  CD 68 21
        beq  L3269                      ; 3263  F0 04
        bcs  L326F                      ; 3265  B0 08
        bcc  L326F                      ; 3267  90 06

L3269:
        jsr  PRINT_INVALID              ; 3269  20 A3 22
        jmp  SKIP_STATEMENT             ; 326C  4C 9D 22

L326F:
        jsr  L27A7                      ; 326F  20 A7 27
        lda  #$85                       ; 3272  A9 85
        cmp  OPND_TYPE                  ; 3274  CD 43 37
        beq  L32A0                      ; 3277  F0 27
        bcs  L327D                      ; 3279  B0 02
        bcc  L327D                      ; 327B  90 00

L327D:
        lda  #$95                       ; 327D  A9 95
        cmp  OPND_TYPE                  ; 327F  CD 43 37
        beq  L32A0                      ; 3282  F0 1C
        bcs  L3288                      ; 3284  B0 02
        bcc  L3288                      ; 3286  90 00

L3288:
        lda  #$35                       ; 3288  A9 35
        cmp  OPND_TYPE                  ; 328A  CD 43 37
        beq  L3293                      ; 328D  F0 04
        bcs  L3269                      ; 328F  B0 D8
        bcc  L3269                      ; 3291  90 D6

L3293:
        jsr  IS_INTEGER_OPND            ; 3293  20 8F 23
        lda  #$01                       ; 3296  A9 01
        cmp  RESULT                     ; 3298  C5 28
        beq  L32A0                      ; 329A  F0 04
        bcs  L3269                      ; 329C  B0 CB
        bcc  L3269                      ; 329E  90 C9

L32A0:
        jsr  P_NEXT_TOKEN               ; 32A0  20 A5 35
        lda  RW_TO                      ; 32A3  AD 30 1F
        cmp  VERB                       ; 32A6  C5 67
        beq  L32AE                      ; 32A8  F0 04
        bcs  L3269                      ; 32AA  B0 BD
        bcc  L3269                      ; 32AC  90 BB

L32AE:
        jsr  P_NEXT_TOKEN               ; 32AE  20 A5 35
        jsr  PARSE_OPERAND              ; 32B1  20 DF 23
        lda  #$01                       ; 32B4  A9 01
        cmp  OPND_ERROR                 ; 32B6  CD 68 21
        beq  L3269                      ; 32B9  F0 AE
        bcs  L32BF                      ; 32BB  B0 02
        bcc  L32BF                      ; 32BD  90 00

L32BF:
        lda  #$85                       ; 32BF  A9 85
        cmp  D372D                      ; 32C1  CD 2D 37
        beq  L32FC                      ; 32C4  F0 36
        bcs  L32CA                      ; 32C6  B0 02
        bcc  L32CA                      ; 32C8  90 00

L32CA:
        lda  #$95                       ; 32CA  A9 95
        cmp  D372D                      ; 32CC  CD 2D 37
        beq  L32E6                      ; 32CF  F0 15
        bcs  L32D5                      ; 32D1  B0 02
        bcc  L32D5                      ; 32D3  90 00

L32D5:
        lda  #$85                       ; 32D5  A9 85
        cmp  OPND_TYPE                  ; 32D7  CD 43 37
        beq  L32E3                      ; 32DA  F0 07
        bcs  L32E0                      ; 32DC  B0 02
        bcc  L32E0                      ; 32DE  90 00

L32E0:
        jmp  L3269                      ; 32E0  4C 69 32

L32E3:
        jmp  G_DEBUG_STMT               ; 32E3  4C E1 36

L32E6:
        lda  #$85                       ; 32E6  A9 85
        cmp  OPND_TYPE                  ; 32E8  CD 43 37
        beq  L32E3                      ; 32EB  F0 F6
        bcs  L32F1                      ; 32ED  B0 02
        bcc  L32F1                      ; 32EF  90 00

L32F1:
        lda  #$95                       ; 32F1  A9 95
        cmp  OPND_TYPE                  ; 32F3  CD 43 37
        beq  L32E3                      ; 32F6  F0 EB
        bcs  L32E0                      ; 32F8  B0 E6
        bcc  L32E0                      ; 32FA  90 E4

L32FC:
        jsr  IS_INTEGER_OPND            ; 32FC  20 8F 23
        lda  #$01                       ; 32FF  A9 01
        cmp  RESULT                     ; 3301  C5 28
        beq  L32E3                      ; 3303  F0 DE
        bcs  L32E6                      ; 3305  B0 DF
        bcc  L32E6                      ; 3307  90 DD

G_OPEN:
        jsr  P_NEXT_TOKEN               ; 3309  20 A5 35
        lda  VERB                       ; 330C  A5 67
        sta  D372D                      ; 330E  8D 2D 37
        jsr  P_NEXT_TOKEN               ; 3311  20 A5 35
        jsr  PARSE_OPERAND              ; 3314  20 DF 23
        lda  #$01                       ; 3317  A9 01
        cmp  OPND_ERROR                 ; 3319  CD 68 21
        beq  L3322                      ; 331C  F0 04
        bcs  L3325                      ; 331E  B0 05
        bcc  L3325                      ; 3320  90 03

L3322:
        jmp  L229A                      ; 3322  4C 9A 22

L3325:
        lda  #$65                       ; 3325  A9 65
        cmp  OPND_TYPE                  ; 3327  CD 43 37
        beq  L3330                      ; 332A  F0 04
        bcs  L3322                      ; 332C  B0 F4
        bcc  L3322                      ; 332E  90 F2

L3330:
        lda  RW_INPUT                   ; 3330  AD 61 1D
        cmp  D372D                      ; 3333  CD 2D 37
        beq  L3354                      ; 3336  F0 1C
        bcs  L333C                      ; 3338  B0 02
        bcc  L333C                      ; 333A  90 00

L333C:
        lda  RW_OUTPUT                  ; 333C  AD 23 1E
        cmp  D372D                      ; 333F  CD 2D 37
        beq  L335F                      ; 3342  F0 1B
        bcs  L3348                      ; 3344  B0 02
        bcc  L3348                      ; 3346  90 00

L3348:
        lda  RW_I_O                     ; 3348  AD 97 1D
        cmp  D372D                      ; 334B  CD 2D 37
        beq  L3362                      ; 334E  F0 12
        bcs  L3322                      ; 3350  B0 D0
        bcc  L3322                      ; 3352  90 CE

L3354:
        lda  SEQ_FCB                    ; 3354  AD E3 19
        cmp  #$04                       ; 3357  C9 04
        beq  L3322                      ; 3359  F0 C7
        bcs  L335F                      ; 335B  B0 02
        bcc  L335F                      ; 335D  90 00

L335F:
        jmp  G_DEBUG_STMT               ; 335F  4C E1 36

L3362:
        lda  SEQ_FCB_TYPE+12            ; 3362  AD F9 19
        cmp  #$02                       ; 3365  C9 02
        beq  L335F                      ; 3367  F0 F6
        bcs  L3322                      ; 3369  B0 B7
        bcc  L3322                      ; 336B  90 B5

G_CLOSE:
        jsr  P_NEXT_TOKEN               ; 336D  20 A5 35
        jsr  PARSE_OPERAND              ; 3370  20 DF 23
        lda  #$01                       ; 3373  A9 01
        cmp  OPND_ERROR                 ; 3375  CD 68 21
        beq  L337E                      ; 3378  F0 04
        bcs  L3381                      ; 337A  B0 05
        bcc  L3381                      ; 337C  90 03

L337E:
        jmp  L229A                      ; 337E  4C 9A 22

L3381:
        lda  #$65                       ; 3381  A9 65
        cmp  OPND_TYPE                  ; 3383  CD 43 37
        beq  L338C                      ; 3386  F0 04
        bcs  L337E                      ; 3388  B0 F4
        bcc  L337E                      ; 338A  90 F2

L338C:
        jmp  G_DEBUG_STMT               ; 338C  4C E1 36

G_READ:
        jsr  P_NEXT_TOKEN               ; 338F  20 A5 35
        jsr  PARSE_OPERAND              ; 3392  20 DF 23
        lda  #$01                       ; 3395  A9 01
        cmp  OPND_ERROR                 ; 3397  CD 68 21
        beq  L33A0                      ; 339A  F0 04
        bcs  L33A3                      ; 339C  B0 05
        bcc  L33A3                      ; 339E  90 03

L33A0:
        jmp  L229A                      ; 33A0  4C 9A 22

L33A3:
        lda  #$65                       ; 33A3  A9 65
        cmp  OPND_TYPE                  ; 33A5  CD 43 37
        beq  L33AE                      ; 33A8  F0 04
        bcs  L33A0                      ; 33AA  B0 F4
        bcc  L33A0                      ; 33AC  90 F2

L33AE:
        lda  #$04                       ; 33AE  A9 04
        cmp  SEQ_FCB                    ; 33B0  CD E3 19
        beq  L33A0                      ; 33B3  F0 EB
        bcs  L33B9                      ; 33B5  B0 02
        bcc  L33B9                      ; 33B7  90 00

L33B9:
        jsr  CHECK_NOT_NESTED           ; 33B9  20 EA 28
        jsr  P_NEXT_TOKEN               ; 33BC  20 A5 35
        lda  RW_RECORD                  ; 33BF  AD 67 1E
        cmp  VERB                       ; 33C2  C5 67
        beq  L33CA                      ; 33C4  F0 04
        bcs  L33CD                      ; 33C6  B0 05
        bcc  L33CD                      ; 33C8  90 03

L33CA:
        jsr  P_NEXT_TOKEN               ; 33CA  20 A5 35

L33CD:
        lda  RW_AT                      ; 33CD  AD DC 1B
        cmp  VERB                       ; 33D0  C5 67
        beq  L33D8                      ; 33D2  F0 04
        bcs  L33FC                      ; 33D4  B0 26
        bcc  L33FC                      ; 33D6  90 24

L33D8:
        jsr  P_NEXT_TOKEN               ; 33D8  20 A5 35
        lda  RW_END                     ; 33DB  AD 98 1C
        cmp  VERB                       ; 33DE  C5 67
        beq  L33E6                      ; 33E0  F0 04
        bcs  L33A0                      ; 33E2  B0 BC
        bcc  L33A0                      ; 33E4  90 BA

L33E6:
        lda  #$01                       ; 33E6  A9 01
        cmp  SEQ_FCB_TYPE+12            ; 33E8  CD F9 19
        beq  L33F1                      ; 33EB  F0 04
        bcs  L33F1                      ; 33ED  B0 02
        bcc  L33A0                      ; 33EF  90 AF

L33F1:
        lda  #$01                       ; 33F1  A9 01
        sta  CMP_FLAG1                  ; 33F3  8D B1 0E
        jsr  TAKE_SLOT                  ; 33F6  20 AF 22
        jmp  NEXT_STATEMENT             ; 33F9  4C DE 36

L33FC:
        lda  RW_END                     ; 33FC  AD 98 1C
        cmp  VERB                       ; 33FF  C5 67
        beq  L33E6                      ; 3401  F0 E3
        bcs  L3407                      ; 3403  B0 02
        bcc  L3407                      ; 3405  90 00

L3407:
        lda  RW_INVALID                 ; 3407  AD 8A 1D
        cmp  VERB                       ; 340A  C5 67
        beq  L3412                      ; 340C  F0 04
        bcs  L33A0                      ; 340E  B0 90
        bcc  L33A0                      ; 3410  90 8E

L3412:
        lda  #$02                       ; 3412  A9 02
        cmp  SEQ_FCB_TYPE+12            ; 3414  CD F9 19
        beq  L341D                      ; 3417  F0 04
        bcs  L33A0                      ; 3419  B0 85
        bcc  L33A0                      ; 341B  90 83

L341D:
        lda  #$01                       ; 341D  A9 01
        sta  CMP_FLAG1                  ; 341F  8D B1 0E
        jsr  TAKE_SLOT                  ; 3422  20 AF 22
        lda  RW_KEY                     ; 3425  AD 9C 1D
        cmp  VERB                       ; 3428  C5 67
        beq  L3433                      ; 342A  F0 07
        bcs  L3430                      ; 342C  B0 02
        bcc  L3430                      ; 342E  90 00

L3430:
        jmp  NEXT_STATEMENT             ; 3430  4C DE 36

L3433:
        jmp  G_DEBUG_STMT               ; 3433  4C E1 36

G_WRITE:
        jsr  P_NEXT_TOKEN               ; 3436  20 A5 35
        jsr  PARSE_OPERAND              ; 3439  20 DF 23
        lda  #$01                       ; 343C  A9 01
        cmp  OPND_ERROR                 ; 343E  CD 68 21
        beq  L3447                      ; 3441  F0 04
        bcs  L344A                      ; 3443  B0 05
        bcc  L344A                      ; 3445  90 03

L3447:
        jmp  L229A                      ; 3447  4C 9A 22

L344A:
        lda  #$75                       ; 344A  A9 75
        cmp  OPND_TYPE                  ; 344C  CD 43 37
        beq  L3455                      ; 344F  F0 04
        bcs  L3447                      ; 3451  B0 F4
        bcc  L3447                      ; 3453  90 F2

L3455:
        jsr  P_NEXT_TOKEN               ; 3455  20 A5 35
        lda  RW_INVALID                 ; 3458  AD 8A 1D
        cmp  VERB                       ; 345B  C5 67
        beq  L3463                      ; 345D  F0 04
        bcs  L3471                      ; 345F  B0 10
        bcc  L3471                      ; 3461  90 0E

L3463:
        jsr  CHECK_NOT_NESTED           ; 3463  20 EA 28
        lda  #$4C                       ; 3466  A9 4C
        cmp  SEQ_FCB_TYPE               ; 3468  CD ED 19
        beq  L341D                      ; 346B  F0 B0
        bcs  L3447                      ; 346D  B0 D8
        bcc  L3447                      ; 346F  90 D6

L3471:
        lda  RW_BEFORE                  ; 3471  AD E8 1B
        cmp  VERB                       ; 3474  C5 67
        beq  L3495                      ; 3476  F0 1D
        bcs  L347C                      ; 3478  B0 02
        bcc  L347C                      ; 347A  90 00

L347C:
        lda  RW_AFTER                   ; 347C  AD BC 1B
        cmp  VERB                       ; 347F  C5 67
        beq  L3495                      ; 3481  F0 12
        bcs  L3487                      ; 3483  B0 02
        bcc  L3487                      ; 3485  90 00

L3487:
        lda  #$53                       ; 3487  A9 53
        cmp  SEQ_FCB_TYPE               ; 3489  CD ED 19
        beq  L3492                      ; 348C  F0 04
        bcs  L3447                      ; 348E  B0 B7
        bcc  L3447                      ; 3490  90 B5

L3492:
        jmp  NEXT_STATEMENT             ; 3492  4C DE 36

L3495:
        lda  #$04                       ; 3495  A9 04
        cmp  SEQ_FCB                    ; 3497  CD E3 19
        beq  L34A0                      ; 349A  F0 04
        bcs  L3447                      ; 349C  B0 A9
        bcc  L3447                      ; 349E  90 A7

L34A0:
        jsr  P_NEXT_TOKEN               ; 34A0  20 A5 35
        lda  RW_ADVANCING               ; 34A3  AD B1 1B
        cmp  VERB                       ; 34A6  C5 67
        beq  L34AE                      ; 34A8  F0 04
        bcs  L34B1                      ; 34AA  B0 05
        bcc  L34B1                      ; 34AC  90 03

L34AE:
        jsr  P_NEXT_TOKEN               ; 34AE  20 A5 35

L34B1:
        lda  #$0A                       ; 34B1  A9 0A
        cmp  VERB                       ; 34B3  C5 67
        beq  L34D4                      ; 34B5  F0 1D
        bcs  L34BB                      ; 34B7  B0 02
        bcc  L34BB                      ; 34B9  90 00

L34BB:
        lda  RW_LINE                    ; 34BB  AD AE 1D
        cmp  VERB                       ; 34BE  C5 67
        beq  L34C6                      ; 34C0  F0 04
        bcs  L34C9                      ; 34C2  B0 05
        bcc  L34C9                      ; 34C4  90 03

L34C6:
        jmp  G_DEBUG_STMT               ; 34C6  4C E1 36

L34C9:
        lda  RW_LINES                   ; 34C9  AD B4 1D
        cmp  VERB                       ; 34CC  C5 67
        beq  L34C6                      ; 34CE  F0 F6
        bcs  L3492                      ; 34D0  B0 C0
        bcc  L3492                      ; 34D2  90 BE

L34D4:
        jsr  PARSE_OPERAND              ; 34D4  20 DF 23
        lda  #$01                       ; 34D7  A9 01
        cmp  OPND_ERROR                 ; 34D9  CD 68 21
        beq  L34E2                      ; 34DC  F0 04
        bcs  L34E5                      ; 34DE  B0 05
        bcc  L34E5                      ; 34E0  90 03

L34E2:
        jmp  L229A                      ; 34E2  4C 9A 22

L34E5:
        lda  #$13                       ; 34E5  A9 13
        cmp  OPND_TYPE                  ; 34E7  CD 43 37
        beq  L34F0                      ; 34EA  F0 04
        bcs  L34E2                      ; 34EC  B0 F4
        bcc  L34E2                      ; 34EE  90 F2

L34F0:
        jsr  IS_INTEGER_OPND            ; 34F0  20 8F 23
        lda  #$01                       ; 34F3  A9 01
        cmp  RESULT                     ; 34F5  C5 28
        beq  L34FD                      ; 34F7  F0 04
        bcs  L34E2                      ; 34F9  B0 E7
        bcc  L34E2                      ; 34FB  90 E5

L34FD:
        lda  #$01                       ; 34FD  A9 01
        cmp  D374D                      ; 34FF  CD 4D 37
        beq  L34E2                      ; 3502  F0 DE
        bcs  L3508                      ; 3504  B0 02
        bcc  L3508                      ; 3506  90 00

L3508:
        jsr  P_NEXT_TOKEN               ; 3508  20 A5 35
        jmp  L34BB                      ; 350B  4C BB 34

G_FILTER_NUMERIC:
        jsr  P_NEXT_TOKEN               ; 350E  20 A5 35
        jsr  PARSE_OPERAND              ; 3511  20 DF 23
        lda  #$01                       ; 3514  A9 01
        cmp  OPND_ERROR                 ; 3516  CD 68 21
        beq  L351F                      ; 3519  F0 04
        bcs  L3522                      ; 351B  B0 05
        bcc  L3522                      ; 351D  90 03

L351F:
        jmp  L229A                      ; 351F  4C 9A 22

L3522:
        jsr  L2B51                      ; 3522  20 51 2B
        lda  #$01                       ; 3525  A9 01
        cmp  RESULT                     ; 3527  C5 28
        beq  L351F                      ; 3529  F0 F4
        bcs  L352F                      ; 352B  B0 02
        bcc  L352F                      ; 352D  90 00

L352F:
        jsr  P_NEXT_TOKEN               ; 352F  20 A5 35
        lda  RW_TO                      ; 3532  AD 30 1F
        cmp  VERB                       ; 3535  C5 67
        beq  L353D                      ; 3537  F0 04
        bcs  L351F                      ; 3539  B0 E4
        bcc  L351F                      ; 353B  90 E2

L353D:
        jsr  P_NEXT_TOKEN               ; 353D  20 A5 35
        jsr  PARSE_OPERAND              ; 3540  20 DF 23
        lda  #$01                       ; 3543  A9 01
        cmp  OPND_ERROR                 ; 3545  CD 68 21
        beq  L351F                      ; 3548  F0 D5
        bcs  L354E                      ; 354A  B0 02
        bcc  L354E                      ; 354C  90 00

L354E:
        lda  #$35                       ; 354E  A9 35
        cmp  OPND_TYPE                  ; 3550  CD 43 37
        beq  L3559                      ; 3553  F0 04
        bcs  L351F                      ; 3555  B0 C8
        bcc  L351F                      ; 3557  90 C6

L3559:
        lda  #$B5                       ; 3559  A9 B5
        cmp  D3749                      ; 355B  CD 49 37
        beq  L3564                      ; 355E  F0 04
        bcs  L351F                      ; 3560  B0 BD
        bcc  L351F                      ; 3562  90 BB

L3564:
        jsr  P_NEXT_TOKEN               ; 3564  20 A5 35
        lda  RW_ON                      ; 3567  AD 0B 1E
        cmp  VERB                       ; 356A  C5 67
        beq  L3572                      ; 356C  F0 04
        bcs  L3575                      ; 356E  B0 05
        bcc  L3575                      ; 3570  90 03

L3572:
        jsr  P_NEXT_TOKEN               ; 3572  20 A5 35

L3575:
        lda  RW_ERROR                   ; 3575  AD B1 1C
        cmp  VERB                       ; 3578  C5 67
        beq  L3580                      ; 357A  F0 04
        bcs  L351F                      ; 357C  B0 A1
        bcc  L351F                      ; 357E  90 9F

L3580:
        jsr  CHECK_NOT_NESTED           ; 3580  20 EA 28
        lda  #$01                       ; 3583  A9 01
        sta  CMP_FLAG1                  ; 3585  8D B1 0E
        jsr  TAKE_SLOT                  ; 3588  20 AF 22
        jmp  NEXT_STATEMENT             ; 358B  4C DE 36
D358E:
        .byte "**LAST LINE ERRO"        ; 358E
        .byte $52,$0D                   ; 359E
D35A0:
        .byte $00                       ; 35A0
D35A1:
        .byte $00                       ; 35A1
D35A2:
        .byte $B0                       ; 35A2
D35A3:
        .byte $00                       ; 35A3
D35A4:
        .byte $00                       ; 35A4

P_NEXT_TOKEN:
        lda  VERB                       ; 35A5  A5 67
        sta  D35A2                      ; 35A7  8D A2 35

L35AA:
        lda  IP                         ; 35AA  A5 65
        sta  PTR1                       ; 35AC  85 FB
        lda  IPH                        ; 35AE  A5 66
        sta  PTR1H                      ; 35B0  85 FC
        ldy  #$00                       ; 35B2  A0 00

L35B4:
        lda  (PTR1),y                   ; 35B4  B1 FB
        sta  a:VERB,y                   ; 35B6  99 67 00
        iny                             ; 35B9  C8
        cpy  #$03                       ; 35BA  C0 03
        bne  L35B4                      ; 35BC  D0 F6
        lda  #$08                       ; 35BE  A9 08
        cmp  VERB                       ; 35C0  C5 67
        beq  L35C8                      ; 35C2  F0 04
        bcs  L3608                      ; 35C4  B0 42
        bcc  L35C8                      ; 35C6  90 00

L35C8:
        lda  #$00                       ; 35C8  A9 00
        sta  CMP_FLAG4                  ; 35CA  8D B4 0E
        lda  IP                         ; 35CD  A5 65
        sta  D35A3                      ; 35CF  8D A3 35
        lda  IPH                        ; 35D2  A5 66
        sta  D35A4                      ; 35D4  8D A4 35
        lda  #$0A                       ; 35D7  A9 0A
        cmp  VERB                       ; 35D9  C5 67
        beq  L35E1                      ; 35DB  F0 04
        bcs  L35ED                      ; 35DD  B0 0E
        bcc  L35ED                      ; 35DF  90 0C

L35E1:
        clc                             ; 35E1  18
        lda  #$03                       ; 35E2  A9 03
        adc  IP                         ; 35E4  65 65
        sta  IP                         ; 35E6  85 65
        bcc  L35EC                      ; 35E8  90 02
        inc  IPH                        ; 35EA  E6 66

L35EC:
        rts                             ; 35EC  60

L35ED:
        inc  IP                         ; 35ED  E6 65
        bne  L35F3                      ; 35EF  D0 02
        inc  IPH                        ; 35F1  E6 66

L35F3:
        lda  VERB                       ; 35F3  A5 67
        sta  RESULT                     ; 35F5  85 28
        lda  #$F0                       ; 35F7  A9 F0
        and  RESULT                     ; 35F9  25 28
        sta  RESULT                     ; 35FB  85 28
        lda  #$D0                       ; 35FD  A9 D0
        cmp  RESULT                     ; 35FF  C5 28
        beq  L35AA                      ; 3601  F0 A7
        bcs  L3607                      ; 3603  B0 02
        bcc  L3607                      ; 3605  90 00

L3607:
        rts                             ; 3607  60

L3608:
        lda  LINE_LINK                  ; 3608  AD A1 16
        sta  PTR1                       ; 360B  85 FB
        lda  LINE_LINK+1                ; 360D  AD A2 16
        sta  PTR1H                      ; 3610  85 FC
        lda  PTR1                       ; 3612  A5 FB
        sta  D35A0                      ; 3614  8D A0 35
        lda  PTR1H                      ; 3617  A5 FC
        sta  D35A1                      ; 3619  8D A1 35
        ldy  #$00                       ; 361C  A0 00

L361E:
        lda  (PTR1),y                   ; 361E  B1 FB
        sta  LINE_HDR,y                 ; 3620  99 9D 16
        iny                             ; 3623  C8
        cpy  #$06                       ; 3624  C0 06
        bne  L361E                      ; 3626  D0 F6
        clc                             ; 3628  18
        lda  #$06                       ; 3629  A9 06
        adc  PTR1                       ; 362B  65 FB
        sta  PTR1                       ; 362D  85 FB
        bcc  L3633                      ; 362F  90 02
        inc  PTR1H                      ; 3631  E6 FC

L3633:
        lda  PTR1                       ; 3633  A5 FB
        sta  IP                         ; 3635  85 65
        lda  PTR1H                      ; 3637  A5 FC
        sta  IPH                        ; 3639  85 66
        lda  LINE_HDR                   ; 363B  AD 9D 16
        cmp  #$03                       ; 363E  C9 03
        beq  L3677                      ; 3640  F0 35
        bcs  L3646                      ; 3642  B0 02
        bcc  L3646                      ; 3644  90 00

L3646:
        lda  LINE_HDR                   ; 3646  AD 9D 16
        cmp  #$01                       ; 3649  C9 01
        beq  L3608                      ; 364B  F0 BB
        bcs  L3651                      ; 364D  B0 02
        bcc  L3651                      ; 364F  90 00

L3651:
        ldy  #$00                       ; 3651  A0 00

L3653:
        lda  (PTR1),y                   ; 3653  B1 FB
        sta  a:VERB,y                   ; 3655  99 67 00
        iny                             ; 3658  C8
        cpy  #$03                       ; 3659  C0 03
        bne  L3653                      ; 365B  D0 F6
        lda  IP                         ; 365D  A5 65
        sta  D3B8A                      ; 365F  8D 8A 3B
        lda  IPH                        ; 3662  A5 66
        sta  D3B8B                      ; 3664  8D 8B 3B
        jsr  L3A8B                      ; 3667  20 8B 3A
        lda  #$08                       ; 366A  A9 08
        cmp  VERB                       ; 366C  C5 67
        beq  L3674                      ; 366E  F0 04
        bcs  L3608                      ; 3670  B0 96
        bcc  L3674                      ; 3672  90 00

L3674:
        jmp  L35C8                      ; 3674  4C C8 35

L3677:
        lda  #$01                       ; 3677  A9 01
        cmp  CMP_FLAG4                  ; 3679  CD B4 0E
        beq  L3682                      ; 367C  F0 04
        bcs  L3685                      ; 367E  B0 05
        bcc  L3685                      ; 3680  90 03

L3682:
        jmp  L3A55                      ; 3682  4C 55 3A

L3685:
        lda  #<D358E                    ; 3685  A9 8E
        sta  PTR1                       ; 3687  85 FB
        lda  #>D358E                    ; 3689  A9 35
        sta  PTR1H                      ; 368B  85 FC
        jsr  L39BE                      ; 368D  20 BE 39
        jmp  L3A55                      ; 3690  4C 55 3A

L3693:
        lda  #<G_VERB_TABLE             ; 3693  A9 E7
        sta  PTR1                       ; 3695  85 FB
        lda  #>G_VERB_TABLE             ; 3697  A9 36
        sta  PTR1H                      ; 3699  85 FC
        lda  VERB                       ; 369B  A5 67
        sta  RESULT                     ; 369D  85 28
        lda  #$10                       ; 369F  A9 10
        cmp  RESULT                     ; 36A1  C5 28
        beq  L36B6                      ; 36A3  F0 11
        bcs  L36B3                      ; 36A5  B0 0C
        bcc  L36A9                      ; 36A7  90 00

L36A9:
        lda  #$2F                       ; 36A9  A9 2F
        cmp  RESULT                     ; 36AB  C5 28
        beq  L36B6                      ; 36AD  F0 07
        bcs  L36B6                      ; 36AF  B0 05
        bcc  L36B3                      ; 36B1  90 00

L36B3:
        jmp  L229A                      ; 36B3  4C 9A 22

L36B6:
        sec                             ; 36B6  38
        lda  RESULT                     ; 36B7  A5 28
        sbc  #$10                       ; 36B9  E9 10
        sta  RESULT                     ; 36BB  85 28
        clc                             ; 36BD  18
        lda  RESULT                     ; 36BE  A5 28
        adc  RESULT                     ; 36C0  65 28
        sta  RESULT                     ; 36C2  85 28
        clc                             ; 36C4  18
        lda  RESULT                     ; 36C5  A5 28
        adc  PTR1                       ; 36C7  65 FB
        sta  PTR1                       ; 36C9  85 FB
        bcc  L36CF                      ; 36CB  90 02
        inc  PTR1H                      ; 36CD  E6 FC

L36CF:
        ldy  #$00                       ; 36CF  A0 00

L36D1:
        lda  (PTR1),y                   ; 36D1  B1 FB
        sta  a:PTR2,y                   ; 36D3  99 FD 00
        iny                             ; 36D6  C8
        cpy  #$02                       ; 36D7  C0 02
        bne  L36D1                      ; 36D9  D0 F6
        jmp  (PTR2)                     ; 36DB  6C FD 00

NEXT_STATEMENT:
        jmp  L3693                      ; 36DE  4C 93 36

G_DEBUG_STMT:
        jsr  P_NEXT_TOKEN               ; 36E1  20 A5 35
        jmp  L3693                      ; 36E4  4C 93 36

; Verb dispatch table: one handler per statement code $10-$2F
G_VERB_TABLE:
        .word G_V10                     ; 36E7
        .word G_V11                     ; 36E9
        .word G_ACCEPT                  ; 36EB
        .word G_ADD                     ; 36ED
        .word G_FILTER_NUMERIC          ; 36EF
        .word G_CLOSE                   ; 36F1
        .word G_DISPLAY                 ; 36F3
        .word G_DIVIDE                  ; 36F5
        .word G_ELSE                    ; 36F7
        .word G_BAD_VERB                ; 36F9
        .word G_GO                      ; 36FB
        .word G_IF                      ; 36FD
        .word G_NEXT                    ; 36FF
        .word G_MOVE                    ; 3701
        .word G_MULTIPLY                ; 3703
        .word G_OPEN                    ; 3705
        .word G_PERFORM                 ; 3707
        .word G_READ                    ; 3709
        .word G_STOP                    ; 370B
        .word G_SUBTRACT                ; 370D
        .word G_WRITE                   ; 370F
        .word G_V25                     ; 3711
        .word G_ACCEPT_1_KEY            ; 3713
        .word G_SET                     ; 3715
        .word G_BAD_VERB                ; 3717
        .word G_BAD_VERB                ; 3719
        .word G_BAD_VERB                ; 371B
        .word G_BAD_VERB                ; 371D
        .word G_DEBUG_STMT              ; 371F
        .word G_BAD_VERB                ; 3721
        .word G_DEBUG_STMT              ; 3723
        .word G_DEBUG_STMT              ; 3725

G_BAD_VERB:
        jsr  P_NEXT_TOKEN               ; 3727  20 A5 35
        jmp  L229A                      ; 372A  4C 9A 22
D372D:
        .byte $65,$00,$00               ; 372D
D3730:
        .byte $00                       ; 3730
D3731:
        .byte $00,$A1                   ; 3731
D3733:
        .byte $16,$8D,$16               ; 3733
D3736:
        .byte $17,$AD                   ; 3736
D3738:
        .byte $A2,$00                   ; 3738
D373A:
        .byte $00                       ; 373A
D373B:
        .byte $00                       ; 373B
D373C:
        .byte $00,$AD                   ; 373C
D373E:
        .byte $A1,$16,$85               ; 373E
D3741:
        .byte $FB,$AD                   ; 3741
OPND_TYPE:
        .byte $A2                       ; 3743
D3744:
        .byte $00                       ; 3744
D3745:
        .byte $00                       ; 3745
D3746:
        .byte $00                       ; 3746
D3747:
        .byte $00,$50                   ; 3747
D3749:
        .byte $4C                       ; 3749
D374A:
        .byte $49                       ; 374A
D374B:
        .byte $43                       ; 374B
D374C:
        .byte $41                       ; 374C
D374D:
        .byte $54,$45,$20               ; 374D
D3750:
        .byte $49,$00,$00,$4E,$54,$49,$46,$49,$45,$52,$B0,$03,$90,$01,$60,$A0; 3750
        .byte $04,$A2,$00,$00,$00,$00,$00,$00,$00,$00,$50,$69,$31,$29,$0F,$09; 3760
        .byte $30,$99,$D8,$20,$00,$00,$00,$00,$B9,$D8,$20,$49,$50,$69,$30,$29; 3770
        .byte $00,$00,$00,$00,$00,$00,$00,$00,$EE,$D8,$A9,$D8,$85,$FB,$A9,$20; 3780
        .byte $85,$FC,$30,$32,$02,$30,$33,$03,$30,$34,$04,$30,$35,$05,$30,$36; 3790
        .byte $06,$30,$37,$07,$30,$38,$08,$30,$39,$09,$31,$30,$0A,$00,$00,$00; 37A0
        .byte $00,$00,$00,$00,$00,$00,$00,$20,$62,$35,$A9,$01,$8D,$B3,$35,$20; 37B0
        .byte $56,$2D,$A9,$01,$CD,$B3,$0E,$F0,$04,$B0,$03,$90,$01,$60,$20,$34; 37C0
        .byte $39,$A9,$01,$CD,$B3,$0E,$F0,$F5,$B0,$02,$90,$00,$20,$ED,$3E,$A9; 37D0
        .byte $0A,$C5,$67,$F0,$04,$B0,$26,$90,$24,$20,$DA,$42,$A9,$13,$CD,$8B; 37E0
        .byte $40,$F0,$04,$B0,$18,$90,$16,$AD,$8C,$40,$C9,$02,$F0,$04,$B0,$0D; 37F0
        .byte $90,$0B,$AD,$8E,$40,$C9,$02,$F0,$07,$B0,$02,$90,$00,$4C,$63,$38; 3800
        .byte $18,$A9,$04,$65,$FB,$85,$FB,$90,$02,$E6,$FC,$A9,$92,$85,$FD,$A9; 3810
        .byte $37,$85,$FE,$A9,$09,$85,$28,$A0,$00,$B1,$FD,$D1,$FB,$F0,$04,$B0; 3820
        .byte $23,$90,$21,$C8,$C0,$02,$D0,$F1,$F0,$00,$18,$A9,$02,$65,$FD,$85; 3830
        .byte $FD,$90,$02,$E6,$FE,$A0,$00,$B1,$FD,$00,$00,$00,$00,$00,$00,$D0; 3840
        .byte $F6,$4C,$BF,$37,$18,$A9,$03,$65,$FD,$85,$FD,$90,$02,$E6,$FE,$C6; 3850
        .byte $28,$D0,$C4,$A9,$00,$8D,$B3,$35,$20,$34,$39,$A0,$00,$B9,$40,$36; 3860
        .byte $99,$78,$37,$C8,$C0,$1A,$D0,$F5,$18,$AD,$80,$37,$6D,$10,$65,$8D; 3870
        .byte $10,$65,$AD,$81,$37,$6D,$11,$65,$8D,$11,$65,$AD,$80,$37,$8D,$B8; 3880
        .byte $35,$AD,$81,$37,$8D,$B9,$35,$60,$A9,$01,$CD,$60,$37,$F0,$05,$B0; 3890
        .byte $02,$90,$00,$00,$AD       ; 38A0
D38A5:
        .byte $00,$00                   ; 38A5
D38A7:
        .byte $00                       ; 38A7
D38A8:
        .byte $00,$AD,$63,$37,$85,$00,$00,$00,$00,$00,$37,$99; 38A8
D38B4:
        .byte $00                       ; 38B4
D38B5:
        .byte $00,$2A,$2A,$53,$54,$41,$52,$54,$20,$53,$59,$4E,$54,$41,$58,$0D; 38B5
        .byte $2A,$2A,$45,$4E,$44,$20,$53,$59,$4E,$54,$41,$58,$0D; 38C5
D38D2:
        .byte "**MISSING RESERV"        ; 38D2
        .byte $45,$44,$20,$57,$4F,$52,$44,$0D; 38E2
D38EA:
        .byte "**MISSING PERIOD"        ; 38EA
        .byte $0D,$2A,$2A,$4D,$49,$53,$53,$49,$4E,$47,$20,$50,$52,$4F,$47,$20; 38FA
        .byte $4E,$41,$4D,$45,$0D,$2A,$2A,$49,$4E,$56,$41,$4C,$49,$44,$20,$55; 390A
        .byte "SE OF RESERVED W"        ; 391A
        .byte $4F,$52,$44,$0D,$03,$43,$36,$34,$00,$00,$30,$31,$32,$33,$34,$35; 392A
        .byte "6789ABCDLPRSVXZ "        ; 393A
        .byte $2A,$2B,$2D,$2C,$2E,$3B,$28,$29,$22,$2F,$3D,$FF; 394A
D3956:
        .byte "**TOO MANY ERROR"        ; 3956
        .byte $53,$0D,$F0,$04,$B0,$28   ; 3966
M396C:
        .byte "**SYNTAX ABORTED",$0D    ; 396C
        .byte "**LAST LINE SYNT"        ; 397D
        .byte $41,$58,$45,$44,$0D       ; 398D

L3992:
        lda  OPND                       ; 3992  A5 68
        sta  PTR1                       ; 3994  85 FB
        lda  OPNDH                      ; 3996  A5 69
        sta  PTR1H                      ; 3998  85 FC
        ldy  #$00                       ; 399A  A0 00

L399C:
        lda  (PTR1),y                   ; 399C  B1 FB
        sta  OPND_TYPE,y                ; 399E  99 43 37
        iny                             ; 39A1  C8
        cpy  #$06                       ; 39A2  C0 06
        bne  L399C                      ; 39A4  D0 F6
        rts                             ; 39A6  60

L39A7:
        lda  #<(MSG_MEM_EXCEEDED+2)     ; 39A7  A9 D6
        sta  PTR1                       ; 39A9  85 FB
        lda  #>(MSG_MEM_EXCEEDED+2)     ; 39AB  A9 10
        sta  PTR1H                      ; 39AD  85 FC

L39AF:
        jsr  PRINT_LINE                 ; 39AF  20 0B 1B
        lda  #<M396C                    ; 39B2  A9 6C
        sta  PTR1                       ; 39B4  85 FB
        lda  #>M396C                    ; 39B6  A9 39
        sta  PTR1H                      ; 39B8  85 FC
        jsr  PRINT_LINE                 ; 39BA  20 0B 1B
        rts                             ; 39BD  60

L39BE:
        lda  #$01                       ; 39BE  A9 01
        sta  CMP_ABORT                  ; 39C0  8D B3 0E

L39C3:
        lda  PTR1                       ; 39C3  A5 FB
        sta  D38B4                      ; 39C5  8D B4 38
        lda  PTR1H                      ; 39C8  A5 FC
        sta  D38B5                      ; 39CA  8D B5 38
        jsr  L3AC4                      ; 39CD  20 C4 3A
        lda  D38B4                      ; 39D0  AD B4 38
        sta  PTR1                       ; 39D3  85 FB
        lda  D38B5                      ; 39D5  AD B5 38
        sta  PTR1H                      ; 39D8  85 FC
        ldy  #$00                       ; 39DA  A0 00
        lda  K_STAR                     ; 39DC  AD 94 0F

L39DF:
        sta  OUTBUF,y                   ; 39DF  99 2A 0F
        iny                             ; 39E2  C8
        cpy  #$06                       ; 39E3  C0 06
        bne  L39DF                      ; 39E5  D0 F8
        ldy  #$00                       ; 39E7  A0 00

L39E9:
        lda  (PTR1),y                   ; 39E9  B1 FB
        sta  OUTBUF+6,y                 ; 39EB  99 30 0F
        iny                             ; 39EE  C8
        cpy  #$4A                       ; 39EF  C0 4A
        bne  L39E9                      ; 39F1  D0 F6
        jsr  PRINT_OUTBUF               ; 39F3  20 17 1B
        inc  ERR_COUNT                  ; 39F6  EE DD 11
        lda  ERR_COUNT                  ; 39F9  AD DD 11
        cmp  #$32                       ; 39FC  C9 32
        beq  L3A04                      ; 39FE  F0 04
        bcs  L3A12                      ; 3A00  B0 10
        bcc  L3A12                      ; 3A02  90 0E

L3A04:
        lda  #<D3956                    ; 3A04  A9 56
        sta  PTR1                       ; 3A06  85 FB
        lda  #>D3956                    ; 3A08  A9 39
        sta  PTR1H                      ; 3A0A  85 FC
        jsr  L39AF                      ; 3A0C  20 AF 39
        jmp  L3A55                      ; 3A0F  4C 55 3A

L3A12:
        rts                             ; 3A12  60
        .byte $AD,$3D,$1D,$C5,$67,$F0,$04,$B0,$21,$90,$1F; 3A13

L3A1E:
        jsr  P_NEXT_TOKEN               ; 3A1E  20 A5 35
        lda  RW_DIVISION                ; 3A21  AD 88 1C
        cmp  VERB                       ; 3A24  C5 67
        beq  L3A2C                      ; 3A26  F0 04
        bcs  L3A3D                      ; 3A28  B0 13
        bcc  L3A3D                      ; 3A2A  90 11

L3A2C:
        jsr  P_NEXT_TOKEN               ; 3A2C  20 A5 35
        lda  #$11                       ; 3A2F  A9 11
        cmp  VERB                       ; 3A31  C5 67
        beq  L3A39                      ; 3A33  F0 04
        bcs  L3A49                      ; 3A35  B0 12
        bcc  L3A49                      ; 3A37  90 10

L3A39:
        jsr  P_NEXT_TOKEN               ; 3A39  20 A5 35
        rts                             ; 3A3C  60

L3A3D:
        lda  #<D38D2                    ; 3A3D  A9 D2
        sta  PTR1                       ; 3A3F  85 FB
        lda  #>D38D2                    ; 3A41  A9 38
        sta  PTR1H                      ; 3A43  85 FC
        jsr  L39BE                      ; 3A45  20 BE 39
        rts                             ; 3A48  60

L3A49:
        lda  #<D38EA                    ; 3A49  A9 EA
        sta  PTR1                       ; 3A4B  85 FB
        lda  #>D38EA                    ; 3A4D  A9 38
        sta  PTR1H                      ; 3A4F  85 FC
        jsr  L39C3                      ; 3A51  20 C3 39
        rts                             ; 3A54  60

L3A55:
        lda  #$01                       ; 3A55  A9 01
        cmp  PH_ERRORS                  ; 3A57  CD 0F 65
        beq  L3A60                      ; 3A5A  F0 04
        bcs  L3A6B                      ; 3A5C  B0 0D
        bcc  L3A6B                      ; 3A5E  90 0B

L3A60:
        jsr  L39A7                      ; 3A60  20 A7 39

L3A63:
        lda  #$01                       ; 3A63  A9 01
        sta  PH_STATUS                  ; 3A65  8D 03 65

L3A68:
        jmp  COMPILE_NEXT               ; 3A68  4C DF 18

L3A6B:
        lda  #$01                       ; 3A6B  A9 01
        cmp  CMP_ABORT                  ; 3A6D  CD B3 0E
        beq  L3A63                      ; 3A70  F0 F1
        bcs  L3A76                      ; 3A72  B0 02
        bcc  L3A76                      ; 3A74  90 00

L3A76:
        lda  #$02                       ; 3A76  A9 02
        sta  PH_STATUS                  ; 3A78  8D 03 65
        jmp  L3A68                      ; 3A7B  4C 68 3A

L3A7E:
        ldy  #$00                       ; 3A7E  A0 00
        lda  #$00                       ; 3A80  A9 00

L3A82:
        sta  LINE_HIST,y                ; 3A82  99 9D 0E
        iny                             ; 3A85  C8
        cpy  #$10                       ; 3A86  C0 10
        bne  L3A82                      ; 3A88  D0 F8
        rts                             ; 3A8A  60

L3A8B:
        inc  LINE_HIST_IDX              ; 3A8B  EE AD 0E
        lda  LINE_HIST_IDX              ; 3A8E  AD AD 0E
        sta  RESULT                     ; 3A91  85 28
        lda  #$07                       ; 3A93  A9 07
        and  RESULT                     ; 3A95  25 28
        sta  RESULT                     ; 3A97  85 28
        lda  #<LINE_HIST                ; 3A99  A9 9D
        sta  PTR2                       ; 3A9B  85 FD
        lda  #>LINE_HIST                ; 3A9D  A9 0E
        sta  PTR2H                      ; 3A9F  85 FE
        lda  RESULT                     ; 3AA1  A5 28
        sta  TMP29                      ; 3AA3  85 29
        clc                             ; 3AA5  18
        lda  RESULT                     ; 3AA6  A5 28
        adc  TMP29                      ; 3AA8  65 29
        sta  TMP29                      ; 3AAA  85 29
        clc                             ; 3AAC  18
        lda  TMP29                      ; 3AAD  A5 29
        adc  PTR2                       ; 3AAF  65 FD
        sta  PTR2                       ; 3AB1  85 FD
        bcc  L3AB7                      ; 3AB3  90 02
        inc  PTR2H                      ; 3AB5  E6 FE

L3AB7:
        ldy  #$00                       ; 3AB7  A0 00

L3AB9:
        lda  D35A0,y                    ; 3AB9  B9 A0 35
        sta  (PTR2),y                   ; 3ABC  91 FD
        iny                             ; 3ABE  C8
        cpy  #$02                       ; 3ABF  C0 02
        bne  L3AB9                      ; 3AC1  D0 F6
        rts                             ; 3AC3  60

L3AC4:
        lda  #$08                       ; 3AC4  A9 08
        sta  LINE_HIST_CNT              ; 3AC6  8D AE 0E

L3AC9:
        inc  LINE_HIST_IDX              ; 3AC9  EE AD 0E
        lda  LINE_HIST_IDX              ; 3ACC  AD AD 0E
        sta  RESULT                     ; 3ACF  85 28
        lda  #$07                       ; 3AD1  A9 07
        and  RESULT                     ; 3AD3  25 28
        sta  RESULT                     ; 3AD5  85 28
        lda  #<LINE_HIST                ; 3AD7  A9 9D
        sta  PTR2                       ; 3AD9  85 FD
        lda  #>LINE_HIST                ; 3ADB  A9 0E
        sta  PTR2H                      ; 3ADD  85 FE
        lda  RESULT                     ; 3ADF  A5 28
        sta  TMP29                      ; 3AE1  85 29
        clc                             ; 3AE3  18
        lda  RESULT                     ; 3AE4  A5 28
        adc  TMP29                      ; 3AE6  65 29
        sta  TMP29                      ; 3AE8  85 29
        clc                             ; 3AEA  18
        lda  TMP29                      ; 3AEB  A5 29
        adc  PTR2                       ; 3AED  65 FD
        sta  PTR2                       ; 3AEF  85 FD
        bcc  L3AF5                      ; 3AF1  90 02
        inc  PTR2H                      ; 3AF3  E6 FE

L3AF5:
        ldy  #$00                       ; 3AF5  A0 00

L3AF7:
        lda  (PTR2),y                   ; 3AF7  B1 FD
        sta  a:PTR1,y                   ; 3AF9  99 FB 00
        iny                             ; 3AFC  C8
        cpy  #$02                       ; 3AFD  C0 02
        bne  L3AF7                      ; 3AFF  D0 F6
        lda  K_WORD_0+1                 ; 3B01  AD 10 17
        cmp  PTR1H                      ; 3B04  C5 FC
        beq  L3B0C                      ; 3B06  F0 04
        bcs  L3B17                      ; 3B08  B0 0D
        bcc  L3B17                      ; 3B0A  90 0B

L3B0C:
        lda  K_WORD_0                   ; 3B0C  AD 0F 17
        cmp  PTR1                       ; 3B0F  C5 FB
        beq  L3B3B                      ; 3B11  F0 28
        bcs  L3B17                      ; 3B13  B0 02
        bcc  L3B17                      ; 3B15  90 00

L3B17:
        ldy  #$00                       ; 3B17  A0 00

L3B19:
        lda  (PTR1),y                   ; 3B19  B1 FB
        sta  LINE_HDR,y                 ; 3B1B  99 9D 16
        iny                             ; 3B1E  C8
        cpy  #$06                       ; 3B1F  C0 06
        bne  L3B19                      ; 3B21  D0 F6
        clc                             ; 3B23  18
        lda  #$06                       ; 3B24  A9 06
        adc  PTR1                       ; 3B26  65 FB
        sta  PTR1                       ; 3B28  85 FB
        bcc  L3B2E                      ; 3B2A  90 02
        inc  PTR1H                      ; 3B2C  E6 FC

L3B2E:
        lda  PTR1                       ; 3B2E  A5 FB
        sta  D3B8A                      ; 3B30  8D 8A 3B
        lda  PTR1H                      ; 3B33  A5 FC
        sta  D3B8B                      ; 3B35  8D 8B 3B
        jsr  L3B4E                      ; 3B38  20 4E 3B

L3B3B:
        dec  LINE_HIST_CNT              ; 3B3B  CE AE 0E
        bne  L3AC9                      ; 3B3E  D0 89
        jsr  L3A7E                      ; 3B40  20 7E 3A
        rts                             ; 3B43  60
        .byte $A9,$A3,$8D,$8A,$3B,$A9,$16,$8D,$8B,$3B; 3B44

L3B4E:
        jsr  L3B96                      ; 3B4E  20 96 3B
        lda  #<LINE_NUM                 ; 3B51  A9 9E
        sta  PTR1                       ; 3B53  85 FB
        lda  #>LINE_NUM                 ; 3B55  A9 16
        sta  PTR1H                      ; 3B57  85 FC
        lda  #<OUTBUF                   ; 3B59  A9 2A
        sta  PTR2                       ; 3B5B  85 FD
        lda  #>OUTBUF                   ; 3B5D  A9 0F
        sta  PTR2H                      ; 3B5F  85 FE
        jsr  UNPACK_BCD3                ; 3B61  20 AC 1A
        jsr  PRINT_OUTBUF               ; 3B64  20 17 1B
        lda  #$45                       ; 3B67  A9 45
        cmp  CUR_OVERLAY                ; 3B69  CD AF 0E
        beq  L3B72                      ; 3B6C  F0 04
        bcs  L3B80                      ; 3B6E  B0 10
        bcc  L3B80                      ; 3B70  90 0E

L3B72:
        lda  #$01                       ; 3B72  A9 01
        cmp  LIB_FLAG_171A              ; 3B74  CD 1A 17
        beq  L3B7D                      ; 3B77  F0 04
        bcs  L3B80                      ; 3B79  B0 05
        bcc  L3B80                      ; 3B7B  90 03

L3B7D:
        jsr  $D390                      ; 3B7D  20 90 D3

L3B80:
        rts                             ; 3B80  60
D3B81:
        .byte $01                       ; 3B81
D3B82:
        .byte $CD                       ; 3B82
D3B83:
        .byte $7E                       ; 3B83
D3B84:
        .byte $37                       ; 3B84
D3B85:
        .byte $F0                       ; 3B85
D3B86:
        .byte $04                       ; 3B86
D3B87:
        .byte $00                       ; 3B87
D3B88:
        .byte $00                       ; 3B88
D3B89:
        .byte $90                       ; 3B89
D3B8A:
        .byte $00                       ; 3B8A
D3B8B:
        .byte $00                       ; 3B8B
D3B8C:
        .byte $00                       ; 3B8C
D3B8D:
        .byte $00                       ; 3B8D
D3B8E:
        .byte $00                       ; 3B8E
D3B8F:
        .byte $00                       ; 3B8F
D3B90:
        .byte $00                       ; 3B90
D3B91:
        .byte $00                       ; 3B91
D3B92:
        .word OUTBUF+11                 ; 3B92
D3B94:
        .word OUTBUF+6                  ; 3B94

L3B96:
        lda  #$00                       ; 3B96  A9 00
        sta  D3B89                      ; 3B98  8D 89 3B
        lda  D3B94                      ; 3B9B  AD 94 3B
        sta  PTR2                       ; 3B9E  85 FD
        lda  D3B94+1                    ; 3BA0  AD 95 3B
        sta  PTR2H                      ; 3BA3  85 FE
        lda  #$01                       ; 3BA5  A9 01
        cmp  LINE_HDR                   ; 3BA7  CD 9D 16
        beq  L3BB0                      ; 3BAA  F0 04
        bcs  L3BC6                      ; 3BAC  B0 18
        bcc  L3BC6                      ; 3BAE  90 16

L3BB0:
        lda  D3B8A                      ; 3BB0  AD 8A 3B
        sta  PTR1                       ; 3BB3  85 FB
        lda  D3B8B                      ; 3BB5  AD 8B 3B
        sta  PTR1H                      ; 3BB8  85 FC
        ldy  #$00                       ; 3BBA  A0 00

L3BBC:
        lda  (PTR1),y                   ; 3BBC  B1 FB
        sta  (PTR2),y                   ; 3BBE  91 FD
        iny                             ; 3BC0  C8
        cpy  #$4A                       ; 3BC1  C0 4A
        bne  L3BBC                      ; 3BC3  D0 F7
        rts                             ; 3BC5  60

L3BC6:
        ldy  #$00                       ; 3BC6  A0 00
        lda  K_SPACE                    ; 3BC8  AD 92 0F

L3BCB:
        sta  (PTR2),y                   ; 3BCB  91 FD
        iny                             ; 3BCD  C8
        cpy  #$4A                       ; 3BCE  C0 4A
        bne  L3BCB                      ; 3BD0  D0 F9
        inc  PTR2                       ; 3BD2  E6 FD
        bne  L3BD8                      ; 3BD4  D0 02
        inc  PTR2H                      ; 3BD6  E6 FE

L3BD8:
        lda  PTR2                       ; 3BD8  A5 FD
        sta  D3B8C                      ; 3BDA  8D 8C 3B
        lda  PTR2H                      ; 3BDD  A5 FE
        sta  D3B8D                      ; 3BDF  8D 8D 3B
        jsr  L3FE5                      ; 3BE2  20 E5 3F
        lda  #$10                       ; 3BE5  A9 10
        cmp  RESULT                     ; 3BE7  C5 28
        beq  L3BEF                      ; 3BE9  F0 04
        bcs  L3C25                      ; 3BEB  B0 38
        bcc  L3C25                      ; 3BED  90 36

L3BEF:
        jsr  L3FE5                      ; 3BEF  20 E5 3F
        jsr  L3CF6                      ; 3BF2  20 F6 3C
        jsr  L3FE5                      ; 3BF5  20 E5 3F
        lda  #$11                       ; 3BF8  A9 11
        cmp  RESULT                     ; 3BFA  C5 28
        beq  L3C02                      ; 3BFC  F0 04
        bcs  L3C0B                      ; 3BFE  B0 0B
        bcc  L3C0B                      ; 3C00  90 09

L3C02:
        jsr  L41EC                      ; 3C02  20 EC 41
        jsr  L416B                      ; 3C05  20 6B 41
        jmp  L3F95                      ; 3C08  4C 95 3F

L3C0B:
        lda  RESULT                     ; 3C0B  A5 28
        sta  TMP29                      ; 3C0D  85 29
        lda  #$F0                       ; 3C0F  A9 F0
        and  TMP29                      ; 3C11  25 29
        sta  TMP29                      ; 3C13  85 29
        lda  #$D0                       ; 3C15  A9 D0
        cmp  TMP29                      ; 3C17  C5 29
        beq  L3C22                      ; 3C19  F0 07
        bcs  L3C1F                      ; 3C1B  B0 02
        bcc  L3C1F                      ; 3C1D  90 00

L3C1F:
        jsr  L4195                      ; 3C1F  20 95 41

L3C22:
        jmp  L3F98                      ; 3C22  4C 98 3F

L3C25:
        lda  RESULT                     ; 3C25  A5 28
        sta  TMP29                      ; 3C27  85 29
        lda  #$F0                       ; 3C29  A9 F0
        and  TMP29                      ; 3C2B  25 29
        sta  TMP29                      ; 3C2D  85 29
        lda  #$D0                       ; 3C2F  A9 D0
        cmp  TMP29                      ; 3C31  C5 29
        beq  L3C39                      ; 3C33  F0 04
        bcs  L3C3F                      ; 3C35  B0 08
        bcc  L3C3F                      ; 3C37  90 06

L3C39:
        jsr  L3CE1                      ; 3C39  20 E1 3C
        jmp  L3F95                      ; 3C3C  4C 95 3F

L3C3F:
        lda  #$09                       ; 3C3F  A9 09
        cmp  RESULT                     ; 3C41  C5 28
        beq  L3C8E                      ; 3C43  F0 49
        bcs  L3C49                      ; 3C45  B0 02
        bcc  L3C49                      ; 3C47  90 00

L3C49:
        lda  #$08                       ; 3C49  A9 08
        cmp  RESULT                     ; 3C4B  C5 28
        beq  L3CAE                      ; 3C4D  F0 5F
        bcs  L3C71                      ; 3C4F  B0 20
        bcc  L3C53                      ; 3C51  90 00

L3C53:
        lda  #$0A                       ; 3C53  A9 0A
        cmp  RESULT                     ; 3C55  C5 28
        beq  L3CBD                      ; 3C57  F0 64
        bcs  L3C5D                      ; 3C59  B0 02
        bcc  L3C5D                      ; 3C5B  90 00

L3C5D:
        lda  #$11                       ; 3C5D  A9 11
        cmp  RESULT                     ; 3C5F  C5 28
        beq  L3CCF                      ; 3C61  F0 6C
        bcs  L3C67                      ; 3C63  B0 02
        bcc  L3C67                      ; 3C65  90 00

L3C67:
        lda  #$03                       ; 3C67  A9 03
        cmp  RESULT                     ; 3C69  C5 28
        beq  L3C71                      ; 3C6B  F0 04
        bcs  L3C88                      ; 3C6D  B0 19
        bcc  L3C88                      ; 3C6F  90 17

L3C71:
        lda  D3B8C                      ; 3C71  AD 8C 3B
        sta  PTR2                       ; 3C74  85 FD
        lda  D3B8D                      ; 3C76  AD 8D 3B
        sta  PTR2H                      ; 3C79  85 FE
        ldy  #$00                       ; 3C7B  A0 00

L3C7D:
        lda  K_CR,y                     ; 3C7D  B9 A5 0F
        sta  (PTR2),y                   ; 3C80  91 FD
        iny                             ; 3C82  C8
        cpy  #$01                       ; 3C83  C0 01
        bne  L3C7D                      ; 3C85  D0 F6
        rts                             ; 3C87  60

L3C88:
        jsr  L407F                      ; 3C88  20 7F 40
        jmp  L3F95                      ; 3C8B  4C 95 3F

L3C8E:
        ldy  #$00                       ; 3C8E  A0 00

L3C90:
        lda  K_ZERO2,y                  ; 3C90  B9 AC 0F
        sta  (PTR2),y                   ; 3C93  91 FD
        iny                             ; 3C95  C8
        cpy  #$02                       ; 3C96  C0 02
        bne  L3C90                      ; 3C98  D0 F6

L3C9A:
        clc                             ; 3C9A  18
        lda  #$02                       ; 3C9B  A9 02
        adc  D3B8C                      ; 3C9D  6D 8C 3B
        sta  D3B8C                      ; 3CA0  8D 8C 3B
        bcc  L3CA8                      ; 3CA3  90 03
        inc  D3B8D                      ; 3CA5  EE 8D 3B

L3CA8:
        jsr  L416B                      ; 3CA8  20 6B 41
        jmp  L3F95                      ; 3CAB  4C 95 3F

L3CAE:
        ldy  #$00                       ; 3CAE  A0 00

L3CB0:
        lda  K_SEVEN,y                  ; 3CB0  B9 AA 0F
        sta  (PTR2),y                   ; 3CB3  91 FD
        iny                             ; 3CB5  C8
        cpy  #$02                       ; 3CB6  C0 02
        bne  L3CB0                      ; 3CB8  D0 F6
        jmp  L3C9A                      ; 3CBA  4C 9A 3C

L3CBD:
        lda  D3B92                      ; 3CBD  AD 92 3B
        sta  D3B8C                      ; 3CC0  8D 8C 3B
        lda  D3B92+1                    ; 3CC3  AD 93 3B
        sta  D3B8D                      ; 3CC6  8D 8D 3B
        jsr  L3CF6                      ; 3CC9  20 F6 3C
        jmp  L3F95                      ; 3CCC  4C 95 3F

L3CCF:
        lda  D3B92                      ; 3CCF  AD 92 3B
        sta  D3B8C                      ; 3CD2  8D 8C 3B
        lda  D3B92+1                    ; 3CD5  AD 93 3B
        sta  D3B8D                      ; 3CD8  8D 8D 3B
        jsr  L41EC                      ; 3CDB  20 EC 41
        jmp  L3F95                      ; 3CDE  4C 95 3F

L3CE1:
        lda  #$0F                       ; 3CE1  A9 0F
        and  RESULT                     ; 3CE3  25 28
        sta  RESULT                     ; 3CE5  85 28
        clc                             ; 3CE7  18
        lda  RESULT                     ; 3CE8  A5 28
        adc  D3B8C                      ; 3CEA  6D 8C 3B
        sta  D3B8C                      ; 3CED  8D 8C 3B
        bcc  L3CF5                      ; 3CF0  90 03
        inc  D3B8D                      ; 3CF2  EE 8D 3B

L3CF5:
        rts                             ; 3CF5  60

L3CF6:
        lda  D3B87                      ; 3CF6  AD 87 3B
        sta  PTR2                       ; 3CF9  85 FD
        lda  D3B88                      ; 3CFB  AD 88 3B
        sta  PTR2H                      ; 3CFE  85 FE
        ldy  #$00                       ; 3D00  A0 00

L3D02:
        lda  (PTR2),y                   ; 3D02  B1 FD
        sta  a:RESULT,y                 ; 3D04  99 28 00
        iny                             ; 3D07  C8
        cpy  #$01                       ; 3D08  C0 01
        bne  L3D02                      ; 3D0A  D0 F6
        lda  RESULT                     ; 3D0C  A5 28
        sta  TMP29                      ; 3D0E  85 29
        lda  #$0F                       ; 3D10  A9 0F
        and  TMP29                      ; 3D12  25 29
        sta  TMP29                      ; 3D14  85 29
        inc  PTR2                       ; 3D16  E6 FD
        bne  L3D1C                      ; 3D18  D0 02
        inc  PTR2H                      ; 3D1A  E6 FE

L3D1C:
        ldy  #$00                       ; 3D1C  A0 00

L3D1E:
        lda  (PTR2),y                   ; 3D1E  B1 FD
        sta  TK_LIT_FLAG,y              ; 3D20  99 3D 20
        iny                             ; 3D23  C8
        cpy  #$01                       ; 3D24  C0 01
        bne  L3D1E                      ; 3D26  D0 F6
        dec  TMP29                      ; 3D28  C6 29
        clc                             ; 3D2A  18
        lda  TMP29                      ; 3D2B  A5 29
        adc  PTR2                       ; 3D2D  65 FD
        sta  PTR2                       ; 3D2F  85 FD
        bcc  L3D35                      ; 3D31  90 02
        inc  PTR2H                      ; 3D33  E6 FE

L3D35:
        ldy  #$00                       ; 3D35  A0 00

L3D37:
        lda  (PTR2),y                   ; 3D37  B1 FD
        sta  a:TMP2A,y                  ; 3D39  99 2A 00
        iny                             ; 3D3C  C8
        cpy  #$01                       ; 3D3D  C0 01
        bne  L3D37                      ; 3D3F  D0 F6
        inc  PTR2                       ; 3D41  E6 FD
        bne  L3D47                      ; 3D43  D0 02
        inc  PTR2H                      ; 3D45  E6 FE

L3D47:
        lda  PTR2                       ; 3D47  A5 FD
        sta  PTR1                       ; 3D49  85 FB
        lda  PTR2H                      ; 3D4B  A5 FE
        sta  PTR1H                      ; 3D4D  85 FC
        lda  #$03                       ; 3D4F  A9 03
        cmp  RESULT                     ; 3D51  C5 28
        beq  L3D69                      ; 3D53  F0 14
        bcs  L3D59                      ; 3D55  B0 02
        bcc  L3D59                      ; 3D57  90 00

L3D59:
        lda  #$A4                       ; 3D59  A9 A4
        cmp  RESULT                     ; 3D5B  C5 28
        beq  L3D63                      ; 3D5D  F0 04
        bcs  L3D66                      ; 3D5F  B0 05
        bcc  L3D63                      ; 3D61  90 00

L3D63:
        jmp  L3E5A                      ; 3D63  4C 5A 3E

L3D66:
        jmp  L3DF9                      ; 3D66  4C F9 3D

L3D69:
        lda  #$02                       ; 3D69  A9 02
        cmp  TK_LIT_FLAG                ; 3D6B  CD 3D 20
        beq  L3D74                      ; 3D6E  F0 04
        bcs  L3D8A                      ; 3D70  B0 18
        bcc  L3D74                      ; 3D72  90 00

L3D74:
        lda  D3B94                      ; 3D74  AD 94 3B
        sta  PTR2                       ; 3D77  85 FD
        lda  D3B94+1                    ; 3D79  AD 95 3B
        sta  PTR2H                      ; 3D7C  85 FE
        ldy  #$00                       ; 3D7E  A0 00

L3D80:
        lda  K_MINUS,y                  ; 3D80  B9 97 0F
        sta  (PTR2),y                   ; 3D83  91 FD
        iny                             ; 3D85  C8
        cpy  #$01                       ; 3D86  C0 01
        bne  L3D80                      ; 3D88  D0 F6

L3D8A:
        jsr  L41BD                      ; 3D8A  20 BD 41
        lda  D3B8C                      ; 3D8D  AD 8C 3B
        sta  PTR2                       ; 3D90  85 FD
        lda  D3B8D                      ; 3D92  AD 8D 3B
        sta  PTR2H                      ; 3D95  85 FE
        dec  TMP2A                      ; 3D97  C6 2A
        ldy  #$00                       ; 3D99  A0 00

L3D9B:
        lda  (PTR1),y                   ; 3D9B  B1 FB
        sta  (PTR2),y                   ; 3D9D  91 FD
        iny                             ; 3D9F  C8
        cpy  #$01                       ; 3DA0  C0 01
        bne  L3D9B                      ; 3DA2  D0 F7

L3DA4:
        inc  PTR1                       ; 3DA4  E6 FB
        bne  L3DAA                      ; 3DA6  D0 02
        inc  PTR1H                      ; 3DA8  E6 FC

L3DAA:
        inc  PTR2                       ; 3DAA  E6 FD
        bne  L3DB0                      ; 3DAC  D0 02
        inc  PTR2H                      ; 3DAE  E6 FE

L3DB0:
        ldy  #$00                       ; 3DB0  A0 00

L3DB2:
        lda  (PTR1),y                   ; 3DB2  B1 FB
        sta  (PTR2),y                   ; 3DB4  91 FD
        iny                             ; 3DB6  C8
        cpy  #$01                       ; 3DB7  C0 01
        bne  L3DB2                      ; 3DB9  D0 F7
        dec  TMP2A                      ; 3DBB  C6 2A
        bne  L3DD0                      ; 3DBD  D0 11
        inc  PTR2                       ; 3DBF  E6 FD
        bne  L3DC5                      ; 3DC1  D0 02
        inc  PTR2H                      ; 3DC3  E6 FE

L3DC5:
        lda  PTR2                       ; 3DC5  A5 FD
        sta  D3B8C                      ; 3DC7  8D 8C 3B
        lda  PTR2H                      ; 3DCA  A5 FE
        sta  D3B8D                      ; 3DCC  8D 8D 3B
        rts                             ; 3DCF  60

L3DD0:
        ldy  #$00                       ; 3DD0  A0 00

L3DD2:
        lda  K_QUOTE,y                  ; 3DD2  B9 9E 0F
        cmp  (PTR1),y                   ; 3DD5  D1 FB
        beq  L3DDD                      ; 3DD7  F0 04
        bcs  L3DA4                      ; 3DD9  B0 C9
        bcc  L3DA4                      ; 3DDB  90 C7

L3DDD:
        iny                             ; 3DDD  C8
        cpy  #$01                       ; 3DDE  C0 01
        bne  L3DD2                      ; 3DE0  D0 F0
        beq  L3DE4                      ; 3DE2  F0 00

L3DE4:
        inc  PTR2                       ; 3DE4  E6 FD
        bne  L3DEA                      ; 3DE6  D0 02
        inc  PTR2H                      ; 3DE8  E6 FE

L3DEA:
        ldy  #$00                       ; 3DEA  A0 00

L3DEC:
        lda  K_QUOTE,y                  ; 3DEC  B9 9E 0F
        sta  (PTR2),y                   ; 3DEF  91 FD
        iny                             ; 3DF1  C8
        cpy  #$01                       ; 3DF2  C0 01
        bne  L3DEC                      ; 3DF4  D0 F6
        jmp  L3DA4                      ; 3DF6  4C A4 3D

L3DF9:
        lda  #$13                       ; 3DF9  A9 13
        cmp  RESULT                     ; 3DFB  C5 28
        beq  L3E36                      ; 3DFD  F0 37
        bcs  L3E03                      ; 3DFF  B0 02
        bcc  L3E03                      ; 3E01  90 00

L3E03:
        lda  D3B89                      ; 3E03  AD 89 3B
        cmp  K_LPAREN                   ; 3E06  CD 9A 0F
        beq  L3E12                      ; 3E09  F0 07
        bcs  L3E0F                      ; 3E0B  B0 02
        bcc  L3E0F                      ; 3E0D  90 00

L3E0F:
        jsr  L41BD                      ; 3E0F  20 BD 41

L3E12:
        lda  D3B8C                      ; 3E12  AD 8C 3B
        sta  PTR2                       ; 3E15  85 FD
        lda  D3B8D                      ; 3E17  AD 8D 3B
        sta  PTR2H                      ; 3E1A  85 FE
        ldy  #$00                       ; 3E1C  A0 00

L3E1E:
        lda  (PTR1),y                   ; 3E1E  B1 FB
        sta  (PTR2),y                   ; 3E20  91 FD
        iny                             ; 3E22  C8
        cpy  TMP2A                      ; 3E23  C4 2A
        bne  L3E1E                      ; 3E25  D0 F7
        clc                             ; 3E27  18
        lda  TMP2A                      ; 3E28  A5 2A
        adc  D3B8C                      ; 3E2A  6D 8C 3B
        sta  D3B8C                      ; 3E2D  8D 8C 3B
        bcc  L3E35                      ; 3E30  90 03
        inc  D3B8D                      ; 3E32  EE 8D 3B

L3E35:
        rts                             ; 3E35  60

L3E36:
        lda  D3B89                      ; 3E36  AD 89 3B
        cmp  K_LPAREN                   ; 3E39  CD 9A 0F
        beq  L3E12                      ; 3E3C  F0 D4
        bcs  L3E42                      ; 3E3E  B0 02
        bcc  L3E42                      ; 3E40  90 00

L3E42:
        lda  D3B89                      ; 3E42  AD 89 3B
        cmp  K_PLUS                     ; 3E45  CD 96 0F
        beq  L3E12                      ; 3E48  F0 C8
        bcs  L3E4E                      ; 3E4A  B0 02
        bcc  L3E4E                      ; 3E4C  90 00

L3E4E:
        lda  D3B89                      ; 3E4E  AD 89 3B
        cmp  K_MINUS                    ; 3E51  CD 97 0F
        beq  L3E12                      ; 3E54  F0 BC
        bcs  L3E0F                      ; 3E56  B0 B7
        bcc  L3E0F                      ; 3E58  90 B5

L3E5A:
        jsr  L41BD                      ; 3E5A  20 BD 41
        lda  D3B8C                      ; 3E5D  AD 8C 3B
        sta  PTR2                       ; 3E60  85 FD
        lda  D3B8D                      ; 3E62  AD 8D 3B
        sta  PTR2H                      ; 3E65  85 FE

L3E67:
        ldy  #$00                       ; 3E67  A0 00

L3E69:
        lda  (PTR1),y                   ; 3E69  B1 FB
        cmp  K_FF,y                     ; 3E6B  D9 A6 0F
        beq  L3E74                      ; 3E6E  F0 04
        bcs  L3E86                      ; 3E70  B0 14
        bcc  L3E86                      ; 3E72  90 12

L3E74:
        iny                             ; 3E74  C8
        cpy  #$01                       ; 3E75  C0 01
        bne  L3E69                      ; 3E77  D0 F0
        beq  L3E7B                      ; 3E79  F0 00

L3E7B:
        lda  PTR2                       ; 3E7B  A5 FD
        sta  D3B8C                      ; 3E7D  8D 8C 3B
        lda  PTR2H                      ; 3E80  A5 FE
        sta  D3B8D                      ; 3E82  8D 8D 3B
        rts                             ; 3E85  60

L3E86:
        ldy  #$00                       ; 3E86  A0 00

L3E88:
        lda  (PTR1),y                   ; 3E88  B1 FB
        sta  a:RESULT,y                 ; 3E8A  99 28 00
        iny                             ; 3E8D  C8
        cpy  #$01                       ; 3E8E  C0 01
        bne  L3E88                      ; 3E90  D0 F6
        ldy  #$00                       ; 3E92  A0 00

L3E94:
        lda  a:RESULT,y                 ; 3E94  B9 28 00
        sta  (PTR2),y                   ; 3E97  91 FD
        iny                             ; 3E99  C8
        cpy  #$01                       ; 3E9A  C0 01
        bne  L3E94                      ; 3E9C  D0 F6
        inc  PTR2                       ; 3E9E  E6 FD
        bne  L3EA4                      ; 3EA0  D0 02
        inc  PTR2H                      ; 3EA2  E6 FE

L3EA4:
        inc  PTR1                       ; 3EA4  E6 FB
        bne  L3EAA                      ; 3EA6  D0 02
        inc  PTR1H                      ; 3EA8  E6 FC

L3EAA:
        lda  RESULT                     ; 3EAA  A5 28
        cmp  K_LPAREN                   ; 3EAC  CD 9A 0F
        beq  L3EB5                      ; 3EAF  F0 04
        bcs  L3E67                      ; 3EB1  B0 B4
        bcc  L3E67                      ; 3EB3  90 B2

L3EB5:
        lda  PTR1                       ; 3EB5  A5 FB
        sta  D3B8E                      ; 3EB7  8D 8E 3B
        lda  PTR1H                      ; 3EBA  A5 FC
        sta  D3B8F                      ; 3EBC  8D 8F 3B
        lda  PTR2                       ; 3EBF  A5 FD
        sta  D3B90                      ; 3EC1  8D 90 3B
        lda  PTR2H                      ; 3EC4  A5 FE
        sta  D3B91                      ; 3EC6  8D 91 3B
        ldy  #$00                       ; 3EC9  A0 00

L3ECB:
        lda  (PTR1),y                   ; 3ECB  B1 FB
        sta  a:PTR2,y                   ; 3ECD  99 FD 00
        iny                             ; 3ED0  C8
        cpy  #$02                       ; 3ED1  C0 02
        bne  L3ECB                      ; 3ED3  D0 F6
        lda  #<D3B81                    ; 3ED5  A9 81
        sta  PTR1                       ; 3ED7  85 FB
        lda  #>D3B81                    ; 3ED9  A9 3B
        sta  PTR1H                      ; 3EDB  85 FC
        jsr  L4213                      ; 3EDD  20 13 42
        lda  D3B8E                      ; 3EE0  AD 8E 3B
        sta  PTR1                       ; 3EE3  85 FB
        lda  D3B8F                      ; 3EE5  AD 8F 3B
        sta  PTR1H                      ; 3EE8  85 FC
        lda  D3B90                      ; 3EEA  AD 90 3B
        sta  PTR2                       ; 3EED  85 FD
        lda  D3B91                      ; 3EEF  AD 91 3B
        sta  PTR2H                      ; 3EF2  85 FE
        lda  #$30                       ; 3EF4  A9 30
        cmp  D3B82                      ; 3EF6  CD 82 3B
        beq  L3F19                      ; 3EF9  F0 1E
        bcs  L3EFF                      ; 3EFB  B0 02
        bcc  L3EFF                      ; 3EFD  90 00

L3EFF:
        ldy  #$00                       ; 3EFF  A0 00

L3F01:
        lda  D3B82,y                    ; 3F01  B9 82 3B
        sta  (PTR2),y                   ; 3F04  91 FD
        iny                             ; 3F06  C8
        cpy  #$04                       ; 3F07  C0 04
        bne  L3F01                      ; 3F09  D0 F6
        clc                             ; 3F0B  18
        lda  #$04                       ; 3F0C  A9 04
        adc  PTR2                       ; 3F0E  65 FD
        sta  PTR2                       ; 3F10  85 FD
        bcc  L3F16                      ; 3F12  90 02
        inc  PTR2H                      ; 3F14  E6 FE

L3F16:
        jmp  L3F75                      ; 3F16  4C 75 3F

L3F19:
        lda  #$30                       ; 3F19  A9 30
        cmp  D3B83                      ; 3F1B  CD 83 3B
        beq  L3F3E                      ; 3F1E  F0 1E
        bcs  L3F24                      ; 3F20  B0 02
        bcc  L3F24                      ; 3F22  90 00

L3F24:
        ldy  #$00                       ; 3F24  A0 00

L3F26:
        lda  D3B83,y                    ; 3F26  B9 83 3B
        sta  (PTR2),y                   ; 3F29  91 FD
        iny                             ; 3F2B  C8
        cpy  #$03                       ; 3F2C  C0 03
        bne  L3F26                      ; 3F2E  D0 F6
        clc                             ; 3F30  18
        lda  #$03                       ; 3F31  A9 03
        adc  PTR2                       ; 3F33  65 FD
        sta  PTR2                       ; 3F35  85 FD
        bcc  L3F3B                      ; 3F37  90 02
        inc  PTR2H                      ; 3F39  E6 FE

L3F3B:
        jmp  L3F75                      ; 3F3B  4C 75 3F

L3F3E:
        lda  #$30                       ; 3F3E  A9 30
        cmp  D3B84                      ; 3F40  CD 84 3B
        beq  L3F63                      ; 3F43  F0 1E
        bcs  L3F49                      ; 3F45  B0 02
        bcc  L3F49                      ; 3F47  90 00

L3F49:
        ldy  #$00                       ; 3F49  A0 00

L3F4B:
        lda  D3B84,y                    ; 3F4B  B9 84 3B
        sta  (PTR2),y                   ; 3F4E  91 FD
        iny                             ; 3F50  C8
        cpy  #$02                       ; 3F51  C0 02
        bne  L3F4B                      ; 3F53  D0 F6
        clc                             ; 3F55  18
        lda  #$02                       ; 3F56  A9 02
        adc  PTR2                       ; 3F58  65 FD
        sta  PTR2                       ; 3F5A  85 FD
        bcc  L3F60                      ; 3F5C  90 02
        inc  PTR2H                      ; 3F5E  E6 FE

L3F60:
        jmp  L3F75                      ; 3F60  4C 75 3F

L3F63:
        ldy  #$00                       ; 3F63  A0 00

L3F65:
        lda  D3B85,y                    ; 3F65  B9 85 3B
        sta  (PTR2),y                   ; 3F68  91 FD
        iny                             ; 3F6A  C8
        cpy  #$01                       ; 3F6B  C0 01
        bne  L3F65                      ; 3F6D  D0 F6
        inc  PTR2                       ; 3F6F  E6 FD
        bne  L3F75                      ; 3F71  D0 02
        inc  PTR2H                      ; 3F73  E6 FE

L3F75:
        ldy  #$00                       ; 3F75  A0 00

L3F77:
        lda  K_RPAREN,y                 ; 3F77  B9 9B 0F
        sta  (PTR2),y                   ; 3F7A  91 FD
        iny                             ; 3F7C  C8
        cpy  #$01                       ; 3F7D  C0 01
        bne  L3F77                      ; 3F7F  D0 F6
        inc  PTR2                       ; 3F81  E6 FD
        bne  L3F87                      ; 3F83  D0 02
        inc  PTR2H                      ; 3F85  E6 FE

L3F87:
        clc                             ; 3F87  18
        lda  #$02                       ; 3F88  A9 02
        adc  PTR1                       ; 3F8A  65 FB
        sta  PTR1                       ; 3F8C  85 FB
        bcc  L3F92                      ; 3F8E  90 02
        inc  PTR1H                      ; 3F90  E6 FC

L3F92:
        jmp  L3E67                      ; 3F92  4C 67 3E

L3F95:
        jsr  L3FE5                      ; 3F95  20 E5 3F

L3F98:
        lda  #$08                       ; 3F98  A9 08
        cmp  RESULT                     ; 3F9A  C5 28
        beq  L3FA5                      ; 3F9C  F0 07
        bcs  L3FA2                      ; 3F9E  B0 02
        bcc  L3FA5                      ; 3FA0  90 03

L3FA2:
        jmp  L3C71                      ; 3FA2  4C 71 3C

L3FA5:
        lda  #$0A                       ; 3FA5  A9 0A
        cmp  RESULT                     ; 3FA7  C5 28
        beq  L3FCD                      ; 3FA9  F0 22
        bcs  L3FAF                      ; 3FAB  B0 02
        bcc  L3FAF                      ; 3FAD  90 00

L3FAF:
        lda  #$11                       ; 3FAF  A9 11
        cmp  RESULT                     ; 3FB1  C5 28
        beq  L3FD3                      ; 3FB3  F0 1E
        bcs  L3FB9                      ; 3FB5  B0 02
        bcc  L3FB9                      ; 3FB7  90 00

L3FB9:
        lda  RESULT                     ; 3FB9  A5 28
        sta  TMP29                      ; 3FBB  85 29
        lda  #$F0                       ; 3FBD  A9 F0
        and  TMP29                      ; 3FBF  25 29
        sta  TMP29                      ; 3FC1  85 29
        lda  #$D0                       ; 3FC3  A9 D0
        cmp  TMP29                      ; 3FC5  C5 29
        beq  L3FD9                      ; 3FC7  F0 10
        bcs  L3FDF                      ; 3FC9  B0 14
        bcc  L3FDF                      ; 3FCB  90 12

L3FCD:
        jsr  L3CF6                      ; 3FCD  20 F6 3C
        jmp  L3F95                      ; 3FD0  4C 95 3F

L3FD3:
        jsr  L41EC                      ; 3FD3  20 EC 41
        jmp  L3F95                      ; 3FD6  4C 95 3F

L3FD9:
        jsr  L3CE1                      ; 3FD9  20 E1 3C
        jmp  L3F95                      ; 3FDC  4C 95 3F

L3FDF:
        jsr  L40A1                      ; 3FDF  20 A1 40
        jmp  L3F95                      ; 3FE2  4C 95 3F

L3FE5:
        lda  D3B86                      ; 3FE5  AD 86 3B
        sta  D3B89                      ; 3FE8  8D 89 3B
        lda  D3B8A                      ; 3FEB  AD 8A 3B
        sta  PTR1                       ; 3FEE  85 FB
        lda  D3B8B                      ; 3FF0  AD 8B 3B
        sta  PTR1H                      ; 3FF3  85 FC
        ldy  #$00                       ; 3FF5  A0 00

L3FF7:
        lda  (PTR1),y                   ; 3FF7  B1 FB
        sta  D3B86,y                    ; 3FF9  99 86 3B
        iny                             ; 3FFC  C8
        cpy  #$03                       ; 3FFD  C0 03
        bne  L3FF7                      ; 3FFF  D0 F6
        lda  D3B86                      ; 4001  AD 86 3B
        sta  RESULT                     ; 4004  85 28
        lda  #$0A                       ; 4006  A9 0A
        cmp  RESULT                     ; 4008  C5 28
        beq  L4010                      ; 400A  F0 04
        bcs  L401E                      ; 400C  B0 10
        bcc  L401E                      ; 400E  90 0E

L4010:
        clc                             ; 4010  18
        lda  #$03                       ; 4011  A9 03
        adc  PTR1                       ; 4013  65 FB
        sta  PTR1                       ; 4015  85 FB
        bcc  L401B                      ; 4017  90 02
        inc  PTR1H                      ; 4019  E6 FC

L401B:
        jmp  L4074                      ; 401B  4C 74 40

L401E:
        lda  RW_GO                      ; 401E  AD FA 1C
        cmp  RESULT                     ; 4021  C5 28
        beq  L4010                      ; 4023  F0 EB
        bcs  L4029                      ; 4025  B0 02
        bcc  L4029                      ; 4027  90 00

L4029:
        lda  RW_IF                      ; 4029  AD 4D 1D
        cmp  RESULT                     ; 402C  C5 28
        beq  DT_SKIP_SLOT               ; 402E  F0 30
        bcs  L4034                      ; 4030  B0 02
        bcc  L4034                      ; 4032  90 00

L4034:
        lda  RW_ELSE                    ; 4034  AD 92 1C
        cmp  RESULT                     ; 4037  C5 28
        beq  DT_SKIP_SLOT               ; 4039  F0 25
        bcs  L403F                      ; 403B  B0 02
        bcc  L403F                      ; 403D  90 00

L403F:
        lda  RW_ERROR                   ; 403F  AD B1 1C
        cmp  RESULT                     ; 4042  C5 28
        beq  DT_SKIP_SLOT               ; 4044  F0 1A
        bcs  L404A                      ; 4046  B0 02
        bcc  L404A                      ; 4048  90 00

L404A:
        lda  RW_END                     ; 404A  AD 98 1C
        cmp  RESULT                     ; 404D  C5 28
        beq  DT_SKIP_SLOT               ; 404F  F0 0F
        bcs  L4055                      ; 4051  B0 02
        bcc  L4055                      ; 4053  90 00

L4055:
        lda  RW_INVALID                 ; 4055  AD 8A 1D
        cmp  RESULT                     ; 4058  C5 28
        beq  DT_SKIP_SLOT               ; 405A  F0 04
        bcs  DT_SKIP_ONE                ; 405C  B0 10
        bcc  DT_SKIP_ONE                ; 405E  90 0E

DT_SKIP_SLOT:
        clc                             ; 4060  18
        lda  #$05                       ; 4061  A9 05
        adc  PTR1                       ; 4063  65 FB
        sta  PTR1                       ; 4065  85 FB
        bcc  L406B                      ; 4067  90 02
        inc  PTR1H                      ; 4069  E6 FC

L406B:
        jmp  L4074                      ; 406B  4C 74 40

DT_SKIP_ONE:
        inc  PTR1                       ; 406E  E6 FB
        bne  L4074                      ; 4070  D0 02
        inc  PTR1H                      ; 4072  E6 FC

L4074:
        lda  PTR1                       ; 4074  A5 FB
        sta  D3B8A                      ; 4076  8D 8A 3B
        lda  PTR1H                      ; 4079  A5 FC
        sta  D3B8B                      ; 407B  8D 8B 3B
        rts                             ; 407E  60

L407F:
        lda  RESULT                     ; 407F  A5 28
        sta  TMP2A                      ; 4081  85 2A
        lda  #$E0                       ; 4083  A9 E0
        and  TMP2A                      ; 4085  25 2A
        sta  TMP2A                      ; 4087  85 2A
        lda  #$E0                       ; 4089  A9 E0
        cmp  TMP2A                      ; 408B  C5 2A
        beq  L409A                      ; 408D  F0 0B
        bcs  L4093                      ; 408F  B0 02
        bcc  L4093                      ; 4091  90 00

L4093:
        jsr  L4195                      ; 4093  20 95 41
        jsr  L40A1                      ; 4096  20 A1 40
        rts                             ; 4099  60

L409A:
        jsr  L40A1                      ; 409A  20 A1 40
        jsr  L416B                      ; 409D  20 6B 41
        rts                             ; 40A0  60

L40A1:
        lda  #<RESERVED_WORDS           ; 40A1  A9 8D
        sta  PTR1                       ; 40A3  85 FB
        lda  #>RESERVED_WORDS           ; 40A5  A9 1B
        sta  PTR1H                      ; 40A7  85 FC

L40A9:
        ldy  #$00                       ; 40A9  A0 00

L40AB:
        lda  RW_TABLE_END,y             ; 40AB  B9 59 1F
        cmp  (PTR1),y                   ; 40AE  D1 FB
        beq  L40B6                      ; 40B0  F0 04
        bcs  L4101                      ; 40B2  B0 4D
        bcc  L4101                      ; 40B4  90 4B

L40B6:
        iny                             ; 40B6  C8
        cpy  #$01                       ; 40B7  C0 01
        bne  L40AB                      ; 40B9  D0 F0
        beq  L40BD                      ; 40BB  F0 00

L40BD:
        lda  K_PLUS                     ; 40BD  AD 96 0F
        cmp  RESULT                     ; 40C0  C5 28
        beq  L40D3                      ; 40C2  F0 0F
        bcs  L40C8                      ; 40C4  B0 02
        bcc  L40C8                      ; 40C6  90 00

L40C8:
        lda  K_MINUS                    ; 40C8  AD 97 0F
        cmp  RESULT                     ; 40CB  C5 28
        beq  L40D3                      ; 40CD  F0 04
        bcs  L40E2                      ; 40CF  B0 11
        bcc  L40E2                      ; 40D1  90 0F

L40D3:
        lda  D3B89                      ; 40D3  AD 89 3B
        cmp  K_LPAREN                   ; 40D6  CD 9A 0F
        beq  L40E2                      ; 40D9  F0 07
        bcs  L40DF                      ; 40DB  B0 02
        bcc  L40DF                      ; 40DD  90 00

L40DF:
        jsr  L41BD                      ; 40DF  20 BD 41

L40E2:
        lda  D3B8C                      ; 40E2  AD 8C 3B
        sta  PTR2                       ; 40E5  85 FD
        lda  D3B8D                      ; 40E7  AD 8D 3B
        sta  PTR2H                      ; 40EA  85 FE
        ldy  #$00                       ; 40EC  A0 00

L40EE:
        lda  a:RESULT,y                 ; 40EE  B9 28 00
        sta  (PTR2),y                   ; 40F1  91 FD
        iny                             ; 40F3  C8
        cpy  #$01                       ; 40F4  C0 01
        bne  L40EE                      ; 40F6  D0 F6
        inc  PTR2                       ; 40F8  E6 FD
        bne  L40FE                      ; 40FA  D0 02
        inc  PTR2H                      ; 40FC  E6 FE

L40FE:
        jmp  L4160                      ; 40FE  4C 60 41

L4101:
        ldy  #$00                       ; 4101  A0 00

L4103:
        lda  (PTR1),y                   ; 4103  B1 FB
        sta  a:TMP29,y                  ; 4105  99 29 00
        iny                             ; 4108  C8
        cpy  #$01                       ; 4109  C0 01
        bne  L4103                      ; 410B  D0 F6
        inc  PTR1                       ; 410D  E6 FB
        bne  L4113                      ; 410F  D0 02
        inc  PTR1H                      ; 4111  E6 FC

L4113:
        ldy  #$00                       ; 4113  A0 00

L4115:
        lda  a:RESULT,y                 ; 4115  B9 28 00
        cmp  (PTR1),y                   ; 4118  D1 FB
        beq  L4120                      ; 411A  F0 04
        bcs  L4127                      ; 411C  B0 09
        bcc  L4127                      ; 411E  90 07

L4120:
        iny                             ; 4120  C8
        cpy  #$01                       ; 4121  C0 01
        bne  L4115                      ; 4123  D0 F0
        beq  L4137                      ; 4125  F0 10

L4127:
        inc  TMP29                      ; 4127  E6 29
        clc                             ; 4129  18
        lda  TMP29                      ; 412A  A5 29
        adc  PTR1                       ; 412C  65 FB
        sta  PTR1                       ; 412E  85 FB
        bcc  L4134                      ; 4130  90 02
        inc  PTR1H                      ; 4132  E6 FC

L4134:
        jmp  L40A9                      ; 4134  4C A9 40

L4137:
        inc  PTR1                       ; 4137  E6 FB
        bne  L413D                      ; 4139  D0 02
        inc  PTR1H                      ; 413B  E6 FC

L413D:
        jsr  L41BD                      ; 413D  20 BD 41
        lda  D3B8C                      ; 4140  AD 8C 3B
        sta  PTR2                       ; 4143  85 FD
        lda  D3B8D                      ; 4145  AD 8D 3B
        sta  PTR2H                      ; 4148  85 FE
        ldy  #$00                       ; 414A  A0 00

L414C:
        lda  (PTR1),y                   ; 414C  B1 FB
        sta  (PTR2),y                   ; 414E  91 FD
        iny                             ; 4150  C8
        cpy  TMP29                      ; 4151  C4 29
        bne  L414C                      ; 4153  D0 F7
        clc                             ; 4155  18
        lda  TMP29                      ; 4156  A5 29
        adc  PTR2                       ; 4158  65 FD
        sta  PTR2                       ; 415A  85 FD
        bcc  L4160                      ; 415C  90 02
        inc  PTR2H                      ; 415E  E6 FE

L4160:
        lda  PTR2                       ; 4160  A5 FD
        sta  D3B8C                      ; 4162  8D 8C 3B
        lda  PTR2H                      ; 4165  A5 FE
        sta  D3B8D                      ; 4167  8D 8D 3B
        rts                             ; 416A  60

L416B:
        lda  D3B8A                      ; 416B  AD 8A 3B
        sta  PTR1                       ; 416E  85 FB
        lda  D3B8B                      ; 4170  AD 8B 3B
        sta  PTR1H                      ; 4173  85 FC
        ldy  #$00                       ; 4175  A0 00

L4177:
        lda  (PTR1),y                   ; 4177  B1 FB
        sta  a:RESULT,y                 ; 4179  99 28 00
        iny                             ; 417C  C8
        cpy  #$01                       ; 417D  C0 01
        bne  L4177                      ; 417F  D0 F6
        lda  RESULT                     ; 4181  A5 28
        sta  TMP29                      ; 4183  85 29
        lda  #$F0                       ; 4185  A9 F0
        and  TMP29                      ; 4187  25 29
        sta  TMP29                      ; 4189  85 29
        lda  #$D0                       ; 418B  A9 D0
        cmp  TMP29                      ; 418D  C5 29
        beq  L41BC                      ; 418F  F0 2B
        bcs  L4195                      ; 4191  B0 02
        bcc  L4195                      ; 4193  90 00

L4195:
        lda  D3B92+1                    ; 4195  AD 93 3B
        cmp  D3B8D                      ; 4198  CD 8D 3B
        beq  L41A1                      ; 419B  F0 04
        bcs  L41AD                      ; 419D  B0 0E
        bcc  L41BC                      ; 419F  90 1B

L41A1:
        lda  D3B92                      ; 41A1  AD 92 3B
        cmp  D3B8C                      ; 41A4  CD 8C 3B
        beq  L41B9                      ; 41A7  F0 10
        bcs  L41AD                      ; 41A9  B0 02
        bcc  L41BC                      ; 41AB  90 0F

L41AD:
        lda  D3B92                      ; 41AD  AD 92 3B
        sta  D3B8C                      ; 41B0  8D 8C 3B
        lda  D3B92+1                    ; 41B3  AD 93 3B
        sta  D3B8D                      ; 41B6  8D 8D 3B

L41B9:
        jsr  L41BD                      ; 41B9  20 BD 41

L41BC:
        rts                             ; 41BC  60

L41BD:
        lda  D3B8C                      ; 41BD  AD 8C 3B
        sta  PTR2                       ; 41C0  85 FD
        lda  D3B8D                      ; 41C2  AD 8D 3B
        sta  PTR2H                      ; 41C5  85 FE
        lda  PTR2                       ; 41C7  A5 FD
        bne  L41CD                      ; 41C9  D0 02
        dec  PTR2H                      ; 41CB  C6 FE

L41CD:
        dec  PTR2                       ; 41CD  C6 FD
        ldy  #$00                       ; 41CF  A0 00

L41D1:
        lda  K_SPACE,y                  ; 41D1  B9 92 0F
        cmp  (PTR2),y                   ; 41D4  D1 FD
        beq  L41DC                      ; 41D6  F0 04
        bcs  L41E3                      ; 41D8  B0 09
        bcc  L41E3                      ; 41DA  90 07

L41DC:
        iny                             ; 41DC  C8
        cpy  #$01                       ; 41DD  C0 01
        bne  L41D1                      ; 41DF  D0 F0
        beq  L41EB                      ; 41E1  F0 08

L41E3:
        inc  D3B8C                      ; 41E3  EE 8C 3B
        bne  L41EB                      ; 41E6  D0 03
        inc  D3B8D                      ; 41E8  EE 8D 3B

L41EB:
        rts                             ; 41EB  60

L41EC:
        lda  D3B8C                      ; 41EC  AD 8C 3B
        sta  PTR2                       ; 41EF  85 FD
        lda  D3B8D                      ; 41F1  AD 8D 3B
        sta  PTR2H                      ; 41F4  85 FE
        ldy  #$00                       ; 41F6  A0 00

L41F8:
        lda  K_PERIOD,y                 ; 41F8  B9 9C 0F
        sta  (PTR2),y                   ; 41FB  91 FD
        iny                             ; 41FD  C8
        cpy  #$01                       ; 41FE  C0 01
        bne  L41F8                      ; 4200  D0 F6
        inc  PTR2                       ; 4202  E6 FD
        bne  L4208                      ; 4204  D0 02
        inc  PTR2H                      ; 4206  E6 FE

L4208:
        lda  PTR2                       ; 4208  A5 FD
        sta  D3B8C                      ; 420A  8D 8C 3B
        lda  PTR2H                      ; 420D  A5 FE
        sta  D3B8D                      ; 420F  8D 8D 3B
        rts                             ; 4212  60

L4213:
        ldy  #$00                       ; 4213  A0 00
        lda  #$30                       ; 4215  A9 30

L4217:
        sta  (PTR1),y                   ; 4217  91 FB
        iny                             ; 4219  C8
        cpy  #$05                       ; 421A  C0 05
        bne  L4217                      ; 421C  D0 F9
        lda  PTR2H                      ; 421E  A5 FE
        beq  L429A                      ; 4220  F0 78
        asl  PTR2H                      ; 4222  06 FE
        bcc  L4231                      ; 4224  90 0B
        lda  #<D432F                    ; 4226  A9 2F
        sta  W62                        ; 4228  85 62
        lda  #>D432F                    ; 422A  A9 43
        sta  W63                        ; 422C  85 63
        jsr  L4317                      ; 422E  20 17 43

L4231:
        asl  PTR2H                      ; 4231  06 FE
        bcc  L4240                      ; 4233  90 0B
        lda  #<D4334                    ; 4235  A9 34
        sta  W62                        ; 4237  85 62
        lda  #>D4334                    ; 4239  A9 43
        sta  W63                        ; 423B  85 63
        jsr  L4317                      ; 423D  20 17 43

L4240:
        asl  PTR2H                      ; 4240  06 FE
        bcc  L424F                      ; 4242  90 0B
        lda  #<D4339                    ; 4244  A9 39
        sta  W62                        ; 4246  85 62
        lda  #>D4339                    ; 4248  A9 43
        sta  W63                        ; 424A  85 63
        jsr  L4317                      ; 424C  20 17 43

L424F:
        asl  PTR2H                      ; 424F  06 FE
        bcc  L425E                      ; 4251  90 0B
        lda  #<D433E                    ; 4253  A9 3E
        sta  W62                        ; 4255  85 62
        lda  #>D433E                    ; 4257  A9 43
        sta  W63                        ; 4259  85 63
        jsr  L4317                      ; 425B  20 17 43

L425E:
        asl  PTR2H                      ; 425E  06 FE
        bcc  L426D                      ; 4260  90 0B
        lda  #<D4343                    ; 4262  A9 43
        sta  W62                        ; 4264  85 62
        lda  #>D4343                    ; 4266  A9 43
        sta  W63                        ; 4268  85 63
        jsr  L4317                      ; 426A  20 17 43

L426D:
        asl  PTR2H                      ; 426D  06 FE
        bcc  L427C                      ; 426F  90 0B
        lda  #<D4348                    ; 4271  A9 48
        sta  W62                        ; 4273  85 62
        lda  #>D4348                    ; 4275  A9 43
        sta  W63                        ; 4277  85 63
        jsr  L4317                      ; 4279  20 17 43

L427C:
        asl  PTR2H                      ; 427C  06 FE
        bcc  L428B                      ; 427E  90 0B
        lda  #<D434D                    ; 4280  A9 4D
        sta  W62                        ; 4282  85 62
        lda  #>D434D                    ; 4284  A9 43
        sta  W63                        ; 4286  85 63
        jsr  L4317                      ; 4288  20 17 43

L428B:
        asl  PTR2H                      ; 428B  06 FE
        bcc  L429A                      ; 428D  90 0B
        lda  #<D4352                    ; 428F  A9 52
        sta  W62                        ; 4291  85 62
        lda  #>D4352                    ; 4293  A9 43
        sta  W63                        ; 4295  85 63
        jsr  L4317                      ; 4297  20 17 43

L429A:
        lda  PTR2                       ; 429A  A5 FD
        beq  L4316                      ; 429C  F0 78
        asl  PTR2                       ; 429E  06 FD
        bcc  L42AD                      ; 42A0  90 0B
        lda  #<D4357                    ; 42A2  A9 57
        sta  W62                        ; 42A4  85 62
        lda  #>D4357                    ; 42A6  A9 43
        sta  W63                        ; 42A8  85 63
        jsr  L4317                      ; 42AA  20 17 43

L42AD:
        asl  PTR2                       ; 42AD  06 FD
        bcc  L42BC                      ; 42AF  90 0B
        lda  #<D435C                    ; 42B1  A9 5C
        sta  W62                        ; 42B3  85 62
        lda  #>D435C                    ; 42B5  A9 43
        sta  W63                        ; 42B7  85 63
        jsr  L4317                      ; 42B9  20 17 43

L42BC:
        asl  PTR2                       ; 42BC  06 FD
        bcc  L42CB                      ; 42BE  90 0B
        lda  #<D4361                    ; 42C0  A9 61
        sta  W62                        ; 42C2  85 62
        lda  #>D4361                    ; 42C4  A9 43
        sta  W63                        ; 42C6  85 63
        jsr  L4317                      ; 42C8  20 17 43

L42CB:
        asl  PTR2                       ; 42CB  06 FD
        bcc  L42DA                      ; 42CD  90 0B
        lda  #<D4366                    ; 42CF  A9 66
        sta  W62                        ; 42D1  85 62
        lda  #>D4366                    ; 42D3  A9 43
        sta  W63                        ; 42D5  85 63
        jsr  L4317                      ; 42D7  20 17 43

L42DA:
        asl  PTR2                       ; 42DA  06 FD
        bcc  L42E9                      ; 42DC  90 0B
        lda  #<D436B                    ; 42DE  A9 6B
        sta  W62                        ; 42E0  85 62
        lda  #>D436B                    ; 42E2  A9 43
        sta  W63                        ; 42E4  85 63
        jsr  L4317                      ; 42E6  20 17 43

L42E9:
        asl  PTR2                       ; 42E9  06 FD
        bcc  L42F8                      ; 42EB  90 0B
        lda  #<D4370                    ; 42ED  A9 70
        sta  W62                        ; 42EF  85 62
        lda  #>D4370                    ; 42F1  A9 43
        sta  W63                        ; 42F3  85 63
        jsr  L4317                      ; 42F5  20 17 43

L42F8:
        asl  PTR2                       ; 42F8  06 FD
        bcc  L4307                      ; 42FA  90 0B
        lda  #<D4375                    ; 42FC  A9 75
        sta  W62                        ; 42FE  85 62
        lda  #>D4375                    ; 4300  A9 43
        sta  W63                        ; 4302  85 63
        jsr  L4317                      ; 4304  20 17 43

L4307:
        asl  PTR2                       ; 4307  06 FD
        bcc  L4316                      ; 4309  90 0B
        lda  #<D437A                    ; 430B  A9 7A
        sta  W62                        ; 430D  85 62
        lda  #>D437A                    ; 430F  A9 43
        sta  W63                        ; 4311  85 63
        jsr  L4317                      ; 4313  20 17 43

L4316:
        rts                             ; 4316  60

L4317:
        ldy  #$05                       ; 4317  A0 05
        ldx  #$05                       ; 4319  A2 05
        sed                             ; 431B  F8
        clc                             ; 431C  18

L431D:
        dey                             ; 431D  88
        lda  (W62),y                    ; 431E  B1 62
        eor  #$50                       ; 4320  49 50
        adc  (PTR1),y                   ; 4322  71 FB
        and  #$0F                       ; 4324  29 0F
        ora  #$30                       ; 4326  09 30
        sta  (PTR1),y                   ; 4328  91 FB
        dex                             ; 432A  CA
        bne  L431D                      ; 432B  D0 F0
        cld                             ; 432D  D8
        rts                             ; 432E  60
D432F:
        .byte "32768"                   ; 432F
D4334:
        .byte "16384"                   ; 4334
D4339:
        .byte "08192"                   ; 4339
D433E:
        .byte "04096"                   ; 433E
D4343:
        .byte "02048"                   ; 4343
D4348:
        .byte "01024"                   ; 4348
D434D:
        .byte "00512"                   ; 434D
D4352:
        .byte "00256"                   ; 4352
D4357:
        .byte "00128"                   ; 4357
D435C:
        .byte "00064"                   ; 435C
D4361:
        .byte "00032"                   ; 4361
D4366:
        .byte "00016"                   ; 4366
D436B:
        .byte "00008"                   ; 436B
D4370:
        .byte "00004"                   ; 4370
D4375:
        .byte "00002"                   ; 4375
D437A:
        .byte "00001"                   ; 437A

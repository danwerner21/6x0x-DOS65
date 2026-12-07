; ----------------------------------------------------------------------
; CORD.prg
; load address $20D8, length $43BD
; ----------------------------------------------------------------------

        .setcpu "6502"

RESULT              = $28
TMP29               = $29
TMP2A               = $2A
W62                 = $62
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
MUL16               = $0AA6
IO_ERR_A            = $0B44
IO_ERR_ST           = $0B46
DOS_STATUS_TXT      = $0B47
IO_OPEN             = $0BBB
IO_READ             = $0C12
IO_WRITE            = $0C6D
IO_CLOSE            = $0D0F
IO_GETKEY           = $0D7A
DEBUG_MODE          = $0EB0
FCB_KBD             = $0EB5
INBUF               = $0ED9
OUTBUF              = $0F2A
NUMBUF              = $0F7B
LINE_LEN_HI         = $0F8E
K_EQUAL             = $0F91
K_SPACE             = $0F92
K_SLASH             = $0F93
K_STAR              = $0F94
K_PLUS              = $0F96
K_MINUS             = $0F97
K_LPAREN            = $0F9A
K_RPAREN            = $0F9B
K_PERIOD            = $0F9C
K_QUOTE             = $0F9E
K_W                 = $0F9F
K_R                 = $0FA0
K_ZERO              = $0FA2
K_FIVE              = $0FA3
K_NINE              = $0FA4
K_CR                = $0FA5
K_FF                = $0FA6
K_COMMA             = $0FA7
K_01                = $0FAE
MSG_END_PROG        = $105E
MSG_START_DEBUG     = $1097
MSG_START_PROG      = $10A5
MSG_START_RUN       = $10B0
MSG_START_EDIT      = $10C1
MSG_MEM_EXCEEDED    = $10D4
MSG_RETURN_ABORT    = $1122
PARSE_QUOTED        = $1258
WORK_1698           = $1698
LINE_HDR            = $169D
LINE_NUM            = $169E
LINE_LINK           = $16A1
K_WORD_0            = $170F
K_WORD_1            = $1711
K_WORD_9999         = $1713
IO_RESET            = $171E
MAIN_MENU           = $17A4
MENU_PROMPT         = $17B2
KEY_LOOKUP          = $17E9
KEY_NOT_FOUND       = $1858
SEQ_FCB             = $19E3
SEQ_FCB_MODE        = $19E7
SEQ_FCB_NAME        = $19E9
D19EA               = $19EA
SEQ_FCB_TYPE        = $19ED
SEQ_FCB_NAMEBUF     = $19FB
RJUST_DIGITS        = $1A14
PACK_BCD3           = $1A5D
PACK_BCD            = $1A61
UNPACK_BCD3         = $1AAC
PRINT_LINE          = $1B0B
PRINT_OUTBUF        = $1B17
INPUT_LINE          = $1B49
RESERVED_WORDS      = $1B8D
RW_ADVANCING        = $1BB1
RW_AFTER            = $1BBC
RW_ALPHABETIC       = $1BC3
RW_AT               = $1BDC
RW_BEFORE           = $1BE8
RW_BY               = $1BF0
RW_DEPENDING        = $1C6C
RW_EQUAL            = $1CAA
RW_FD               = $1CBE
RW_FROM             = $1CF4
RW_GIVING           = $1D2C
RW_GREATER          = $1D34
RW_INPUT            = $1D61
RW_IS               = $1D93
RW_I_O              = $1D97
RW_LESS             = $1DA8
RW_LINE             = $1DAE
RW_LINES            = $1DB4
RW_NOT              = $1DD7
RW_NUMERIC          = $1DDC
RW_OF               = $1DFE
RW_ON               = $1E0B
RW_OUTPUT           = $1E23
RW_PROCEDURE        = $1E42
RW_ROUNDED          = $1E82
RW_SIZE             = $1ECC
RW_THROUGH          = $1F1A
RW_THRU             = $1F23
RW_TO               = $1F30
RW_VALUE            = $1F3B
RW_TABLE_END        = $1F59
END_REC_TYPE        = $1F5A
CHECK_6_DIGITS      = $1FAE
NAME_LEN            = $1FE6
NAME_TEXT           = $1FE7
PRINTER_ON          = $2041
PH                  = $6500
PH_CODE_END         = $6504
PH_PROC_START       = $650A
PH_ALLOC            = $6510
PH_DATA_DIV         = $6512
PLOT                = $FFF0

        .segment "LOADADDR"
        .word $20D8
        .segment "CODE"
        .org $20D8


; ======================================================================
;  CORD - run-time system and debugger (overlay, loaded at $20D8)
;  A token-threaded interpreter that runs the tokenised source lines at
;  $6500 directly (COSYNP has filled the IF/ELSE/GO/... operand slots).
;  Execution starts at the line in PH_PROC_START.  The statement token in
;  VERB ($10-$2F) is dispatched through X_VERB_TABLE; each handler fetches
;  its operands with X_FETCH and returns with JMP X_STMT_DONE.
;  Also provides the debugger menu (START/RESUME/SINGLE-STEP/BREAK1-3/
;  TRACE...).  See docs/PROGRAM_FORMAT.md for the code format.
; ======================================================================
L20D8:
        lda  #$00                       ; 20D8  A9 00
        sta  X_SINGLE_STEP              ; 20DA  8D 39 25
        lda  #$01                       ; 20DD  A9 01
        cmp  DEBUG_MODE                 ; 20DF  CD B0 0E
        beq  X_DEBUG_START              ; 20E2  F0 3E
        bcs  L20E8                      ; 20E4  B0 02
        bcc  L20E8                      ; 20E6  90 00

L20E8:
        lda  #$00                       ; 20E8  A9 00
        sta  X_TRACE_ACTIVE             ; 20EA  8D 32 25
        lda  #<MSG_START_RUN            ; 20ED  A9 B0
        sta  PTR1                       ; 20EF  85 FB
        lda  #>MSG_START_RUN            ; 20F1  A9 10
        sta  PTR1H                      ; 20F3  85 FC
        jsr  PRINT_LINE                 ; 20F5  20 0B 1B
        lda  #<MSG_RETURN_ABORT         ; 20F8  A9 22
        sta  PTR1                       ; 20FA  85 FB
        lda  #>MSG_RETURN_ABORT         ; 20FC  A9 11
        sta  PTR1H                      ; 20FE  85 FC
        jsr  PRINT_LINE                 ; 2100  20 0B 1B
        ldx  #<FCB_KBD                  ; 2103  A2 B5
        ldy  #>FCB_KBD                  ; 2105  A0 0E
        jsr  IO_GETKEY                  ; 2107  20 7A 0D
        bcs  L2121                      ; 210A  B0 15
        lda  K_CR                       ; 210C  AD A5 0F
        cmp  INBUF                      ; 210F  CD D9 0E
        beq  L2118                      ; 2112  F0 04
        bcs  L211B                      ; 2114  B0 05
        bcc  L211B                      ; 2116  90 03

L2118:
        jmp  MAIN_MENU                  ; 2118  4C A4 17

L211B:
        jsr  X_INIT                     ; 211B  20 4E 21
        jmp  X_RUN                      ; 211E  4C A6 21

L2121:
        brk                             ; 2121  00

X_DEBUG_START:
        lda  #$01                       ; 2122  A9 01
        sta  X_TRACE_ACTIVE             ; 2124  8D 32 25
        lda  #$00                       ; 2127  A9 00
        sta  DBG_SLOW                   ; 2129  8D FD 5E
        lda  #<MSG_START_DEBUG          ; 212C  A9 97
        sta  PTR1                       ; 212E  85 FB
        lda  #>MSG_START_DEBUG          ; 2130  A9 10
        sta  PTR1H                      ; 2132  85 FC
        jsr  PRINT_LINE                 ; 2134  20 0B 1B
        ldy  #$00                       ; 2137  A0 00
        lda  #$FF                       ; 2139  A9 FF

L213B:
        sta  X_BREAK1_LINE,y            ; 213B  99 3D 25
        iny                             ; 213E  C8
        cpy  #$0F                       ; 213F  C0 0F
        bne  L213B                      ; 2141  D0 F8
        jsr  X_INIT                     ; 2143  20 4E 21
        lda  #$01                       ; 2146  A9 01
        sta  DBG_NOT_STARTED            ; 2148  8D F9 5E
        jmp  DBG_MENU                   ; 214B  4C 6C 5B

; X_INIT: reset the PERFORM stack and debugger state, start at
; PH_PROC_START, and initialise WORKING-STORAGE (VALUE clauses).
X_INIT:
        lda  #<X_PERF_STACK             ; 214E  A9 AC
        sta  X_PERF_SP                  ; 2150  8D AA 25
        lda  #>X_PERF_STACK             ; 2153  A9 25
        sta  D25AB                      ; 2155  8D AB 25
        lda  K_WORD_0                   ; 2158  AD 0F 17
        sta  X_CUR_PARA                 ; 215B  8D 34 26
        lda  K_WORD_0+1                 ; 215E  AD 10 17
        sta  D2635                      ; 2161  8D 35 26
        lda  #$00                       ; 2164  A9 00
        sta  X_BREAK_REQ                ; 2166  8D 37 25
        lda  #$00                       ; 2169  A9 00
        sta  D253A                      ; 216B  8D 3A 25
        lda  #$00                       ; 216E  A9 00
        sta  D253C                      ; 2170  8D 3C 25
        lda  #$00                       ; 2173  A9 00
        sta  D253B                      ; 2175  8D 3B 25
        lda  #$01                       ; 2178  A9 01
        sta  D43DD                      ; 217A  8D DD 43
        lda  #$00                       ; 217D  A9 00
        sta  X_DISP_OPEN                ; 217F  8D 3E 51
        lda  #$00                       ; 2182  A9 00
        sta  X_DISP_COL                 ; 2184  8D 3C 51
        lda  #$35                       ; 2187  A9 35
        sta  D2EFB                      ; 2189  8D FB 2E
        lda  #$13                       ; 218C  A9 13
        sta  D2EFC                      ; 218E  8D FC 2E
        lda  #$85                       ; 2191  A9 85
        sta  D2EFD                      ; 2193  8D FD 2E
        lda  PH_PROC_START              ; 2196  AD 0A 65
        sta  D2530                      ; 2199  8D 30 25
        lda  PH_PROC_START+1            ; 219C  AD 0B 65
        sta  D2531                      ; 219F  8D 31 25
        jsr  X_INIT_COLUMN              ; 21A2  20 E1 5E
        rts                             ; 21A5  60

; X_RUN: print START OF PROGRAM, go to the first procedure line, run
X_RUN:
        jsr  X_INIT_DATA                ; 21A6  20 CC 60
        lda  #<MSG_START_PROG           ; 21A9  A9 A5
        sta  PTR1                       ; 21AB  85 FB
        lda  #>MSG_START_PROG           ; 21AD  A9 10
        sta  PTR1H                      ; 21AF  85 FC
        jsr  PRINT_LINE                 ; 21B1  20 0B 1B
        lda  #$00                       ; 21B4  A9 00
        sta  D43D3                      ; 21B6  8D D3 43
        lda  D2530                      ; 21B9  AD 30 25
        sta  PTR1                       ; 21BC  85 FB
        lda  D2531                      ; 21BE  AD 31 25
        sta  PTR1H                      ; 21C1  85 FC
        jsr  X_GOTO_LINE                ; 21C3  20 16 22
        jmp  X_DISPATCH                 ; 21C6  4C 5D 23

; ----------------------------------------------------------------------
;  X_FETCH: fetch the next token.  Copies 3 bytes from (IP) to VERB, OPND,
;  OPNDH (so a $0A reference arrives with its pointer in OPND) and advances
;  IP by one; $Dn spacing bytes are skipped.  A byte < $08 is the start of
;  the next record, i.e. end of line: continue with X_NEXT_LINE.
;  Operand-carrying tokens advance IP past their operands themselves.
; ----------------------------------------------------------------------
X_FETCH:
        lda  #$00                       ; 21C9  A9 00
        sta  D2536                      ; 21CB  8D 36 25
        lda  #$00                       ; 21CE  A9 00
        sta  D2538                      ; 21D0  8D 38 25

X_FETCH_LOOP:
        lda  IP                         ; 21D3  A5 65
        sta  PTR1                       ; 21D5  85 FB
        lda  IPH                        ; 21D7  A5 66
        sta  PTR1H                      ; 21D9  85 FC
        ldy  #$00                       ; 21DB  A0 00

L21DD:
        lda  (PTR1),y                   ; 21DD  B1 FB
        sta  a:VERB,y                   ; 21DF  99 67 00
        iny                             ; 21E2  C8
        cpy  #$03                       ; 21E3  C0 03
        bne  L21DD                      ; 21E5  D0 F6
        lda  #$08                       ; 21E7  A9 08
        cmp  VERB                       ; 21E9  C5 67
        beq  L21F1                      ; 21EB  F0 04
        bcs  X_NEXT_LINE                ; 21ED  B0 1D
        bcc  L21F1                      ; 21EF  90 00

L21F1:
        inc  IP                         ; 21F1  E6 65
        bne  L21F7                      ; 21F3  D0 02
        inc  IPH                        ; 21F5  E6 66

L21F7:
        lda  VERB                       ; 21F7  A5 67
        sta  RESULT                     ; 21F9  85 28
        lda  #$F0                       ; 21FB  A9 F0
        and  RESULT                     ; 21FD  25 28
        sta  RESULT                     ; 21FF  85 28
        lda  #$D0                       ; 2201  A9 D0
        cmp  RESULT                     ; 2203  C5 28
        beq  X_FETCH_LOOP               ; 2205  F0 CC
        bcs  L220B                      ; 2207  B0 02
        bcc  L220B                      ; 2209  90 00

L220B:
        rts                             ; 220B  60

; X_NEXT_LINE: follow LINE_LINK.  X_GOTO_LINE (PTR1 = record): copy its
; header to LINE_HDR, skip comment records (type 01), stop at the end
; record (type 03), set IP = record+6 and fetch the first token.
X_NEXT_LINE:
        lda  LINE_LINK                  ; 220C  AD A1 16
        sta  PTR1                       ; 220F  85 FB
        lda  LINE_LINK+1                ; 2211  AD A2 16
        sta  PTR1H                      ; 2214  85 FC

X_GOTO_LINE:
        ldy  #$00                       ; 2216  A0 00

L2218:
        lda  (PTR1),y                   ; 2218  B1 FB
        sta  LINE_HDR,y                 ; 221A  99 9D 16
        iny                             ; 221D  C8
        cpy  #$06                       ; 221E  C0 06
        bne  L2218                      ; 2220  D0 F6
        lda  #$01                       ; 2222  A9 01
        cmp  LINE_HDR                   ; 2224  CD 9D 16
        beq  X_NEXT_LINE                ; 2227  F0 E3
        bcs  L222D                      ; 2229  B0 02
        bcc  L222D                      ; 222B  90 00

L222D:
        clc                             ; 222D  18
        lda  #$06                       ; 222E  A9 06
        adc  PTR1                       ; 2230  65 FB
        sta  PTR1                       ; 2232  85 FB
        bcc  L2238                      ; 2234  90 02
        inc  PTR1H                      ; 2236  E6 FC

L2238:
        lda  PTR1                       ; 2238  A5 FB
        sta  IP                         ; 223A  85 65
        lda  PTR1H                      ; 223C  A5 FC
        sta  IPH                        ; 223E  85 66
        lda  LINE_HDR                   ; 2240  AD 9D 16
        cmp  #$03                       ; 2243  C9 03
        beq  X_END_OF_CODE              ; 2245  F0 20
        bcs  L224B                      ; 2247  B0 02
        bcc  L224B                      ; 2249  90 00

L224B:
        ldy  #$00                       ; 224B  A0 00

L224D:
        lda  (PTR1),y                   ; 224D  B1 FB
        sta  a:VERB,y                   ; 224F  99 67 00
        iny                             ; 2252  C8
        cpy  #$03                       ; 2253  C0 03
        bne  L224D                      ; 2255  D0 F6
        lda  #$08                       ; 2257  A9 08
        cmp  VERB                       ; 2259  C5 67
        beq  L2261                      ; 225B  F0 04
        bcs  X_NEXT_LINE                ; 225D  B0 AD
        bcc  L2261                      ; 225F  90 00

L2261:
        jsr  X_CHECK_LINE               ; 2261  20 A1 22
        jmp  L21F1                      ; 2264  4C F1 21

; X_END_OF_CODE: ran into the end record.  Normal end if the PERFORM
; stack is empty, else "**LAST LINE ERROR".
X_END_OF_CODE:
        lda  X_PERF_SP                  ; 2267  AD AA 25
        sta  PTR1                       ; 226A  85 FB
        lda  D25AB                      ; 226C  AD AB 25
        sta  PTR1H                      ; 226F  85 FC
        ldy  #$00                       ; 2271  A0 00

L2273:
        lda  (PTR1),y                   ; 2273  B1 FB
        cmp  X_CUR_PARA,y               ; 2275  D9 34 26
        beq  L227E                      ; 2278  F0 04
        bcs  L2288                      ; 227A  B0 0C
        bcc  L2288                      ; 227C  90 0A

L227E:
        iny                             ; 227E  C8
        cpy  #$02                       ; 227F  C0 02
        bne  L2273                      ; 2281  D0 F0
        beq  L2285                      ; 2283  F0 00

L2285:
        jmp  L26C6                      ; 2285  4C C6 26

L2288:
        lda  #<K_CR                     ; 2288  A9 A5
        sta  PTR1                       ; 228A  85 FB
        lda  #>K_CR                     ; 228C  A9 0F
        sta  PTR1H                      ; 228E  85 FC
        jsr  PRINT_LINE                 ; 2290  20 0B 1B
        lda  #<M2508                    ; 2293  A9 08
        sta  PTR1                       ; 2295  85 FB
        lda  #>M2508                    ; 2297  A9 25
        sta  PTR1H                      ; 2299  85 FC
        jsr  PRINT_LINE                 ; 229B  20 0B 1B
        jmp  X_PROGRAM_END              ; 229E  4C DB 24

; X_CHECK_LINE (debug mode): compare the BCD number of the new line with
; the BREAK1-3 / TRACE-ON / TRACE-OFF line numbers.
X_CHECK_LINE:
        lda  #$01                       ; 22A1  A9 01
        cmp  DEBUG_MODE                 ; 22A3  CD B0 0E
        beq  L22AD                      ; 22A6  F0 05
        bcs  L22AC                      ; 22A8  B0 02
        bcc  L22AC                      ; 22AA  90 00

L22AC:
        rts                             ; 22AC  60

L22AD:
        ldy  #$00                       ; 22AD  A0 00

L22AF:
        lda  LINE_NUM,y                 ; 22AF  B9 9E 16
        cmp  X_BREAK1_LINE,y            ; 22B2  D9 3D 25
        beq  L22BB                      ; 22B5  F0 04
        bcs  L22C2                      ; 22B7  B0 09
        bcc  L22C2                      ; 22B9  90 07

L22BB:
        iny                             ; 22BB  C8
        cpy  #$03                       ; 22BC  C0 03
        bne  L22AF                      ; 22BE  D0 EF
        beq  L22EC                      ; 22C0  F0 2A

L22C2:
        ldy  #$00                       ; 22C2  A0 00

L22C4:
        lda  LINE_NUM,y                 ; 22C4  B9 9E 16
        cmp  X_BREAK2_LINE,y            ; 22C7  D9 40 25
        beq  L22D0                      ; 22CA  F0 04
        bcs  L22D7                      ; 22CC  B0 09
        bcc  L22D7                      ; 22CE  90 07

L22D0:
        iny                             ; 22D0  C8
        cpy  #$03                       ; 22D1  C0 03
        bne  L22C4                      ; 22D3  D0 EF
        beq  L22EC                      ; 22D5  F0 15

L22D7:
        ldy  #$00                       ; 22D7  A0 00

L22D9:
        lda  LINE_NUM,y                 ; 22D9  B9 9E 16
        cmp  X_BREAK3_LINE,y            ; 22DC  D9 43 25
        beq  L22E5                      ; 22DF  F0 04
        bcs  L2303                      ; 22E1  B0 20
        bcc  L2303                      ; 22E3  90 1E

L22E5:
        iny                             ; 22E5  C8
        cpy  #$03                       ; 22E6  C0 03
        bne  L22D9                      ; 22E8  D0 EF
        beq  L22EC                      ; 22EA  F0 00

L22EC:
        lda  #$01                       ; 22EC  A9 01
        sta  X_BREAK_REQ                ; 22EE  8D 37 25
        ldy  #$00                       ; 22F1  A0 00

L22F3:
        lda  LINE_NUM,y                 ; 22F3  B9 9E 16
        sta  D25A1,y                    ; 22F6  99 A1 25
        iny                             ; 22F9  C8
        cpy  #$03                       ; 22FA  C0 03
        bne  L22F3                      ; 22FC  D0 F5
        lda  #$01                       ; 22FE  A9 01
        sta  D2538                      ; 2300  8D 38 25

L2303:
        ldy  #$00                       ; 2303  A0 00

L2305:
        lda  LINE_NUM,y                 ; 2305  B9 9E 16
        cmp  X_TRACE_ON_LINE,y          ; 2308  D9 46 25
        beq  L2311                      ; 230B  F0 04
        bcs  L2318                      ; 230D  B0 09
        bcc  L2318                      ; 230F  90 07

L2311:
        iny                             ; 2311  C8
        cpy  #$03                       ; 2312  C0 03
        bne  L2305                      ; 2314  D0 EF
        beq  L232D                      ; 2316  F0 15

L2318:
        ldy  #$00                       ; 2318  A0 00

L231A:
        lda  LINE_NUM,y                 ; 231A  B9 9E 16
        cmp  X_TRACE_OFF_LINE,y         ; 231D  D9 49 25
        beq  L2326                      ; 2320  F0 04
        bcs  L235A                      ; 2322  B0 36
        bcc  L235A                      ; 2324  90 34

L2326:
        iny                             ; 2326  C8
        cpy  #$03                       ; 2327  C0 03
        bne  L231A                      ; 2329  D0 EF
        beq  L2345                      ; 232B  F0 18

L232D:
        lda  #$01                       ; 232D  A9 01
        cmp  X_TRACE_ACTIVE             ; 232F  CD 32 25
        beq  L2318                      ; 2332  F0 E4
        bcs  L2338                      ; 2334  B0 02
        bcc  L2338                      ; 2336  90 00

L2338:
        lda  #$01                       ; 2338  A9 01
        sta  X_TRACE_ACTIVE             ; 233A  8D 32 25
        lda  #$01                       ; 233D  A9 01
        sta  D2536                      ; 233F  8D 36 25
        jmp  L2318                      ; 2342  4C 18 23

L2345:
        lda  #$01                       ; 2345  A9 01
        cmp  X_TRACE_ACTIVE             ; 2347  CD 32 25
        beq  L2350                      ; 234A  F0 04
        bcs  L235A                      ; 234C  B0 0C
        bcc  L235A                      ; 234E  90 0A

L2350:
        lda  #$00                       ; 2350  A9 00
        sta  X_TRACE_ACTIVE             ; 2352  8D 32 25
        lda  #$01                       ; 2355  A9 01
        sta  D2536                      ; 2357  8D 36 25

L235A:
        jmp  L22AC                      ; 235A  4C AC 22

; ----------------------------------------------------------------------
;  X_DISPATCH: main loop.  Debugger hooks, then JMP (X_VERB_TABLE[VERB-$10]);
;  a token outside $10-$2F is a BRK.
; ----------------------------------------------------------------------
X_DISPATCH:
        lda  #$01                       ; 235D  A9 01
        cmp  X_BREAK_REQ                ; 235F  CD 37 25
        beq  L2368                      ; 2362  F0 04
        bcs  L2373                      ; 2364  B0 0D
        bcc  L2373                      ; 2366  90 0B

L2368:
        jsr  L2CFC                      ; 2368  20 FC 2C
        lda  #$01                       ; 236B  A9 01
        sta  DBG_AT_BREAK               ; 236D  8D FA 5E
        jmp  DBG_MENU                   ; 2370  4C 6C 5B

L2373:
        lda  #$00                       ; 2373  A9 00
        cmp  DEBUG_MODE                 ; 2375  CD B0 0E
        beq  L2398                      ; 2378  F0 1E
        bcs  L237E                      ; 237A  B0 02
        bcc  L237E                      ; 237C  90 00

L237E:
        lda  #<D254C                    ; 237E  A9 4C
        sta  D259C                      ; 2380  8D 9C 25
        lda  #>D254C                    ; 2383  A9 25
        sta  D259D                      ; 2385  8D 9D 25
        jsr  X_TRACE_TOKEN              ; 2388  20 9D 2C
        ldy  #$00                       ; 238B  A0 00

L238D:
        lda  LINE_NUM,y                 ; 238D  B9 9E 16
        sta  D259E,y                    ; 2390  99 9E 25
        iny                             ; 2393  C8
        cpy  #$03                       ; 2394  C0 03
        bne  L238D                      ; 2396  D0 F5

L2398:
        lda  #<X_VERB_TABLE             ; 2398  A9 38
        sta  PTR1                       ; 239A  85 FB
        lda  #>X_VERB_TABLE             ; 239C  A9 26
        sta  PTR1H                      ; 239E  85 FC
        lda  VERB                       ; 23A0  A5 67
        sta  RESULT                     ; 23A2  85 28
        lda  #$10                       ; 23A4  A9 10
        cmp  RESULT                     ; 23A6  C5 28
        beq  L23B9                      ; 23A8  F0 0F
        bcs  L23B8                      ; 23AA  B0 0C
        bcc  L23AE                      ; 23AC  90 00

L23AE:
        lda  #$2F                       ; 23AE  A9 2F
        cmp  RESULT                     ; 23B0  C5 28
        beq  L23B9                      ; 23B2  F0 05
        bcs  L23B9                      ; 23B4  B0 03
        bcc  L23B8                      ; 23B6  90 00

L23B8:
        brk                             ; 23B8  00

L23B9:
        sec                             ; 23B9  38
        lda  RESULT                     ; 23BA  A5 28
        sbc  #$10                       ; 23BC  E9 10
        sta  RESULT                     ; 23BE  85 28
        clc                             ; 23C0  18
        lda  RESULT                     ; 23C1  A5 28
        adc  RESULT                     ; 23C3  65 28
        sta  RESULT                     ; 23C5  85 28
        clc                             ; 23C7  18
        lda  RESULT                     ; 23C8  A5 28
        adc  PTR1                       ; 23CA  65 FB
        sta  PTR1                       ; 23CC  85 FB
        bcc  L23D2                      ; 23CE  90 02
        inc  PTR1H                      ; 23D0  E6 FC

L23D2:
        ldy  #$00                       ; 23D2  A0 00

L23D4:
        lda  (PTR1),y                   ; 23D4  B1 FB
        sta  a:PTR2,y                   ; 23D6  99 FD 00
        iny                             ; 23D9  C8
        cpy  #$02                       ; 23DA  C0 02
        bne  L23D4                      ; 23DC  D0 F6
        jmp  (PTR2)                     ; 23DE  6C FD 00

X_UNFETCH_DONE:
        lda  #$01                       ; 23E1  A9 01
        sta  D253C                      ; 23E3  8D 3C 25
        lda  IP                         ; 23E6  A5 65
        bne  L23EC                      ; 23E8  D0 02
        dec  IPH                        ; 23EA  C6 66

L23EC:
        dec  IP                         ; 23EC  C6 65
        lda  #$01                       ; 23EE  A9 01
        cmp  X_SINGLE_STEP              ; 23F0  CD 39 25
        beq  L2425                      ; 23F3  F0 30
        bcs  L23F9                      ; 23F5  B0 02
        bcc  L23F9                      ; 23F7  90 00

L23F9:
        lda  #$01                       ; 23F9  A9 01
        cmp  D2536                      ; 23FB  CD 36 25
        beq  L2404                      ; 23FE  F0 04
        bcs  L2407                      ; 2400  B0 05
        bcc  L2407                      ; 2402  90 03

L2404:
        inc  X_TRACE_ACTIVE             ; 2404  EE 32 25

L2407:
        lda  #$01                       ; 2407  A9 01
        cmp  D2538                      ; 2409  CD 38 25
        beq  L2412                      ; 240C  F0 04
        bcs  L2417                      ; 240E  B0 07
        bcc  L2417                      ; 2410  90 05

L2412:
        lda  #$00                       ; 2412  A9 00
        sta  X_BREAK_REQ                ; 2414  8D 37 25

L2417:
        jmp  L2470                      ; 2417  4C 70 24

; X_STMT_DONE: common return of every statement handler: trace output,
; GO TO / end-of-PERFORM line changes, then back to X_DISPATCH.
X_STMT_DONE:
        lda  #$01                       ; 241A  A9 01
        cmp  X_SINGLE_STEP              ; 241C  CD 39 25
        beq  L2425                      ; 241F  F0 04
        bcs  L2470                      ; 2421  B0 4D
        bcc  L2470                      ; 2423  90 4B

L2425:
        jsr  X_END_DISPLAY_LINE         ; 2425  20 22 2A
        lda  #<OUTBUF                   ; 2428  A9 2A
        sta  PTR2                       ; 242A  85 FD
        lda  #>OUTBUF                   ; 242C  A9 0F
        sta  PTR2H                      ; 242E  85 FE
        ldy  #$00                       ; 2430  A0 00

L2432:
        lda  MSG_START_EDIT+4,y         ; 2432  B9 C5 10
        sta  (PTR2),y                   ; 2435  91 FD
        iny                             ; 2437  C8
        cpy  #$02                       ; 2438  C0 02
        bne  L2432                      ; 243A  D0 F6
        clc                             ; 243C  18
        lda  #$02                       ; 243D  A9 02
        adc  PTR2                       ; 243F  65 FD
        sta  PTR2                       ; 2441  85 FD
        bcc  L2447                      ; 2443  90 02
        inc  PTR2H                      ; 2445  E6 FE

L2447:
        lda  #<D259E                    ; 2447  A9 9E
        sta  PTR1                       ; 2449  85 FB
        lda  #>D259E                    ; 244B  A9 25
        sta  PTR1H                      ; 244D  85 FC
        jsr  L2A8D                      ; 244F  20 8D 2A
        ldx  #<FCB_KBD                  ; 2452  A2 B5
        ldy  #>FCB_KBD                  ; 2454  A0 0E
        jsr  IO_GETKEY                  ; 2456  20 7A 0D
        bcs  L2467                      ; 2459  B0 0C
        lda  K_CR                       ; 245B  AD A5 0F
        cmp  INBUF                      ; 245E  CD D9 0E
        beq  L247E                      ; 2461  F0 1B
        bcs  L2468                      ; 2463  B0 03
        bcc  L2468                      ; 2465  90 01

L2467:
        brk                             ; 2467  00

L2468:
        lda  #$01                       ; 2468  A9 01
        sta  DBG_AT_STEP                ; 246A  8D FB 5E
        jmp  DBG_MENU                   ; 246D  4C 6C 5B

L2470:
        lda  #$01                       ; 2470  A9 01
        cmp  X_TRACE_ACTIVE             ; 2472  CD 32 25
        beq  L247B                      ; 2475  F0 04
        bcs  L247E                      ; 2477  B0 05
        bcc  L247E                      ; 2479  90 03

L247B:
        jsr  L2A3E                      ; 247B  20 3E 2A

L247E:
        lda  #$01                       ; 247E  A9 01
        cmp  D253C                      ; 2480  CD 3C 25
        beq  L2489                      ; 2483  F0 04
        bcs  L2491                      ; 2485  B0 0A
        bcc  L2491                      ; 2487  90 08

L2489:
        jsr  X_CHECK_LINE               ; 2489  20 A1 22
        lda  #$00                       ; 248C  A9 00
        sta  D253C                      ; 248E  8D 3C 25

L2491:
        lda  #$01                       ; 2491  A9 01
        cmp  D253B                      ; 2493  CD 3B 25
        beq  L249C                      ; 2496  F0 04
        bcs  L24AD                      ; 2498  B0 13
        bcc  L24AD                      ; 249A  90 11

L249C:
        lda  #$00                       ; 249C  A9 00
        sta  D253B                      ; 249E  8D 3B 25
        jsr  X_NEXT_LINE                ; 24A1  20 0C 22
        jmp  X_DISPATCH                 ; 24A4  4C 5D 23

L24A7:
        jsr  X_FETCH                    ; 24A7  20 C9 21
        jmp  X_DISPATCH                 ; 24AA  4C 5D 23

L24AD:
        lda  #$01                       ; 24AD  A9 01
        cmp  D43DD                      ; 24AF  CD DD 43
        beq  L24D0                      ; 24B2  F0 1C
        bcs  L24B8                      ; 24B4  B0 02
        bcc  L24B8                      ; 24B6  90 00

L24B8:
        jsr  X_NEXT_LINE                ; 24B8  20 0C 22
        lda  D43D8                      ; 24BB  AD D8 43
        sta  IP                         ; 24BE  85 65
        lda  D43D9                      ; 24C0  AD D9 43
        sta  IPH                        ; 24C3  85 66
        lda  #$01                       ; 24C5  A9 01
        sta  D43DD                      ; 24C7  8D DD 43
        jsr  X_FETCH                    ; 24CA  20 C9 21
        jmp  X_DISPATCH                 ; 24CD  4C 5D 23

L24D0:
        lda  #$01                       ; 24D0  A9 01
        cmp  D253A                      ; 24D2  CD 3A 25
        beq  X_PROGRAM_END              ; 24D5  F0 04
        bcs  L24A7                      ; 24D7  B0 CE
        bcc  L24A7                      ; 24D9  90 CC

X_PROGRAM_END:
        lda  K_CR                       ; 24DB  AD A5 0F
        sta  OUTBUF                     ; 24DE  8D 2A 0F
        jsr  PRINT_OUTBUF               ; 24E1  20 17 1B
        lda  #<MSG_END_PROG             ; 24E4  A9 5E
        sta  PTR1                       ; 24E6  85 FB
        lda  #>MSG_END_PROG             ; 24E8  A9 10
        sta  PTR1H                      ; 24EA  85 FC
        jsr  PRINT_LINE                 ; 24EC  20 0B 1B
        jsr  IO_RESET                   ; 24EF  20 1E 17
        lda  #$01                       ; 24F2  A9 01
        cmp  DEBUG_MODE                 ; 24F4  CD B0 0E
        beq  L24FD                      ; 24F7  F0 04
        bcs  L2505                      ; 24F9  B0 0A
        bcc  L2505                      ; 24FB  90 08

L24FD:
        lda  #$01                       ; 24FD  A9 01
        sta  DBG_AT_END                 ; 24FF  8D FC 5E
        jmp  DBG_MENU                   ; 2502  4C 6C 5B

L2505:
        jmp  MENU_PROMPT                ; 2505  4C B2 17
M2508:
        .byte "**LAST LINE ERROR",$0D   ; 2508
M251A:
        .byte "**PERFORM STACK ERROR",$0D; 251A
D2530:
        .byte $00                       ; 2530
D2531:
        .byte $00                       ; 2531
X_TRACE_ACTIVE:
        .byte $CD                       ; 2532
D2533:
        .byte $3B                       ; 2533
D2534:
        .byte $37                       ; 2534
D2535:
        .byte $F0                       ; 2535
D2536:
        .byte $33                       ; 2536
X_BREAK_REQ:
        .byte $B0                       ; 2537
D2538:
        .byte $31                       ; 2538
X_SINGLE_STEP:
        .byte $90                       ; 2539
D253A:
        .byte $00                       ; 253A
D253B:
        .byte $AD                       ; 253B
D253C:
        .byte $00                       ; 253C
X_BREAK1_LINE:
        .byte $37,$85,$FB               ; 253D
X_BREAK2_LINE:
        .byte $AD,$3C,$37               ; 2540
X_BREAK3_LINE:
        .byte $85,$FC,$A0               ; 2543
X_TRACE_ON_LINE:
        .byte $00,$B1,$FB               ; 2546
X_TRACE_OFF_LINE:
        .byte $99,$3E,$37               ; 2549
D254C:
        .byte $C8,$C0,$05,$D0,$F6,$A9,$B5,$CD,$3E,$37,$F0,$04,$B0,$10,$90,$0E; 254C
        .byte $A9,$00,$CD,$41,$37,$F0,$04,$B0,$05,$90,$03,$4C,$B8,$25,$4C,$F1; 255C
        .byte $25,$20,$A5,$35,$A9,$0A,$C5,$67,$F0,$04,$B0,$F2,$90,$F0,$A5,$68; 256C
        .byte $85,$FB,$A5,$69,$85,$FC,$A0,$00,$B1,$FB,$99,$38,$37,$C8,$C0,$06; 257C
        .byte $D0,$F6,$A9,$13,$CD,$38,$37,$F0,$04,$B0,$D3,$90,$D1,$A9,$00,$CD; 258C
D259C:
        .byte $00                       ; 259C
D259D:
        .byte $00                       ; 259D
D259E:
        .byte $F0,$C7,$B0               ; 259E
D25A1:
        .byte $C8,$90,$C6               ; 25A1
D25A4:
        .byte $00                       ; 25A4
D25A5:
        .byte $00                       ; 25A5
D25A6:
        .byte $00                       ; 25A6
D25A7:
        .byte $00,$00,$00               ; 25A7

; PERFORM stack pointer.  Frame (12 bytes):
;   +0 last paragraph of the range (entry)   +2 return IP
;   +4 X_CUR_PARA at the time of the PERFORM +6 the 6-byte LINE_HDR
;      (type, number, link) of the PERFORM line
X_PERF_SP:
        .byte $00                       ; 25AA
D25AB:
        .byte $00                       ; 25AB
X_PERF_STACK:
        .byte $FF,$FF,$42,$90,$40,$C8,$C0,$02,$D0,$F0,$F0,$00,$38,$A5,$FD,$E9; 25AC
        .byte $02,$85,$FD,$B0,$02,$C6,$FE,$A0,$00,$B9,$0F,$17,$D1,$FD,$F0,$04; 25BC
        .byte $B0,$09,$90,$07,$C8,$C0,$02,$D0,$F0,$F0,$03,$4C,$BF,$24,$20,$A5; 25CC
        .byte $35,$AD,$9B,$0F,$C5,$67,$F0,$04,$B0,$0B,$90,$09,$20,$DB,$20,$A9; 25DC
        .byte $35,$8D,$43,$37,$60,$A9,$56,$85,$FB,$A9,$21,$85,$FC,$20,$BE,$39; 25EC
        .byte $A9,$01,$8D,$68,$21,$60,$AD,$44,$37,$85,$FB,$AD,$45,$37,$85,$FC; 25FC
        .byte $A0,$00,$B1,$FB,$99,$A5,$38,$C8,$C0,$0A,$D0,$F6,$AD,$A7,$38,$8D; 260C
        .byte $44,$37,$AD,$A8,$38,$8D,$45,$37,$4C,$4B,$24,$AD,$45,$37,$8D,$50; 261C
        .byte $37,$AD,$44,$37,$C9,$01   ; 262C
X_PERF_LIMIT:
        .byte $FF                       ; 2632
D2633:
        .byte $FF                       ; 2633
X_CUR_PARA:
        .byte $00                       ; 2634
D2635:
        .byte $00                       ; 2635
D2636:
        .byte $00                       ; 2636
D2637:
        .byte $00                       ; 2637

; Verb dispatch table: one handler per token $10-$2F
; ($10 = paragraph marker, $11 = period, then the verb tokens of RESERVED_WORDS)
X_VERB_TABLE:
        .word X_PARAGRAPH               ; 2638
        .word X_EXIT                    ; 263A
        .word X_ACCEPT                  ; 263C
        .word X_ADD_SUBTRACT            ; 263E
        .word X_FILTER_NUMERIC          ; 2640
        .word X_CLOSE                   ; 2642
        .word X_DISPLAY                 ; 2644
        .word X_DIVIDE                  ; 2646
        .word X_ELSE                    ; 2648
        .word X_EXIT                    ; 264A
        .word X_GO                      ; 264C
        .word X_IF                      ; 264E
        .word X_NEXT                    ; 2650
        .word X_MOVE                    ; 2652
        .word X_MULTIPLY                ; 2654
        .word X_OPEN                    ; 2656
        .word X_PERFORM                 ; 2658
        .word X_READ                    ; 265A
        .word X_STOP                    ; 265C
        .word X_ADD_SUBTRACT            ; 265E
        .word X_WRITE                   ; 2660
        .word X_V25                     ; 2662
        .word X_ACCEPT_1_KEY            ; 2664
        .word X_SET                     ; 2666
        .word X_BAD_VERB                ; 2668
        .word X_BAD_VERB                ; 266A
        .word X_EXIT                    ; 266C
        .word X_BAD_VERB                ; 266E
        .word X_DEBUG_BREAK             ; 2670
        .word X_BAD_VERB                ; 2672
        .word X_DEBUG_TRACE_OFF         ; 2674
        .word X_DEBUG_TRACE_ON          ; 2676

X_BAD_VERB:
        brk                             ; 2678  00

; X_PARAGRAPH (token $10, paragraph-name marker): if this paragraph is the
; end of the active PERFORM range, pop the 12-byte PERFORM frame and return
; to the caller; otherwise just continue.
X_PARAGRAPH:
        lda  D259C                      ; 2679  AD 9C 25
        bne  L2681                      ; 267C  D0 03
        dec  D259D                      ; 267E  CE 9D 25

L2681:
        dec  D259C                      ; 2681  CE 9C 25
        jsr  X_FETCH                    ; 2684  20 C9 21
        jsr  X_TRACE_TOKEN              ; 2687  20 9D 2C
        lda  X_PERF_SP                  ; 268A  AD AA 25
        sta  PTR1                       ; 268D  85 FB
        lda  D25AB                      ; 268F  AD AB 25
        sta  PTR1H                      ; 2692  85 FC
        ldy  #$00                       ; 2694  A0 00

L2696:
        lda  (PTR1),y                   ; 2696  B1 FB
        cmp  X_CUR_PARA,y               ; 2698  D9 34 26
        beq  L26A1                      ; 269B  F0 04
        bcs  L26A8                      ; 269D  B0 09
        bcc  L26A8                      ; 269F  90 07

L26A1:
        iny                             ; 26A1  C8
        cpy  #$02                       ; 26A2  C0 02
        bne  L2696                      ; 26A4  D0 F0
        beq  L26C6                      ; 26A6  F0 1E

L26A8:
        clc                             ; 26A8  18
        lda  #$02                       ; 26A9  A9 02
        adc  IP                         ; 26AB  65 65
        sta  IP                         ; 26AD  85 65
        bcc  L26B3                      ; 26AF  90 02
        inc  IPH                        ; 26B1  E6 66

L26B3:
        lda  OPND                       ; 26B3  A5 68
        sta  X_CUR_PARA                 ; 26B5  8D 34 26
        lda  OPNDH                      ; 26B8  A5 69
        sta  D2635                      ; 26BA  8D 35 26
        jsr  X_FETCH                    ; 26BD  20 C9 21
        jsr  X_TRACE_TOKEN              ; 26C0  20 9D 2C
        jmp  X_STMT_DONE                ; 26C3  4C 1A 24

L26C6:
        sec                             ; 26C6  38
        lda  X_PERF_SP                  ; 26C7  AD AA 25
        sbc  #$0C                       ; 26CA  E9 0C
        sta  X_PERF_SP                  ; 26CC  8D AA 25
        bcs  L26D4                      ; 26CF  B0 03
        dec  D25AB                      ; 26D1  CE AB 25

L26D4:
        clc                             ; 26D4  18
        lda  #$02                       ; 26D5  A9 02
        adc  PTR1                       ; 26D7  65 FB
        sta  PTR1                       ; 26D9  85 FB
        bcc  L26DF                      ; 26DB  90 02
        inc  PTR1H                      ; 26DD  E6 FC

L26DF:
        ldy  #$00                       ; 26DF  A0 00

L26E1:
        lda  (PTR1),y                   ; 26E1  B1 FB
        sta  a:IP,y                     ; 26E3  99 65 00
        iny                             ; 26E6  C8
        cpy  #$02                       ; 26E7  C0 02
        bne  L26E1                      ; 26E9  D0 F6
        clc                             ; 26EB  18
        lda  #$02                       ; 26EC  A9 02
        adc  PTR1                       ; 26EE  65 FB
        sta  PTR1                       ; 26F0  85 FB
        bcc  L26F6                      ; 26F2  90 02
        inc  PTR1H                      ; 26F4  E6 FC

L26F6:
        ldy  #$00                       ; 26F6  A0 00

L26F8:
        lda  (PTR1),y                   ; 26F8  B1 FB
        sta  X_CUR_PARA,y               ; 26FA  99 34 26
        iny                             ; 26FD  C8
        cpy  #$02                       ; 26FE  C0 02
        bne  L26F8                      ; 2700  D0 F6
        clc                             ; 2702  18
        lda  #$02                       ; 2703  A9 02
        adc  PTR1                       ; 2705  65 FB
        sta  PTR1                       ; 2707  85 FB
        bcc  L270D                      ; 2709  90 02
        inc  PTR1H                      ; 270B  E6 FC

L270D:
        ldy  #$00                       ; 270D  A0 00

L270F:
        lda  (PTR1),y                   ; 270F  B1 FB
        sta  LINE_HDR,y                 ; 2711  99 9D 16
        iny                             ; 2714  C8
        cpy  #$06                       ; 2715  C0 06
        bne  L270F                      ; 2717  D0 F6
        jmp  L6484                      ; 2719  4C 84 64
        .byte $25                       ; 271C

L271D:
        sbc  #$03                       ; 271D  E9 03
        sta  D259C                      ; 271F  8D 9C 25
        bcs  L2727                      ; 2722  B0 03
        dec  D259D                      ; 2724  CE 9D 25

L2727:
        lda  D259C                      ; 2727  AD 9C 25
        sta  PTR1                       ; 272A  85 FB
        lda  D259D                      ; 272C  AD 9D 25
        sta  PTR1H                      ; 272F  85 FC
        ldy  #$00                       ; 2731  A0 00

L2733:
        lda  K_FF,y                     ; 2733  B9 A6 0F
        sta  (PTR1),y                   ; 2736  91 FB
        iny                             ; 2738  C8
        cpy  #$01                       ; 2739  C0 01
        bne  L2733                      ; 273B  D0 F6
        jmp  X_STMT_DONE                ; 273D  4C 1A 24

X_EXIT:
        jmp  X_STMT_DONE                ; 2740  4C 1A 24

; X_GO: GO TO.  The 2-byte slot after the token is $FFFF in compiled code;
; the target is taken from the paragraph entry that follows TO (entry+1 =
; address of the paragraph's line), and the next line is set to it.
X_GO:
        clc                             ; 2743  18
        lda  #$02                       ; 2744  A9 02
        adc  IP                         ; 2746  65 65
        sta  IP                         ; 2748  85 65
        bcc  L274E                      ; 274A  90 02
        inc  IPH                        ; 274C  E6 66

L274E:
        lda  D2633                      ; 274E  AD 33 26
        cmp  OPNDH                      ; 2751  C5 69
        beq  L2759                      ; 2753  F0 04
        bcs  L279D                      ; 2755  B0 46
        bcc  L279D                      ; 2757  90 44

L2759:
        lda  X_PERF_LIMIT               ; 2759  AD 32 26
        cmp  OPND                       ; 275C  C5 68
        beq  L2764                      ; 275E  F0 04
        bcs  L279D                      ; 2760  B0 3B
        bcc  L279D                      ; 2762  90 39

L2764:
        jsr  X_FETCH                    ; 2764  20 C9 21
        jsr  X_TRACE_TOKEN              ; 2767  20 9D 2C
        lda  RW_TO                      ; 276A  AD 30 1F
        cmp  VERB                       ; 276D  C5 67
        beq  L2775                      ; 276F  F0 04
        bcs  L277B                      ; 2771  B0 08
        bcc  L277B                      ; 2773  90 06

L2775:
        jsr  X_FETCH                    ; 2775  20 C9 21
        jsr  X_TRACE_TOKEN              ; 2778  20 9D 2C

L277B:
        lda  OPND                       ; 277B  A5 68
        sta  PTR1                       ; 277D  85 FB
        lda  OPNDH                      ; 277F  A5 69
        sta  PTR1H                      ; 2781  85 FC
        inc  PTR1                       ; 2783  E6 FB
        bne  L2789                      ; 2785  D0 02
        inc  PTR1H                      ; 2787  E6 FC

L2789:
        ldy  #$00                       ; 2789  A0 00

L278B:
        lda  (PTR1),y                   ; 278B  B1 FB
        sta  LINE_LINK,y                ; 278D  99 A1 16
        iny                             ; 2790  C8
        cpy  #$02                       ; 2791  C0 02
        bne  L278B                      ; 2793  D0 F6
        lda  #$01                       ; 2795  A9 01
        sta  D253B                      ; 2797  8D 3B 25
        jmp  X_STMT_DONE                ; 279A  4C 1A 24

L279D:
        lda  OPND                       ; 279D  A5 68
        sta  D25A6                      ; 279F  8D A6 25
        lda  OPNDH                      ; 27A2  A5 69
        sta  D25A7                      ; 27A4  8D A7 25
        jsr  X_FETCH                    ; 27A7  20 C9 21
        lda  RW_TO                      ; 27AA  AD 30 1F
        cmp  VERB                       ; 27AD  C5 67
        beq  L27B5                      ; 27AF  F0 04
        bcs  L27B8                      ; 27B1  B0 05
        bcc  L27B8                      ; 27B3  90 03

L27B5:
        jsr  X_TRACE_TOKEN              ; 27B5  20 9D 2C

L27B8:
        lda  #$00                       ; 27B8  A9 00
        cmp  DEBUG_MODE                 ; 27BA  CD B0 0E
        beq  L27C3                      ; 27BD  F0 04
        bcs  L27D6                      ; 27BF  B0 15
        bcc  L27D6                      ; 27C1  90 13

L27C3:
        lda  RW_DEPENDING               ; 27C3  AD 6C 1C
        sta  VERB                       ; 27C6  85 67
        jsr  X_TRACE_TOKEN              ; 27C8  20 9D 2C
        lda  RW_ON                      ; 27CB  AD 0B 1E
        sta  VERB                       ; 27CE  85 67
        jsr  X_TRACE_TOKEN              ; 27D0  20 9D 2C
        jsr  L2D36                      ; 27D3  20 36 2D

L27D6:
        lda  D25A6                      ; 27D6  AD A6 25
        sta  PTR1                       ; 27D9  85 FB
        lda  D25A7                      ; 27DB  AD A7 25
        sta  PTR1H                      ; 27DE  85 FC
        ldy  #$00                       ; 27E0  A0 00

L27E2:
        lda  (PTR1),y                   ; 27E2  B1 FB
        sta  a:IP,y                     ; 27E4  99 65 00
        iny                             ; 27E7  C8
        cpy  #$02                       ; 27E8  C0 02
        bne  L27E2                      ; 27EA  D0 F6
        jsr  X_FETCH                    ; 27EC  20 C9 21
        jsr  X_OPERAND                  ; 27EF  20 5B 2F
        jsr  X_UNPACK_B                 ; 27F2  20 F6 3A
        lda  #$50                       ; 27F5  A9 50
        cmp  D2EC6                      ; 27F7  CD C6 2E
        beq  L284D                      ; 27FA  F0 51
        bcs  L2800                      ; 27FC  B0 02
        bcc  L2800                      ; 27FE  90 00

L2800:
        ldy  #$00                       ; 2800  A0 00

L2802:
        lda  NUMBUF,y                   ; 2802  B9 7B 0F
        cmp  NUM_B,y                    ; 2805  D9 A2 2E
        beq  L280E                      ; 2808  F0 04
        bcs  L284D                      ; 280A  B0 41
        bcc  L284D                      ; 280C  90 3F

L280E:
        iny                             ; 280E  C8
        cpy  #$0E                       ; 280F  C0 0E
        bne  L2802                      ; 2811  D0 EF
        beq  L2815                      ; 2813  F0 00

L2815:
        lda  #<D2EB0                    ; 2815  A9 B0
        sta  PTR1                       ; 2817  85 FB
        lda  #>D2EB0                    ; 2819  A9 2E
        sta  PTR1H                      ; 281B  85 FC
        lda  #<D2F06                    ; 281D  A9 06
        sta  PTR2                       ; 281F  85 FD
        lda  #>D2F06                    ; 2821  A9 2F
        sta  PTR2H                      ; 2823  85 FE
        lda  #$02                       ; 2825  A9 02
        sta  TMP2A                      ; 2827  85 2A
        jsr  PACK_BCD                   ; 2829  20 61 1A
        lda  #<D2F05                    ; 282C  A9 05
        sta  PTR1                       ; 282E  85 FB
        lda  #>D2F05                    ; 2830  A9 2F
        sta  PTR1H                      ; 2832  85 FC
        jsr  BCD_TO_BIN                 ; 2834  20 0A 08
        lda  K_WORD_0+1                 ; 2837  AD 10 17
        cmp  PTR2H                      ; 283A  C5 FE
        beq  L2842                      ; 283C  F0 04
        bcs  L2895                      ; 283E  B0 55
        bcc  L2895                      ; 2840  90 53

L2842:
        lda  K_WORD_0                   ; 2842  AD 0F 17
        cmp  PTR2                       ; 2845  C5 FD
        beq  L284D                      ; 2847  F0 04
        bcs  L2895                      ; 2849  B0 4A
        bcc  L2895                      ; 284B  90 48

L284D:
        lda  D25A6                      ; 284D  AD A6 25
        sta  PTR1                       ; 2850  85 FB
        lda  D25A7                      ; 2852  AD A7 25
        sta  PTR1H                      ; 2855  85 FC
        clc                             ; 2857  18
        lda  #$02                       ; 2858  A9 02
        adc  PTR1                       ; 285A  65 FB
        sta  PTR1                       ; 285C  85 FB
        bcc  L2862                      ; 285E  90 02
        inc  PTR1H                      ; 2860  E6 FC

L2862:
        ldy  #$00                       ; 2862  A0 00

L2864:
        lda  (PTR1),y                   ; 2864  B1 FB
        sta  LINE_LINK,y                ; 2866  99 A1 16
        iny                             ; 2869  C8
        cpy  #$02                       ; 286A  C0 02
        bne  L2864                      ; 286C  D0 F6
        jsr  X_NEXT_LINE                ; 286E  20 0C 22
        lda  D25A6                      ; 2871  AD A6 25
        sta  PTR1                       ; 2874  85 FB
        lda  D25A7                      ; 2876  AD A7 25
        sta  PTR1H                      ; 2879  85 FC
        clc                             ; 287B  18
        lda  #$04                       ; 287C  A9 04
        adc  PTR1                       ; 287E  65 FB
        sta  PTR1                       ; 2880  85 FB
        bcc  L2886                      ; 2882  90 02
        inc  PTR1H                      ; 2884  E6 FC

L2886:
        ldy  #$00                       ; 2886  A0 00

L2888:
        lda  (PTR1),y                   ; 2888  B1 FB
        sta  a:IP,y                     ; 288A  99 65 00
        iny                             ; 288D  C8
        cpy  #$02                       ; 288E  C0 02
        bne  L2888                      ; 2890  D0 F6
        jmp  X_STMT_DONE                ; 2892  4C 1A 24

L2895:
        lda  D25A6                      ; 2895  AD A6 25
        sta  PTR1                       ; 2898  85 FB
        lda  D25A7                      ; 289A  AD A7 25
        sta  PTR1H                      ; 289D  85 FC
        clc                             ; 289F  18
        lda  #$06                       ; 28A0  A9 06
        adc  PTR1                       ; 28A2  65 FB
        sta  PTR1                       ; 28A4  85 FB
        bcc  L28AA                      ; 28A6  90 02
        inc  PTR1H                      ; 28A8  E6 FC

L28AA:
        ldy  #$00                       ; 28AA  A0 00

L28AC:
        lda  (PTR1),y                   ; 28AC  B1 FB
        sta  D2ECC,y                    ; 28AE  99 CC 2E
        iny                             ; 28B1  C8
        cpy  #$02                       ; 28B2  C0 02
        bne  L28AC                      ; 28B4  D0 F6
        lda  D2ECD                      ; 28B6  AD CD 2E
        cmp  PTR2H                      ; 28B9  C5 FE
        beq  L28C1                      ; 28BB  F0 04
        bcs  L28CF                      ; 28BD  B0 10
        bcc  L28CC                      ; 28BF  90 0B

L28C1:
        lda  D2ECC                      ; 28C1  AD CC 2E
        cmp  PTR2                       ; 28C4  C5 FD
        beq  L28CF                      ; 28C6  F0 07
        bcs  L28CF                      ; 28C8  B0 05
        bcc  L28CC                      ; 28CA  90 00

L28CC:
        jmp  L284D                      ; 28CC  4C 4D 28

L28CF:
        clc                             ; 28CF  18
        lda  PTR2                       ; 28D0  A5 FD
        adc  PTR1                       ; 28D2  65 FB
        sta  PTR1                       ; 28D4  85 FB
        lda  PTR2H                      ; 28D6  A5 FE
        adc  PTR1H                      ; 28D8  65 FC
        sta  PTR1H                      ; 28DA  85 FC
        clc                             ; 28DC  18
        lda  PTR2                       ; 28DD  A5 FD
        adc  PTR1                       ; 28DF  65 FB
        sta  PTR1                       ; 28E1  85 FB
        lda  PTR2H                      ; 28E3  A5 FE
        adc  PTR1H                      ; 28E5  65 FC
        sta  PTR1H                      ; 28E7  85 FC
        ldy  #$00                       ; 28E9  A0 00

L28EB:
        lda  (PTR1),y                   ; 28EB  B1 FB
        sta  a:OPND,y                   ; 28ED  99 68 00
        iny                             ; 28F0  C8
        cpy  #$02                       ; 28F1  C0 02
        bne  L28EB                      ; 28F3  D0 F6
        jmp  L277B                      ; 28F5  4C 7B 27

; ----------------------------------------------------------------------
;  X_PERFORM: PERFORM para [THRU|THROUGH para].  Push a frame (overflow
;  at X_PERF_LIMIT: **PERFORM STACK ERROR, end), then continue at the
;  paragraph's line (entry+1).  There is no PERFORM UNTIL / TIMES.
;  The range ends when execution reaches the next paragraph marker
;  after the last paragraph (X_PARAGRAPH).
; ----------------------------------------------------------------------
X_PERFORM:
        lda  #$01                       ; 28F8  A9 01
        sta  D253B                      ; 28FA  8D 3B 25
        clc                             ; 28FD  18
        lda  #$0C                       ; 28FE  A9 0C
        adc  X_PERF_SP                  ; 2900  6D AA 25
        sta  X_PERF_SP                  ; 2903  8D AA 25
        bcc  L290B                      ; 2906  90 03
        inc  D25AB                      ; 2908  EE AB 25

L290B:
        lda  X_PERF_SP                  ; 290B  AD AA 25
        sta  PTR1                       ; 290E  85 FB
        lda  D25AB                      ; 2910  AD AB 25
        sta  PTR1H                      ; 2913  85 FC
        ldy  #$00                       ; 2915  A0 00

L2917:
        lda  (PTR1),y                   ; 2917  B1 FB
        cmp  X_PERF_LIMIT,y             ; 2919  D9 32 26
        beq  L2922                      ; 291C  F0 04
        bcs  L2942                      ; 291E  B0 22
        bcc  L2942                      ; 2920  90 20

L2922:
        iny                             ; 2922  C8
        cpy  #$02                       ; 2923  C0 02
        bne  L2917                      ; 2925  D0 F0
        beq  L2929                      ; 2927  F0 00

L2929:
        lda  #<K_CR                     ; 2929  A9 A5
        sta  PTR1                       ; 292B  85 FB
        lda  #>K_CR                     ; 292D  A9 0F
        sta  PTR1H                      ; 292F  85 FC
        jsr  PRINT_LINE                 ; 2931  20 0B 1B
        lda  #<M251A                    ; 2934  A9 1A
        sta  PTR1                       ; 2936  85 FB
        lda  #>M251A                    ; 2938  A9 25
        sta  PTR1H                      ; 293A  85 FC
        jsr  PRINT_LINE                 ; 293C  20 0B 1B
        jmp  X_PROGRAM_END              ; 293F  4C DB 24

L2942:
        clc                             ; 2942  18
        lda  #$04                       ; 2943  A9 04
        adc  PTR1                       ; 2945  65 FB
        sta  PTR1                       ; 2947  85 FB
        bcc  L294D                      ; 2949  90 02
        inc  PTR1H                      ; 294B  E6 FC

L294D:
        ldy  #$00                       ; 294D  A0 00

L294F:
        lda  X_CUR_PARA,y               ; 294F  B9 34 26
        sta  (PTR1),y                   ; 2952  91 FB
        iny                             ; 2954  C8
        cpy  #$02                       ; 2955  C0 02
        bne  L294F                      ; 2957  D0 F6
        jsr  X_PERF_FRAME               ; 2959  20 C3 29
        lda  OPND                       ; 295C  A5 68
        sta  D2636                      ; 295E  8D 36 26
        lda  OPNDH                      ; 2961  A5 69
        sta  D2637                      ; 2963  8D 37 26
        jsr  X_FETCH                    ; 2966  20 C9 21
        lda  VERB                       ; 2969  A5 67
        cmp  RW_THRU                    ; 296B  CD 23 1F
        beq  L2974                      ; 296E  F0 04
        bcs  L2999                      ; 2970  B0 27
        bcc  L2999                      ; 2972  90 25

L2974:
        jsr  X_TRACE_TOKEN              ; 2974  20 9D 2C
        jsr  X_PERF_FRAME               ; 2977  20 C3 29
        lda  D2636                      ; 297A  AD 36 26
        sta  PTR1                       ; 297D  85 FB
        lda  D2637                      ; 297F  AD 37 26
        sta  PTR1H                      ; 2982  85 FC
        inc  PTR1                       ; 2984  E6 FB
        bne  L298A                      ; 2986  D0 02
        inc  PTR1H                      ; 2988  E6 FC

L298A:
        ldy  #$00                       ; 298A  A0 00

L298C:
        lda  (PTR1),y                   ; 298C  B1 FB
        sta  LINE_LINK,y                ; 298E  99 A1 16
        iny                             ; 2991  C8
        cpy  #$02                       ; 2992  C0 02
        bne  L298C                      ; 2994  D0 F6
        jmp  X_STMT_DONE                ; 2996  4C 1A 24

L2999:
        lda  VERB                       ; 2999  A5 67
        cmp  RW_THROUGH                 ; 299B  CD 1A 1F
        beq  L2974                      ; 299E  F0 D4
        bcs  L29A4                      ; 29A0  B0 02
        bcc  L29A4                      ; 29A2  90 00

L29A4:
        lda  D2636                      ; 29A4  AD 36 26
        sta  PTR1                       ; 29A7  85 FB
        lda  D2637                      ; 29A9  AD 37 26
        sta  PTR1H                      ; 29AC  85 FC
        inc  PTR1                       ; 29AE  E6 FB
        bne  L29B4                      ; 29B0  D0 02
        inc  PTR1H                      ; 29B2  E6 FC

L29B4:
        ldy  #$00                       ; 29B4  A0 00

L29B6:
        lda  (PTR1),y                   ; 29B6  B1 FB
        sta  LINE_LINK,y                ; 29B8  99 A1 16
        iny                             ; 29BB  C8
        cpy  #$02                       ; 29BC  C0 02
        bne  L29B6                      ; 29BE  D0 F6
        jmp  X_UNFETCH_DONE             ; 29C0  4C E1 23

X_PERF_FRAME:
        jsr  X_FETCH                    ; 29C3  20 C9 21
        clc                             ; 29C6  18
        lda  #$02                       ; 29C7  A9 02
        adc  IP                         ; 29C9  65 65
        sta  IP                         ; 29CB  85 65
        bcc  L29D1                      ; 29CD  90 02
        inc  IPH                        ; 29CF  E6 66

L29D1:
        jsr  X_TRACE_TOKEN              ; 29D1  20 9D 2C
        lda  X_PERF_SP                  ; 29D4  AD AA 25
        sta  PTR1                       ; 29D7  85 FB
        lda  D25AB                      ; 29D9  AD AB 25
        sta  PTR1H                      ; 29DC  85 FC
        ldy  #$00                       ; 29DE  A0 00

L29E0:
        lda  a:OPND,y                   ; 29E0  B9 68 00
        sta  (PTR1),y                   ; 29E3  91 FB
        iny                             ; 29E5  C8
        cpy  #$02                       ; 29E6  C0 02
        bne  L29E0                      ; 29E8  D0 F6
        clc                             ; 29EA  18
        lda  #$02                       ; 29EB  A9 02
        adc  PTR1                       ; 29ED  65 FB
        sta  PTR1                       ; 29EF  85 FB
        bcc  L29F5                      ; 29F1  90 02
        inc  PTR1H                      ; 29F3  E6 FC

L29F5:
        ldy  #$00                       ; 29F5  A0 00

L29F7:
        lda  a:IP,y                     ; 29F7  B9 65 00
        sta  (PTR1),y                   ; 29FA  91 FB
        iny                             ; 29FC  C8
        cpy  #$02                       ; 29FD  C0 02
        bne  L29F7                      ; 29FF  D0 F6
        clc                             ; 2A01  18
        lda  #$04                       ; 2A02  A9 04
        adc  PTR1                       ; 2A04  65 FB
        sta  PTR1                       ; 2A06  85 FB
        bcc  L2A0C                      ; 2A08  90 02
        inc  PTR1H                      ; 2A0A  E6 FC

L2A0C:
        ldy  #$00                       ; 2A0C  A0 00

L2A0E:
        lda  LINE_HDR,y                 ; 2A0E  B9 9D 16
        sta  (PTR1),y                   ; 2A11  91 FB
        iny                             ; 2A13  C8
        cpy  #$06                       ; 2A14  C0 06
        bne  L2A0E                      ; 2A16  D0 F6
        rts                             ; 2A18  60

X_STOP:
        lda  #$01                       ; 2A19  A9 01
        sta  D253A                      ; 2A1B  8D 3A 25
        jmp  X_STMT_DONE                ; 2A1E  4C 1A 24
        .byte $EA                       ; 2A21

; X_END_DISPLAY_LINE: if a DISPLAY left the line open, print CR (debugger/trace only)
X_END_DISPLAY_LINE:
        lda  #$01                       ; 2A22  A9 01
        cmp  X_DISP_OPEN                ; 2A24  CD 3E 51
        beq  L2A2D                      ; 2A27  F0 04
        bcs  L2A3B                      ; 2A29  B0 10
        bcc  L2A3B                      ; 2A2B  90 0E

L2A2D:
        lda  K_CR                       ; 2A2D  AD A5 0F
        sta  OUTBUF                     ; 2A30  8D 2A 0F
        jsr  PRINT_OUTBUF               ; 2A33  20 17 1B
        lda  #$00                       ; 2A36  A9 00
        sta  X_DISP_OPEN                ; 2A38  8D 3E 51

L2A3B:
        rts                             ; 2A3B  60
D2A3C:
        .byte $40                       ; 2A3C
D2A3D:
        .byte $9C                       ; 2A3D

L2A3E:
        jsr  X_END_DISPLAY_LINE         ; 2A3E  20 22 2A
        lda  #$01                       ; 2A41  A9 01
        cmp  DBG_SLOW                   ; 2A43  CD FD 5E
        beq  L2A4C                      ; 2A46  F0 04
        bcs  L2A66                      ; 2A48  B0 1C
        bcc  L2A66                      ; 2A4A  90 1A

L2A4C:
        lda  D2A3C                      ; 2A4C  AD 3C 2A
        sta  PTR1                       ; 2A4F  85 FB
        lda  D2A3D                      ; 2A51  AD 3D 2A
        sta  PTR1H                      ; 2A54  85 FC

L2A56:
        lda  PTR1                       ; 2A56  A5 FB
        bne  L2A5C                      ; 2A58  D0 02
        dec  PTR1H                      ; 2A5A  C6 FC

L2A5C:
        dec  PTR1                       ; 2A5C  C6 FB
        lda  PTR1                       ; 2A5E  A5 FB
        bne  L2A56                      ; 2A60  D0 F4
        lda  PTR1H                      ; 2A62  A5 FC
        bne  L2A56                      ; 2A64  D0 F0

L2A66:
        lda  #<OUTBUF                   ; 2A66  A9 2A
        sta  PTR2                       ; 2A68  85 FD
        lda  #>OUTBUF                   ; 2A6A  A9 0F
        sta  PTR2H                      ; 2A6C  85 FE
        ldy  #$00                       ; 2A6E  A0 00

L2A70:
        lda  MSG_START_EDIT,y           ; 2A70  B9 C1 10
        sta  (PTR2),y                   ; 2A73  91 FD
        iny                             ; 2A75  C8
        cpy  #$02                       ; 2A76  C0 02
        bne  L2A70                      ; 2A78  D0 F6
        clc                             ; 2A7A  18
        lda  #$02                       ; 2A7B  A9 02
        adc  PTR2                       ; 2A7D  65 FD
        sta  PTR2                       ; 2A7F  85 FD
        bcc  L2A85                      ; 2A81  90 02
        inc  PTR2H                      ; 2A83  E6 FE

L2A85:
        lda  #<D259E                    ; 2A85  A9 9E
        sta  PTR1                       ; 2A87  85 FB
        lda  #>D259E                    ; 2A89  A9 25
        sta  PTR1H                      ; 2A8B  85 FC

L2A8D:
        jsr  UNPACK_BCD3                ; 2A8D  20 AC 1A
        ldy  #$00                       ; 2A90  A0 00

L2A92:
        lda  K_SPACE,y                  ; 2A92  B9 92 0F
        sta  (PTR2),y                   ; 2A95  91 FD
        iny                             ; 2A97  C8
        cpy  #$01                       ; 2A98  C0 01
        bne  L2A92                      ; 2A9A  D0 F6
        inc  PTR2                       ; 2A9C  E6 FD
        bne  L2AA2                      ; 2A9E  D0 02
        inc  PTR2H                      ; 2AA0  E6 FE

L2AA2:
        lda  PTR2                       ; 2AA2  A5 FD
        sta  D25A4                      ; 2AA4  8D A4 25
        lda  PTR2H                      ; 2AA7  A5 FE
        sta  D25A5                      ; 2AA9  8D A5 25
        lda  #<D254C                    ; 2AAC  A9 4C
        sta  D259C                      ; 2AAE  8D 9C 25
        lda  #>D254C                    ; 2AB1  A9 25
        sta  D259D                      ; 2AB3  8D 9D 25
        lda  K_FF                       ; 2AB6  AD A6 0F
        cmp  D254C                      ; 2AB9  CD 4C 25
        beq  L2B23                      ; 2ABC  F0 65
        bcs  L2AC2                      ; 2ABE  B0 02
        bcc  L2AC2                      ; 2AC0  90 00

L2AC2:
        lda  D259C                      ; 2AC2  AD 9C 25
        sta  PTR1                       ; 2AC5  85 FB
        lda  D259D                      ; 2AC7  AD 9D 25
        sta  PTR1H                      ; 2ACA  85 FC
        ldy  #$00                       ; 2ACC  A0 00

L2ACE:
        lda  (PTR1),y                   ; 2ACE  B1 FB
        sta  a:RESULT,y                 ; 2AD0  99 28 00
        iny                             ; 2AD3  C8
        cpy  #$01                       ; 2AD4  C0 01
        bne  L2ACE                      ; 2AD6  D0 F6
        lda  #$FF                       ; 2AD8  A9 FF
        cmp  RESULT                     ; 2ADA  C5 28
        beq  L2AE2                      ; 2ADC  F0 04
        bcs  L2B24                      ; 2ADE  B0 44
        bcc  L2B24                      ; 2AE0  90 42

L2AE2:
        lda  D25A4                      ; 2AE2  AD A4 25
        sta  PTR1                       ; 2AE5  85 FB
        lda  D25A5                      ; 2AE7  AD A5 25
        sta  PTR1H                      ; 2AEA  85 FC
        ldy  #$00                       ; 2AEC  A0 00

L2AEE:
        lda  K_CR,y                     ; 2AEE  B9 A5 0F
        sta  (PTR1),y                   ; 2AF1  91 FB
        iny                             ; 2AF3  C8
        cpy  #$01                       ; 2AF4  C0 01
        bne  L2AEE                      ; 2AF6  D0 F6

L2AF8:
        jsr  PRINT_OUTBUF               ; 2AF8  20 17 1B

; X_RESTORE_COLUMN: after debugger output, PLOT the cursor back to the
; DISPLAY column (mod 40) on the current row.
X_RESTORE_COLUMN:
        sec                             ; 2AFB  38
        jsr  PLOT                       ; 2AFC  20 F0 FF
        sty  D513A                      ; 2AFF  8C 3A 51
        stx  D513B                      ; 2B02  8E 3B 51
        lda  #$28                       ; 2B05  A9 28
        cmp  X_DISP_COL                 ; 2B07  CD 3C 51
        beq  L2B10                      ; 2B0A  F0 04
        bcs  L2B19                      ; 2B0C  B0 0B
        bcc  L2B10                      ; 2B0E  90 00

L2B10:
        sec                             ; 2B10  38
        lda  X_DISP_COL                 ; 2B11  AD 3C 51
        sbc  #$28                       ; 2B14  E9 28
        sta  X_DISP_COL                 ; 2B16  8D 3C 51

L2B19:
        clc                             ; 2B19  18
        ldy  X_DISP_COL                 ; 2B1A  AC 3C 51
        ldx  D513B                      ; 2B1D  AE 3B 51
        jsr  PLOT                       ; 2B20  20 F0 FF

L2B23:
        rts                             ; 2B23  60

L2B24:
        lda  RESULT                     ; 2B24  A5 28
        cmp  #$0A                       ; 2B26  C9 0A
        beq  L2B31                      ; 2B28  F0 07
        bcs  L2B2E                      ; 2B2A  B0 02
        bcc  L2B2E                      ; 2B2C  90 00

L2B2E:
        jmp  L2BC6                      ; 2B2E  4C C6 2B

L2B31:
        inc  PTR1                       ; 2B31  E6 FB
        bne  L2B37                      ; 2B33  D0 02
        inc  PTR1H                      ; 2B35  E6 FC

L2B37:
        ldy  #$00                       ; 2B37  A0 00

L2B39:
        lda  (PTR1),y                   ; 2B39  B1 FB
        sta  a:PTR2,y                   ; 2B3B  99 FD 00
        iny                             ; 2B3E  C8
        cpy  #$02                       ; 2B3F  C0 02
        bne  L2B39                      ; 2B41  D0 F6
        clc                             ; 2B43  18
        lda  #$02                       ; 2B44  A9 02
        adc  PTR1                       ; 2B46  65 FB
        sta  PTR1                       ; 2B48  85 FB
        bcc  L2B4E                      ; 2B4A  90 02
        inc  PTR1H                      ; 2B4C  E6 FC

L2B4E:
        lda  PTR1                       ; 2B4E  A5 FB
        sta  D259C                      ; 2B50  8D 9C 25
        lda  PTR1H                      ; 2B53  A5 FC
        sta  D259D                      ; 2B55  8D 9D 25
        ldy  #$00                       ; 2B58  A0 00

L2B5A:
        lda  (PTR2),y                   ; 2B5A  B1 FD
        sta  a:RESULT,y                 ; 2B5C  99 28 00
        iny                             ; 2B5F  C8
        cpy  #$01                       ; 2B60  C0 01
        bne  L2B5A                      ; 2B62  D0 F6
        lda  #$0F                       ; 2B64  A9 0F
        and  RESULT                     ; 2B66  25 28
        sta  RESULT                     ; 2B68  85 28
        clc                             ; 2B6A  18
        lda  RESULT                     ; 2B6B  A5 28
        adc  PTR2                       ; 2B6D  65 FD
        sta  PTR2                       ; 2B6F  85 FD
        bcc  L2B75                      ; 2B71  90 02
        inc  PTR2H                      ; 2B73  E6 FE

L2B75:
        ldy  #$00                       ; 2B75  A0 00

L2B77:
        lda  (PTR2),y                   ; 2B77  B1 FD
        sta  a:RESULT,y                 ; 2B79  99 28 00
        iny                             ; 2B7C  C8
        cpy  #$01                       ; 2B7D  C0 01
        bne  L2B77                      ; 2B7F  D0 F6
        inc  PTR2                       ; 2B81  E6 FD
        bne  L2B87                      ; 2B83  D0 02
        inc  PTR2H                      ; 2B85  E6 FE

L2B87:
        lda  D25A4                      ; 2B87  AD A4 25
        sta  PTR1                       ; 2B8A  85 FB
        lda  D25A5                      ; 2B8C  AD A5 25
        sta  PTR1H                      ; 2B8F  85 FC
        ldy  #$00                       ; 2B91  A0 00

L2B93:
        lda  (PTR2),y                   ; 2B93  B1 FD
        sta  (PTR1),y                   ; 2B95  91 FB
        iny                             ; 2B97  C8
        cpy  RESULT                     ; 2B98  C4 28
        bne  L2B93                      ; 2B9A  D0 F7
        clc                             ; 2B9C  18
        lda  RESULT                     ; 2B9D  A5 28
        adc  PTR1                       ; 2B9F  65 FB
        sta  PTR1                       ; 2BA1  85 FB
        bcc  L2BA7                      ; 2BA3  90 02
        inc  PTR1H                      ; 2BA5  E6 FC

L2BA7:
        ldy  #$00                       ; 2BA7  A0 00

L2BA9:
        lda  K_SPACE,y                  ; 2BA9  B9 92 0F
        sta  (PTR1),y                   ; 2BAC  91 FB
        iny                             ; 2BAE  C8
        cpy  #$01                       ; 2BAF  C0 01
        bne  L2BA9                      ; 2BB1  D0 F6
        inc  PTR1                       ; 2BB3  E6 FB
        bne  L2BB9                      ; 2BB5  D0 02
        inc  PTR1H                      ; 2BB7  E6 FC

L2BB9:
        lda  PTR1                       ; 2BB9  A5 FB
        sta  D25A4                      ; 2BBB  8D A4 25
        lda  PTR1H                      ; 2BBE  A5 FC
        sta  D25A5                      ; 2BC0  8D A5 25
        jmp  L2AC2                      ; 2BC3  4C C2 2A

L2BC6:
        lda  #<RESERVED_WORDS           ; 2BC6  A9 8D
        sta  PTR1                       ; 2BC8  85 FB
        lda  #>RESERVED_WORDS           ; 2BCA  A9 1B
        sta  PTR1H                      ; 2BCC  85 FC

L2BCE:
        ldy  #$00                       ; 2BCE  A0 00

L2BD0:
        lda  RW_TABLE_END,y             ; 2BD0  B9 59 1F
        cmp  (PTR1),y                   ; 2BD3  D1 FB
        beq  L2BDB                      ; 2BD5  F0 04
        bcs  L2BE5                      ; 2BD7  B0 0C
        bcc  L2BE5                      ; 2BD9  90 0A

L2BDB:
        iny                             ; 2BDB  C8
        cpy  #$01                       ; 2BDC  C0 01
        bne  L2BD0                      ; 2BDE  D0 F0
        beq  L2BE2                      ; 2BE0  F0 00

L2BE2:
        jmp  L2C68                      ; 2BE2  4C 68 2C

L2BE5:
        ldy  #$00                       ; 2BE5  A0 00

L2BE7:
        lda  (PTR1),y                   ; 2BE7  B1 FB
        sta  a:TMP29,y                  ; 2BE9  99 29 00
        iny                             ; 2BEC  C8
        cpy  #$01                       ; 2BED  C0 01
        bne  L2BE7                      ; 2BEF  D0 F6
        inc  PTR1                       ; 2BF1  E6 FB
        bne  L2BF7                      ; 2BF3  D0 02
        inc  PTR1H                      ; 2BF5  E6 FC

L2BF7:
        ldy  #$00                       ; 2BF7  A0 00

L2BF9:
        lda  a:RESULT,y                 ; 2BF9  B9 28 00
        cmp  (PTR1),y                   ; 2BFC  D1 FB
        beq  L2C04                      ; 2BFE  F0 04
        bcs  L2C0B                      ; 2C00  B0 09
        bcc  L2C0B                      ; 2C02  90 07

L2C04:
        iny                             ; 2C04  C8
        cpy  #$01                       ; 2C05  C0 01
        bne  L2BF9                      ; 2C07  D0 F0
        beq  L2C1B                      ; 2C09  F0 10

L2C0B:
        inc  TMP29                      ; 2C0B  E6 29
        clc                             ; 2C0D  18
        lda  TMP29                      ; 2C0E  A5 29
        adc  PTR1                       ; 2C10  65 FB
        sta  PTR1                       ; 2C12  85 FB
        bcc  L2C18                      ; 2C14  90 02
        inc  PTR1H                      ; 2C16  E6 FC

L2C18:
        jmp  L2BCE                      ; 2C18  4C CE 2B

L2C1B:
        inc  PTR1                       ; 2C1B  E6 FB
        bne  L2C21                      ; 2C1D  D0 02
        inc  PTR1H                      ; 2C1F  E6 FC

L2C21:
        lda  D25A4                      ; 2C21  AD A4 25
        sta  PTR2                       ; 2C24  85 FD
        lda  D25A5                      ; 2C26  AD A5 25
        sta  PTR2H                      ; 2C29  85 FE
        ldy  #$00                       ; 2C2B  A0 00

L2C2D:
        lda  (PTR1),y                   ; 2C2D  B1 FB
        sta  (PTR2),y                   ; 2C2F  91 FD
        iny                             ; 2C31  C8
        cpy  TMP29                      ; 2C32  C4 29
        bne  L2C2D                      ; 2C34  D0 F7
        clc                             ; 2C36  18
        lda  TMP29                      ; 2C37  A5 29
        adc  PTR2                       ; 2C39  65 FD
        sta  PTR2                       ; 2C3B  85 FD
        bcc  L2C41                      ; 2C3D  90 02
        inc  PTR2H                      ; 2C3F  E6 FE

L2C41:
        ldy  #$00                       ; 2C41  A0 00

L2C43:
        lda  K_SPACE,y                  ; 2C43  B9 92 0F
        sta  (PTR2),y                   ; 2C46  91 FD
        iny                             ; 2C48  C8
        cpy  #$01                       ; 2C49  C0 01
        bne  L2C43                      ; 2C4B  D0 F6
        inc  PTR2                       ; 2C4D  E6 FD
        bne  L2C53                      ; 2C4F  D0 02
        inc  PTR2H                      ; 2C51  E6 FE

L2C53:
        lda  PTR2                       ; 2C53  A5 FD
        sta  D25A4                      ; 2C55  8D A4 25
        lda  PTR2H                      ; 2C58  A5 FE
        sta  D25A5                      ; 2C5A  8D A5 25
        inc  D259C                      ; 2C5D  EE 9C 25
        bne  L2C65                      ; 2C60  D0 03
        inc  D259D                      ; 2C62  EE 9D 25

L2C65:
        jmp  L2AC2                      ; 2C65  4C C2 2A

L2C68:
        lda  D25A4                      ; 2C68  AD A4 25
        sta  PTR2                       ; 2C6B  85 FD
        lda  D25A5                      ; 2C6D  AD A5 25
        sta  PTR2H                      ; 2C70  85 FE
        ldy  #$00                       ; 2C72  A0 00

L2C74:
        lda  a:RESULT,y                 ; 2C74  B9 28 00
        sta  (PTR2),y                   ; 2C77  91 FD
        iny                             ; 2C79  C8
        cpy  #$01                       ; 2C7A  C0 01
        bne  L2C74                      ; 2C7C  D0 F6
        lda  #$11                       ; 2C7E  A9 11
        cmp  RESULT                     ; 2C80  C5 28
        beq  L2C88                      ; 2C82  F0 04
        bcs  L2C94                      ; 2C84  B0 0E
        bcc  L2C94                      ; 2C86  90 0C

L2C88:
        ldy  #$00                       ; 2C88  A0 00

L2C8A:
        lda  K_PERIOD,y                 ; 2C8A  B9 9C 0F
        sta  (PTR2),y                   ; 2C8D  91 FD
        iny                             ; 2C8F  C8
        cpy  #$01                       ; 2C90  C0 01
        bne  L2C8A                      ; 2C92  D0 F6

L2C94:
        inc  PTR2                       ; 2C94  E6 FD
        bne  L2C9A                      ; 2C96  D0 02
        inc  PTR2H                      ; 2C98  E6 FE

L2C9A:
        jmp  L2C41                      ; 2C9A  4C 41 2C

X_TRACE_TOKEN:
        lda  #$00                       ; 2C9D  A9 00
        cmp  DEBUG_MODE                 ; 2C9F  CD B0 0E
        beq  L2CFB                      ; 2CA2  F0 57
        bcs  L2CA8                      ; 2CA4  B0 02
        bcc  L2CA8                      ; 2CA6  90 00

L2CA8:
        lda  D259C                      ; 2CA8  AD 9C 25
        sta  PTR1                       ; 2CAB  85 FB
        lda  D259D                      ; 2CAD  AD 9D 25
        sta  PTR1H                      ; 2CB0  85 FC
        ldy  #$00                       ; 2CB2  A0 00

L2CB4:
        lda  a:VERB,y                   ; 2CB4  B9 67 00
        sta  (PTR1),y                   ; 2CB7  91 FB
        iny                             ; 2CB9  C8
        cpy  #$01                       ; 2CBA  C0 01
        bne  L2CB4                      ; 2CBC  D0 F6
        inc  PTR1                       ; 2CBE  E6 FB
        bne  L2CC4                      ; 2CC0  D0 02
        inc  PTR1H                      ; 2CC2  E6 FC

L2CC4:
        lda  #$0A                       ; 2CC4  A9 0A
        cmp  VERB                       ; 2CC6  C5 67
        beq  L2CCE                      ; 2CC8  F0 04
        bcs  L2CE5                      ; 2CCA  B0 19
        bcc  L2CE5                      ; 2CCC  90 17

L2CCE:
        ldy  #$00                       ; 2CCE  A0 00

L2CD0:
        lda  a:OPND,y                   ; 2CD0  B9 68 00
        sta  (PTR1),y                   ; 2CD3  91 FB
        iny                             ; 2CD5  C8
        cpy  #$02                       ; 2CD6  C0 02
        bne  L2CD0                      ; 2CD8  D0 F6
        clc                             ; 2CDA  18
        lda  #$02                       ; 2CDB  A9 02
        adc  PTR1                       ; 2CDD  65 FB
        sta  PTR1                       ; 2CDF  85 FB
        bcc  L2CE5                      ; 2CE1  90 02
        inc  PTR1H                      ; 2CE3  E6 FC

L2CE5:
        lda  PTR1                       ; 2CE5  A5 FB
        sta  D259C                      ; 2CE7  8D 9C 25
        lda  PTR1H                      ; 2CEA  A5 FC
        sta  D259D                      ; 2CEC  8D 9D 25
        ldy  #$00                       ; 2CEF  A0 00

L2CF1:
        lda  K_FF,y                     ; 2CF1  B9 A6 0F
        sta  (PTR1),y                   ; 2CF4  91 FB
        iny                             ; 2CF6  C8
        cpy  #$01                       ; 2CF7  C0 01
        bne  L2CF1                      ; 2CF9  D0 F6

L2CFB:
        rts                             ; 2CFB  60

L2CFC:
        lda  #<OUTBUF                   ; 2CFC  A9 2A
        sta  PTR2                       ; 2CFE  85 FD
        lda  #>OUTBUF                   ; 2D00  A9 0F
        sta  PTR2H                      ; 2D02  85 FE
        ldy  #$00                       ; 2D04  A0 00

L2D06:
        lda  MSG_START_EDIT+2,y         ; 2D06  B9 C3 10
        sta  (PTR2),y                   ; 2D09  91 FD
        iny                             ; 2D0B  C8
        cpy  #$02                       ; 2D0C  C0 02
        bne  L2D06                      ; 2D0E  D0 F6
        clc                             ; 2D10  18
        lda  #$02                       ; 2D11  A9 02
        adc  PTR2                       ; 2D13  65 FD
        sta  PTR2                       ; 2D15  85 FD
        bcc  L2D1B                      ; 2D17  90 02
        inc  PTR2H                      ; 2D19  E6 FE

L2D1B:
        lda  #<D25A1                    ; 2D1B  A9 A1
        sta  PTR1                       ; 2D1D  85 FB
        lda  #>D25A1                    ; 2D1F  A9 25
        sta  PTR1H                      ; 2D21  85 FC
        jsr  UNPACK_BCD3                ; 2D23  20 AC 1A
        ldy  #$00                       ; 2D26  A0 00

L2D28:
        lda  K_CR,y                     ; 2D28  B9 A5 0F
        sta  (PTR2),y                   ; 2D2B  91 FD
        iny                             ; 2D2D  C8
        cpy  #$01                       ; 2D2E  C0 01
        bne  L2D28                      ; 2D30  D0 F6
        jsr  PRINT_OUTBUF               ; 2D32  20 17 1B
        rts                             ; 2D35  60

L2D36:
        lda  #$01                       ; 2D36  A9 01
        cmp  X_TRACE_ACTIVE             ; 2D38  CD 32 25
        beq  L2D41                      ; 2D3B  F0 04
        bcs  L2D54                      ; 2D3D  B0 15
        bcc  L2D54                      ; 2D3F  90 13

L2D41:
        jsr  L2A3E                      ; 2D41  20 3E 2A
        lda  #<D254C                    ; 2D44  A9 4C
        sta  D259C                      ; 2D46  8D 9C 25
        lda  #>D254C                    ; 2D49  A9 25
        sta  D259D                      ; 2D4B  8D 9D 25
        lda  K_FF                       ; 2D4E  AD A6 0F
        sta  D254C                      ; 2D51  8D 4C 25

L2D54:
        rts                             ; 2D54  60
OPD_A:
        .byte $37                       ; 2D55
D2D56:
        .byte $00                       ; 2D56
D2D57:
        .byte $00                       ; 2D57
D2D58:
        .byte $00                       ; 2D58
D2D59:
        .byte $00                       ; 2D59
D2D5A:
        .byte $90                       ; 2D5A
D2D5B:
        .byte $00                       ; 2D5B
D2D5C:
        .byte $A9                       ; 2D5C
D2D5D:
        .byte $C5                       ; 2D5D
D2D5E:
        .byte $CD                       ; 2D5E
D2D5F:
        .byte $49                       ; 2D5F
D2D60:
        .byte $00                       ; 2D60
D2D61:
        .byte $00                       ; 2D61
OPD:
        .byte $0F                       ; 2D62
OPD_ADDR:
        .byte $00                       ; 2D63
D2D64:
        .byte $00                       ; 2D64
OPD_SIZE:
        .byte $00                       ; 2D65
D2D66:
        .byte $00                       ; 2D66
OPD_SIGN:
        .byte $A9                       ; 2D67
OPD_PIC:
        .byte $A4                       ; 2D68
D2D69:
        .byte $CD                       ; 2D69
D2D6A:
        .byte $49                       ; 2D6A
D2D6B:
        .byte $37                       ; 2D6B
D2D6C:
        .byte $F0                       ; 2D6C
D2D6D:
        .byte $04,$B0,$BD,$90,$BB,$4C,$04,$2D,$A9,$B5,$CD; 2D6D
D2D78:
        .byte $49                       ; 2D78
D2D79:
        .byte $37                       ; 2D79
D2D7A:
        .byte $F0                       ; 2D7A
D2D7B:
        .byte $00                       ; 2D7B
D2D7C:
        .byte $00                       ; 2D7C
D2D7D:
        .byte $02                       ; 2D7D
LIT_BUF:
        .byte $90,$00,$A9,$C5,$CD,$49,$37,$F0,$EB,$B0,$DE,$90,$DC,$A9,$00,$8D; 2D7E
        .byte $85,$21,$A9,$00,$8D,$84,$21,$20,$A5,$35,$20,$DF,$23,$A9,$01,$CD; 2D8E
        .byte $68,$21,$F0,$07,$B0,$08,$90,$06,$20,$A3,$22,$4C,$9D,$22,$A9,$B5; 2D9E
        .byte $CD,$49,$37,$F0,$04,$B0,$F1,$90,$EF,$EE,$84,$21,$20,$A5,$35,$AD; 2DAE
        .byte $30,$1F,$C5,$67,$F0,$1F,$B0,$02,$90,$00,$AD,$2C,$1D,$C5,$67,$F0; 2DBE
        .byte $04,$B0,$C7,$90,$C5,$A9,$02,$CD,$84,$21,$F0,$04,$B0,$CA,$90,$00; 2DCE
        .byte $A9,$01,$8D,$85,$21,$20,$A5,$35,$20,$DF,$23,$A9,$01,$CD,$68,$21; 2DDE
        .byte $F0,$B9,$B0,$02,$90,$00,$A9,$13,$CD,$43,$37,$F0,$AB,$B0,$02,$90; 2DEE
        .byte $00,$A9,$B5,$CD,$49,$37,$F0,$1A,$B0,$02; 2DFE
D2E08:
        .byte $90,$00,$A9,$01,$CD,$85,$21,$F0,$04,$B0,$93,$90,$91,$A9,$C5,$CD; 2E08
        .byte $49,$37,$F0,$04,$B0,$88,$90,$86,$20,$A5,$35,$4C,$5A,$2F,$A9,$00; 2E18
        .byte $8D,$85,$21,$20           ; 2E28
D2E2C:
        .byte $A5,$35                   ; 2E2C
D2E2E:
        .byte $20,$DF,$23,$A9,$01,$CD,$68,$21,$F0,$04,$B0,$08,$90,$06,$20; 2E2E
D2E3D:
        .byte $A3,$22,$4C,$9D,$22,$A9,$B5,$CD,$49,$37,$F0,$04,$B0,$F1,$90,$EF; 2E3D
        .byte $20,$A5,$35               ; 2E4D
D2E50:
        .byte $AD,$F4,$1C,$C5,$67,$F0,$04,$B0,$D5,$90,$D3,$20,$A5,$35,$20,$DF; 2E50
        .byte $23,$A9,$01,$CD,$68,$21,$F0,$D4,$B0,$02,$90,$00,$A9,$13,$CD,$43; 2E60
        .byte $37,$F0,$04,$B0           ; 2E70
D2E74:
        .byte $00                       ; 2E74
D2E75:
        .byte $00                       ; 2E75
D2E76:
        .byte $00                       ; 2E76
D2E77:
        .byte $00                       ; 2E77
D2E78:
        .byte $00                       ; 2E78
D2E79:
        .byte $00                       ; 2E79
NUM_A:
        .byte $AD,$2C,$1D,$C5,$67,$F0,$04,$B0,$B9,$90,$B7,$4C,$DE,$2D; 2E7A
D2E88:
        .byte $A9,$B5,$CD,$49           ; 2E88
D2E8C:
        .byte $37,$F0,$04,$B0,$AB,$90,$A9,$20,$A5,$35,$AD,$2C,$1D,$C5,$67,$F0; 2E8C
        .byte $E8,$B0,$02               ; 2E9C
D2E9F:
        .byte $90                       ; 2E9F
D2EA0:
        .byte $00                       ; 2EA0
D2EA1:
        .byte $4C                       ; 2EA1
NUM_B:
        .byte $5A,$2F,$A9,$00,$8D,$85,$21,$20,$A5,$35,$20,$DF,$23,$A9; 2EA2
D2EB0:
        .byte $01,$CD,$68               ; 2EB0
D2EB3:
        .byte $21                       ; 2EB3
D2EB4:
        .byte $F0,$07,$B0,$08,$90,$06,$20,$A3,$22,$4C,$9D,$22,$A9,$B5,$CD,$49; 2EB4
        .byte $37,$F0                   ; 2EC4
D2EC6:
        .byte $04                       ; 2EC6
D2EC7:
        .byte $B0                       ; 2EC7
D2EC8:
        .byte $F1                       ; 2EC8
D2EC9:
        .byte $90                       ; 2EC9
D2ECA:
        .byte $EF                       ; 2ECA
D2ECB:
        .byte $20                       ; 2ECB
D2ECC:
        .byte $00                       ; 2ECC
D2ECD:
        .byte $00                       ; 2ECD
D2ECE:
        .byte $00                       ; 2ECE
D2ECF:
        .byte $00                       ; 2ECF
D2ED0:
        .byte $1B                       ; 2ED0
D2ED1:
        .byte $00                       ; 2ED1
D2ED2:
        .byte $00                       ; 2ED2
D2ED3:
        .byte $F0                       ; 2ED3
D2ED4:
        .byte $00                       ; 2ED4
D2ED5:
        .byte $00                       ; 2ED5
D2ED6:
        .byte $00                       ; 2ED6
D2ED7:
        .byte $00                       ; 2ED7
D2ED8:
        .byte $E1,$4C,$5B,$2E           ; 2ED8
D2EDC:
        .byte $00                       ; 2EDC
D2EDD:
        .byte $00                       ; 2EDD
D2EDE:
        .byte $00                       ; 2EDE
D2EDF:
        .byte $00                       ; 2EDF
D2EE0:
        .byte $FF,$00,$00,$00,$00,$DF,$23,$00,$00,$00,$00,$21,$F0,$00,$00,$00; 2EE0
        .byte $00,$06,$20,$00,$00,$00,$00,$22; 2EF0
D2EF8:
        .byte $00                       ; 2EF8
D2EF9:
        .byte $00                       ; 2EF9
D2EFA:
        .byte $CD                       ; 2EFA
D2EFB:
        .byte $49                       ; 2EFB
D2EFC:
        .byte $37                       ; 2EFC
D2EFD:
        .byte $F0                       ; 2EFD
D2EFE:
        .byte $04                       ; 2EFE
D2EFF:
        .byte $00                       ; 2EFF
D2F00:
        .byte $00                       ; 2F00
D2F01:
        .byte $00                       ; 2F01
D2F02:
        .byte $00,$20                   ; 2F02
D2F04:
        .byte $A5                       ; 2F04
D2F05:
        .byte $00                       ; 2F05
D2F06:
        .byte $AD,$84                   ; 2F06
M2F08:
        .byte "**SUBSCRIPT OUT OF RANGE",$0D; 2F08

X_MOVE:
        lda  #$01                       ; 2F21  A9 01
        sta  D2ECA                      ; 2F23  8D CA 2E
        jsr  X_FETCH                    ; 2F26  20 C9 21
        jsr  X_OPERAND                  ; 2F29  20 5B 2F
        ldy  #$00                       ; 2F2C  A0 00

L2F2E:
        lda  OPD,y                      ; 2F2E  B9 62 2D
        sta  OPD_A,y                    ; 2F31  99 55 2D
        iny                             ; 2F34  C8
        cpy  #$0B                       ; 2F35  C0 0B
        bne  L2F2E                      ; 2F37  D0 F5
        jsr  X_FETCH                    ; 2F39  20 C9 21
        jsr  X_TRACE_TOKEN              ; 2F3C  20 9D 2C

L2F3F:
        jsr  X_FETCH                    ; 2F3F  20 C9 21
        lda  #$0A                       ; 2F42  A9 0A
        cmp  VERB                       ; 2F44  C5 67
        beq  L2F4C                      ; 2F46  F0 04
        bcs  L2F58                      ; 2F48  B0 0E
        bcc  L2F58                      ; 2F4A  90 0C

L2F4C:
        jsr  L2F68                      ; 2F4C  20 68 2F
        jsr  X_MOVE_ONE                 ; 2F4F  20 AF 35
        jsr  X_TRACE_VALUE              ; 2F52  20 30 42
        jmp  L2F3F                      ; 2F55  4C 3F 2F

L2F58:
        jmp  X_UNFETCH_DONE             ; 2F58  4C E1 23

; ----------------------------------------------------------------------
;  X_OPERAND: resolve the operand in VERB/OPND into OPD:
;    +0 kind (entry type; literals become $35/$13)   +1 address
;    +3 size   +5 sign class   +6 5-byte PIC header (0 = none)
;  Dispatch on the entry type's high nibble (X_OPERAND_TABLE):
;    $03 literal  -> LIT_BUF (continued parts joined), kind $35
;    $13 literal  -> digits without '.', in LIT_BUF; '+'/'-' before a
;                    literal gives sign $40/$50 (X_OPD_SIGNED_LIT)
;    $35          -> X_PIC_INFO
;    $45/$55      -> X_PIC_INFO + X_SUBSCRIPT, kind becomes $35
;    $65/$75      -> the file's FCB is copied to SEQ_FCB; address = its
;                    record buffer, size = record length (or the
;                    record's PIC/group size)
;    $85/$95      -> index (no PIC)
; ----------------------------------------------------------------------
X_OPERAND:
        lda  #$0A                       ; 2F5B  A9 0A
        cmp  VERB                       ; 2F5D  C5 67
        beq  L2F68                      ; 2F5F  F0 07
        bcs  L2F65                      ; 2F61  B0 02
        bcc  L2F65                      ; 2F63  90 00

L2F65:
        jmp  X_OPD_SIGNED_LIT           ; 2F65  4C FB 2F

L2F68:
        jsr  X_TRACE_TOKEN              ; 2F68  20 9D 2C
        clc                             ; 2F6B  18
        lda  #$02                       ; 2F6C  A9 02
        adc  IP                         ; 2F6E  65 65
        sta  IP                         ; 2F70  85 65
        bcc  L2F76                      ; 2F72  90 02
        inc  IPH                        ; 2F74  E6 66

L2F76:
        jsr  L2D36                      ; 2F76  20 36 2D
        lda  OPND                       ; 2F79  A5 68
        sta  PTR1                       ; 2F7B  85 FB
        lda  OPNDH                      ; 2F7D  A5 69
        sta  PTR1H                      ; 2F7F  85 FC
        ldy  #$00                       ; 2F81  A0 00

L2F83:
        lda  (PTR1),y                   ; 2F83  B1 FB
        sta  OPD,y                      ; 2F85  99 62 2D
        iny                             ; 2F88  C8
        cpy  #$06                       ; 2F89  C0 06
        bne  L2F83                      ; 2F8B  D0 F6
        lda  OPD                        ; 2F8D  AD 62 2D
        sta  RESULT                     ; 2F90  85 28
        lda  #<X_OPERAND_TABLE          ; 2F92  A9 C3
        sta  PTR1                       ; 2F94  85 FB
        lda  #>X_OPERAND_TABLE          ; 2F96  A9 2F
        sta  PTR1H                      ; 2F98  85 FC
        lsr  RESULT                     ; 2F9A  46 28
        lsr  RESULT                     ; 2F9C  46 28
        lsr  RESULT                     ; 2F9E  46 28
        lsr  RESULT                     ; 2FA0  46 28
        clc                             ; 2FA2  18
        lda  RESULT                     ; 2FA3  A5 28
        adc  RESULT                     ; 2FA5  65 28
        sta  RESULT                     ; 2FA7  85 28
        clc                             ; 2FA9  18
        lda  RESULT                     ; 2FAA  A5 28
        adc  PTR1                       ; 2FAC  65 FB
        sta  PTR1                       ; 2FAE  85 FB
        bcc  L2FB4                      ; 2FB0  90 02
        inc  PTR1H                      ; 2FB2  E6 FC

L2FB4:
        ldy  #$00                       ; 2FB4  A0 00

L2FB6:
        lda  (PTR1),y                   ; 2FB6  B1 FB
        sta  a:PTR2,y                   ; 2FB8  99 FD 00
        iny                             ; 2FBB  C8
        cpy  #$02                       ; 2FBC  C0 02
        bne  L2FB6                      ; 2FBE  D0 F6
        jmp  (PTR2)                     ; 2FC0  6C FD 00
X_OPERAND_TABLE:
        .word X_OPD_ALNUM_LIT           ; 2FC3
        .word X_OPD_NUM_LIT             ; 2FC5
        .word $00                       ; 2FC7
        .word X_OPD_DATA                ; 2FC9
        .word X_OPD_TABLE_ITEM          ; 2FCB
        .word X_OPD_TABLE_ITEM          ; 2FCD
        .word X_OPD_FILE                ; 2FCF
        .word X_OPD_FILE                ; 2FD1
        .word X_OPD_INDEX               ; 2FD3
        .word X_OPD_INDEX               ; 2FD5
        .word L30E5                     ; 2FD7
        .word L30E5                     ; 2FD9
        .word L30E5                     ; 2FDB
        .word L30E5                     ; 2FDD
        .word L30E5                     ; 2FDF

X_OPD_TABLE_ITEM:
        jsr  X_PIC_INFO                 ; 2FE1  20 01 32
        lda  #$01                       ; 2FE4  A9 01
        cmp  D2533                      ; 2FE6  CD 33 25
        beq  L2FFA                      ; 2FE9  F0 0F
        bcs  L2FEF                      ; 2FEB  B0 02
        bcc  L2FEF                      ; 2FED  90 00

L2FEF:
        jsr  X_SUBSCRIPT                ; 2FEF  20 7E 32
        jsr  L2D36                      ; 2FF2  20 36 2D
        lda  #$35                       ; 2FF5  A9 35
        sta  OPD                        ; 2FF7  8D 62 2D

L2FFA:
        rts                             ; 2FFA  60

X_OPD_SIGNED_LIT:
        lda  #$50                       ; 2FFB  A9 50
        sta  OPD_SIGN                   ; 2FFD  8D 67 2D
        lda  K_PLUS                     ; 3000  AD 96 0F
        cmp  VERB                       ; 3003  C5 67
        beq  L300B                      ; 3005  F0 04
        bcs  L3010                      ; 3007  B0 07
        bcc  L3010                      ; 3009  90 05

L300B:
        lda  #$40                       ; 300B  A9 40
        sta  OPD_SIGN                   ; 300D  8D 67 2D

L3010:
        jsr  X_TRACE_TOKEN              ; 3010  20 9D 2C
        jsr  X_FETCH                    ; 3013  20 C9 21
        jsr  X_TRACE_TOKEN              ; 3016  20 9D 2C
        clc                             ; 3019  18
        lda  #$02                       ; 301A  A9 02
        adc  IP                         ; 301C  65 65
        sta  IP                         ; 301E  85 65
        bcc  L3024                      ; 3020  90 02
        inc  IPH                        ; 3022  E6 66

L3024:
        jsr  L2D36                      ; 3024  20 36 2D
        lda  #$13                       ; 3027  A9 13
        sta  OPD                        ; 3029  8D 62 2D
        jmp  L3034                      ; 302C  4C 34 30

X_OPD_NUM_LIT:
        lda  #$30                       ; 302F  A9 30
        sta  OPD_SIGN                   ; 3031  8D 67 2D

L3034:
        lda  OPND                       ; 3034  A5 68
        sta  PTR1                       ; 3036  85 FB

L3038:
        lda  OPNDH                      ; 3038  A5 69
        sta  PTR1H                      ; 303A  85 FC
        ldy  #$00                       ; 303C  A0 00

L303E:
        lda  (PTR1),y                   ; 303E  B1 FB
        sta  OPD_PIC,y                  ; 3040  99 68 2D
        iny                             ; 3043  C8
        cpy  #$03                       ; 3044  C0 03
        bne  L303E                      ; 3046  D0 F6
        clc                             ; 3048  18
        lda  #$04                       ; 3049  A9 04
        adc  PTR1                       ; 304B  65 FB
        sta  PTR1                       ; 304D  85 FB
        bcc  L3053                      ; 304F  90 02
        inc  PTR1H                      ; 3051  E6 FC

L3053:
        lda  PTR1                       ; 3053  A5 FB
        sta  OPD_ADDR                   ; 3055  8D 63 2D
        lda  PTR1H                      ; 3058  A5 FC
        sta  D2D64                      ; 305A  8D 64 2D
        lda  #$00                       ; 305D  A9 00
        cmp  D2D6A                      ; 305F  CD 6A 2D
        beq  L30BB                      ; 3062  F0 57
        bcs  L3068                      ; 3064  B0 02
        bcc  L3068                      ; 3066  90 00

L3068:
        lda  #<LIT_BUF                  ; 3068  A9 7E
        sta  PTR2                       ; 306A  85 FD
        lda  #>LIT_BUF                  ; 306C  A9 2D
        sta  PTR2H                      ; 306E  85 FE
        lda  PTR2                       ; 3070  A5 FD
        sta  OPD_ADDR                   ; 3072  8D 63 2D
        lda  PTR2H                      ; 3075  A5 FE
        sta  D2D64                      ; 3077  8D 64 2D
        lda  #$00                       ; 307A  A9 00
        cmp  D2D69                      ; 307C  CD 69 2D
        beq  L30A9                      ; 307F  F0 28
        bcs  L3085                      ; 3081  B0 02
        bcc  L3085                      ; 3083  90 00

L3085:
        ldy  #$00                       ; 3085  A0 00

L3087:
        lda  (PTR1),y                   ; 3087  B1 FB
        sta  (PTR2),y                   ; 3089  91 FD
        iny                             ; 308B  C8
        cpy  D2D69                      ; 308C  CC 69 2D
        bne  L3087                      ; 308F  D0 F6
        clc                             ; 3091  18
        lda  D2D69                      ; 3092  AD 69 2D
        adc  PTR1                       ; 3095  65 FB
        sta  PTR1                       ; 3097  85 FB
        bcc  L309D                      ; 3099  90 02
        inc  PTR1H                      ; 309B  E6 FC

L309D:
        clc                             ; 309D  18
        lda  D2D69                      ; 309E  AD 69 2D
        adc  PTR2                       ; 30A1  65 FD
        sta  PTR2                       ; 30A3  85 FD
        bcc  L30A9                      ; 30A5  90 02
        inc  PTR2H                      ; 30A7  E6 FE

L30A9:
        inc  PTR1                       ; 30A9  E6 FB
        bne  L30AF                      ; 30AB  D0 02
        inc  PTR1H                      ; 30AD  E6 FC

L30AF:
        ldy  #$00                       ; 30AF  A0 00

L30B1:
        lda  (PTR1),y                   ; 30B1  B1 FB
        sta  (PTR2),y                   ; 30B3  91 FD
        iny                             ; 30B5  C8
        cpy  D2D6A                      ; 30B6  CC 6A 2D
        bne  L30B1                      ; 30B9  D0 F6

L30BB:
        lda  K_WORD_0                   ; 30BB  AD 0F 17
        sta  OPD_SIZE                   ; 30BE  8D 65 2D
        lda  K_WORD_0+1                 ; 30C1  AD 10 17
        sta  D2D66                      ; 30C4  8D 66 2D
        clc                             ; 30C7  18
        lda  D2D69                      ; 30C8  AD 69 2D
        adc  OPD_SIZE                   ; 30CB  6D 65 2D
        sta  OPD_SIZE                   ; 30CE  8D 65 2D
        bcc  L30D6                      ; 30D1  90 03
        inc  D2D66                      ; 30D3  EE 66 2D

L30D6:
        clc                             ; 30D6  18
        lda  D2D6A                      ; 30D7  AD 6A 2D
        adc  OPD_SIZE                   ; 30DA  6D 65 2D
        sta  OPD_SIZE                   ; 30DD  8D 65 2D
        bcc  L30E5                      ; 30E0  90 03
        inc  D2D66                      ; 30E2  EE 66 2D

L30E5:
        rts                             ; 30E5  60

X_OPD_ALNUM_LIT:
        lda  #$35                       ; 30E6  A9 35
        sta  OPD                        ; 30E8  8D 62 2D
        lda  #$01                       ; 30EB  A9 01
        sta  D2D7D                      ; 30ED  8D 7D 2D
        lda  #$00                       ; 30F0  A9 00
        sta  OPD_PIC                    ; 30F2  8D 68 2D
        lda  K_WORD_0                   ; 30F5  AD 0F 17
        sta  OPD_SIZE                   ; 30F8  8D 65 2D
        lda  K_WORD_0+1                 ; 30FB  AD 10 17
        sta  D2D66                      ; 30FE  8D 66 2D
        lda  #<LIT_BUF                  ; 3101  A9 7E
        sta  PTR2                       ; 3103  85 FD
        lda  #>LIT_BUF                  ; 3105  A9 2D
        sta  PTR2H                      ; 3107  85 FE
        lda  PTR2                       ; 3109  A5 FD
        sta  OPD_ADDR                   ; 310B  8D 63 2D
        lda  PTR2H                      ; 310E  A5 FE
        sta  D2D64                      ; 3110  8D 64 2D
        lda  OPND                       ; 3113  A5 68
        sta  PTR1                       ; 3115  85 FB
        lda  OPNDH                      ; 3117  A5 69
        sta  PTR1H                      ; 3119  85 FC

L311B:
        ldy  #$00                       ; 311B  A0 00

L311D:
        lda  (PTR1),y                   ; 311D  B1 FB
        sta  D2D78,y                    ; 311F  99 78 2D
        iny                             ; 3122  C8
        cpy  #$03                       ; 3123  C0 03
        bne  L311D                      ; 3125  D0 F6
        clc                             ; 3127  18
        lda  #$05                       ; 3128  A9 05
        adc  PTR1                       ; 312A  65 FB
        sta  PTR1                       ; 312C  85 FB
        bcc  L3132                      ; 312E  90 02
        inc  PTR1H                      ; 3130  E6 FC

L3132:
        clc                             ; 3132  18
        lda  D2D7A                      ; 3133  AD 7A 2D
        adc  OPD_SIZE                   ; 3136  6D 65 2D
        sta  OPD_SIZE                   ; 3139  8D 65 2D
        bcc  L3141                      ; 313C  90 03
        inc  D2D66                      ; 313E  EE 66 2D

L3141:
        ldy  #$00                       ; 3141  A0 00

L3143:
        lda  (PTR1),y                   ; 3143  B1 FB
        sta  (PTR2),y                   ; 3145  91 FD
        iny                             ; 3147  C8
        cpy  D2D7A                      ; 3148  CC 7A 2D
        bne  L3143                      ; 314B  D0 F6
        clc                             ; 314D  18
        lda  D2D7A                      ; 314E  AD 7A 2D
        adc  PTR2                       ; 3151  65 FD
        sta  PTR2                       ; 3153  85 FD
        lda  D2D7B                      ; 3155  AD 7B 2D
        adc  PTR2H                      ; 3158  65 FE
        sta  PTR2H                      ; 315A  85 FE
        lda  #$01                       ; 315C  A9 01
        cmp  D2D79                      ; 315E  CD 79 2D
        beq  L3172                      ; 3161  F0 0F
        bcs  L3173                      ; 3163  B0 0E
        bcc  L3167                      ; 3165  90 00

L3167:
        lda  #$03                       ; 3167  A9 03
        cmp  D2D79                      ; 3169  CD 79 2D
        beq  L3172                      ; 316C  F0 04
        bcs  L3173                      ; 316E  B0 03
        bcc  L3173                      ; 3170  90 01

L3172:
        rts                             ; 3172  60

L3173:
        lda  PTR2                       ; 3173  A5 FD
        sta  D2D7B                      ; 3175  8D 7B 2D
        lda  PTR2H                      ; 3178  A5 FE
        sta  D2D7C                      ; 317A  8D 7C 2D
        jsr  X_FETCH                    ; 317D  20 C9 21
        clc                             ; 3180  18
        lda  #$02                       ; 3181  A9 02
        adc  IP                         ; 3183  65 65
        sta  IP                         ; 3185  85 65
        bcc  L318B                      ; 3187  90 02
        inc  IPH                        ; 3189  E6 66

L318B:
        lda  D2D7B                      ; 318B  AD 7B 2D
        sta  PTR2                       ; 318E  85 FD
        lda  D2D7C                      ; 3190  AD 7C 2D
        sta  PTR2H                      ; 3193  85 FE
        lda  OPND                       ; 3195  A5 68
        sta  PTR1                       ; 3197  85 FB
        lda  OPNDH                      ; 3199  A5 69
        sta  PTR1H                      ; 319B  85 FC
        jmp  L311B                      ; 319D  4C 1B 31

X_OPD_DATA:
        jsr  X_PIC_INFO                 ; 31A0  20 01 32
        rts                             ; 31A3  60

X_OPD_FILE:
        lda  OPD_ADDR                   ; 31A4  AD 63 2D
        sta  PTR1                       ; 31A7  85 FB
        lda  D2D64                      ; 31A9  AD 64 2D
        sta  PTR1H                      ; 31AC  85 FC
        lda  PTR1                       ; 31AE  A5 FB
        sta  D5361                      ; 31B0  8D 61 53
        lda  PTR1H                      ; 31B3  A5 FC
        sta  D5362                      ; 31B5  8D 62 53
        lda  #<SEQ_FCB                  ; 31B8  A9 E3
        sta  PTR2                       ; 31BA  85 FD
        lda  #>SEQ_FCB                  ; 31BC  A9 19
        sta  PTR2H                      ; 31BE  85 FE
        ldy  #$00                       ; 31C0  A0 00

L31C2:
        lda  (PTR1),y                   ; 31C2  B1 FB
        sta  (PTR2),y                   ; 31C4  91 FD
        iny                             ; 31C6  C8
        cpy  #$31                       ; 31C7  C0 31
        bne  L31C2                      ; 31C9  D0 F7
        lda  SEQ_FCB+2                  ; 31CB  AD E5 19
        sta  OPD_ADDR                   ; 31CE  8D 63 2D
        lda  SEQ_FCB+3                  ; 31D1  AD E6 19
        sta  D2D64                      ; 31D4  8D 64 2D
        lda  K_WORD_9999+1              ; 31D7  AD 14 17
        cmp  D2D66                      ; 31DA  CD 66 2D
        beq  L31E3                      ; 31DD  F0 04
        bcs  L31EF                      ; 31DF  B0 0E
        bcc  L3219                      ; 31E1  90 36

L31E3:
        lda  K_WORD_9999                ; 31E3  AD 13 17
        cmp  OPD_SIZE                   ; 31E6  CD 65 2D
        beq  L31EF                      ; 31E9  F0 04
        bcs  L31EF                      ; 31EB  B0 02
        bcc  L3219                      ; 31ED  90 2A

L31EF:
        lda  SEQ_FCB_MODE               ; 31EF  AD E7 19
        sta  OPD_SIZE                   ; 31F2  8D 65 2D
        lda  SEQ_FCB_MODE+1             ; 31F5  AD E8 19
        sta  D2D66                      ; 31F8  8D 66 2D

X_OPD_INDEX:
        lda  #$00                       ; 31FB  A9 00
        sta  OPD_PIC                    ; 31FD  8D 68 2D
        rts                             ; 3200  60

; X_PIC_INFO: entry info (+3) > 9999 is a PIC pointer: copy its 5-byte
; header to OPD_PIC, size = PIC size (byte for $B5/$C5, else word).
; Info <= 9999 is a group / table-element length: no PIC (alphanumeric).
; So an elementary OCCURS item ($45, info = element length) is treated
; as alphanumeric; items inside an OCCURS group ($55) keep their PIC.
X_PIC_INFO:
        lda  K_WORD_9999+1              ; 3201  AD 14 17
        cmp  D2D66                      ; 3204  CD 66 2D
        beq  L320D                      ; 3207  F0 04
        bcs  L3278                      ; 3209  B0 6D
        bcc  L3219                      ; 320B  90 0C

L320D:
        lda  K_WORD_9999                ; 320D  AD 13 17
        cmp  OPD_SIZE                   ; 3210  CD 65 2D
        beq  L3278                      ; 3213  F0 63
        bcs  L3278                      ; 3215  B0 61
        bcc  L3219                      ; 3217  90 00

L3219:
        lda  OPD_SIZE                   ; 3219  AD 65 2D
        sta  PTR1                       ; 321C  85 FB
        lda  D2D66                      ; 321E  AD 66 2D
        sta  PTR1H                      ; 3221  85 FC
        lda  PTR1                       ; 3223  A5 FB
        sta  D2D60                      ; 3225  8D 60 2D
        lda  PTR1H                      ; 3228  A5 FC
        sta  D2D61                      ; 322A  8D 61 2D
        ldy  #$00                       ; 322D  A0 00

L322F:
        lda  (PTR1),y                   ; 322F  B1 FB
        sta  OPD_PIC,y                  ; 3231  99 68 2D
        iny                             ; 3234  C8
        cpy  #$05                       ; 3235  C0 05
        bne  L322F                      ; 3237  D0 F6
        lda  #$B5                       ; 3239  A9 B5
        cmp  OPD_PIC                    ; 323B  CD 68 2D
        beq  L324F                      ; 323E  F0 0F
        bcs  L3244                      ; 3240  B0 02
        bcc  L3244                      ; 3242  90 00

L3244:
        lda  #$C5                       ; 3244  A9 C5
        cmp  OPD_PIC                    ; 3246  CD 68 2D
        beq  L324F                      ; 3249  F0 04
        bcs  L326B                      ; 324B  B0 1E
        bcc  L326B                      ; 324D  90 1C

L324F:
        lda  K_WORD_0                   ; 324F  AD 0F 17
        sta  OPD_SIZE                   ; 3252  8D 65 2D
        lda  K_WORD_0+1                 ; 3255  AD 10 17
        sta  D2D66                      ; 3258  8D 66 2D
        clc                             ; 325B  18
        lda  D2D69                      ; 325C  AD 69 2D
        adc  OPD_SIZE                   ; 325F  6D 65 2D
        sta  OPD_SIZE                   ; 3262  8D 65 2D
        bcc  L326A                      ; 3265  90 03
        inc  D2D66                      ; 3267  EE 66 2D

L326A:
        rts                             ; 326A  60

L326B:
        lda  D2D69                      ; 326B  AD 69 2D
        sta  OPD_SIZE                   ; 326E  8D 65 2D
        lda  D2D6A                      ; 3271  AD 6A 2D
        sta  D2D66                      ; 3274  8D 66 2D
        rts                             ; 3277  60

L3278:
        lda  #$00                       ; 3278  A9 00
        sta  OPD_PIC                    ; 327A  8D 68 2D
        rts                             ; 327D  60

; ----------------------------------------------------------------------
;  X_SUBSCRIPT: '(' sub [sub...] ')'.  Each subscript is a numeric
;  literal, a data name or an INDEXED BY name ($85: its cell holds the
;  byte offset).  Values are checked against the descriptor's ASCII count
;  (4 digits); a negative or too large value prints **SUBSCRIPT OUT OF
;  RANGE and ends the program.  The address is base + (n-1) * element
;  size, walking enclosing descriptors for nested tables.
; ----------------------------------------------------------------------
X_SUBSCRIPT:
        lda  #<D2EE0                    ; 327E  A9 E0
        sta  D2EF8                      ; 3280  8D F8 2E
        lda  #>D2EE0                    ; 3283  A9 2E
        sta  D2EF9                      ; 3285  8D F9 2E
        jsr  X_FETCH                    ; 3288  20 C9 21
        jsr  X_TRACE_TOKEN              ; 328B  20 9D 2C

L328E:
        jsr  X_FETCH                    ; 328E  20 C9 21
        lda  D2EF8                      ; 3291  AD F8 2E
        sta  PTR2                       ; 3294  85 FD
        lda  D2EF9                      ; 3296  AD F9 2E
        sta  PTR2H                      ; 3299  85 FE
        clc                             ; 329B  18
        lda  #$06                       ; 329C  A9 06
        adc  PTR2                       ; 329E  65 FD
        sta  PTR2                       ; 32A0  85 FD
        bcc  L32A6                      ; 32A2  90 02
        inc  PTR2H                      ; 32A4  E6 FE

L32A6:
        lda  K_RPAREN                   ; 32A6  AD 9B 0F
        cmp  VERB                       ; 32A9  C5 67
        beq  L32C1                      ; 32AB  F0 14
        bcs  L32B1                      ; 32AD  B0 02
        bcc  L32B1                      ; 32AF  90 00

L32B1:
        jsr  L3539                      ; 32B1  20 39 35
        lda  PTR2                       ; 32B4  A5 FD
        sta  D2EF8                      ; 32B6  8D F8 2E
        lda  PTR2H                      ; 32B9  A5 FE
        sta  D2EF9                      ; 32BB  8D F9 2E
        jmp  L328E                      ; 32BE  4C 8E 32

L32C1:
        jsr  X_TRACE_TOKEN              ; 32C1  20 9D 2C
        lda  #$01                       ; 32C4  A9 01
        sta  D2EFA                      ; 32C6  8D FA 2E

L32C9:
        sec                             ; 32C9  38
        lda  PTR2                       ; 32CA  A5 FD
        sbc  #$06                       ; 32CC  E9 06
        sta  PTR2                       ; 32CE  85 FD
        bcs  L32D4                      ; 32D0  B0 02
        dec  PTR2H                      ; 32D2  C6 FE

L32D4:
        ldy  #$00                       ; 32D4  A0 00

L32D6:
        lda  (PTR2),y                   ; 32D6  B1 FD
        sta  D2EFE,y                    ; 32D8  99 FE 2E
        iny                             ; 32DB  C8
        cpy  #$06                       ; 32DC  C0 06
        bne  L32D6                      ; 32DE  D0 F6
        lda  #$FF                       ; 32E0  A9 FF
        cmp  D2EFE                      ; 32E2  CD FE 2E
        beq  L32EB                      ; 32E5  F0 04
        bcs  L32EC                      ; 32E7  B0 03
        bcc  L32EC                      ; 32E9  90 01

L32EB:
        rts                             ; 32EB  60

L32EC:
        lda  #$01                       ; 32EC  A9 01
        cmp  D2EFA                      ; 32EE  CD FA 2E
        beq  L32F7                      ; 32F1  F0 04
        bcs  L3327                      ; 32F3  B0 32
        bcc  L3327                      ; 32F5  90 30

L32F7:
        dec  D2EFA                      ; 32F7  CE FA 2E
        lda  OPD_ADDR                   ; 32FA  AD 63 2D
        sta  PTR1                       ; 32FD  85 FB
        lda  D2D64                      ; 32FF  AD 64 2D
        sta  PTR1H                      ; 3302  85 FC
        ldy  #$00                       ; 3304  A0 00

L3306:
        lda  (PTR1),y                   ; 3306  B1 FB
        sta  D2ED4,y                    ; 3308  99 D4 2E
        iny                             ; 330B  C8
        cpy  #$0A                       ; 330C  C0 0A
        bne  L3306                      ; 330E  D0 F6
        lda  D2ED4                      ; 3310  AD D4 2E
        sta  OPD_ADDR                   ; 3313  8D 63 2D
        lda  D2ED5                      ; 3316  AD D5 2E
        sta  D2D64                      ; 3319  8D 64 2D
        lda  #$55                       ; 331C  A9 55
        cmp  OPD                        ; 331E  CD 62 2D
        beq  L3327                      ; 3321  F0 04
        bcs  L3350                      ; 3323  B0 2B
        bcc  L3350                      ; 3325  90 29

L3327:
        lda  D2ED6                      ; 3327  AD D6 2E
        sta  PTR1                       ; 332A  85 FB
        lda  D2ED7                      ; 332C  AD D7 2E
        sta  PTR1H                      ; 332F  85 FC

L3331:
        ldy  #$00                       ; 3331  A0 00

L3333:
        lda  (PTR1),y                   ; 3333  B1 FB
        sta  D2ED4,y                    ; 3335  99 D4 2E
        iny                             ; 3338  C8
        cpy  #$0A                       ; 3339  C0 0A
        bne  L3333                      ; 333B  D0 F6
        clc                             ; 333D  18
        lda  D2ED4                      ; 333E  AD D4 2E
        adc  OPD_ADDR                   ; 3341  6D 63 2D
        sta  OPD_ADDR                   ; 3344  8D 63 2D
        lda  D2ED5                      ; 3347  AD D5 2E
        adc  D2D64                      ; 334A  6D 64 2D
        sta  D2D64                      ; 334D  8D 64 2D

L3350:
        lda  #$85                       ; 3350  A9 85
        cmp  D2EFE                      ; 3352  CD FE 2E
        beq  L337A                      ; 3355  F0 23
        bcs  L335B                      ; 3357  B0 02
        bcc  L335B                      ; 3359  90 00

L335B:
        lda  PTR2                       ; 335B  A5 FD
        sta  D2EF8                      ; 335D  8D F8 2E
        lda  PTR2H                      ; 3360  A5 FE
        sta  D2EF9                      ; 3362  8D F9 2E
        lda  D2F01                      ; 3365  AD 01 2F
        sta  PTR1                       ; 3368  85 FB
        lda  D2F02                      ; 336A  AD 02 2F
        sta  PTR1H                      ; 336D  85 FC
        lda  #$35                       ; 336F  A9 35
        cmp  D2EFE                      ; 3371  CD FE 2E
        beq  L33E1                      ; 3374  F0 6B
        bcs  L33C1                      ; 3376  B0 49
        bcc  L33C1                      ; 3378  90 47

L337A:
        lda  D2EFF                      ; 337A  AD FF 2E
        sta  PTR1                       ; 337D  85 FB
        lda  D2F00                      ; 337F  AD 00 2F
        sta  PTR1H                      ; 3382  85 FC
        ldy  #$00                       ; 3384  A0 00

L3386:
        lda  (PTR1),y                   ; 3386  B1 FB
        sta  D2EDE,y                    ; 3388  99 DE 2E
        iny                             ; 338B  C8
        cpy  #$02                       ; 338C  C0 02
        bne  L3386                      ; 338E  D0 F6
        clc                             ; 3390  18
        lda  D2EDE                      ; 3391  AD DE 2E
        adc  OPD_ADDR                   ; 3394  6D 63 2D
        sta  OPD_ADDR                   ; 3397  8D 63 2D
        lda  D2EDF                      ; 339A  AD DF 2E
        adc  D2D64                      ; 339D  6D 64 2D
        sta  D2D64                      ; 33A0  8D 64 2D
        lda  LINE_LEN_HI+2              ; 33A3  AD 90 0F
        cmp  D2EDF                      ; 33A6  CD DF 2E
        beq  L33AF                      ; 33A9  F0 04
        bcs  L33BE                      ; 33AB  B0 11
        bcc  L33BE                      ; 33AD  90 0F

L33AF:
        lda  LINE_LEN_HI+1              ; 33AF  AD 8F 0F
        cmp  D2EDE                      ; 33B2  CD DE 2E
        beq  L33BB                      ; 33B5  F0 04
        bcs  L33BE                      ; 33B7  B0 05
        bcc  L33BE                      ; 33B9  90 03

L33BB:
        jmp  X_SUBSCRIPT_ERROR          ; 33BB  4C 8D 34

L33BE:
        jmp  L32C9                      ; 33BE  4C C9 32

L33C1:
        inc  PTR1                       ; 33C1  E6 FB
        bne  L33C7                      ; 33C3  D0 02
        inc  PTR1H                      ; 33C5  E6 FC

L33C7:
        ldy  #$00                       ; 33C7  A0 00

L33C9:
        lda  (PTR1),y                   ; 33C9  B1 FB
        sta  D2F04,y                    ; 33CB  99 04 2F
        iny                             ; 33CE  C8
        cpy  #$01                       ; 33CF  C0 01
        bne  L33C9                      ; 33D1  D0 F6
        clc                             ; 33D3  18
        lda  #$03                       ; 33D4  A9 03
        adc  PTR1                       ; 33D6  65 FB
        sta  PTR1                       ; 33D8  85 FB
        bcc  L33DE                      ; 33DA  90 02
        inc  PTR1H                      ; 33DC  E6 FC

L33DE:
        jmp  L3402                      ; 33DE  4C 02 34

L33E1:
        clc                             ; 33E1  18
        lda  #$02                       ; 33E2  A9 02
        adc  PTR1                       ; 33E4  65 FB
        sta  PTR1                       ; 33E6  85 FB
        bcc  L33EC                      ; 33E8  90 02
        inc  PTR1H                      ; 33EA  E6 FC

L33EC:
        ldy  #$00                       ; 33EC  A0 00

L33EE:
        lda  (PTR1),y                   ; 33EE  B1 FB
        sta  D2F04,y                    ; 33F0  99 04 2F
        iny                             ; 33F3  C8
        cpy  #$01                       ; 33F4  C0 01
        bne  L33EE                      ; 33F6  D0 F6
        lda  D2EFF                      ; 33F8  AD FF 2E
        sta  PTR1                       ; 33FB  85 FB
        lda  D2F00                      ; 33FD  AD 00 2F
        sta  PTR1H                      ; 3400  85 FC

L3402:
        ldy  #$00                       ; 3402  A0 00

L3404:
        lda  (PTR1),y                   ; 3404  B1 FB
        sta  D2E08,y                    ; 3406  99 08 2E
        iny                             ; 3409  C8
        cpy  D2F04                      ; 340A  CC 04 2F
        bne  L3404                      ; 340D  D0 F5
        lda  D2E08                      ; 340F  AD 08 2E
        cmp  #$50                       ; 3412  C9 50
        beq  X_SUBSCRIPT_ERROR          ; 3414  F0 77
        bcs  X_SUBSCRIPT_ERROR          ; 3416  B0 75
        bcc  L341A                      ; 3418  90 00

L341A:
        lda  #$0F                       ; 341A  A9 0F
        and  D2E08                      ; 341C  2D 08 2E
        sta  D2E08                      ; 341F  8D 08 2E
        lda  #$30                       ; 3422  A9 30
        ora  D2E08                      ; 3424  0D 08 2E
        sta  D2E08                      ; 3427  8D 08 2E
        lda  D2F04                      ; 342A  AD 04 2F
        cmp  #$04                       ; 342D  C9 04
        beq  L3478                      ; 342F  F0 47

L3431:
        bcs  L3438                      ; 3431  B0 05
        bcc  L3435                      ; 3433  90 00

L3435:
        jmp  L3511                      ; 3435  4C 11 35

L3438:
        lda  D2F04                      ; 3438  AD 04 2F
        sta  RESULT                     ; 343B  85 28
        sec                             ; 343D  38
        lda  RESULT                     ; 343E  A5 28
        sbc  #$04                       ; 3440  E9 04
        sta  RESULT                     ; 3442  85 28
        ldy  #$00                       ; 3444  A0 00

L3446:
        lda  D2E08,y                    ; 3446  B9 08 2E
        cmp  NUMBUF,y                   ; 3449  D9 7B 0F
        beq  L3452                      ; 344C  F0 04
        bcs  X_SUBSCRIPT_ERROR          ; 344E  B0 3D
        bcc  X_SUBSCRIPT_ERROR          ; 3450  90 3B

L3452:
        iny                             ; 3452  C8
        cpy  RESULT                     ; 3453  C4 28
        bne  L3446                      ; 3455  D0 EF
        beq  L3459                      ; 3457  F0 00

L3459:
        lda  #<D2E08                    ; 3459  A9 08
        sta  PTR1                       ; 345B  85 FB
        lda  #>D2E08                    ; 345D  A9 2E
        sta  PTR1H                      ; 345F  85 FC
        clc                             ; 3461  18
        lda  RESULT                     ; 3462  A5 28
        adc  PTR1                       ; 3464  65 FB
        sta  PTR1                       ; 3466  85 FB
        bcc  L346C                      ; 3468  90 02
        inc  PTR1H                      ; 346A  E6 FC

L346C:
        ldy  #$00                       ; 346C  A0 00

L346E:
        lda  (PTR1),y                   ; 346E  B1 FB
        sta  D2E08,y                    ; 3470  99 08 2E
        iny                             ; 3473  C8
        cpy  #$04                       ; 3474  C0 04
        bne  L346E                      ; 3476  D0 F6

L3478:
        ldy  #$00                       ; 3478  A0 00

L347A:
        lda  D2E08,y                    ; 347A  B9 08 2E
        cmp  D2ED8,y                    ; 347D  D9 D8 2E
        beq  L3486                      ; 3480  F0 04
        bcs  X_SUBSCRIPT_ERROR          ; 3482  B0 09
        bcc  L34A6                      ; 3484  90 20

L3486:
        iny                             ; 3486  C8
        cpy  #$04                       ; 3487  C0 04
        bne  L347A                      ; 3489  D0 EF
        beq  L34A6                      ; 348B  F0 19

X_SUBSCRIPT_ERROR:
        lda  #<K_CR                     ; 348D  A9 A5
        sta  PTR1                       ; 348F  85 FB
        lda  #>K_CR                     ; 3491  A9 0F
        sta  PTR1H                      ; 3493  85 FC
        jsr  PRINT_LINE                 ; 3495  20 0B 1B
        lda  #<M2F08                    ; 3498  A9 08
        sta  PTR1                       ; 349A  85 FB
        lda  #>M2F08                    ; 349C  A9 2F
        sta  PTR1H                      ; 349E  85 FC
        jsr  PRINT_LINE                 ; 34A0  20 0B 1B
        jmp  X_PROGRAM_END              ; 34A3  4C DB 24

L34A6:
        lda  #<D2E08                    ; 34A6  A9 08
        sta  PTR1                       ; 34A8  85 FB
        lda  #>D2E08                    ; 34AA  A9 2E
        sta  PTR1H                      ; 34AC  85 FC
        lda  #<D2F06                    ; 34AE  A9 06
        sta  PTR2                       ; 34B0  85 FD
        lda  #>D2F06                    ; 34B2  A9 2F
        sta  PTR2H                      ; 34B4  85 FE
        lda  #$02                       ; 34B6  A9 02
        sta  TMP2A                      ; 34B8  85 2A
        jsr  PACK_BCD                   ; 34BA  20 61 1A
        lda  #<D2F05                    ; 34BD  A9 05
        sta  PTR1                       ; 34BF  85 FB
        lda  #>D2F05                    ; 34C1  A9 2F
        sta  PTR1H                      ; 34C3  85 FC
        jsr  BCD_TO_BIN                 ; 34C5  20 0A 08
        lda  K_WORD_0+1                 ; 34C8  AD 10 17
        cmp  PTR2H                      ; 34CB  C5 FE
        beq  L34D3                      ; 34CD  F0 04
        bcs  L34DE                      ; 34CF  B0 0D
        bcc  L34DE                      ; 34D1  90 0B

L34D3:
        lda  K_WORD_0                   ; 34D3  AD 0F 17
        cmp  PTR2                       ; 34D6  C5 FD
        beq  X_SUBSCRIPT_ERROR          ; 34D8  F0 B3
        bcs  L34DE                      ; 34DA  B0 02
        bcc  L34DE                      ; 34DC  90 00

L34DE:
        lda  PTR2                       ; 34DE  A5 FD
        bne  L34E4                      ; 34E0  D0 02
        dec  PTR2H                      ; 34E2  C6 FE

L34E4:
        dec  PTR2                       ; 34E4  C6 FD
        lda  D2EDC                      ; 34E6  AD DC 2E
        sta  PTR1                       ; 34E9  85 FB
        lda  D2EDD                      ; 34EB  AD DD 2E
        sta  PTR1H                      ; 34EE  85 FC
        jsr  MUL16                      ; 34F0  20 A6 0A
        clc                             ; 34F3  18
        lda  PTR2                       ; 34F4  A5 FD
        adc  OPD_ADDR                   ; 34F6  6D 63 2D
        sta  OPD_ADDR                   ; 34F9  8D 63 2D
        lda  PTR2H                      ; 34FC  A5 FE
        adc  D2D64                      ; 34FE  6D 64 2D
        sta  D2D64                      ; 3501  8D 64 2D
        lda  D2EF8                      ; 3504  AD F8 2E
        sta  PTR2                       ; 3507  85 FD
        lda  D2EF9                      ; 3509  AD F9 2E
        sta  PTR2H                      ; 350C  85 FE
        jmp  L32C9                      ; 350E  4C C9 32

L3511:
        lda  #<D2E08                    ; 3511  A9 08
        sta  PTR1                       ; 3513  85 FB
        lda  #<(L2C2D+1)                ; 3515  A9 2E
        sta  PTR1H                      ; 3517  85 FC
        lda  #<D2E2C                    ; 3519  A9 2C
        sta  PTR2                       ; 351B  85 FD
        lda  #>D2E2C                    ; 351D  A9 2E
        sta  PTR2H                      ; 351F  85 FE
        lda  D2F04                      ; 3521  AD 04 2F
        sta  RESULT                     ; 3524  85 28
        jsr  RJUST_DIGITS               ; 3526  20 14 1A
        ldy  #$00                       ; 3529  A0 00

L352B:
        lda  D2E2E,y                    ; 352B  B9 2E 2E
        sta  D2E08,y                    ; 352E  99 08 2E
        iny                             ; 3531  C8
        cpy  #$04                       ; 3532  C0 04
        bne  L352B                      ; 3534  D0 F5
        jmp  L3478                      ; 3536  4C 78 34

L3539:
        lda  #$0A                       ; 3539  A9 0A
        cmp  VERB                       ; 353B  C5 67
        beq  L3543                      ; 353D  F0 04
        bcs  L3579                      ; 353F  B0 38
        bcc  L3579                      ; 3541  90 36

L3543:
        jsr  X_TRACE_TOKEN              ; 3543  20 9D 2C
        clc                             ; 3546  18
        lda  #$02                       ; 3547  A9 02
        adc  IP                         ; 3549  65 65
        sta  IP                         ; 354B  85 65
        bcc  L3551                      ; 354D  90 02
        inc  IPH                        ; 354F  E6 66

L3551:
        lda  OPND                       ; 3551  A5 68
        sta  PTR1                       ; 3553  85 FB
        lda  OPNDH                      ; 3555  A5 69
        sta  PTR1H                      ; 3557  85 FC
        ldy  #$00                       ; 3559  A0 00

L355B:
        lda  (PTR1),y                   ; 355B  B1 FB
        sta  (PTR2),y                   ; 355D  91 FD
        iny                             ; 355F  C8
        cpy  #$06                       ; 3560  C0 06
        bne  L355B                      ; 3562  D0 F7
        ldy  #$00                       ; 3564  A0 00

L3566:
        lda  D2EFC,y                    ; 3566  B9 FC 2E
        cmp  (PTR2),y                   ; 3569  D1 FD
        beq  L3571                      ; 356B  F0 04
        bcs  L3578                      ; 356D  B0 09
        bcc  L3578                      ; 356F  90 07

L3571:
        iny                             ; 3571  C8
        cpy  #$01                       ; 3572  C0 01
        bne  L3566                      ; 3574  D0 F0
        beq  L358C                      ; 3576  F0 14

L3578:
        rts                             ; 3578  60

L3579:
        jsr  X_TRACE_TOKEN              ; 3579  20 9D 2C
        jsr  X_FETCH                    ; 357C  20 C9 21
        lda  D2EF8                      ; 357F  AD F8 2E
        sta  PTR2                       ; 3582  85 FD
        lda  D2EF9                      ; 3584  AD F9 2E
        sta  PTR2H                      ; 3587  85 FE
        jmp  L3543                      ; 3589  4C 43 35

L358C:
        clc                             ; 358C  18
        lda  #$03                       ; 358D  A9 03
        adc  PTR2                       ; 358F  65 FD
        sta  PTR2                       ; 3591  85 FD
        bcc  L3597                      ; 3593  90 02
        inc  PTR2H                      ; 3595  E6 FE

L3597:
        ldy  #$00                       ; 3597  A0 00

L3599:
        lda  a:PTR1,y                   ; 3599  B9 FB 00
        sta  (PTR2),y                   ; 359C  91 FD
        iny                             ; 359E  C8
        cpy  #$02                       ; 359F  C0 02
        bne  L3599                      ; 35A1  D0 F6
        sec                             ; 35A3  38
        lda  PTR2                       ; 35A4  A5 FD
        sbc  #$03                       ; 35A6  E9 03
        sta  PTR2                       ; 35A8  85 FD
        bcs  L35AE                      ; 35AA  B0 02
        dec  PTR2H                      ; 35AC  C6 FE

L35AE:
        rts                             ; 35AE  60

; X_MOVE_ONE: MOVE OPD_A to OPD by the receiver's PIC: none (group) or
; $D3 -> byte copy, left aligned, space filled; $B5/$C5 -> X_MOVE_NUMERIC;
; $A4/$E3 -> X_MOVE_ALPHA_EDIT.
X_MOVE_ONE:
        lda  #$00                       ; 35AF  A9 00
        cmp  OPD_PIC                    ; 35B1  CD 68 2D
        beq  L35E1                      ; 35B4  F0 2B
        bcs  L35BA                      ; 35B6  B0 02
        bcc  L35BA                      ; 35B8  90 00

L35BA:
        lda  #$D3                       ; 35BA  A9 D3
        cmp  OPD_PIC                    ; 35BC  CD 68 2D
        beq  L35E1                      ; 35BF  F0 20
        bcs  L35C5                      ; 35C1  B0 02
        bcc  L35C5                      ; 35C3  90 00

L35C5:
        lda  #$B5                       ; 35C5  A9 B5
        cmp  OPD_PIC                    ; 35C7  CD 68 2D
        beq  L35DB                      ; 35CA  F0 0F
        bcs  L35D0                      ; 35CC  B0 02
        bcc  L35D0                      ; 35CE  90 00

L35D0:
        lda  #$C5                       ; 35D0  A9 C5
        cmp  OPD_PIC                    ; 35D2  CD 68 2D
        beq  L35DB                      ; 35D5  F0 04
        bcs  L35DE                      ; 35D7  B0 05
        bcc  L35DE                      ; 35D9  90 03

L35DB:
        jmp  X_MOVE_NUMERIC             ; 35DB  4C 5F 39

L35DE:
        jmp  X_MOVE_ALPHA_EDIT          ; 35DE  4C E0 36

L35E1:
        lda  D2D56                      ; 35E1  AD 56 2D
        sta  PTR1                       ; 35E4  85 FB
        lda  D2D57                      ; 35E6  AD 57 2D
        sta  PTR1H                      ; 35E9  85 FC
        lda  OPD_ADDR                   ; 35EB  AD 63 2D
        sta  PTR2                       ; 35EE  85 FD
        lda  D2D64                      ; 35F0  AD 64 2D
        sta  PTR2H                      ; 35F3  85 FE
        lda  OPD_SIZE                   ; 35F5  AD 65 2D
        sta  D2E74                      ; 35F8  8D 74 2E
        lda  D2D66                      ; 35FB  AD 66 2D
        sta  D2E75                      ; 35FE  8D 75 2E
        lda  D2D59                      ; 3601  AD 59 2D
        cmp  D2E75                      ; 3604  CD 75 2E
        beq  L360D                      ; 3607  F0 04
        bcs  L3619                      ; 3609  B0 0E
        bcc  L3670                      ; 360B  90 63

L360D:
        lda  D2D58                      ; 360D  AD 58 2D
        cmp  D2E74                      ; 3610  CD 74 2E
        beq  L3619                      ; 3613  F0 04
        bcs  L3619                      ; 3615  B0 02
        bcc  L3670                      ; 3617  90 57

L3619:
        lda  D2E75                      ; 3619  AD 75 2E
        cmp  D43DC                      ; 361C  CD DC 43
        beq  L3625                      ; 361F  F0 04
        bcs  L363E                      ; 3621  B0 1B
        bcc  L3631                      ; 3623  90 0C

L3625:
        lda  D2E74                      ; 3625  AD 74 2E
        cmp  D43DB                      ; 3628  CD DB 43
        beq  L3631                      ; 362B  F0 04
        bcs  L363E                      ; 362D  B0 0F
        bcc  L3631                      ; 362F  90 00

L3631:
        ldy  #$00                       ; 3631  A0 00

L3633:
        lda  (PTR1),y                   ; 3633  B1 FB
        sta  (PTR2),y                   ; 3635  91 FD
        iny                             ; 3637  C8
        cpy  D2E74                      ; 3638  CC 74 2E
        bne  L3633                      ; 363B  D0 F6
        rts                             ; 363D  60

L363E:
        sec                             ; 363E  38
        lda  D2E74                      ; 363F  AD 74 2E
        sbc  #$FF                       ; 3642  E9 FF
        sta  D2E74                      ; 3644  8D 74 2E
        bcs  L364C                      ; 3647  B0 03
        dec  D2E75                      ; 3649  CE 75 2E

L364C:
        ldy  #$00                       ; 364C  A0 00

L364E:
        lda  (PTR1),y                   ; 364E  B1 FB
        sta  (PTR2),y                   ; 3650  91 FD
        iny                             ; 3652  C8
        cpy  #$FF                       ; 3653  C0 FF
        bne  L364E                      ; 3655  D0 F7
        clc                             ; 3657  18
        lda  #$FF                       ; 3658  A9 FF
        adc  PTR1                       ; 365A  65 FB
        sta  PTR1                       ; 365C  85 FB
        bcc  L3662                      ; 365E  90 02
        inc  PTR1H                      ; 3660  E6 FC

L3662:
        clc                             ; 3662  18
        lda  #$FF                       ; 3663  A9 FF
        adc  PTR2                       ; 3665  65 FD
        sta  PTR2                       ; 3667  85 FD
        bcc  L366D                      ; 3669  90 02
        inc  PTR2H                      ; 366B  E6 FE

L366D:
        jmp  L3619                      ; 366D  4C 19 36

L3670:
        lda  K_SPACE                    ; 3670  AD 92 0F
        sta  RESULT                     ; 3673  85 28
        lda  D2D58                      ; 3675  AD 58 2D
        sta  D2E76                      ; 3678  8D 76 2E
        lda  D2D59                      ; 367B  AD 59 2D
        sta  D2E77                      ; 367E  8D 77 2E

L3681:
        ldy  #$00                       ; 3681  A0 00

L3683:
        lda  (PTR1),y                   ; 3683  B1 FB
        sta  (PTR2),y                   ; 3685  91 FD
        iny                             ; 3687  C8
        cpy  #$01                       ; 3688  C0 01
        bne  L3683                      ; 368A  D0 F7
        inc  PTR1                       ; 368C  E6 FB
        bne  L3692                      ; 368E  D0 02
        inc  PTR1H                      ; 3690  E6 FC

L3692:
        inc  PTR2                       ; 3692  E6 FD
        bne  L3698                      ; 3694  D0 02
        inc  PTR2H                      ; 3696  E6 FE

L3698:
        lda  D2E74                      ; 3698  AD 74 2E
        bne  L36A0                      ; 369B  D0 03
        dec  D2E75                      ; 369D  CE 75 2E

L36A0:
        dec  D2E74                      ; 36A0  CE 74 2E
        lda  D2E76                      ; 36A3  AD 76 2E
        bne  L36AB                      ; 36A6  D0 03
        dec  D2E77                      ; 36A8  CE 77 2E

L36AB:
        dec  D2E76                      ; 36AB  CE 76 2E
        lda  D2E76                      ; 36AE  AD 76 2E
        bne  L3681                      ; 36B1  D0 CE
        lda  D2E77                      ; 36B3  AD 77 2E
        bne  L3681                      ; 36B6  D0 C9

L36B8:
        ldy  #$00                       ; 36B8  A0 00

L36BA:
        lda  a:RESULT,y                 ; 36BA  B9 28 00
        sta  (PTR2),y                   ; 36BD  91 FD
        iny                             ; 36BF  C8
        cpy  #$01                       ; 36C0  C0 01
        bne  L36BA                      ; 36C2  D0 F6
        inc  PTR2                       ; 36C4  E6 FD
        bne  L36CA                      ; 36C6  D0 02
        inc  PTR2H                      ; 36C8  E6 FE

L36CA:
        lda  D2E74                      ; 36CA  AD 74 2E
        bne  L36D2                      ; 36CD  D0 03
        dec  D2E75                      ; 36CF  CE 75 2E

L36D2:
        dec  D2E74                      ; 36D2  CE 74 2E
        lda  D2E74                      ; 36D5  AD 74 2E
        bne  L36B8                      ; 36D8  D0 DE
        lda  D2E75                      ; 36DA  AD 75 2E
        bne  L36B8                      ; 36DD  D0 D9
        rts                             ; 36DF  60

X_MOVE_ALPHA_EDIT:
        jsr  X_EDIT_TEMPLATE            ; 36E0  20 91 37
        lda  K_SLASH                    ; 36E3  AD 93 0F
        sta  TMP29                      ; 36E6  85 29
        lda  K_ZERO                     ; 36E8  AD A2 0F
        sta  TMP2A                      ; 36EB  85 2A
        lda  D2D56                      ; 36ED  AD 56 2D
        sta  PTR1                       ; 36F0  85 FB
        lda  D2D57                      ; 36F2  AD 57 2D
        sta  PTR1H                      ; 36F5  85 FC
        lda  OPD_ADDR                   ; 36F7  AD 63 2D
        sta  PTR2                       ; 36FA  85 FD
        lda  D2D64                      ; 36FC  AD 64 2D
        sta  PTR2H                      ; 36FF  85 FE
        lda  D2D69                      ; 3701  AD 69 2D
        sta  D2E74                      ; 3704  8D 74 2E
        lda  D2D6A                      ; 3707  AD 6A 2D
        sta  D2E75                      ; 370A  8D 75 2E
        lda  D2D59                      ; 370D  AD 59 2D
        cmp  D2E75                      ; 3710  CD 75 2E
        beq  L3719                      ; 3713  F0 04
        bcs  L3728                      ; 3715  B0 11
        bcc  L3725                      ; 3717  90 0C

L3719:
        lda  D2D58                      ; 3719  AD 58 2D
        cmp  D2E74                      ; 371C  CD 74 2E
        beq  L3728                      ; 371F  F0 07
        bcs  L3728                      ; 3721  B0 05
        bcc  L3725                      ; 3723  90 00

L3725:
        jmp  L388E                      ; 3725  4C 8E 38

L3728:
        ldy  #$00                       ; 3728  A0 00

L372A:
        lda  a:RESULT,y                 ; 372A  B9 28 00
        cmp  (PTR2),y                   ; 372D  D1 FD
        beq  L3735                      ; 372F  F0 04
        bcs  L373C                      ; 3731  B0 09
        bcc  L373C                      ; 3733  90 07

L3735:
        iny                             ; 3735  C8
        cpy  #$01                       ; 3736  C0 01
        bne  L372A                      ; 3738  D0 F0
        beq  L3775                      ; 373A  F0 39

L373C:
        ldy  #$00                       ; 373C  A0 00

L373E:
        lda  a:TMP29,y                  ; 373E  B9 29 00
        cmp  (PTR2),y                   ; 3741  D1 FD
        beq  L3749                      ; 3743  F0 04
        bcs  L3750                      ; 3745  B0 09
        bcc  L3750                      ; 3747  90 07

L3749:
        iny                             ; 3749  C8
        cpy  #$01                       ; 374A  C0 01
        bne  L373E                      ; 374C  D0 F0
        beq  L3775                      ; 374E  F0 25

L3750:
        ldy  #$00                       ; 3750  A0 00

L3752:
        lda  a:TMP2A,y                  ; 3752  B9 2A 00
        cmp  (PTR2),y                   ; 3755  D1 FD
        beq  L375D                      ; 3757  F0 04
        bcs  L3764                      ; 3759  B0 09
        bcc  L3764                      ; 375B  90 07

L375D:
        iny                             ; 375D  C8
        cpy  #$01                       ; 375E  C0 01
        bne  L3752                      ; 3760  D0 F0
        beq  L3775                      ; 3762  F0 11

L3764:
        ldy  #$00                       ; 3764  A0 00

L3766:
        lda  (PTR1),y                   ; 3766  B1 FB
        sta  (PTR2),y                   ; 3768  91 FD
        iny                             ; 376A  C8
        cpy  #$01                       ; 376B  C0 01
        bne  L3766                      ; 376D  D0 F7
        inc  PTR1                       ; 376F  E6 FB
        bne  L3775                      ; 3771  D0 02
        inc  PTR1H                      ; 3773  E6 FC

L3775:
        inc  PTR2                       ; 3775  E6 FD
        bne  L377B                      ; 3777  D0 02
        inc  PTR2H                      ; 3779  E6 FE

L377B:
        lda  D2E74                      ; 377B  AD 74 2E
        bne  L3783                      ; 377E  D0 03
        dec  D2E75                      ; 3780  CE 75 2E

L3783:
        dec  D2E74                      ; 3783  CE 74 2E
        lda  D2E74                      ; 3786  AD 74 2E
        bne  L3728                      ; 3789  D0 9D
        lda  D2E75                      ; 378B  AD 75 2E
        bne  L3728                      ; 378E  D0 98
        rts                             ; 3790  60

X_EDIT_TEMPLATE:
        lda  K_SPACE                    ; 3791  AD 92 0F
        sta  RESULT                     ; 3794  85 28
        lda  K_FF                       ; 3796  AD A6 0F
        sta  TMP29                      ; 3799  85 29
        lda  OPD_ADDR                   ; 379B  AD 63 2D
        sta  PTR2                       ; 379E  85 FD
        lda  D2D64                      ; 37A0  AD 64 2D
        sta  PTR2H                      ; 37A3  85 FE
        lda  D2D60                      ; 37A5  AD 60 2D
        sta  PTR1                       ; 37A8  85 FB
        lda  D2D61                      ; 37AA  AD 61 2D
        sta  PTR1H                      ; 37AD  85 FC
        lda  OPD_PIC                    ; 37AF  AD 68 2D
        sta  TMP2A                      ; 37B2  85 2A
        lda  #$0F                       ; 37B4  A9 0F
        and  TMP2A                      ; 37B6  25 2A
        sta  TMP2A                      ; 37B8  85 2A
        inc  TMP2A                      ; 37BA  E6 2A
        clc                             ; 37BC  18
        lda  TMP2A                      ; 37BD  A5 2A
        adc  PTR1                       ; 37BF  65 FB
        sta  PTR1                       ; 37C1  85 FB
        bcc  L37C7                      ; 37C3  90 02
        inc  PTR1H                      ; 37C5  E6 FC

L37C7:
        jmp  L37DF                      ; 37C7  4C DF 37

L37CA:
        ldy  #$00                       ; 37CA  A0 00

L37CC:
        lda  a:TMP29,y                  ; 37CC  B9 29 00
        cmp  (PTR1),y                   ; 37CF  D1 FB
        beq  L37D7                      ; 37D1  F0 04
        bcs  L37DF                      ; 37D3  B0 0A
        bcc  L37DF                      ; 37D5  90 08

L37D7:
        iny                             ; 37D7  C8
        cpy  #$01                       ; 37D8  C0 01
        bne  L37CC                      ; 37DA  D0 F0
        beq  L37DE                      ; 37DC  F0 00

L37DE:
        rts                             ; 37DE  60

L37DF:
        ldy  #$00                       ; 37DF  A0 00

L37E1:
        lda  K_01+2,y                   ; 37E1  B9 B0 0F
        cmp  (PTR1),y                   ; 37E4  D1 FB
        beq  L37EC                      ; 37E6  F0 04
        bcs  L3810                      ; 37E8  B0 26
        bcc  L3810                      ; 37EA  90 24

L37EC:
        iny                             ; 37EC  C8
        cpy  #$01                       ; 37ED  C0 01
        bne  L37E1                      ; 37EF  D0 F0
        beq  L37F3                      ; 37F1  F0 00

L37F3:
        lda  TMP2A                      ; 37F3  A5 2A
        cmp  #$44                       ; 37F5  C9 44
        beq  L3810                      ; 37F7  F0 17
        bcs  L37FD                      ; 37F9  B0 02
        bcc  L37FD                      ; 37FB  90 00

L37FD:
        ldy  #$00                       ; 37FD  A0 00

L37FF:
        lda  a:RESULT,y                 ; 37FF  B9 28 00
        sta  (PTR2),y                   ; 3802  91 FD
        iny                             ; 3804  C8
        cpy  #$01                       ; 3805  C0 01
        bne  L37FF                      ; 3807  D0 F6
        lda  RESULT                     ; 3809  A5 28
        sta  TMP2A                      ; 380B  85 2A
        jmp  L3827                      ; 380D  4C 27 38

L3810:
        ldy  #$00                       ; 3810  A0 00

L3812:
        lda  (PTR1),y                   ; 3812  B1 FB
        sta  (PTR2),y                   ; 3814  91 FD
        iny                             ; 3816  C8
        cpy  #$01                       ; 3817  C0 01
        bne  L3812                      ; 3819  D0 F7
        ldy  #$00                       ; 381B  A0 00

L381D:
        lda  (PTR1),y                   ; 381D  B1 FB
        sta  a:TMP2A,y                  ; 381F  99 2A 00
        iny                             ; 3822  C8
        cpy  #$01                       ; 3823  C0 01
        bne  L381D                      ; 3825  D0 F6

L3827:
        inc  PTR1                       ; 3827  E6 FB
        bne  L382D                      ; 3829  D0 02
        inc  PTR1H                      ; 382B  E6 FC

L382D:
        inc  PTR2                       ; 382D  E6 FD
        bne  L3833                      ; 382F  D0 02
        inc  PTR2H                      ; 3831  E6 FE

L3833:
        ldy  #$00                       ; 3833  A0 00

L3835:
        lda  K_LPAREN,y                 ; 3835  B9 9A 0F
        cmp  (PTR1),y                   ; 3838  D1 FB
        beq  L3840                      ; 383A  F0 04
        bcs  L37CA                      ; 383C  B0 8C
        bcc  L37CA                      ; 383E  90 8A

L3840:
        iny                             ; 3840  C8
        cpy  #$01                       ; 3841  C0 01
        bne  L3835                      ; 3843  D0 F0
        beq  L3847                      ; 3845  F0 00

L3847:
        inc  PTR1                       ; 3847  E6 FB
        bne  L384D                      ; 3849  D0 02
        inc  PTR1H                      ; 384B  E6 FC

L384D:
        ldy  #$00                       ; 384D  A0 00

L384F:
        lda  (PTR1),y                   ; 384F  B1 FB
        sta  D2E78,y                    ; 3851  99 78 2E
        iny                             ; 3854  C8
        cpy  #$02                       ; 3855  C0 02
        bne  L384F                      ; 3857  D0 F6
        clc                             ; 3859  18
        lda  #$02                       ; 385A  A9 02
        adc  PTR1                       ; 385C  65 FB
        sta  PTR1                       ; 385E  85 FB
        bcc  L3864                      ; 3860  90 02
        inc  PTR1H                      ; 3862  E6 FC

L3864:
        ldy  #$00                       ; 3864  A0 00

L3866:
        lda  a:TMP2A,y                  ; 3866  B9 2A 00
        sta  (PTR2),y                   ; 3869  91 FD
        iny                             ; 386B  C8
        cpy  #$01                       ; 386C  C0 01
        bne  L3866                      ; 386E  D0 F6
        inc  PTR2                       ; 3870  E6 FD
        bne  L3876                      ; 3872  D0 02
        inc  PTR2H                      ; 3874  E6 FE

L3876:
        lda  D2E78                      ; 3876  AD 78 2E
        bne  L387E                      ; 3879  D0 03
        dec  D2E79                      ; 387B  CE 79 2E

L387E:
        dec  D2E78                      ; 387E  CE 78 2E
        lda  D2E78                      ; 3881  AD 78 2E
        bne  L3864                      ; 3884  D0 DE
        lda  D2E79                      ; 3886  AD 79 2E
        bne  L3864                      ; 3889  D0 D9
        jmp  L37CA                      ; 388B  4C CA 37

L388E:
        lda  D2D58                      ; 388E  AD 58 2D
        sta  D2E76                      ; 3891  8D 76 2E
        lda  D2D59                      ; 3894  AD 59 2D
        sta  D2E77                      ; 3897  8D 77 2E

L389A:
        ldy  #$00                       ; 389A  A0 00

L389C:
        lda  a:RESULT,y                 ; 389C  B9 28 00
        cmp  (PTR2),y                   ; 389F  D1 FD
        beq  L38A7                      ; 38A1  F0 04
        bcs  L38AE                      ; 38A3  B0 09
        bcc  L38AE                      ; 38A5  90 07

L38A7:
        iny                             ; 38A7  C8
        cpy  #$01                       ; 38A8  C0 01
        bne  L389C                      ; 38AA  D0 F0
        beq  L38D6                      ; 38AC  F0 28

L38AE:
        ldy  #$00                       ; 38AE  A0 00

L38B0:
        lda  a:TMP29,y                  ; 38B0  B9 29 00
        cmp  (PTR2),y                   ; 38B3  D1 FD
        beq  L38BB                      ; 38B5  F0 04
        bcs  L38C2                      ; 38B7  B0 09
        bcc  L38C2                      ; 38B9  90 07

L38BB:
        iny                             ; 38BB  C8
        cpy  #$01                       ; 38BC  C0 01
        bne  L38B0                      ; 38BE  D0 F0
        beq  L38D6                      ; 38C0  F0 14

L38C2:
        ldy  #$00                       ; 38C2  A0 00

L38C4:
        lda  a:TMP2A,y                  ; 38C4  B9 2A 00
        cmp  (PTR2),y                   ; 38C7  D1 FD
        beq  L38CF                      ; 38C9  F0 04
        bcs  L38F2                      ; 38CB  B0 25
        bcc  L38F2                      ; 38CD  90 23

L38CF:
        iny                             ; 38CF  C8
        cpy  #$01                       ; 38D0  C0 01
        bne  L38C4                      ; 38D2  D0 F0
        beq  L38D6                      ; 38D4  F0 00

L38D6:
        inc  PTR2                       ; 38D6  E6 FD
        bne  L38DC                      ; 38D8  D0 02
        inc  PTR2H                      ; 38DA  E6 FE

L38DC:
        lda  D2E74                      ; 38DC  AD 74 2E
        bne  L38E4                      ; 38DF  D0 03
        dec  D2E75                      ; 38E1  CE 75 2E

L38E4:
        dec  D2E74                      ; 38E4  CE 74 2E
        lda  D2E74                      ; 38E7  AD 74 2E
        bne  L389A                      ; 38EA  D0 AE
        lda  D2E75                      ; 38EC  AD 75 2E
        bne  L389A                      ; 38EF  D0 A9
        rts                             ; 38F1  60

L38F2:
        ldy  #$00                       ; 38F2  A0 00

L38F4:
        lda  (PTR1),y                   ; 38F4  B1 FB
        sta  (PTR2),y                   ; 38F6  91 FD
        iny                             ; 38F8  C8
        cpy  #$01                       ; 38F9  C0 01
        bne  L38F4                      ; 38FB  D0 F7
        inc  PTR1                       ; 38FD  E6 FB
        bne  L3903                      ; 38FF  D0 02
        inc  PTR1H                      ; 3901  E6 FC

L3903:
        inc  PTR2                       ; 3903  E6 FD
        bne  L3909                      ; 3905  D0 02
        inc  PTR2H                      ; 3907  E6 FE

L3909:
        lda  D2E74                      ; 3909  AD 74 2E
        bne  L3911                      ; 390C  D0 03
        dec  D2E75                      ; 390E  CE 75 2E

L3911:
        dec  D2E74                      ; 3911  CE 74 2E
        lda  D2E74                      ; 3914  AD 74 2E
        bne  L3922                      ; 3917  D0 09
        lda  D2E75                      ; 3919  AD 75 2E
        bne  L3922                      ; 391C  D0 04
        rts                             ; 391E  60

L391F:
        jmp  L389A                      ; 391F  4C 9A 38

L3922:
        lda  D2E76                      ; 3922  AD 76 2E
        bne  L392A                      ; 3925  D0 03
        dec  D2E77                      ; 3927  CE 77 2E

L392A:
        dec  D2E76                      ; 392A  CE 76 2E
        lda  D2E76                      ; 392D  AD 76 2E
        bne  L391F                      ; 3930  D0 ED
        lda  D2E77                      ; 3932  AD 77 2E
        bne  L391F                      ; 3935  D0 E8

L3937:
        ldy  #$00                       ; 3937  A0 00

L3939:
        lda  a:RESULT,y                 ; 3939  B9 28 00
        sta  (PTR2),y                   ; 393C  91 FD
        iny                             ; 393E  C8
        cpy  #$01                       ; 393F  C0 01
        bne  L3939                      ; 3941  D0 F6
        inc  PTR2                       ; 3943  E6 FD
        bne  L3949                      ; 3945  D0 02
        inc  PTR2H                      ; 3947  E6 FE

L3949:
        lda  D2E74                      ; 3949  AD 74 2E
        bne  L3951                      ; 394C  D0 03
        dec  D2E75                      ; 394E  CE 75 2E

L3951:
        dec  D2E74                      ; 3951  CE 74 2E
        lda  D2E74                      ; 3954  AD 74 2E
        bne  L3937                      ; 3957  D0 DE
        lda  D2E75                      ; 3959  AD 75 2E
        bne  L3937                      ; 395C  D0 D9
        rts                             ; 395E  60

; X_MOVE_NUMERIC: unpack the source into NUM_A once per MOVE (an
; alphanumeric source counts as an unsigned integer: its last 18
; characters), then X_STORE_NUM.
X_MOVE_NUMERIC:
        lda  #$01                       ; 395F  A9 01
        cmp  D2ECA                      ; 3961  CD CA 2E
        beq  L396D                      ; 3964  F0 07
        bcs  L396A                      ; 3966  B0 02
        bcc  L396A                      ; 3968  90 00

L396A:
        jmp  X_STORE_NUM                ; 396A  4C D7 3B

L396D:
        dec  D2ECA                      ; 396D  CE CA 2E
        lda  #$00                       ; 3970  A9 00
        cmp  D2D5B                      ; 3972  CD 5B 2D
        beq  L39C4                      ; 3975  F0 4D
        bcs  L397B                      ; 3977  B0 02
        bcc  L397B                      ; 3979  90 00

L397B:
        lda  #$D3                       ; 397B  A9 D3
        cmp  D2D5B                      ; 397D  CD 5B 2D
        beq  L39C4                      ; 3980  F0 42
        bcs  L3986                      ; 3982  B0 02
        bcc  L3986                      ; 3984  90 00

L3986:
        jsr  X_UNPACK_A                 ; 3986  20 21 3A
        jmp  X_STORE_NUM                ; 3989  4C D7 3B

L398C:
        lda  #$12                       ; 398C  A9 12
        sta  TMP2A                      ; 398E  85 2A
        sec                             ; 3990  38
        lda  TMP2A                      ; 3991  A5 2A
        sbc  D2D58                      ; 3993  ED 58 2D
        sta  TMP2A                      ; 3996  85 2A
        lda  #<NUM_A                    ; 3998  A9 7A
        sta  PTR2                       ; 399A  85 FD
        lda  #>NUM_A                    ; 399C  A9 2E
        sta  PTR2H                      ; 399E  85 FE
        clc                             ; 39A0  18
        lda  TMP2A                      ; 39A1  A5 2A
        adc  PTR2                       ; 39A3  65 FD
        sta  PTR2                       ; 39A5  85 FD
        bcc  L39AB                      ; 39A7  90 02
        inc  PTR2H                      ; 39A9  E6 FE

L39AB:
        lda  D2D56                      ; 39AB  AD 56 2D
        sta  PTR1                       ; 39AE  85 FB
        lda  D2D57                      ; 39B0  AD 57 2D
        sta  PTR1H                      ; 39B3  85 FC
        ldy  #$00                       ; 39B5  A0 00

L39B7:
        lda  (PTR1),y                   ; 39B7  B1 FB
        sta  (PTR2),y                   ; 39B9  91 FD
        iny                             ; 39BB  C8
        cpy  D2D58                      ; 39BC  CC 58 2D
        bne  L39B7                      ; 39BF  D0 F6
        jmp  X_STORE_NUM                ; 39C1  4C D7 3B

L39C4:
        ldy  #$00                       ; 39C4  A0 00
        lda  #$30                       ; 39C6  A9 30

L39C8:
        sta  NUM_A,y                    ; 39C8  99 7A 2E
        iny                             ; 39CB  C8
        cpy  #$26                       ; 39CC  C0 26
        bne  L39C8                      ; 39CE  D0 F8
        lda  D2D58                      ; 39D0  AD 58 2D
        sta  PTR2                       ; 39D3  85 FD
        lda  D2D59                      ; 39D5  AD 59 2D
        sta  PTR2H                      ; 39D8  85 FE
        lda  END_REC_TYPE+2             ; 39DA  AD 5C 1F
        cmp  PTR2H                      ; 39DD  C5 FE
        beq  L39E5                      ; 39DF  F0 04
        bcs  L398C                      ; 39E1  B0 A9
        bcc  L39F0                      ; 39E3  90 0B

L39E5:
        lda  END_REC_TYPE+1             ; 39E5  AD 5B 1F
        cmp  PTR2                       ; 39E8  C5 FD
        beq  L398C                      ; 39EA  F0 A0
        bcs  L398C                      ; 39EC  B0 9E
        bcc  L39F0                      ; 39EE  90 00

L39F0:
        sec                             ; 39F0  38
        lda  PTR2                       ; 39F1  A5 FD
        sbc  #$12                       ; 39F3  E9 12
        sta  PTR2                       ; 39F5  85 FD
        bcs  L39FB                      ; 39F7  B0 02
        dec  PTR2H                      ; 39F9  C6 FE

L39FB:
        lda  D2D56                      ; 39FB  AD 56 2D
        sta  PTR1                       ; 39FE  85 FB
        lda  D2D57                      ; 3A00  AD 57 2D
        sta  PTR1H                      ; 3A03  85 FC
        clc                             ; 3A05  18
        lda  PTR2                       ; 3A06  A5 FD
        adc  PTR1                       ; 3A08  65 FB
        sta  PTR1                       ; 3A0A  85 FB
        lda  PTR2H                      ; 3A0C  A5 FE
        adc  PTR1H                      ; 3A0E  65 FC
        sta  PTR1H                      ; 3A10  85 FC
        ldy  #$00                       ; 3A12  A0 00

L3A14:
        lda  (PTR1),y                   ; 3A14  B1 FB
        sta  NUM_A,y                    ; 3A16  99 7A 2E
        iny                             ; 3A19  C8
        cpy  #$12                       ; 3A1A  C0 12
        bne  L3A14                      ; 3A1C  D0 F6
        jmp  X_STORE_NUM                ; 3A1E  4C D7 3B

; X_UNPACK_A / X_UNPACK_B: unpack the numeric operand OPD_A / OPD into
; NUM_A / NUM_B: 18 integer digits (right aligned at offset 18) + 18
; fraction digits, ASCII '0'-'9', followed by the sign class ($30/$40/$50,
; taken from the high nibble of the field's first byte), start offset,
; integer and fraction digit counts.
X_UNPACK_A:
        ldy  #$00                       ; 3A21  A0 00
        lda  #$30                       ; 3A23  A9 30

L3A25:
        sta  NUM_A,y                    ; 3A25  99 7A 2E
        iny                             ; 3A28  C8
        cpy  #$25                       ; 3A29  C0 25
        bne  L3A25                      ; 3A2B  D0 F8
        lda  D2D56                      ; 3A2D  AD 56 2D
        sta  PTR1                       ; 3A30  85 FB
        lda  D2D57                      ; 3A32  AD 57 2D
        sta  PTR1H                      ; 3A35  85 FC
        lda  #<NUM_A                    ; 3A37  A9 7A
        sta  PTR2                       ; 3A39  85 FD
        lda  #>NUM_A                    ; 3A3B  A9 2E
        sta  PTR2H                      ; 3A3D  85 FE
        lda  #$13                       ; 3A3F  A9 13
        cmp  D2D5B                      ; 3A41  CD 5B 2D
        beq  L3A4A                      ; 3A44  F0 04
        bcs  L3A7F                      ; 3A46  B0 37
        bcc  L3A7F                      ; 3A48  90 35

L3A4A:
        lda  D2D5A                      ; 3A4A  AD 5A 2D
        sta  D2E9F                      ; 3A4D  8D 9F 2E
        lda  #$12                       ; 3A50  A9 12
        sta  TMP2A                      ; 3A52  85 2A
        sec                             ; 3A54  38
        lda  TMP2A                      ; 3A55  A5 2A
        sbc  D2D5C                      ; 3A57  ED 5C 2D
        sta  TMP2A                      ; 3A5A  85 2A
        lda  D2D5D                      ; 3A5C  AD 5D 2D
        sta  D2EA1                      ; 3A5F  8D A1 2E
        lda  TMP2A                      ; 3A62  A5 2A
        sta  D2EA0                      ; 3A64  8D A0 2E
        clc                             ; 3A67  18
        lda  TMP2A                      ; 3A68  A5 2A
        adc  PTR2                       ; 3A6A  65 FD
        sta  PTR2                       ; 3A6C  85 FD
        bcc  L3A72                      ; 3A6E  90 02
        inc  PTR2H                      ; 3A70  E6 FE

L3A72:
        ldy  #$00                       ; 3A72  A0 00

L3A74:
        lda  (PTR1),y                   ; 3A74  B1 FB
        sta  (PTR2),y                   ; 3A76  91 FD
        iny                             ; 3A78  C8
        cpy  D2D58                      ; 3A79  CC 58 2D
        bne  L3A74                      ; 3A7C  D0 F6
        rts                             ; 3A7E  60

L3A7F:
        ldy  #$00                       ; 3A7F  A0 00

L3A81:
        lda  (PTR1),y                   ; 3A81  B1 FB
        sta  a:RESULT,y                 ; 3A83  99 28 00
        iny                             ; 3A86  C8
        cpy  #$01                       ; 3A87  C0 01
        bne  L3A81                      ; 3A89  D0 F6
        inc  PTR1                       ; 3A8B  E6 FB
        bne  L3A91                      ; 3A8D  D0 02
        inc  PTR1H                      ; 3A8F  E6 FC

L3A91:
        lda  RESULT                     ; 3A91  A5 28
        sta  TMP29                      ; 3A93  85 29
        lda  #$F0                       ; 3A95  A9 F0
        and  RESULT                     ; 3A97  25 28
        sta  RESULT                     ; 3A99  85 28
        lda  RESULT                     ; 3A9B  A5 28
        sta  D2E9F                      ; 3A9D  8D 9F 2E
        lda  #$0F                       ; 3AA0  A9 0F
        and  TMP29                      ; 3AA2  25 29
        sta  TMP29                      ; 3AA4  85 29
        lda  #$30                       ; 3AA6  A9 30
        ora  TMP29                      ; 3AA8  05 29
        sta  TMP29                      ; 3AAA  85 29
        lda  #$12                       ; 3AAC  A9 12
        sta  TMP2A                      ; 3AAE  85 2A
        sec                             ; 3AB0  38
        lda  TMP2A                      ; 3AB1  A5 2A
        sbc  D2D5D                      ; 3AB3  ED 5D 2D
        sta  TMP2A                      ; 3AB6  85 2A
        lda  D2D5E                      ; 3AB8  AD 5E 2D
        sta  D2EA1                      ; 3ABB  8D A1 2E
        lda  TMP2A                      ; 3ABE  A5 2A
        sta  D2EA0                      ; 3AC0  8D A0 2E
        clc                             ; 3AC3  18
        lda  TMP2A                      ; 3AC4  A5 2A
        adc  PTR2                       ; 3AC6  65 FD
        sta  PTR2                       ; 3AC8  85 FD
        bcc  L3ACE                      ; 3ACA  90 02
        inc  PTR2H                      ; 3ACC  E6 FE

L3ACE:
        ldy  #$00                       ; 3ACE  A0 00

L3AD0:
        lda  a:TMP29,y                  ; 3AD0  B9 29 00
        sta  (PTR2),y                   ; 3AD3  91 FD
        iny                             ; 3AD5  C8
        cpy  #$01                       ; 3AD6  C0 01
        bne  L3AD0                      ; 3AD8  D0 F6
        inc  PTR2                       ; 3ADA  E6 FD
        bne  L3AE0                      ; 3ADC  D0 02
        inc  PTR2H                      ; 3ADE  E6 FE

L3AE0:
        lda  D2D5C                      ; 3AE0  AD 5C 2D
        sta  RESULT                     ; 3AE3  85 28
        dec  RESULT                     ; 3AE5  C6 28
        bne  L3AEA                      ; 3AE7  D0 01
        rts                             ; 3AE9  60

L3AEA:
        ldy  #$00                       ; 3AEA  A0 00

L3AEC:
        lda  (PTR1),y                   ; 3AEC  B1 FB
        sta  (PTR2),y                   ; 3AEE  91 FD
        iny                             ; 3AF0  C8
        cpy  RESULT                     ; 3AF1  C4 28
        bne  L3AEC                      ; 3AF3  D0 F7
        rts                             ; 3AF5  60

X_UNPACK_B:
        ldy  #$00                       ; 3AF6  A0 00
        lda  #$30                       ; 3AF8  A9 30

L3AFA:
        sta  NUM_B,y                    ; 3AFA  99 A2 2E
        iny                             ; 3AFD  C8
        cpy  #$25                       ; 3AFE  C0 25
        bne  L3AFA                      ; 3B00  D0 F8
        lda  OPD_ADDR                   ; 3B02  AD 63 2D
        sta  PTR1                       ; 3B05  85 FB
        lda  D2D64                      ; 3B07  AD 64 2D
        sta  PTR1H                      ; 3B0A  85 FC
        lda  #<NUM_B                    ; 3B0C  A9 A2
        sta  PTR2                       ; 3B0E  85 FD
        lda  #>NUM_B                    ; 3B10  A9 2E
        sta  PTR2H                      ; 3B12  85 FE
        lda  #$13                       ; 3B14  A9 13
        cmp  OPD_PIC                    ; 3B16  CD 68 2D
        beq  L3B1F                      ; 3B19  F0 04
        bcs  L3B5A                      ; 3B1B  B0 3D
        bcc  L3B5A                      ; 3B1D  90 3B

L3B1F:
        lda  OPD_SIGN                   ; 3B1F  AD 67 2D
        sta  D2EC6                      ; 3B22  8D C6 2E
        lda  #$12                       ; 3B25  A9 12
        sta  TMP2A                      ; 3B27  85 2A
        sec                             ; 3B29  38
        lda  TMP2A                      ; 3B2A  A5 2A
        sbc  D2D69                      ; 3B2C  ED 69 2D
        sta  TMP2A                      ; 3B2F  85 2A
        lda  D2D6A                      ; 3B31  AD 6A 2D
        sta  D2EC9                      ; 3B34  8D C9 2E
        lda  TMP2A                      ; 3B37  A5 2A
        sta  D2EC7                      ; 3B39  8D C7 2E
        lda  D2D69                      ; 3B3C  AD 69 2D
        sta  D2EC8                      ; 3B3F  8D C8 2E
        clc                             ; 3B42  18
        lda  TMP2A                      ; 3B43  A5 2A
        adc  PTR2                       ; 3B45  65 FD
        sta  PTR2                       ; 3B47  85 FD
        bcc  L3B4D                      ; 3B49  90 02
        inc  PTR2H                      ; 3B4B  E6 FE

L3B4D:
        ldy  #$00                       ; 3B4D  A0 00

L3B4F:
        lda  (PTR1),y                   ; 3B4F  B1 FB
        sta  (PTR2),y                   ; 3B51  91 FD
        iny                             ; 3B53  C8
        cpy  OPD_SIZE                   ; 3B54  CC 65 2D
        bne  L3B4F                      ; 3B57  D0 F6
        rts                             ; 3B59  60

L3B5A:
        ldy  #$00                       ; 3B5A  A0 00

L3B5C:
        lda  (PTR1),y                   ; 3B5C  B1 FB
        sta  a:RESULT,y                 ; 3B5E  99 28 00
        iny                             ; 3B61  C8
        cpy  #$01                       ; 3B62  C0 01
        bne  L3B5C                      ; 3B64  D0 F6
        inc  PTR1                       ; 3B66  E6 FB
        bne  L3B6C                      ; 3B68  D0 02
        inc  PTR1H                      ; 3B6A  E6 FC

L3B6C:
        lda  RESULT                     ; 3B6C  A5 28
        sta  TMP29                      ; 3B6E  85 29
        lda  #$F0                       ; 3B70  A9 F0
        and  RESULT                     ; 3B72  25 28
        sta  RESULT                     ; 3B74  85 28
        lda  RESULT                     ; 3B76  A5 28
        sta  D2EC6                      ; 3B78  8D C6 2E
        lda  #$0F                       ; 3B7B  A9 0F
        and  TMP29                      ; 3B7D  25 29
        sta  TMP29                      ; 3B7F  85 29
        lda  #$30                       ; 3B81  A9 30
        ora  TMP29                      ; 3B83  05 29
        sta  TMP29                      ; 3B85  85 29
        lda  #$12                       ; 3B87  A9 12
        sta  TMP2A                      ; 3B89  85 2A
        sec                             ; 3B8B  38
        lda  TMP2A                      ; 3B8C  A5 2A
        sbc  D2D6A                      ; 3B8E  ED 6A 2D
        sta  TMP2A                      ; 3B91  85 2A
        lda  D2D6B                      ; 3B93  AD 6B 2D
        sta  D2EC9                      ; 3B96  8D C9 2E
        lda  D2D6A                      ; 3B99  AD 6A 2D
        sta  D2EC8                      ; 3B9C  8D C8 2E
        lda  TMP2A                      ; 3B9F  A5 2A
        sta  D2EC7                      ; 3BA1  8D C7 2E
        clc                             ; 3BA4  18
        lda  TMP2A                      ; 3BA5  A5 2A
        adc  PTR2                       ; 3BA7  65 FD
        sta  PTR2                       ; 3BA9  85 FD
        bcc  L3BAF                      ; 3BAB  90 02
        inc  PTR2H                      ; 3BAD  E6 FE

L3BAF:
        ldy  #$00                       ; 3BAF  A0 00

L3BB1:
        lda  a:TMP29,y                  ; 3BB1  B9 29 00
        sta  (PTR2),y                   ; 3BB4  91 FD
        iny                             ; 3BB6  C8
        cpy  #$01                       ; 3BB7  C0 01
        bne  L3BB1                      ; 3BB9  D0 F6
        inc  PTR2                       ; 3BBB  E6 FD
        bne  L3BC1                      ; 3BBD  D0 02
        inc  PTR2H                      ; 3BBF  E6 FE

L3BC1:
        lda  D2D69                      ; 3BC1  AD 69 2D
        sta  RESULT                     ; 3BC4  85 28
        dec  RESULT                     ; 3BC6  C6 28
        bne  L3BCB                      ; 3BC8  D0 01
        rts                             ; 3BCA  60

L3BCB:
        ldy  #$00                       ; 3BCB  A0 00

L3BCD:
        lda  (PTR1),y                   ; 3BCD  B1 FB
        sta  (PTR2),y                   ; 3BCF  91 FD
        iny                             ; 3BD1  C8
        cpy  RESULT                     ; 3BD2  C4 28
        bne  L3BCD                      ; 3BD4  D0 F7
        rts                             ; 3BD6  60

; ----------------------------------------------------------------------
;  X_STORE_NUM: store NUM_A into OPD.  $B5: copy int+frac digits aligned
;  on the decimal point (high-order digits and extra decimals are cut
;  off, no rounding); a signed PIC gets the sign in the first digit's
;  high nibble ($4x / $5x), an unsigned PIC drops it.  $C5: X_EDIT.
; ----------------------------------------------------------------------
X_STORE_NUM:
        lda  #$B5                       ; 3BD7  A9 B5
        cmp  OPD_PIC                    ; 3BD9  CD 68 2D
        beq  L3BE5                      ; 3BDC  F0 07
        bcs  L3BE2                      ; 3BDE  B0 02
        bcc  L3BE2                      ; 3BE0  90 00

L3BE2:
        jmp  X_EDIT                     ; 3BE2  4C 62 3C

L3BE5:
        lda  OPD_ADDR                   ; 3BE5  AD 63 2D
        sta  PTR2                       ; 3BE8  85 FD
        lda  D2D64                      ; 3BEA  AD 64 2D
        sta  PTR2H                      ; 3BED  85 FE
        lda  #<NUM_A                    ; 3BEF  A9 7A
        sta  PTR1                       ; 3BF1  85 FB
        lda  #>NUM_A                    ; 3BF3  A9 2E
        sta  PTR1H                      ; 3BF5  85 FC
        lda  #$12                       ; 3BF7  A9 12
        sta  TMP2A                      ; 3BF9  85 2A
        sec                             ; 3BFB  38
        lda  TMP2A                      ; 3BFC  A5 2A
        sbc  D2D6A                      ; 3BFE  ED 6A 2D
        sta  TMP2A                      ; 3C01  85 2A
        clc                             ; 3C03  18
        lda  TMP2A                      ; 3C04  A5 2A
        adc  PTR1                       ; 3C06  65 FB
        sta  PTR1                       ; 3C08  85 FB
        bcc  L3C0E                      ; 3C0A  90 02
        inc  PTR1H                      ; 3C0C  E6 FC

L3C0E:
        ldy  #$00                       ; 3C0E  A0 00

L3C10:
        lda  (PTR1),y                   ; 3C10  B1 FB
        sta  (PTR2),y                   ; 3C12  91 FD
        iny                             ; 3C14  C8
        cpy  D2D69                      ; 3C15  CC 69 2D
        bne  L3C10                      ; 3C18  D0 F6
        lda  #$01                       ; 3C1A  A9 01
        cmp  D2D6C                      ; 3C1C  CD 6C 2D
        beq  L3C25                      ; 3C1F  F0 04
        bcs  L3C61                      ; 3C21  B0 3E
        bcc  L3C61                      ; 3C23  90 3C

L3C25:
        lda  D2E9F                      ; 3C25  AD 9F 2E
        sta  RESULT                     ; 3C28  85 28
        ldy  #$00                       ; 3C2A  A0 00

L3C2C:
        lda  (PTR2),y                   ; 3C2C  B1 FD
        sta  a:TMP29,y                  ; 3C2E  99 29 00
        iny                             ; 3C31  C8
        cpy  #$01                       ; 3C32  C0 01
        bne  L3C2C                      ; 3C34  D0 F6
        lda  #$30                       ; 3C36  A9 30
        cmp  RESULT                     ; 3C38  C5 28
        beq  L3C4F                      ; 3C3A  F0 13
        bcs  L3C40                      ; 3C3C  B0 02
        bcc  L3C40                      ; 3C3E  90 00

L3C40:
        lda  #$0F                       ; 3C40  A9 0F
        and  TMP29                      ; 3C42  25 29
        sta  TMP29                      ; 3C44  85 29
        lda  RESULT                     ; 3C46  A5 28
        ora  TMP29                      ; 3C48  05 29
        sta  TMP29                      ; 3C4A  85 29
        jmp  L3C55                      ; 3C4C  4C 55 3C

L3C4F:
        lda  #$70                       ; 3C4F  A9 70
        eor  TMP29                      ; 3C51  45 29
        sta  TMP29                      ; 3C53  85 29

L3C55:
        ldy  #$00                       ; 3C55  A0 00

L3C57:
        lda  a:TMP29,y                  ; 3C57  B9 29 00
        sta  (PTR2),y                   ; 3C5A  91 FD
        iny                             ; 3C5C  C8
        cpy  #$01                       ; 3C5D  C0 01
        bne  L3C57                      ; 3C5F  D0 F6

L3C61:
        rts                             ; 3C61  60

; ----------------------------------------------------------------------
;  X_EDIT: numeric editing.  Flags = PIC header +4 (set by COSYN):
;    $01 one leading + - $   $02 two different leading symbols
;    $04 has 9   $08 has *   $10 has Z
;    $20 floating $   $40 floating -   $80 floating +
;  A zero value with no 9 and any of $F8 set gives all spaces, or for a
;  '*' picture '*' everywhere except the decimal point.  Otherwise:
;  X_EDIT_TEMPLATE writes the expanded picture into the field, digits
;  replace 9/Z/*/floating positions (X_EDIT_DIGITS), leading zeros and
;  separators become space or '*', a floating symbol goes just before
;  the first significant digit, and X_EDIT_SIGN turns '+' into '-' for a
;  negative value.  Uses PH+0..2 (point, currency, separator).
; ----------------------------------------------------------------------
X_EDIT:
        lda  #<NUM_A                    ; 3C62  A9 7A
        sta  PTR1                       ; 3C64  85 FB
        lda  #>NUM_A                    ; 3C66  A9 2E
        sta  PTR1H                      ; 3C68  85 FC
        lda  #$12                       ; 3C6A  A9 12
        sta  TMP2A                      ; 3C6C  85 2A
        sec                             ; 3C6E  38
        lda  TMP2A                      ; 3C6F  A5 2A
        sbc  D2D6A                      ; 3C71  ED 6A 2D
        sta  TMP2A                      ; 3C74  85 2A
        clc                             ; 3C76  18
        lda  TMP2A                      ; 3C77  A5 2A
        adc  PTR1                       ; 3C79  65 FB
        sta  PTR1                       ; 3C7B  85 FB
        bcc  L3C81                      ; 3C7D  90 02
        inc  PTR1H                      ; 3C7F  E6 FC

L3C81:
        lda  PTR1                       ; 3C81  A5 FB
        sta  D2ECC                      ; 3C83  8D CC 2E
        lda  PTR1H                      ; 3C86  A5 FC
        sta  D2ECD                      ; 3C88  8D CD 2E
        lda  D2D6C                      ; 3C8B  AD 6C 2D
        sta  TMP29                      ; 3C8E  85 29
        lda  TMP29                      ; 3C90  A5 29
        sta  WORK_1698                  ; 3C92  8D 98 16
        lda  D2D6A                      ; 3C95  AD 6A 2D
        sta  D2ECB                      ; 3C98  8D CB 2E
        clc                             ; 3C9B  18
        lda  D2D6B                      ; 3C9C  AD 6B 2D
        adc  D2ECB                      ; 3C9F  6D CB 2E
        sta  D2ECB                      ; 3CA2  8D CB 2E
        lda  #$04                       ; 3CA5  A9 04
        and  TMP29                      ; 3CA7  25 29
        sta  TMP29                      ; 3CA9  85 29
        lda  #$04                       ; 3CAB  A9 04
        cmp  TMP29                      ; 3CAD  C5 29
        beq  L3CB5                      ; 3CAF  F0 04
        bcs  L3CB8                      ; 3CB1  B0 05
        bcc  L3CB8                      ; 3CB3  90 03

L3CB5:
        jmp  X_EDIT_FILL                ; 3CB5  4C 4B 3D

L3CB8:
        lda  WORK_1698                  ; 3CB8  AD 98 16
        sta  TMP29                      ; 3CBB  85 29
        lda  #$F8                       ; 3CBD  A9 F8
        and  TMP29                      ; 3CBF  25 29
        sta  TMP29                      ; 3CC1  85 29
        lda  #$00                       ; 3CC3  A9 00
        cmp  TMP29                      ; 3CC5  C5 29
        beq  L3CB5                      ; 3CC7  F0 EC
        bcs  L3CCD                      ; 3CC9  B0 02
        bcc  L3CCD                      ; 3CCB  90 00

L3CCD:
        ldy  #$00                       ; 3CCD  A0 00

L3CCF:
        lda  (PTR1),y                   ; 3CCF  B1 FB
        cmp  NUMBUF,y                   ; 3CD1  D9 7B 0F
        beq  L3CDA                      ; 3CD4  F0 04
        bcs  X_EDIT_FILL                ; 3CD6  B0 73
        bcc  X_EDIT_FILL                ; 3CD8  90 71

L3CDA:
        iny                             ; 3CDA  C8
        cpy  D2ECB                      ; 3CDB  CC CB 2E
        bne  L3CCF                      ; 3CDE  D0 EF
        beq  L3CE2                      ; 3CE0  F0 00

L3CE2:
        lda  #$08                       ; 3CE2  A9 08
        cmp  TMP29                      ; 3CE4  C5 29
        beq  L3D04                      ; 3CE6  F0 1C
        bcs  L3CEC                      ; 3CE8  B0 02
        bcc  L3CEC                      ; 3CEA  90 00

L3CEC:
        lda  OPD_ADDR                   ; 3CEC  AD 63 2D
        sta  PTR2                       ; 3CEF  85 FD
        lda  D2D64                      ; 3CF1  AD 64 2D
        sta  PTR2H                      ; 3CF4  85 FE
        ldy  #$00                       ; 3CF6  A0 00
        lda  K_SPACE                    ; 3CF8  AD 92 0F

L3CFB:
        sta  (PTR2),y                   ; 3CFB  91 FD
        iny                             ; 3CFD  C8
        cpy  D2D69                      ; 3CFE  CC 69 2D
        bne  L3CFB                      ; 3D01  D0 F8
        rts                             ; 3D03  60

L3D04:
        jsr  X_EDIT_TEMPLATE            ; 3D04  20 91 37
        lda  OPD_ADDR                   ; 3D07  AD 63 2D
        sta  PTR2                       ; 3D0A  85 FD
        lda  D2D64                      ; 3D0C  AD 64 2D
        sta  PTR2H                      ; 3D0F  85 FE
        lda  K_STAR                     ; 3D11  AD 94 0F
        sta  RESULT                     ; 3D14  85 28
        lda  D2D69                      ; 3D16  AD 69 2D
        sta  TMP2A                      ; 3D19  85 2A
        lda  PH                         ; 3D1B  AD 00 65
        sta  TMP29                      ; 3D1E  85 29

L3D20:
        ldy  #$00                       ; 3D20  A0 00

L3D22:
        lda  (PTR2),y                   ; 3D22  B1 FD
        cmp  a:TMP29,y                  ; 3D24  D9 29 00
        beq  L3D2D                      ; 3D27  F0 04
        bcs  L3D34                      ; 3D29  B0 09
        bcc  L3D34                      ; 3D2B  90 07

L3D2D:
        iny                             ; 3D2D  C8
        cpy  #$01                       ; 3D2E  C0 01
        bne  L3D22                      ; 3D30  D0 F0
        beq  L3D40                      ; 3D32  F0 0C

L3D34:
        ldy  #$00                       ; 3D34  A0 00

L3D36:
        lda  a:RESULT,y                 ; 3D36  B9 28 00
        sta  (PTR2),y                   ; 3D39  91 FD
        iny                             ; 3D3B  C8
        cpy  #$01                       ; 3D3C  C0 01
        bne  L3D36                      ; 3D3E  D0 F6

L3D40:
        inc  PTR2                       ; 3D40  E6 FD
        bne  L3D46                      ; 3D42  D0 02
        inc  PTR2H                      ; 3D44  E6 FE

L3D46:
        dec  TMP2A                      ; 3D46  C6 2A
        bne  L3D20                      ; 3D48  D0 D6
        rts                             ; 3D4A  60

X_EDIT_FILL:
        jsr  X_EDIT_TEMPLATE            ; 3D4B  20 91 37
        lda  #$00                       ; 3D4E  A9 00
        sta  D2ED0                      ; 3D50  8D D0 2E
        lda  D2ECC                      ; 3D53  AD CC 2E
        sta  PTR1                       ; 3D56  85 FB
        lda  D2ECD                      ; 3D58  AD CD 2E
        sta  PTR1H                      ; 3D5B  85 FC
        lda  OPD_ADDR                   ; 3D5D  AD 63 2D
        sta  PTR2                       ; 3D60  85 FD
        lda  D2D64                      ; 3D62  AD 64 2D
        sta  PTR2H                      ; 3D65  85 FE
        lda  WORK_1698                  ; 3D67  AD 98 16
        sta  TMP2A                      ; 3D6A  85 2A
        lda  TMP2A                      ; 3D6C  A5 2A
        sta  TMP29                      ; 3D6E  85 29
        lda  #$F8                       ; 3D70  A9 F8
        and  TMP29                      ; 3D72  25 29
        sta  TMP29                      ; 3D74  85 29
        lda  #$03                       ; 3D76  A9 03
        and  TMP2A                      ; 3D78  25 2A
        sta  TMP2A                      ; 3D7A  85 2A
        clc                             ; 3D7C  18
        lda  TMP2A                      ; 3D7D  A5 2A
        adc  PTR2                       ; 3D7F  65 FD
        sta  PTR2                       ; 3D81  85 FD
        bcc  L3D87                      ; 3D83  90 02
        inc  PTR2H                      ; 3D85  E6 FE

L3D87:
        lda  PTR2                       ; 3D87  A5 FD
        sta  D2ECE                      ; 3D89  8D CE 2E
        lda  PTR2H                      ; 3D8C  A5 FE
        sta  D2ECF                      ; 3D8E  8D CF 2E
        lda  #$00                       ; 3D91  A9 00
        cmp  TMP29                      ; 3D93  C5 29
        beq  L3D9B                      ; 3D95  F0 04
        bcs  L3DD7                      ; 3D97  B0 3E
        bcc  L3DD7                      ; 3D99  90 3C

L3D9B:
        ldy  #$00                       ; 3D9B  A0 00

L3D9D:
        lda  K_NINE,y                   ; 3D9D  B9 A4 0F
        cmp  (PTR2),y                   ; 3DA0  D1 FD
        beq  L3DA8                      ; 3DA2  F0 04
        bcs  L3DCE                      ; 3DA4  B0 28
        bcc  L3DCE                      ; 3DA6  90 26

L3DA8:
        iny                             ; 3DA8  C8
        cpy  #$01                       ; 3DA9  C0 01
        bne  L3D9D                      ; 3DAB  D0 F0
        beq  L3DAF                      ; 3DAD  F0 00

L3DAF:
        ldy  #$00                       ; 3DAF  A0 00

L3DB1:
        lda  (PTR1),y                   ; 3DB1  B1 FB
        sta  (PTR2),y                   ; 3DB3  91 FD
        iny                             ; 3DB5  C8
        cpy  #$01                       ; 3DB6  C0 01
        bne  L3DB1                      ; 3DB8  D0 F7
        inc  PTR1                       ; 3DBA  E6 FB
        bne  L3DC0                      ; 3DBC  D0 02
        inc  PTR1H                      ; 3DBE  E6 FC

L3DC0:
        inc  PTR2                       ; 3DC0  E6 FD
        bne  L3DC6                      ; 3DC2  D0 02
        inc  PTR2H                      ; 3DC4  E6 FE

L3DC6:
        dec  D2ECB                      ; 3DC6  CE CB 2E
        bne  L3D9B                      ; 3DC9  D0 D0
        jmp  X_EDIT_SIGN                ; 3DCB  4C 9C 40

L3DCE:
        inc  PTR2                       ; 3DCE  E6 FD
        bne  L3DD4                      ; 3DD0  D0 02
        inc  PTR2H                      ; 3DD2  E6 FE

L3DD4:
        jmp  L3D9B                      ; 3DD4  4C 9B 3D

L3DD7:
        lda  TMP29                      ; 3DD7  A5 29
        cmp  #$20                       ; 3DD9  C9 20
        beq  L3DE4                      ; 3DDB  F0 07
        bcs  L3DED                      ; 3DDD  B0 0E
        bcc  L3DE1                      ; 3DDF  90 00

L3DE1:
        jmp  L3EB6                      ; 3DE1  4C B6 3E

L3DE4:
        lda  PH+1                       ; 3DE4  AD 01 65
        sta  D2ED0                      ; 3DE7  8D D0 2E
        jmp  L3E06                      ; 3DEA  4C 06 3E

L3DED:
        lda  TMP29                      ; 3DED  A5 29
        cmp  #$40                       ; 3DEF  C9 40
        beq  L3E00                      ; 3DF1  F0 0D
        bcs  L3DF7                      ; 3DF3  B0 02
        bcc  L3DE4                      ; 3DF5  90 ED

L3DF7:
        lda  K_PLUS                     ; 3DF7  AD 96 0F
        sta  D2ED0                      ; 3DFA  8D D0 2E
        jmp  L3E06                      ; 3DFD  4C 06 3E

L3E00:
        lda  K_MINUS                    ; 3E00  AD 97 0F
        sta  D2ED0                      ; 3E03  8D D0 2E

L3E06:
        jsr  X_EDIT_DIGITS              ; 3E06  20 63 3F
        lda  K_SPACE                    ; 3E09  AD 92 0F
        sta  RESULT                     ; 3E0C  85 28
        lda  OPD_ADDR                   ; 3E0E  AD 63 2D
        sta  PTR2                       ; 3E11  85 FD
        lda  D2D64                      ; 3E13  AD 64 2D
        sta  PTR2H                      ; 3E16  85 FE

L3E18:
        ldy  #$00                       ; 3E18  A0 00

L3E1A:
        lda  D2ED0,y                    ; 3E1A  B9 D0 2E
        cmp  (PTR2),y                   ; 3E1D  D1 FD
        beq  L3E25                      ; 3E1F  F0 04
        bcs  L3E6B                      ; 3E21  B0 48
        bcc  L3E6B                      ; 3E23  90 46

L3E25:
        iny                             ; 3E25  C8
        cpy  #$01                       ; 3E26  C0 01
        bne  L3E1A                      ; 3E28  D0 F0
        beq  L3E2C                      ; 3E2A  F0 00

L3E2C:
        lda  PTR2                       ; 3E2C  A5 FD
        sta  PTR1                       ; 3E2E  85 FB
        lda  PTR2H                      ; 3E30  A5 FE
        sta  PTR1H                      ; 3E32  85 FC
        ldy  #$00                       ; 3E34  A0 00

L3E36:
        lda  a:RESULT,y                 ; 3E36  B9 28 00
        sta  (PTR2),y                   ; 3E39  91 FD
        iny                             ; 3E3B  C8
        cpy  #$01                       ; 3E3C  C0 01
        bne  L3E36                      ; 3E3E  D0 F6

L3E40:
        inc  PTR2                       ; 3E40  E6 FD
        bne  L3E46                      ; 3E42  D0 02
        inc  PTR2H                      ; 3E44  E6 FE

L3E46:
        lda  PTR2H                      ; 3E46  A5 FE
        cmp  D2ED2                      ; 3E48  CD D2 2E
        beq  L3E51                      ; 3E4B  F0 04
        bcs  L3E18                      ; 3E4D  B0 C9
        bcc  L3E18                      ; 3E4F  90 C7

L3E51:
        lda  PTR2                       ; 3E51  A5 FD
        cmp  D2ED1                      ; 3E53  CD D1 2E
        beq  L3E5C                      ; 3E56  F0 04
        bcs  L3E18                      ; 3E58  B0 BE
        bcc  L3E18                      ; 3E5A  90 BC

L3E5C:
        ldy  #$00                       ; 3E5C  A0 00

L3E5E:
        lda  D2ED0,y                    ; 3E5E  B9 D0 2E
        sta  (PTR1),y                   ; 3E61  91 FB
        iny                             ; 3E63  C8
        cpy  #$01                       ; 3E64  C0 01
        bne  L3E5E                      ; 3E66  D0 F6
        jmp  X_EDIT_SIGN                ; 3E68  4C 9C 40

L3E6B:
        ldy  #$00                       ; 3E6B  A0 00

L3E6D:
        lda  K_ZERO,y                   ; 3E6D  B9 A2 0F
        cmp  (PTR2),y                   ; 3E70  D1 FD
        beq  L3E78                      ; 3E72  F0 04
        bcs  L3E7F                      ; 3E74  B0 09
        bcc  L3E7F                      ; 3E76  90 07

L3E78:
        iny                             ; 3E78  C8
        cpy  #$01                       ; 3E79  C0 01
        bne  L3E6D                      ; 3E7B  D0 F0
        beq  L3E2C                      ; 3E7D  F0 AD

L3E7F:
        ldy  #$00                       ; 3E7F  A0 00

L3E81:
        lda  PH+2,y                     ; 3E81  B9 02 65
        cmp  (PTR2),y                   ; 3E84  D1 FD
        beq  L3E8C                      ; 3E86  F0 04
        bcs  L3E93                      ; 3E88  B0 09
        bcc  L3E93                      ; 3E8A  90 07

L3E8C:
        iny                             ; 3E8C  C8
        cpy  #$01                       ; 3E8D  C0 01
        bne  L3E81                      ; 3E8F  D0 F0
        beq  L3E2C                      ; 3E91  F0 99

L3E93:
        ldy  #$00                       ; 3E93  A0 00

L3E95:
        lda  K_WORD_0,y                 ; 3E95  B9 0F 17
        cmp  (PTR2),y                   ; 3E98  D1 FD
        beq  L3EA0                      ; 3E9A  F0 04
        bcs  L3E40                      ; 3E9C  B0 A2
        bcc  L3E40                      ; 3E9E  90 A0

L3EA0:
        iny                             ; 3EA0  C8
        cpy  #$01                       ; 3EA1  C0 01
        bne  L3E95                      ; 3EA3  D0 F0
        beq  L3EA7                      ; 3EA5  F0 00

L3EA7:
        ldy  #$00                       ; 3EA7  A0 00

L3EA9:
        lda  K_ZERO,y                   ; 3EA9  B9 A2 0F
        sta  (PTR2),y                   ; 3EAC  91 FD
        iny                             ; 3EAE  C8
        cpy  #$01                       ; 3EAF  C0 01
        bne  L3EA9                      ; 3EB1  D0 F6
        jmp  L3E40                      ; 3EB3  4C 40 3E

L3EB6:
        jsr  X_EDIT_DIGITS              ; 3EB6  20 63 3F
        lda  D2ED1                      ; 3EB9  AD D1 2E
        sta  PTR1                       ; 3EBC  85 FB
        lda  D2ED2                      ; 3EBE  AD D2 2E
        sta  PTR1H                      ; 3EC1  85 FC
        lda  D2ECE                      ; 3EC3  AD CE 2E
        sta  PTR2                       ; 3EC6  85 FD
        lda  D2ECF                      ; 3EC8  AD CF 2E
        sta  PTR2H                      ; 3ECB  85 FE
        lda  K_STAR                     ; 3ECD  AD 94 0F
        sta  RESULT                     ; 3ED0  85 28
        lda  WORK_1698                  ; 3ED2  AD 98 16
        sta  TMP29                      ; 3ED5  85 29
        lda  #$08                       ; 3ED7  A9 08
        and  TMP29                      ; 3ED9  25 29
        sta  TMP29                      ; 3EDB  85 29
        lda  TMP29                      ; 3EDD  A5 29
        cmp  #$08                       ; 3EDF  C9 08
        beq  L3EEC                      ; 3EE1  F0 09
        bcs  L3EE7                      ; 3EE3  B0 02
        bcc  L3EE7                      ; 3EE5  90 00

L3EE7:
        lda  K_SPACE                    ; 3EE7  AD 92 0F
        sta  RESULT                     ; 3EEA  85 28

L3EEC:
        lda  PTR1H                      ; 3EEC  A5 FC
        cmp  PTR2H                      ; 3EEE  C5 FE
        beq  L3EF6                      ; 3EF0  F0 04
        bcs  L3F00                      ; 3EF2  B0 0C
        bcc  L3F00                      ; 3EF4  90 0A

L3EF6:
        lda  PTR1                       ; 3EF6  A5 FB
        cmp  PTR2                       ; 3EF8  C5 FD
        beq  L3F29                      ; 3EFA  F0 2D
        bcs  L3F00                      ; 3EFC  B0 02
        bcc  L3F00                      ; 3EFE  90 00

L3F00:
        ldy  #$00                       ; 3F00  A0 00

L3F02:
        lda  K_ZERO,y                   ; 3F02  B9 A2 0F
        cmp  (PTR2),y                   ; 3F05  D1 FD
        beq  L3F0D                      ; 3F07  F0 04
        bcs  L3F2C                      ; 3F09  B0 21
        bcc  L3F2C                      ; 3F0B  90 1F

L3F0D:
        iny                             ; 3F0D  C8
        cpy  #$01                       ; 3F0E  C0 01
        bne  L3F02                      ; 3F10  D0 F0
        beq  L3F14                      ; 3F12  F0 00

L3F14:
        ldy  #$00                       ; 3F14  A0 00

L3F16:
        lda  a:RESULT,y                 ; 3F16  B9 28 00
        sta  (PTR2),y                   ; 3F19  91 FD
        iny                             ; 3F1B  C8
        cpy  #$01                       ; 3F1C  C0 01
        bne  L3F16                      ; 3F1E  D0 F6

L3F20:
        inc  PTR2                       ; 3F20  E6 FD
        bne  L3F26                      ; 3F22  D0 02
        inc  PTR2H                      ; 3F24  E6 FE

L3F26:
        jmp  L3EEC                      ; 3F26  4C EC 3E

L3F29:
        jmp  X_EDIT_SIGN                ; 3F29  4C 9C 40

L3F2C:
        ldy  #$00                       ; 3F2C  A0 00

L3F2E:
        lda  PH+2,y                     ; 3F2E  B9 02 65
        cmp  (PTR2),y                   ; 3F31  D1 FD
        beq  L3F39                      ; 3F33  F0 04
        bcs  L3F40                      ; 3F35  B0 09
        bcc  L3F40                      ; 3F37  90 07

L3F39:
        iny                             ; 3F39  C8
        cpy  #$01                       ; 3F3A  C0 01
        bne  L3F2E                      ; 3F3C  D0 F0
        beq  L3F14                      ; 3F3E  F0 D4

L3F40:
        ldy  #$00                       ; 3F40  A0 00

L3F42:
        lda  K_WORD_0,y                 ; 3F42  B9 0F 17
        cmp  (PTR2),y                   ; 3F45  D1 FD
        beq  L3F4D                      ; 3F47  F0 04
        bcs  L3F20                      ; 3F49  B0 D5
        bcc  L3F20                      ; 3F4B  90 D3

L3F4D:
        iny                             ; 3F4D  C8
        cpy  #$01                       ; 3F4E  C0 01
        bne  L3F42                      ; 3F50  D0 F0
        beq  L3F54                      ; 3F52  F0 00

L3F54:
        ldy  #$00                       ; 3F54  A0 00

L3F56:
        lda  K_ZERO,y                   ; 3F56  B9 A2 0F
        sta  (PTR2),y                   ; 3F59  91 FD
        iny                             ; 3F5B  C8
        cpy  #$01                       ; 3F5C  C0 01
        bne  L3F56                      ; 3F5E  D0 F6
        jmp  L3F20                      ; 3F60  4C 20 3F

X_EDIT_DIGITS:
        lda  #$00                       ; 3F63  A9 00
        sta  D2ED3                      ; 3F65  8D D3 2E

L3F68:
        ldy  #$00                       ; 3F68  A0 00

L3F6A:
        lda  (PTR1),y                   ; 3F6A  B1 FB
        sta  a:RESULT,y                 ; 3F6C  99 28 00
        iny                             ; 3F6F  C8
        cpy  #$01                       ; 3F70  C0 01
        bne  L3F6A                      ; 3F72  D0 F6
        inc  PTR1                       ; 3F74  E6 FB
        bne  L3F7A                      ; 3F76  D0 02
        inc  PTR1H                      ; 3F78  E6 FC

L3F7A:
        lda  RESULT                     ; 3F7A  A5 28
        cmp  #$30                       ; 3F7C  C9 30
        beq  L3FAD                      ; 3F7E  F0 2D
        bcs  L3F84                      ; 3F80  B0 02
        bcc  L3F84                      ; 3F82  90 00

L3F84:
        lda  #$01                       ; 3F84  A9 01
        sta  D2ED3                      ; 3F86  8D D3 2E
        ldy  #$00                       ; 3F89  A0 00

L3F8B:
        lda  PH+2,y                     ; 3F8B  B9 02 65
        cmp  (PTR2),y                   ; 3F8E  D1 FD
        beq  L3F96                      ; 3F90  F0 04
        bcs  L3FA3                      ; 3F92  B0 0F
        bcc  L3FA3                      ; 3F94  90 0D

L3F96:
        iny                             ; 3F96  C8
        cpy  #$01                       ; 3F97  C0 01
        bne  L3F8B                      ; 3F99  D0 F0
        beq  L3F9D                      ; 3F9B  F0 00

L3F9D:
        inc  PTR2                       ; 3F9D  E6 FD
        bne  L3FA3                      ; 3F9F  D0 02
        inc  PTR2H                      ; 3FA1  E6 FE

L3FA3:
        lda  PTR2                       ; 3FA3  A5 FD
        sta  D2ED1                      ; 3FA5  8D D1 2E
        lda  PTR2H                      ; 3FA8  A5 FE
        sta  D2ED2                      ; 3FAA  8D D2 2E

L3FAD:
        ldy  #$00                       ; 3FAD  A0 00

L3FAF:
        lda  (PTR2),y                   ; 3FAF  B1 FD
        sta  a:TMP29,y                  ; 3FB1  99 29 00
        iny                             ; 3FB4  C8
        cpy  #$01                       ; 3FB5  C0 01
        bne  L3FAF                      ; 3FB7  D0 F6
        lda  TMP29                      ; 3FB9  A5 29
        cmp  K_SPACE                    ; 3FBB  CD 92 0F
        beq  L3FDA                      ; 3FBE  F0 1A
        bcs  L3FC4                      ; 3FC0  B0 02
        bcc  L3FC4                      ; 3FC2  90 00

L3FC4:
        lda  TMP29                      ; 3FC4  A5 29
        cmp  K_SLASH                    ; 3FC6  CD 93 0F
        beq  L3FDA                      ; 3FC9  F0 0F
        bcs  L3FCF                      ; 3FCB  B0 02
        bcc  L3FCF                      ; 3FCD  90 00

L3FCF:
        lda  TMP29                      ; 3FCF  A5 29
        cmp  PH+2                       ; 3FD1  CD 02 65
        beq  L3FDA                      ; 3FD4  F0 04
        bcs  L3FE3                      ; 3FD6  B0 0B
        bcc  L3FE3                      ; 3FD8  90 09

L3FDA:
        inc  PTR2                       ; 3FDA  E6 FD
        bne  L3FE0                      ; 3FDC  D0 02
        inc  PTR2H                      ; 3FDE  E6 FE

L3FE0:
        jmp  L3FAD                      ; 3FE0  4C AD 3F

L3FE3:
        lda  #$00                       ; 3FE3  A9 00
        cmp  D2ED3                      ; 3FE5  CD D3 2E
        beq  L3FF1                      ; 3FE8  F0 07
        bcs  L3FEE                      ; 3FEA  B0 02
        bcc  L3FEE                      ; 3FEC  90 00

L3FEE:
        jmp  L4084                      ; 3FEE  4C 84 40

L3FF1:
        lda  TMP29                      ; 3FF1  A5 29
        cmp  #$30                       ; 3FF3  C9 30
        beq  L3FFB                      ; 3FF5  F0 04
        bcs  L4045                      ; 3FF7  B0 4C
        bcc  L4045                      ; 3FF9  90 4A

L3FFB:
        ldy  #$00                       ; 3FFB  A0 00

L3FFD:
        lda  K_WORD_0,y                 ; 3FFD  B9 0F 17
        sta  (PTR2),y                   ; 4000  91 FD
        iny                             ; 4002  C8
        cpy  #$01                       ; 4003  C0 01
        bne  L3FFD                      ; 4005  D0 F6
        jmp  L3FDA                      ; 4007  4C DA 3F

L400A:
        ldy  #$00                       ; 400A  A0 00

L400C:
        lda  a:RESULT,y                 ; 400C  B9 28 00
        sta  (PTR2),y                   ; 400F  91 FD
        iny                             ; 4011  C8
        cpy  #$01                       ; 4012  C0 01
        bne  L400C                      ; 4014  D0 F6
        inc  PTR2                       ; 4016  E6 FD
        bne  L401C                      ; 4018  D0 02
        inc  PTR2H                      ; 401A  E6 FE

L401C:
        dec  D2ECB                      ; 401C  CE CB 2E
        bne  L4022                      ; 401F  D0 01
        rts                             ; 4021  60

L4022:
        lda  #$00                       ; 4022  A9 00
        cmp  D2ED3                      ; 4024  CD D3 2E
        beq  L4042                      ; 4027  F0 19
        bcs  L402D                      ; 4029  B0 02
        bcc  L402D                      ; 402B  90 00

L402D:
        ldy  #$00                       ; 402D  A0 00

L402F:
        lda  (PTR1),y                   ; 402F  B1 FB
        sta  a:RESULT,y                 ; 4031  99 28 00
        iny                             ; 4034  C8
        cpy  #$01                       ; 4035  C0 01
        bne  L402F                      ; 4037  D0 F6
        inc  PTR1                       ; 4039  E6 FB
        bne  L403F                      ; 403B  D0 02
        inc  PTR1H                      ; 403D  E6 FC

L403F:
        jmp  L3FAD                      ; 403F  4C AD 3F

L4042:
        jmp  L3F68                      ; 4042  4C 68 3F

L4045:
        lda  TMP29                      ; 4045  A5 29
        cmp  PH                         ; 4047  CD 00 65
        beq  L4050                      ; 404A  F0 04
        bcs  L4068                      ; 404C  B0 1A
        bcc  L4068                      ; 404E  90 18

L4050:
        inc  PTR2                       ; 4050  E6 FD
        bne  L4056                      ; 4052  D0 02
        inc  PTR2H                      ; 4054  E6 FE

L4056:
        lda  #$01                       ; 4056  A9 01
        sta  D2ED3                      ; 4058  8D D3 2E
        lda  PTR2                       ; 405B  A5 FD
        sta  D2ED1                      ; 405D  8D D1 2E
        lda  PTR2H                      ; 4060  A5 FE
        sta  D2ED2                      ; 4062  8D D2 2E
        jmp  L3FAD                      ; 4065  4C AD 3F

L4068:
        lda  TMP29                      ; 4068  A5 29
        cmp  #$39                       ; 406A  C9 39
        beq  L4072                      ; 406C  F0 04
        bcs  L400A                      ; 406E  B0 9A
        bcc  L400A                      ; 4070  90 98

L4072:
        lda  #$01                       ; 4072  A9 01
        sta  D2ED3                      ; 4074  8D D3 2E
        lda  PTR2                       ; 4077  A5 FD
        sta  D2ED1                      ; 4079  8D D1 2E
        lda  PTR2H                      ; 407C  A5 FE
        sta  D2ED2                      ; 407E  8D D2 2E

L4081:
        jmp  L400A                      ; 4081  4C 0A 40

L4084:
        lda  TMP29                      ; 4084  A5 29
        cmp  #$30                       ; 4086  C9 30
        beq  L4099                      ; 4088  F0 0F
        bcs  L408E                      ; 408A  B0 02
        bcc  L408E                      ; 408C  90 00

L408E:
        lda  TMP29                      ; 408E  A5 29
        cmp  PH                         ; 4090  CD 00 65
        beq  L4099                      ; 4093  F0 04
        bcs  L4081                      ; 4095  B0 EA
        bcc  L4081                      ; 4097  90 E8

L4099:
        jmp  L3FDA                      ; 4099  4C DA 3F

X_EDIT_SIGN:
        lda  OPD_ADDR                   ; 409C  AD 63 2D
        sta  PTR2                       ; 409F  85 FD
        lda  D2D64                      ; 40A1  AD 64 2D
        sta  PTR2H                      ; 40A4  85 FE
        lda  #$50                       ; 40A6  A9 50
        cmp  D2E9F                      ; 40A8  CD 9F 2E
        beq  L40B1                      ; 40AB  F0 04
        bcs  L4129                      ; 40AD  B0 7A
        bcc  L4129                      ; 40AF  90 78

L40B1:
        lda  #$00                       ; 40B1  A9 00
        cmp  D2ED0                      ; 40B3  CD D0 2E
        beq  L40BC                      ; 40B6  F0 04
        bcs  L4104                      ; 40B8  B0 4A
        bcc  L4104                      ; 40BA  90 48

L40BC:
        ldy  #$00                       ; 40BC  A0 00

L40BE:
        lda  K_PLUS,y                   ; 40BE  B9 96 0F
        cmp  (PTR2),y                   ; 40C1  D1 FD
        beq  L40C9                      ; 40C3  F0 04
        bcs  L40D0                      ; 40C5  B0 09
        bcc  L40D0                      ; 40C7  90 07

L40C9:
        iny                             ; 40C9  C8
        cpy  #$01                       ; 40CA  C0 01
        bne  L40BE                      ; 40CC  D0 F0
        beq  L40F7                      ; 40CE  F0 27

L40D0:
        lda  D2D69                      ; 40D0  AD 69 2D
        sta  RESULT                     ; 40D3  85 28
        dec  RESULT                     ; 40D5  C6 28
        clc                             ; 40D7  18
        lda  RESULT                     ; 40D8  A5 28
        adc  PTR2                       ; 40DA  65 FD
        sta  PTR2                       ; 40DC  85 FD
        bcc  L40E2                      ; 40DE  90 02
        inc  PTR2H                      ; 40E0  E6 FE

L40E2:
        ldy  #$00                       ; 40E2  A0 00

L40E4:
        lda  K_PLUS,y                   ; 40E4  B9 96 0F
        cmp  (PTR2),y                   ; 40E7  D1 FD
        beq  L40EF                      ; 40E9  F0 04
        bcs  L40F6                      ; 40EB  B0 09
        bcc  L40F6                      ; 40ED  90 07

L40EF:
        iny                             ; 40EF  C8
        cpy  #$01                       ; 40F0  C0 01
        bne  L40E4                      ; 40F2  D0 F0
        beq  L40F7                      ; 40F4  F0 01

L40F6:
        rts                             ; 40F6  60

L40F7:
        ldy  #$00                       ; 40F7  A0 00

L40F9:
        lda  K_MINUS,y                  ; 40F9  B9 97 0F
        sta  (PTR2),y                   ; 40FC  91 FD
        iny                             ; 40FE  C8
        cpy  #$01                       ; 40FF  C0 01
        bne  L40F9                      ; 4101  D0 F6
        rts                             ; 4103  60

L4104:
        lda  K_PLUS                     ; 4104  AD 96 0F
        cmp  D2ED0                      ; 4107  CD D0 2E
        beq  L4110                      ; 410A  F0 04
        bcs  L411D                      ; 410C  B0 0F
        bcc  L411D                      ; 410E  90 0D

L4110:
        ldy  #$00                       ; 4110  A0 00

L4112:
        lda  K_MINUS,y                  ; 4112  B9 97 0F
        sta  (PTR1),y                   ; 4115  91 FB
        iny                             ; 4117  C8
        cpy  #$01                       ; 4118  C0 01
        bne  L4112                      ; 411A  D0 F6
        rts                             ; 411C  60

L411D:
        lda  PH+1                       ; 411D  AD 01 65
        cmp  D2ED0                      ; 4120  CD D0 2E
        beq  L40BC                      ; 4123  F0 97
        bcs  L40F6                      ; 4125  B0 CF
        bcc  L40F6                      ; 4127  90 CD

L4129:
        lda  #$00                       ; 4129  A9 00
        cmp  D2ED0                      ; 412B  CD D0 2E
        beq  L4134                      ; 412E  F0 04
        bcs  L4179                      ; 4130  B0 47
        bcc  L4179                      ; 4132  90 45

L4134:
        ldy  #$00                       ; 4134  A0 00

L4136:
        lda  K_PLUS,y                   ; 4136  B9 96 0F
        cmp  (PTR2),y                   ; 4139  D1 FD
        beq  L4141                      ; 413B  F0 04
        bcs  L4148                      ; 413D  B0 09
        bcc  L4148                      ; 413F  90 07

L4141:
        iny                             ; 4141  C8
        cpy  #$01                       ; 4142  C0 01
        bne  L4136                      ; 4144  D0 F0
        beq  L4178                      ; 4146  F0 30

L4148:
        lda  D2D69                      ; 4148  AD 69 2D
        sta  RESULT                     ; 414B  85 28
        dec  RESULT                     ; 414D  C6 28
        clc                             ; 414F  18
        lda  RESULT                     ; 4150  A5 28
        adc  PTR2                       ; 4152  65 FD
        sta  PTR2                       ; 4154  85 FD
        bcc  L415A                      ; 4156  90 02
        inc  PTR2H                      ; 4158  E6 FE

L415A:
        lda  PTR2                       ; 415A  A5 FD
        sta  D2ECE                      ; 415C  8D CE 2E
        lda  PTR2H                      ; 415F  A5 FE
        sta  D2ECF                      ; 4161  8D CF 2E
        ldy  #$00                       ; 4164  A0 00

L4166:
        lda  K_PLUS,y                   ; 4166  B9 96 0F
        cmp  (PTR2),y                   ; 4169  D1 FD
        beq  L4171                      ; 416B  F0 04
        bcs  L419E                      ; 416D  B0 2F
        bcc  L419E                      ; 416F  90 2D

L4171:
        iny                             ; 4171  C8
        cpy  #$01                       ; 4172  C0 01
        bne  L4166                      ; 4174  D0 F0
        beq  L4178                      ; 4176  F0 00

L4178:
        rts                             ; 4178  60

L4179:
        lda  K_PLUS                     ; 4179  AD 96 0F
        cmp  D2ED0                      ; 417C  CD D0 2E
        beq  L4178                      ; 417F  F0 F7
        bcs  L4185                      ; 4181  B0 02
        bcc  L4185                      ; 4183  90 00

L4185:
        lda  PH+1                       ; 4185  AD 01 65
        cmp  D2ED0                      ; 4188  CD D0 2E
        beq  L4134                      ; 418B  F0 A7
        bcs  L4191                      ; 418D  B0 02
        bcc  L4191                      ; 418F  90 00

L4191:
        ldy  #$00                       ; 4191  A0 00

L4193:
        lda  K_SPACE,y                  ; 4193  B9 92 0F
        sta  (PTR1),y                   ; 4196  91 FB
        iny                             ; 4198  C8
        cpy  #$01                       ; 4199  C0 01
        bne  L4193                      ; 419B  D0 F6
        rts                             ; 419D  60

L419E:
        ldy  #$00                       ; 419E  A0 00

L41A0:
        lda  K_MINUS,y                  ; 41A0  B9 97 0F
        cmp  (PTR2),y                   ; 41A3  D1 FD
        beq  L41AB                      ; 41A5  F0 04
        bcs  L41BF                      ; 41A7  B0 16
        bcc  L41BF                      ; 41A9  90 14

L41AB:
        iny                             ; 41AB  C8
        cpy  #$01                       ; 41AC  C0 01
        bne  L41A0                      ; 41AE  D0 F0
        beq  L41B2                      ; 41B0  F0 00

L41B2:
        ldy  #$00                       ; 41B2  A0 00

L41B4:
        lda  K_SPACE,y                  ; 41B4  B9 92 0F
        sta  (PTR2),y                   ; 41B7  91 FD
        iny                             ; 41B9  C8
        cpy  #$01                       ; 41BA  C0 01
        bne  L41B4                      ; 41BC  D0 F6
        rts                             ; 41BE  60

L41BF:
        lda  OPD_ADDR                   ; 41BF  AD 63 2D
        sta  PTR2                       ; 41C2  85 FD
        lda  D2D64                      ; 41C4  AD 64 2D
        sta  PTR2H                      ; 41C7  85 FE
        ldy  #$00                       ; 41C9  A0 00

L41CB:
        lda  K_MINUS,y                  ; 41CB  B9 97 0F
        cmp  (PTR2),y                   ; 41CE  D1 FD
        beq  L41D6                      ; 41D0  F0 04
        bcs  L41DD                      ; 41D2  B0 09
        bcc  L41DD                      ; 41D4  90 07

L41D6:
        iny                             ; 41D6  C8
        cpy  #$01                       ; 41D7  C0 01
        bne  L41CB                      ; 41D9  D0 F0
        beq  L41B2                      ; 41DB  F0 D5

L41DD:
        lda  D2ECE                      ; 41DD  AD CE 2E
        sta  PTR2                       ; 41E0  85 FD
        lda  D2ECF                      ; 41E2  AD CF 2E
        sta  PTR2H                      ; 41E5  85 FE
        ldy  #$00                       ; 41E7  A0 00

L41E9:
        lda  K_R,y                      ; 41E9  B9 A0 0F
        cmp  (PTR2),y                   ; 41EC  D1 FD
        beq  L41F4                      ; 41EE  F0 04
        bcs  L41FB                      ; 41F0  B0 09
        bcc  L41FB                      ; 41F2  90 07

L41F4:
        iny                             ; 41F4  C8
        cpy  #$01                       ; 41F5  C0 01
        bne  L41E9                      ; 41F7  D0 F0
        beq  L420F                      ; 41F9  F0 14

L41FB:
        ldy  #$00                       ; 41FB  A0 00

L41FD:
        lda  K_01+2,y                   ; 41FD  B9 B0 0F
        cmp  (PTR2),y                   ; 4200  D1 FD
        beq  L4208                      ; 4202  F0 04
        bcs  L422F                      ; 4204  B0 29
        bcc  L422F                      ; 4206  90 27

L4208:
        iny                             ; 4208  C8
        cpy  #$01                       ; 4209  C0 01
        bne  L41FD                      ; 420B  D0 F0
        beq  L420F                      ; 420D  F0 00

L420F:
        ldy  #$00                       ; 420F  A0 00

L4211:
        lda  K_SPACE,y                  ; 4211  B9 92 0F
        sta  (PTR2),y                   ; 4214  91 FD
        iny                             ; 4216  C8
        cpy  #$01                       ; 4217  C0 01
        bne  L4211                      ; 4219  D0 F6
        lda  PTR2                       ; 421B  A5 FD
        bne  L4221                      ; 421D  D0 02
        dec  PTR2H                      ; 421F  C6 FE

L4221:
        dec  PTR2                       ; 4221  C6 FD
        ldy  #$00                       ; 4223  A0 00

L4225:
        lda  K_SPACE,y                  ; 4225  B9 92 0F
        sta  (PTR2),y                   ; 4228  91 FD
        iny                             ; 422A  C8
        cpy  #$01                       ; 422B  C0 01
        bne  L4225                      ; 422D  D0 F6

L422F:
        rts                             ; 422F  60

; X_TRACE_VALUE (debug trace): print a numeric field; first byte $4x
; shows '+', $5x shows '-', $3x no sign.
X_TRACE_VALUE:
        lda  #$01                       ; 4230  A9 01
        cmp  X_TRACE_ACTIVE             ; 4232  CD 32 25
        beq  L423C                      ; 4235  F0 05
        bcs  L423B                      ; 4237  B0 02
        bcc  L423B                      ; 4239  90 00

L423B:
        rts                             ; 423B  60

L423C:
        lda  #<OUTBUF                   ; 423C  A9 2A
        sta  PTR2                       ; 423E  85 FD
        lda  #>OUTBUF                   ; 4240  A9 0F
        sta  PTR2H                      ; 4242  85 FE
        ldy  #$00                       ; 4244  A0 00

L4246:
        lda  MSG_MEM_EXCEEDED,y         ; 4246  B9 D4 10
        sta  (PTR2),y                   ; 4249  91 FD
        iny                             ; 424B  C8
        cpy  #$02                       ; 424C  C0 02
        bne  L4246                      ; 424E  D0 F6
        clc                             ; 4250  18
        lda  #$02                       ; 4251  A9 02
        adc  PTR2                       ; 4253  65 FD
        sta  PTR2                       ; 4255  85 FD
        bcc  L425B                      ; 4257  90 02
        inc  PTR2H                      ; 4259  E6 FE

L425B:
        lda  OPD_ADDR                   ; 425B  AD 63 2D
        sta  PTR1                       ; 425E  85 FB
        lda  D2D64                      ; 4260  AD 64 2D
        sta  PTR1H                      ; 4263  85 FC
        lda  #$B5                       ; 4265  A9 B5
        cmp  OPD_PIC                    ; 4267  CD 68 2D
        beq  L42BF                      ; 426A  F0 53
        bcs  L4297                      ; 426C  B0 29
        bcc  L4297                      ; 426E  90 27

L4270:
        lda  #$12                       ; 4270  A9 12
        sta  RESULT                     ; 4272  85 28
        jmp  L43AA                      ; 4274  4C AA 43

L4277:
        lda  END_REC_TYPE+2             ; 4277  AD 5C 1F
        cmp  D2D66                      ; 427A  CD 66 2D
        beq  L4283                      ; 427D  F0 04
        bcs  L428F                      ; 427F  B0 0E
        bcc  L4270                      ; 4281  90 ED

L4283:
        lda  END_REC_TYPE+1             ; 4283  AD 5B 1F
        cmp  OPD_SIZE                   ; 4286  CD 65 2D
        beq  L428F                      ; 4289  F0 04
        bcs  L428F                      ; 428B  B0 02
        bcc  L4270                      ; 428D  90 E1

L428F:
        lda  OPD_SIZE                   ; 428F  AD 65 2D
        sta  RESULT                     ; 4292  85 28
        jmp  L43AA                      ; 4294  4C AA 43

L4297:
        lda  #$95                       ; 4297  A9 95
        cmp  OPD                        ; 4299  CD 62 2D
        beq  L42AD                      ; 429C  F0 0F
        bcs  L42A2                      ; 429E  B0 02
        bcc  L42A2                      ; 42A0  90 00

L42A2:
        lda  #$85                       ; 42A2  A9 85
        cmp  OPD                        ; 42A4  CD 62 2D
        beq  L42AD                      ; 42A7  F0 04
        bcs  L4277                      ; 42A9  B0 CC
        bcc  L4277                      ; 42AB  90 CA

L42AD:
        lda  #$04                       ; 42AD  A9 04
        sta  RESULT                     ; 42AF  85 28
        clc                             ; 42B1  18
        lda  #$02                       ; 42B2  A9 02
        adc  PTR1                       ; 42B4  65 FB
        sta  PTR1                       ; 42B6  85 FB
        bcc  L42BC                      ; 42B8  90 02
        inc  PTR1H                      ; 42BA  E6 FC

L42BC:
        jmp  L43AA                      ; 42BC  4C AA 43

L42BF:
        ldy  #$00                       ; 42BF  A0 00

L42C1:
        lda  (PTR1),y                   ; 42C1  B1 FB
        sta  a:TMP29,y                  ; 42C3  99 29 00
        iny                             ; 42C6  C8
        cpy  #$01                       ; 42C7  C0 01
        bne  L42C1                      ; 42C9  D0 F6
        inc  PTR1                       ; 42CB  E6 FB
        bne  L42D1                      ; 42CD  D0 02
        inc  PTR1H                      ; 42CF  E6 FC

L42D1:
        lda  TMP29                      ; 42D1  A5 29
        cmp  #$40                       ; 42D3  C9 40
        beq  L4306                      ; 42D5  F0 2F
        bcs  L42DB                      ; 42D7  B0 02
        bcc  L4315                      ; 42D9  90 3A

L42DB:
        lda  TMP29                      ; 42DB  A5 29
        cmp  #$50                       ; 42DD  C9 50
        beq  L42E5                      ; 42DF  F0 04
        bcs  L42E5                      ; 42E1  B0 02
        bcc  L4306                      ; 42E3  90 21

L42E5:
        ldy  #$00                       ; 42E5  A0 00

L42E7:
        lda  K_MINUS,y                  ; 42E7  B9 97 0F
        sta  (PTR2),y                   ; 42EA  91 FD
        iny                             ; 42EC  C8
        cpy  #$01                       ; 42ED  C0 01
        bne  L42E7                      ; 42EF  D0 F6

L42F1:
        lda  #$0F                       ; 42F1  A9 0F
        and  TMP29                      ; 42F3  25 29
        sta  TMP29                      ; 42F5  85 29
        lda  #$30                       ; 42F7  A9 30
        ora  TMP29                      ; 42F9  05 29
        sta  TMP29                      ; 42FB  85 29
        inc  PTR2                       ; 42FD  E6 FD
        bne  L4303                      ; 42FF  D0 02
        inc  PTR2H                      ; 4301  E6 FE

L4303:
        jmp  L4315                      ; 4303  4C 15 43

L4306:
        ldy  #$00                       ; 4306  A0 00

L4308:
        lda  K_PLUS,y                   ; 4308  B9 96 0F
        sta  (PTR2),y                   ; 430B  91 FD
        iny                             ; 430D  C8
        cpy  #$01                       ; 430E  C0 01
        bne  L4308                      ; 4310  D0 F6
        jmp  L42F1                      ; 4312  4C F1 42

L4315:
        lda  D2D6A                      ; 4315  AD 6A 2D
        sta  TMP2A                      ; 4318  85 2A
        lda  D2D6B                      ; 431A  AD 6B 2D
        sta  RESULT                     ; 431D  85 28
        lda  TMP2A                      ; 431F  A5 2A
        cmp  #$00                       ; 4321  C9 00
        beq  L4329                      ; 4323  F0 04
        bcs  L4354                      ; 4325  B0 2D
        bcc  L4354                      ; 4327  90 2B

L4329:
        ldy  #$00                       ; 4329  A0 00

L432B:
        lda  K_01+1,y                   ; 432B  B9 AF 0F
        sta  (PTR2),y                   ; 432E  91 FD
        iny                             ; 4330  C8
        cpy  #$01                       ; 4331  C0 01
        bne  L432B                      ; 4333  D0 F6
        inc  PTR2                       ; 4335  E6 FD
        bne  L433B                      ; 4337  D0 02
        inc  PTR2H                      ; 4339  E6 FE

L433B:
        ldy  #$00                       ; 433B  A0 00

L433D:
        lda  a:TMP29,y                  ; 433D  B9 29 00
        sta  (PTR2),y                   ; 4340  91 FD
        iny                             ; 4342  C8
        cpy  #$01                       ; 4343  C0 01
        bne  L433D                      ; 4345  D0 F6
        inc  PTR2                       ; 4347  E6 FD
        bne  L434D                      ; 4349  D0 02
        inc  PTR2H                      ; 434B  E6 FE

L434D:
        dec  RESULT                     ; 434D  C6 28
        bne  L43AA                      ; 434F  D0 59
        jmp  L43C0                      ; 4351  4C C0 43

L4354:
        ldy  #$00                       ; 4354  A0 00

L4356:
        lda  a:TMP29,y                  ; 4356  B9 29 00
        sta  (PTR2),y                   ; 4359  91 FD
        iny                             ; 435B  C8
        cpy  #$01                       ; 435C  C0 01
        bne  L4356                      ; 435E  D0 F6
        inc  PTR2                       ; 4360  E6 FD
        bne  L4366                      ; 4362  D0 02
        inc  PTR2H                      ; 4364  E6 FE

L4366:
        dec  TMP2A                      ; 4366  C6 2A
        bne  L436D                      ; 4368  D0 03
        jmp  L438E                      ; 436A  4C 8E 43

L436D:
        ldy  #$00                       ; 436D  A0 00

L436F:
        lda  (PTR1),y                   ; 436F  B1 FB
        sta  (PTR2),y                   ; 4371  91 FD
        iny                             ; 4373  C8
        cpy  TMP2A                      ; 4374  C4 2A
        bne  L436F                      ; 4376  D0 F7
        clc                             ; 4378  18
        lda  TMP2A                      ; 4379  A5 2A
        adc  PTR1                       ; 437B  65 FB
        sta  PTR1                       ; 437D  85 FB
        bcc  L4383                      ; 437F  90 02
        inc  PTR1H                      ; 4381  E6 FC

L4383:
        clc                             ; 4383  18
        lda  TMP2A                      ; 4384  A5 2A
        adc  PTR2                       ; 4386  65 FD
        sta  PTR2                       ; 4388  85 FD
        bcc  L438E                      ; 438A  90 02
        inc  PTR2H                      ; 438C  E6 FE

L438E:
        lda  #$00                       ; 438E  A9 00
        cmp  RESULT                     ; 4390  C5 28
        beq  L43C0                      ; 4392  F0 2C
        bcs  L4398                      ; 4394  B0 02
        bcc  L4398                      ; 4396  90 00

L4398:
        ldy  #$00                       ; 4398  A0 00

L439A:
        lda  K_01+1,y                   ; 439A  B9 AF 0F
        sta  (PTR2),y                   ; 439D  91 FD
        iny                             ; 439F  C8
        cpy  #$01                       ; 43A0  C0 01
        bne  L439A                      ; 43A2  D0 F6
        inc  PTR2                       ; 43A4  E6 FD
        bne  L43AA                      ; 43A6  D0 02
        inc  PTR2H                      ; 43A8  E6 FE

L43AA:
        ldy  #$00                       ; 43AA  A0 00

L43AC:
        lda  (PTR1),y                   ; 43AC  B1 FB
        sta  (PTR2),y                   ; 43AE  91 FD
        iny                             ; 43B0  C8
        cpy  RESULT                     ; 43B1  C4 28
        bne  L43AC                      ; 43B3  D0 F7
        clc                             ; 43B5  18
        lda  RESULT                     ; 43B6  A5 28
        adc  PTR2                       ; 43B8  65 FD
        sta  PTR2                       ; 43BA  85 FD
        bcc  L43C0                      ; 43BC  90 02
        inc  PTR2H                      ; 43BE  E6 FE

L43C0:
        ldy  #$00                       ; 43C0  A0 00

L43C2:
        lda  K_CR,y                     ; 43C2  B9 A5 0F
        sta  (PTR2),y                   ; 43C5  91 FD
        iny                             ; 43C7  C8
        cpy  #$01                       ; 43C8  C0 01
        bne  L43C2                      ; 43CA  D0 F6
        jsr  L2AF8                      ; 43CC  20 F8 2A
        rts                             ; 43CF  60

X_V25:
        jmp  X_STMT_DONE                ; 43D0  4C 1A 24
D43D3:
        .byte $EE                       ; 43D3
X_IF_NOT:
        .byte $AD                       ; 43D4
X_IF_REL:
        .byte $0E                       ; 43D5
X_IF_SLOT:
        .byte $00                       ; 43D6
D43D7:
        .byte $00                       ; 43D7
D43D8:
        .byte $00                       ; 43D8
D43D9:
        .byte $00                       ; 43D9
X_COND:
        .byte $28                       ; 43DA
D43DB:
        .byte $FF                       ; 43DB
D43DC:
        .byte $00                       ; 43DC
D43DD:
        .byte $25                       ; 43DD
D43DE:
        .byte $28                       ; 43DE

; ----------------------------------------------------------------------
;  X_IF: IF operand [IS] [NOT] NUMERIC | ALPHABETIC
;                              | GREATER|LESS|EQUAL [THAN|TO] operand
;  One condition only (no AND/OR, no < > = symbols).  Comparison:
;    numeric ($B5 or numeric literal) on both sides: algebraic, via
;      NUM_A/NUM_B (sign first, then 36 digits);
;    index items: their 4 ASCII occurrence digits (cell +2);
;    otherwise byte by byte over the SECOND operand's length, no
;      space padding.
;  X_COND = result (NOT inverts).  False: continue at the ELSE/period
;  recorded in the slot.
; ----------------------------------------------------------------------
X_IF:
        lda  IP                         ; 43DF  A5 65
        sta  PTR1                       ; 43E1  85 FB
        lda  IPH                        ; 43E3  A5 66
        sta  PTR1H                      ; 43E5  85 FC
        ldy  #$00                       ; 43E7  A0 00

L43E9:
        lda  (PTR1),y                   ; 43E9  B1 FB
        sta  X_IF_SLOT,y                ; 43EB  99 D6 43
        iny                             ; 43EE  C8
        cpy  #$04                       ; 43EF  C0 04
        bne  L43E9                      ; 43F1  D0 F6
        clc                             ; 43F3  18
        lda  #$04                       ; 43F4  A9 04
        adc  IP                         ; 43F6  65 65
        sta  IP                         ; 43F8  85 65
        bcc  L43FE                      ; 43FA  90 02
        inc  IPH                        ; 43FC  E6 66

L43FE:
        lda  #$00                       ; 43FE  A9 00
        sta  X_IF_NOT                   ; 4400  8D D4 43
        lda  #$00                       ; 4403  A9 00
        sta  X_COND                     ; 4405  8D DA 43
        lda  #$00                       ; 4408  A9 00
        sta  D43DE                      ; 440A  8D DE 43
        jsr  X_FETCH                    ; 440D  20 C9 21
        jsr  X_OPERAND                  ; 4410  20 5B 2F
        ldy  #$00                       ; 4413  A0 00

L4415:
        lda  OPD,y                      ; 4415  B9 62 2D
        sta  OPD_A,y                    ; 4418  99 55 2D
        iny                             ; 441B  C8
        cpy  #$0B                       ; 441C  C0 0B
        bne  L4415                      ; 441E  D0 F5

L4420:
        jsr  X_FETCH                    ; 4420  20 C9 21
        jsr  X_TRACE_TOKEN              ; 4423  20 9D 2C
        lda  RW_NOT                     ; 4426  AD D7 1D
        cmp  VERB                       ; 4429  C5 67
        beq  L443C                      ; 442B  F0 0F
        bcs  L4431                      ; 442D  B0 02
        bcc  L4431                      ; 442F  90 00

L4431:
        lda  RW_IS                      ; 4431  AD 93 1D
        cmp  VERB                       ; 4434  C5 67
        beq  L4420                      ; 4436  F0 E8
        bcs  L4447                      ; 4438  B0 0D
        bcc  L4447                      ; 443A  90 0B

L443C:
        lda  #$4E                       ; 443C  A9 4E
        sta  X_IF_NOT                   ; 443E  8D D4 43
        jsr  X_FETCH                    ; 4441  20 C9 21
        jsr  X_TRACE_TOKEN              ; 4444  20 9D 2C

L4447:
        lda  RW_NUMERIC                 ; 4447  AD DC 1D
        cmp  VERB                       ; 444A  C5 67
        beq  L445D                      ; 444C  F0 0F
        bcs  L4452                      ; 444E  B0 02
        bcc  L4452                      ; 4450  90 00

L4452:
        lda  RW_ALPHABETIC              ; 4452  AD C3 1B
        cmp  VERB                       ; 4455  C5 67
        beq  L4460                      ; 4457  F0 07
        bcs  L4463                      ; 4459  B0 08
        bcc  L4463                      ; 445B  90 06

L445D:
        jmp  X_TEST_NUMERIC             ; 445D  4C 43 47

L4460:
        jmp  X_TEST_ALPHABETIC          ; 4460  4C 0C 48

L4463:
        lda  VERB                       ; 4463  A5 67
        sta  X_IF_REL                   ; 4465  8D D5 43
        jsr  X_FETCH                    ; 4468  20 C9 21
        lda  #$0A                       ; 446B  A9 0A
        cmp  VERB                       ; 446D  C5 67
        beq  L447B                      ; 446F  F0 0A
        bcs  L4475                      ; 4471  B0 02
        bcc  L4475                      ; 4473  90 00

L4475:
        jsr  X_TRACE_TOKEN              ; 4475  20 9D 2C
        jsr  X_FETCH                    ; 4478  20 C9 21

L447B:
        jsr  L2D36                      ; 447B  20 36 2D
        jsr  X_OPERAND                  ; 447E  20 5B 2F
        lda  D2D56                      ; 4481  AD 56 2D
        sta  PTR1                       ; 4484  85 FB
        lda  D2D57                      ; 4486  AD 57 2D
        sta  PTR1H                      ; 4489  85 FC
        lda  OPD_ADDR                   ; 448B  AD 63 2D
        sta  PTR2                       ; 448E  85 FD
        lda  D2D64                      ; 4490  AD 64 2D
        sta  PTR2H                      ; 4493  85 FE
        lda  #$B5                       ; 4495  A9 B5
        cmp  D2D5B                      ; 4497  CD 5B 2D
        beq  L44D7                      ; 449A  F0 3B
        bcs  L44A0                      ; 449C  B0 02
        bcc  L44A0                      ; 449E  90 00

L44A0:
        lda  #$13                       ; 44A0  A9 13
        cmp  D2D5B                      ; 44A2  CD 5B 2D
        beq  L44D7                      ; 44A5  F0 30
        bcs  L44AB                      ; 44A7  B0 02
        bcc  L44AB                      ; 44A9  90 00

L44AB:
        lda  #$85                       ; 44AB  A9 85
        cmp  OPD_A                      ; 44AD  CD 55 2D
        beq  L4506                      ; 44B0  F0 54
        bcs  L44B6                      ; 44B2  B0 02
        bcc  L44B6                      ; 44B4  90 00

L44B6:
        lda  #$95                       ; 44B6  A9 95
        cmp  OPD_A                      ; 44B8  CD 55 2D
        beq  L4506                      ; 44BB  F0 49
        bcs  L44C1                      ; 44BD  B0 02
        bcc  L44C1                      ; 44BF  90 00

L44C1:
        lda  #$B5                       ; 44C1  A9 B5
        cmp  OPD_PIC                    ; 44C3  CD 68 2D
        beq  L44ED                      ; 44C6  F0 25
        bcs  L44CC                      ; 44C8  B0 02
        bcc  L44CC                      ; 44CA  90 00

L44CC:
        lda  #$13                       ; 44CC  A9 13
        cmp  OPD_PIC                    ; 44CE  CD 68 2D
        beq  L44ED                      ; 44D1  F0 1A
        bcs  X_CMP_ALNUM                ; 44D3  B0 53
        bcc  X_CMP_ALNUM                ; 44D5  90 51

L44D7:
        lda  #$B5                       ; 44D7  A9 B5
        cmp  OPD_PIC                    ; 44D9  CD 68 2D
        beq  L451C                      ; 44DC  F0 3E
        bcs  L44E2                      ; 44DE  B0 02
        bcc  L44E2                      ; 44E0  90 00

L44E2:
        lda  #$13                       ; 44E2  A9 13
        cmp  OPD_PIC                    ; 44E4  CD 68 2D
        beq  L451C                      ; 44E7  F0 33
        bcs  L44F0                      ; 44E9  B0 05
        bcc  L44F0                      ; 44EB  90 03

L44ED:
        jmp  L454C                      ; 44ED  4C 4C 45

L44F0:
        lda  #$85                       ; 44F0  A9 85
        cmp  OPD                        ; 44F2  CD 62 2D
        beq  L451F                      ; 44F5  F0 28
        bcs  L44FB                      ; 44F7  B0 02
        bcc  L44FB                      ; 44F9  90 00

L44FB:
        lda  #$95                       ; 44FB  A9 95
        cmp  OPD                        ; 44FD  CD 62 2D
        beq  L451F                      ; 4500  F0 1D
        bcs  L44ED                      ; 4502  B0 E9
        bcc  L44ED                      ; 4504  90 E7

L4506:
        lda  #$85                       ; 4506  A9 85
        cmp  OPD                        ; 4508  CD 62 2D
        beq  L4525                      ; 450B  F0 18
        bcs  L4511                      ; 450D  B0 02
        bcc  L4511                      ; 450F  90 00

L4511:
        lda  #$95                       ; 4511  A9 95
        cmp  OPD                        ; 4513  CD 62 2D
        beq  L4525                      ; 4516  F0 0D
        bcs  L4522                      ; 4518  B0 08
        bcc  L4522                      ; 451A  90 06

L451C:
        jmp  X_CMP_NUMERIC              ; 451C  4C 05 46

L451F:
        jmp  L4669                      ; 451F  4C 69 46

L4522:
        jmp  L46BC                      ; 4522  4C BC 46

L4525:
        jmp  L46FD                      ; 4525  4C FD 46

X_CMP_ALNUM:
        lda  OPD_SIZE                   ; 4528  AD 65 2D
        sta  D2E74                      ; 452B  8D 74 2E
        lda  D2D66                      ; 452E  AD 66 2D
        sta  D2E75                      ; 4531  8D 75 2E
        lda  D2E75                      ; 4534  AD 75 2E
        cmp  D43DC                      ; 4537  CD DC 43
        beq  L4540                      ; 453A  F0 04
        bcs  L4560                      ; 453C  B0 22
        bcc  L454C                      ; 453E  90 0C

L4540:
        lda  D2E74                      ; 4540  AD 74 2E
        cmp  D43DB                      ; 4543  CD DB 43
        beq  L454C                      ; 4546  F0 04
        bcs  L4560                      ; 4548  B0 16
        bcc  L454C                      ; 454A  90 00

L454C:
        ldy  #$00                       ; 454C  A0 00

L454E:
        lda  (PTR1),y                   ; 454E  B1 FB
        cmp  (PTR2),y                   ; 4550  D1 FD
        beq  L4558                      ; 4552  F0 04
        bcs  L459A                      ; 4554  B0 44
        bcc  L45AA                      ; 4556  90 52

L4558:
        iny                             ; 4558  C8
        cpy  D2E74                      ; 4559  CC 74 2E
        bne  L454E                      ; 455C  D0 F0
        beq  L45A2                      ; 455E  F0 42

L4560:
        ldy  #$00                       ; 4560  A0 00

L4562:
        lda  (PTR1),y                   ; 4562  B1 FB
        cmp  (PTR2),y                   ; 4564  D1 FD
        beq  L456C                      ; 4566  F0 04
        bcs  L459A                      ; 4568  B0 30
        bcc  L45AA                      ; 456A  90 3E

L456C:
        iny                             ; 456C  C8
        cpy  #$FF                       ; 456D  C0 FF
        bne  L4562                      ; 456F  D0 F1
        beq  L4573                      ; 4571  F0 00

L4573:
        sec                             ; 4573  38
        lda  D2E74                      ; 4574  AD 74 2E
        sbc  #$FF                       ; 4577  E9 FF
        sta  D2E74                      ; 4579  8D 74 2E
        bcs  L4581                      ; 457C  B0 03
        dec  D2E75                      ; 457E  CE 75 2E

L4581:
        clc                             ; 4581  18
        lda  #$FF                       ; 4582  A9 FF
        adc  PTR1                       ; 4584  65 FB
        sta  PTR1                       ; 4586  85 FB
        bcc  L458C                      ; 4588  90 02
        inc  PTR1H                      ; 458A  E6 FC

L458C:
        clc                             ; 458C  18
        lda  #$FF                       ; 458D  A9 FF
        adc  PTR2                       ; 458F  65 FD
        sta  PTR2                       ; 4591  85 FD
        bcc  L4597                      ; 4593  90 02
        inc  PTR2H                      ; 4595  E6 FE

L4597:
        jmp  X_CMP_ALNUM                ; 4597  4C 28 45

L459A:
        lda  RW_GREATER                 ; 459A  AD 34 1D
        sta  RESULT                     ; 459D  85 28
        jmp  L45AF                      ; 459F  4C AF 45

L45A2:
        lda  RW_EQUAL                   ; 45A2  AD AA 1C
        sta  RESULT                     ; 45A5  85 28
        jmp  L45AF                      ; 45A7  4C AF 45

L45AA:
        lda  RW_LESS                    ; 45AA  AD A8 1D
        sta  RESULT                     ; 45AD  85 28

L45AF:
        lda  RESULT                     ; 45AF  A5 28
        cmp  X_IF_REL                   ; 45B1  CD D5 43
        beq  L45BA                      ; 45B4  F0 04
        bcs  L45BF                      ; 45B6  B0 07
        bcc  L45BF                      ; 45B8  90 05

L45BA:
        lda  #$01                       ; 45BA  A9 01
        sta  X_COND                     ; 45BC  8D DA 43

L45BF:
        lda  #$4E                       ; 45BF  A9 4E
        cmp  X_IF_NOT                   ; 45C1  CD D4 43
        beq  L45CA                      ; 45C4  F0 04
        bcs  L45D2                      ; 45C6  B0 0A
        bcc  L45D2                      ; 45C8  90 08

L45CA:
        lda  #$01                       ; 45CA  A9 01
        eor  X_COND                     ; 45CC  4D DA 43
        sta  X_COND                     ; 45CF  8D DA 43

L45D2:
        lda  #$01                       ; 45D2  A9 01
        cmp  D43DE                      ; 45D4  CD DE 43
        beq  L45DD                      ; 45D7  F0 04
        bcs  L45E5                      ; 45D9  B0 0A
        bcc  L45E5                      ; 45DB  90 08

L45DD:
        lda  #$01                       ; 45DD  A9 01
        eor  X_COND                     ; 45DF  4D DA 43
        sta  X_COND                     ; 45E2  8D DA 43

L45E5:
        lda  #$00                       ; 45E5  A9 00
        cmp  X_COND                     ; 45E7  CD DA 43
        beq  L45F0                      ; 45EA  F0 04
        bcs  L45FC                      ; 45EC  B0 0E
        bcc  L45FC                      ; 45EE  90 0C

L45F0:
        lda  X_IF_SLOT                  ; 45F0  AD D6 43
        sta  LINE_LINK                  ; 45F3  8D A1 16
        lda  D43D7                      ; 45F6  AD D7 43
        sta  LINE_LINK+1                ; 45F9  8D A2 16

L45FC:
        lda  X_COND                     ; 45FC  AD DA 43
        sta  D43DD                      ; 45FF  8D DD 43
        jmp  X_STMT_DONE                ; 4602  4C 1A 24

X_CMP_NUMERIC:
        jsr  X_UNPACK_A                 ; 4605  20 21 3A
        jsr  X_UNPACK_B                 ; 4608  20 F6 3A
        lda  D2E9F                      ; 460B  AD 9F 2E
        cmp  D2EC6                      ; 460E  CD C6 2E
        beq  L4656                      ; 4611  F0 43
        bcs  L4617                      ; 4613  B0 02
        bcc  L4617                      ; 4615  90 00

L4617:
        lda  D2E9F                      ; 4617  AD 9F 2E
        cmp  #$50                       ; 461A  C9 50
        beq  L4622                      ; 461C  F0 04
        bcs  L4625                      ; 461E  B0 05
        bcc  L4625                      ; 4620  90 03

L4622:
        jmp  L45AA                      ; 4622  4C AA 45

L4625:
        lda  D2EC6                      ; 4625  AD C6 2E
        cmp  #$50                       ; 4628  C9 50
        beq  L4630                      ; 462A  F0 04
        bcs  L4633                      ; 462C  B0 05
        bcc  L4633                      ; 462E  90 03

L4630:
        jmp  L459A                      ; 4630  4C 9A 45

L4633:
        ldy  #$00                       ; 4633  A0 00

L4635:
        lda  NUM_A,y                    ; 4635  B9 7A 2E
        cmp  NUM_B,y                    ; 4638  D9 A2 2E
        beq  L4641                      ; 463B  F0 04
        bcs  L4650                      ; 463D  B0 11
        bcc  L4653                      ; 463F  90 12

L4641:
        iny                             ; 4641  C8
        cpy  #$24                       ; 4642  C0 24
        bne  L4635                      ; 4644  D0 EF
        beq  L4648                      ; 4646  F0 00

L4648:
        lda  #$00                       ; 4648  A9 00
        sta  D43DE                      ; 464A  8D DE 43

L464D:
        jmp  L45A2                      ; 464D  4C A2 45

L4650:
        jmp  L459A                      ; 4650  4C 9A 45

L4653:
        jmp  L45AA                      ; 4653  4C AA 45

L4656:
        lda  D2E9F                      ; 4656  AD 9F 2E
        cmp  #$50                       ; 4659  C9 50
        beq  L4661                      ; 465B  F0 04
        bcs  L4633                      ; 465D  B0 D4
        bcc  L4633                      ; 465F  90 D2

L4661:
        lda  #$01                       ; 4661  A9 01
        sta  D43DE                      ; 4663  8D DE 43
        jmp  L4633                      ; 4666  4C 33 46

L4669:
        jsr  X_UNPACK_A                 ; 4669  20 21 3A
        lda  D2E9F                      ; 466C  AD 9F 2E
        cmp  #$50                       ; 466F  C9 50
        beq  L4677                      ; 4671  F0 04
        bcs  L4633                      ; 4673  B0 BE
        bcc  L467A                      ; 4675  90 03

L4677:
        jmp  L45AA                      ; 4677  4C AA 45

L467A:
        lda  OPD_ADDR                   ; 467A  AD 63 2D
        sta  PTR1                       ; 467D  85 FB
        lda  D2D64                      ; 467F  AD 64 2D
        sta  PTR1H                      ; 4682  85 FC
        clc                             ; 4684  18
        lda  #$02                       ; 4685  A9 02
        adc  PTR1                       ; 4687  65 FB
        sta  PTR1                       ; 4689  85 FB
        bcc  L468F                      ; 468B  90 02
        inc  PTR1H                      ; 468D  E6 FC

L468F:
        ldy  #$00                       ; 468F  A0 00
        lda  #$30                       ; 4691  A9 30

L4693:
        sta  NUM_B,y                    ; 4693  99 A2 2E
        iny                             ; 4696  C8
        cpy  #$0E                       ; 4697  C0 0E
        bne  L4693                      ; 4699  D0 F8
        ldy  #$00                       ; 469B  A0 00

L469D:
        lda  (PTR1),y                   ; 469D  B1 FB
        sta  D2EB0,y                    ; 469F  99 B0 2E
        iny                             ; 46A2  C8
        cpy  #$04                       ; 46A3  C0 04
        bne  L469D                      ; 46A5  D0 F6

L46A7:
        ldy  #$00                       ; 46A7  A0 00

L46A9:
        lda  NUM_A,y                    ; 46A9  B9 7A 2E
        cmp  NUM_B,y                    ; 46AC  D9 A2 2E
        beq  L46B5                      ; 46AF  F0 04
        bcs  L4650                      ; 46B1  B0 9D
        bcc  L4653                      ; 46B3  90 9E

L46B5:
        iny                             ; 46B5  C8
        cpy  #$12                       ; 46B6  C0 12
        bne  L46A9                      ; 46B8  D0 EF
        beq  L464D                      ; 46BA  F0 91

L46BC:
        jsr  X_UNPACK_B                 ; 46BC  20 F6 3A
        lda  D2EC6                      ; 46BF  AD C6 2E
        cmp  #$50                       ; 46C2  C9 50
        beq  L46CA                      ; 46C4  F0 04
        bcs  L46CD                      ; 46C6  B0 05
        bcc  L46CD                      ; 46C8  90 03

L46CA:
        jmp  L459A                      ; 46CA  4C 9A 45

L46CD:
        lda  D2D56                      ; 46CD  AD 56 2D
        sta  PTR1                       ; 46D0  85 FB
        lda  D2D57                      ; 46D2  AD 57 2D
        sta  PTR1H                      ; 46D5  85 FC
        clc                             ; 46D7  18
        lda  #$02                       ; 46D8  A9 02
        adc  PTR1                       ; 46DA  65 FB
        sta  PTR1                       ; 46DC  85 FB
        bcc  L46E2                      ; 46DE  90 02
        inc  PTR1H                      ; 46E0  E6 FC

L46E2:
        ldy  #$00                       ; 46E2  A0 00
        lda  #$30                       ; 46E4  A9 30

L46E6:
        sta  NUM_A,y                    ; 46E6  99 7A 2E
        iny                             ; 46E9  C8
        cpy  #$0E                       ; 46EA  C0 0E
        bne  L46E6                      ; 46EC  D0 F8
        ldy  #$00                       ; 46EE  A0 00

L46F0:
        lda  (PTR1),y                   ; 46F0  B1 FB
        sta  D2E88,y                    ; 46F2  99 88 2E
        iny                             ; 46F5  C8
        cpy  #$04                       ; 46F6  C0 04
        bne  L46F0                      ; 46F8  D0 F6
        jmp  L46A7                      ; 46FA  4C A7 46

L46FD:
        lda  D2D56                      ; 46FD  AD 56 2D
        sta  PTR1                       ; 4700  85 FB
        lda  D2D57                      ; 4702  AD 57 2D
        sta  PTR1H                      ; 4705  85 FC
        clc                             ; 4707  18
        lda  #$02                       ; 4708  A9 02
        adc  PTR1                       ; 470A  65 FB
        sta  PTR1                       ; 470C  85 FB
        bcc  L4712                      ; 470E  90 02
        inc  PTR1H                      ; 4710  E6 FC

L4712:
        lda  OPD_ADDR                   ; 4712  AD 63 2D
        sta  PTR2                       ; 4715  85 FD
        lda  D2D64                      ; 4717  AD 64 2D
        sta  PTR2H                      ; 471A  85 FE
        clc                             ; 471C  18
        lda  #$02                       ; 471D  A9 02
        adc  PTR2                       ; 471F  65 FD
        sta  PTR2                       ; 4721  85 FD
        bcc  L4727                      ; 4723  90 02
        inc  PTR2H                      ; 4725  E6 FE

L4727:
        ldy  #$00                       ; 4727  A0 00

L4729:
        lda  (PTR1),y                   ; 4729  B1 FB
        cmp  (PTR2),y                   ; 472B  D1 FD
        beq  L4733                      ; 472D  F0 04
        bcs  L473A                      ; 472F  B0 09
        bcc  L4740                      ; 4731  90 0D

L4733:
        iny                             ; 4733  C8
        cpy  #$04                       ; 4734  C0 04
        bne  L4729                      ; 4736  D0 F1
        beq  L473D                      ; 4738  F0 03

L473A:
        jmp  L459A                      ; 473A  4C 9A 45

L473D:
        jmp  L45A2                      ; 473D  4C A2 45

L4740:
        jmp  L45AA                      ; 4740  4C AA 45

X_TEST_NUMERIC:
        lda  D2D56                      ; 4743  AD 56 2D
        sta  PTR1                       ; 4746  85 FB
        lda  D2D57                      ; 4748  AD 57 2D
        sta  PTR1H                      ; 474B  85 FC
        lda  #$00                       ; 474D  A9 00
        cmp  D2D5B                      ; 474F  CD 5B 2D
        beq  L47C1                      ; 4752  F0 6D
        bcs  L4758                      ; 4754  B0 02
        bcc  L4758                      ; 4756  90 00

L4758:
        lda  #$B5                       ; 4758  A9 B5
        cmp  D2D5B                      ; 475A  CD 5B 2D
        beq  L4763                      ; 475D  F0 04
        bcs  L47C1                      ; 475F  B0 60
        bcc  L47C1                      ; 4761  90 5E

L4763:
        lda  #$01                       ; 4763  A9 01
        cmp  D2D5F                      ; 4765  CD 5F 2D
        beq  L476E                      ; 4768  F0 04
        bcs  L47C1                      ; 476A  B0 55
        bcc  L47C1                      ; 476C  90 53

L476E:
        ldy  #$00                       ; 476E  A0 00

L4770:
        lda  (PTR1),y                   ; 4770  B1 FB
        sta  a:RESULT,y                 ; 4772  99 28 00
        iny                             ; 4775  C8
        cpy  #$01                       ; 4776  C0 01
        bne  L4770                      ; 4778  D0 F6
        jmp  L4809                      ; 477A  4C 09 48
        .byte $A9,$40,$C5,$28,$F0,$22,$B0,$F5,$90,$00,$A9,$49,$C5,$28,$F0,$18; 477D
        .byte $B0,$16,$90,$00,$A9,$50,$C5,$28,$F0,$0E,$B0,$70,$90,$00,$A9,$59; 478D
        .byte $C5,$28,$F0,$04,$B0,$02,$90,$64,$A9,$01,$CD,$5C,$2D,$F0,$58,$B0; 479D
        .byte $02,$90,$00,$E6,$FB,$D0,$02,$E6,$FC,$AD,$58,$2D,$D0,$03,$CE,$59; 47AD
        .byte $2D,$CE,$58,$2D           ; 47BD

L47C1:
        ldy  #$00                       ; 47C1  A0 00

L47C3:
        lda  K_ZERO,y                   ; 47C3  B9 A2 0F
        cmp  (PTR1),y                   ; 47C6  D1 FB
        beq  L47CE                      ; 47C8  F0 04
        bcs  L4809                      ; 47CA  B0 3D
        bcc  L47D5                      ; 47CC  90 07

L47CE:
        iny                             ; 47CE  C8
        cpy  #$01                       ; 47CF  C0 01
        bne  L47C3                      ; 47D1  D0 F0
        beq  L47E9                      ; 47D3  F0 14

L47D5:
        ldy  #$00                       ; 47D5  A0 00

L47D7:
        lda  K_NINE,y                   ; 47D7  B9 A4 0F
        cmp  (PTR1),y                   ; 47DA  D1 FB
        beq  L47E2                      ; 47DC  F0 04
        bcs  L47E9                      ; 47DE  B0 09
        bcc  L4809                      ; 47E0  90 27

L47E2:
        iny                             ; 47E2  C8
        cpy  #$01                       ; 47E3  C0 01
        bne  L47D7                      ; 47E5  D0 F0
        beq  L47E9                      ; 47E7  F0 00

L47E9:
        inc  PTR1                       ; 47E9  E6 FB
        bne  L47EF                      ; 47EB  D0 02
        inc  PTR1H                      ; 47ED  E6 FC

L47EF:
        lda  D2D58                      ; 47EF  AD 58 2D
        bne  L47F7                      ; 47F2  D0 03
        dec  D2D59                      ; 47F4  CE 59 2D

L47F7:
        dec  D2D58                      ; 47F7  CE 58 2D
        lda  D2D58                      ; 47FA  AD 58 2D
        bne  L47C1                      ; 47FD  D0 C2
        lda  D2D59                      ; 47FF  AD 59 2D
        bne  L47C1                      ; 4802  D0 BD

L4804:
        lda  #$01                       ; 4804  A9 01
        sta  X_COND                     ; 4806  8D DA 43

L4809:
        jmp  L45BF                      ; 4809  4C BF 45

X_TEST_ALPHABETIC:
        lda  D2D56                      ; 480C  AD 56 2D
        sta  PTR1                       ; 480F  85 FB
        lda  D2D57                      ; 4811  AD 57 2D
        sta  PTR1H                      ; 4814  85 FC
        lda  D2D58                      ; 4816  AD 58 2D
        sta  PTR2                       ; 4819  85 FD
        lda  D2D59                      ; 481B  AD 59 2D
        sta  PTR2H                      ; 481E  85 FE

L4820:
        ldy  #$00                       ; 4820  A0 00

L4822:
        lda  (PTR1),y                   ; 4822  B1 FB
        sta  a:RESULT,y                 ; 4824  99 28 00
        iny                             ; 4827  C8
        cpy  #$01                       ; 4828  C0 01
        bne  L4822                      ; 482A  D0 F6
        lda  #$20                       ; 482C  A9 20
        cmp  RESULT                     ; 482E  C5 28
        beq  L484A                      ; 4830  F0 18
        bcs  L4836                      ; 4832  B0 02
        bcc  L4836                      ; 4834  90 00

L4836:
        lda  #$41                       ; 4836  A9 41
        cmp  RESULT                     ; 4838  C5 28
        beq  L484A                      ; 483A  F0 0E
        bcs  L4809                      ; 483C  B0 CB
        bcc  L4840                      ; 483E  90 00

L4840:
        lda  #$5A                       ; 4840  A9 5A
        cmp  RESULT                     ; 4842  C5 28
        beq  L484A                      ; 4844  F0 04
        bcs  L484A                      ; 4846  B0 02
        bcc  L4809                      ; 4848  90 BF

L484A:
        inc  PTR1                       ; 484A  E6 FB
        bne  L4850                      ; 484C  D0 02
        inc  PTR1H                      ; 484E  E6 FC

L4850:
        lda  PTR2                       ; 4850  A5 FD
        bne  L4856                      ; 4852  D0 02
        dec  PTR2H                      ; 4854  C6 FE

L4856:
        dec  PTR2                       ; 4856  C6 FD
        lda  PTR2                       ; 4858  A5 FD
        bne  L4820                      ; 485A  D0 C4
        lda  PTR2H                      ; 485C  A5 FE
        bne  L4820                      ; 485E  D0 C0
        jmp  L4804                      ; 4860  4C 04 48

; X_ELSE: reached after the true branch -> X_SKIP_TO_SLOT (jump past the
; ELSE part).  X_TAKE_IMPERATIVE / X_SKIP_TO_SLOT are also the two exits of
; AT END, INVALID KEY, ON SIZE ERROR and FILTER-NUMERIC ON ERROR.
X_ELSE:
        lda  #$01                       ; 4863  A9 01
        cmp  X_COND                     ; 4865  CD DA 43
        beq  X_SKIP_TO_SLOT             ; 4868  F0 12
        bcs  X_TAKE_IMPERATIVE          ; 486A  B0 02
        bcc  X_TAKE_IMPERATIVE          ; 486C  90 00

X_TAKE_IMPERATIVE:
        clc                             ; 486E  18
        lda  #$04                       ; 486F  A9 04
        adc  IP                         ; 4871  65 65
        sta  IP                         ; 4873  85 65
        bcc  L4879                      ; 4875  90 02
        inc  IPH                        ; 4877  E6 66

L4879:
        jmp  X_STMT_DONE                ; 4879  4C 1A 24

X_SKIP_TO_SLOT:
        lda  OPND                       ; 487C  A5 68
        sta  LINE_LINK                  ; 487E  8D A1 16
        lda  OPNDH                      ; 4881  A5 69
        sta  LINE_LINK+1                ; 4883  8D A2 16
        lda  IP                         ; 4886  A5 65
        sta  PTR1                       ; 4888  85 FB
        lda  IPH                        ; 488A  A5 66
        sta  PTR1H                      ; 488C  85 FC
        clc                             ; 488E  18
        lda  #$02                       ; 488F  A9 02
        adc  PTR1                       ; 4891  65 FB
        sta  PTR1                       ; 4893  85 FB
        bcc  L4899                      ; 4895  90 02
        inc  PTR1H                      ; 4897  E6 FC

L4899:
        ldy  #$00                       ; 4899  A0 00

L489B:
        lda  (PTR1),y                   ; 489B  B1 FB
        sta  D43D8,y                    ; 489D  99 D8 43
        iny                             ; 48A0  C8
        cpy  #$02                       ; 48A1  C0 02
        bne  L489B                      ; 48A3  D0 F6
        lda  #$00                       ; 48A5  A9 00
        sta  D43DD                      ; 48A7  8D DD 43
        jmp  X_STMT_DONE                ; 48AA  4C 1A 24

X_NEXT:
        jsr  X_FETCH                    ; 48AD  20 C9 21
        jsr  X_TRACE_TOKEN              ; 48B0  20 9D 2C
        jmp  X_STMT_DONE                ; 48B3  4C 1A 24

X_ADD_SUBTRACT:
        lda  #$00                       ; 48B6  A9 00
        sta  X_DIV_ZERO                 ; 48B8  8D A1 4D
        jsr  X_FETCH                    ; 48BB  20 C9 21
        jsr  X_OPERAND                  ; 48BE  20 5B 2F
        ldy  #$00                       ; 48C1  A0 00

L48C3:
        lda  OPD,y                      ; 48C3  B9 62 2D
        sta  OPD_A,y                    ; 48C6  99 55 2D
        iny                             ; 48C9  C8
        cpy  #$0B                       ; 48CA  C0 0B
        bne  L48C3                      ; 48CC  D0 F5
        jsr  X_UNPACK_A                 ; 48CE  20 21 3A

L48D1:
        jsr  X_FETCH                    ; 48D1  20 C9 21
        lda  RW_TO                      ; 48D4  AD 30 1F
        cmp  VERB                       ; 48D7  C5 67
        beq  L4901                      ; 48D9  F0 26
        bcs  L48DF                      ; 48DB  B0 02
        bcc  L48DF                      ; 48DD  90 00

L48DF:
        lda  RW_GIVING                  ; 48DF  AD 2C 1D
        cmp  VERB                       ; 48E2  C5 67
        beq  L4916                      ; 48E4  F0 30
        bcs  L48EA                      ; 48E6  B0 02
        bcc  L48EA                      ; 48E8  90 00

L48EA:
        lda  RW_FROM                    ; 48EA  AD F4 1C
        cmp  VERB                       ; 48ED  C5 67
        beq  L4925                      ; 48EF  F0 34
        bcs  L48F5                      ; 48F1  B0 02
        bcc  L48F5                      ; 48F3  90 00

L48F5:
        jsr  X_OPERAND                  ; 48F5  20 5B 2F
        jsr  X_UNPACK_B                 ; 48F8  20 F6 3A
        jsr  L4A4C                      ; 48FB  20 4C 4A
        jmp  L48D1                      ; 48FE  4C D1 48

L4901:
        jsr  X_TRACE_TOKEN              ; 4901  20 9D 2C
        jsr  L2D36                      ; 4904  20 36 2D
        jsr  X_FETCH                    ; 4907  20 C9 21
        jsr  X_OPERAND                  ; 490A  20 5B 2F
        jsr  X_UNPACK_B                 ; 490D  20 F6 3A
        jsr  L4A4C                      ; 4910  20 4C 4A
        jmp  L495D                      ; 4913  4C 5D 49

L4916:
        jsr  X_TRACE_TOKEN              ; 4916  20 9D 2C
        jsr  L2D36                      ; 4919  20 36 2D
        jsr  X_FETCH                    ; 491C  20 C9 21
        jsr  X_OPERAND                  ; 491F  20 5B 2F
        jmp  L495D                      ; 4922  4C 5D 49

L4925:
        lda  D2E9F                      ; 4925  AD 9F 2E
        cmp  #$50                       ; 4928  C9 50
        beq  L4930                      ; 492A  F0 04
        bcs  L4938                      ; 492C  B0 0A
        bcc  L4938                      ; 492E  90 08

L4930:
        lda  #$40                       ; 4930  A9 40
        sta  D2E9F                      ; 4932  8D 9F 2E
        jmp  L493D                      ; 4935  4C 3D 49

L4938:
        lda  #$50                       ; 4938  A9 50
        sta  D2E9F                      ; 493A  8D 9F 2E

L493D:
        jsr  X_TRACE_TOKEN              ; 493D  20 9D 2C
        jsr  L2D36                      ; 4940  20 36 2D
        jsr  X_FETCH                    ; 4943  20 C9 21
        jsr  X_OPERAND                  ; 4946  20 5B 2F
        jsr  X_UNPACK_B                 ; 4949  20 F6 3A
        jsr  L4A4C                      ; 494C  20 4C 4A

L494F:
        jsr  X_FETCH                    ; 494F  20 C9 21
        lda  RW_GIVING                  ; 4952  AD 2C 1D
        cmp  VERB                       ; 4955  C5 67
        beq  L4916                      ; 4957  F0 BD
        bcs  X_ARITH_TAIL               ; 4959  B0 05
        bcc  X_ARITH_TAIL               ; 495B  90 03

L495D:
        jsr  X_FETCH                    ; 495D  20 C9 21

; ----------------------------------------------------------------------
;  X_ARITH_TAIL: common end of ADD/SUBTRACT/MULTIPLY/DIVIDE, result in
;  NUM_A, receiver in OPD.  [ROUNDED]: if the first dropped decimal is
;  >= 5, add 1 to the last kept digit (on the absolute value).
;  [ON] SIZE ERROR: if a non-zero integer digit does not fit, or
;  X_DIV_ZERO, the receiver is left unchanged and the imperative runs;
;  otherwise store and skip it.  Without SIZE ERROR the result is just
;  truncated by X_STORE_NUM.
; ----------------------------------------------------------------------
X_ARITH_TAIL:
        lda  RW_ROUNDED                 ; 4960  AD 82 1E
        cmp  VERB                       ; 4963  C5 67
        beq  X_ROUND                    ; 4965  F0 29
        bcs  L496B                      ; 4967  B0 02
        bcc  L496B                      ; 4969  90 00

L496B:
        lda  RW_ON                      ; 496B  AD 0B 1E
        cmp  VERB                       ; 496E  C5 67
        beq  L4981                      ; 4970  F0 0F
        bcs  L4976                      ; 4972  B0 02
        bcc  L4976                      ; 4974  90 00

L4976:
        lda  RW_SIZE                    ; 4976  AD CC 1E
        cmp  VERB                       ; 4979  C5 67
        beq  L4984                      ; 497B  F0 07
        bcs  L4987                      ; 497D  B0 08
        bcc  L4987                      ; 497F  90 06

L4981:
        jmp  L49FB                      ; 4981  4C FB 49

L4984:
        jmp  X_SIZE_ERROR               ; 4984  4C 01 4A

L4987:
        jsr  X_STORE_NUM                ; 4987  20 D7 3B
        jsr  X_TRACE_VALUE              ; 498A  20 30 42
        jmp  X_UNFETCH_DONE             ; 498D  4C E1 23

X_ROUND:
        jsr  X_TRACE_TOKEN              ; 4990  20 9D 2C
        jsr  L2D36                      ; 4993  20 36 2D
        lda  #<D2E8C                    ; 4996  A9 8C
        sta  PTR1                       ; 4998  85 FB
        lda  #>D2E8C                    ; 499A  A9 2E
        sta  PTR1H                      ; 499C  85 FC
        clc                             ; 499E  18
        lda  D2D6B                      ; 499F  AD 6B 2D
        adc  PTR1                       ; 49A2  65 FB
        sta  PTR1                       ; 49A4  85 FB
        bcc  L49AA                      ; 49A6  90 02
        inc  PTR1H                      ; 49A8  E6 FC

L49AA:
        ldy  #$00                       ; 49AA  A0 00

L49AC:
        lda  K_FIVE,y                   ; 49AC  B9 A3 0F
        cmp  (PTR1),y                   ; 49AF  D1 FB
        beq  L49B7                      ; 49B1  F0 04
        bcs  L49F5                      ; 49B3  B0 40
        bcc  L49BE                      ; 49B5  90 07

L49B7:
        iny                             ; 49B7  C8
        cpy  #$01                       ; 49B8  C0 01
        bne  L49AC                      ; 49BA  D0 F0
        beq  L49BE                      ; 49BC  F0 00

L49BE:
        lda  #$12                       ; 49BE  A9 12
        sta  RESULT                     ; 49C0  85 28
        clc                             ; 49C2  18
        lda  D2D6B                      ; 49C3  AD 6B 2D
        adc  RESULT                     ; 49C6  65 28
        sta  RESULT                     ; 49C8  85 28
        ldy  RESULT                     ; 49CA  A4 28
        ldx  RESULT                     ; 49CC  A6 28
        sed                             ; 49CE  F8
        clc                             ; 49CF  18
        dey                             ; 49D0  88
        lda  NUM_A,y                    ; 49D1  B9 7A 2E
        eor  #$50                       ; 49D4  49 50
        adc  #$31                       ; 49D6  69 31
        and  #$0F                       ; 49D8  29 0F
        ora  #$30                       ; 49DA  09 30
        sta  NUM_A,y                    ; 49DC  99 7A 2E
        dex                             ; 49DF  CA
        beq  L49F4                      ; 49E0  F0 12

L49E2:
        dey                             ; 49E2  88
        lda  NUM_A,y                    ; 49E3  B9 7A 2E
        eor  #$50                       ; 49E6  49 50
        adc  #$30                       ; 49E8  69 30
        and  #$0F                       ; 49EA  29 0F
        ora  #$30                       ; 49EC  09 30
        sta  NUM_A,y                    ; 49EE  99 7A 2E
        dex                             ; 49F1  CA
        bne  L49E2                      ; 49F2  D0 EE

L49F4:
        cld                             ; 49F4  D8

L49F5:
        jsr  X_FETCH                    ; 49F5  20 C9 21
        jmp  L496B                      ; 49F8  4C 6B 49

L49FB:
        jsr  X_TRACE_TOKEN              ; 49FB  20 9D 2C
        jsr  X_FETCH                    ; 49FE  20 C9 21

X_SIZE_ERROR:
        jsr  X_TRACE_TOKEN              ; 4A01  20 9D 2C
        jsr  X_FETCH                    ; 4A04  20 C9 21
        jsr  X_TRACE_TOKEN              ; 4A07  20 9D 2C
        lda  #$12                       ; 4A0A  A9 12
        sta  RESULT                     ; 4A0C  85 28
        sec                             ; 4A0E  38
        lda  RESULT                     ; 4A0F  A5 28
        sbc  D2D6A                      ; 4A11  ED 6A 2D
        sta  RESULT                     ; 4A14  85 28
        lda  #$00                       ; 4A16  A9 00
        cmp  RESULT                     ; 4A18  C5 28
        beq  L4A38                      ; 4A1A  F0 1C
        bcs  L4A20                      ; 4A1C  B0 02
        bcc  L4A20                      ; 4A1E  90 00

L4A20:
        ldy  #$00                       ; 4A20  A0 00

L4A22:
        lda  NUM_A,y                    ; 4A22  B9 7A 2E
        cmp  NUMBUF,y                   ; 4A25  D9 7B 0F
        beq  L4A2E                      ; 4A28  F0 04
        bcs  L4A35                      ; 4A2A  B0 09
        bcc  L4A35                      ; 4A2C  90 07

L4A2E:
        iny                             ; 4A2E  C8
        cpy  RESULT                     ; 4A2F  C4 28
        bne  L4A22                      ; 4A31  D0 EF
        beq  L4A38                      ; 4A33  F0 03

L4A35:
        jmp  X_TAKE_IMPERATIVE          ; 4A35  4C 6E 48

L4A38:
        lda  #$01                       ; 4A38  A9 01
        cmp  X_DIV_ZERO                 ; 4A3A  CD A1 4D
        beq  L4A35                      ; 4A3D  F0 F6
        bcs  L4A43                      ; 4A3F  B0 02
        bcc  L4A43                      ; 4A41  90 00

L4A43:
        jsr  X_STORE_NUM                ; 4A43  20 D7 3B
        jsr  X_TRACE_VALUE              ; 4A46  20 30 42
        jmp  X_SKIP_TO_SLOT             ; 4A49  4C 7C 48

L4A4C:
        lda  D2E9F                      ; 4A4C  AD 9F 2E
        cmp  D2EC6                      ; 4A4F  CD C6 2E
        beq  L4A71                      ; 4A52  F0 1D
        bcs  L4A58                      ; 4A54  B0 02
        bcc  L4A58                      ; 4A56  90 00

L4A58:
        lda  D2E9F                      ; 4A58  AD 9F 2E
        cmp  #$50                       ; 4A5B  C9 50
        beq  L4A98                      ; 4A5D  F0 39
        bcs  L4A63                      ; 4A5F  B0 02
        bcc  L4A63                      ; 4A61  90 00

L4A63:
        lda  D2EC6                      ; 4A63  AD C6 2E
        cmp  #$50                       ; 4A66  C9 50
        beq  L4A6E                      ; 4A68  F0 04
        bcs  L4A71                      ; 4A6A  B0 05
        bcc  L4A71                      ; 4A6C  90 03

L4A6E:
        jmp  L4B01                      ; 4A6E  4C 01 4B

L4A71:
        lda  #$12                       ; 4A71  A9 12
        sta  RESULT                     ; 4A73  85 28
        clc                             ; 4A75  18
        lda  D2EC9                      ; 4A76  AD C9 2E
        adc  RESULT                     ; 4A79  65 28
        sta  RESULT                     ; 4A7B  85 28
        ldy  RESULT                     ; 4A7D  A4 28
        ldx  RESULT                     ; 4A7F  A6 28
        sed                             ; 4A81  F8
        clc                             ; 4A82  18

L4A83:
        dey                             ; 4A83  88
        lda  NUM_B,y                    ; 4A84  B9 A2 2E
        eor  #$50                       ; 4A87  49 50
        adc  NUM_A,y                    ; 4A89  79 7A 2E
        and  #$0F                       ; 4A8C  29 0F
        ora  #$30                       ; 4A8E  09 30
        sta  NUM_A,y                    ; 4A90  99 7A 2E
        dex                             ; 4A93  CA
        bne  L4A83                      ; 4A94  D0 ED
        cld                             ; 4A96  D8
        rts                             ; 4A97  60

L4A98:
        ldy  #$00                       ; 4A98  A0 00

L4A9A:
        lda  NUM_B,y                    ; 4A9A  B9 A2 2E
        cmp  NUM_A,y                    ; 4A9D  D9 7A 2E
        beq  L4AA6                      ; 4AA0  F0 04
        bcs  L4ABA                      ; 4AA2  B0 16
        bcc  L4AE0                      ; 4AA4  90 3A

L4AA6:
        iny                             ; 4AA6  C8
        cpy  #$24                       ; 4AA7  C0 24
        bne  L4A9A                      ; 4AA9  D0 EF
        beq  L4AAD                      ; 4AAB  F0 00

L4AAD:
        ldy  #$00                       ; 4AAD  A0 00
        lda  #$30                       ; 4AAF  A9 30

L4AB1:
        sta  NUM_A,y                    ; 4AB1  99 7A 2E
        iny                             ; 4AB4  C8
        cpy  #$26                       ; 4AB5  C0 26
        bne  L4AB1                      ; 4AB7  D0 F8
        rts                             ; 4AB9  60

L4ABA:
        lda  #$40                       ; 4ABA  A9 40
        sta  D2E9F                      ; 4ABC  8D 9F 2E

L4ABF:
        ldy  #$24                       ; 4ABF  A0 24
        ldx  #$24                       ; 4AC1  A2 24
        sed                             ; 4AC3  F8
        sec                             ; 4AC4  38

L4AC5:
        dey                             ; 4AC5  88
        lda  NUM_A,y                    ; 4AC6  B9 7A 2E
        and  #$0F                       ; 4AC9  29 0F
        sta  W62                        ; 4ACB  85 62
        lda  NUM_B,y                    ; 4ACD  B9 A2 2E
        and  #$0F                       ; 4AD0  29 0F
        sbc  W62                        ; 4AD2  E5 62
        and  #$0F                       ; 4AD4  29 0F
        ora  #$30                       ; 4AD6  09 30
        sta  NUM_A,y                    ; 4AD8  99 7A 2E
        dex                             ; 4ADB  CA
        bne  L4AC5                      ; 4ADC  D0 E7
        cld                             ; 4ADE  D8
        rts                             ; 4ADF  60

L4AE0:
        ldy  #$24                       ; 4AE0  A0 24
        ldx  #$24                       ; 4AE2  A2 24
        sed                             ; 4AE4  F8
        sec                             ; 4AE5  38

L4AE6:
        dey                             ; 4AE6  88
        lda  NUM_B,y                    ; 4AE7  B9 A2 2E
        and  #$0F                       ; 4AEA  29 0F
        sta  W62                        ; 4AEC  85 62
        lda  NUM_A,y                    ; 4AEE  B9 7A 2E
        and  #$0F                       ; 4AF1  29 0F
        sbc  W62                        ; 4AF3  E5 62
        and  #$0F                       ; 4AF5  29 0F
        ora  #$30                       ; 4AF7  09 30
        sta  NUM_A,y                    ; 4AF9  99 7A 2E
        dex                             ; 4AFC  CA
        bne  L4AE6                      ; 4AFD  D0 E7
        cld                             ; 4AFF  D8
        rts                             ; 4B00  60

L4B01:
        ldy  #$00                       ; 4B01  A0 00

L4B03:
        lda  NUM_A,y                    ; 4B03  B9 7A 2E
        cmp  NUM_B,y                    ; 4B06  D9 A2 2E
        beq  L4B0F                      ; 4B09  F0 04
        bcs  L4AE0                      ; 4B0B  B0 D3
        bcc  L4B19                      ; 4B0D  90 0A

L4B0F:
        iny                             ; 4B0F  C8
        cpy  #$24                       ; 4B10  C0 24
        bne  L4B03                      ; 4B12  D0 EF
        beq  L4B16                      ; 4B14  F0 00

L4B16:
        jmp  L4AAD                      ; 4B16  4C AD 4A

L4B19:
        lda  #$50                       ; 4B19  A9 50
        sta  D2E9F                      ; 4B1B  8D 9F 2E
        jmp  L4ABF                      ; 4B1E  4C BF 4A
D4B21:
        .byte $85                       ; 4B21
D4B22:
        .byte $2A                       ; 4B22
D4B23:
        .byte $00                       ; 4B23
D4B24:
        .byte $00                       ; 4B24

X_MULTIPLY:
        lda  #$00                       ; 4B25  A9 00
        sta  X_DIV_ZERO                 ; 4B27  8D A1 4D
        jsr  X_FETCH                    ; 4B2A  20 C9 21
        jsr  X_OPERAND                  ; 4B2D  20 5B 2F
        ldy  #$00                       ; 4B30  A0 00

L4B32:
        lda  OPD,y                      ; 4B32  B9 62 2D
        sta  OPD_A,y                    ; 4B35  99 55 2D
        iny                             ; 4B38  C8
        cpy  #$0B                       ; 4B39  C0 0B
        bne  L4B32                      ; 4B3B  D0 F5
        jsr  X_UNPACK_A                 ; 4B3D  20 21 3A
        jsr  X_FETCH                    ; 4B40  20 C9 21
        jsr  X_TRACE_TOKEN              ; 4B43  20 9D 2C
        jsr  X_FETCH                    ; 4B46  20 C9 21
        jsr  X_OPERAND                  ; 4B49  20 5B 2F
        jsr  X_UNPACK_B                 ; 4B4C  20 F6 3A
        jsr  L4B55                      ; 4B4F  20 55 4B
        jmp  L494F                      ; 4B52  4C 4F 49

L4B55:
        ldy  #$00                       ; 4B55  A0 00
        lda  #$30                       ; 4B57  A9 30

L4B59:
        sta  D2E50,y                    ; 4B59  99 50 2E
        iny                             ; 4B5C  C8
        cpy  #$24                       ; 4B5D  C0 24
        bne  L4B59                      ; 4B5F  D0 F8
        lda  #<NUM_A                    ; 4B61  A9 7A
        sta  PTR1                       ; 4B63  85 FB
        lda  #>NUM_A                    ; 4B65  A9 2E
        sta  PTR1H                      ; 4B67  85 FC
        clc                             ; 4B69  18
        lda  D2EA0                      ; 4B6A  AD A0 2E
        adc  PTR1                       ; 4B6D  65 FB
        sta  PTR1                       ; 4B6F  85 FB
        bcc  L4B75                      ; 4B71  90 02
        inc  PTR1H                      ; 4B73  E6 FC

L4B75:
        lda  PTR1                       ; 4B75  A5 FB
        sta  D4B23                      ; 4B77  8D 23 4B
        lda  PTR1H                      ; 4B7A  A5 FC
        sta  D4B24                      ; 4B7C  8D 24 4B
        ldy  #$00                       ; 4B7F  A0 00

L4B81:
        lda  (PTR1),y                   ; 4B81  B1 FB
        cmp  NUMBUF,y                   ; 4B83  D9 7B 0F
        beq  L4B8C                      ; 4B86  F0 04
        bcs  L4B94                      ; 4B88  B0 0A
        bcc  L4B94                      ; 4B8A  90 08

L4B8C:
        iny                             ; 4B8C  C8
        cpy  D2D58                      ; 4B8D  CC 58 2D
        bne  L4B81                      ; 4B90  D0 EF
        beq  L4BC9                      ; 4B92  F0 35

L4B94:
        lda  #<NUM_B                    ; 4B94  A9 A2
        sta  PTR1                       ; 4B96  85 FB
        lda  #>NUM_B                    ; 4B98  A9 2E
        sta  PTR1H                      ; 4B9A  85 FC
        clc                             ; 4B9C  18
        lda  D2EC7                      ; 4B9D  AD C7 2E
        adc  PTR1                       ; 4BA0  65 FB
        sta  PTR1                       ; 4BA2  85 FB
        bcc  L4BA8                      ; 4BA4  90 02
        inc  PTR1H                      ; 4BA6  E6 FC

L4BA8:
        ldy  #$00                       ; 4BA8  A0 00

L4BAA:
        lda  (PTR1),y                   ; 4BAA  B1 FB
        cmp  NUMBUF,y                   ; 4BAC  D9 7B 0F
        beq  L4BB5                      ; 4BAF  F0 04
        bcs  L4BCA                      ; 4BB1  B0 17
        bcc  L4BCA                      ; 4BB3  90 15

L4BB5:
        iny                             ; 4BB5  C8
        cpy  OPD_SIZE                   ; 4BB6  CC 65 2D
        bne  L4BAA                      ; 4BB9  D0 EF
        beq  L4BBD                      ; 4BBB  F0 00

L4BBD:
        ldy  #$00                       ; 4BBD  A0 00
        lda  #$30                       ; 4BBF  A9 30

L4BC1:
        sta  NUM_A,y                    ; 4BC1  99 7A 2E
        iny                             ; 4BC4  C8
        cpy  #$26                       ; 4BC5  C0 26
        bne  L4BC1                      ; 4BC7  D0 F8

L4BC9:
        rts                             ; 4BC9  60

L4BCA:
        lda  D2EC8                      ; 4BCA  AD C8 2E
        sta  D4B22                      ; 4BCD  8D 22 4B
        lda  D2EC9                      ; 4BD0  AD C9 2E
        sta  D4B21                      ; 4BD3  8D 21 4B

L4BD6:
        lda  #$00                       ; 4BD6  A9 00
        cmp  D4B21                      ; 4BD8  CD 21 4B
        beq  L4BE1                      ; 4BDB  F0 04
        bcs  L4BE4                      ; 4BDD  B0 05
        bcc  L4BE4                      ; 4BDF  90 03

L4BE1:
        jmp  L4C97                      ; 4BE1  4C 97 4C

L4BE4:
        lda  #<D2EB4                    ; 4BE4  A9 B4
        sta  PTR2                       ; 4BE6  85 FD
        lda  #>D2EB4                    ; 4BE8  A9 2E
        sta  PTR2H                      ; 4BEA  85 FE
        lda  D4B21                      ; 4BEC  AD 21 4B
        sta  RESULT                     ; 4BEF  85 28
        dec  RESULT                     ; 4BF1  C6 28
        clc                             ; 4BF3  18
        lda  RESULT                     ; 4BF4  A5 28
        adc  PTR2                       ; 4BF6  65 FD
        sta  PTR2                       ; 4BF8  85 FD
        bcc  L4BFE                      ; 4BFA  90 02
        inc  PTR2H                      ; 4BFC  E6 FE

L4BFE:
        ldy  #$00                       ; 4BFE  A0 00

L4C00:
        lda  (PTR2),y                   ; 4C00  B1 FD
        sta  a:RESULT,y                 ; 4C02  99 28 00
        iny                             ; 4C05  C8
        cpy  #$01                       ; 4C06  C0 01
        bne  L4C00                      ; 4C08  D0 F6
        lda  #$0F                       ; 4C0A  A9 0F
        and  RESULT                     ; 4C0C  25 28
        sta  RESULT                     ; 4C0E  85 28
        lda  #$00                       ; 4C10  A9 00
        cmp  RESULT                     ; 4C12  C5 28
        beq  L4C1A                      ; 4C14  F0 04
        bcs  L4C20                      ; 4C16  B0 08
        bcc  L4C20                      ; 4C18  90 06

L4C1A:
        dec  D4B21                      ; 4C1A  CE 21 4B
        jmp  L4BD6                      ; 4C1D  4C D6 4B

L4C20:
        ldy  #$00                       ; 4C20  A0 00
        lda  #$30                       ; 4C22  A9 30

L4C24:
        sta  D2E08,y                    ; 4C24  99 08 2E
        iny                             ; 4C27  C8
        cpy  #$24                       ; 4C28  C0 24
        bne  L4C24                      ; 4C2A  D0 F8
        lda  D4B23                      ; 4C2C  AD 23 4B
        sta  PTR1                       ; 4C2F  85 FB
        lda  D4B24                      ; 4C31  AD 24 4B
        sta  PTR1H                      ; 4C34  85 FC
        lda  #<D2E08                    ; 4C36  A9 08
        sta  PTR2                       ; 4C38  85 FD
        lda  #>D2E08                    ; 4C3A  A9 2E
        sta  PTR2H                      ; 4C3C  85 FE
        lda  D2EA0                      ; 4C3E  AD A0 2E
        sta  TMP2A                      ; 4C41  85 2A
        clc                             ; 4C43  18
        lda  D4B21                      ; 4C44  AD 21 4B
        adc  TMP2A                      ; 4C47  65 2A
        sta  TMP2A                      ; 4C49  85 2A
        clc                             ; 4C4B  18
        lda  TMP2A                      ; 4C4C  A5 2A
        adc  PTR2                       ; 4C4E  65 FD
        sta  PTR2                       ; 4C50  85 FD
        bcc  L4C56                      ; 4C52  90 02
        inc  PTR2H                      ; 4C54  E6 FE

L4C56:
        ldy  #$00                       ; 4C56  A0 00

L4C58:
        lda  (PTR1),y                   ; 4C58  B1 FB
        sta  (PTR2),y                   ; 4C5A  91 FD
        iny                             ; 4C5C  C8
        cpy  D2D58                      ; 4C5D  CC 58 2D
        bne  L4C58                      ; 4C60  D0 F6
        lda  D2EA1                      ; 4C62  AD A1 2E
        sta  TMP29                      ; 4C65  85 29
        clc                             ; 4C67  18
        lda  D4B21                      ; 4C68  AD 21 4B
        adc  TMP29                      ; 4C6B  65 29
        sta  TMP29                      ; 4C6D  85 29
        clc                             ; 4C6F  18
        lda  #$12                       ; 4C70  A9 12
        adc  TMP29                      ; 4C72  65 29
        sta  TMP29                      ; 4C74  85 29

L4C76:
        ldy  TMP29                      ; 4C76  A4 29
        ldx  TMP29                      ; 4C78  A6 29
        sed                             ; 4C7A  F8
        clc                             ; 4C7B  18

L4C7C:
        dey                             ; 4C7C  88
        lda  D2E08,y                    ; 4C7D  B9 08 2E
        eor  #$50                       ; 4C80  49 50
        adc  D2E50,y                    ; 4C82  79 50 2E
        and  #$0F                       ; 4C85  29 0F
        ora  #$30                       ; 4C87  09 30
        sta  D2E50,y                    ; 4C89  99 50 2E
        dex                             ; 4C8C  CA
        bne  L4C7C                      ; 4C8D  D0 ED
        cld                             ; 4C8F  D8
        dec  RESULT                     ; 4C90  C6 28
        bne  L4C76                      ; 4C92  D0 E2
        jmp  L4C1A                      ; 4C94  4C 1A 4C

L4C97:
        lda  #$00                       ; 4C97  A9 00
        cmp  D4B22                      ; 4C99  CD 22 4B
        beq  L4CA2                      ; 4C9C  F0 04
        bcs  L4CA5                      ; 4C9E  B0 05
        bcc  L4CA5                      ; 4CA0  90 03

L4CA2:
        jmp  L4D5B                      ; 4CA2  4C 5B 4D

L4CA5:
        lda  #<NUM_B                    ; 4CA5  A9 A2
        sta  PTR2                       ; 4CA7  85 FD
        lda  #>NUM_B                    ; 4CA9  A9 2E
        sta  PTR2H                      ; 4CAB  85 FE
        lda  #$12                       ; 4CAD  A9 12
        sta  RESULT                     ; 4CAF  85 28
        sec                             ; 4CB1  38
        lda  RESULT                     ; 4CB2  A5 28
        sbc  D4B22                      ; 4CB4  ED 22 4B
        sta  RESULT                     ; 4CB7  85 28
        clc                             ; 4CB9  18
        lda  RESULT                     ; 4CBA  A5 28
        adc  PTR2                       ; 4CBC  65 FD
        sta  PTR2                       ; 4CBE  85 FD
        bcc  L4CC4                      ; 4CC0  90 02
        inc  PTR2H                      ; 4CC2  E6 FE

L4CC4:
        ldy  #$00                       ; 4CC4  A0 00

L4CC6:
        lda  (PTR2),y                   ; 4CC6  B1 FD
        sta  a:RESULT,y                 ; 4CC8  99 28 00
        iny                             ; 4CCB  C8
        cpy  #$01                       ; 4CCC  C0 01
        bne  L4CC6                      ; 4CCE  D0 F6
        lda  #$0F                       ; 4CD0  A9 0F
        and  RESULT                     ; 4CD2  25 28
        sta  RESULT                     ; 4CD4  85 28
        lda  #$00                       ; 4CD6  A9 00
        cmp  RESULT                     ; 4CD8  C5 28
        beq  L4CE0                      ; 4CDA  F0 04
        bcs  L4CE6                      ; 4CDC  B0 08
        bcc  L4CE6                      ; 4CDE  90 06

L4CE0:
        dec  D4B22                      ; 4CE0  CE 22 4B
        jmp  L4C97                      ; 4CE3  4C 97 4C

L4CE6:
        ldy  #$00                       ; 4CE6  A0 00
        lda  #$30                       ; 4CE8  A9 30

L4CEA:
        sta  D2E08,y                    ; 4CEA  99 08 2E
        iny                             ; 4CED  C8
        cpy  #$24                       ; 4CEE  C0 24
        bne  L4CEA                      ; 4CF0  D0 F8
        lda  D4B23                      ; 4CF2  AD 23 4B
        sta  PTR1                       ; 4CF5  85 FB
        lda  D4B24                      ; 4CF7  AD 24 4B
        sta  PTR1H                      ; 4CFA  85 FC
        lda  #<D2E08                    ; 4CFC  A9 08
        sta  PTR2                       ; 4CFE  85 FD
        lda  #>D2E08                    ; 4D00  A9 2E
        sta  PTR2H                      ; 4D02  85 FE
        clc                             ; 4D04  18
        lda  D2EA0                      ; 4D05  AD A0 2E
        adc  PTR2                       ; 4D08  65 FD
        sta  PTR2                       ; 4D0A  85 FD
        bcc  L4D10                      ; 4D0C  90 02
        inc  PTR2H                      ; 4D0E  E6 FE

L4D10:
        lda  D4B22                      ; 4D10  AD 22 4B
        sta  TMP29                      ; 4D13  85 29
        dec  TMP29                      ; 4D15  C6 29
        sec                             ; 4D17  38
        lda  PTR2                       ; 4D18  A5 FD
        sbc  TMP29                      ; 4D1A  E5 29
        sta  PTR2                       ; 4D1C  85 FD
        bcs  L4D22                      ; 4D1E  B0 02
        dec  PTR2H                      ; 4D20  C6 FE

L4D22:
        ldy  #$00                       ; 4D22  A0 00

L4D24:
        lda  (PTR1),y                   ; 4D24  B1 FB
        sta  (PTR2),y                   ; 4D26  91 FD
        iny                             ; 4D28  C8
        cpy  D2D58                      ; 4D29  CC 58 2D
        bne  L4D24                      ; 4D2C  D0 F6
        lda  #$12                       ; 4D2E  A9 12
        sta  TMP29                      ; 4D30  85 29
        clc                             ; 4D32  18
        lda  D2EA1                      ; 4D33  AD A1 2E
        adc  TMP29                      ; 4D36  65 29
        sta  TMP29                      ; 4D38  85 29

L4D3A:
        ldy  TMP29                      ; 4D3A  A4 29
        ldx  TMP29                      ; 4D3C  A6 29
        sed                             ; 4D3E  F8
        clc                             ; 4D3F  18

L4D40:
        dey                             ; 4D40  88
        lda  D2E08,y                    ; 4D41  B9 08 2E
        eor  #$50                       ; 4D44  49 50
        adc  D2E50,y                    ; 4D46  79 50 2E
        and  #$0F                       ; 4D49  29 0F
        ora  #$30                       ; 4D4B  09 30
        sta  D2E50,y                    ; 4D4D  99 50 2E
        dex                             ; 4D50  CA
        bne  L4D40                      ; 4D51  D0 ED
        cld                             ; 4D53  D8
        dec  RESULT                     ; 4D54  C6 28
        bne  L4D3A                      ; 4D56  D0 E2
        jmp  L4CE0                      ; 4D58  4C E0 4C

L4D5B:
        nop                             ; 4D5B  EA
        ldy  #$00                       ; 4D5C  A0 00

L4D5E:
        lda  D2E50,y                    ; 4D5E  B9 50 2E
        sta  NUM_A,y                    ; 4D61  99 7A 2E
        iny                             ; 4D64  C8
        cpy  #$24                       ; 4D65  C0 24
        bne  L4D5E                      ; 4D67  D0 F5

L4D69:
        lda  D2E9F                      ; 4D69  AD 9F 2E
        cmp  D2EC6                      ; 4D6C  CD C6 2E
        beq  L4D8B                      ; 4D6F  F0 1A
        bcs  L4D75                      ; 4D71  B0 02
        bcc  L4D75                      ; 4D73  90 00

L4D75:
        lda  D2E9F                      ; 4D75  AD 9F 2E
        cmp  #$50                       ; 4D78  C9 50
        beq  L4D91                      ; 4D7A  F0 15
        bcs  L4D80                      ; 4D7C  B0 02
        bcc  L4D80                      ; 4D7E  90 00

L4D80:
        lda  D2EC6                      ; 4D80  AD C6 2E
        cmp  #$50                       ; 4D83  C9 50
        beq  L4D91                      ; 4D85  F0 0A
        bcs  L4D8B                      ; 4D87  B0 02
        bcc  L4D8B                      ; 4D89  90 00

L4D8B:
        lda  #$40                       ; 4D8B  A9 40
        sta  D2E9F                      ; 4D8D  8D 9F 2E
        rts                             ; 4D90  60

L4D91:
        lda  #$50                       ; 4D91  A9 50
        sta  D2E9F                      ; 4D93  8D 9F 2E
        rts                             ; 4D96  60
D4D97:
        .byte $CD                       ; 4D97
D4D98:
        .byte $FF                       ; 4D98
D4D99:
        .byte $00                       ; 4D99
D4D9A:
        .byte $00                       ; 4D9A
D4D9B:
        .byte $00                       ; 4D9B
D4D9C:
        .byte $00                       ; 4D9C
D4D9D:
        .byte $00                       ; 4D9D
D4D9E:
        .byte $00                       ; 4D9E
D4D9F:
        .byte $00                       ; 4D9F
D4DA0:
        .byte $00                       ; 4DA0
X_DIV_ZERO:
        .byte $11                       ; 4DA1

X_DIVIDE:
        lda  #$00                       ; 4DA2  A9 00
        sta  X_DIV_ZERO                 ; 4DA4  8D A1 4D
        jsr  X_FETCH                    ; 4DA7  20 C9 21
        jsr  X_OPERAND                  ; 4DAA  20 5B 2F
        jsr  X_FETCH                    ; 4DAD  20 C9 21
        jsr  X_TRACE_TOKEN              ; 4DB0  20 9D 2C
        lda  RW_BY                      ; 4DB3  AD F0 1B
        cmp  VERB                       ; 4DB6  C5 67
        beq  L4DE0                      ; 4DB8  F0 26
        bcs  L4DBE                      ; 4DBA  B0 02
        bcc  L4DBE                      ; 4DBC  90 00

L4DBE:
        ldy  #$00                       ; 4DBE  A0 00

L4DC0:
        lda  OPD,y                      ; 4DC0  B9 62 2D
        sta  OPD_A,y                    ; 4DC3  99 55 2D
        iny                             ; 4DC6  C8
        cpy  #$0B                       ; 4DC7  C0 0B
        bne  L4DC0                      ; 4DC9  D0 F5
        jsr  X_UNPACK_A                 ; 4DCB  20 21 3A
        jsr  X_FETCH                    ; 4DCE  20 C9 21
        jsr  X_OPERAND                  ; 4DD1  20 5B 2F
        jsr  X_UNPACK_B                 ; 4DD4  20 F6 3A
        lda  OPD_SIZE                   ; 4DD7  AD 65 2D
        sta  D4D97                      ; 4DDA  8D 97 4D
        jmp  L4DFF                      ; 4DDD  4C FF 4D

L4DE0:
        jsr  X_UNPACK_B                 ; 4DE0  20 F6 3A
        lda  OPD_SIZE                   ; 4DE3  AD 65 2D
        sta  D4D97                      ; 4DE6  8D 97 4D
        jsr  X_FETCH                    ; 4DE9  20 C9 21
        jsr  X_OPERAND                  ; 4DEC  20 5B 2F
        ldy  #$00                       ; 4DEF  A0 00

L4DF1:
        lda  OPD,y                      ; 4DF1  B9 62 2D
        sta  OPD_A,y                    ; 4DF4  99 55 2D
        iny                             ; 4DF7  C8
        cpy  #$0B                       ; 4DF8  C0 0B
        bne  L4DF1                      ; 4DFA  D0 F5
        jsr  X_UNPACK_A                 ; 4DFC  20 21 3A

L4DFF:
        jsr  L4E05                      ; 4DFF  20 05 4E
        jmp  L494F                      ; 4E02  4C 4F 49

L4E05:
        lda  #<NUM_A                    ; 4E05  A9 7A
        sta  PTR1                       ; 4E07  85 FB
        lda  #>NUM_A                    ; 4E09  A9 2E
        sta  PTR1H                      ; 4E0B  85 FC
        lda  #<D2E08                    ; 4E0D  A9 08
        sta  PTR2                       ; 4E0F  85 FD
        lda  #>D2E08                    ; 4E11  A9 2E
        sta  PTR2H                      ; 4E13  85 FE
        ldy  #$00                       ; 4E15  A0 00
        lda  #$30                       ; 4E17  A9 30

L4E19:
        sta  (PTR2),y                   ; 4E19  91 FD
        iny                             ; 4E1B  C8
        cpy  #$24                       ; 4E1C  C0 24
        bne  L4E19                      ; 4E1E  D0 F9
        clc                             ; 4E20  18
        lda  D2EA0                      ; 4E21  AD A0 2E
        adc  PTR1                       ; 4E24  65 FB
        sta  PTR1                       ; 4E26  85 FB
        bcc  L4E2C                      ; 4E28  90 02
        inc  PTR1H                      ; 4E2A  E6 FC

L4E2C:
        clc                             ; 4E2C  18
        lda  D2EA0                      ; 4E2D  AD A0 2E
        adc  PTR2                       ; 4E30  65 FD
        sta  PTR2                       ; 4E32  85 FD
        bcc  L4E38                      ; 4E34  90 02
        inc  PTR2H                      ; 4E36  E6 FE

L4E38:
        ldy  #$00                       ; 4E38  A0 00

L4E3A:
        lda  (PTR1),y                   ; 4E3A  B1 FB
        cmp  NUMBUF,y                   ; 4E3C  D9 7B 0F
        beq  L4E45                      ; 4E3F  F0 04
        bcs  L4E53                      ; 4E41  B0 10
        bcc  L4E53                      ; 4E43  90 0E

L4E45:
        iny                             ; 4E45  C8
        cpy  D2D58                      ; 4E46  CC 58 2D
        bne  L4E3A                      ; 4E49  D0 EF
        beq  L4E4D                      ; 4E4B  F0 00

L4E4D:
        lda  #$01                       ; 4E4D  A9 01
        sta  X_DIV_ZERO                 ; 4E4F  8D A1 4D
        rts                             ; 4E52  60

L4E53:
        sec                             ; 4E53  38
        lda  PTR2                       ; 4E54  A5 FD
        sbc  D2EA1                      ; 4E56  ED A1 2E
        sta  PTR2                       ; 4E59  85 FD
        bcs  L4E5F                      ; 4E5B  B0 02
        dec  PTR2H                      ; 4E5D  C6 FE

L4E5F:
        ldy  #$00                       ; 4E5F  A0 00

L4E61:
        lda  (PTR1),y                   ; 4E61  B1 FB
        sta  (PTR2),y                   ; 4E63  91 FD
        iny                             ; 4E65  C8
        cpy  D2D58                      ; 4E66  CC 58 2D
        bne  L4E61                      ; 4E69  D0 F6
        lda  D2D58                      ; 4E6B  AD 58 2D
        sta  RESULT                     ; 4E6E  85 28
        lda  #$12                       ; 4E70  A9 12
        cmp  RESULT                     ; 4E72  C5 28
        beq  L4E84                      ; 4E74  F0 0E
        bcs  L4E7A                      ; 4E76  B0 02
        bcc  L4E7A                      ; 4E78  90 00

L4E7A:
        lda  PTR2                       ; 4E7A  A5 FD
        bne  L4E80                      ; 4E7C  D0 02
        dec  PTR2H                      ; 4E7E  C6 FE

L4E80:
        dec  PTR2                       ; 4E80  C6 FD
        inc  RESULT                     ; 4E82  E6 28

L4E84:
        lda  RESULT                     ; 4E84  A5 28
        sta  D4D98                      ; 4E86  8D 98 4D
        lda  PTR2                       ; 4E89  A5 FD
        sta  D4D99                      ; 4E8B  8D 99 4D
        lda  PTR2H                      ; 4E8E  A5 FE
        sta  D4D9A                      ; 4E90  8D 9A 4D
        lda  #<NUM_B                    ; 4E93  A9 A2
        sta  PTR1                       ; 4E95  85 FB
        lda  #<(L502D+1)                ; 4E97  A9 2E
        sta  PTR1H                      ; 4E99  85 FC
        lda  #<D2E50                    ; 4E9B  A9 50
        sta  PTR2                       ; 4E9D  85 FD
        lda  #>D2E50                    ; 4E9F  A9 2E
        sta  PTR2H                      ; 4EA1  85 FE
        ldy  #$00                       ; 4EA3  A0 00
        lda  #$30                       ; 4EA5  A9 30

L4EA7:
        sta  (PTR2),y                   ; 4EA7  91 FD
        iny                             ; 4EA9  C8
        cpy  #$24                       ; 4EAA  C0 24
        bne  L4EA7                      ; 4EAC  D0 F9
        clc                             ; 4EAE  18
        lda  D2EC7                      ; 4EAF  AD C7 2E
        adc  PTR1                       ; 4EB2  65 FB
        sta  PTR1                       ; 4EB4  85 FB
        bcc  L4EBA                      ; 4EB6  90 02
        inc  PTR1H                      ; 4EB8  E6 FC

L4EBA:
        clc                             ; 4EBA  18
        lda  D2EC7                      ; 4EBB  AD C7 2E
        adc  PTR2                       ; 4EBE  65 FD
        sta  PTR2                       ; 4EC0  85 FD
        bcc  L4EC6                      ; 4EC2  90 02
        inc  PTR2H                      ; 4EC4  E6 FE

L4EC6:
        sec                             ; 4EC6  38
        lda  PTR2                       ; 4EC7  A5 FD
        sbc  D2EA1                      ; 4EC9  ED A1 2E
        sta  PTR2                       ; 4ECC  85 FD
        bcs  L4ED2                      ; 4ECE  B0 02
        dec  PTR2H                      ; 4ED0  C6 FE

L4ED2:
        ldy  #$00                       ; 4ED2  A0 00

L4ED4:
        lda  (PTR1),y                   ; 4ED4  B1 FB
        sta  (PTR2),y                   ; 4ED6  91 FD
        iny                             ; 4ED8  C8
        cpy  D4D97                      ; 4ED9  CC 97 4D
        bne  L4ED4                      ; 4EDC  D0 F6
        lda  PTR2                       ; 4EDE  A5 FD
        sta  PTR1                       ; 4EE0  85 FB
        lda  PTR2H                      ; 4EE2  A5 FE
        sta  PTR1H                      ; 4EE4  85 FC
        clc                             ; 4EE6  18
        lda  D2EA1                      ; 4EE7  AD A1 2E
        adc  D4D97                      ; 4EEA  6D 97 4D
        sta  D4D97                      ; 4EED  8D 97 4D
        ldy  #$00                       ; 4EF0  A0 00
        lda  #$30                       ; 4EF2  A9 30

L4EF4:
        sta  D2E2C,y                    ; 4EF4  99 2C 2E
        iny                             ; 4EF7  C8
        cpy  #$12                       ; 4EF8  C0 12
        bne  L4EF4                      ; 4EFA  D0 F8
        lda  #<NUM_A                    ; 4EFC  A9 7A
        sta  PTR2                       ; 4EFE  85 FD
        lda  #>NUM_A                    ; 4F00  A9 2E
        sta  PTR2H                      ; 4F02  85 FE
        ldy  #$00                       ; 4F04  A0 00
        lda  #$30                       ; 4F06  A9 30

L4F08:
        sta  (PTR2),y                   ; 4F08  91 FD
        iny                             ; 4F0A  C8
        cpy  #$24                       ; 4F0B  C0 24
        bne  L4F08                      ; 4F0D  D0 F9
        clc                             ; 4F0F  18
        lda  D2EC7                      ; 4F10  AD C7 2E
        adc  PTR2                       ; 4F13  65 FD
        sta  PTR2                       ; 4F15  85 FD
        bcc  L4F1B                      ; 4F17  90 02
        inc  PTR2H                      ; 4F19  E6 FE

L4F1B:
        sec                             ; 4F1B  38
        lda  PTR2                       ; 4F1C  A5 FD
        sbc  D2EA1                      ; 4F1E  ED A1 2E
        sta  PTR2                       ; 4F21  85 FD
        bcs  L4F27                      ; 4F23  B0 02
        dec  PTR2H                      ; 4F25  C6 FE

L4F27:
        ldy  #$00                       ; 4F27  A0 00

L4F29:
        lda  K_ZERO,y                   ; 4F29  B9 A2 0F
        cmp  (PTR1),y                   ; 4F2C  D1 FB
        beq  L4F34                      ; 4F2E  F0 04
        bcs  L4F4D                      ; 4F30  B0 1B
        bcc  L4F4D                      ; 4F32  90 19

L4F34:
        iny                             ; 4F34  C8
        cpy  #$01                       ; 4F35  C0 01
        bne  L4F29                      ; 4F37  D0 F0
        beq  L4F3B                      ; 4F39  F0 00

L4F3B:
        inc  PTR2                       ; 4F3B  E6 FD
        bne  L4F41                      ; 4F3D  D0 02
        inc  PTR2H                      ; 4F3F  E6 FE

L4F41:
        inc  PTR1                       ; 4F41  E6 FB
        bne  L4F47                      ; 4F43  D0 02
        inc  PTR1H                      ; 4F45  E6 FC

L4F47:
        dec  D4D97                      ; 4F47  CE 97 4D
        bne  L4F27                      ; 4F4A  D0 DB
        rts                             ; 4F4C  60

L4F4D:
        ldy  #$00                       ; 4F4D  A0 00

L4F4F:
        lda  (PTR1),y                   ; 4F4F  B1 FB
        sta  D2E3D,y                    ; 4F51  99 3D 2E
        iny                             ; 4F54  C8
        cpy  #$01                       ; 4F55  C0 01
        bne  L4F4F                      ; 4F57  D0 F6
        inc  PTR1                       ; 4F59  E6 FB
        bne  L4F5F                      ; 4F5B  D0 02
        inc  PTR1H                      ; 4F5D  E6 FC

L4F5F:
        lda  PTR1                       ; 4F5F  A5 FB
        sta  D4D9D                      ; 4F61  8D 9D 4D
        lda  PTR1H                      ; 4F64  A5 FC
        sta  D4D9E                      ; 4F66  8D 9E 4D
        lda  PTR2                       ; 4F69  A5 FD
        sta  D4D9F                      ; 4F6B  8D 9F 4D
        lda  PTR2H                      ; 4F6E  A5 FE
        sta  D4DA0                      ; 4F70  8D A0 4D
        lda  #<D2E2C                    ; 4F73  A9 2C
        sta  PTR1                       ; 4F75  85 FB
        lda  #>D2E2C                    ; 4F77  A9 2E
        sta  PTR1H                      ; 4F79  85 FC
        lda  #$12                       ; 4F7B  A9 12
        sta  RESULT                     ; 4F7D  85 28
        sec                             ; 4F7F  38
        lda  RESULT                     ; 4F80  A5 28
        sbc  D4D98                      ; 4F82  ED 98 4D
        sta  RESULT                     ; 4F85  85 28
        clc                             ; 4F87  18
        lda  RESULT                     ; 4F88  A5 28
        adc  PTR1                       ; 4F8A  65 FB
        sta  PTR1                       ; 4F8C  85 FB
        bcc  L4F92                      ; 4F8E  90 02
        inc  PTR1H                      ; 4F90  E6 FC

L4F92:
        lda  PTR1                       ; 4F92  A5 FB
        sta  D4D9B                      ; 4F94  8D 9B 4D
        lda  PTR1H                      ; 4F97  A5 FC
        sta  D4D9C                      ; 4F99  8D 9C 4D

L4F9C:
        lda  D4D99                      ; 4F9C  AD 99 4D
        sta  PTR1                       ; 4F9F  85 FB
        lda  D4D9A                      ; 4FA1  AD 9A 4D
        sta  PTR1H                      ; 4FA4  85 FC
        lda  D4D9B                      ; 4FA6  AD 9B 4D
        sta  PTR2                       ; 4FA9  85 FD
        lda  D4D9C                      ; 4FAB  AD 9C 4D
        sta  PTR2H                      ; 4FAE  85 FE
        ldy  #$00                       ; 4FB0  A0 00

L4FB2:
        lda  (PTR1),y                   ; 4FB2  B1 FB
        cmp  (PTR2),y                   ; 4FB4  D1 FD
        beq  L4FBC                      ; 4FB6  F0 04
        bcs  L4FC4                      ; 4FB8  B0 0A
        bcc  L5018                      ; 4FBA  90 5C

L4FBC:
        iny                             ; 4FBC  C8
        cpy  D4D98                      ; 4FBD  CC 98 4D
        bne  L4FB2                      ; 4FC0  D0 F0
        beq  L5018                      ; 4FC2  F0 54

L4FC4:
        dec  D4D97                      ; 4FC4  CE 97 4D
        bne  L4FCD                      ; 4FC7  D0 04
        jsr  L4D69                      ; 4FC9  20 69 4D
        rts                             ; 4FCC  60

L4FCD:
        lda  PTR2                       ; 4FCD  A5 FD
        sta  PTR1                       ; 4FCF  85 FB
        lda  PTR2H                      ; 4FD1  A5 FE
        sta  PTR1H                      ; 4FD3  85 FC
        inc  PTR1                       ; 4FD5  E6 FB
        bne  L4FDB                      ; 4FD7  D0 02
        inc  PTR1H                      ; 4FD9  E6 FC

L4FDB:
        ldy  #$00                       ; 4FDB  A0 00

L4FDD:
        lda  (PTR1),y                   ; 4FDD  B1 FB
        sta  (PTR2),y                   ; 4FDF  91 FD
        iny                             ; 4FE1  C8
        cpy  D4D98                      ; 4FE2  CC 98 4D
        bne  L4FDD                      ; 4FE5  D0 F6
        lda  D4D9D                      ; 4FE7  AD 9D 4D
        sta  PTR1                       ; 4FEA  85 FB
        lda  D4D9E                      ; 4FEC  AD 9E 4D
        sta  PTR1H                      ; 4FEF  85 FC
        ldy  #$00                       ; 4FF1  A0 00

L4FF3:
        lda  (PTR1),y                   ; 4FF3  B1 FB
        sta  D2E3D,y                    ; 4FF5  99 3D 2E
        iny                             ; 4FF8  C8
        cpy  #$01                       ; 4FF9  C0 01
        bne  L4FF3                      ; 4FFB  D0 F6
        inc  PTR1                       ; 4FFD  E6 FB
        bne  L5003                      ; 4FFF  D0 02
        inc  PTR1H                      ; 5001  E6 FC

L5003:
        lda  PTR1                       ; 5003  A5 FB
        sta  D4D9D                      ; 5005  8D 9D 4D
        lda  PTR1H                      ; 5008  A5 FC
        sta  D4D9E                      ; 500A  8D 9E 4D
        inc  D4D9F                      ; 500D  EE 9F 4D
        bne  L5015                      ; 5010  D0 03
        inc  D4DA0                      ; 5012  EE A0 4D

L5015:
        jmp  L4F9C                      ; 5015  4C 9C 4F

L5018:
        ldy  D4D98                      ; 5018  AC 98 4D
        ldx  D4D98                      ; 501B  AE 98 4D
        sed                             ; 501E  F8
        sec                             ; 501F  38

L5020:
        dey                             ; 5020  88
        lda  (PTR1),y                   ; 5021  B1 FB
        and  #$0F                       ; 5023  29 0F
        sta  W62                        ; 5025  85 62
        lda  (PTR2),y                   ; 5027  B1 FD
        and  #$0F                       ; 5029  29 0F
        sbc  W62                        ; 502B  E5 62

L502D:
        and  #$0F                       ; 502D  29 0F
        ora  #$30                       ; 502F  09 30
        sta  (PTR2),y                   ; 5031  91 FD
        dex                             ; 5033  CA
        bne  L5020                      ; 5034  D0 EA
        cld                             ; 5036  D8
        lda  D4D9F                      ; 5037  AD 9F 4D
        sta  PTR1                       ; 503A  85 FB
        lda  D4DA0                      ; 503C  AD A0 4D
        sta  PTR1H                      ; 503F  85 FC
        ldy  #$00                       ; 5041  A0 00

L5043:
        lda  (PTR1),y                   ; 5043  B1 FB
        sta  a:RESULT,y                 ; 5045  99 28 00
        iny                             ; 5048  C8
        cpy  #$01                       ; 5049  C0 01
        bne  L5043                      ; 504B  D0 F6
        inc  RESULT                     ; 504D  E6 28
        ldy  #$00                       ; 504F  A0 00

L5051:
        lda  a:RESULT,y                 ; 5051  B9 28 00
        sta  (PTR1),y                   ; 5054  91 FB
        iny                             ; 5056  C8
        cpy  #$01                       ; 5057  C0 01
        bne  L5051                      ; 5059  D0 F6
        jmp  L4F9C                      ; 505B  4C 9C 4F

X_ACCEPT_TARGET:
        jsr  X_FETCH                    ; 505E  20 C9 21
        jsr  X_OPERAND                  ; 5061  20 5B 2F

X_ACCEPT_FILL:
        lda  OPD_ADDR                   ; 5064  AD 63 2D
        sta  PTR2                       ; 5067  85 FD
        lda  D2D64                      ; 5069  AD 64 2D
        sta  PTR2H                      ; 506C  85 FE
        lda  OPD_SIZE                   ; 506E  AD 65 2D
        sta  D2D58                      ; 5071  8D 58 2D
        lda  D2D66                      ; 5074  AD 66 2D
        sta  D2D59                      ; 5077  8D 59 2D
        lda  OPD_SIZE                   ; 507A  AD 65 2D
        sta  PTR1                       ; 507D  85 FB
        lda  D2D66                      ; 507F  AD 66 2D
        sta  PTR1H                      ; 5082  85 FC
        lda  K_SPACE                    ; 5084  AD 92 0F
        sta  RESULT                     ; 5087  85 28

L5089:
        ldy  #$00                       ; 5089  A0 00

L508B:
        lda  a:RESULT,y                 ; 508B  B9 28 00
        sta  (PTR2),y                   ; 508E  91 FD
        iny                             ; 5090  C8
        cpy  #$01                       ; 5091  C0 01
        bne  L508B                      ; 5093  D0 F6
        inc  PTR2                       ; 5095  E6 FD
        bne  L509B                      ; 5097  D0 02
        inc  PTR2H                      ; 5099  E6 FE

L509B:
        lda  PTR1                       ; 509B  A5 FB
        bne  L50A1                      ; 509D  D0 02
        dec  PTR1H                      ; 509F  C6 FC

L50A1:
        dec  PTR1                       ; 50A1  C6 FB
        lda  PTR1                       ; 50A3  A5 FB
        bne  L5089                      ; 50A5  D0 E2
        lda  PTR1H                      ; 50A7  A5 FC
        bne  L5089                      ; 50A9  D0 DE
        rts                             ; 50AB  60

; X_ACCEPT: fill the item with spaces, INPUT_LINE, copy INBUF up to the CR
; or the item size (no numeric conversion; see FILTER-NUMERIC).
X_ACCEPT:
        jsr  X_ACCEPT_TARGET            ; 50AC  20 5E 50

X_ACCEPT_LINE:
        jsr  INPUT_LINE                 ; 50AF  20 49 1B
        lda  #<INBUF                    ; 50B2  A9 D9
        sta  PTR1                       ; 50B4  85 FB
        lda  #>INBUF                    ; 50B6  A9 0E
        sta  PTR1H                      ; 50B8  85 FC
        lda  OPD_ADDR                   ; 50BA  AD 63 2D
        sta  PTR2                       ; 50BD  85 FD
        lda  D2D64                      ; 50BF  AD 64 2D
        sta  PTR2H                      ; 50C2  85 FE

L50C4:
        ldy  #$00                       ; 50C4  A0 00

L50C6:
        lda  (PTR1),y                   ; 50C6  B1 FB
        cmp  K_CR,y                     ; 50C8  D9 A5 0F
        beq  L50D1                      ; 50CB  F0 04
        bcs  L50D8                      ; 50CD  B0 09
        bcc  L50D8                      ; 50CF  90 07

L50D1:
        iny                             ; 50D1  C8
        cpy  #$01                       ; 50D2  C0 01
        bne  L50C6                      ; 50D4  D0 F0
        beq  X_ACCEPT_DONE              ; 50D6  F0 2C

L50D8:
        ldy  #$00                       ; 50D8  A0 00

L50DA:
        lda  (PTR1),y                   ; 50DA  B1 FB
        sta  (PTR2),y                   ; 50DC  91 FD
        iny                             ; 50DE  C8
        cpy  #$01                       ; 50DF  C0 01
        bne  L50DA                      ; 50E1  D0 F7
        inc  PTR1                       ; 50E3  E6 FB
        bne  L50E9                      ; 50E5  D0 02
        inc  PTR1H                      ; 50E7  E6 FC

L50E9:
        inc  PTR2                       ; 50E9  E6 FD
        bne  L50EF                      ; 50EB  D0 02
        inc  PTR2H                      ; 50ED  E6 FE

L50EF:
        lda  D2D58                      ; 50EF  AD 58 2D
        bne  L50F7                      ; 50F2  D0 03
        dec  D2D59                      ; 50F4  CE 59 2D

L50F7:
        dec  D2D58                      ; 50F7  CE 58 2D
        lda  D2D58                      ; 50FA  AD 58 2D
        bne  L50C4                      ; 50FD  D0 C5
        lda  D2D59                      ; 50FF  AD 59 2D
        bne  L50C4                      ; 5102  D0 C0

X_ACCEPT_DONE:
        jsr  X_TRACE_VALUE              ; 5104  20 30 42
        jmp  X_STMT_DONE                ; 5107  4C 1A 24

; X_ACCEPT_1_KEY (extension): fill the item with spaces, wait for one key
; (IO_GETKEY on FCB_KBD) and store it in the first byte.
X_ACCEPT_1_KEY:
        jsr  X_ACCEPT_TARGET            ; 510A  20 5E 50

X_ACCEPT_1_KEY_GET:
        ldx  #<FCB_KBD                  ; 510D  A2 B5
        ldy  #>FCB_KBD                  ; 510F  A0 0E
        jsr  IO_GETKEY                  ; 5111  20 7A 0D
        bcs  L5132                      ; 5114  B0 1C
        lda  OPD_ADDR                   ; 5116  AD 63 2D
        sta  PTR2                       ; 5119  85 FD
        lda  D2D64                      ; 511B  AD 64 2D
        sta  PTR2H                      ; 511E  85 FE
        ldy  #$00                       ; 5120  A0 00

L5122:
        lda  INBUF,y                    ; 5122  B9 D9 0E
        sta  (PTR2),y                   ; 5125  91 FD
        iny                             ; 5127  C8
        cpy  #$01                       ; 5128  C0 01
        bne  L5122                      ; 512A  D0 F6
        jsr  X_TRACE_VALUE              ; 512C  20 30 42
        jmp  X_STMT_DONE                ; 512F  4C 1A 24

L5132:
        brk                             ; 5132  00
X_SCREEN_FCB:
        .byte $03,$03                   ; 5133
D5135:
        .byte $00                       ; 5135
D5136:
        .byte $00                       ; 5136
D5137:
        .byte $00                       ; 5137
D5138:
        .byte $00                       ; 5138

L5139:
        brk                             ; 5139  00
D513A:
        .byte $17                       ; 513A
D513B:
        .byte $CD                       ; 513B
X_DISP_COL:
        .byte $E3                       ; 513C
X_DISP_ROW:
        .byte $44                       ; 513D
X_DISP_OPEN:
        .byte $F0                       ; 513E

; ----------------------------------------------------------------------
;  X_DISPLAY: DISPLAY item item ...  Each item's bytes are written as-is
;  (IO_WRITE through X_SCREEN_FCB: device 3, LFN 3) with no separator
;  and NO newline - programs DISPLAY a CHR 13 item themselves.  After
;  each item the cursor position is read with PLOT into X_DISP_COL/ROW
;  and X_DISP_OPEN = 1; these are only used by the debugger/trace
;  (X_END_DISPLAY_LINE, X_RESTORE_COLUMN).
; ----------------------------------------------------------------------
X_DISPLAY:
        jsr  X_FETCH                    ; 513F  20 C9 21

X_DISPLAY_ITEM:
        jsr  X_OPERAND                  ; 5142  20 5B 2F
        lda  OPD_ADDR                   ; 5145  AD 63 2D
        sta  D5135                      ; 5148  8D 35 51
        lda  D2D64                      ; 514B  AD 64 2D
        sta  D5136                      ; 514E  8D 36 51
        lda  OPD_SIZE                   ; 5151  AD 65 2D
        sta  D5137                      ; 5154  8D 37 51
        lda  D2D66                      ; 5157  AD 66 2D
        sta  D5138                      ; 515A  8D 38 51
        ldx  #<X_SCREEN_FCB             ; 515D  A2 33
        ldy  #>X_SCREEN_FCB             ; 515F  A0 51
        jsr  IO_WRITE                   ; 5161  20 6D 0C
        bcs  L5139                      ; 5164  B0 D3
        lda  #$01                       ; 5166  A9 01
        sta  X_DISP_OPEN                ; 5168  8D 3E 51
        sec                             ; 516B  38
        jsr  PLOT                       ; 516C  20 F0 FF
        sty  X_DISP_COL                 ; 516F  8C 3C 51
        stx  X_DISP_ROW                 ; 5172  8E 3D 51
        jsr  X_FETCH                    ; 5175  20 C9 21
        lda  #$0A                       ; 5178  A9 0A
        cmp  VERB                       ; 517A  C5 67
        beq  X_DISPLAY_ITEM             ; 517C  F0 C4
        bcs  X_DISPLAY_END              ; 517E  B0 02
        bcc  X_DISPLAY_END              ; 5180  90 00

X_DISPLAY_END:
        jmp  X_UNFETCH_DONE             ; 5182  4C E1 23

X_SET:
        jsr  X_FETCH                    ; 5185  20 C9 21
        jsr  X_OPERAND                  ; 5188  20 5B 2F
        ldy  #$00                       ; 518B  A0 00

L518D:
        lda  OPD,y                      ; 518D  B9 62 2D
        sta  OPD_A,y                    ; 5190  99 55 2D
        iny                             ; 5193  C8
        cpy  #$0B                       ; 5194  C0 0B
        bne  L518D                      ; 5196  D0 F5
        jsr  X_FETCH                    ; 5198  20 C9 21
        jsr  X_TRACE_TOKEN              ; 519B  20 9D 2C
        jsr  X_FETCH                    ; 519E  20 C9 21
        jsr  X_OPERAND                  ; 51A1  20 5B 2F
        lda  #$00                       ; 51A4  A9 00
        cmp  OPD_PIC                    ; 51A6  CD 68 2D
        beq  L51AF                      ; 51A9  F0 04
        bcs  L51B2                      ; 51AB  B0 05
        bcc  L51B2                      ; 51AD  90 03

L51AF:
        jmp  L5280                      ; 51AF  4C 80 52

L51B2:
        jsr  X_UNPACK_B                 ; 51B2  20 F6 3A
        lda  #$04                       ; 51B5  A9 04
        cmp  OPD_SIZE                   ; 51B7  CD 65 2D
        beq  L51D5                      ; 51BA  F0 19
        bcs  L51D5                      ; 51BC  B0 17
        bcc  L51C0                      ; 51BE  90 00

L51C0:
        ldy  #$00                       ; 51C0  A0 00

L51C2:
        lda  NUMBUF,y                   ; 51C2  B9 7B 0F
        cmp  NUM_B,y                    ; 51C5  D9 A2 2E
        beq  L51CE                      ; 51C8  F0 04
        bcs  L5200                      ; 51CA  B0 34
        bcc  L5200                      ; 51CC  90 32

L51CE:
        iny                             ; 51CE  C8
        cpy  #$0E                       ; 51CF  C0 0E
        bne  L51C2                      ; 51D1  D0 EF
        beq  L51D5                      ; 51D3  F0 00

L51D5:
        lda  D2D58                      ; 51D5  AD 58 2D
        sta  PTR1                       ; 51D8  85 FB
        lda  D2D59                      ; 51DA  AD 59 2D
        sta  PTR1H                      ; 51DD  85 FC
        ldy  #$00                       ; 51DF  A0 00

L51E1:
        lda  (PTR1),y                   ; 51E1  B1 FB
        sta  D2ED4,y                    ; 51E3  99 D4 2E
        iny                             ; 51E6  C8
        cpy  #$0A                       ; 51E7  C0 0A
        bne  L51E1                      ; 51E9  D0 F6
        ldy  #$00                       ; 51EB  A0 00

L51ED:
        lda  D2EB0,y                    ; 51ED  B9 B0 2E
        cmp  D2ED8,y                    ; 51F0  D9 D8 2E
        beq  L51F9                      ; 51F3  F0 04
        bcs  L5200                      ; 51F5  B0 09
        bcc  L5203                      ; 51F7  90 0A

L51F9:
        iny                             ; 51F9  C8
        cpy  #$04                       ; 51FA  C0 04
        bne  L51ED                      ; 51FC  D0 EF
        beq  L5203                      ; 51FE  F0 03

L5200:
        jmp  X_SUBSCRIPT_ERROR          ; 5200  4C 8D 34

L5203:
        lda  #<D2EB0                    ; 5203  A9 B0
        sta  PTR1                       ; 5205  85 FB
        lda  #>D2EB0                    ; 5207  A9 2E
        sta  PTR1H                      ; 5209  85 FC
        lda  #<D2F06                    ; 520B  A9 06
        sta  PTR2                       ; 520D  85 FD
        lda  #>D2F06                    ; 520F  A9 2F
        sta  PTR2H                      ; 5211  85 FE
        lda  #$02                       ; 5213  A9 02
        sta  TMP2A                      ; 5215  85 2A
        jsr  PACK_BCD                   ; 5217  20 61 1A
        lda  #<D2F05                    ; 521A  A9 05
        sta  PTR1                       ; 521C  85 FB
        lda  #>D2F05                    ; 521E  A9 2F
        sta  PTR1H                      ; 5220  85 FC
        jsr  BCD_TO_BIN                 ; 5222  20 0A 08
        lda  K_WORD_0+1                 ; 5225  AD 10 17
        cmp  PTR2H                      ; 5228  C5 FE
        beq  L5230                      ; 522A  F0 04
        bcs  L523B                      ; 522C  B0 0D
        bcc  L523B                      ; 522E  90 0B

L5230:
        lda  K_WORD_0                   ; 5230  AD 0F 17
        cmp  PTR2                       ; 5233  C5 FD
        beq  L5200                      ; 5235  F0 C9
        bcs  L523B                      ; 5237  B0 02
        bcc  L523B                      ; 5239  90 00

L523B:
        lda  PTR2                       ; 523B  A5 FD
        bne  L5241                      ; 523D  D0 02
        dec  PTR2H                      ; 523F  C6 FE

L5241:
        dec  PTR2                       ; 5241  C6 FD
        lda  D2EDC                      ; 5243  AD DC 2E
        sta  PTR1                       ; 5246  85 FB
        lda  D2EDD                      ; 5248  AD DD 2E
        sta  PTR1H                      ; 524B  85 FC
        jsr  MUL16                      ; 524D  20 A6 0A
        lda  D2D56                      ; 5250  AD 56 2D
        sta  PTR1                       ; 5253  85 FB
        lda  D2D57                      ; 5255  AD 57 2D
        sta  PTR1H                      ; 5258  85 FC
        ldy  #$00                       ; 525A  A0 00

L525C:
        lda  a:PTR2,y                   ; 525C  B9 FD 00
        sta  (PTR1),y                   ; 525F  91 FB
        iny                             ; 5261  C8
        cpy  #$02                       ; 5262  C0 02
        bne  L525C                      ; 5264  D0 F6
        clc                             ; 5266  18
        lda  #$02                       ; 5267  A9 02
        adc  PTR1                       ; 5269  65 FB
        sta  PTR1                       ; 526B  85 FB
        bcc  L5271                      ; 526D  90 02
        inc  PTR1H                      ; 526F  E6 FC

L5271:
        ldy  #$00                       ; 5271  A0 00

L5273:
        lda  D2EB0,y                    ; 5273  B9 B0 2E
        sta  (PTR1),y                   ; 5276  91 FB
        iny                             ; 5278  C8
        cpy  #$04                       ; 5279  C0 04
        bne  L5273                      ; 527B  D0 F6
        jmp  L533C                      ; 527D  4C 3C 53

L5280:
        lda  #$B5                       ; 5280  A9 B5
        cmp  D2D5B                      ; 5282  CD 5B 2D
        beq  L528B                      ; 5285  F0 04
        bcs  L52CB                      ; 5287  B0 42
        bcc  L52CB                      ; 5289  90 40

L528B:
        ldy  #$00                       ; 528B  A0 00
        lda  #$30                       ; 528D  A9 30

L528F:
        sta  NUM_A,y                    ; 528F  99 7A 2E
        iny                             ; 5292  C8
        cpy  #$26                       ; 5293  C0 26
        bne  L528F                      ; 5295  D0 F8
        lda  OPD_ADDR                   ; 5297  AD 63 2D
        sta  PTR1                       ; 529A  85 FB
        lda  D2D64                      ; 529C  AD 64 2D
        sta  PTR1H                      ; 529F  85 FC
        clc                             ; 52A1  18
        lda  #$02                       ; 52A2  A9 02
        adc  PTR1                       ; 52A4  65 FB
        sta  PTR1                       ; 52A6  85 FB
        bcc  L52AC                      ; 52A8  90 02
        inc  PTR1H                      ; 52AA  E6 FC

L52AC:
        ldy  #$00                       ; 52AC  A0 00

L52AE:
        lda  (PTR1),y                   ; 52AE  B1 FB
        sta  D2E88,y                    ; 52B0  99 88 2E
        iny                             ; 52B3  C8
        cpy  #$04                       ; 52B4  C0 04
        bne  L52AE                      ; 52B6  D0 F6
        ldy  #$00                       ; 52B8  A0 00

L52BA:
        lda  OPD_A,y                    ; 52BA  B9 55 2D
        sta  OPD,y                      ; 52BD  99 62 2D
        iny                             ; 52C0  C8
        cpy  #$0B                       ; 52C1  C0 0B
        bne  L52BA                      ; 52C3  D0 F5
        jsr  L3BE5                      ; 52C5  20 E5 3B
        jmp  L533C                      ; 52C8  4C 3C 53

L52CB:
        lda  #$85                       ; 52CB  A9 85
        cmp  OPD                        ; 52CD  CD 62 2D
        beq  L52D6                      ; 52D0  F0 04
        bcs  L531D                      ; 52D2  B0 49
        bcc  L531D                      ; 52D4  90 47

L52D6:
        lda  #$85                       ; 52D6  A9 85
        cmp  OPD_A                      ; 52D8  CD 55 2D
        beq  L52E1                      ; 52DB  F0 04
        bcs  L531D                      ; 52DD  B0 3E
        bcc  L531D                      ; 52DF  90 3C

L52E1:
        lda  D2D66                      ; 52E1  AD 66 2D
        cmp  D2D59                      ; 52E4  CD 59 2D
        beq  L52ED                      ; 52E7  F0 04
        bcs  L52F9                      ; 52E9  B0 0E
        bcc  L52F9                      ; 52EB  90 0C

L52ED:
        lda  OPD_SIZE                   ; 52ED  AD 65 2D
        cmp  D2D58                      ; 52F0  CD 58 2D
        beq  L531D                      ; 52F3  F0 28
        bcs  L52F9                      ; 52F5  B0 02
        bcc  L52F9                      ; 52F7  90 00

L52F9:
        lda  OPD_ADDR                   ; 52F9  AD 63 2D
        sta  PTR1                       ; 52FC  85 FB
        lda  D2D64                      ; 52FE  AD 64 2D
        sta  PTR1H                      ; 5301  85 FC
        clc                             ; 5303  18
        lda  #$02                       ; 5304  A9 02
        adc  PTR1                       ; 5306  65 FB
        sta  PTR1                       ; 5308  85 FB
        bcc  L530E                      ; 530A  90 02
        inc  PTR1H                      ; 530C  E6 FC

L530E:
        ldy  #$00                       ; 530E  A0 00

L5310:
        lda  (PTR1),y                   ; 5310  B1 FB
        sta  D2EB0,y                    ; 5312  99 B0 2E
        iny                             ; 5315  C8
        cpy  #$04                       ; 5316  C0 04
        bne  L5310                      ; 5318  D0 F6
        jmp  L51D5                      ; 531A  4C D5 51

L531D:
        lda  OPD_ADDR                   ; 531D  AD 63 2D
        sta  PTR1                       ; 5320  85 FB
        lda  D2D64                      ; 5322  AD 64 2D
        sta  PTR1H                      ; 5325  85 FC
        lda  D2D56                      ; 5327  AD 56 2D
        sta  PTR2                       ; 532A  85 FD
        lda  D2D57                      ; 532C  AD 57 2D
        sta  PTR2H                      ; 532F  85 FE
        ldy  #$00                       ; 5331  A0 00

L5333:
        lda  (PTR1),y                   ; 5333  B1 FB
        sta  (PTR2),y                   ; 5335  91 FD
        iny                             ; 5337  C8
        cpy  #$06                       ; 5338  C0 06
        bne  L5333                      ; 533A  D0 F7

L533C:
        lda  #$01                       ; 533C  A9 01
        cmp  X_TRACE_ACTIVE             ; 533E  CD 32 25
        beq  L5347                      ; 5341  F0 04
        bcs  L5357                      ; 5343  B0 12
        bcc  L5357                      ; 5345  90 10

L5347:
        ldy  #$00                       ; 5347  A0 00

L5349:
        lda  OPD_A,y                    ; 5349  B9 55 2D
        sta  OPD,y                      ; 534C  99 62 2D
        iny                             ; 534F  C8
        cpy  #$0B                       ; 5350  C0 0B
        bne  L5349                      ; 5352  D0 F5
        jsr  X_TRACE_VALUE              ; 5354  20 30 42

L5357:
        jmp  X_STMT_DONE                ; 5357  4C 1A 24
D535A:
        .byte $17                       ; 535A
X_FSTAT:
        .byte $CD                       ; 535B
D535C:
        .byte $C0                       ; 535C
D535D:
        .byte "0001"                    ; 535D
D5361:
        .byte $00                       ; 5361
D5362:
        .byte $00                       ; 5362
D5363:
        .byte $3C                       ; 5363
D5364:
        .byte $0F                       ; 5364
D5365:
        .byte $27                       ; 5365
D5366:
        .byte $17,$CD                   ; 5366
D5368:
        .byte $BF                       ; 5368

; ----------------------------------------------------------------------
;  X_OPEN: OPEN INPUT|OUTPUT|I-O|... file.  Builds the DOS name in the
;  FCB name buffer: FILE-ID + ",S,R" / ",S,W" (sequential) or ",L," +
;  2-byte record length (relative), terminated by '"'.  Calls IO_OPEN
;  (not for the printer when PRINT-ON already has it open), then
;  FCB+20 = open-mode token, FCB+21 = 0, FCB+8 = record number 1.
; ----------------------------------------------------------------------
X_OPEN:
        jsr  X_FETCH                    ; 5369  20 C9 21
        lda  VERB                       ; 536C  A5 67
        sta  D535A                      ; 536E  8D 5A 53
        jsr  X_TRACE_TOKEN              ; 5371  20 9D 2C
        jsr  X_FETCH                    ; 5374  20 C9 21
        jsr  X_OPERAND                  ; 5377  20 5B 2F
        lda  #<(L3038+1)                ; 537A  A9 39
        sta  X_FSTAT                    ; 537C  8D 5B 53
        lda  #>(L3038+1)                ; 537F  A9 30
        sta  D535C                      ; 5381  8D 5C 53
        lda  #$00                       ; 5384  A9 00
        cmp  SEQ_FCB_TYPE+10            ; 5386  CD F7 19
        beq  L5397                      ; 5389  F0 0C
        bcs  L538F                      ; 538B  B0 02
        bcc  L538F                      ; 538D  90 00

L538F:
        lda  #$31                       ; 538F  A9 31
        sta  D535C                      ; 5391  8D 5C 53
        jmp  L54AC                      ; 5394  4C AC 54

L5397:
        lda  #<SEQ_FCB_NAMEBUF          ; 5397  A9 FB
        sta  PTR2                       ; 5399  85 FD
        lda  #>SEQ_FCB_NAMEBUF          ; 539B  A9 19
        sta  PTR2H                      ; 539D  85 FE
        lda  PTR2                       ; 539F  A5 FD
        sta  SEQ_FCB_NAME               ; 53A1  8D E9 19
        lda  PTR2H                      ; 53A4  A5 FE
        sta  D19EA                      ; 53A6  8D EA 19
        clc                             ; 53A9  18
        lda  SEQ_FCB_TYPE+13            ; 53AA  AD FA 19
        adc  PTR2                       ; 53AD  65 FD
        sta  PTR2                       ; 53AF  85 FD
        bcc  L53B5                      ; 53B1  90 02
        inc  PTR2H                      ; 53B3  E6 FE

L53B5:
        ldy  #$00                       ; 53B5  A0 00

L53B7:
        lda  K_COMMA,y                  ; 53B7  B9 A7 0F
        sta  (PTR2),y                   ; 53BA  91 FD
        iny                             ; 53BC  C8
        cpy  #$01                       ; 53BD  C0 01
        bne  L53B7                      ; 53BF  D0 F6
        inc  PTR2                       ; 53C1  E6 FD
        bne  L53C7                      ; 53C3  D0 02
        inc  PTR2H                      ; 53C5  E6 FE

L53C7:
        ldy  #$00                       ; 53C7  A0 00

L53C9:
        lda  SEQ_FCB_TYPE,y             ; 53C9  B9 ED 19
        sta  (PTR2),y                   ; 53CC  91 FD
        iny                             ; 53CE  C8
        cpy  #$01                       ; 53CF  C0 01
        bne  L53C9                      ; 53D1  D0 F6
        inc  PTR2                       ; 53D3  E6 FD
        bne  L53D9                      ; 53D5  D0 02
        inc  PTR2H                      ; 53D7  E6 FE

L53D9:
        ldy  #$00                       ; 53D9  A0 00

L53DB:
        lda  K_COMMA,y                  ; 53DB  B9 A7 0F
        sta  (PTR2),y                   ; 53DE  91 FD
        iny                             ; 53E0  C8
        cpy  #$01                       ; 53E1  C0 01
        bne  L53DB                      ; 53E3  D0 F6
        inc  PTR2                       ; 53E5  E6 FD
        bne  L53EB                      ; 53E7  D0 02
        inc  PTR2H                      ; 53E9  E6 FE

L53EB:
        lda  #$53                       ; 53EB  A9 53
        cmp  SEQ_FCB_TYPE               ; 53ED  CD ED 19
        beq  L53F6                      ; 53F0  F0 04
        bcs  L5426                      ; 53F2  B0 32
        bcc  L5426                      ; 53F4  90 30

L53F6:
        lda  D535A                      ; 53F6  AD 5A 53
        cmp  RW_INPUT                   ; 53F9  CD 61 1D
        beq  L5402                      ; 53FC  F0 04
        bcs  L5411                      ; 53FE  B0 11
        bcc  L5411                      ; 5400  90 0F

L5402:
        ldy  #$00                       ; 5402  A0 00

L5404:
        lda  K_R,y                      ; 5404  B9 A0 0F
        sta  (PTR2),y                   ; 5407  91 FD
        iny                             ; 5409  C8
        cpy  #$01                       ; 540A  C0 01
        bne  L5404                      ; 540C  D0 F6
        jmp  L543D                      ; 540E  4C 3D 54

L5411:
        ldy  #$00                       ; 5411  A0 00

L5413:
        lda  K_W,y                      ; 5413  B9 9F 0F
        sta  (PTR2),y                   ; 5416  91 FD
        iny                             ; 5418  C8
        cpy  #$01                       ; 5419  C0 01
        bne  L5413                      ; 541B  D0 F6
        inc  PTR2                       ; 541D  E6 FD
        bne  L5423                      ; 541F  D0 02
        inc  PTR2H                      ; 5421  E6 FE

L5423:
        jmp  L543D                      ; 5423  4C 3D 54

L5426:
        ldy  #$00                       ; 5426  A0 00

L5428:
        lda  SEQ_FCB_MODE,y             ; 5428  B9 E7 19
        sta  (PTR2),y                   ; 542B  91 FD
        iny                             ; 542D  C8
        cpy  #$02                       ; 542E  C0 02
        bne  L5428                      ; 5430  D0 F6
        clc                             ; 5432  18
        lda  #$02                       ; 5433  A9 02
        adc  PTR2                       ; 5435  65 FD
        sta  PTR2                       ; 5437  85 FD
        bcc  L543D                      ; 5439  90 02
        inc  PTR2H                      ; 543B  E6 FE

L543D:
        ldy  #$00                       ; 543D  A0 00

L543F:
        lda  K_QUOTE,y                  ; 543F  B9 9E 0F
        sta  (PTR2),y                   ; 5442  91 FD
        iny                             ; 5444  C8
        cpy  #$01                       ; 5445  C0 01
        bne  L543F                      ; 5447  D0 F6
        lda  #$04                       ; 5449  A9 04
        cmp  SEQ_FCB                    ; 544B  CD E3 19
        beq  L5454                      ; 544E  F0 04
        bcs  L545F                      ; 5450  B0 0D
        bcc  L545F                      ; 5452  90 0B

L5454:
        lda  #$01                       ; 5454  A9 01
        cmp  PRINTER_ON                 ; 5456  CD 41 20
        beq  L5468                      ; 5459  F0 0D
        bcs  L545F                      ; 545B  B0 02
        bcc  L545F                      ; 545D  90 00

L545F:
        ldx  #<SEQ_FCB                  ; 545F  A2 E3
        ldy  #>SEQ_FCB                  ; 5461  A0 19
        jsr  IO_OPEN                    ; 5463  20 BB 0B
        bcs  L5494                      ; 5466  B0 2C

L5468:
        lda  D535A                      ; 5468  AD 5A 53
        sta  SEQ_FCB_TYPE+10            ; 546B  8D F7 19
        lda  #$00                       ; 546E  A9 00
        sta  SEQ_FCB_TYPE+11            ; 5470  8D F8 19
        lda  K_WORD_1                   ; 5473  AD 11 17
        sta  D19EA+1                    ; 5476  8D EB 19
        lda  K_WORD_1+1                 ; 5479  AD 12 17
        sta  D19EA+2                    ; 547C  8D EC 19
        ldy  #$00                       ; 547F  A0 00

L5481:
        lda  D535D,y                    ; 5481  B9 5D 53
        sta  SEQ_FCB_TYPE+2,y           ; 5484  99 EF 19
        iny                             ; 5487  C8
        cpy  #$04                       ; 5488  C0 04
        bne  L5481                      ; 548A  D0 F5
        lda  #$30                       ; 548C  A9 30
        sta  X_FSTAT                    ; 548E  8D 5B 53
        jmp  L54AC                      ; 5491  4C AC 54

L5494:
        lda  IO_ERR_ST                  ; 5494  AD 46 0B
        cmp  #$80                       ; 5497  C9 80
        beq  L54A7                      ; 5499  F0 0C
        bcs  L549F                      ; 549B  B0 02
        bcc  L549F                      ; 549D  90 00

L549F:
        lda  #$33                       ; 549F  A9 33
        sta  X_FSTAT                    ; 54A1  8D 5B 53
        jmp  L54AC                      ; 54A4  4C AC 54

L54A7:
        lda  #$32                       ; 54A7  A9 32
        sta  D535C                      ; 54A9  8D 5C 53

L54AC:
        jsr  X_SET_STATUS               ; 54AC  20 B2 54
        jmp  X_STMT_DONE                ; 54AF  4C 1A 24

; X_SET_STATUS: store X_FSTAT in the file's FILE STATUS item (if any) and
; copy SEQ_FCB back to the file's FCB (X_FCB_STORE).
; Codes: 00 ok, 10 end of file, 23/24 relative key errors, 30 I/O error,
; 90 initial value, 91 OPEN of an open file, 92 device not present,
; 93 file not open for this operation, 94 READ after end of file.
X_SET_STATUS:
        lda  K_WORD_0+1                 ; 54B2  AD 10 17
        cmp  SEQ_FCB_TYPE+7             ; 54B5  CD F4 19
        beq  L54BE                      ; 54B8  F0 04
        bcs  L54CA                      ; 54BA  B0 0E
        bcc  L54CA                      ; 54BC  90 0C

L54BE:
        lda  K_WORD_0                   ; 54BE  AD 0F 17
        cmp  SEQ_FCB_TYPE+6             ; 54C1  CD F3 19
        beq  X_FCB_STORE                ; 54C4  F0 30
        bcs  L54CA                      ; 54C6  B0 02
        bcc  L54CA                      ; 54C8  90 00

L54CA:
        lda  SEQ_FCB_TYPE+6             ; 54CA  AD F3 19
        sta  PTR1                       ; 54CD  85 FB
        lda  SEQ_FCB_TYPE+7             ; 54CF  AD F4 19
        sta  PTR1H                      ; 54D2  85 FC
        ldy  #$00                       ; 54D4  A0 00

L54D6:
        lda  (PTR1),y                   ; 54D6  B1 FB
        sta  OPD,y                      ; 54D8  99 62 2D
        iny                             ; 54DB  C8
        cpy  #$06                       ; 54DC  C0 06
        bne  L54D6                      ; 54DE  D0 F6
        lda  OPD_ADDR                   ; 54E0  AD 63 2D
        sta  PTR2                       ; 54E3  85 FD
        lda  D2D64                      ; 54E5  AD 64 2D
        sta  PTR2H                      ; 54E8  85 FE
        ldy  #$00                       ; 54EA  A0 00

L54EC:
        lda  X_FSTAT,y                  ; 54EC  B9 5B 53
        sta  (PTR2),y                   ; 54EF  91 FD
        iny                             ; 54F1  C8
        cpy  #$02                       ; 54F2  C0 02
        bne  L54EC                      ; 54F4  D0 F6

X_FCB_STORE:
        lda  D5361                      ; 54F6  AD 61 53
        sta  PTR2                       ; 54F9  85 FD
        lda  D5362                      ; 54FB  AD 62 53
        sta  PTR2H                      ; 54FE  85 FE
        ldy  #$00                       ; 5500  A0 00

L5502:
        lda  SEQ_FCB,y                  ; 5502  B9 E3 19
        sta  (PTR2),y                   ; 5505  91 FD
        iny                             ; 5507  C8
        cpy  #$31                       ; 5508  C0 31
        bne  L5502                      ; 550A  D0 F6
        rts                             ; 550C  60

X_CLOSE:
        jsr  X_FETCH                    ; 550D  20 C9 21
        jsr  X_OPERAND                  ; 5510  20 5B 2F
        lda  #<(L3038+1)                ; 5513  A9 39
        sta  X_FSTAT                    ; 5515  8D 5B 53
        lda  #>(L3038+1)                ; 5518  A9 30
        sta  D535C                      ; 551A  8D 5C 53
        lda  #$00                       ; 551D  A9 00
        cmp  SEQ_FCB_TYPE+10            ; 551F  CD F7 19
        beq  L5528                      ; 5522  F0 04
        bcs  L5530                      ; 5524  B0 0A
        bcc  L5530                      ; 5526  90 08

L5528:
        lda  #$31                       ; 5528  A9 31
        sta  D535C                      ; 552A  8D 5C 53
        jmp  L54AC                      ; 552D  4C AC 54

L5530:
        lda  #$00                       ; 5530  A9 00
        sta  SEQ_FCB_TYPE+10            ; 5532  8D F7 19
        lda  #$04                       ; 5535  A9 04
        cmp  SEQ_FCB                    ; 5537  CD E3 19
        beq  L5554                      ; 553A  F0 18
        bcs  L5540                      ; 553C  B0 02
        bcc  L5540                      ; 553E  90 00

L5540:
        ldx  #<SEQ_FCB                  ; 5540  A2 E3
        ldy  #>SEQ_FCB                  ; 5542  A0 19
        jsr  IO_CLOSE                   ; 5544  20 0F 0D
        bcs  L5551                      ; 5547  B0 08

L5549:
        lda  #$30                       ; 5549  A9 30
        sta  X_FSTAT                    ; 554B  8D 5B 53
        jmp  L54AC                      ; 554E  4C AC 54

L5551:
        jmp  L5494                      ; 5551  4C 94 54

L5554:
        ldy  #$00                       ; 5554  A0 00
        lda  #$30                       ; 5556  A9 30

L5558:
        sta  NUM_B,y                    ; 5558  99 A2 2E
        iny                             ; 555B  C8
        cpy  #$11                       ; 555C  C0 11
        bne  L5558                      ; 555E  D0 F8
        lda  #$31                       ; 5560  A9 31
        sta  D2EB3                      ; 5562  8D B3 2E
        jsr  X_ADVANCE                  ; 5565  20 3D 5A
        lda  #$01                       ; 5568  A9 01
        cmp  PRINTER_ON                 ; 556A  CD 41 20
        beq  L5549                      ; 556D  F0 DA
        bcs  L5540                      ; 556F  B0 CF
        bcc  L5540                      ; 5571  90 CD

; X_READ: READ file [AT] END ...  Sequential: IO_READ; end of file
; (IO_ERR_A = $FF) gives status 10, FCB+20 = 4 and takes the AT END
; branch.  Relative: records whose first byte is $FF (empty) are
; skipped; with a RELATIVE KEY the record number is moved into it.
X_READ:
        jsr  X_FETCH                    ; 5573  20 C9 21
        jsr  X_OPERAND                  ; 5576  20 5B 2F
        jsr  X_FETCH                    ; 5579  20 C9 21
        jsr  X_TRACE_TOKEN              ; 557C  20 9D 2C
        lda  VERB                       ; 557F  A5 67
        cmp  RW_AT                      ; 5581  CD DC 1B
        beq  L558A                      ; 5584  F0 04
        bcs  L5590                      ; 5586  B0 08
        bcc  L5590                      ; 5588  90 06

L558A:
        jsr  X_FETCH                    ; 558A  20 C9 21
        jsr  X_TRACE_TOKEN              ; 558D  20 9D 2C

L5590:
        lda  #<(L3038+1)                ; 5590  A9 39
        sta  X_FSTAT                    ; 5592  8D 5B 53
        lda  #>(L3038+1)                ; 5595  A9 30
        sta  D535C                      ; 5597  8D 5C 53
        lda  RW_INPUT                   ; 559A  AD 61 1D
        cmp  SEQ_FCB_TYPE+10            ; 559D  CD F7 19
        beq  L55CD                      ; 55A0  F0 2B
        bcs  L55A6                      ; 55A2  B0 02
        bcc  L55A6                      ; 55A4  90 00

L55A6:
        lda  RW_I_O                     ; 55A6  AD 97 1D
        cmp  SEQ_FCB_TYPE+10            ; 55A9  CD F7 19
        beq  L55CD                      ; 55AC  F0 1F
        bcs  L55B2                      ; 55AE  B0 02
        bcc  L55B2                      ; 55B0  90 00

L55B2:
        lda  #$04                       ; 55B2  A9 04
        cmp  SEQ_FCB_TYPE+10            ; 55B4  CD F7 19
        beq  L55C5                      ; 55B7  F0 0C
        bcs  L55BD                      ; 55B9  B0 02
        bcc  L55BD                      ; 55BB  90 00

L55BD:
        lda  #$33                       ; 55BD  A9 33
        sta  D535C                      ; 55BF  8D 5C 53
        jmp  L55E9                      ; 55C2  4C E9 55

L55C5:
        lda  #$34                       ; 55C5  A9 34
        sta  D535C                      ; 55C7  8D 5C 53
        jmp  L55E9                      ; 55CA  4C E9 55

L55CD:
        lda  #$4C                       ; 55CD  A9 4C
        cmp  SEQ_FCB_TYPE               ; 55CF  CD ED 19
        beq  L55D8                      ; 55D2  F0 04
        bcs  L55DB                      ; 55D4  B0 05
        bcc  L55DB                      ; 55D6  90 03

L55D8:
        jmp  L562B                      ; 55D8  4C 2B 56

L55DB:
        ldx  #<SEQ_FCB                  ; 55DB  A2 E3
        ldy  #>SEQ_FCB                  ; 55DD  A0 19
        jsr  IO_READ                    ; 55DF  20 12 0C
        bcs  L55EF                      ; 55E2  B0 0B

L55E4:
        lda  #$30                       ; 55E4  A9 30
        sta  X_FSTAT                    ; 55E6  8D 5B 53

L55E9:
        jsr  X_SET_STATUS               ; 55E9  20 B2 54
        jmp  X_SKIP_TO_SLOT             ; 55EC  4C 7C 48

L55EF:
        lda  IO_ERR_ST                  ; 55EF  AD 46 0B
        cmp  #$80                       ; 55F2  C9 80
        beq  L55FA                      ; 55F4  F0 04
        bcs  L5605                      ; 55F6  B0 0D
        bcc  L5605                      ; 55F8  90 0B

L55FA:
        lda  #$32                       ; 55FA  A9 32
        sta  D535C                      ; 55FC  8D 5C 53
        jsr  X_SET_STATUS               ; 55FF  20 B2 54
        jmp  X_SKIP_TO_SLOT             ; 5602  4C 7C 48

L5605:
        lda  IO_ERR_A                   ; 5605  AD 44 0B
        cmp  #$FF                       ; 5608  C9 FF
        beq  L5610                      ; 560A  F0 04
        bcs  L5620                      ; 560C  B0 12
        bcc  L5620                      ; 560E  90 10

L5610:
        lda  #$31                       ; 5610  A9 31
        sta  X_FSTAT                    ; 5612  8D 5B 53
        lda  #$04                       ; 5615  A9 04
        sta  SEQ_FCB_TYPE+10            ; 5617  8D F7 19
        jsr  X_SET_STATUS               ; 561A  20 B2 54
        jmp  X_TAKE_IMPERATIVE          ; 561D  4C 6E 48

L5620:
        lda  #$33                       ; 5620  A9 33
        sta  X_FSTAT                    ; 5622  8D 5B 53
        jsr  X_SET_STATUS               ; 5625  20 B2 54
        jmp  X_SKIP_TO_SLOT             ; 5628  4C 7C 48

L562B:
        lda  SEQ_FCB_TYPE+12            ; 562B  AD F9 19
        cmp  #$01                       ; 562E  C9 01
        beq  L5639                      ; 5630  F0 07
        bcs  L5636                      ; 5632  B0 02
        bcc  L5639                      ; 5634  90 03

L5636:
        jmp  L5734                      ; 5636  4C 34 57

L5639:
        lda  #$01                       ; 5639  A9 01
        cmp  SEQ_FCB_TYPE+11            ; 563B  CD F8 19
        beq  L564F                      ; 563E  F0 0F
        bcs  L5644                      ; 5640  B0 02
        bcc  L5644                      ; 5642  90 00

L5644:
        lda  #$02                       ; 5644  A9 02
        cmp  SEQ_FCB_TYPE+11            ; 5646  CD F8 19
        beq  L564F                      ; 5649  F0 04
        bcs  L5665                      ; 564B  B0 18
        bcc  L5665                      ; 564D  90 16

L564F:
        inc  D19EA+1                    ; 564F  EE EB 19
        bne  L5657                      ; 5652  D0 03
        inc  D19EA+2                    ; 5654  EE EC 19

L5657:
        lda  SEQ_FCB_TYPE+12            ; 5657  AD F9 19
        cmp  #$01                       ; 565A  C9 01
        beq  L5662                      ; 565C  F0 04
        bcs  L5665                      ; 565E  B0 05
        bcc  L5665                      ; 5660  90 03

L5662:
        jsr  L5708                      ; 5662  20 08 57

L5665:
        ldx  #<SEQ_FCB                  ; 5665  A2 E3
        ldy  #>SEQ_FCB                  ; 5667  A0 19
        jsr  IO_READ                    ; 5669  20 12 0C
        bcs  L56CE                      ; 566C  B0 60
        lda  SEQ_FCB+2                  ; 566E  AD E5 19
        sta  PTR1                       ; 5671  85 FB
        lda  SEQ_FCB+3                  ; 5673  AD E6 19
        sta  PTR1H                      ; 5676  85 FC
        ldy  #$00                       ; 5678  A0 00

L567A:
        lda  (PTR1),y                   ; 567A  B1 FB
        sta  a:RESULT,y                 ; 567C  99 28 00
        iny                             ; 567F  C8
        cpy  #$01                       ; 5680  C0 01
        bne  L567A                      ; 5682  D0 F6
        lda  #$FF                       ; 5684  A9 FF
        cmp  RESULT                     ; 5686  C5 28
        beq  L564F                      ; 5688  F0 C5
        bcs  L568E                      ; 568A  B0 02
        bcc  L568E                      ; 568C  90 00

L568E:
        lda  #$02                       ; 568E  A9 02
        sta  SEQ_FCB_TYPE+11            ; 5690  8D F8 19
        jsr  L5699                      ; 5693  20 99 56
        jmp  L55E4                      ; 5696  4C E4 55

L5699:
        lda  SEQ_FCB_TYPE+12            ; 5699  AD F9 19
        cmp  #$01                       ; 569C  C9 01
        beq  L56A4                      ; 569E  F0 04
        bcs  L56CD                      ; 56A0  B0 2B
        bcc  L56CD                      ; 56A2  90 29

L56A4:
        jsr  L5B04                      ; 56A4  20 04 5B
        ldy  #$00                       ; 56A7  A0 00
        lda  K_ZERO                     ; 56A9  AD A2 0F

L56AC:
        sta  NUM_A,y                    ; 56AC  99 7A 2E
        iny                             ; 56AF  C8
        cpy  #$0E                       ; 56B0  C0 0E
        bne  L56AC                      ; 56B2  D0 F8
        lda  K_ZERO                     ; 56B4  AD A2 0F
        sta  D2E9F                      ; 56B7  8D 9F 2E
        ldy  #$00                       ; 56BA  A0 00

L56BC:
        lda  SEQ_FCB_TYPE+2,y           ; 56BC  B9 EF 19
        sta  D2E88,y                    ; 56BF  99 88 2E
        iny                             ; 56C2  C8
        cpy  #$04                       ; 56C3  C0 04
        bne  L56BC                      ; 56C5  D0 F5
        jsr  X_STORE_NUM                ; 56C7  20 D7 3B
        jsr  X_TRACE_VALUE              ; 56CA  20 30 42

L56CD:
        rts                             ; 56CD  60

L56CE:
        lda  #$00                       ; 56CE  A9 00
        sta  SEQ_FCB_TYPE+11            ; 56D0  8D F8 19
        lda  IO_ERR_ST                  ; 56D3  AD 46 0B
        cmp  #$80                       ; 56D6  C9 80
        beq  L56E9                      ; 56D8  F0 0F
        bcs  L56DE                      ; 56DA  B0 02
        bcc  L56DE                      ; 56DC  90 00

L56DE:
        lda  IO_ERR_A                   ; 56DE  AD 44 0B
        cmp  #$FF                       ; 56E1  C9 FF
        beq  L5702                      ; 56E3  F0 1D
        bcs  L56EC                      ; 56E5  B0 05
        bcc  L56EC                      ; 56E7  90 03

L56E9:
        jmp  L55FA                      ; 56E9  4C FA 55

L56EC:
        lda  #$35                       ; 56EC  A9 35
        cmp  DOS_STATUS_TXT             ; 56EE  CD 47 0B
        beq  L56F7                      ; 56F1  F0 04
        bcs  L5705                      ; 56F3  B0 10
        bcc  L5705                      ; 56F5  90 0E

L56F7:
        lda  #$30                       ; 56F7  A9 30
        cmp  DOS_STATUS_TXT+1           ; 56F9  CD 48 0B
        beq  L5702                      ; 56FC  F0 04
        bcs  L5705                      ; 56FE  B0 05
        bcc  L5705                      ; 5700  90 03

L5702:
        jmp  L5610                      ; 5702  4C 10 56

L5705:
        jmp  L5620                      ; 5705  4C 20 56

L5708:
        ldy  #$04                       ; 5708  A0 04
        ldx  #$04                       ; 570A  A2 04
        sed                             ; 570C  F8
        clc                             ; 570D  18
        dey                             ; 570E  88
        lda  SEQ_FCB_TYPE+2,y           ; 570F  B9 EF 19
        eor  #$50                       ; 5712  49 50
        adc  #$31                       ; 5714  69 31
        and  #$0F                       ; 5716  29 0F
        ora  #$30                       ; 5718  09 30
        sta  SEQ_FCB_TYPE+2,y           ; 571A  99 EF 19
        dex                             ; 571D  CA
        beq  L5732                      ; 571E  F0 12

L5720:
        dey                             ; 5720  88
        lda  SEQ_FCB_TYPE+2,y           ; 5721  B9 EF 19
        eor  #$50                       ; 5724  49 50
        adc  #$30                       ; 5726  69 30
        and  #$0F                       ; 5728  29 0F
        ora  #$30                       ; 572A  09 30
        sta  SEQ_FCB_TYPE+2,y           ; 572C  99 EF 19
        dex                             ; 572F  CA
        bne  L5720                      ; 5730  D0 EE

L5732:
        cld                             ; 5732  D8
        rts                             ; 5733  60

L5734:
        jsr  L57CE                      ; 5734  20 CE 57
        lda  #$01                       ; 5737  A9 01
        cmp  RESULT                     ; 5739  C5 28
        beq  L5741                      ; 573B  F0 04
        bcs  L5756                      ; 573D  B0 17
        bcc  L5756                      ; 573F  90 15

L5741:
        lda  #<(L3431+1)                ; 5741  A9 32
        sta  X_FSTAT                    ; 5743  8D 5B 53
        lda  #>(L3431+1)                ; 5746  A9 34
        sta  D535C                      ; 5748  8D 5C 53

L574B:
        lda  #$00                       ; 574B  A9 00
        sta  SEQ_FCB_TYPE+11            ; 574D  8D F8 19
        jsr  X_SET_STATUS               ; 5750  20 B2 54
        jmp  X_TAKE_IMPERATIVE          ; 5753  4C 6E 48

L5756:
        ldx  #<SEQ_FCB                  ; 5756  A2 E3
        ldy  #>SEQ_FCB                  ; 5758  A0 19
        jsr  IO_READ                    ; 575A  20 12 0C
        bcs  L5794                      ; 575D  B0 35
        lda  SEQ_FCB+2                  ; 575F  AD E5 19
        sta  PTR1                       ; 5762  85 FB
        lda  SEQ_FCB+3                  ; 5764  AD E6 19
        sta  PTR1H                      ; 5767  85 FC
        ldy  #$00                       ; 5769  A0 00

L576B:
        lda  (PTR1),y                   ; 576B  B1 FB
        sta  a:RESULT,y                 ; 576D  99 28 00
        iny                             ; 5770  C8
        cpy  #$01                       ; 5771  C0 01
        bne  L576B                      ; 5773  D0 F6
        lda  RESULT                     ; 5775  A5 28
        cmp  #$FF                       ; 5777  C9 FF
        beq  L577F                      ; 5779  F0 04
        bcs  L578C                      ; 577B  B0 0F
        bcc  L578C                      ; 577D  90 0D

L577F:
        lda  #<(L3331+1)                ; 577F  A9 32
        sta  X_FSTAT                    ; 5781  8D 5B 53
        lda  #>(L3331+1)                ; 5784  A9 33
        sta  D535C                      ; 5786  8D 5C 53
        jmp  L574B                      ; 5789  4C 4B 57

L578C:
        lda  #$02                       ; 578C  A9 02
        sta  SEQ_FCB_TYPE+11            ; 578E  8D F8 19
        jmp  L55E4                      ; 5791  4C E4 55

L5794:
        lda  #$00                       ; 5794  A9 00
        sta  SEQ_FCB_TYPE+11            ; 5796  8D F8 19
        lda  IO_ERR_ST                  ; 5799  AD 46 0B
        cmp  #$80                       ; 579C  C9 80
        beq  L57A4                      ; 579E  F0 04
        bcs  L57A7                      ; 57A0  B0 05
        bcc  L57A7                      ; 57A2  90 03

L57A4:
        jmp  L55FA                      ; 57A4  4C FA 55

L57A7:
        lda  IO_ERR_A                   ; 57A7  AD 44 0B
        cmp  #$FF                       ; 57AA  C9 FF
        beq  L577F                      ; 57AC  F0 D1
        bcs  L57B2                      ; 57AE  B0 02
        bcc  L57B2                      ; 57B0  90 00

L57B2:
        lda  DOS_STATUS_TXT             ; 57B2  AD 47 0B
        cmp  #$35                       ; 57B5  C9 35
        beq  L57BD                      ; 57B7  F0 04
        bcs  L57CB                      ; 57B9  B0 10
        bcc  L57CB                      ; 57BB  90 0E

L57BD:
        lda  DOS_STATUS_TXT+1           ; 57BD  AD 48 0B
        cmp  #$30                       ; 57C0  C9 30
        beq  L57C8                      ; 57C2  F0 04
        bcs  L57CB                      ; 57C4  B0 05
        bcc  L57CB                      ; 57C6  90 03

L57C8:
        jmp  L5741                      ; 57C8  4C 41 57

L57CB:
        jmp  L5620                      ; 57CB  4C 20 56

L57CE:
        jsr  L5B04                      ; 57CE  20 04 5B

L57D1:
        jsr  X_UNPACK_B                 ; 57D1  20 F6 3A
        ldy  #$00                       ; 57D4  A0 00

L57D6:
        lda  NUMBUF,y                   ; 57D6  B9 7B 0F
        cmp  NUM_B,y                    ; 57D9  D9 A2 2E
        beq  L57E2                      ; 57DC  F0 04
        bcs  L582B                      ; 57DE  B0 4B
        bcc  L582B                      ; 57E0  90 49

L57E2:
        iny                             ; 57E2  C8
        cpy  #$0E                       ; 57E3  C0 0E
        bne  L57D6                      ; 57E5  D0 EF
        beq  L57E9                      ; 57E7  F0 00

L57E9:
        lda  #<D2EB0                    ; 57E9  A9 B0
        sta  PTR1                       ; 57EB  85 FB
        lda  #>D2EB0                    ; 57ED  A9 2E
        sta  PTR1H                      ; 57EF  85 FC
        lda  #<D2F06                    ; 57F1  A9 06
        sta  PTR2                       ; 57F3  85 FD
        lda  #>D2F06                    ; 57F5  A9 2F
        sta  PTR2H                      ; 57F7  85 FE
        lda  #$02                       ; 57F9  A9 02
        sta  TMP2A                      ; 57FB  85 2A
        jsr  PACK_BCD                   ; 57FD  20 61 1A
        lda  #<D2F05                    ; 5800  A9 05
        sta  PTR1                       ; 5802  85 FB
        lda  #>D2F05                    ; 5804  A9 2F
        sta  PTR1H                      ; 5806  85 FC
        jsr  BCD_TO_BIN                 ; 5808  20 0A 08
        lda  PTR2                       ; 580B  A5 FD
        sta  D19EA+1                    ; 580D  8D EB 19
        lda  PTR2H                      ; 5810  A5 FE
        sta  D19EA+2                    ; 5812  8D EC 19
        lda  K_WORD_0+1                 ; 5815  AD 10 17
        cmp  PTR2H                      ; 5818  C5 FE
        beq  L5820                      ; 581A  F0 04
        bcs  L5830                      ; 581C  B0 12
        bcc  L5830                      ; 581E  90 10

L5820:
        lda  K_WORD_0                   ; 5820  AD 0F 17
        cmp  PTR2                       ; 5823  C5 FD
        beq  L582B                      ; 5825  F0 04
        bcs  L5830                      ; 5827  B0 07
        bcc  L5830                      ; 5829  90 05

L582B:
        lda  #$01                       ; 582B  A9 01
        sta  RESULT                     ; 582D  85 28
        rts                             ; 582F  60

L5830:
        lda  D5365                      ; 5830  AD 65 53
        cmp  PTR2H                      ; 5833  C5 FE
        beq  L583B                      ; 5835  F0 04
        bcs  L5846                      ; 5837  B0 0D
        bcc  L582B                      ; 5839  90 F0

L583B:
        lda  D5364                      ; 583B  AD 64 53
        cmp  PTR2                       ; 583E  C5 FD
        beq  L5846                      ; 5840  F0 04
        bcs  L5846                      ; 5842  B0 02
        bcc  L582B                      ; 5844  90 E5

L5846:
        lda  #$00                       ; 5846  A9 00
        sta  RESULT                     ; 5848  85 28
        rts                             ; 584A  60

; ----------------------------------------------------------------------
;  X_WRITE: WRITE record [BEFORE|AFTER [ADVANCING] n [LINE|LINES]].
;  Printer: X_ADVANCE sends n line feeds before (AFTER) or after
;  (BEFORE) the record; without ADVANCING it advances 1 line first.
;  Disk: the file must be open OUTPUT or I-O (else 93); IO_WRITE;
;  relative files write at the record number (24 = out of range).
; ----------------------------------------------------------------------
X_WRITE:
        lda  #<(L3038+1)                ; 584B  A9 39
        sta  X_FSTAT                    ; 584D  8D 5B 53
        lda  #>(L3038+1)                ; 5850  A9 30
        sta  D535C                      ; 5852  8D 5C 53
        jsr  X_FETCH                    ; 5855  20 C9 21
        jsr  X_OPERAND                  ; 5858  20 5B 2F
        jsr  X_FETCH                    ; 585B  20 C9 21
        lda  VERB                       ; 585E  A5 67
        sta  D5366                      ; 5860  8D 66 53
        lda  RW_BEFORE                  ; 5863  AD E8 1B
        cmp  VERB                       ; 5866  C5 67
        beq  L5879                      ; 5868  F0 0F
        bcs  L586E                      ; 586A  B0 02
        bcc  L586E                      ; 586C  90 00

L586E:
        lda  RW_AFTER                   ; 586E  AD BC 1B
        cmp  VERB                       ; 5871  C5 67
        beq  L5879                      ; 5873  F0 04
        bcs  L58BF                      ; 5875  B0 48
        bcc  L58BF                      ; 5877  90 46

L5879:
        jsr  X_TRACE_TOKEN              ; 5879  20 9D 2C
        lda  #$00                       ; 587C  A9 00
        sta  D5368                      ; 587E  8D 68 53
        jsr  X_FETCH                    ; 5881  20 C9 21
        lda  RW_ADVANCING               ; 5884  AD B1 1B
        cmp  VERB                       ; 5887  C5 67
        beq  L588F                      ; 5889  F0 04
        bcs  L5895                      ; 588B  B0 08
        bcc  L5895                      ; 588D  90 06

L588F:
        jsr  X_TRACE_TOKEN              ; 588F  20 9D 2C
        jsr  X_FETCH                    ; 5892  20 C9 21

L5895:
        jsr  X_OPERAND                  ; 5895  20 5B 2F
        jsr  X_UNPACK_B                 ; 5898  20 F6 3A
        jsr  X_FETCH                    ; 589B  20 C9 21
        lda  RW_LINE                    ; 589E  AD AE 1D
        cmp  VERB                       ; 58A1  C5 67
        beq  L58B4                      ; 58A3  F0 0F
        bcs  L58A9                      ; 58A5  B0 02
        bcc  L58A9                      ; 58A7  90 00

L58A9:
        lda  RW_LINES                   ; 58A9  AD B4 1D
        cmp  VERB                       ; 58AC  C5 67
        beq  L58B4                      ; 58AE  F0 04
        bcs  L58BC                      ; 58B0  B0 0A
        bcc  L58BC                      ; 58B2  90 08

L58B4:
        jsr  X_TRACE_TOKEN              ; 58B4  20 9D 2C
        lda  #$01                       ; 58B7  A9 01
        sta  D5368                      ; 58B9  8D 68 53

L58BC:
        jmp  L59BF                      ; 58BC  4C BF 59

L58BF:
        lda  #$04                       ; 58BF  A9 04
        cmp  SEQ_FCB                    ; 58C1  CD E3 19
        beq  L58CA                      ; 58C4  F0 04
        bcs  L58D2                      ; 58C6  B0 0A
        bcc  L58D2                      ; 58C8  90 08

L58CA:
        lda  #$01                       ; 58CA  A9 01
        sta  D5366                      ; 58CC  8D 66 53
        jmp  L59BF                      ; 58CF  4C BF 59

L58D2:
        lda  RW_OUTPUT                  ; 58D2  AD 23 1E
        cmp  SEQ_FCB_TYPE+10            ; 58D5  CD F7 19
        beq  L58F2                      ; 58D8  F0 18
        bcs  L58DE                      ; 58DA  B0 02
        bcc  L58DE                      ; 58DC  90 00

L58DE:
        lda  RW_I_O                     ; 58DE  AD 97 1D
        cmp  SEQ_FCB_TYPE+10            ; 58E1  CD F7 19
        beq  L58F2                      ; 58E4  F0 0C
        bcs  L58EA                      ; 58E6  B0 02
        bcc  L58EA                      ; 58E8  90 00

L58EA:
        lda  #$33                       ; 58EA  A9 33
        sta  D535C                      ; 58EC  8D 5C 53
        jmp  L5ACA                      ; 58EF  4C CA 5A

L58F2:
        lda  #$4C                       ; 58F2  A9 4C
        cmp  SEQ_FCB_TYPE               ; 58F4  CD ED 19
        beq  L592E                      ; 58F7  F0 35
        bcs  L58FD                      ; 58F9  B0 02
        bcc  L58FD                      ; 58FB  90 00

L58FD:
        lda  #$01                       ; 58FD  A9 01
        sta  D5366                      ; 58FF  8D 66 53
        ldx  #<SEQ_FCB                  ; 5902  A2 E3
        ldy  #>SEQ_FCB                  ; 5904  A0 19
        jsr  IO_WRITE                   ; 5906  20 6D 0C
        bcs  L5913                      ; 5909  B0 08
        lda  #$30                       ; 590B  A9 30
        sta  X_FSTAT                    ; 590D  8D 5B 53
        jmp  L5ACA                      ; 5910  4C CA 5A

L5913:
        lda  IO_ERR_ST                  ; 5913  AD 46 0B
        cmp  #$80                       ; 5916  C9 80
        beq  L591E                      ; 5918  F0 04
        bcs  L5926                      ; 591A  B0 0A
        bcc  L5926                      ; 591C  90 08

L591E:
        lda  #$32                       ; 591E  A9 32
        sta  D535C                      ; 5920  8D 5C 53
        jmp  L5ACA                      ; 5923  4C CA 5A

L5926:
        lda  #$33                       ; 5926  A9 33
        sta  X_FSTAT                    ; 5928  8D 5B 53
        jmp  L5ACA                      ; 592B  4C CA 5A

L592E:
        lda  SEQ_FCB_TYPE+12            ; 592E  AD F9 19
        cmp  #$01                       ; 5931  C9 01
        beq  L593C                      ; 5933  F0 07
        bcs  L5939                      ; 5935  B0 02
        bcc  L593C                      ; 5937  90 03

L5939:
        jmp  L599E                      ; 5939  4C 9E 59

L593C:
        lda  RW_OUTPUT                  ; 593C  AD 23 1E
        cmp  SEQ_FCB_TYPE+10            ; 593F  CD F7 19
        beq  L5948                      ; 5942  F0 04
        bcs  L58EA                      ; 5944  B0 A4
        bcc  L58EA                      ; 5946  90 A2

L5948:
        lda  D5365                      ; 5948  AD 65 53
        cmp  D19EA+2                    ; 594B  CD EC 19
        beq  L5954                      ; 594E  F0 04
        bcs  L5963                      ; 5950  B0 11
        bcc  L5960                      ; 5952  90 0C

L5954:
        lda  D5364                      ; 5954  AD 64 53
        cmp  D19EA+1                    ; 5957  CD EB 19
        beq  L5963                      ; 595A  F0 07
        bcs  L5963                      ; 595C  B0 05
        bcc  L5960                      ; 595E  90 00

L5960:
        jmp  L5741                      ; 5960  4C 41 57

L5963:
        ldx  #<SEQ_FCB                  ; 5963  A2 E3
        ldy  #>SEQ_FCB                  ; 5965  A0 19
        jsr  IO_WRITE                   ; 5967  20 6D 0C
        bcs  L598D                      ; 596A  B0 21
        jsr  L5699                      ; 596C  20 99 56
        inc  D19EA+1                    ; 596F  EE EB 19
        bne  L5977                      ; 5972  D0 03
        inc  D19EA+2                    ; 5974  EE EC 19

L5977:
        lda  SEQ_FCB_TYPE+12            ; 5977  AD F9 19
        cmp  #$01                       ; 597A  C9 01
        beq  L5982                      ; 597C  F0 04
        bcs  L5985                      ; 597E  B0 05
        bcc  L5985                      ; 5980  90 03

L5982:
        jsr  L5708                      ; 5982  20 08 57

L5985:
        lda  #$30                       ; 5985  A9 30
        sta  X_FSTAT                    ; 5987  8D 5B 53
        jmp  L5ACA                      ; 598A  4C CA 5A

L598D:
        lda  IO_ERR_ST                  ; 598D  AD 46 0B
        cmp  #$80                       ; 5990  C9 80
        beq  L5998                      ; 5992  F0 04
        bcs  L599B                      ; 5994  B0 05
        bcc  L599B                      ; 5996  90 03

L5998:
        jmp  L591E                      ; 5998  4C 1E 59

L599B:
        jmp  L5926                      ; 599B  4C 26 59

L599E:
        jsr  L57CE                      ; 599E  20 CE 57
        lda  #$01                       ; 59A1  A9 01
        cmp  RESULT                     ; 59A3  C5 28
        beq  L59AB                      ; 59A5  F0 04
        bcs  L59AE                      ; 59A7  B0 05
        bcc  L59AE                      ; 59A9  90 03

L59AB:
        jmp  L5741                      ; 59AB  4C 41 57

L59AE:
        lda  #$00                       ; 59AE  A9 00
        sta  SEQ_FCB_TYPE+11            ; 59B0  8D F8 19
        ldx  #<SEQ_FCB                  ; 59B3  A2 E3
        ldy  #>SEQ_FCB                  ; 59B5  A0 19
        jsr  IO_WRITE                   ; 59B7  20 6D 0C
        bcs  L598D                      ; 59BA  B0 D1
        jmp  L5985                      ; 59BC  4C 85 59

L59BF:
        lda  RW_OUTPUT                  ; 59BF  AD 23 1E
        cmp  SEQ_FCB_TYPE+10            ; 59C2  CD F7 19
        beq  L59CE                      ; 59C5  F0 07
        bcs  L59CB                      ; 59C7  B0 02
        bcc  L59CB                      ; 59C9  90 00

L59CB:
        jmp  L58EA                      ; 59CB  4C EA 58

L59CE:
        lda  D5366                      ; 59CE  AD 66 53
        cmp  RW_AFTER                   ; 59D1  CD BC 1B
        beq  L59FC                      ; 59D4  F0 26
        bcs  L59DA                      ; 59D6  B0 02
        bcc  L59DA                      ; 59D8  90 00

L59DA:
        lda  D5366                      ; 59DA  AD 66 53
        cmp  RW_BEFORE                  ; 59DD  CD E8 1B
        beq  L5A1E                      ; 59E0  F0 3C
        bcs  L59E6                      ; 59E2  B0 02
        bcc  L59E6                      ; 59E4  90 00

L59E6:
        lda  #$01                       ; 59E6  A9 01
        sta  D5366                      ; 59E8  8D 66 53
        ldy  #$00                       ; 59EB  A0 00
        lda  #$30                       ; 59ED  A9 30

L59EF:
        sta  NUM_B,y                    ; 59EF  99 A2 2E
        iny                             ; 59F2  C8
        cpy  #$11                       ; 59F3  C0 11
        bne  L59EF                      ; 59F5  D0 F8
        lda  #$31                       ; 59F7  A9 31
        sta  D2EB3                      ; 59F9  8D B3 2E

L59FC:
        jsr  X_ADVANCE                  ; 59FC  20 3D 5A
        lda  #$32                       ; 59FF  A9 32
        cmp  D535C                      ; 5A01  CD 5C 53
        beq  L5A1B                      ; 5A04  F0 15
        bcs  L5A0A                      ; 5A06  B0 02
        bcc  L5A0A                      ; 5A08  90 00

L5A0A:
        ldx  #<SEQ_FCB                  ; 5A0A  A2 E3
        ldy  #>SEQ_FCB                  ; 5A0C  A0 19
        jsr  IO_WRITE                   ; 5A0E  20 6D 0C
        bcs  L5A16                      ; 5A11  B0 03
        jmp  L5985                      ; 5A13  4C 85 59

L5A16:
        lda  #$32                       ; 5A16  A9 32
        sta  D535C                      ; 5A18  8D 5C 53

L5A1B:
        jmp  L5ACA                      ; 5A1B  4C CA 5A

L5A1E:
        ldx  #<SEQ_FCB                  ; 5A1E  A2 E3
        ldy  #>SEQ_FCB                  ; 5A20  A0 19
        jsr  IO_WRITE                   ; 5A22  20 6D 0C
        bcs  L5A16                      ; 5A25  B0 EF
        jsr  X_ADVANCE                  ; 5A27  20 3D 5A
        lda  #$32                       ; 5A2A  A9 32
        cmp  D535C                      ; 5A2C  CD 5C 53
        beq  L5A1B                      ; 5A2F  F0 EA
        bcs  L5A35                      ; 5A31  B0 02
        bcc  L5A35                      ; 5A33  90 00

L5A35:
        lda  #$30                       ; 5A35  A9 30
        sta  X_FSTAT                    ; 5A37  8D 5B 53
        jmp  L5ACA                      ; 5A3A  4C CA 5A

X_ADVANCE:
        ldy  #$00                       ; 5A3D  A0 00
        lda  #$30                       ; 5A3F  A9 30

L5A41:
        sta  NUM_A,y                    ; 5A41  99 7A 2E
        iny                             ; 5A44  C8
        cpy  #$12                       ; 5A45  C0 12
        bne  L5A41                      ; 5A47  D0 F8
        lda  SEQ_FCB+2                  ; 5A49  AD E5 19
        sta  PTR1                       ; 5A4C  85 FB
        lda  SEQ_FCB+3                  ; 5A4E  AD E6 19
        sta  PTR1H                      ; 5A51  85 FC
        ldy  #$00                       ; 5A53  A0 00

L5A55:
        lda  (PTR1),y                   ; 5A55  B1 FB
        sta  D5363,y                    ; 5A57  99 63 53
        iny                             ; 5A5A  C8
        cpy  #$01                       ; 5A5B  C0 01
        bne  L5A55                      ; 5A5D  D0 F6
        ldy  #$00                       ; 5A5F  A0 00

L5A61:
        lda  K_CR,y                     ; 5A61  B9 A5 0F
        sta  (PTR1),y                   ; 5A64  91 FB
        iny                             ; 5A66  C8
        cpy  #$01                       ; 5A67  C0 01
        bne  L5A61                      ; 5A69  D0 F6

L5A6B:
        ldy  #$00                       ; 5A6B  A0 00

L5A6D:
        lda  NUM_B,y                    ; 5A6D  B9 A2 2E
        cmp  NUM_A,y                    ; 5A70  D9 7A 2E
        beq  L5A79                      ; 5A73  F0 04
        bcs  L5A80                      ; 5A75  B0 09
        bcc  L5A80                      ; 5A77  90 07

L5A79:
        iny                             ; 5A79  C8
        cpy  #$12                       ; 5A7A  C0 12
        bne  L5A6D                      ; 5A7C  D0 EF
        beq  L5ABD                      ; 5A7E  F0 3D

L5A80:
        ldy  #$12                       ; 5A80  A0 12
        ldx  #$12                       ; 5A82  A2 12
        sed                             ; 5A84  F8
        clc                             ; 5A85  18
        dey                             ; 5A86  88
        lda  NUM_A,y                    ; 5A87  B9 7A 2E
        eor  #$50                       ; 5A8A  49 50
        adc  #$31                       ; 5A8C  69 31
        and  #$0F                       ; 5A8E  29 0F
        ora  #$30                       ; 5A90  09 30
        sta  NUM_A,y                    ; 5A92  99 7A 2E
        dex                             ; 5A95  CA
        beq  L5AAA                      ; 5A96  F0 12

L5A98:
        dey                             ; 5A98  88
        lda  NUM_A,y                    ; 5A99  B9 7A 2E
        eor  #$50                       ; 5A9C  49 50
        adc  #$30                       ; 5A9E  69 30
        and  #$0F                       ; 5AA0  29 0F
        ora  #$30                       ; 5AA2  09 30
        sta  NUM_A,y                    ; 5AA4  99 7A 2E
        dex                             ; 5AA7  CA
        bne  L5A98                      ; 5AA8  D0 EE

L5AAA:
        cld                             ; 5AAA  D8
        ldx  #<SEQ_FCB                  ; 5AAB  A2 E3
        ldy  #>SEQ_FCB                  ; 5AAD  A0 19
        jsr  IO_WRITE                   ; 5AAF  20 6D 0C
        bcs  L5AB7                      ; 5AB2  B0 03
        jmp  L5A6B                      ; 5AB4  4C 6B 5A

L5AB7:
        lda  #$32                       ; 5AB7  A9 32
        sta  D535C                      ; 5AB9  8D 5C 53
        rts                             ; 5ABC  60

L5ABD:
        ldy  #$00                       ; 5ABD  A0 00

L5ABF:
        lda  D5363,y                    ; 5ABF  B9 63 53
        sta  (PTR1),y                   ; 5AC2  91 FB
        iny                             ; 5AC4  C8
        cpy  #$01                       ; 5AC5  C0 01
        bne  L5ABF                      ; 5AC7  D0 F6
        rts                             ; 5AC9  60

L5ACA:
        jsr  X_SET_STATUS               ; 5ACA  20 B2 54
        lda  #$01                       ; 5ACD  A9 01
        cmp  D5366                      ; 5ACF  CD 66 53
        beq  L5AF3                      ; 5AD2  F0 1F
        bcs  L5AD8                      ; 5AD4  B0 02
        bcc  L5AD8                      ; 5AD6  90 00

L5AD8:
        lda  RW_BEFORE                  ; 5AD8  AD E8 1B
        cmp  D5366                      ; 5ADB  CD 66 53
        beq  L5AF9                      ; 5ADE  F0 19
        bcs  L5AE4                      ; 5AE0  B0 02
        bcc  L5AE4                      ; 5AE2  90 00

L5AE4:
        lda  RW_AFTER                   ; 5AE4  AD BC 1B
        cmp  D5366                      ; 5AE7  CD 66 53
        beq  L5AF9                      ; 5AEA  F0 0D
        bcs  L5AF0                      ; 5AEC  B0 02
        bcc  L5AF0                      ; 5AEE  90 00

L5AF0:
        jmp  X_SKIP_TO_SLOT             ; 5AF0  4C 7C 48

L5AF3:
        jmp  X_UNFETCH_DONE             ; 5AF3  4C E1 23

L5AF6:
        jmp  X_STMT_DONE                ; 5AF6  4C 1A 24

L5AF9:
        lda  #$01                       ; 5AF9  A9 01
        cmp  D5368                      ; 5AFB  CD 68 53
        beq  L5AF6                      ; 5AFE  F0 F6
        bcs  L5AF3                      ; 5B00  B0 F1
        bcc  L5AF3                      ; 5B02  90 EF

L5B04:
        lda  SEQ_FCB_TYPE+8             ; 5B04  AD F5 19
        sta  PTR1                       ; 5B07  85 FB
        lda  SEQ_FCB_TYPE+9             ; 5B09  AD F6 19
        sta  PTR1H                      ; 5B0C  85 FC
        ldy  #$00                       ; 5B0E  A0 00

L5B10:
        lda  (PTR1),y                   ; 5B10  B1 FB
        sta  OPD,y                      ; 5B12  99 62 2D
        iny                             ; 5B15  C8
        cpy  #$06                       ; 5B16  C0 06
        bne  L5B10                      ; 5B18  D0 F6
        lda  OPD_SIZE                   ; 5B1A  AD 65 2D
        sta  PTR1                       ; 5B1D  85 FB
        lda  D2D66                      ; 5B1F  AD 66 2D
        sta  PTR1H                      ; 5B22  85 FC
        ldy  #$00                       ; 5B24  A0 00

L5B26:
        lda  (PTR1),y                   ; 5B26  B1 FB
        sta  OPD_PIC,y                  ; 5B28  99 68 2D
        iny                             ; 5B2B  C8
        cpy  #$05                       ; 5B2C  C0 05
        bne  L5B26                      ; 5B2E  D0 F6
        rts                             ; 5B30  60

X_DEBUG_BREAK:
        lda  #$01                       ; 5B31  A9 01
        cmp  DEBUG_MODE                 ; 5B33  CD B0 0E
        beq  L5B3C                      ; 5B36  F0 04
        bcs  L5B4E                      ; 5B38  B0 14
        bcc  L5B4E                      ; 5B3A  90 12

L5B3C:
        lda  #$01                       ; 5B3C  A9 01
        sta  X_BREAK_REQ                ; 5B3E  8D 37 25
        ldy  #$00                       ; 5B41  A0 00

L5B43:
        lda  LINE_NUM,y                 ; 5B43  B9 9E 16
        sta  D25A1,y                    ; 5B46  99 A1 25
        iny                             ; 5B49  C8
        cpy  #$03                       ; 5B4A  C0 03
        bne  L5B43                      ; 5B4C  D0 F5

L5B4E:
        jmp  X_STMT_DONE                ; 5B4E  4C 1A 24

X_DEBUG_TRACE_OFF:
        lda  #$00                       ; 5B51  A9 00
        sta  X_TRACE_ACTIVE             ; 5B53  8D 32 25
        jmp  X_STMT_DONE                ; 5B56  4C 1A 24

X_DEBUG_TRACE_ON:
        lda  #$01                       ; 5B59  A9 01
        cmp  DEBUG_MODE                 ; 5B5B  CD B0 0E
        beq  L5B64                      ; 5B5E  F0 04
        bcs  L5B69                      ; 5B60  B0 07
        bcc  L5B69                      ; 5B62  90 05

L5B64:
        lda  #$01                       ; 5B64  A9 01
        sta  X_TRACE_ACTIVE             ; 5B66  8D 32 25

L5B69:
        jmp  X_STMT_DONE                ; 5B69  4C 1A 24

DBG_MENU:
        lda  #$01                       ; 5B6C  A9 01
        cmp  DBG_AT_BREAK               ; 5B6E  CD FA 5E
        beq  L5B77                      ; 5B71  F0 04
        bcs  DBG_PROMPT                 ; 5B73  B0 07
        bcc  DBG_PROMPT                 ; 5B75  90 05

L5B77:
        lda  #$00                       ; 5B77  A9 00
        sta  X_BREAK_REQ                ; 5B79  8D 37 25

DBG_PROMPT:
        lda  #<MSG_DBG_MENU1            ; 5B7C  A9 FE
        sta  PTR1                       ; 5B7E  85 FB
        lda  #>MSG_DBG_MENU1            ; 5B80  A9 5E
        sta  PTR1H                      ; 5B82  85 FC
        jsr  PRINT_LINE                 ; 5B84  20 0B 1B
        lda  #<MSG_DBG_MENU2            ; 5B87  A9 47
        sta  PTR1                       ; 5B89  85 FB
        lda  #>MSG_DBG_MENU2            ; 5B8B  A9 5F
        sta  PTR1H                      ; 5B8D  85 FC
        jsr  PRINT_LINE                 ; 5B8F  20 0B 1B
        lda  #<MSG_DBG_MENU3            ; 5B92  A9 92
        sta  PTR1                       ; 5B94  85 FB
        lda  #>MSG_DBG_MENU3            ; 5B96  A9 5F
        sta  PTR1H                      ; 5B98  85 FC
        jsr  PRINT_LINE                 ; 5B9A  20 0B 1B
        jsr  INPUT_LINE                 ; 5B9D  20 49 1B
        jsr  PARSE_QUOTED               ; 5BA0  20 58 12
        lda  #<DBG_KEYWORDS             ; 5BA3  A9 84
        sta  PTR1                       ; 5BA5  85 FB
        lda  #>DBG_KEYWORDS             ; 5BA7  A9 60
        sta  PTR1H                      ; 5BA9  85 FC
        jsr  KEY_LOOKUP                 ; 5BAB  20 E9 17
        lda  #$01                       ; 5BAE  A9 01
        cmp  RESULT                     ; 5BB0  C5 28
        beq  DBG_PROMPT                 ; 5BB2  F0 C8
        bcs  L5BB8                      ; 5BB4  B0 02
        bcc  L5BB8                      ; 5BB6  90 00

L5BB8:
        jmp  (PTR2)                     ; 5BB8  6C FD 00

DBG_START_PROG:
        jsr  X_INIT                     ; 5BBB  20 4E 21
        jsr  X_INIT_COLUMN              ; 5BBE  20 E1 5E
        jmp  X_RUN                      ; 5BC1  4C A6 21

DBG_RESUME:
        lda  #$01                       ; 5BC4  A9 01
        cmp  DBG_AT_END                 ; 5BC6  CD FC 5E
        beq  L5BF1                      ; 5BC9  F0 26
        bcs  L5BCF                      ; 5BCB  B0 02
        bcc  L5BCF                      ; 5BCD  90 00

L5BCF:
        lda  #$01                       ; 5BCF  A9 01
        cmp  DBG_NOT_STARTED            ; 5BD1  CD F9 5E
        beq  L5BF1                      ; 5BD4  F0 1B
        bcs  L5BDA                      ; 5BD6  B0 02
        bcc  L5BDA                      ; 5BD8  90 00

L5BDA:
        lda  #$01                       ; 5BDA  A9 01
        cmp  DBG_AT_BREAK               ; 5BDC  CD FA 5E
        beq  L5BF7                      ; 5BDF  F0 16
        bcs  L5BE5                      ; 5BE1  B0 02
        bcc  L5BE5                      ; 5BE3  90 00

L5BE5:
        lda  #$01                       ; 5BE5  A9 01
        cmp  DBG_AT_STEP                ; 5BE7  CD FB 5E
        beq  L5BFD                      ; 5BEA  F0 11
        bcs  L5BF0                      ; 5BEC  B0 02
        bcc  L5BF0                      ; 5BEE  90 00

L5BF0:
        brk                             ; 5BF0  00

L5BF1:
        jsr  KEY_NOT_FOUND              ; 5BF1  20 58 18
        jmp  DBG_PROMPT                 ; 5BF4  4C 7C 5B

L5BF7:
        jsr  X_INIT_COLUMN              ; 5BF7  20 E1 5E
        jmp  L2373                      ; 5BFA  4C 73 23

L5BFD:
        jsr  X_INIT_COLUMN              ; 5BFD  20 E1 5E
        jmp  L247E                      ; 5C00  4C 7E 24

DBG_SINGLE_ON:
        lda  #$01                       ; 5C03  A9 01
        sta  X_SINGLE_STEP              ; 5C05  8D 39 25
        lda  #$01                       ; 5C08  A9 01
        sta  X_TRACE_ACTIVE             ; 5C0A  8D 32 25
        lda  #<M5FD8                    ; 5C0D  A9 D8
        sta  PTR1                       ; 5C0F  85 FB
        lda  #>M5FD8                    ; 5C11  A9 5F
        sta  PTR1H                      ; 5C13  85 FC

L5C15:
        jsr  PRINT_LINE                 ; 5C15  20 0B 1B
        jmp  DBG_PROMPT                 ; 5C18  4C 7C 5B

DBG_SINGLE_OFF:
        lda  #$00                       ; 5C1B  A9 00
        sta  X_SINGLE_STEP              ; 5C1D  8D 39 25
        lda  #$00                       ; 5C20  A9 00
        sta  X_TRACE_ACTIVE             ; 5C22  8D 32 25
        lda  #<D5FE7                    ; 5C25  A9 E7
        sta  PTR1                       ; 5C27  85 FB
        lda  #>D5FE7                    ; 5C29  A9 5F
        sta  PTR1H                      ; 5C2B  85 FC
        jmp  L5C15                      ; 5C2D  4C 15 5C

DBG_EXIT:
        lda  #<M5FF7                    ; 5C30  A9 F7
        sta  PTR1                       ; 5C32  85 FB
        lda  #>M5FF7                    ; 5C34  A9 5F
        sta  PTR1H                      ; 5C36  85 FC
        jsr  PRINT_LINE                 ; 5C38  20 0B 1B
        jmp  MAIN_MENU                  ; 5C3B  4C A4 17

DBG_BREAK1:
        lda  #<D6016                    ; 5C3E  A9 16
        sta  PTR1                       ; 5C40  85 FB
        lda  #>D6016                    ; 5C42  A9 60
        sta  PTR1H                      ; 5C44  85 FC
        lda  #<X_BREAK1_LINE            ; 5C46  A9 3D
        sta  D5EF7                      ; 5C48  8D F7 5E
        lda  #>X_BREAK1_LINE            ; 5C4B  A9 25
        sta  D5EF8                      ; 5C4D  8D F8 5E

L5C50:
        jsr  PRINT_LINE                 ; 5C50  20 0B 1B
        jsr  DBG_ASK_LINE               ; 5C53  20 FB 5D
        jmp  DBG_PROMPT                 ; 5C56  4C 7C 5B

DBG_BREAK2:
        lda  #<D601D                    ; 5C59  A9 1D
        sta  PTR1                       ; 5C5B  85 FB
        lda  #>D601D                    ; 5C5D  A9 60
        sta  PTR1H                      ; 5C5F  85 FC
        lda  #<X_BREAK2_LINE            ; 5C61  A9 40
        sta  D5EF7                      ; 5C63  8D F7 5E
        lda  #>X_BREAK2_LINE            ; 5C66  A9 25
        sta  D5EF8                      ; 5C68  8D F8 5E
        jmp  L5C50                      ; 5C6B  4C 50 5C

DBG_BREAK3:
        lda  #<D6024                    ; 5C6E  A9 24
        sta  PTR1                       ; 5C70  85 FB
        lda  #>D6024                    ; 5C72  A9 60
        sta  PTR1H                      ; 5C74  85 FC
        lda  #<X_BREAK3_LINE            ; 5C76  A9 43
        sta  D5EF7                      ; 5C78  8D F7 5E
        lda  #>X_BREAK3_LINE            ; 5C7B  A9 25
        sta  D5EF8                      ; 5C7D  8D F8 5E
        jmp  L5C50                      ; 5C80  4C 50 5C

DBG_OPTIONS:
        lda  #$01                       ; 5C83  A9 01
        cmp  X_SINGLE_STEP              ; 5C85  CD 39 25
        beq  L5C99                      ; 5C88  F0 0F
        bcs  L5C8E                      ; 5C8A  B0 02
        bcc  L5C8E                      ; 5C8C  90 00

L5C8E:
        lda  #<D5FE7                    ; 5C8E  A9 E7
        sta  PTR1                       ; 5C90  85 FB
        lda  #>D5FE7                    ; 5C92  A9 5F
        sta  PTR1H                      ; 5C94  85 FC
        jmp  L5CA1                      ; 5C96  4C A1 5C

L5C99:
        lda  #<M5FD8                    ; 5C99  A9 D8
        sta  PTR1                       ; 5C9B  85 FB
        lda  #>M5FD8                    ; 5C9D  A9 5F
        sta  PTR1H                      ; 5C9F  85 FC

L5CA1:
        jsr  PRINT_LINE                 ; 5CA1  20 0B 1B
        lda  #<D6016                    ; 5CA4  A9 16
        sta  PTR2                       ; 5CA6  85 FD
        lda  #>D6016                    ; 5CA8  A9 60
        sta  PTR2H                      ; 5CAA  85 FE
        lda  #<X_BREAK1_LINE            ; 5CAC  A9 3D
        sta  PTR1                       ; 5CAE  85 FB
        lda  #>X_BREAK1_LINE            ; 5CB0  A9 25
        sta  PTR1H                      ; 5CB2  85 FC
        lda  #$06                       ; 5CB4  A9 06
        sta  RESULT                     ; 5CB6  85 28
        jsr  L5E7A                      ; 5CB8  20 7A 5E
        lda  #<D601D                    ; 5CBB  A9 1D
        sta  PTR2                       ; 5CBD  85 FD
        lda  #>D601D                    ; 5CBF  A9 60
        sta  PTR2H                      ; 5CC1  85 FE
        lda  #<X_BREAK2_LINE            ; 5CC3  A9 40
        sta  PTR1                       ; 5CC5  85 FB
        lda  #>X_BREAK2_LINE            ; 5CC7  A9 25
        sta  PTR1H                      ; 5CC9  85 FC
        lda  #$06                       ; 5CCB  A9 06
        sta  RESULT                     ; 5CCD  85 28
        jsr  L5E7A                      ; 5CCF  20 7A 5E
        lda  #<D6024                    ; 5CD2  A9 24
        sta  PTR2                       ; 5CD4  85 FD
        lda  #>D6024                    ; 5CD6  A9 60
        sta  PTR2H                      ; 5CD8  85 FE
        lda  #<X_BREAK3_LINE            ; 5CDA  A9 43
        sta  PTR1                       ; 5CDC  85 FB
        lda  #>X_BREAK3_LINE            ; 5CDE  A9 25
        sta  PTR1H                      ; 5CE0  85 FC
        lda  #$06                       ; 5CE2  A9 06
        sta  RESULT                     ; 5CE4  85 28
        jsr  L5E7A                      ; 5CE6  20 7A 5E
        lda  #<D6067                    ; 5CE9  A9 67
        sta  PTR2                       ; 5CEB  85 FD
        lda  #>D6067                    ; 5CED  A9 60
        sta  PTR2H                      ; 5CEF  85 FE
        lda  #<X_TRACE_ON_LINE          ; 5CF1  A9 46
        sta  PTR1                       ; 5CF3  85 FB
        lda  #>X_TRACE_ON_LINE          ; 5CF5  A9 25
        sta  PTR1H                      ; 5CF7  85 FC
        lda  #$0D                       ; 5CF9  A9 0D
        sta  RESULT                     ; 5CFB  85 28
        jsr  L5E7A                      ; 5CFD  20 7A 5E
        lda  #<D6075                    ; 5D00  A9 75
        sta  PTR2                       ; 5D02  85 FD
        lda  #>D6075                    ; 5D04  A9 60
        sta  PTR2H                      ; 5D06  85 FE
        lda  #<X_TRACE_OFF_LINE         ; 5D08  A9 49
        sta  PTR1                       ; 5D0A  85 FB
        lda  #>X_TRACE_OFF_LINE         ; 5D0C  A9 25
        sta  PTR1H                      ; 5D0E  85 FC
        lda  #$0E                       ; 5D10  A9 0E
        sta  RESULT                     ; 5D12  85 28
        jsr  L5E7A                      ; 5D14  20 7A 5E
        lda  #$01                       ; 5D17  A9 01
        cmp  DBG_SLOW                   ; 5D19  CD FD 5E
        beq  L5D2D                      ; 5D1C  F0 0F
        bcs  L5D22                      ; 5D1E  B0 02
        bcc  L5D22                      ; 5D20  90 00

L5D22:
        lda  #<M603E                    ; 5D22  A9 3E
        sta  PTR1                       ; 5D24  85 FB
        lda  #>M603E                    ; 5D26  A9 60
        sta  PTR1H                      ; 5D28  85 FC
        jmp  L5D35                      ; 5D2A  4C 35 5D

L5D2D:
        lda  #<M6049                    ; 5D2D  A9 49
        sta  PTR1                       ; 5D2F  85 FB
        lda  #>M6049                    ; 5D31  A9 60
        sta  PTR1H                      ; 5D33  85 FC

L5D35:
        jsr  PRINT_LINE                 ; 5D35  20 0B 1B
        lda  #$01                       ; 5D38  A9 01
        cmp  X_TRACE_ACTIVE             ; 5D3A  CD 32 25
        beq  L5D43                      ; 5D3D  F0 04
        bcs  L5D4E                      ; 5D3F  B0 0D
        bcc  L5D4E                      ; 5D41  90 0B

L5D43:
        lda  #<M602B                    ; 5D43  A9 2B
        sta  PTR1                       ; 5D45  85 FB
        lda  #>M602B                    ; 5D47  A9 60
        sta  PTR1H                      ; 5D49  85 FC
        jmp  L5D56                      ; 5D4B  4C 56 5D

L5D4E:
        lda  #<M6034                    ; 5D4E  A9 34
        sta  PTR1                       ; 5D50  85 FB
        lda  #>M6034                    ; 5D52  A9 60
        sta  PTR1H                      ; 5D54  85 FC

L5D56:
        jsr  PRINT_LINE                 ; 5D56  20 0B 1B
        jmp  DBG_PROMPT                 ; 5D59  4C 7C 5B

DBG_TRACE_ON_LINE:
        lda  #<D6067                    ; 5D5C  A9 67
        sta  PTR1                       ; 5D5E  85 FB
        lda  #>D6067                    ; 5D60  A9 60
        sta  PTR1H                      ; 5D62  85 FC
        lda  #<X_TRACE_ON_LINE          ; 5D64  A9 46
        sta  D5EF7                      ; 5D66  8D F7 5E
        lda  #>X_TRACE_ON_LINE          ; 5D69  A9 25
        sta  D5EF8                      ; 5D6B  8D F8 5E
        jmp  L5C50                      ; 5D6E  4C 50 5C

DBG_TRACE_OFF_LINE:
        lda  #<D6075                    ; 5D71  A9 75
        sta  PTR1                       ; 5D73  85 FB
        lda  #>D6075                    ; 5D75  A9 60
        sta  PTR1H                      ; 5D77  85 FC
        lda  #<X_TRACE_OFF_LINE         ; 5D79  A9 49
        sta  D5EF7                      ; 5D7B  8D F7 5E
        lda  #>X_TRACE_OFF_LINE         ; 5D7E  A9 25
        sta  D5EF8                      ; 5D80  8D F8 5E
        jmp  L5C50                      ; 5D83  4C 50 5C

DBG_TRACE_FAST:
        lda  #$00                       ; 5D86  A9 00
        sta  DBG_SLOW                   ; 5D88  8D FD 5E
        lda  #<M603E                    ; 5D8B  A9 3E
        sta  PTR1                       ; 5D8D  85 FB
        lda  #>M603E                    ; 5D8F  A9 60
        sta  PTR1H                      ; 5D91  85 FC
        jsr  PRINT_LINE                 ; 5D93  20 0B 1B
        jmp  DBG_PROMPT                 ; 5D96  4C 7C 5B

DBG_TRACE_SLOW:
        lda  #$01                       ; 5D99  A9 01
        sta  DBG_SLOW                   ; 5D9B  8D FD 5E
        lda  #<M6049                    ; 5D9E  A9 49
        sta  PTR1                       ; 5DA0  85 FB
        lda  #>M6049                    ; 5DA2  A9 60
        sta  PTR1H                      ; 5DA4  85 FC
        jsr  PRINT_LINE                 ; 5DA6  20 0B 1B
        jmp  DBG_PROMPT                 ; 5DA9  4C 7C 5B

DBG_TRACE_ON:
        lda  #<M602B                    ; 5DAC  A9 2B
        sta  PTR1                       ; 5DAE  85 FB
        lda  #>M602B                    ; 5DB0  A9 60
        sta  PTR1H                      ; 5DB2  85 FC
        jsr  PRINT_LINE                 ; 5DB4  20 0B 1B
        lda  #$01                       ; 5DB7  A9 01
        sta  X_TRACE_ACTIVE             ; 5DB9  8D 32 25
        jmp  DBG_PROMPT                 ; 5DBC  4C 7C 5B

DBG_TRACE_OFF:
        lda  #<M6034                    ; 5DBF  A9 34
        sta  PTR1                       ; 5DC1  85 FB
        lda  #>M6034                    ; 5DC3  A9 60
        sta  PTR1H                      ; 5DC5  85 FC
        jsr  PRINT_LINE                 ; 5DC7  20 0B 1B
        lda  #$00                       ; 5DCA  A9 00
        sta  X_TRACE_ACTIVE             ; 5DCC  8D 32 25
        jmp  DBG_PROMPT                 ; 5DCF  4C 7C 5B

DBG_RESET:
        lda  #<M6054                    ; 5DD2  A9 54
        sta  PTR1                       ; 5DD4  85 FB
        lda  #>M6054                    ; 5DD6  A9 60
        sta  PTR1H                      ; 5DD8  85 FC
        jsr  PRINT_LINE                 ; 5DDA  20 0B 1B
        ldy  #$00                       ; 5DDD  A0 00
        lda  #$FF                       ; 5DDF  A9 FF

L5DE1:
        sta  X_BREAK1_LINE,y            ; 5DE1  99 3D 25
        iny                             ; 5DE4  C8
        cpy  #$0F                       ; 5DE5  C0 0F
        bne  L5DE1                      ; 5DE7  D0 F8
        lda  #$00                       ; 5DE9  A9 00
        sta  X_SINGLE_STEP              ; 5DEB  8D 39 25
        lda  #$00                       ; 5DEE  A9 00
        sta  DBG_SLOW                   ; 5DF0  8D FD 5E
        lda  #$01                       ; 5DF3  A9 01
        sta  X_TRACE_ACTIVE             ; 5DF5  8D 32 25
        jmp  DBG_PROMPT                 ; 5DF8  4C 7C 5B

DBG_ASK_LINE:
        lda  #<M6002                    ; 5DFB  A9 02
        sta  PTR1                       ; 5DFD  85 FB
        lda  #>M6002                    ; 5DFF  A9 60
        sta  PTR1H                      ; 5E01  85 FC
        jsr  PRINT_LINE                 ; 5E03  20 0B 1B
        jsr  INPUT_LINE                 ; 5E06  20 49 1B
        jsr  PARSE_QUOTED               ; 5E09  20 58 12
        lda  #$00                       ; 5E0C  A9 00
        cmp  NAME_LEN                   ; 5E0E  CD E6 1F
        beq  L5E76                      ; 5E11  F0 63
        bcs  L5E17                      ; 5E13  B0 02
        bcc  L5E17                      ; 5E15  90 00

L5E17:
        ldy  #$00                       ; 5E17  A0 00

L5E19:
        lda  NAME_TEXT,y                ; 5E19  B9 E7 1F
        sta  D5EF1,y                    ; 5E1C  99 F1 5E
        iny                             ; 5E1F  C8
        cpy  #$06                       ; 5E20  C0 06
        bne  L5E19                      ; 5E22  D0 F5
        lda  #$06                       ; 5E24  A9 06
        cmp  NAME_LEN                   ; 5E26  CD E6 1F
        beq  L5E47                      ; 5E29  F0 1C
        bcs  L5E2F                      ; 5E2B  B0 02
        bcc  L5E76                      ; 5E2D  90 47

L5E2F:
        lda  NAME_LEN                   ; 5E2F  AD E6 1F
        sta  RESULT                     ; 5E32  85 28
        lda  #<NAME_TEXT                ; 5E34  A9 E7
        sta  PTR1                       ; 5E36  85 FB
        lda  #>NAME_TEXT                ; 5E38  A9 1F
        sta  PTR1H                      ; 5E3A  85 FC
        lda  #<D5EF1                    ; 5E3C  A9 F1
        sta  PTR2                       ; 5E3E  85 FD
        lda  #>D5EF1                    ; 5E40  A9 5E
        sta  PTR2H                      ; 5E42  85 FE
        jsr  RJUST_DIGITS               ; 5E44  20 14 1A

L5E47:
        lda  #<D5EF1                    ; 5E47  A9 F1
        sta  PTR1                       ; 5E49  85 FB
        lda  #>D5EF1                    ; 5E4B  A9 5E
        sta  PTR1H                      ; 5E4D  85 FC
        jsr  CHECK_6_DIGITS             ; 5E4F  20 AE 1F
        lda  #$01                       ; 5E52  A9 01
        cmp  RESULT                     ; 5E54  C5 28
        beq  L5E76                      ; 5E56  F0 1E
        bcs  L5E5C                      ; 5E58  B0 02
        bcc  L5E5C                      ; 5E5A  90 00

L5E5C:
        lda  #<D5EF1                    ; 5E5C  A9 F1
        sta  PTR1                       ; 5E5E  85 FB
        lda  #>D5EF1                    ; 5E60  A9 5E
        sta  PTR1H                      ; 5E62  85 FC
        lda  D5EF7                      ; 5E64  AD F7 5E
        sta  PTR2                       ; 5E67  85 FD
        lda  D5EF8                      ; 5E69  AD F8 5E
        sta  PTR2H                      ; 5E6C  85 FE
        jsr  PACK_BCD3                  ; 5E6E  20 5D 1A
        lda  #$00                       ; 5E71  A9 00
        sta  RESULT                     ; 5E73  85 28
        rts                             ; 5E75  60

L5E76:
        jsr  KEY_NOT_FOUND              ; 5E76  20 58 18
        rts                             ; 5E79  60

L5E7A:
        ldy  #$00                       ; 5E7A  A0 00

L5E7C:
        lda  (PTR2),y                   ; 5E7C  B1 FD
        sta  OUTBUF,y                   ; 5E7E  99 2A 0F
        iny                             ; 5E81  C8
        cpy  RESULT                     ; 5E82  C4 28
        bne  L5E7C                      ; 5E84  D0 F6
        lda  #<OUTBUF                   ; 5E86  A9 2A
        sta  PTR2                       ; 5E88  85 FD
        lda  #>OUTBUF                   ; 5E8A  A9 0F
        sta  PTR2H                      ; 5E8C  85 FE
        clc                             ; 5E8E  18
        lda  RESULT                     ; 5E8F  A5 28
        adc  PTR2                       ; 5E91  65 FD
        sta  PTR2                       ; 5E93  85 FD
        bcc  L5E99                      ; 5E95  90 02
        inc  PTR2H                      ; 5E97  E6 FE

L5E99:
        ldy  #$00                       ; 5E99  A0 00

L5E9B:
        lda  K_EQUAL,y                  ; 5E9B  B9 91 0F
        sta  (PTR2),y                   ; 5E9E  91 FD
        iny                             ; 5EA0  C8
        cpy  #$01                       ; 5EA1  C0 01
        bne  L5E9B                      ; 5EA3  D0 F6
        inc  PTR2                       ; 5EA5  E6 FD
        bne  L5EAB                      ; 5EA7  D0 02
        inc  PTR2H                      ; 5EA9  E6 FE

L5EAB:
        ldy  #$00                       ; 5EAB  A0 00

L5EAD:
        lda  K_FF,y                     ; 5EAD  B9 A6 0F
        cmp  (PTR1),y                   ; 5EB0  D1 FB
        beq  L5EB8                      ; 5EB2  F0 04
        bcs  L5ECE                      ; 5EB4  B0 18
        bcc  L5ECE                      ; 5EB6  90 16

L5EB8:
        iny                             ; 5EB8  C8
        cpy  #$01                       ; 5EB9  C0 01
        bne  L5EAD                      ; 5EBB  D0 F0
        beq  L5EBF                      ; 5EBD  F0 00

L5EBF:
        ldy  #$00                       ; 5EBF  A0 00

L5EC1:
        lda  D6062,y                    ; 5EC1  B9 62 60
        sta  (PTR2),y                   ; 5EC4  91 FD
        iny                             ; 5EC6  C8
        cpy  #$05                       ; 5EC7  C0 05
        bne  L5EC1                      ; 5EC9  D0 F6
        jmp  L5EDD                      ; 5ECB  4C DD 5E

L5ECE:
        jsr  UNPACK_BCD3                ; 5ECE  20 AC 1A
        ldy  #$00                       ; 5ED1  A0 00

L5ED3:
        lda  K_CR,y                     ; 5ED3  B9 A5 0F
        sta  (PTR2),y                   ; 5ED6  91 FD
        iny                             ; 5ED8  C8
        cpy  #$01                       ; 5ED9  C0 01
        bne  L5ED3                      ; 5EDB  D0 F6

L5EDD:
        jsr  PRINT_OUTBUF               ; 5EDD  20 17 1B
        rts                             ; 5EE0  60

X_INIT_COLUMN:
        ldy  #$00                       ; 5EE1  A0 00
        lda  #$00                       ; 5EE3  A9 00

L5EE5:
        sta  DBG_NOT_STARTED,y          ; 5EE5  99 F9 5E
        iny                             ; 5EE8  C8
        cpy  #$04                       ; 5EE9  C0 04
        bne  L5EE5                      ; 5EEB  D0 F8
        jsr  X_RESTORE_COLUMN           ; 5EED  20 FB 2A
        rts                             ; 5EF0  60
D5EF1:
        .byte $A9,$7E,$85,$62,$A9,$5F   ; 5EF1
D5EF7:
        .byte $00                       ; 5EF7
D5EF8:
        .byte $00                       ; 5EF8
DBG_NOT_STARTED:
        .byte $20                       ; 5EF9
DBG_AT_BREAK:
        .byte $2A                       ; 5EFA
DBG_AT_STEP:
        .byte $5F                       ; 5EFB
DBG_AT_END:
        .byte $06                       ; 5EFC
DBG_SLOW:
        .byte $FD                       ; 5EFD
MSG_DBG_MENU1:
        .byte "ENTER:1=START-PROG,2=RESUME-PROG,       3=SINGLE-ON,4=SINGLE-OFF,5=EXIT,",$0D; 5EFE
MSG_DBG_MENU2:
        .byte "6=BREAK1,7=BREAK2,8=BREAK3,9=OPTINS,    10=TRACE-ON-LINE,11=TRACE-OFF-LINE",$0D; 5F47
MSG_DBG_MENU3:
        .byte "12=TRACE-FAST,13=TRACE-SLOW,14=TRACE-ON,15=TRACE-OFF,16=RESET-OPTIONS",$0D; 5F92
M5FD8:
        .byte "SINGLE STEP ON",$0D      ; 5FD8
D5FE7:
        .byte $53,$49,$4E,$47,$4C,$45,$20,$53,$54,$45,$50,$20,$4F,$46,$46,$0D; 5FE7
M5FF7:
        .byte "EXIT DEBUG",$0D          ; 5FF7
M6002:
        .byte "ENTER A LINE NUMBER",$0D ; 6002
D6016:
        .byte $42,$52,$45,$41,$4B,$31,$0D; 6016
D601D:
        .byte $42,$52,$45,$41,$4B,$32,$0D; 601D
D6024:
        .byte $42,$52,$45,$41,$4B,$33,$0D; 6024
M602B:
        .byte "TRACE-ON",$0D            ; 602B
M6034:
        .byte "TRACE-OFF",$0D           ; 6034
M603E:
        .byte "TRACE-FAST",$0D          ; 603E
M6049:
        .byte "TRACE-SLOW",$0D          ; 6049
M6054:
        .byte "RESET-OPTIONS",$0D       ; 6054
D6062:
        .byte $4E,$4F,$4E,$45,$0D       ; 6062
D6067:
        .byte $54,$52,$41,$43,$45,$2D,$4F,$4E,$2D,$4C,$49,$4E,$45,$0D; 6067
D6075:
        .byte $54,$52,$41,$43,$45,$2D,$4F,$46,$46,$2D,$4C,$49,$4E,$45,$0D; 6075
DBG_KEYWORDS:
        .byte 1,"1"                     ; 6084
        .word DBG_START_PROG
        .byte 1,"2"                     ; 6088
        .word DBG_RESUME
        .byte 1,"3"                     ; 608C
        .word DBG_SINGLE_ON
        .byte 1,"4"                     ; 6090
        .word DBG_SINGLE_OFF
        .byte 1,"5"                     ; 6094
        .word DBG_EXIT
        .byte 1,"6"                     ; 6098
        .word DBG_BREAK1
        .byte 1,"7"                     ; 609C
        .word DBG_BREAK2
        .byte 1,"8"                     ; 60A0
        .word DBG_BREAK3
        .byte 1,"9"                     ; 60A4
        .word DBG_OPTIONS
        .byte 2,"10"                    ; 60A8
        .word DBG_TRACE_ON_LINE
        .byte 2,"11"                    ; 60AD
        .word DBG_TRACE_OFF_LINE
        .byte 2,"12"                    ; 60B2
        .word DBG_TRACE_FAST
        .byte 2,"13"                    ; 60B7
        .word DBG_TRACE_SLOW
        .byte 2,"14"                    ; 60BC
        .word DBG_TRACE_ON
        .byte 2,"15"                    ; 60C1
        .word DBG_TRACE_OFF
        .byte 2,"16"                    ; 60C6
        .word DBG_RESET
        .byte $FF                       ; 60CB

; ----------------------------------------------------------------------
;  X_INIT_DATA (start of a run): fill the data area PH_CODE_END..PH_ALLOC
;  with '9', then interpret the DATA DIVISION tokens from PH_DATA_DIV up
;  to PROCEDURE: every FD marks its file closed (FCB+20/21 = 0), every
;  data name becomes the current target and every VALUE clause is moved
;  into it.
; ----------------------------------------------------------------------
X_INIT_DATA:
        lda  PH_CODE_END                ; 60CC  AD 04 65
        sta  PTR1                       ; 60CF  85 FB
        lda  PH_CODE_END+1              ; 60D1  AD 05 65
        sta  PTR1H                      ; 60D4  85 FC
        lda  PH_ALLOC                   ; 60D6  AD 10 65
        sta  PTR2                       ; 60D9  85 FD
        lda  PH_ALLOC+1                 ; 60DB  AD 11 65
        sta  PTR2H                      ; 60DE  85 FE

L60E0:
        lda  PTR1H                      ; 60E0  A5 FC
        cmp  PTR2H                      ; 60E2  C5 FE
        beq  L60EA                      ; 60E4  F0 04
        bcs  L60F4                      ; 60E6  B0 0C
        bcc  L60F4                      ; 60E8  90 0A

L60EA:
        lda  PTR1                       ; 60EA  A5 FB
        cmp  PTR2                       ; 60EC  C5 FD
        beq  L6109                      ; 60EE  F0 19
        bcs  L60F4                      ; 60F0  B0 02
        bcc  L60F4                      ; 60F2  90 00

L60F4:
        ldy  #$00                       ; 60F4  A0 00

L60F6:
        lda  K_NINE,y                   ; 60F6  B9 A4 0F
        sta  (PTR1),y                   ; 60F9  91 FB
        iny                             ; 60FB  C8
        cpy  #$01                       ; 60FC  C0 01
        bne  L60F6                      ; 60FE  D0 F6
        inc  PTR1                       ; 6100  E6 FB
        bne  L6106                      ; 6102  D0 02
        inc  PTR1H                      ; 6104  E6 FC

L6106:
        jmp  L60E0                      ; 6106  4C E0 60

L6109:
        nop                             ; 6109  EA
        lda  DEBUG_MODE                 ; 610A  AD B0 0E
        sta  D2535                      ; 610D  8D 35 25
        lda  X_TRACE_ACTIVE             ; 6110  AD 32 25
        sta  D2534                      ; 6113  8D 34 25
        lda  #$00                       ; 6116  A9 00
        sta  X_TRACE_ACTIVE             ; 6118  8D 32 25
        lda  #$00                       ; 611B  A9 00
        sta  DEBUG_MODE                 ; 611D  8D B0 0E
        lda  #$01                       ; 6120  A9 01
        sta  D2533                      ; 6122  8D 33 25
        lda  PH_DATA_DIV                ; 6125  AD 12 65
        sta  LINE_LINK                  ; 6128  8D A1 16
        lda  PH_DATA_DIV+1              ; 612B  AD 13 65
        sta  LINE_LINK+1                ; 612E  8D A2 16
        jsr  X_NEXT_LINE                ; 6131  20 0C 22
        jmp  L613A                      ; 6134  4C 3A 61

L6137:
        jsr  X_FETCH                    ; 6137  20 C9 21

L613A:
        lda  RW_FD                      ; 613A  AD BE 1C
        cmp  VERB                       ; 613D  C5 67
        beq  L6145                      ; 613F  F0 04
        bcs  L615B                      ; 6141  B0 18
        bcc  L615B                      ; 6143  90 16

L6145:
        jsr  X_FETCH                    ; 6145  20 C9 21
        jsr  X_OPERAND                  ; 6148  20 5B 2F
        lda  #$00                       ; 614B  A9 00
        sta  SEQ_FCB_TYPE+10            ; 614D  8D F7 19
        lda  #$00                       ; 6150  A9 00
        sta  SEQ_FCB_TYPE+11            ; 6152  8D F8 19
        jsr  X_FCB_STORE                ; 6155  20 F6 54
        jmp  L6137                      ; 6158  4C 37 61

L615B:
        lda  #$0A                       ; 615B  A9 0A
        cmp  VERB                       ; 615D  C5 67
        beq  L6165                      ; 615F  F0 04
        bcs  L618E                      ; 6161  B0 2B
        bcc  L618E                      ; 6163  90 29

L6165:
        jsr  X_OPERAND                  ; 6165  20 5B 2F
        lda  #$35                       ; 6168  A9 35
        cmp  OPD                        ; 616A  CD 62 2D
        beq  L617E                      ; 616D  F0 0F
        bcs  L6173                      ; 616F  B0 02
        bcc  L6173                      ; 6171  90 00

L6173:
        lda  #$75                       ; 6173  A9 75
        cmp  OPD                        ; 6175  CD 62 2D
        beq  L617E                      ; 6178  F0 04
        bcs  L6137                      ; 617A  B0 BB
        bcc  L6137                      ; 617C  90 B9

L617E:
        ldy  #$00                       ; 617E  A0 00

L6180:
        lda  OPD,y                      ; 6180  B9 62 2D
        sta  D2D6D,y                    ; 6183  99 6D 2D
        iny                             ; 6186  C8
        cpy  #$0B                       ; 6187  C0 0B
        bne  L6180                      ; 6189  D0 F5
        jmp  L6137                      ; 618B  4C 37 61

L618E:
        lda  RW_VALUE                   ; 618E  AD 3B 1F
        cmp  VERB                       ; 6191  C5 67
        beq  L61B6                      ; 6193  F0 21
        bcs  L6199                      ; 6195  B0 02
        bcc  L6199                      ; 6197  90 00

L6199:
        lda  RW_PROCEDURE               ; 6199  AD 42 1E
        cmp  VERB                       ; 619C  C5 67
        beq  L61A4                      ; 619E  F0 04
        bcs  L6137                      ; 61A0  B0 95
        bcc  L6137                      ; 61A2  90 93

L61A4:
        lda  D2535                      ; 61A4  AD 35 25
        sta  DEBUG_MODE                 ; 61A7  8D B0 0E
        lda  D2534                      ; 61AA  AD 34 25
        sta  X_TRACE_ACTIVE             ; 61AD  8D 32 25
        lda  #$00                       ; 61B0  A9 00
        sta  D2533                      ; 61B2  8D 33 25
        rts                             ; 61B5  60

L61B6:
        jsr  X_FETCH                    ; 61B6  20 C9 21
        lda  RW_IS                      ; 61B9  AD 93 1D
        cmp  VERB                       ; 61BC  C5 67
        beq  L61CF                      ; 61BE  F0 0F
        bcs  L61C4                      ; 61C0  B0 02
        bcc  L61C4                      ; 61C2  90 00

L61C4:
        lda  RW_OF                      ; 61C4  AD FE 1D
        cmp  VERB                       ; 61C7  C5 67
        beq  L6199                      ; 61C9  F0 CE
        bcs  L61D2                      ; 61CB  B0 05
        bcc  L61D2                      ; 61CD  90 03

L61CF:
        jsr  X_FETCH                    ; 61CF  20 C9 21

L61D2:
        lda  #$00                       ; 61D2  A9 00
        sta  D2D7D                      ; 61D4  8D 7D 2D
        jsr  X_OPERAND                  ; 61D7  20 5B 2F
        lda  #$01                       ; 61DA  A9 01
        cmp  D2D7D                      ; 61DC  CD 7D 2D
        beq  L621F                      ; 61DF  F0 3E
        bcs  L61E5                      ; 61E1  B0 02
        bcc  L61E5                      ; 61E3  90 00

L61E5:
        lda  #$35                       ; 61E5  A9 35
        cmp  OPD                        ; 61E7  CD 62 2D
        beq  L61F0                      ; 61EA  F0 04
        bcs  L621F                      ; 61EC  B0 31
        bcc  L621F                      ; 61EE  90 2F

L61F0:
        jsr  X_FETCH                    ; 61F0  20 C9 21
        jsr  X_OPERAND                  ; 61F3  20 5B 2F
        jsr  L57D1                      ; 61F6  20 D1 57
        ldy  #$00                       ; 61F9  A0 00

L61FB:
        lda  D2D6D,y                    ; 61FB  B9 6D 2D
        sta  OPD_A,y                    ; 61FE  99 55 2D
        iny                             ; 6201  C8
        cpy  #$06                       ; 6202  C0 06
        bne  L61FB                      ; 6204  D0 F5
        lda  D2D56                      ; 6206  AD 56 2D
        sta  PTR2                       ; 6209  85 FD
        lda  D2D57                      ; 620B  AD 57 2D
        sta  PTR2H                      ; 620E  85 FE
        ldy  #$00                       ; 6210  A0 00

L6212:
        lda  D19EA+1,y                  ; 6212  B9 EB 19
        sta  (PTR2),y                   ; 6215  91 FD
        iny                             ; 6217  C8
        cpy  #$01                       ; 6218  C0 01
        bne  L6212                      ; 621A  D0 F6
        jmp  L6137                      ; 621C  4C 37 61

L621F:
        ldy  #$00                       ; 621F  A0 00

L6221:
        lda  OPD,y                      ; 6221  B9 62 2D
        sta  OPD_A,y                    ; 6224  99 55 2D
        iny                             ; 6227  C8
        cpy  #$0B                       ; 6228  C0 0B
        bne  L6221                      ; 622A  D0 F5
        ldy  #$00                       ; 622C  A0 00

L622E:
        lda  D2D6D,y                    ; 622E  B9 6D 2D
        sta  OPD,y                      ; 6231  99 62 2D
        iny                             ; 6234  C8
        cpy  #$0B                       ; 6235  C0 0B
        bne  L622E                      ; 6237  D0 F5
        lda  #$01                       ; 6239  A9 01
        sta  D2ECA                      ; 623B  8D CA 2E
        jsr  X_MOVE_ONE                 ; 623E  20 AF 35
        jmp  L6137                      ; 6241  4C 37 61

; ----------------------------------------------------------------------
;  X_FILTER_NUMERIC (extension): FILTER-NUMERIC src TO dest [ON] ERROR
;  imperative.  Parse the text of src as a number (spaces skipped, digits,
;  the PH decimal-point character) into NUM_A and store it in dest; the
;  ERROR branch is taken (dest unchanged) when the text is not a valid
;  number or has more integer digits than dest.  [details inferred]
; ----------------------------------------------------------------------
X_FILTER_NUMERIC:
        jsr  X_FETCH                    ; 6244  20 C9 21
        jsr  X_OPERAND                  ; 6247  20 5B 2F
        ldy  #$00                       ; 624A  A0 00

L624C:
        lda  OPD,y                      ; 624C  B9 62 2D
        sta  OPD_A,y                    ; 624F  99 55 2D
        iny                             ; 6252  C8
        cpy  #$0B                       ; 6253  C0 0B
        bne  L624C                      ; 6255  D0 F5
        jsr  X_FETCH                    ; 6257  20 C9 21
        jsr  X_TRACE_TOKEN              ; 625A  20 9D 2C
        jsr  X_FETCH                    ; 625D  20 C9 21
        jsr  X_OPERAND                  ; 6260  20 5B 2F
        jsr  X_FETCH                    ; 6263  20 C9 21
        lda  RW_ON                      ; 6266  AD 0B 1E
        cmp  VERB                       ; 6269  C5 67
        beq  L6271                      ; 626B  F0 04
        bcs  L6277                      ; 626D  B0 08
        bcc  L6277                      ; 626F  90 06

L6271:
        jsr  X_TRACE_TOKEN              ; 6271  20 9D 2C
        jsr  X_FETCH                    ; 6274  20 C9 21

L6277:
        jsr  X_TRACE_TOKEN              ; 6277  20 9D 2C
        jsr  X_PARSE_NUMBER             ; 627A  20 8D 62
        lda  #$01                       ; 627D  A9 01
        cmp  RESULT                     ; 627F  C5 28
        beq  L6287                      ; 6281  F0 04
        bcs  L628A                      ; 6283  B0 05
        bcc  L628A                      ; 6285  90 03

L6287:
        jmp  X_TAKE_IMPERATIVE          ; 6287  4C 6E 48

L628A:
        jmp  X_SKIP_TO_SLOT             ; 628A  4C 7C 48

X_PARSE_NUMBER:
        lda  #<D2E08                    ; 628D  A9 08
        sta  PTR2                       ; 628F  85 FD
        lda  #>D2E08                    ; 6291  A9 2E
        sta  PTR2H                      ; 6293  85 FE
        lda  D2D56                      ; 6295  AD 56 2D
        sta  PTR1                       ; 6298  85 FB
        lda  D2D57                      ; 629A  AD 57 2D
        sta  PTR1H                      ; 629D  85 FC
        lda  D2D58                      ; 629F  AD 58 2D
        sta  D2E76                      ; 62A2  8D 76 2E
        lda  D2D59                      ; 62A5  AD 59 2D
        sta  D2E77                      ; 62A8  8D 77 2E
        lda  #$00                       ; 62AB  A9 00
        sta  D2EC8                      ; 62AD  8D C8 2E
        lda  #$00                       ; 62B0  A9 00
        sta  D2EC9                      ; 62B2  8D C9 2E
        ldy  #$00                       ; 62B5  A0 00
        lda  #$30                       ; 62B7  A9 30

L62B9:
        sta  NUM_A,y                    ; 62B9  99 7A 2E
        iny                             ; 62BC  C8
        cpy  #$26                       ; 62BD  C0 26
        bne  L62B9                      ; 62BF  D0 F8

L62C1:
        jsr  L641B                      ; 62C1  20 1B 64
        lda  #$00                       ; 62C4  A9 00
        cmp  RESULT                     ; 62C6  C5 28
        beq  L62D8                      ; 62C8  F0 0E
        bcs  L62CE                      ; 62CA  B0 02
        bcc  L62CE                      ; 62CC  90 00

L62CE:
        lda  #$01                       ; 62CE  A9 01
        cmp  RESULT                     ; 62D0  C5 28
        beq  L6312                      ; 62D2  F0 3E
        bcs  L62DB                      ; 62D4  B0 05
        bcc  L62DB                      ; 62D6  90 03

L62D8:
        jmp  L6410                      ; 62D8  4C 10 64

L62DB:
        lda  K_SPACE                    ; 62DB  AD 92 0F
        cmp  RESULT                     ; 62DE  C5 28
        beq  L62C1                      ; 62E0  F0 DF
        bcs  L62E6                      ; 62E2  B0 02
        bcc  L62E6                      ; 62E4  90 00

L62E6:
        lda  PH                         ; 62E6  AD 00 65
        cmp  RESULT                     ; 62E9  C5 28
        beq  L635C                      ; 62EB  F0 6F
        bcs  L62F1                      ; 62ED  B0 02
        bcc  L62F1                      ; 62EF  90 00

L62F1:
        inc  D2EC8                      ; 62F1  EE C8 2E
        ldy  #$00                       ; 62F4  A0 00

L62F6:
        lda  a:RESULT,y                 ; 62F6  B9 28 00
        sta  (PTR2),y                   ; 62F9  91 FD
        iny                             ; 62FB  C8
        cpy  #$01                       ; 62FC  C0 01
        bne  L62F6                      ; 62FE  D0 F6
        inc  PTR2                       ; 6300  E6 FD
        bne  L6306                      ; 6302  D0 02
        inc  PTR2H                      ; 6304  E6 FE

L6306:
        lda  D2D6A                      ; 6306  AD 6A 2D
        cmp  D2EC8                      ; 6309  CD C8 2E
        beq  L6315                      ; 630C  F0 07
        bcs  L6315                      ; 630E  B0 05
        bcc  L6312                      ; 6310  90 00

L6312:
        jmp  L6386                      ; 6312  4C 86 63

L6315:
        jsr  L641B                      ; 6315  20 1B 64
        lda  #$00                       ; 6318  A9 00
        cmp  RESULT                     ; 631A  C5 28
        beq  L6359                      ; 631C  F0 3B
        bcs  L6322                      ; 631E  B0 02
        bcc  L6322                      ; 6320  90 00

L6322:
        lda  #$01                       ; 6322  A9 01
        cmp  RESULT                     ; 6324  C5 28
        beq  L6312                      ; 6326  F0 EA
        bcs  L632C                      ; 6328  B0 02
        bcc  L632C                      ; 632A  90 00

L632C:
        lda  K_SPACE                    ; 632C  AD 92 0F
        cmp  RESULT                     ; 632F  C5 28
        beq  L6337                      ; 6331  F0 04
        bcs  L62E6                      ; 6333  B0 B1
        bcc  L62E6                      ; 6335  90 AF

L6337:
        jsr  L641B                      ; 6337  20 1B 64
        lda  #$00                       ; 633A  A9 00
        cmp  RESULT                     ; 633C  C5 28
        beq  L6359                      ; 633E  F0 19
        bcs  L6344                      ; 6340  B0 02
        bcc  L6344                      ; 6342  90 00

L6344:
        lda  #$01                       ; 6344  A9 01
        cmp  RESULT                     ; 6346  C5 28
        beq  L6312                      ; 6348  F0 C8
        bcs  L634E                      ; 634A  B0 02
        bcc  L634E                      ; 634C  90 00

L634E:
        lda  K_SPACE                    ; 634E  AD 92 0F
        cmp  RESULT                     ; 6351  C5 28
        beq  L6337                      ; 6353  F0 E2
        bcs  L6386                      ; 6355  B0 2F
        bcc  L6386                      ; 6357  90 2D

L6359:
        jmp  L63C2                      ; 6359  4C C2 63

L635C:
        lda  D2D6B                      ; 635C  AD 6B 2D
        cmp  #$00                       ; 635F  C9 00
        beq  L6386                      ; 6361  F0 23
        bcs  L6367                      ; 6363  B0 02
        bcc  L6367                      ; 6365  90 00

L6367:
        lda  #<D2E8C                    ; 6367  A9 8C
        sta  PTR2                       ; 6369  85 FD
        lda  #>D2E8C                    ; 636B  A9 2E
        sta  PTR2H                      ; 636D  85 FE

L636F:
        jsr  L641B                      ; 636F  20 1B 64
        lda  #$00                       ; 6372  A9 00
        cmp  RESULT                     ; 6374  C5 28
        beq  L6359                      ; 6376  F0 E1
        bcs  L637C                      ; 6378  B0 02
        bcc  L637C                      ; 637A  90 00

L637C:
        lda  #$01                       ; 637C  A9 01
        cmp  RESULT                     ; 637E  C5 28
        beq  L6386                      ; 6380  F0 04
        bcs  L638B                      ; 6382  B0 07
        bcc  L638B                      ; 6384  90 05

L6386:
        lda  #$01                       ; 6386  A9 01
        sta  RESULT                     ; 6388  85 28
        rts                             ; 638A  60

L638B:
        lda  K_SPACE                    ; 638B  AD 92 0F
        cmp  RESULT                     ; 638E  C5 28
        beq  L6337                      ; 6390  F0 A5
        bcs  L6396                      ; 6392  B0 02
        bcc  L6396                      ; 6394  90 00

L6396:
        lda  PH                         ; 6396  AD 00 65
        cmp  RESULT                     ; 6399  C5 28
        beq  L6386                      ; 639B  F0 E9
        bcs  L63A1                      ; 639D  B0 02
        bcc  L63A1                      ; 639F  90 00

L63A1:
        inc  D2EC9                      ; 63A1  EE C9 2E
        ldy  #$00                       ; 63A4  A0 00

L63A6:
        lda  a:RESULT,y                 ; 63A6  B9 28 00
        sta  (PTR2),y                   ; 63A9  91 FD
        iny                             ; 63AB  C8
        cpy  #$01                       ; 63AC  C0 01
        bne  L63A6                      ; 63AE  D0 F6
        inc  PTR2                       ; 63B0  E6 FD
        bne  L63B6                      ; 63B2  D0 02
        inc  PTR2H                      ; 63B4  E6 FE

L63B6:
        lda  D2D6B                      ; 63B6  AD 6B 2D
        cmp  D2EC9                      ; 63B9  CD C9 2E
        beq  L636F                      ; 63BC  F0 B1
        bcs  L636F                      ; 63BE  B0 AF
        bcc  L6386                      ; 63C0  90 C4

L63C2:
        lda  D2EC9                      ; 63C2  AD C9 2E
        sta  RESULT                     ; 63C5  85 28
        clc                             ; 63C7  18
        lda  D2EC8                      ; 63C8  AD C8 2E
        adc  RESULT                     ; 63CB  65 28
        sta  RESULT                     ; 63CD  85 28
        lda  #$00                       ; 63CF  A9 00
        cmp  RESULT                     ; 63D1  C5 28
        beq  L6386                      ; 63D3  F0 B1
        bcs  L63D9                      ; 63D5  B0 02
        bcc  L63D9                      ; 63D7  90 00

L63D9:
        lda  #$00                       ; 63D9  A9 00
        cmp  D2EC8                      ; 63DB  CD C8 2E
        beq  L6410                      ; 63DE  F0 30
        bcs  L63E4                      ; 63E0  B0 02
        bcc  L63E4                      ; 63E2  90 00

L63E4:
        lda  #<NUM_A                    ; 63E4  A9 7A
        sta  PTR2                       ; 63E6  85 FD
        lda  #>NUM_A                    ; 63E8  A9 2E
        sta  PTR2H                      ; 63EA  85 FE
        lda  #$12                       ; 63EC  A9 12
        sta  TMP2A                      ; 63EE  85 2A
        sec                             ; 63F0  38
        lda  TMP2A                      ; 63F1  A5 2A
        sbc  D2EC8                      ; 63F3  ED C8 2E
        sta  TMP2A                      ; 63F6  85 2A
        clc                             ; 63F8  18
        lda  TMP2A                      ; 63F9  A5 2A
        adc  PTR2                       ; 63FB  65 FD
        sta  PTR2                       ; 63FD  85 FD
        bcc  L6403                      ; 63FF  90 02
        inc  PTR2H                      ; 6401  E6 FE

L6403:
        ldy  #$00                       ; 6403  A0 00

L6405:
        lda  D2E08,y                    ; 6405  B9 08 2E
        sta  (PTR2),y                   ; 6408  91 FD
        iny                             ; 640A  C8
        cpy  D2EC8                      ; 640B  CC C8 2E
        bne  L6405                      ; 640E  D0 F5

L6410:
        jsr  X_STORE_NUM                ; 6410  20 D7 3B
        jsr  X_TRACE_VALUE              ; 6413  20 30 42
        lda  #$00                       ; 6416  A9 00
        sta  RESULT                     ; 6418  85 28
        rts                             ; 641A  60

L641B:
        lda  K_WORD_0+1                 ; 641B  AD 10 17
        cmp  D2E77                      ; 641E  CD 77 2E
        beq  L6427                      ; 6421  F0 04
        bcs  L6438                      ; 6423  B0 13
        bcc  L6438                      ; 6425  90 11

L6427:
        lda  K_WORD_0                   ; 6427  AD 0F 17
        cmp  D2E76                      ; 642A  CD 76 2E
        beq  L6433                      ; 642D  F0 04
        bcs  L6438                      ; 642F  B0 07
        bcc  L6438                      ; 6431  90 05

L6433:
        lda  #$00                       ; 6433  A9 00
        sta  RESULT                     ; 6435  85 28

L6437:
        rts                             ; 6437  60

L6438:
        lda  D2E76                      ; 6438  AD 76 2E
        bne  L6440                      ; 643B  D0 03
        dec  D2E77                      ; 643D  CE 77 2E

L6440:
        dec  D2E76                      ; 6440  CE 76 2E
        ldy  #$00                       ; 6443  A0 00

L6445:
        lda  (PTR1),y                   ; 6445  B1 FB
        sta  a:RESULT,y                 ; 6447  99 28 00
        iny                             ; 644A  C8
        cpy  #$01                       ; 644B  C0 01
        bne  L6445                      ; 644D  D0 F6
        inc  PTR1                       ; 644F  E6 FB
        bne  L6455                      ; 6451  D0 02
        inc  PTR1H                      ; 6453  E6 FC

L6455:
        lda  K_SPACE                    ; 6455  AD 92 0F
        cmp  RESULT                     ; 6458  C5 28
        beq  L6437                      ; 645A  F0 DB
        bcs  L6460                      ; 645C  B0 02
        bcc  L6460                      ; 645E  90 00

L6460:
        lda  PH                         ; 6460  AD 00 65
        cmp  RESULT                     ; 6463  C5 28
        beq  L6437                      ; 6465  F0 D0
        bcs  L646B                      ; 6467  B0 02
        bcc  L646B                      ; 6469  90 00

L646B:
        lda  #$30                       ; 646B  A9 30
        cmp  RESULT                     ; 646D  C5 28
        beq  L6437                      ; 646F  F0 C6
        bcs  L647F                      ; 6471  B0 0C
        bcc  L6475                      ; 6473  90 00

L6475:
        lda  #$39                       ; 6475  A9 39
        cmp  RESULT                     ; 6477  C5 28
        beq  L6437                      ; 6479  F0 BC
        bcs  L6437                      ; 647B  B0 BA
        bcc  L647F                      ; 647D  90 00

L647F:
        lda  #$01                       ; 647F  A9 01
        sta  RESULT                     ; 6481  85 28
        rts                             ; 6483  60

L6484:
        lda  #$01                       ; 6484  A9 01
        cmp  DEBUG_MODE                 ; 6486  CD B0 0E
        beq  L648E                      ; 6489  F0 03
        jmp  X_STMT_DONE                ; 648B  4C 1A 24

L648E:
        sec                             ; 648E  38
        lda  D259C                      ; 648F  AD 9C 25
        jmp  L271D                      ; 6492  4C 1D 27

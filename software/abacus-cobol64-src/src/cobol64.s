; ----------------------------------------------------------------------
; COBOL_64.prg
; load address $0803, length $18D5
; ----------------------------------------------------------------------

        .setcpu "6502"

CPU_PORT            = $01
RESULT              = $28
TMP29               = $29
TMP2A               = $2A
W62                 = $62
W63                 = $63
W64                 = $64
PTR1                = $FB
PTR1H               = $FC
PTR2                = $FD
PTR2H               = $FE
IMAIN               = $0302
OVL_ENTRY           = $20D8
ED_CRUNCH           = $20DF
ED_IMPORT           = $2171
ED_ENTRY            = $226C
ED_RESUME           = $228A
ED_SWAP_PROMPT      = $3CA1
PH                  = $6500
PH_STATUS           = $6503
PH_CODE_END         = $6504
PH_TAB_START        = $6506
PH_TAB_PTR          = $6508
PH_SRC_END          = $650C
PH_STATE            = $650E
IOINIT              = $FF84
SETMSG              = $FF90
READST              = $FFB7
SETLFS              = $FFBA
SETNAM              = $FFBD
OPEN                = $FFC0
CLOSE               = $FFC3
CHKIN               = $FFC6
CHKOUT              = $FFC9
CLRCHN              = $FFCC
CHRIN               = $FFCF
CHROUT              = $FFD2
LOAD                = $FFD5
SAVE                = $FFD8
GETIN               = $FFE4
CLALL               = $FFE7
PLOT                = $FFF0

; build setting: override with ca65 -D TABLE_TOP=...
.ifndef TABLE_TOP
TABLE_TOP           = $CFFF
.endif

        .segment "LOADADDR"
        .word $0803
        .segment "CODE"
        .org $0803


; ======================================================================
;  COBOL 64  v2.5   (C)1984 K.A. Alexander / Abacus Software
;  Resident module: loaded at $0803 (LOAD"COBOL 64",8,1 : SYS 2051)
;
;  Memory map
;    $0803-$20D7  this module (menu, I/O layer, overlay loader, helpers)
;    $20D8-$64xx  overlay area: COEDIT | COSYN | COSYNP | CORD
;    $6500-...    compiled program: header + code     (saved as C1<name>)
;    ...-$CFFF    program tables, built downward       (saved as C2<name>)
;
;  Conventions used throughout (this code is itself compiler-generated):
;    PTR1 ($FB/$FC), PTR2 ($FD/$FE)  pointer arguments
;    RESULT ($28)                    0 = success, non-zero = failure
;    X/Y = lo/hi of a 12-byte FCB    for all IO_xxx calls; C=1 on error
;    "lda #n / cmp v / beq a / bcs b / bcc c" is the generated form of
;    a three-way IF; many bcs/bcc pairs therefore branch to the same place.
; ======================================================================
COLD_START:
        jmp  MAIN_INIT                  ; 0803  4C 47 17  entry point (SYS 2051)
        .byte $EA                       ; 0806

; Leave to BASIC through the BASIC main-loop vector (IMAIN at $0302).
EXIT_TO_BASIC:
        jmp  (IMAIN)                    ; 0807  6C 02 03

; ----------------------------------------------------------------------
;  BCD_TO_BIN: convert a 6-digit packed BCD number to 16-bit binary.
;    in : (PTR1) -> 3 bytes packed BCD, most significant first
;    out: PTR2 ($FD lo / $FE hi) = binary value (0..65535)
;  Successive subtraction of BCD powers of two (32768 .. 1) from a copy in
;  $62-$64, setting one result bit for each subtraction that fits.
;  PORT: pure 6502 (uses SED/CLD) - no change needed.
; ----------------------------------------------------------------------
BCD_TO_BIN:
        ldy  #$00                       ; 080A  A0 00

L080C:
        lda  (PTR1),y                   ; 080C  B1 FB
        sta  a:W62,y                    ; 080E  99 62 00
        iny                             ; 0811  C8
        cpy  #$03                       ; 0812  C0 03
        bne  L080C                      ; 0814  D0 F6
        lda  #$00                       ; 0816  A9 00
        sta  PTR2                       ; 0818  85 FD
        sta  PTR2H                      ; 081A  85 FE
        ldy  #$00                       ; 081C  A0 00

L081E:
        lda  D090A,y                    ; 081E  B9 0A 09
        cmp  a:W62,y                    ; 0821  D9 62 00
        beq  L082A                      ; 0824  F0 04
        bcs  L083B                      ; 0826  B0 13
        bcc  L0831                      ; 0828  90 07

L082A:
        iny                             ; 082A  C8
        cpy  #$03                       ; 082B  C0 03
        bne  L081E                      ; 082D  D0 EF
        beq  L0834                      ; 082F  F0 03

L0831:
        jmp  L0911                      ; 0831  4C 11 09

L0834:
        lda  #$01                       ; 0834  A9 01
        ora  PTR2H                      ; 0836  05 FE
        sta  PTR2H                      ; 0838  85 FE
        rts                             ; 083A  60

L083B:
        ldy  #$00                       ; 083B  A0 00

L083D:
        lda  D090D,y                    ; 083D  B9 0D 09
        cmp  a:W63,y                    ; 0840  D9 63 00
        beq  L0849                      ; 0843  F0 04
        bcs  L0868                      ; 0845  B0 21
        bcc  L0855                      ; 0847  90 0C

L0849:
        iny                             ; 0849  C8
        cpy  #$02                       ; 084A  C0 02
        bne  L083D                      ; 084C  D0 EF
        beq  L0850                      ; 084E  F0 00

L0850:
        lda  #$80                       ; 0850  A9 80
        sta  PTR2                       ; 0852  85 FD
        rts                             ; 0854  60

L0855:
        sed                             ; 0855  F8
        sec                             ; 0856  38
        lda  W64                        ; 0857  A5 64
        sbc  #$28                       ; 0859  E9 28
        sta  W64                        ; 085B  85 64
        lda  W63                        ; 085D  A5 63
        sbc  #$01                       ; 085F  E9 01
        sta  W63                        ; 0861  85 63
        cld                             ; 0863  D8
        lda  #$80                       ; 0864  A9 80
        sta  PTR2                       ; 0866  85 FD

L0868:
        ldy  #$00                       ; 0868  A0 00

L086A:
        lda  D090F,y                    ; 086A  B9 0F 09
        cmp  a:W63,y                    ; 086D  D9 63 00
        beq  L0876                      ; 0870  F0 04
        bcs  L0899                      ; 0872  B0 25
        bcc  L0884                      ; 0874  90 0E

L0876:
        iny                             ; 0876  C8
        cpy  #$02                       ; 0877  C0 02
        bne  L086A                      ; 0879  D0 EF
        beq  L087D                      ; 087B  F0 00

L087D:
        lda  #$40                       ; 087D  A9 40
        ora  PTR2                       ; 087F  05 FD
        sta  PTR2                       ; 0881  85 FD
        rts                             ; 0883  60

L0884:
        sed                             ; 0884  F8
        sec                             ; 0885  38
        lda  W64                        ; 0886  A5 64
        sbc  #$64                       ; 0888  E9 64
        sta  W64                        ; 088A  85 64
        lda  W63                        ; 088C  A5 63
        sbc  #$00                       ; 088E  E9 00
        sta  W63                        ; 0890  85 63
        cld                             ; 0892  D8
        lda  #$40                       ; 0893  A9 40
        ora  PTR2                       ; 0895  05 FD
        sta  PTR2                       ; 0897  85 FD

L0899:
        lda  #$32                       ; 0899  A9 32
        cmp  W64                        ; 089B  C5 64
        beq  L08A3                      ; 089D  F0 04
        bcs  L08B9                      ; 089F  B0 18
        bcc  L08AA                      ; 08A1  90 07

L08A3:
        lda  #$20                       ; 08A3  A9 20
        ora  PTR2                       ; 08A5  05 FD
        sta  PTR2                       ; 08A7  85 FD
        rts                             ; 08A9  60

L08AA:
        sed                             ; 08AA  F8
        sec                             ; 08AB  38
        lda  W64                        ; 08AC  A5 64
        sbc  #$32                       ; 08AE  E9 32
        sta  W64                        ; 08B0  85 64
        cld                             ; 08B2  D8
        lda  #$20                       ; 08B3  A9 20
        ora  PTR2                       ; 08B5  05 FD
        sta  PTR2                       ; 08B7  85 FD

L08B9:
        lda  #$16                       ; 08B9  A9 16
        cmp  W64                        ; 08BB  C5 64
        beq  L08C3                      ; 08BD  F0 04
        bcs  L08D9                      ; 08BF  B0 18
        bcc  L08CA                      ; 08C1  90 07

L08C3:
        lda  #$10                       ; 08C3  A9 10
        ora  PTR2                       ; 08C5  05 FD
        sta  PTR2                       ; 08C7  85 FD
        rts                             ; 08C9  60

L08CA:
        sed                             ; 08CA  F8
        sec                             ; 08CB  38
        lda  W64                        ; 08CC  A5 64
        sbc  #$16                       ; 08CE  E9 16
        sta  W64                        ; 08D0  85 64
        cld                             ; 08D2  D8
        lda  #$10                       ; 08D3  A9 10
        ora  PTR2                       ; 08D5  05 FD
        sta  PTR2                       ; 08D7  85 FD

L08D9:
        lda  #$08                       ; 08D9  A9 08
        cmp  W64                        ; 08DB  C5 64
        beq  L08F2                      ; 08DD  F0 13
        bcs  L08F2                      ; 08DF  B0 11
        bcc  L08E3                      ; 08E1  90 00

L08E3:
        sed                             ; 08E3  F8
        sec                             ; 08E4  38
        lda  W64                        ; 08E5  A5 64
        sbc  #$08                       ; 08E7  E9 08
        sta  W64                        ; 08E9  85 64
        cld                             ; 08EB  D8
        lda  #$08                       ; 08EC  A9 08
        ora  PTR2                       ; 08EE  05 FD
        sta  PTR2                       ; 08F0  85 FD

L08F2:
        lda  W64                        ; 08F2  A5 64
        ora  PTR2                       ; 08F4  05 FD
        sta  PTR2                       ; 08F6  85 FD
        rts                             ; 08F8  60

; BCD powers of two: 032768,016384,008192 (3 bytes) then 4096..64 (2 bytes)
BCD_POW2_TAB:
        .byte $03,$27,$68               ; 08F9
D08FC:
        .byte $01,$63,$84               ; 08FC
D08FF:
        .byte $00,$81,$92               ; 08FF
D0902:
        .byte $40,$96                   ; 0902
D0904:
        .byte $20,$48                   ; 0904
D0906:
        .byte $10,$24                   ; 0906
D0908:
        .byte $05,$12                   ; 0908
D090A:
        .byte $00                       ; 090A
D090B:
        .byte $02,$56                   ; 090B
D090D:
        .byte $01,$28                   ; 090D
D090F:
        .byte $00,$64                   ; 090F

L0911:
        ldy  #$00                       ; 0911  A0 00

L0913:
        lda  BCD_POW2_TAB,y             ; 0913  B9 F9 08
        cmp  a:W62,y                    ; 0916  D9 62 00
        beq  L091F                      ; 0919  F0 04
        bcs  L0944                      ; 091B  B0 27
        bcc  L092B                      ; 091D  90 0C

L091F:
        iny                             ; 091F  C8
        cpy  #$03                       ; 0920  C0 03
        bne  L0913                      ; 0922  D0 EF
        beq  L0926                      ; 0924  F0 00

L0926:
        lda  #$80                       ; 0926  A9 80
        sta  PTR2H                      ; 0928  85 FE
        rts                             ; 092A  60

L092B:
        sed                             ; 092B  F8
        sec                             ; 092C  38
        lda  W64                        ; 092D  A5 64
        sbc  #$68                       ; 092F  E9 68
        sta  W64                        ; 0931  85 64
        lda  W63                        ; 0933  A5 63
        sbc  #$27                       ; 0935  E9 27
        sta  W63                        ; 0937  85 63
        lda  W62                        ; 0939  A5 62
        sbc  #$03                       ; 093B  E9 03
        sta  W62                        ; 093D  85 62
        cld                             ; 093F  D8
        lda  #$80                       ; 0940  A9 80
        sta  PTR2H                      ; 0942  85 FE

L0944:
        ldy  #$00                       ; 0944  A0 00

L0946:
        lda  D08FC,y                    ; 0946  B9 FC 08
        cmp  a:W62,y                    ; 0949  D9 62 00
        beq  L0952                      ; 094C  F0 04
        bcs  L097B                      ; 094E  B0 2B
        bcc  L0960                      ; 0950  90 0E

L0952:
        iny                             ; 0952  C8
        cpy  #$03                       ; 0953  C0 03
        bne  L0946                      ; 0955  D0 EF
        beq  L0959                      ; 0957  F0 00

L0959:
        lda  #$40                       ; 0959  A9 40
        ora  PTR2H                      ; 095B  05 FE
        sta  PTR2H                      ; 095D  85 FE
        rts                             ; 095F  60

L0960:
        sed                             ; 0960  F8
        sec                             ; 0961  38
        lda  W64                        ; 0962  A5 64
        sbc  #$84                       ; 0964  E9 84
        sta  W64                        ; 0966  85 64
        lda  W63                        ; 0968  A5 63
        sbc  #$63                       ; 096A  E9 63
        sta  W63                        ; 096C  85 63
        lda  W62                        ; 096E  A5 62
        sbc  #$01                       ; 0970  E9 01
        sta  W62                        ; 0972  85 62
        cld                             ; 0974  D8
        lda  #$40                       ; 0975  A9 40
        ora  PTR2H                      ; 0977  05 FE
        sta  PTR2H                      ; 0979  85 FE

L097B:
        ldy  #$00                       ; 097B  A0 00

L097D:
        lda  D08FF,y                    ; 097D  B9 FF 08
        cmp  a:W62,y                    ; 0980  D9 62 00
        beq  L0989                      ; 0983  F0 04
        bcs  L09B2                      ; 0985  B0 2B
        bcc  L0997                      ; 0987  90 0E

L0989:
        iny                             ; 0989  C8
        cpy  #$03                       ; 098A  C0 03
        bne  L097D                      ; 098C  D0 EF
        beq  L0990                      ; 098E  F0 00

L0990:
        lda  #$20                       ; 0990  A9 20
        ora  PTR2H                      ; 0992  05 FE
        sta  PTR2H                      ; 0994  85 FE
        rts                             ; 0996  60

L0997:
        sed                             ; 0997  F8
        sec                             ; 0998  38
        lda  W64                        ; 0999  A5 64
        sbc  #$92                       ; 099B  E9 92
        sta  W64                        ; 099D  85 64
        lda  W63                        ; 099F  A5 63
        sbc  #$81                       ; 09A1  E9 81
        sta  W63                        ; 09A3  85 63
        lda  W62                        ; 09A5  A5 62
        sbc  #$00                       ; 09A7  E9 00
        sta  W62                        ; 09A9  85 62
        cld                             ; 09AB  D8
        lda  #$20                       ; 09AC  A9 20
        ora  PTR2H                      ; 09AE  05 FE
        sta  PTR2H                      ; 09B0  85 FE

L09B2:
        ldy  #$00                       ; 09B2  A0 00

L09B4:
        lda  D0902,y                    ; 09B4  B9 02 09
        cmp  a:W63,y                    ; 09B7  D9 63 00
        beq  L09C0                      ; 09BA  F0 04
        bcs  L09E3                      ; 09BC  B0 25
        bcc  L09CE                      ; 09BE  90 0E

L09C0:
        iny                             ; 09C0  C8
        cpy  #$02                       ; 09C1  C0 02
        bne  L09B4                      ; 09C3  D0 EF
        beq  L09C7                      ; 09C5  F0 00

L09C7:
        lda  #$10                       ; 09C7  A9 10
        ora  PTR2H                      ; 09C9  05 FE
        sta  PTR2H                      ; 09CB  85 FE
        rts                             ; 09CD  60

L09CE:
        sed                             ; 09CE  F8
        sec                             ; 09CF  38
        lda  W64                        ; 09D0  A5 64
        sbc  #$96                       ; 09D2  E9 96
        sta  W64                        ; 09D4  85 64
        lda  W63                        ; 09D6  A5 63
        sbc  #$40                       ; 09D8  E9 40
        sta  W63                        ; 09DA  85 63
        cld                             ; 09DC  D8
        lda  #$10                       ; 09DD  A9 10
        ora  PTR2H                      ; 09DF  05 FE
        sta  PTR2H                      ; 09E1  85 FE

L09E3:
        ldy  #$00                       ; 09E3  A0 00

L09E5:
        lda  D0904,y                    ; 09E5  B9 04 09
        cmp  a:W63,y                    ; 09E8  D9 63 00
        beq  L09F1                      ; 09EB  F0 04
        bcs  L0A14                      ; 09ED  B0 25
        bcc  L09FF                      ; 09EF  90 0E

L09F1:
        iny                             ; 09F1  C8
        cpy  #$02                       ; 09F2  C0 02
        bne  L09E5                      ; 09F4  D0 EF
        beq  L09F8                      ; 09F6  F0 00

L09F8:
        lda  #$08                       ; 09F8  A9 08
        ora  PTR2H                      ; 09FA  05 FE
        sta  PTR2H                      ; 09FC  85 FE
        rts                             ; 09FE  60

L09FF:
        sed                             ; 09FF  F8
        sec                             ; 0A00  38
        lda  W64                        ; 0A01  A5 64
        sbc  #$48                       ; 0A03  E9 48
        sta  W64                        ; 0A05  85 64
        lda  W63                        ; 0A07  A5 63
        sbc  #$20                       ; 0A09  E9 20
        sta  W63                        ; 0A0B  85 63
        cld                             ; 0A0D  D8
        lda  #$08                       ; 0A0E  A9 08
        ora  PTR2H                      ; 0A10  05 FE
        sta  PTR2H                      ; 0A12  85 FE

L0A14:
        ldy  #$00                       ; 0A14  A0 00

L0A16:
        lda  D0906,y                    ; 0A16  B9 06 09
        cmp  a:W63,y                    ; 0A19  D9 63 00
        beq  L0A22                      ; 0A1C  F0 04
        bcs  L0A45                      ; 0A1E  B0 25
        bcc  L0A30                      ; 0A20  90 0E

L0A22:
        iny                             ; 0A22  C8
        cpy  #$02                       ; 0A23  C0 02
        bne  L0A16                      ; 0A25  D0 EF
        beq  L0A29                      ; 0A27  F0 00

L0A29:
        lda  #$04                       ; 0A29  A9 04
        ora  PTR2H                      ; 0A2B  05 FE
        sta  PTR2H                      ; 0A2D  85 FE
        rts                             ; 0A2F  60

L0A30:
        sed                             ; 0A30  F8
        sec                             ; 0A31  38
        lda  W64                        ; 0A32  A5 64
        sbc  #$24                       ; 0A34  E9 24
        sta  W64                        ; 0A36  85 64
        lda  W63                        ; 0A38  A5 63
        sbc  #$10                       ; 0A3A  E9 10
        sta  W63                        ; 0A3C  85 63
        cld                             ; 0A3E  D8
        lda  #$04                       ; 0A3F  A9 04
        ora  PTR2H                      ; 0A41  05 FE
        sta  PTR2H                      ; 0A43  85 FE

L0A45:
        ldy  #$00                       ; 0A45  A0 00

L0A47:
        lda  D0908,y                    ; 0A47  B9 08 09
        cmp  a:W63,y                    ; 0A4A  D9 63 00
        beq  L0A53                      ; 0A4D  F0 04
        bcs  L0A76                      ; 0A4F  B0 25
        bcc  L0A61                      ; 0A51  90 0E

L0A53:
        iny                             ; 0A53  C8
        cpy  #$02                       ; 0A54  C0 02
        bne  L0A47                      ; 0A56  D0 EF
        beq  L0A5A                      ; 0A58  F0 00

L0A5A:
        lda  #$02                       ; 0A5A  A9 02
        ora  PTR2H                      ; 0A5C  05 FE
        sta  PTR2H                      ; 0A5E  85 FE
        rts                             ; 0A60  60

L0A61:
        sed                             ; 0A61  F8
        sec                             ; 0A62  38
        lda  W64                        ; 0A63  A5 64
        sbc  #$12                       ; 0A65  E9 12
        sta  W64                        ; 0A67  85 64
        lda  W63                        ; 0A69  A5 63
        sbc  #$05                       ; 0A6B  E9 05
        sta  W63                        ; 0A6D  85 63
        cld                             ; 0A6F  D8
        lda  #$02                       ; 0A70  A9 02
        ora  PTR2H                      ; 0A72  05 FE
        sta  PTR2H                      ; 0A74  85 FE

L0A76:
        ldy  #$00                       ; 0A76  A0 00

L0A78:
        lda  D090B,y                    ; 0A78  B9 0B 09
        cmp  a:W63,y                    ; 0A7B  D9 63 00
        beq  L0A84                      ; 0A7E  F0 04
        bcs  L0AA3                      ; 0A80  B0 21
        bcc  L0A8E                      ; 0A82  90 0A

L0A84:
        iny                             ; 0A84  C8
        cpy  #$02                       ; 0A85  C0 02
        bne  L0A78                      ; 0A87  D0 EF
        beq  L0A8B                      ; 0A89  F0 00

L0A8B:
        jmp  L0834                      ; 0A8B  4C 34 08

L0A8E:
        sed                             ; 0A8E  F8
        sec                             ; 0A8F  38
        lda  W64                        ; 0A90  A5 64
        sbc  #$56                       ; 0A92  E9 56
        sta  W64                        ; 0A94  85 64
        lda  W63                        ; 0A96  A5 63
        sbc  #$02                       ; 0A98  E9 02
        sta  W63                        ; 0A9A  85 63
        cld                             ; 0A9C  D8
        lda  #$01                       ; 0A9D  A9 01
        ora  PTR2H                      ; 0A9F  05 FE
        sta  PTR2H                      ; 0AA1  85 FE

L0AA3:
        jmp  L083B                      ; 0AA3  4C 3B 08

; ----------------------------------------------------------------------
;  MUL16: PTR2 = PTR1 * PTR2 (16-bit, by repeated addition of the larger
;  operand, looping on the smaller one). Result also in $62/$63.
; ----------------------------------------------------------------------
MUL16:
        lda  #$00                       ; 0AA6  A9 00
        sta  W62                        ; 0AA8  85 62
        sta  W63                        ; 0AAA  85 63
        lda  W63                        ; 0AAC  A5 63
        cmp  PTR1H                      ; 0AAE  C5 FC
        beq  L0AB6                      ; 0AB0  F0 04
        bcs  L0AC0                      ; 0AB2  B0 0C
        bcc  L0AC0                      ; 0AB4  90 0A

L0AB6:
        lda  W62                        ; 0AB6  A5 62
        cmp  PTR1                       ; 0AB8  C5 FB
        beq  L0B05                      ; 0ABA  F0 49
        bcs  L0AC0                      ; 0ABC  B0 02
        bcc  L0AC0                      ; 0ABE  90 00

L0AC0:
        lda  W63                        ; 0AC0  A5 63
        cmp  PTR2H                      ; 0AC2  C5 FE
        beq  L0ACA                      ; 0AC4  F0 04
        bcs  L0AD4                      ; 0AC6  B0 0C
        bcc  L0AD4                      ; 0AC8  90 0A

L0ACA:
        lda  W62                        ; 0ACA  A5 62
        cmp  PTR2                       ; 0ACC  C5 FD
        beq  L0B05                      ; 0ACE  F0 35
        bcs  L0AD4                      ; 0AD0  B0 02
        bcc  L0AD4                      ; 0AD2  90 00

L0AD4:
        lda  PTR1H                      ; 0AD4  A5 FC
        cmp  PTR2H                      ; 0AD6  C5 FE
        beq  L0ADE                      ; 0AD8  F0 04
        bcs  L0AE8                      ; 0ADA  B0 0C
        bcc  L0B0E                      ; 0ADC  90 30

L0ADE:
        lda  PTR1                       ; 0ADE  A5 FB
        cmp  PTR2                       ; 0AE0  C5 FD
        beq  L0AE8                      ; 0AE2  F0 04
        bcs  L0AE8                      ; 0AE4  B0 02
        bcc  L0B0E                      ; 0AE6  90 26

L0AE8:
        clc                             ; 0AE8  18
        lda  PTR1                       ; 0AE9  A5 FB
        adc  W62                        ; 0AEB  65 62
        sta  W62                        ; 0AED  85 62
        lda  PTR1H                      ; 0AEF  A5 FC
        adc  W63                        ; 0AF1  65 63
        sta  W63                        ; 0AF3  85 63
        lda  PTR2                       ; 0AF5  A5 FD
        bne  L0AFB                      ; 0AF7  D0 02
        dec  PTR2H                      ; 0AF9  C6 FE

L0AFB:
        dec  PTR2                       ; 0AFB  C6 FD
        lda  PTR2                       ; 0AFD  A5 FD
        bne  L0AE8                      ; 0AFF  D0 E7
        lda  PTR2H                      ; 0B01  A5 FE
        bne  L0AE8                      ; 0B03  D0 E3

L0B05:
        lda  W62                        ; 0B05  A5 62
        sta  PTR2                       ; 0B07  85 FD
        lda  W63                        ; 0B09  A5 63
        sta  PTR2H                      ; 0B0B  85 FE
        rts                             ; 0B0D  60

L0B0E:
        clc                             ; 0B0E  18
        lda  PTR2                       ; 0B0F  A5 FD
        adc  W62                        ; 0B11  65 62
        sta  W62                        ; 0B13  85 62
        lda  PTR2H                      ; 0B15  A5 FE
        adc  W63                        ; 0B17  65 63
        sta  W63                        ; 0B19  85 63
        lda  PTR1                       ; 0B1B  A5 FB
        bne  L0B21                      ; 0B1D  D0 02
        dec  PTR1H                      ; 0B1F  C6 FC

L0B21:
        dec  PTR1                       ; 0B21  C6 FB
        lda  PTR1                       ; 0B23  A5 FB
        bne  L0B0E                      ; 0B25  D0 E7
        lda  PTR1H                      ; 0B27  A5 FC
        bne  L0B0E                      ; 0B29  D0 E3
        lda  W62                        ; 0B2B  A5 62
        sta  PTR2                       ; 0B2D  85 FD
        lda  W63                        ; 0B2F  A5 63
        sta  PTR2H                      ; 0B31  85 FE
        rts                             ; 0B33  60
        .byte $EA                       ; 0B34

; ----------------------------------------------------------------------
;  IOB: working copy of the FCB being processed (filled by IO_SETUP).
;  FCB layout (12 bytes) - used by every caller of the IO_xxx layer:
;    +0  device type 0=keyboard 3=screen 4=printer 8=disk
;    +1  logical file number (KERNAL LFN)
;    +2  buffer address (lo/hi)
;    +4  byte count (lo/hi) - transfer stops at 0, or at CR for non-disk
;    +6  pointer to file name, terminated by a '"' character
;    +8  relative-file record number (lo/hi)
;    +10 mode: 'L' ($4C) = relative (REL) file, needs DOS_POSITION
;    +11 drive number 8..11 (disk files use the LFN as secondary address)
; ----------------------------------------------------------------------
IOB:
        .byte $00                       ; 0B35
IOB_LFN:
        .byte $00                       ; 0B36
IOB_BUF:
        .byte $00                       ; 0B37
IOB_BUF_HI:
        .byte $00                       ; 0B38
IOB_LEN:
        .byte $00                       ; 0B39
IOB_LEN_HI:
        .byte $00                       ; 0B3A
IOB_NAME:
        .byte $00                       ; 0B3B
IOB_NAME_HI:
        .byte $00                       ; 0B3C
IOB_REC:
        .byte $00                       ; 0B3D
IOB_REC_HI:
        .byte $00                       ; 0B3E
IOB_MODE:
        .byte $C0                       ; 0B3F
IOB_DRIVE:
        .byte $FF                       ; 0B40
IO_INITED:
        .byte $00                       ; 0B41

; DOS error codes >= "20" are treated as errors
DOS_ERR_LIMIT:
        .byte $32,$30                   ; 0B42

; Error context saved by IO_ERROR: A, failing step (X), READST
IO_ERR_A:
        .byte $A2                       ; 0B44
IO_ERR_WHERE:
        .byte $08                       ; 0B45
IO_ERR_ST:
        .byte $20                       ; 0B46

; Text read back from the 1541 command channel (e.g. '62,FILE NOT FOUND')
DOS_STATUS_TXT:
        .byte $BA,$FF,$A0,$08,$A2,$3A,$AD,$4A,$08,$20,$BD,$FF,$20,$C0,$FF,$20; 0B47
        .byte $FE,$27,$A9,$80,$8D,$7F,$08,$60,$AD,$73,$08,$10,$08,$AD,$11,$D0; 0B57
        .byte $29,$EF,$8D,$11,$D0,$60,$AD,$11,$D0,$09,$10,$8D,$11,$D0,$60,$20; 0B67
        .byte $CC,$FF,$AD,$38,$08,$D0,$03,$4C,$F9,$0B,$A9,$08,$AA,$A8,$20,$BA; 0B77
        .byte $FF,$A0,$23,$A2,$DD,$A9   ; 0B87

; PRINT_LINE then switch the BASIC ROM out (6510 port bit 0) so that the
; compiled program area can extend under $A000-$BFFF.
; PORT: drop the bank switch - DOS/65 TPA is flat RAM.
PRINT_LINE_RAM:
        jsr  PRINT_LINE                 ; 0B8D  20 0B 1B
        lda  CPU_PORT                   ; 0B90  A5 01  6510 port: BASIC ROM off
        and  #$FE                       ; 0B92  29 FE
        sta  CPU_PORT                   ; 0B94  85 01
        rts                             ; 0B96  60

; "I/O" - sent when opening a drive command channel (DOS reads it as I = initialize)
DOS_INIT_CMD:
        .byte $49,$2F,$4F               ; 0B97

; One flag per drive 8..11: command channel already open
CMDCH_OPEN:
        .byte $A2,$08,$8E,$39           ; 0B9A

; ----------------------------------------------------------------------
;  IO_SETUP: copy the FCB at X/Y into IOB, make sure the KERNAL I/O
;  system has been initialised once, and that drive 8's command channel
;  (LFN 16, SA 15) is open.
;  PORT: everything below this point down to DOS_POSITION is the
;        Commodore-specific layer. Re-implement IO_OPEN/READ/WRITE/CLOSE/
;        GETKEY with the same FCB interface on top of DOS/65 PEM calls and
;        the overlays will not need to change.
; ----------------------------------------------------------------------
IO_SETUP:
        stx  W62                        ; 0B9E  86 62  PTR to caller FCB
        sty  W63                        ; 0BA0  84 63
        ldy  #$00                       ; 0BA2  A0 00

L0BA4:
        lda  (W62),y                    ; 0BA4  B1 62
        sta  IOB,y                      ; 0BA6  99 35 0B
        iny                             ; 0BA9  C8
        cpy  #$0C                       ; 0BAA  C0 0C
        bne  L0BA4                      ; 0BAC  D0 F6
        jsr  IO_INIT_ONCE               ; 0BAE  20 EA 0C
        ldx  #$08                       ; 0BB1  A2 08
        jsr  OPEN_CMDCH                 ; 0BB3  20 CE 0D
        rts                             ; 0BB6  60
        .byte $03,$D0,$F8,$60           ; 0BB7

; ----------------------------------------------------------------------
;  IO_OPEN (X/Y = FCB): SETNAM/SETLFS/OPEN.  Disk files use the name at
;  FCB+6 (scanned up to the closing '"'); other devices open without a
;  name. C=1 on failure (see IO_ERROR).
; ----------------------------------------------------------------------
IO_OPEN:
        jsr  IO_SETUP                   ; 0BBB  20 9E 0B
        nop                             ; 0BBE  EA
        nop                             ; 0BBF  EA
        nop                             ; 0BC0  EA
        lda  #$08                       ; 0BC1  A9 08
        cmp  IOB                        ; 0BC3  CD 35 0B
        beq  IO_OPEN_DISK               ; 0BC6  F0 04
        bcs  IO_OPEN_NODISK             ; 0BC8  B0 2A
        bcc  IO_OPEN_DISK               ; 0BCA  90 00

IO_OPEN_DISK:
        jsr  OPEN_CMDCH_SA              ; 0BCC  20 CB 0D
        lda  IOB_NAME                   ; 0BCF  AD 3B 0B
        sta  W62                        ; 0BD2  85 62
        lda  IOB_NAME_HI                ; 0BD4  AD 3C 0B
        sta  W63                        ; 0BD7  85 63
        ldy  #$00                       ; 0BD9  A0 00

IO_OPEN_NAMELEN:
        lda  (W62),y                    ; 0BDB  B1 62
        iny                             ; 0BDD  C8
        cmp  #$22                       ; 0BDE  C9 22
        bne  IO_OPEN_NAMELEN            ; 0BE0  D0 F9
        tya                             ; 0BE2  98
        ldx  W62                        ; 0BE3  A6 62
        ldy  W63                        ; 0BE5  A4 63
        jsr  SETNAM                     ; 0BE7  20 BD FF
        lda  IOB_LFN                    ; 0BEA  AD 36 0B
        ldx  IOB_DRIVE                  ; 0BED  AE 40 0B
        tay                             ; 0BF0  A8
        jmp  IO_OPEN_DO                 ; 0BF1  4C 01 0C

IO_OPEN_NODISK:
        lda  #$00                       ; 0BF4  A9 00
        jsr  SETNAM                     ; 0BF6  20 BD FF
        lda  IOB_LFN                    ; 0BF9  AD 36 0B
        ldx  IOB                        ; 0BFC  AE 35 0B
        ldy  #$00                       ; 0BFF  A0 00

IO_OPEN_DO:
        nop                             ; 0C01  EA
        jsr  SETLFS                     ; 0C02  20 BA FF
        jsr  OPEN                       ; 0C05  20 C0 FF
        ldx  #$01                       ; 0C08  A2 01
        bcs  L0C0F                      ; 0C0A  B0 03
        jmp  IO_DONE                    ; 0C0C  4C 40 0D

L0C0F:
        jmp  IO_ERROR                   ; 0C0F  4C B3 0C

; ----------------------------------------------------------------------
;  IO_READ (X/Y = FCB): read into the FCB buffer until the count runs out
;  (disk) or a CR is read (keyboard/screen).  REL files are positioned to
;  the FCB record number first.  EOF (READST<>0) -> IO_ERROR with X=6.
; ----------------------------------------------------------------------
IO_READ:
        jsr  IO_SETUP                   ; 0C12  20 9E 0B
        lda  #$4C                       ; 0C15  A9 4C
        cmp  IOB_MODE                   ; 0C17  CD 3F 0B
        beq  IO_READ_REL                ; 0C1A  F0 44
        bcs  IO_READ_SEQ                ; 0C1C  B0 02
        bcc  IO_READ_SEQ                ; 0C1E  90 00

IO_READ_SEQ:
        ldx  IOB_LFN                    ; 0C20  AE 36 0B
        jsr  CHKIN                      ; 0C23  20 C6 FF
        lda  IOB_BUF                    ; 0C26  AD 37 0B
        sta  W62                        ; 0C29  85 62
        lda  IOB_BUF_HI                 ; 0C2B  AD 38 0B
        sta  W63                        ; 0C2E  85 63

IO_READ_LOOP:
        lda  #$4C                       ; 0C30  A9 4C
        cmp  IOB_MODE                   ; 0C32  CD 3F 0B
        beq  IO_READ_CHAR               ; 0C35  F0 09
        bcs  L0C3B                      ; 0C37  B0 02
        bcc  L0C3B                      ; 0C39  90 00

L0C3B:
        jsr  READST                     ; 0C3B  20 B7 FF
        bne  IO_READ_EOF                ; 0C3E  D0 19

IO_READ_CHAR:
        jsr  CHRIN                      ; 0C40  20 CF FF
        ldx  #$02                       ; 0C43  A2 02
        bcs  IO_ERROR                   ; 0C45  B0 6C
        ldy  #$00                       ; 0C47  A0 00
        sta  (W62),y                    ; 0C49  91 62
        inc  W62                        ; 0C4B  E6 62
        bne  L0C51                      ; 0C4D  D0 02
        inc  W63                        ; 0C4F  E6 63

L0C51:
        jsr  IO_COUNT                   ; 0C51  20 1F 0D
        bne  IO_READ_LOOP               ; 0C54  D0 DA
        jmp  IO_DONE                    ; 0C56  4C 40 0D

IO_READ_EOF:
        lda  #$FF                       ; 0C59  A9 FF
        ldx  #$06                       ; 0C5B  A2 06
        jmp  IO_ERROR                   ; 0C5D  4C B3 0C

IO_READ_REL:
        jsr  DOS_POSITION               ; 0C60  20 9B 0D
        bcc  IO_READ_SEQ                ; 0C63  90 BB
        rts                             ; 0C65  60

IO_WRITE_REL:
        jsr  DOS_POSITION               ; 0C66  20 9B 0D
        nop                             ; 0C69  EA
        jmp  IO_WRITE_SEQ               ; 0C6A  4C 86 0C

; ----------------------------------------------------------------------
;  IO_WRITE (X/Y = FCB): write the FCB buffer (count bytes, or up to and
;  including CR for non-disk devices).  REL files are positioned first.
; ----------------------------------------------------------------------
IO_WRITE:
        jsr  IO_SETUP                   ; 0C6D  20 9E 0B
        lda  #$08                       ; 0C70  A9 08
        cmp  IOB                        ; 0C72  CD 35 0B
        beq  L0C7B                      ; 0C75  F0 04
        bcs  IO_WRITE_SEQ               ; 0C77  B0 0D
        bcc  IO_WRITE_SEQ               ; 0C79  90 0B

L0C7B:
        lda  #$4C                       ; 0C7B  A9 4C
        cmp  IOB_MODE                   ; 0C7D  CD 3F 0B
        beq  IO_WRITE_REL               ; 0C80  F0 E4
        bcs  IO_WRITE_SEQ               ; 0C82  B0 02
        bcc  IO_WRITE_SEQ               ; 0C84  90 00

IO_WRITE_SEQ:
        ldx  IOB_LFN                    ; 0C86  AE 36 0B
        jsr  CHKOUT                     ; 0C89  20 C9 FF
        ldx  #$03                       ; 0C8C  A2 03
        bcs  IO_ERROR                   ; 0C8E  B0 23
        lda  IOB_BUF                    ; 0C90  AD 37 0B
        sta  W62                        ; 0C93  85 62
        lda  IOB_BUF_HI                 ; 0C95  AD 38 0B
        sta  W63                        ; 0C98  85 63

IO_WRITE_LOOP:
        ldy  #$00                       ; 0C9A  A0 00
        lda  (W62),y                    ; 0C9C  B1 62
        inc  W62                        ; 0C9E  E6 62
        bne  L0CA4                      ; 0CA0  D0 02
        inc  W63                        ; 0CA2  E6 63

L0CA4:
        jsr  CHROUT                     ; 0CA4  20 D2 FF
        ldx  #$04                       ; 0CA7  A2 04
        bcs  IO_ERROR                   ; 0CA9  B0 08
        jsr  IO_COUNT                   ; 0CAB  20 1F 0D
        bne  IO_WRITE_LOOP              ; 0CAE  D0 EA
        jmp  IO_DONE                    ; 0CB0  4C 40 0D

; ----------------------------------------------------------------------
;  IO_ERROR: A = value at failure, X = failing step:
;    1 open  2 read  3 chkout  4 write  5 close  6 end of file  7 load/save
;  Saves context, reads the drive status text for disk devices, CLRCHN,
;  and returns C=1.
; ----------------------------------------------------------------------
IO_ERROR:
        sta  IO_ERR_A                   ; 0CB3  8D 44 0B
        stx  IO_ERR_WHERE               ; 0CB6  8E 45 0B
        jsr  READST                     ; 0CB9  20 B7 FF
        sta  IO_ERR_ST                  ; 0CBC  8D 46 0B
        lda  #$08                       ; 0CBF  A9 08
        cmp  IOB                        ; 0CC1  CD 35 0B
        beq  IO_ERROR_DISK              ; 0CC4  F0 1C
        bcs  IO_FAIL                    ; 0CC6  B0 1D
        bcc  IO_ERROR_DISK              ; 0CC8  90 18

; Read the drive status line (into DOS_STATUS_TXT) through the command channel
DOS_READ_STATUS:
        lda  IOB_DRIVE                  ; 0CCA  AD 40 0B
        clc                             ; 0CCD  18
        adc  #$08                       ; 0CCE  69 08
        tax                             ; 0CD0  AA
        jsr  CHKIN                      ; 0CD1  20 C6 FF
        ldy  #$00                       ; 0CD4  A0 00

DOS_READ_STATUS_LP:
        jsr  CHRIN                      ; 0CD6  20 CF FF
        sta  DOS_STATUS_TXT,y           ; 0CD9  99 47 0B
        iny                             ; 0CDC  C8
        cmp  #$0D                       ; 0CDD  C9 0D
        bne  DOS_READ_STATUS_LP         ; 0CDF  D0 F5
        rts                             ; 0CE1  60

IO_ERROR_DISK:
        jsr  DOS_READ_STATUS            ; 0CE2  20 CA 0C

IO_FAIL:
        jsr  CLRCHN                     ; 0CE5  20 CC FF
        sec                             ; 0CE8  38
        rts                             ; 0CE9  60

; First call only: IOINIT, enable KERNAL control messages, forget command channels
IO_INIT_ONCE:
        lda  IO_INITED                  ; 0CEA  AD 41 0B
        cmp  #$01                       ; 0CED  C9 01
        beq  L0D0E                      ; 0CEF  F0 1D
        bcs  L0CF5                      ; 0CF1  B0 02
        bcc  L0CF5                      ; 0CF3  90 00

L0CF5:
        jsr  IOINIT                     ; 0CF5  20 84 FF  KERNAL IOINIT
        lda  #$80                       ; 0CF8  A9 80
        jsr  SETMSG                     ; 0CFA  20 90 FF  control messages on
        ldy  #$00                       ; 0CFD  A0 00
        lda  #$00                       ; 0CFF  A9 00

L0D01:
        sta  CMDCH_OPEN,y               ; 0D01  99 9A 0B
        iny                             ; 0D04  C8
        cpy  #$04                       ; 0D05  C0 04
        bne  L0D01                      ; 0D07  D0 F8
        lda  #$01                       ; 0D09  A9 01
        sta  IO_INITED                  ; 0D0B  8D 41 0B

L0D0E:
        rts                             ; 0D0E  60

; IO_CLOSE (X/Y = FCB)
IO_CLOSE:
        jsr  IO_SETUP                   ; 0D0F  20 9E 0B
        lda  IOB_LFN                    ; 0D12  AD 36 0B
        jsr  CLOSE                      ; 0D15  20 C3 FF
        ldx  #$05                       ; 0D18  A2 05
        bcs  IO_ERROR                   ; 0D1A  B0 97
        jmp  IO_DONE                    ; 0D1C  4C 40 0D

; IO_COUNT: A = character just transferred. Returns Z=1 when the transfer
; is complete: count exhausted, or CR seen on a non-disk device.
IO_COUNT:
        ldx  IOB                        ; 0D1F  AE 35 0B
        cpx  #$08                       ; 0D22  E0 08
        beq  L0D2A                      ; 0D24  F0 04
        cmp  #$0D                       ; 0D26  C9 0D
        beq  L0D3F                      ; 0D28  F0 15

L0D2A:
        lda  IOB_LEN                    ; 0D2A  AD 39 0B
        bne  L0D32                      ; 0D2D  D0 03
        dec  IOB_LEN_HI                 ; 0D2F  CE 3A 0B

L0D32:
        dec  IOB_LEN                    ; 0D32  CE 39 0B
        lda  IOB_LEN                    ; 0D35  AD 39 0B
        bne  L0D3F                      ; 0D38  D0 05
        lda  IOB_LEN_HI                 ; 0D3A  AD 3A 0B
        bne  L0D3F                      ; 0D3D  D0 00

L0D3F:
        rts                             ; 0D3F  60

; IO_DONE: for disk devices read the drive status; status "00".."19" is
; success.  Returns C=0 on success, C=1 on error.
IO_DONE:
        lda  #$08                       ; 0D40  A9 08
        cmp  IOB                        ; 0D42  CD 35 0B
        beq  L0D4B                      ; 0D45  F0 04
        bcs  IO_OK                      ; 0D47  B0 1A
        bcc  L0D4B                      ; 0D49  90 00

L0D4B:
        jsr  DOS_READ_STATUS            ; 0D4B  20 CA 0C
        ldy  #$00                       ; 0D4E  A0 00

L0D50:
        lda  DOS_ERR_LIMIT,y            ; 0D50  B9 42 0B
        cmp  DOS_STATUS_TXT,y           ; 0D53  D9 47 0B
        beq  L0D5C                      ; 0D56  F0 04
        bcs  IO_OK                      ; 0D58  B0 09
        bcc  IO_DOS_ERROR               ; 0D5A  90 0C

L0D5C:
        iny                             ; 0D5C  C8
        cpy  #$02                       ; 0D5D  C0 02
        bne  L0D50                      ; 0D5F  D0 EF
        beq  IO_OK                      ; 0D61  F0 00

IO_OK:
        jsr  CLRCHN                     ; 0D63  20 CC FF
        clc                             ; 0D66  18
        rts                             ; 0D67  60

IO_DOS_ERROR:
        lda  #$34                       ; 0D68  A9 34
        cmp  DOS_STATUS_TXT             ; 0D6A  CD 47 0B
        beq  L0D76                      ; 0D6D  F0 07
        bcs  L0D73                      ; 0D6F  B0 02
        bcc  L0D73                      ; 0D71  90 00

L0D73:
        jmp  IO_FAIL                    ; 0D73  4C E5 0C

; status "4x" - unrecoverable: BRK
L0D76:
        brk                             ; 0D76  00  BRK: fatal drive error
        .byte $4C,$63,$0D               ; 0D77

; ----------------------------------------------------------------------
;  IO_GETKEY (X/Y = FCB): wait for one keystroke (GETIN) and store it at
;  the start of the FCB buffer.
; ----------------------------------------------------------------------
IO_GETKEY:
        jsr  IO_SETUP                   ; 0D7A  20 9E 0B
        ldx  IOB_LFN                    ; 0D7D  AE 36 0B
        jsr  CHKIN                      ; 0D80  20 C6 FF
        lda  IOB_BUF                    ; 0D83  AD 37 0B
        sta  W62                        ; 0D86  85 62
        lda  IOB_BUF_HI                 ; 0D88  AD 38 0B
        sta  W63                        ; 0D8B  85 63

IO_GETKEY_WAIT:
        jsr  GETIN                      ; 0D8D  20 E4 FF
        cmp  #$00                       ; 0D90  C9 00
        beq  IO_GETKEY_WAIT             ; 0D92  F0 F9
        ldy  #$00                       ; 0D94  A0 00
        sta  (W62),y                    ; 0D96  91 62
        jmp  IO_DONE                    ; 0D98  4C 40 0D

; DOS_POSITION: send "P" + chr(96+LFN) + record lo + record hi + chr(1)
; to the command channel (1541 relative-file record positioning).
; PORT: becomes a random-access seek (DOS/65 random record).
DOS_POSITION:
        lda  IOB_DRIVE                  ; 0D9B  AD 40 0B
        clc                             ; 0D9E  18
        adc  #$08                       ; 0D9F  69 08
        tax                             ; 0DA1  AA
        jsr  CHKOUT                     ; 0DA2  20 C9 FF
        lda  #$50                       ; 0DA5  A9 50
        jsr  CHROUT                     ; 0DA7  20 D2 FF
        lda  IOB_LFN                    ; 0DAA  AD 36 0B
        clc                             ; 0DAD  18
        adc  #$60                       ; 0DAE  69 60
        jsr  CHROUT                     ; 0DB0  20 D2 FF
        lda  IOB_REC                    ; 0DB3  AD 3D 0B
        jsr  CHROUT                     ; 0DB6  20 D2 FF
        lda  IOB_REC_HI                 ; 0DB9  AD 3E 0B
        jsr  CHROUT                     ; 0DBC  20 D2 FF
        lda  #$01                       ; 0DBF  A9 01
        jsr  CHROUT                     ; 0DC1  20 D2 FF
        jsr  CLRCHN                     ; 0DC4  20 CC FF
        jsr  IO_DONE                    ; 0DC7  20 40 0D
        rts                             ; 0DCA  60

; OPEN_CMDCH: open the command channel of drive X (LFN = X+8, SA 15)
; once, sending DOS_INIT_CMD as the open string.
OPEN_CMDCH_SA:
        ldx  IOB_DRIVE                  ; 0DCB  AE 40 0B

OPEN_CMDCH:
        txa                             ; 0DCE  8A
        sec                             ; 0DCF  38
        sbc  #$08                       ; 0DD0  E9 08
        tay                             ; 0DD2  A8
        lda  CMDCH_OPEN,y               ; 0DD3  B9 9A 0B
        bne  OPEN_CMDCH_X               ; 0DD6  D0 1A
        lda  #$01                       ; 0DD8  A9 01
        sta  CMDCH_OPEN,y               ; 0DDA  99 9A 0B
        txa                             ; 0DDD  8A
        clc                             ; 0DDE  18
        adc  #$08                       ; 0DDF  69 08
        ldy  #$0F                       ; 0DE1  A0 0F
        jsr  SETLFS                     ; 0DE3  20 BA FF
        lda  #$03                       ; 0DE6  A9 03
        ldx  #<DOS_INIT_CMD             ; 0DE8  A2 97
        ldy  #>DOS_INIT_CMD             ; 0DEA  A0 0B
        jsr  SETNAM                     ; 0DEC  20 BD FF
        jsr  OPEN                       ; 0DEF  20 C0 FF

OPEN_CMDCH_X:
        rts                             ; 0DF2  60

; ----------------------------------------------------------------------
;  ENSURE_EDITOR: load COEDIT into the overlay area unless it is already
;  there (CUR_OVERLAY = 'E').  RESULT=0 on success.
; ----------------------------------------------------------------------
ENSURE_EDITOR:
        lda  #$00                       ; 0DF3  A9 00
        sta  RESULT                     ; 0DF5  85 28
        lda  #$45                       ; 0DF7  A9 45
        cmp  CUR_OVERLAY                ; 0DF9  CD AF 0E
        beq  L0E1C                      ; 0DFC  F0 1E
        bcs  L0E02                      ; 0DFE  B0 02
        bcc  L0E02                      ; 0E00  90 00

L0E02:
        lda  #<OVL_COEDIT               ; 0E02  A9 0E
        sta  PTR1                       ; 0E04  85 FB
        lda  #>OVL_COEDIT               ; 0E06  A9 12
        sta  PTR1H                      ; 0E08  85 FC
        jsr  LOAD_OVERLAY               ; 0E0A  20 1E 19
        lda  #$00                       ; 0E0D  A9 00
        cmp  RESULT                     ; 0E0F  C5 28
        beq  L0E17                      ; 0E11  F0 04
        bcs  L0E1C                      ; 0E13  B0 07
        bcc  L0E1C                      ; 0E15  90 05

L0E17:
        lda  #$45                       ; 0E17  A9 45
        sta  CUR_OVERLAY                ; 0E19  8D AF 0E

L0E1C:
        rts                             ; 0E1C  60

; ----------------------------------------------------------------------
;  ASK_FILENAME: prompt "ENTER FILE NAME IN QUOTES", read a line and copy
;  the quoted text to FN_LEN/FN_TEXT.  RESULT=1 if the input is invalid.
; ----------------------------------------------------------------------
ASK_FILENAME:
        lda  #<MSG_ENTER_NAME           ; 0E1D  A9 ED
        sta  PTR1                       ; 0E1F  85 FB
        lda  #>MSG_ENTER_NAME           ; 0E21  A9 10
        sta  PTR1H                      ; 0E23  85 FC
        jsr  PRINT_LINE                 ; 0E25  20 0B 1B
        jsr  INPUT_LINE                 ; 0E28  20 49 1B
        jsr  PARSE_QUOTED               ; 0E2B  20 58 12
        lda  #$03                       ; 0E2E  A9 03
        cmp  NAME_LEN                   ; 0E30  CD E6 1F
        beq  L0E49                      ; 0E33  F0 14
        bcs  ASK_FILENAME_BAD           ; 0E35  B0 02
        bcc  L0E49                      ; 0E37  90 10

ASK_FILENAME_BAD:
        lda  #<MSG_INVALID              ; 0E39  A9 69
        sta  PTR1                       ; 0E3B  85 FB
        lda  #>MSG_INVALID              ; 0E3D  A9 10
        sta  PTR1H                      ; 0E3F  85 FC
        jsr  PRINT_LINE                 ; 0E41  20 0B 1B
        lda  #$01                       ; 0E44  A9 01
        sta  RESULT                     ; 0E46  85 28
        rts                             ; 0E48  60

L0E49:
        lda  K_QUOTE                    ; 0E49  AD 9E 0F
        cmp  NAME_TEXT                  ; 0E4C  CD E7 1F
        beq  L0E55                      ; 0E4F  F0 04
        bcs  ASK_FILENAME_BAD           ; 0E51  B0 E6
        bcc  ASK_FILENAME_BAD           ; 0E53  90 E4

L0E55:
        lda  #<NAME_TEXT                ; 0E55  A9 E7
        sta  PTR1                       ; 0E57  85 FB
        lda  #>NAME_TEXT                ; 0E59  A9 1F
        sta  PTR1H                      ; 0E5B  85 FC
        lda  NAME_LEN                   ; 0E5D  AD E6 1F
        sta  RESULT                     ; 0E60  85 28
        dec  RESULT                     ; 0E62  C6 28
        clc                             ; 0E64  18
        lda  RESULT                     ; 0E65  A5 28
        adc  PTR1                       ; 0E67  65 FB
        sta  PTR1                       ; 0E69  85 FB
        bcc  L0E6F                      ; 0E6B  90 02
        inc  PTR1H                      ; 0E6D  E6 FC

L0E6F:
        ldy  #$00                       ; 0E6F  A0 00

L0E71:
        lda  K_QUOTE,y                  ; 0E71  B9 9E 0F
        cmp  (PTR1),y                   ; 0E74  D1 FB
        beq  L0E7C                      ; 0E76  F0 04
        bcs  ASK_FILENAME_BAD           ; 0E78  B0 BF
        bcc  ASK_FILENAME_BAD           ; 0E7A  90 BD

L0E7C:
        iny                             ; 0E7C  C8
        cpy  #$01                       ; 0E7D  C0 01
        bne  L0E71                      ; 0E7F  D0 F0
        beq  L0E83                      ; 0E81  F0 00

L0E83:
        dec  RESULT                     ; 0E83  C6 28
        lda  RESULT                     ; 0E85  A5 28
        sta  FN_LEN                     ; 0E87  8D DE 11
        ldy  #$00                       ; 0E8A  A0 00

L0E8C:
        lda  NAME_TEXT1,y               ; 0E8C  B9 E8 1F
        sta  FN_TEXT,y                  ; 0E8F  99 DF 11
        iny                             ; 0E92  C8
        cpy  RESULT                     ; 0E93  C4 28
        bne  L0E8C                      ; 0E95  D0 F5
        lda  #$00                       ; 0E97  A9 00
        sta  RESULT                     ; 0E99  85 28
        rts                             ; 0E9B  60

; Set to 0 when the program is changed
EDIT_DIRTY:
        .byte $4C                       ; 0E9C
LINE_HIST:
        .byte $CB,$15,$68,$8D,$6B,$08,$A2,$05,$68,$9D,$08,$09,$CA,$10,$F9,$20; 0E9D
LINE_HIST_IDX:
        .byte $F8                       ; 0EAD
LINE_HIST_CNT:
        .byte $19                       ; 0EAE

; Which overlay is in memory: 'E' COEDIT, 'S' COSYN, 'P' COSYNP,
; 'D' CORD, 0 = none / being loaded
CUR_OVERLAY:
        .byte $90                       ; 0EAF

; 0 = RUN, 1 = DEBUG
DEBUG_MODE:
        .byte $1A                       ; 0EB0
CMP_FLAG1:
        .byte $AD                       ; 0EB1
CMP_FLAG2:
        .byte $53                       ; 0EB2
CMP_ABORT:
        .byte $08                       ; 0EB3
CMP_FLAG4:
        .byte $CD                       ; 0EB4

; ----------------------------------------------------------------------
;  The three standard FCBs:  keyboard (dev 0, LFN 2) -> INBUF,
;  screen (dev 3, LFN 3) and printer (dev 4, LFN 4) <- OUTBUF.  Line
;  length 81.  (Bytes beyond the first five are don't-care.)
; ----------------------------------------------------------------------
FCB_KBD:
        .byte $00,$02                   ; 0EB5
        .word INBUF                     ; 0EB7
        .byte $51,$00,$00,$00,$00,$00,$00,$00; 0EB9
FCB_SCREEN:
        .byte $03,$03                   ; 0EC1
        .word OUTBUF                    ; 0EC3
FCB_SCREEN_LEN:
        .byte $51                       ; 0EC5
D0EC6:
        .byte $00,$00,$00,$00,$00,$00,$00; 0EC6
FCB_PRINTER:
        .byte $04,$04                   ; 0ECD
        .word OUTBUF                    ; 0ECF
        .byte $51,$00,$00,$00,$00,$00,$00,$00; 0ED1

; 81-byte input line buffer (keyboard).  Initial contents are leftovers.
INBUF:
        .byte $1A,$4C,$C4,$15,$A9,$14,$8D,$71,$08,$AE,$69,$08,$E8,$A9,$45,$85; 0ED9
        .byte $08,$A9,$20,$85,$09,$A9,$03,$8D,$56,$08,$20,$8F,$16,$EC,$77,$08; 0EE9
        .byte $F0,$02,$B0,$0B,$BD,$80,$08,$C9,$20,$F0,$04,$E8,$4C,$F6,$0E,$8E; 0EF9
        .byte $6E,$08,$A9,$00,$8D,$5A,$08,$B0,$03,$4C,$A1,$15,$A2,$19,$A0,$02; 0F09
        .byte $B9,$08,$09,$D1,$08,$D0,$16,$88,$10,$F6,$8A,$0A,$AA,$BD,$11,$20; 0F19
D0F29:
        .byte $85                       ; 0F29

; 80-byte output line buffer (screen/printer)
OUTBUF:
        .byte $08,$BD,$12,$20,$85,$09,$AD,$74,$08,$6C,$08,$00,$A5,$08,$18,$69; 0F2A
        .byte $03,$85,$08,$90,$02,$E6,$09,$CA,$10,$D3,$4C,$A1,$15,$A9,$01,$2C; 0F3A
        .byte $A9,$03,$2C,$A9,$02,$8D,$65,$08,$A0,$00,$8C,$5A,$08,$A8,$C0,$03; 0F4A
        .byte $D0,$01,$88,$8C,$7A,$08,$20,$D1,$15,$B0,$08,$AE,$6A,$08,$A9,$07; 0F5A
        .byte $4C,$C8,$15,$8C,$7A,$08,$AE,$69,$08,$20,$BC,$16,$CE,$57,$08,$30; 0F6A
WORK_0F7A:
        .byte $35                       ; 0F7A
NUMBUF:
        .byte $F0,$03,$4C,$2B,$10,$A9,$01,$8D,$71,$08,$C9,$01,$D0,$09,$AC,$65; 0F7B
        .byte $08,$8C                   ; 0F8B
LINE_LEN:
        .byte $51                       ; 0F8D
LINE_LEN_HI:
        .byte $00,$FF,$FF               ; 0F8E

; Single-character literal pool, generated by the compiler that built COBOL 64
K_EQUAL:
        .byte $3D                       ; 0F91
K_SPACE:
        .byte $20                       ; 0F92
K_SLASH:
        .byte $2F                       ; 0F93
K_STAR:
        .byte $2A                       ; 0F94
K_SEMI:
        .byte $3B                       ; 0F95
K_PLUS:
        .byte $2B                       ; 0F96
K_MINUS:
        .byte $2D                       ; 0F97
K_LESS:
        .byte $3C                       ; 0F98
K_GREATER:
        .byte $3E                       ; 0F99
K_LPAREN:
        .byte $28                       ; 0F9A
K_RPAREN:
        .byte $29                       ; 0F9B
K_PERIOD:
        .byte $2E                       ; 0F9C
K_P:
        .byte $50                       ; 0F9D
K_QUOTE:
        .byte $22                       ; 0F9E
K_W:
        .byte $57                       ; 0F9F
K_R:
        .byte $52                       ; 0FA0
K_S:
        .byte $53                       ; 0FA1
K_ZERO:
        .byte $30                       ; 0FA2
K_FIVE:
        .byte $35                       ; 0FA3
K_NINE:
        .byte $39                       ; 0FA4
K_CR:
        .byte $0D                       ; 0FA5
K_FF:
        .byte $FF                       ; 0FA6
K_COMMA:
        .byte $2C                       ; 0FA7
K_A:
        .byte $41                       ; 0FA8
K_Z:
        .byte $5A                       ; 0FA9
K_SEVEN:
        .byte $37                       ; 0FAA
K_SEVEN2:
        .byte $37                       ; 0FAB
K_ZERO2:
        .byte $30                       ; 0FAC
K_ONE:
        .byte $31                       ; 0FAD
K_01:
        .byte $01,$56,$42,$58           ; 0FAE

; Messages: fixed text terminated by CR, printed by PRINT_LINE
MSG_TITLE:
        .byte "COBOL 64 VERSION 2.5              ",$0D; 0FB2
MSG_COPYRIGHT:
        .byte "(C)1984 K.A.ALEXANDER/ABACUS        ",$0D; 0FD5
MSG_MENU1:
        .byte "ENTER:1=EDIT,2=RUN,3=DEBUG,4=SAVE,5=GET,6=NEW-PROG/EDIT,7=CRUNCH,8=PRINT-ON",$0D; 0FFA
MSG_MENU2:
        .byte "9=PRINT-OFF,10=NEW-NAME",$0D; 1046
MSG_END_PROG:
        .byte "**END PROG",$0D          ; 105E
MSG_INVALID:
        .byte "**INVALID ENTRY",$0D     ; 1069
MSG_NO_FILE:
        .byte "**NO FILE PRESENT",$0D   ; 1079
MSG_COMPLETED:
        .byte "**COMPLETED",$0D         ; 108B
MSG_START_DEBUG:
        .byte "**START DEBUG",$0D       ; 1097
MSG_START_PROG:
        .byte "START PROG",$0D          ; 10A5
MSG_START_RUN:
        .byte "START RUN MODULE",$0D    ; 10B0
MSG_START_EDIT:
        .byte "T=B=S=**START EDIT",$0D  ; 10C1
MSG_MEM_EXCEEDED:
        .byte "C=**MEMORY SIZE EXCEEDED",$0D; 10D4
MSG_ENTER_NAME:
        .byte "**ENTER FILE NAME IN QUOTES",$0D; 10ED
MSG_START_SAVE:
        .byte "**START SAVE",$0D        ; 1109
MSG_START_GET:
        .byte "**START GET",$0D         ; 1116
MSG_RETURN_ABORT:
        .byte "**ENTER RETURN KEY TO ABORT"; 1122
MSG_ANYKEY_CONT:
        .byte " OR ANY OTHER KEY TO CONTINUE",$0D; 113D
MSG_START_NEW:
        .byte "**START NEW-PROG",$0D    ; 115B
MSG_DISK_ERROR:
        .byte "**DISK ERROR",$0D        ; 116C
MSG_START_CRUNCH:
        .byte "**START CRUNCH",$0D      ; 1179
MSG_NEW_SAVE_REQ:
        .byte "**WARNING:NEW SAVE REQUIRED",$0D; 1188
MSG_RETURN_SAVE:
        .byte "ENTER RETURN KEY TO SAVE",$0D; 11A4
MSG_ANYKEY:
        .byte "ENTER ANY KEY TO CONTINUE",$0D; 11BD

; File-name work area.  DOSNAME = FN_PREFIX (2 chars) + FN_TEXT, e.g.
; "C1PAYROLL" / "C2PAYROLL" (saved program) or "CSPAYROLL" (source text).
IMPORT_ACTIVE:
        .byte $68,$40,$30,$3A           ; 11D7
FN_PREFIX:
        .byte $27,$AE                   ; 11DB
ERR_COUNT:
        .byte $4C                       ; 11DD
FN_LEN:
        .byte $08                       ; 11DE
FN_TEXT:
        .byte $A9,$2C,$9D,$08,$09,$E8,$A9,$53,$9D,$08,$09,$E8,$8A,$A0,$09,$A2; 11DF
        .byte $08,$4C,$BD               ; 11EF
DOSNAME_LEN:
        .byte $FF                       ; 11F2
DOSNAME:
        .byte $2C,$7F,$08,$50,$0A,$A9,$23,$A0,$34,$20,$68,$0C,$4C,$AD,$27,$20; 11F3
        .byte $A9,$11,$A9               ; 1203

; Prefixes: C1 = code part, C2 = table part, CS = sequential source text
PFX_C1:
        .byte $43,$31                   ; 1206
PFX_C2:
        .byte $43,$32                   ; 1208
PFX_CS:
        .byte $43,$53,$20,$0D           ; 120A

; Overlay file names (length-prefixed)
OVL_COEDIT:
        .byte 6,"COEDIT"                ; 120E
OVL_COSYN:
        .byte 5,"COSYN"                 ; 1215
OVL_COSYNP:
        .byte 6,"COSYNP"                ; 121B
OVL_CORD:
        .byte 4,"CORD"                  ; 1222

; ----------------------------------------------------------------------
;  Main-menu keyword table for KEY_LOOKUP: {len, text, handler}..., $FF
;  "CRIP" is undocumented - it imports source from a CS<name> SEQ file.
; ----------------------------------------------------------------------
MENU_TABLE:
        .byte 1,"1"                     ; 1227
        .word M_EDIT
        .byte 1,"2"                     ; 122B
        .word M_RUN
        .byte 1,"3"                     ; 122F
        .word M_DEBUG
        .byte 1,"4"                     ; 1233
        .word M_SAVE
        .byte 1,"5"                     ; 1237
        .word M_GET
        .byte 1,"6"                     ; 123B
        .word M_NEWPROG
        .byte 1,"7"                     ; 123F
        .word M_CRUNCH
        .byte 1,"8"                     ; 1243
        .word M_PRINT_ON
        .byte 1,"9"                     ; 1247
        .word M_PRINT_OFF
        .byte 2,"10"                    ; 124B
        .word M_NEWNAME
        .byte 4,"CRIP"                  ; 1250
        .word M_IMPORT
K1257:
        .byte $FF                       ; 1257

; ----------------------------------------------------------------------
;  PARSE_QUOTED: scan INBUF (80 chars), skip leading blanks, then copy
;  characters up to the next blank or CR into NAME_TEXT; NAME_LEN = count.
;  (ASK_FILENAME then checks for and strips the quotes.)
; ----------------------------------------------------------------------
PARSE_QUOTED:
        lda  #$00                       ; 1258  A9 00
        sta  NAME_LEN                   ; 125A  8D E6 1F
        lda  #<NAME_TEXT                ; 125D  A9 E7
        sta  PTR2                       ; 125F  85 FD
        lda  #>NAME_TEXT                ; 1261  A9 1F
        sta  PTR2H                      ; 1263  85 FE
        lda  #<INBUF                    ; 1265  A9 D9
        sta  PTR1                       ; 1267  85 FB
        lda  #>INBUF                    ; 1269  A9 0E
        sta  PTR1H                      ; 126B  85 FC
        lda  #$50                       ; 126D  A9 50
        sta  RESULT                     ; 126F  85 28

L1271:
        ldy  #$00                       ; 1271  A0 00

L1273:
        lda  K_SPACE,y                  ; 1273  B9 92 0F
        cmp  (PTR1),y                   ; 1276  D1 FB
        beq  L127E                      ; 1278  F0 04
        bcs  L1290                      ; 127A  B0 14
        bcc  L1290                      ; 127C  90 12

L127E:
        iny                             ; 127E  C8
        cpy  #$01                       ; 127F  C0 01
        bne  L1273                      ; 1281  D0 F0
        beq  L1285                      ; 1283  F0 00

L1285:
        inc  PTR1                       ; 1285  E6 FB
        bne  L128B                      ; 1287  D0 02
        inc  PTR1H                      ; 1289  E6 FC

L128B:
        dec  RESULT                     ; 128B  C6 28
        bne  L1271                      ; 128D  D0 E2

L128F:
        rts                             ; 128F  60

L1290:
        ldy  #$00                       ; 1290  A0 00

L1292:
        lda  K_CR,y                     ; 1292  B9 A5 0F
        cmp  (PTR1),y                   ; 1295  D1 FB
        beq  L129D                      ; 1297  F0 04
        bcs  L12A4                      ; 1299  B0 09
        bcc  L12A4                      ; 129B  90 07

L129D:
        iny                             ; 129D  C8
        cpy  #$01                       ; 129E  C0 01
        bne  L1292                      ; 12A0  D0 F0
        beq  L128F                      ; 12A2  F0 EB

L12A4:
        ldy  #$00                       ; 12A4  A0 00

L12A6:
        lda  (PTR1),y                   ; 12A6  B1 FB
        sta  (PTR2),y                   ; 12A8  91 FD
        iny                             ; 12AA  C8
        cpy  #$01                       ; 12AB  C0 01
        bne  L12A6                      ; 12AD  D0 F7
        inc  PTR1                       ; 12AF  E6 FB
        bne  L12B5                      ; 12B1  D0 02
        inc  PTR1H                      ; 12B3  E6 FC

L12B5:
        inc  PTR2                       ; 12B5  E6 FD
        bne  L12BB                      ; 12B7  D0 02
        inc  PTR2H                      ; 12B9  E6 FE

L12BB:
        inc  NAME_LEN                   ; 12BB  EE E6 1F
        dec  RESULT                     ; 12BE  C6 28
        bne  L12C5                      ; 12C0  D0 03

L12C2:
        jmp  L128F                      ; 12C2  4C 8F 12

L12C5:
        ldy  #$00                       ; 12C5  A0 00

L12C7:
        lda  K_SPACE,y                  ; 12C7  B9 92 0F
        cmp  (PTR1),y                   ; 12CA  D1 FB
        beq  L12D2                      ; 12CC  F0 04
        bcs  L12D9                      ; 12CE  B0 09
        bcc  L12D9                      ; 12D0  90 07

L12D2:
        iny                             ; 12D2  C8
        cpy  #$01                       ; 12D3  C0 01
        bne  L12C7                      ; 12D5  D0 F0
        beq  L12C2                      ; 12D7  F0 E9

L12D9:
        ldy  #$00                       ; 12D9  A0 00

L12DB:
        lda  K_CR,y                     ; 12DB  B9 A5 0F
        cmp  (PTR1),y                   ; 12DE  D1 FB
        beq  L12E6                      ; 12E0  F0 04
        bcs  L12A4                      ; 12E2  B0 C0
        bcc  L12A4                      ; 12E4  90 BE

L12E6:
        iny                             ; 12E6  C8
        cpy  #$01                       ; 12E7  C0 01
        bne  L12DB                      ; 12E9  D0 F0
        beq  L12C2                      ; 12EB  F0 D5

; Menu 1 = EDIT
CMD_EDIT:
        lda  #$00                       ; 12ED  A9 00
        cmp  PH_STATE                   ; 12EF  CD 0E 65
        beq  L12F8                      ; 12F2  F0 04
        bcs  GO_EDITOR                  ; 12F4  B0 2D
        bcc  GO_EDITOR                  ; 12F6  90 2B

L12F8:
        lda  #<MSG_NO_FILE              ; 12F8  A9 79
        sta  PTR1                       ; 12FA  85 FB
        lda  #>MSG_NO_FILE              ; 12FC  A9 10
        sta  PTR1H                      ; 12FE  85 FC
        jsr  PRINT_LINE                 ; 1300  20 0B 1B
        jmp  MAIN_MENU                  ; 1303  4C A4 17

; Menu 6 = NEW-PROG/EDIT: ask for a name, mark program as new
CMD_NEWPROG:
        lda  #<MSG_START_NEW            ; 1306  A9 5B
        sta  PTR1                       ; 1308  85 FB
        lda  #>MSG_START_NEW            ; 130A  A9 11
        sta  PTR1H                      ; 130C  85 FC
        jsr  PRINT_LINE                 ; 130E  20 0B 1B
        jsr  ASK_FILENAME               ; 1311  20 1D 0E
        lda  #$00                       ; 1314  A9 00
        cmp  RESULT                     ; 1316  C5 28
        beq  L131E                      ; 1318  F0 04
        bcs  EDIT_RETURN                ; 131A  B0 21
        bcc  EDIT_RETURN                ; 131C  90 1F

L131E:
        lda  #$03                       ; 131E  A9 03
        sta  PH_STATE                   ; 1320  8D 0E 65

; Load COEDIT and enter it at $226C.  COEDIT returns by JMP (EDIT_RETVEC),
; which is set to EDIT_RETURN here.
GO_EDITOR:
        jsr  ENSURE_EDITOR              ; 1323  20 F3 0D
        lda  #$00                       ; 1326  A9 00
        cmp  RESULT                     ; 1328  C5 28
        beq  L1330                      ; 132A  F0 04
        bcs  EDIT_RETURN                ; 132C  B0 0F
        bcc  EDIT_RETURN                ; 132E  90 0D

L1330:
        lda  #<EDIT_RETURN              ; 1330  A9 3D
        sta  EDIT_RETVEC                ; 1332  8D 40 13
        lda  #>EDIT_RETURN              ; 1335  A9 13
        sta  D1341                      ; 1337  8D 41 13
        jmp  ED_ENTRY                   ; 133A  4C 6C 22  enter COEDIT (edit entry)

EDIT_RETURN:
        jmp  MAIN_MENU                  ; 133D  4C A4 17
EDIT_RETVEC:
        .byte $00                       ; 1340
D1341:
        .byte $00                       ; 1341

; ASK_SAVE_FIRST: the program changed since the last save -
; "WARNING:NEW SAVE REQUIRED / ENTER RETURN KEY TO SAVE OR ANY OTHER KEY..." 
ASK_SAVE_FIRST:
        lda  #<MSG_NEW_SAVE_REQ         ; 1342  A9 88
        sta  PTR1                       ; 1344  85 FB
        lda  #>MSG_NEW_SAVE_REQ         ; 1346  A9 11
        sta  PTR1H                      ; 1348  85 FC
        jsr  PRINT_LINE                 ; 134A  20 0B 1B
        lda  #<MSG_RETURN_SAVE          ; 134D  A9 A4
        sta  PTR1                       ; 134F  85 FB
        lda  #>MSG_RETURN_SAVE          ; 1351  A9 11
        sta  PTR1H                      ; 1353  85 FC
        jsr  PRINT_LINE                 ; 1355  20 0B 1B
        lda  #<MSG_ANYKEY_CONT          ; 1358  A9 3D
        sta  PTR1                       ; 135A  85 FB
        lda  #>MSG_ANYKEY_CONT          ; 135C  A9 11
        sta  PTR1H                      ; 135E  85 FC
        jsr  PRINT_LINE                 ; 1360  20 0B 1B
        ldx  #<FCB_KBD                  ; 1363  A2 B5
        ldy  #>FCB_KBD                  ; 1365  A0 0E
        jsr  IO_GETKEY                  ; 1367  20 7A 0D
        bcs  L137F                      ; 136A  B0 13
        lda  #$00                       ; 136C  A9 00
        sta  RESULT                     ; 136E  85 28
        lda  K_CR                       ; 1370  AD A5 0F
        cmp  INBUF                      ; 1373  CD D9 0E
        beq  L137C                      ; 1376  F0 04
        bcs  L137F                      ; 1378  B0 05
        bcc  L137F                      ; 137A  90 03

L137C:
        jsr  CMD_SAVE                   ; 137C  20 80 13

L137F:
        rts                             ; 137F  60

; ----------------------------------------------------------------------
;  CMD_SAVE (menu 4): scratch and save two files:
;    C1<name> = $6500 .. end of code   (PH_CODE_END if compiled,
;                                       else end of source PH_SRC_END)
;    C2<name> = table area ... $CFFF
; ----------------------------------------------------------------------
CMD_SAVE:
        lda  #<MSG_START_SAVE           ; 1380  A9 09
        sta  PTR1                       ; 1382  85 FB
        lda  #>MSG_START_SAVE           ; 1384  A9 11
        sta  PTR1H                      ; 1386  85 FC
        jsr  PRINT_LINE                 ; 1388  20 0B 1B
        lda  #$00                       ; 138B  A9 00
        cmp  PH_STATE                   ; 138D  CD 0E 65
        beq  SAY_NO_FILE                ; 1390  F0 04
        bcs  L13A2                      ; 1392  B0 0E
        bcc  L13A2                      ; 1394  90 0C

SAY_NO_FILE:
        lda  #<MSG_NO_FILE              ; 1396  A9 79
        sta  PTR1                       ; 1398  85 FB
        lda  #>MSG_NO_FILE              ; 139A  A9 10
        sta  PTR1H                      ; 139C  85 FC
        jsr  PRINT_LINE                 ; 139E  20 0B 1B
        rts                             ; 13A1  60

L13A2:
        ldy  #$00                       ; 13A2  A0 00

L13A4:
        lda  PFX_C1,y                   ; 13A4  B9 06 12
        sta  FN_PREFIX,y                ; 13A7  99 DB 11
        iny                             ; 13AA  C8
        cpy  #$02                       ; 13AB  C0 02
        bne  L13A4                      ; 13AD  D0 F5
        jsr  SCRATCH_FILE               ; 13AF  20 03 15
        lda  #$02                       ; 13B2  A9 02
        cmp  PH_STATUS                  ; 13B4  CD 03 65
        beq  L13BD                      ; 13B7  F0 04
        bcs  L13CA                      ; 13B9  B0 0F
        bcc  L13CA                      ; 13BB  90 0D

L13BD:
        lda  PH_CODE_END                ; 13BD  AD 04 65
        sta  PTR2                       ; 13C0  85 FD
        lda  PH_CODE_END+1              ; 13C2  AD 05 65
        sta  PTR2H                      ; 13C5  85 FE
        jmp  L13DA                      ; 13C7  4C DA 13

L13CA:
        lda  PH_SRC_END                 ; 13CA  AD 0C 65
        sta  PTR2                       ; 13CD  85 FD
        lda  PH_SRC_END+1               ; 13CF  AD 0D 65
        sta  PTR2H                      ; 13D2  85 FE
        inc  PTR2                       ; 13D4  E6 FD
        bne  L13DA                      ; 13D6  D0 02
        inc  PTR2H                      ; 13D8  E6 FE

L13DA:
        lda  #<PH                       ; 13DA  A9 00  from $6500
        sta  PTR1                       ; 13DC  85 FB
        lda  #>PH                       ; 13DE  A9 65
        sta  PTR1H                      ; 13E0  85 FC
        jsr  DISK_SAVE                  ; 13E2  20 46 16
        lda  #$00                       ; 13E5  A9 00
        cmp  RESULT                     ; 13E7  C5 28
        beq  L13F0                      ; 13E9  F0 05
        bcs  L13EF                      ; 13EB  B0 02
        bcc  L13EF                      ; 13ED  90 00

L13EF:
        rts                             ; 13EF  60

L13F0:
        ldy  #$00                       ; 13F0  A0 00

L13F2:
        lda  PFX_C2,y                   ; 13F2  B9 08 12
        sta  FN_PREFIX,y                ; 13F5  99 DB 11
        iny                             ; 13F8  C8
        cpy  #$02                       ; 13F9  C0 02
        bne  L13F2                      ; 13FB  D0 F5
        jsr  SCRATCH_FILE               ; 13FD  20 03 15
        lda  #$02                       ; 1400  A9 02
        cmp  PH_STATUS                  ; 1402  CD 03 65
        beq  L140B                      ; 1405  F0 04
        bcs  L1418                      ; 1407  B0 0F
        bcc  L1418                      ; 1409  90 0D

L140B:
        lda  PH_TAB_PTR                 ; 140B  AD 08 65
        sta  PTR1                       ; 140E  85 FB
        lda  PH_TAB_PTR+1               ; 1410  AD 09 65
        sta  PTR1H                      ; 1413  85 FC
        jmp  L1422                      ; 1415  4C 22 14

L1418:
        lda  PH_TAB_START               ; 1418  AD 06 65
        sta  PTR1                       ; 141B  85 FB
        lda  PH_TAB_START+1             ; 141D  AD 07 65
        sta  PTR1H                      ; 1420  85 FC

L1422:
        lda  #<TABLE_TOP                ; 1422  A9 FF  to $CFFF (end address +1 = $D000)
        sta  PTR2                       ; 1424  85 FD
        lda  #>TABLE_TOP                ; 1426  A9 CF
        sta  PTR2H                      ; 1428  85 FE
        inc  PTR2                       ; 142A  E6 FD
        bne  L1430                      ; 142C  D0 02
        inc  PTR2H                      ; 142E  E6 FE

L1430:
        jsr  DISK_SAVE                  ; 1430  20 46 16
        lda  #$00                       ; 1433  A9 00
        cmp  RESULT                     ; 1435  C5 28
        beq  L143D                      ; 1437  F0 04
        bcs  L1442                      ; 1439  B0 07
        bcc  L1442                      ; 143B  90 05

L143D:
        lda  #$01                       ; 143D  A9 01
        sta  PH_STATE                   ; 143F  8D 0E 65

L1442:
        lda  #<K_CR                     ; 1442  A9 A5
        sta  PTR1                       ; 1444  85 FB
        lda  #>K_CR                     ; 1446  A9 0F
        sta  PTR1H                      ; 1448  85 FC
        jsr  PRINT_LINE                 ; 144A  20 0B 1B
        lda  #<MSG_ANYKEY               ; 144D  A9 BD
        sta  PTR1                       ; 144F  85 FB
        lda  #>MSG_ANYKEY               ; 1451  A9 11
        sta  PTR1H                      ; 1453  85 FC
        jsr  PRINT_LINE                 ; 1455  20 0B 1B
        ldx  #<FCB_KBD                  ; 1458  A2 B5
        ldy  #>FCB_KBD                  ; 145A  A0 0E
        jsr  IO_GETKEY                  ; 145C  20 7A 0D
        bcs  L1461                      ; 145F  B0 00

L1461:
        rts                             ; 1461  60

; CMD_GET (menu 5): load C1<name> then C2<name> (both absolute LOADs)
CMD_GET:
        lda  #<MSG_START_GET            ; 1462  A9 16
        sta  PTR1                       ; 1464  85 FB
        lda  #>MSG_START_GET            ; 1466  A9 11
        sta  PTR1H                      ; 1468  85 FC
        jsr  PRINT_LINE                 ; 146A  20 0B 1B
        jsr  ASK_FILENAME               ; 146D  20 1D 0E
        lda  #$00                       ; 1470  A9 00
        cmp  RESULT                     ; 1472  C5 28
        beq  L147B                      ; 1474  F0 05
        bcs  L147A                      ; 1476  B0 02
        bcc  L147A                      ; 1478  90 00

L147A:
        rts                             ; 147A  60

L147B:
        lda  #$00                       ; 147B  A9 00
        sta  PH_STATE                   ; 147D  8D 0E 65
        ldy  #$00                       ; 1480  A0 00

L1482:
        lda  PFX_C1,y                   ; 1482  B9 06 12
        sta  FN_PREFIX,y                ; 1485  99 DB 11
        iny                             ; 1488  C8
        cpy  #$02                       ; 1489  C0 02
        bne  L1482                      ; 148B  D0 F5
        jsr  BUILD_DOSNAME              ; 148D  20 C0 14
        jsr  DISK_LOAD                  ; 1490  20 3A 16
        lda  #$00                       ; 1493  A9 00
        cmp  RESULT                     ; 1495  C5 28
        beq  L149D                      ; 1497  F0 04
        bcs  L147A                      ; 1499  B0 DF
        bcc  L147A                      ; 149B  90 DD

L149D:
        ldy  #$00                       ; 149D  A0 00

L149F:
        lda  PFX_C2,y                   ; 149F  B9 08 12
        sta  FN_PREFIX,y                ; 14A2  99 DB 11
        iny                             ; 14A5  C8
        cpy  #$02                       ; 14A6  C0 02
        bne  L149F                      ; 14A8  D0 F5
        jsr  BUILD_DOSNAME              ; 14AA  20 C0 14
        jsr  DISK_LOAD                  ; 14AD  20 3A 16
        lda  #$00                       ; 14B0  A9 00
        cmp  RESULT                     ; 14B2  C5 28
        beq  L14BA                      ; 14B4  F0 04
        bcs  L14BF                      ; 14B6  B0 07
        bcc  L14BF                      ; 14B8  90 05

L14BA:
        lda  #$01                       ; 14BA  A9 01
        sta  PH_STATE                   ; 14BC  8D 0E 65

L14BF:
        rts                             ; 14BF  60

; BUILD_DOSNAME: DOSNAME = FN_PREFIX + FN_TEXT, DOSNAME_LEN = FN_LEN+2
BUILD_DOSNAME:
        lda  #<FN_TEXT                  ; 14C0  A9 DF
        sta  PTR1                       ; 14C2  85 FB
        lda  #>FN_TEXT                  ; 14C4  A9 11
        sta  PTR1H                      ; 14C6  85 FC
        lda  #<DOSNAME                  ; 14C8  A9 F3
        sta  PTR2                       ; 14CA  85 FD
        lda  #>DOSNAME                  ; 14CC  A9 11
        sta  PTR2H                      ; 14CE  85 FE
        ldy  #$00                       ; 14D0  A0 00

L14D2:
        lda  FN_PREFIX,y                ; 14D2  B9 DB 11
        sta  (PTR2),y                   ; 14D5  91 FD
        iny                             ; 14D7  C8
        cpy  #$02                       ; 14D8  C0 02
        bne  L14D2                      ; 14DA  D0 F6
        clc                             ; 14DC  18
        lda  #$02                       ; 14DD  A9 02
        adc  PTR2                       ; 14DF  65 FD
        sta  PTR2                       ; 14E1  85 FD
        bcc  L14E7                      ; 14E3  90 02
        inc  PTR2H                      ; 14E5  E6 FE

L14E7:
        ldy  #$00                       ; 14E7  A0 00

L14E9:
        lda  (PTR1),y                   ; 14E9  B1 FB
        sta  (PTR2),y                   ; 14EB  91 FD
        iny                             ; 14ED  C8
        cpy  FN_LEN                     ; 14EE  CC DE 11
        bne  L14E9                      ; 14F1  D0 F6
        lda  FN_LEN                     ; 14F3  AD DE 11
        sta  DOSNAME_LEN                ; 14F6  8D F2 11
        clc                             ; 14F9  18
        lda  #$02                       ; 14FA  A9 02
        adc  DOSNAME_LEN                ; 14FC  6D F2 11
        sta  DOSNAME_LEN                ; 14FF  8D F2 11
        rts                             ; 1502  60

; SCRATCH_FILE: send "S"+chr(8)+":"+DOSNAME to the drive 8 command channel
SCRATCH_FILE:
        jsr  BUILD_DOSNAME              ; 1503  20 C0 14
        jsr  SEND_SCRATCH               ; 1506  20 0B 15
        rts                             ; 1509  60
        .byte $EA                       ; 150A

SEND_SCRATCH:
        ldx  #$10                       ; 150B  A2 10
        jsr  CHKOUT                     ; 150D  20 C9 FF
        lda  #$53                       ; 1510  A9 53  "S" (scratch)
        jsr  CHROUT                     ; 1512  20 D2 FF
        lda  #$08                       ; 1515  A9 08
        jsr  CHROUT                     ; 1517  20 D2 FF
        lda  #$3A                       ; 151A  A9 3A  ":"
        jsr  CHROUT                     ; 151C  20 D2 FF
        ldy  #$00                       ; 151F  A0 00

L1521:
        lda  DOSNAME,y                  ; 1521  B9 F3 11
        jsr  CHROUT                     ; 1524  20 D2 FF
        iny                             ; 1527  C8
        cpy  DOSNAME_LEN                ; 1528  CC F2 11
        bne  L1521                      ; 152B  D0 F4
        jsr  CLRCHN                     ; 152D  20 CC FF
        rts                             ; 1530  60
        .byte $C8,$C0,$02,$D0,$F6,$18,$A9,$02,$65,$FD,$85,$FD,$90,$02,$E6,$FE; 1531
        .byte $A0,$00,$B1,$FB,$91,$FD,$C8,$CC,$DE,$11,$D0,$F6,$AD,$DE,$11,$8D; 1541
        .byte $F2,$11,$18,$A9,$05,$6D,$F2,$11,$8D,$F2,$11,$60; 1551

; Menu 7 = CRUNCH: handled by COEDIT ($3CA1 swap-disk prompt, then $20DF)
CMD_CRUNCH:
        lda  #<MSG_START_CRUNCH         ; 155D  A9 79
        sta  PTR1                       ; 155F  85 FB
        lda  #>MSG_START_CRUNCH         ; 1561  A9 11
        sta  PTR1H                      ; 1563  85 FC
        jsr  PRINT_LINE                 ; 1565  20 0B 1B
        lda  #$00                       ; 1568  A9 00
        cmp  PH_STATE                   ; 156A  CD 0E 65
        beq  L1573                      ; 156D  F0 04
        bcs  L157F                      ; 156F  B0 0E
        bcc  L157F                      ; 1571  90 0C

L1573:
        lda  #<MSG_NO_FILE              ; 1573  A9 79
        sta  PTR1                       ; 1575  85 FB
        lda  #>MSG_NO_FILE              ; 1577  A9 10
        sta  PTR1H                      ; 1579  85 FC
        jsr  PRINT_LINE                 ; 157B  20 0B 1B

L157E:
        rts                             ; 157E  60

L157F:
        jsr  ENSURE_EDITOR              ; 157F  20 F3 0D
        lda  #$00                       ; 1582  A9 00
        cmp  RESULT                     ; 1584  C5 28
        beq  L158C                      ; 1586  F0 04
        bcs  L157E                      ; 1588  B0 F4
        bcc  L157E                      ; 158A  90 F2

L158C:
        jsr  ED_SWAP_PROMPT             ; 158C  20 A1 3C  COEDIT: swap-disk prompt
        jsr  ED_CRUNCH                  ; 158F  20 DF 20  COEDIT: CRUNCH entry
        rts                             ; 1592  60

; BUILD_SEQ_FCB: copy a 49-byte FCB template from (PTR1) to SEQ_FCB and
; build its file name as  DOSNAME,<type>,<mode>"  (e.g. CSPROG,S,R").
; RESULT ($28) supplies the mode when the type is 'S'.
BUILD_SEQ_FCB:
        ldy  #$00                       ; 1593  A0 00

L1595:
        lda  (PTR1),y                   ; 1595  B1 FB
        sta  SEQ_FCB,y                  ; 1597  99 E3 19
        iny                             ; 159A  C8
        cpy  #$31                       ; 159B  C0 31
        bne  L1595                      ; 159D  D0 F6
        ldy  #$00                       ; 159F  A0 00

L15A1:
        lda  DOSNAME,y                  ; 15A1  B9 F3 11
        sta  SEQ_FCB_NAMEBUF,y          ; 15A4  99 FB 19
        iny                             ; 15A7  C8
        cpy  DOSNAME_LEN                ; 15A8  CC F2 11
        bne  L15A1                      ; 15AB  D0 F4
        lda  #<SEQ_FCB_NAMEBUF          ; 15AD  A9 FB
        sta  PTR2                       ; 15AF  85 FD
        lda  #>SEQ_FCB_NAMEBUF          ; 15B1  A9 19
        sta  PTR2H                      ; 15B3  85 FE
        lda  PTR2                       ; 15B5  A5 FD
        sta  SEQ_FCB_NAME               ; 15B7  8D E9 19
        lda  PTR2H                      ; 15BA  A5 FE
        sta  D19EA                      ; 15BC  8D EA 19
        clc                             ; 15BF  18
        lda  DOSNAME_LEN                ; 15C0  AD F2 11
        adc  PTR2                       ; 15C3  65 FD
        sta  PTR2                       ; 15C5  85 FD
        bcc  L15CB                      ; 15C7  90 02
        inc  PTR2H                      ; 15C9  E6 FE

L15CB:
        ldy  #$00                       ; 15CB  A0 00

L15CD:
        lda  K_COMMA,y                  ; 15CD  B9 A7 0F
        sta  (PTR2),y                   ; 15D0  91 FD
        iny                             ; 15D2  C8
        cpy  #$01                       ; 15D3  C0 01
        bne  L15CD                      ; 15D5  D0 F6
        inc  PTR2                       ; 15D7  E6 FD
        bne  L15DD                      ; 15D9  D0 02
        inc  PTR2H                      ; 15DB  E6 FE

L15DD:
        ldy  #$00                       ; 15DD  A0 00

L15DF:
        lda  SEQ_FCB_TYPE,y             ; 15DF  B9 ED 19
        sta  (PTR2),y                   ; 15E2  91 FD
        iny                             ; 15E4  C8
        cpy  #$01                       ; 15E5  C0 01
        bne  L15DF                      ; 15E7  D0 F6
        inc  PTR2                       ; 15E9  E6 FD
        bne  L15EF                      ; 15EB  D0 02
        inc  PTR2H                      ; 15ED  E6 FE

L15EF:
        ldy  #$00                       ; 15EF  A0 00

L15F1:
        lda  K_COMMA,y                  ; 15F1  B9 A7 0F
        sta  (PTR2),y                   ; 15F4  91 FD
        iny                             ; 15F6  C8
        cpy  #$01                       ; 15F7  C0 01
        bne  L15F1                      ; 15F9  D0 F6
        inc  PTR2                       ; 15FB  E6 FD
        bne  L1601                      ; 15FD  D0 02
        inc  PTR2H                      ; 15FF  E6 FE

L1601:
        lda  SEQ_FCB_TYPE               ; 1601  AD ED 19
        cmp  #$53                       ; 1604  C9 53
        beq  L161B                      ; 1606  F0 13
        bcs  L160C                      ; 1608  B0 02
        bcc  L160C                      ; 160A  90 00

L160C:
        ldy  #$00                       ; 160C  A0 00

L160E:
        lda  SEQ_FCB_MODE,y             ; 160E  B9 E7 19
        sta  (PTR2),y                   ; 1611  91 FD
        iny                             ; 1613  C8
        cpy  #$01                       ; 1614  C0 01
        bne  L160E                      ; 1616  D0 F6
        jmp  L1627                      ; 1618  4C 27 16

L161B:
        ldy  #$00                       ; 161B  A0 00

L161D:
        lda  a:RESULT,y                 ; 161D  B9 28 00
        sta  (PTR2),y                   ; 1620  91 FD
        iny                             ; 1622  C8
        cpy  #$01                       ; 1623  C0 01
        bne  L161D                      ; 1625  D0 F6

L1627:
        inc  PTR2                       ; 1627  E6 FD
        bne  L162D                      ; 1629  D0 02
        inc  PTR2H                      ; 162B  E6 FE

L162D:
        ldy  #$00                       ; 162D  A0 00

L162F:
        lda  K_QUOTE,y                  ; 162F  B9 9E 0F
        sta  (PTR2),y                   ; 1632  91 FD
        iny                             ; 1634  C8
        cpy  #$01                       ; 1635  C0 01
        bne  L162F                      ; 1637  D0 F6
        rts                             ; 1639  60

; DISK_LOAD: LOAD DOSNAME from drive 8 to its stored address (SA 1)
DISK_LOAD:
        jsr  DISK_SETUP                 ; 163A  20 79 16
        lda  #$00                       ; 163D  A9 00
        jsr  LOAD                       ; 163F  20 D5 FF
        jsr  DISK_RESULT                ; 1642  20 52 16
        rts                             ; 1645  60

; DISK_SAVE: SAVE (PTR1) .. PTR2-1 as DOSNAME on drive 8
DISK_SAVE:
        jsr  DISK_SETUP                 ; 1646  20 79 16
        lda  #$FB                       ; 1649  A9 FB  start address is in PTR1 ($FB)
        ldx  PTR2                       ; 164B  A6 FD
        ldy  PTR2H                      ; 164D  A4 FE
        jsr  SAVE                       ; 164F  20 D8 FF

DISK_RESULT:
        bcs  DISK_FAIL                  ; 1652  B0 05
        lda  #$00                       ; 1654  A9 00
        sta  RESULT                     ; 1656  85 28
        rts                             ; 1658  60

DISK_FAIL:
        ldx  #$07                       ; 1659  A2 07
        jsr  IO_ERROR                   ; 165B  20 B3 0C

; Show the drive status line
SHOW_DOS_STATUS:
        lda  #<K_CR                     ; 165E  A9 A5
        sta  PTR1                       ; 1660  85 FB
        lda  #>K_CR                     ; 1662  A9 0F
        sta  PTR1H                      ; 1664  85 FC
        jsr  PRINT_LINE                 ; 1666  20 0B 1B
        lda  #<DOS_STATUS_TXT           ; 1669  A9 47
        sta  PTR1                       ; 166B  85 FB
        lda  #>DOS_STATUS_TXT           ; 166D  A9 0B
        sta  PTR1H                      ; 166F  85 FC
        jsr  PRINT_LINE                 ; 1671  20 0B 1B
        lda  #$01                       ; 1674  A9 01
        sta  RESULT                     ; 1676  85 28
        rts                             ; 1678  60

; DISK_SETUP: SETLFS 16,8,1 and SETNAM DOSNAME
DISK_SETUP:
        lda  #$08                       ; 1679  A9 08
        sta  IOB                        ; 167B  8D 35 0B
        sta  IOB_DRIVE                  ; 167E  8D 40 0B
        jmp  DISK_SETNAM                ; 1681  4C 84 16

DISK_SETNAM:
        lda  #$10                       ; 1684  A9 10  LFN 16, device 8, SA 1 (LOAD to stored address)
        ldx  #$08                       ; 1686  A2 08
        ldy  #$01                       ; 1688  A0 01
        jsr  SETLFS                     ; 168A  20 BA FF
        lda  DOSNAME_LEN                ; 168D  AD F2 11
        ldx  #<DOSNAME                  ; 1690  A2 F3
        ldy  #>DOSNAME                  ; 1692  A0 11
        jsr  SETNAM                     ; 1694  20 BD FF
        rts                             ; 1697  60
WORK_1698:
        .byte $CC,$00,$00,$00,$00       ; 1698

; ----------------------------------------------------------------------
;  LINE_HDR: work copy of the 6-byte header of the current source line
;  record  {type, BCD line number (3), link (2)}.  Record types:
;    01 comment/free text (body = raw text + CR)   02 tokenised line
;    03 end of program   04 list head (at $6514)   07 deleted line
;  The tokeniser builds a new line body in LINE_BODY; CORD keeps the header
;  of the line it is executing here (LINE_LINK = where to go next).
;  (Initial contents are leftovers.)
; ----------------------------------------------------------------------
LINE_HDR:
        .byte $B0                       ; 169D
LINE_NUM:
        .byte $16,$20,$75               ; 169E
LINE_LINK:
        .byte $00,$00                   ; 16A1
LINE_BODY:
        .byte $08,$20,$82,$16,$B0,$03,$60,$38,$60,$BD,$80,$08,$99,$08,$09,$E8; 16A3
        .byte $D0,$DC,$A9,$20,$99,$08,$09,$D0,$D5,$A9,$00,$8D,$6C,$08,$8D,$6D; 16B3
        .byte $08,$A9,$FC,$2D,$75,$08,$8D,$75,$08,$EC,$77,$08,$F0,$05,$90,$03; 16C3
        .byte $4C,$1E,$19,$20,$24,$19,$B0,$F8,$A0,$2B,$C9,$2D,$D0,$03,$A0,$2D; 16D3
        .byte $E8,$8C,$55,$08,$EC,$77,$08,$F0,$02,$B0,$E5,$A9,$00,$8D,$78,$08; 16E3
        .byte $8D,$79,$08,$20,$24,$19,$B0,$D8,$C9,$3C,$D0,$06,$EE,$78,$08,$4C; 16F3
        .byte $0C,$17,$C9,$3E           ; 1703
LINE_BODY_LEN:
        .byte $00,$0B,$EE,$79,$08,$E8,$EC; 1707

; Set to 1 when the user answers ASK_ABORT with RETURN
USER_ABORT:
        .byte $77                       ; 170E
K_WORD_0:
        .byte $00,$00                   ; 170F
K_WORD_1:
        .byte $01,$00                   ; 1711
K_WORD_9999:
        .byte $0F,$27,$82,$00,$00       ; 1713
SCAN_PTR:
        .byte $00,$00                   ; 1718
LIB_FLAG_171A:
        .byte $0A                       ; 171A

FATAL_KBD:
        brk                             ; 171B  00

FATAL_SCREEN:
        brk                             ; 171C  00
        .byte $00                       ; 171D

; ----------------------------------------------------------------------
;  IO_RESET: CLALL, then reopen keyboard and screen (and the printer if
;  PRINT-ON is active).  Failure here is fatal (BRK).
; ----------------------------------------------------------------------
IO_RESET:
        jsr  CLALL                      ; 171E  20 E7 FF
        lda  #$00                       ; 1721  A9 00
        sta  IO_INITED                  ; 1723  8D 41 0B
        ldx  #<FCB_KBD                  ; 1726  A2 B5
        ldy  #>FCB_KBD                  ; 1728  A0 0E
        jsr  IO_OPEN                    ; 172A  20 BB 0B
        bcs  FATAL_KBD                  ; 172D  B0 EC
        ldx  #<FCB_SCREEN               ; 172F  A2 C1
        ldy  #>FCB_SCREEN               ; 1731  A0 0E
        jsr  IO_OPEN                    ; 1733  20 BB 0B
        bcs  FATAL_SCREEN               ; 1736  B0 E4
        lda  #$01                       ; 1738  A9 01
        cmp  PRINTER_ON                 ; 173A  CD 41 20
        beq  L1743                      ; 173D  F0 04
        bcs  L1746                      ; 173F  B0 05
        bcc  L1746                      ; 1741  90 03

L1743:
        jsr  PRINTER_OPEN               ; 1743  20 4D 20

L1746:
        rts                             ; 1746  60

; ======================================================================
;  MAIN_INIT - program entry
; ======================================================================
MAIN_INIT:
        lda  #$03                       ; 1747  A9 03
        sta  END_REC_TYPE               ; 1749  8D 5A 1F
        lda  #$00                       ; 174C  A9 00
        sta  PRINTER_ON                 ; 174E  8D 41 20
        jsr  IO_RESET                   ; 1751  20 1E 17
        ldy  #$00                       ; 1754  A0 00
        lda  K_ZERO                     ; 1756  AD A2 0F

L1759:
        sta  NUMBUF,y                   ; 1759  99 7B 0F
        iny                             ; 175C  C8
        cpy  #$12                       ; 175D  C0 12
        bne  L1759                      ; 175F  D0 F8
        lda  #$00                       ; 1761  A9 00  PH_STATE := 0 (no program)
        sta  PH_STATE                   ; 1763  8D 0E 65
        lda  #$00                       ; 1766  A9 00
        sta  IMPORT_ACTIVE              ; 1768  8D D7 11
        lda  #$00                       ; 176B  A9 00
        sta  USER_ABORT                 ; 176D  8D 0E 17
        lda  #$00                       ; 1770  A9 00
        sta  CUR_OVERLAY                ; 1772  8D AF 0E
        lda  #$00                       ; 1775  A9 00
        sta  PH_STATUS                  ; 1777  8D 03 65
        lda  #$00                       ; 177A  A9 00
        sta  LIB_FLAG_171A              ; 177C  8D 1A 17
        lda  K_CR                       ; 177F  AD A5 0F
        sta  WORK_0F7A                  ; 1782  8D 7A 0F
        lda  K_CR                       ; 1785  AD A5 0F
        sta  D0F29                      ; 1788  8D 29 0F
        lda  #<MSG_TITLE                ; 178B  A9 B2
        sta  PTR1                       ; 178D  85 FB
        lda  #>MSG_TITLE                ; 178F  A9 0F
        sta  PTR1H                      ; 1791  85 FC
        jsr  PRINT_LINE                 ; 1793  20 0B 1B
        lda  #<MSG_COPYRIGHT            ; 1796  A9 D5
        sta  PTR1                       ; 1798  85 FB
        lda  #>MSG_COPYRIGHT            ; 179A  A9 0F
        sta  PTR1H                      ; 179C  85 FC
        jsr  PRINT_LINE                 ; 179E  20 0B 1B
        jmp  MENU_PROMPT                ; 17A1  4C B2 17

; ----------------------------------------------------------------------
;  MAIN_MENU: reset I/O, show the menu, read a line and dispatch on the
;  first word through MENU_TABLE.
; ----------------------------------------------------------------------
MAIN_MENU:
        jsr  IO_RESET                   ; 17A4  20 1E 17
        lda  #<K_CR                     ; 17A7  A9 A5
        sta  PTR1                       ; 17A9  85 FB
        lda  #>K_CR                     ; 17AB  A9 0F
        sta  PTR1H                      ; 17AD  85 FC
        jsr  PRINT_LINE                 ; 17AF  20 0B 1B

MENU_PROMPT:
        lda  #<MSG_MENU1                ; 17B2  A9 FA
        sta  PTR1                       ; 17B4  85 FB
        lda  #>MSG_MENU1                ; 17B6  A9 0F
        sta  PTR1H                      ; 17B8  85 FC
        jsr  PRINT_LINE_RAM             ; 17BA  20 8D 0B
        lda  #<MSG_MENU2                ; 17BD  A9 46
        sta  PTR1                       ; 17BF  85 FB
        lda  #>MSG_MENU2                ; 17C1  A9 10
        sta  PTR1H                      ; 17C3  85 FC
        jsr  PRINT_LINE                 ; 17C5  20 0B 1B
        jsr  INPUT_LINE                 ; 17C8  20 49 1B
        jsr  PARSE_QUOTED               ; 17CB  20 58 12
        lda  #<MENU_TABLE               ; 17CE  A9 27
        sta  PTR1                       ; 17D0  85 FB
        lda  #>MENU_TABLE               ; 17D2  A9 12
        sta  PTR1H                      ; 17D4  85 FC
        jsr  KEY_LOOKUP                 ; 17D6  20 E9 17
        lda  #$01                       ; 17D9  A9 01
        cmp  RESULT                     ; 17DB  C5 28
        beq  L17E3                      ; 17DD  F0 04
        bcs  DISPATCH                   ; 17DF  B0 05
        bcc  DISPATCH                   ; 17E1  90 03

L17E3:
        jmp  MAIN_MENU                  ; 17E3  4C A4 17

DISPATCH:
        jmp  (PTR2)                     ; 17E6  6C FD 00  JMP (PTR2) - handler from KEY_LOOKUP

; ----------------------------------------------------------------------
;  KEY_LOOKUP: find the first word of INBUF in a keyword table.
;    in : (PTR1) -> table {len, text..., handler.w}... $FF
;    out: RESULT=0 and PTR2 ($FD) = handler address   -> caller does
;         JMP (PTR2);   RESULT=1 + "**INVALID ENTRY" if not found.
;  Used by the main menu, the editor and the debugger.
; ----------------------------------------------------------------------
KEY_LOOKUP:
        ldy  #$00                       ; 17E9  A0 00

L17EB:
        lda  (PTR1),y                   ; 17EB  B1 FB
        sta  a:RESULT,y                 ; 17ED  99 28 00
        iny                             ; 17F0  C8
        cpy  #$01                       ; 17F1  C0 01
        bne  L17EB                      ; 17F3  D0 F6
        lda  K1257                      ; 17F5  AD 57 12
        cmp  RESULT                     ; 17F8  C5 28
        beq  KEY_NOT_FOUND              ; 17FA  F0 5C
        bcs  L1800                      ; 17FC  B0 02
        bcc  L1800                      ; 17FE  90 00

L1800:
        lda  NAME_LEN                   ; 1800  AD E6 1F
        cmp  RESULT                     ; 1803  C5 28
        beq  L180B                      ; 1805  F0 04
        bcs  KEY_NEXT                   ; 1807  B0 38
        bcc  KEY_NEXT                   ; 1809  90 36

L180B:
        inc  PTR1                       ; 180B  E6 FB
        bne  L1811                      ; 180D  D0 02
        inc  PTR1H                      ; 180F  E6 FC

L1811:
        ldy  #$00                       ; 1811  A0 00

L1813:
        lda  (PTR1),y                   ; 1813  B1 FB
        cmp  NAME_TEXT,y                ; 1815  D9 E7 1F
        beq  L181E                      ; 1818  F0 04
        bcs  L1843                      ; 181A  B0 27
        bcc  L1843                      ; 181C  90 25

L181E:
        iny                             ; 181E  C8
        cpy  RESULT                     ; 181F  C4 28
        bne  L1813                      ; 1821  D0 F0
        beq  L1825                      ; 1823  F0 00

L1825:
        clc                             ; 1825  18
        lda  RESULT                     ; 1826  A5 28
        adc  PTR1                       ; 1828  65 FB
        sta  PTR1                       ; 182A  85 FB
        bcc  KEY_FOUND                  ; 182C  90 02
        inc  PTR1H                      ; 182E  E6 FC

KEY_FOUND:
        ldy  #$00                       ; 1830  A0 00

L1832:
        lda  (PTR1),y                   ; 1832  B1 FB
        sta  a:PTR2,y                   ; 1834  99 FD 00
        iny                             ; 1837  C8
        cpy  #$02                       ; 1838  C0 02
        bne  L1832                      ; 183A  D0 F6
        lda  #$00                       ; 183C  A9 00
        sta  RESULT                     ; 183E  85 28
        rts                             ; 1840  60

KEY_NEXT:
        inc  RESULT                     ; 1841  E6 28

L1843:
        clc                             ; 1843  18
        lda  #$02                       ; 1844  A9 02
        adc  RESULT                     ; 1846  65 28
        sta  RESULT                     ; 1848  85 28
        clc                             ; 184A  18
        lda  RESULT                     ; 184B  A5 28
        adc  PTR1                       ; 184D  65 FB
        sta  PTR1                       ; 184F  85 FB
        bcc  L1855                      ; 1851  90 02
        inc  PTR1H                      ; 1853  E6 FC

L1855:
        jmp  KEY_LOOKUP                 ; 1855  4C E9 17

KEY_NOT_FOUND:
        lda  #<MSG_INVALID              ; 1858  A9 69
        sta  PTR1                       ; 185A  85 FB
        lda  #>MSG_INVALID              ; 185C  A9 10
        sta  PTR1H                      ; 185E  85 FC
        jsr  PRINT_LINE                 ; 1860  20 0B 1B
        lda  #$01                       ; 1863  A9 01
        sta  RESULT                     ; 1865  85 28
        rts                             ; 1867  60

; Menu handlers
M_EDIT:
        jmp  CMD_EDIT                   ; 1868  4C ED 12

M_RUN:
        lda  #$00                       ; 186B  A9 00
        sta  DEBUG_MODE                 ; 186D  8D B0 0E
        jmp  CMD_RUN                    ; 1870  4C 63 19

M_DEBUG:
        lda  #$01                       ; 1873  A9 01
        sta  DEBUG_MODE                 ; 1875  8D B0 0E
        jmp  CMD_RUN                    ; 1878  4C 63 19

M_IMPORT:
        jsr  CMD_IMPORT                 ; 187B  20 42 19
        jmp  MAIN_MENU                  ; 187E  4C A4 17

M_GET:
        jsr  CMD_GET                    ; 1881  20 62 14
        jmp  MAIN_MENU                  ; 1884  4C A4 17

M_NEWPROG:
        jmp  CMD_NEWPROG                ; 1887  4C 06 13

M_CRUNCH:
        jsr  CMD_CRUNCH                 ; 188A  20 5D 15
        jmp  MAIN_MENU                  ; 188D  4C A4 17

M_PRINT_ON:
        jsr  CMD_PRINT_ON               ; 1890  20 42 20
        jmp  MAIN_MENU                  ; 1893  4C A4 17

M_PRINT_OFF:
        jsr  CMD_PRINT_OFF              ; 1896  20 5D 20
        jmp  MAIN_MENU                  ; 1899  4C A4 17

M_SAVE:
        jsr  CMD_SAVE                   ; 189C  20 80 13
        jmp  MAIN_MENU                  ; 189F  4C A4 17

M_NEWNAME:
        lda  #$00                       ; 18A2  A9 00
        cmp  PH_STATE                   ; 18A4  CD 0E 65
        beq  L18AD                      ; 18A7  F0 04
        bcs  L18B3                      ; 18A9  B0 08
        bcc  L18B3                      ; 18AB  90 06

L18AD:
        jsr  SAY_NO_FILE                ; 18AD  20 96 13
        jmp  MAIN_MENU                  ; 18B0  4C A4 17

L18B3:
        jsr  ASK_FILENAME               ; 18B3  20 1D 0E
        lda  #$02                       ; 18B6  A9 02
        sta  PH_STATE                   ; 18B8  8D 0E 65
        jmp  MAIN_MENU                  ; 18BB  4C A4 17

; ----------------------------------------------------------------------
;  Compiler chain.  RUN_COSYN loads COSYN (pass 1) and enters it at $20D8.
;  When a pass finishes it calls COMPILE_NEXT: after COSYNP (pass 2) has
;  run, or if the program is already compiled, continue at AFTER_COMPILE
;  (set by the caller); otherwise load COSYNP and enter it.
; ----------------------------------------------------------------------
RUN_COSYN:
        lda  #<OVL_COSYN                ; 18BE  A9 15
        sta  PTR1                       ; 18C0  85 FB
        lda  #>OVL_COSYN                ; 18C2  A9 12
        sta  PTR1H                      ; 18C4  85 FC
        jsr  LOAD_OVERLAY               ; 18C6  20 1E 19
        lda  #$00                       ; 18C9  A9 00
        cmp  RESULT                     ; 18CB  C5 28
        beq  L18D6                      ; 18CD  F0 07
        bcs  L18D3                      ; 18CF  B0 02
        bcc  L18D3                      ; 18D1  90 00

L18D3:
        jmp  MAIN_MENU                  ; 18D3  4C A4 17

L18D6:
        lda  #$53                       ; 18D6  A9 53  CUR_OVERLAY = 'S'
        sta  CUR_OVERLAY                ; 18D8  8D AF 0E
        nop                             ; 18DB  EA
        jmp  OVL_ENTRY                  ; 18DC  4C D8 20  enter COSYN

COMPILE_NEXT:
        nop                             ; 18DF  EA
        lda  #$50                       ; 18E0  A9 50
        cmp  CUR_OVERLAY                ; 18E2  CD AF 0E
        beq  COMPILE_DONE               ; 18E5  F0 04
        bcs  L18F1                      ; 18E7  B0 08
        bcc  L18F1                      ; 18E9  90 06

COMPILE_DONE:
        nop                             ; 18EB  EA
        jmp  (AFTER_COMPILE)            ; 18EC  6C EF 18
AFTER_COMPILE:
        .byte $00                       ; 18EF
D18F0:
        .byte $00                       ; 18F0

L18F1:
        nop                             ; 18F1  EA
        lda  #$01                       ; 18F2  A9 01
        cmp  PH_STATUS                  ; 18F4  CD 03 65
        beq  COMPILE_DONE               ; 18F7  F0 F2
        bcs  RUN_COSYNP                 ; 18F9  B0 02
        bcc  RUN_COSYNP                 ; 18FB  90 00

RUN_COSYNP:
        lda  #<OVL_COSYNP               ; 18FD  A9 1B
        sta  PTR1                       ; 18FF  85 FB
        lda  #>OVL_COSYNP               ; 1901  A9 12
        sta  PTR1H                      ; 1903  85 FC
        jsr  LOAD_OVERLAY               ; 1905  20 1E 19
        lda  #$00                       ; 1908  A9 00
        cmp  RESULT                     ; 190A  C5 28
        beq  L1915                      ; 190C  F0 07
        bcs  L1912                      ; 190E  B0 02
        bcc  L1912                      ; 1910  90 00

L1912:
        jmp  MAIN_MENU                  ; 1912  4C A4 17

L1915:
        lda  #$50                       ; 1915  A9 50  CUR_OVERLAY = 'P'
        sta  CUR_OVERLAY                ; 1917  8D AF 0E
        nop                             ; 191A  EA
        jmp  OVL_ENTRY                  ; 191B  4C D8 20  enter COSYNP

; ----------------------------------------------------------------------
;  LOAD_OVERLAY: (PTR1) -> length-prefixed file name.  Loads it into the
;  overlay area; RESULT=0 on success.  The caller sets CUR_OVERLAY.
; ----------------------------------------------------------------------
LOAD_OVERLAY:
        ldy  #$00                       ; 191E  A0 00

L1920:
        lda  (PTR1),y                   ; 1920  B1 FB
        sta  DOSNAME_LEN,y              ; 1922  99 F2 11
        iny                             ; 1925  C8
        cpy  #$13                       ; 1926  C0 13
        bne  L1920                      ; 1928  D0 F6
        lda  #$00                       ; 192A  A9 00
        sta  CUR_OVERLAY                ; 192C  8D AF 0E
        jsr  DISK_LOAD                  ; 192F  20 3A 16
        rts                             ; 1932  60

DISK_ERROR:
        jsr  SHOW_DOS_STATUS            ; 1933  20 5E 16
        lda  #<MSG_DISK_ERROR           ; 1936  A9 6C
        sta  PTR1                       ; 1938  85 FB
        lda  #>MSG_DISK_ERROR           ; 193A  A9 11
        sta  PTR1H                      ; 193C  85 FC
        jsr  PRINT_LINE                 ; 193E  20 0B 1B
        rts                             ; 1941  60

; CMD_IMPORT ("CRIP"): ask for a name, load COEDIT, prompt for a disk
; swap, then COEDIT reads source text from the SEQ file CS<name>.
CMD_IMPORT:
        jsr  ASK_FILENAME               ; 1942  20 1D 0E
        lda  #$00                       ; 1945  A9 00
        cmp  RESULT                     ; 1947  C5 28
        beq  L194F                      ; 1949  F0 04
        bcs  L1962                      ; 194B  B0 15
        bcc  L1962                      ; 194D  90 13

L194F:
        jsr  ENSURE_EDITOR              ; 194F  20 F3 0D
        lda  #$00                       ; 1952  A9 00
        cmp  RESULT                     ; 1954  C5 28
        beq  L195C                      ; 1956  F0 04
        bcs  L1962                      ; 1958  B0 08
        bcc  L1962                      ; 195A  90 06

L195C:
        jsr  ED_SWAP_PROMPT             ; 195C  20 A1 3C  COEDIT: swap-disk prompt
        jsr  ED_IMPORT                  ; 195F  20 71 21  COEDIT: import entry

L1962:
        rts                             ; 1962  60

; ----------------------------------------------------------------------
;  CMD_RUN (menu 2/3): compile if necessary (COSYN -> COSYNP), offer to
;  save, then load CORD (run-time / debugger) and enter it at $20D8.
; ----------------------------------------------------------------------
CMD_RUN:
        lda  #$00                       ; 1963  A9 00
        cmp  PH_STATE                   ; 1965  CD 0E 65
        beq  L196E                      ; 1968  F0 04
        bcs  L197C                      ; 196A  B0 10
        bcc  L197C                      ; 196C  90 0E

L196E:
        lda  #<MSG_NO_FILE              ; 196E  A9 79
        sta  PTR1                       ; 1970  85 FB
        lda  #>MSG_NO_FILE              ; 1972  A9 10
        sta  PTR1H                      ; 1974  85 FC
        jsr  PRINT_LINE                 ; 1976  20 0B 1B

L1979:
        jmp  MAIN_MENU                  ; 1979  4C A4 17

L197C:
        lda  #$00                       ; 197C  A9 00
        cmp  PH_STATUS                  ; 197E  CD 03 65
        beq  L1992                      ; 1981  F0 0F
        bcs  L1987                      ; 1983  B0 02
        bcc  L1987                      ; 1985  90 00

L1987:
        lda  #$01                       ; 1987  A9 01
        cmp  PH_STATUS                  ; 1989  CD 03 65
        beq  L1992                      ; 198C  F0 04
        bcs  START_CORD                 ; 198E  B0 2A
        bcc  START_CORD                 ; 1990  90 28

L1992:
        lda  #<RUN_AFTER_COMPILE        ; 1992  A9 9F
        sta  AFTER_COMPILE              ; 1994  8D EF 18
        lda  #>RUN_AFTER_COMPILE        ; 1997  A9 19
        sta  D18F0                      ; 1999  8D F0 18
        jmp  RUN_COSYN                  ; 199C  4C BE 18

RUN_AFTER_COMPILE:
        lda  #$02                       ; 199F  A9 02
        cmp  PH_STATUS                  ; 19A1  CD 03 65
        beq  L19AD                      ; 19A4  F0 07
        bcs  L1979                      ; 19A6  B0 D1
        bcc  L1979                      ; 19A8  90 CF

L19AA:
        jmp  MAIN_MENU                  ; 19AA  4C A4 17

L19AD:
        jsr  ASK_SAVE_FIRST             ; 19AD  20 42 13
        lda  #$00                       ; 19B0  A9 00
        cmp  RESULT                     ; 19B2  C5 28
        beq  START_CORD                 ; 19B4  F0 04
        bcs  L19AA                      ; 19B6  B0 F2
        bcc  L19AA                      ; 19B8  90 F0

START_CORD:
        lda  #$44                       ; 19BA  A9 44
        cmp  CUR_OVERLAY                ; 19BC  CD AF 0E
        beq  L19DA                      ; 19BF  F0 19
        bcs  L19C5                      ; 19C1  B0 02
        bcc  L19C5                      ; 19C3  90 00

L19C5:
        lda  #<OVL_CORD                 ; 19C5  A9 22
        sta  PTR1                       ; 19C7  85 FB
        lda  #>OVL_CORD                 ; 19C9  A9 12
        sta  PTR1H                      ; 19CB  85 FC
        jsr  LOAD_OVERLAY               ; 19CD  20 1E 19
        lda  #$00                       ; 19D0  A9 00
        cmp  RESULT                     ; 19D2  C5 28
        beq  L19DA                      ; 19D4  F0 04
        bcs  L19AA                      ; 19D6  B0 D2
        bcc  L19AA                      ; 19D8  90 D0

L19DA:
        lda  #$44                       ; 19DA  A9 44  CUR_OVERLAY = 'D'
        sta  CUR_OVERLAY                ; 19DC  8D AF 0E
        nop                             ; 19DF  EA
        jmp  OVL_ENTRY                  ; 19E0  4C D8 20  enter CORD

; 49-byte FCB built by BUILD_SEQ_FCB (contents shown are leftovers)
SEQ_FCB:
        .byte $AD,$75,$00,$00           ; 19E3
SEQ_FCB_MODE:
        .byte $00,$00                   ; 19E7
SEQ_FCB_NAME:
        .byte $00                       ; 19E9
D19EA:
        .byte $00,$00,$00               ; 19EA
SEQ_FCB_TYPE:
        .byte $E8,$CE,$56,$08,$F0,$03,$00,$00,$00,$00,$60,$A5,$0E,$85; 19ED
SEQ_FCB_NAMEBUF:
        .byte $16,$A5,$0F,$85,$17,$AD,$4D,$08,$85,$1B,$AD,$4E,$08,$0A,$26,$1B; 19FB
        .byte $0A,$26,$1B,$0A,$26,$1B,$18,$65,$16; 1A0B

; RJUST_DIGITS: write 5 '0's at (PTR2) and copy RESULT ($28) characters
; from (PTR1) right-justified into them.
RJUST_DIGITS:
        ldy  #$00                       ; 1A14  A0 00
        lda  #$30                       ; 1A16  A9 30

L1A18:
        sta  (PTR2),y                   ; 1A18  91 FD
        iny                             ; 1A1A  C8
        cpy  #$05                       ; 1A1B  C0 05
        bne  L1A18                      ; 1A1D  D0 F9
        clc                             ; 1A1F  18
        lda  #$05                       ; 1A20  A9 05
        adc  PTR2                       ; 1A22  65 FD
        sta  PTR2                       ; 1A24  85 FD
        bcc  L1A2A                      ; 1A26  90 02
        inc  PTR2H                      ; 1A28  E6 FE

L1A2A:
        clc                             ; 1A2A  18
        lda  RESULT                     ; 1A2B  A5 28
        adc  PTR1                       ; 1A2D  65 FB
        sta  PTR1                       ; 1A2F  85 FB
        bcc  L1A35                      ; 1A31  90 02
        inc  PTR1H                      ; 1A33  E6 FC

L1A35:
        lda  PTR1                       ; 1A35  A5 FB
        bne  L1A3B                      ; 1A37  D0 02
        dec  PTR1H                      ; 1A39  C6 FC

L1A3B:
        dec  PTR1                       ; 1A3B  C6 FB

L1A3D:
        ldy  #$00                       ; 1A3D  A0 00

L1A3F:
        lda  (PTR1),y                   ; 1A3F  B1 FB
        sta  (PTR2),y                   ; 1A41  91 FD
        iny                             ; 1A43  C8
        cpy  #$01                       ; 1A44  C0 01
        bne  L1A3F                      ; 1A46  D0 F7
        lda  PTR1                       ; 1A48  A5 FB
        bne  L1A4E                      ; 1A4A  D0 02
        dec  PTR1H                      ; 1A4C  C6 FC

L1A4E:
        dec  PTR1                       ; 1A4E  C6 FB
        lda  PTR2                       ; 1A50  A5 FD
        bne  L1A56                      ; 1A52  D0 02
        dec  PTR2H                      ; 1A54  C6 FE

L1A56:
        dec  PTR2                       ; 1A56  C6 FD
        dec  RESULT                     ; 1A58  C6 28
        bne  L1A3D                      ; 1A5A  D0 E1
        rts                             ; 1A5C  60

; PACK_BCD3: pack 6 ASCII digits at (PTR1) into 3 BCD bytes at (PTR2)
PACK_BCD3:
        lda  #$03                       ; 1A5D  A9 03
        sta  TMP2A                      ; 1A5F  85 2A

PACK_BCD:
        ldy  #$00                       ; 1A61  A0 00

L1A63:
        lda  (PTR1),y                   ; 1A63  B1 FB
        sta  a:TMP29,y                  ; 1A65  99 29 00
        iny                             ; 1A68  C8
        cpy  #$01                       ; 1A69  C0 01
        bne  L1A63                      ; 1A6B  D0 F6
        asl  TMP29                      ; 1A6D  06 29
        asl  TMP29                      ; 1A6F  06 29
        asl  TMP29                      ; 1A71  06 29
        asl  TMP29                      ; 1A73  06 29
        inc  PTR1                       ; 1A75  E6 FB
        bne  L1A7B                      ; 1A77  D0 02
        inc  PTR1H                      ; 1A79  E6 FC

L1A7B:
        ldy  #$00                       ; 1A7B  A0 00

L1A7D:
        lda  (PTR1),y                   ; 1A7D  B1 FB
        sta  a:RESULT,y                 ; 1A7F  99 28 00
        iny                             ; 1A82  C8
        cpy  #$01                       ; 1A83  C0 01
        bne  L1A7D                      ; 1A85  D0 F6
        inc  PTR1                       ; 1A87  E6 FB
        lda  #$0F                       ; 1A89  A9 0F
        and  RESULT                     ; 1A8B  25 28
        sta  RESULT                     ; 1A8D  85 28
        lda  RESULT                     ; 1A8F  A5 28
        ora  TMP29                      ; 1A91  05 29
        sta  TMP29                      ; 1A93  85 29
        ldy  #$00                       ; 1A95  A0 00

L1A97:
        lda  a:TMP29,y                  ; 1A97  B9 29 00
        sta  (PTR2),y                   ; 1A9A  91 FD
        iny                             ; 1A9C  C8
        cpy  #$01                       ; 1A9D  C0 01
        bne  L1A97                      ; 1A9F  D0 F6
        inc  PTR2                       ; 1AA1  E6 FD
        bne  L1AA7                      ; 1AA3  D0 02
        inc  PTR2H                      ; 1AA5  E6 FE

L1AA7:
        dec  TMP2A                      ; 1AA7  C6 2A
        bne  PACK_BCD                   ; 1AA9  D0 B6
        rts                             ; 1AAB  60

; UNPACK_BCD3: unpack 3 BCD bytes at (PTR1) into 6 ASCII digits at (PTR2)
UNPACK_BCD3:
        lda  #$03                       ; 1AAC  A9 03
        sta  TMP2A                      ; 1AAE  85 2A

L1AB0:
        ldy  #$00                       ; 1AB0  A0 00

L1AB2:
        lda  (PTR1),y                   ; 1AB2  B1 FB
        sta  a:TMP29,y                  ; 1AB4  99 29 00
        iny                             ; 1AB7  C8
        cpy  #$01                       ; 1AB8  C0 01
        bne  L1AB2                      ; 1ABA  D0 F6
        lda  TMP29                      ; 1ABC  A5 29
        sta  RESULT                     ; 1ABE  85 28
        lsr  TMP29                      ; 1AC0  46 29
        lsr  TMP29                      ; 1AC2  46 29
        lsr  TMP29                      ; 1AC4  46 29
        lsr  TMP29                      ; 1AC6  46 29
        lda  K_ZERO                     ; 1AC8  AD A2 0F
        ora  TMP29                      ; 1ACB  05 29
        sta  TMP29                      ; 1ACD  85 29
        ldy  #$00                       ; 1ACF  A0 00

L1AD1:
        lda  a:TMP29,y                  ; 1AD1  B9 29 00
        sta  (PTR2),y                   ; 1AD4  91 FD
        iny                             ; 1AD6  C8
        cpy  #$01                       ; 1AD7  C0 01
        bne  L1AD1                      ; 1AD9  D0 F6
        inc  PTR2                       ; 1ADB  E6 FD
        bne  L1AE1                      ; 1ADD  D0 02
        inc  PTR2H                      ; 1ADF  E6 FE

L1AE1:
        lda  #$0F                       ; 1AE1  A9 0F
        and  RESULT                     ; 1AE3  25 28
        sta  RESULT                     ; 1AE5  85 28
        lda  K_ZERO                     ; 1AE7  AD A2 0F
        ora  RESULT                     ; 1AEA  05 28
        sta  RESULT                     ; 1AEC  85 28
        ldy  #$00                       ; 1AEE  A0 00

L1AF0:
        lda  a:RESULT,y                 ; 1AF0  B9 28 00
        sta  (PTR2),y                   ; 1AF3  91 FD
        iny                             ; 1AF5  C8
        cpy  #$01                       ; 1AF6  C0 01
        bne  L1AF0                      ; 1AF8  D0 F6
        inc  PTR2                       ; 1AFA  E6 FD
        bne  L1B00                      ; 1AFC  D0 02
        inc  PTR2H                      ; 1AFE  E6 FE

L1B00:
        inc  PTR1                       ; 1B00  E6 FB
        bne  L1B06                      ; 1B02  D0 02
        inc  PTR1H                      ; 1B04  E6 FC

L1B06:
        dec  TMP2A                      ; 1B06  C6 2A
        bne  L1AB0                      ; 1B08  D0 A6
        rts                             ; 1B0A  60

; ----------------------------------------------------------------------
;  PRINT_LINE: copy 80 bytes from (PTR1) to OUTBUF and print it on the
;  bottom screen line (and on the printer when PRINT-ON is active).
;  PRINT_OUTBUF: same, without the copy.
;  PORT: replace PLOT with a CR/LF - DOS/65 console is a scrolling terminal.
; ----------------------------------------------------------------------
PRINT_LINE:
        ldy  #$00                       ; 1B0B  A0 00

L1B0D:
        lda  (PTR1),y                   ; 1B0D  B1 FB
        sta  OUTBUF,y                   ; 1B0F  99 2A 0F
        iny                             ; 1B12  C8
        cpy  #$50                       ; 1B13  C0 50
        bne  L1B0D                      ; 1B15  D0 F6

PRINT_OUTBUF:
        clc                             ; 1B17  18
        ldy  #$00                       ; 1B18  A0 00
        ldx  #$18                       ; 1B1A  A2 18
        jsr  PLOT                       ; 1B1C  20 F0 FF  cursor to row 24, column 0
        lda  LINE_LEN                   ; 1B1F  AD 8D 0F
        sta  FCB_SCREEN_LEN             ; 1B22  8D C5 0E
        lda  LINE_LEN_HI                ; 1B25  AD 8E 0F
        sta  D0EC6                      ; 1B28  8D C6 0E
        ldx  #<FCB_SCREEN               ; 1B2B  A2 C1
        ldy  #>FCB_SCREEN               ; 1B2D  A0 0E
        jsr  IO_WRITE                   ; 1B2F  20 6D 0C
        bcs  FATAL_OUTPUT               ; 1B32  B0 50
        lda  #$01                       ; 1B34  A9 01
        cmp  PRINTER_ON                 ; 1B36  CD 41 20
        beq  L1B3F                      ; 1B39  F0 04
        bcs  L1B48                      ; 1B3B  B0 0B
        bcc  L1B48                      ; 1B3D  90 09

L1B3F:
        ldx  #<FCB_PRINTER              ; 1B3F  A2 CD
        ldy  #>FCB_PRINTER              ; 1B41  A0 0E
        jsr  IO_WRITE                   ; 1B43  20 6D 0C
        bcs  FATAL_OUTPUT               ; 1B46  B0 3C

L1B48:
        rts                             ; 1B48  60

; INPUT_LINE: read a line from the keyboard into INBUF, echo a blank
; line, and copy the input to the printer when PRINT-ON is active.
INPUT_LINE:
        ldx  #<FCB_KBD                  ; 1B49  A2 B5
        ldy  #>FCB_KBD                  ; 1B4B  A0 0E
        jsr  IO_READ                    ; 1B4D  20 12 0C
        bcs  FATAL_INPUT                ; 1B50  B0 31
        lda  K_CR                       ; 1B52  AD A5 0F
        sta  OUTBUF                     ; 1B55  8D 2A 0F
        ldx  #<FCB_SCREEN               ; 1B58  A2 C1
        ldy  #>FCB_SCREEN               ; 1B5A  A0 0E
        jsr  IO_WRITE                   ; 1B5C  20 6D 0C
        bcs  FATAL_OUTPUT               ; 1B5F  B0 23
        lda  #$01                       ; 1B61  A9 01
        cmp  PRINTER_ON                 ; 1B63  CD 41 20
        beq  L1B6C                      ; 1B66  F0 04
        bcs  L1B82                      ; 1B68  B0 18
        bcc  L1B82                      ; 1B6A  90 16

L1B6C:
        ldy  #$00                       ; 1B6C  A0 00

L1B6E:
        lda  INBUF,y                    ; 1B6E  B9 D9 0E
        sta  OUTBUF,y                   ; 1B71  99 2A 0F
        iny                             ; 1B74  C8
        cpy  #$50                       ; 1B75  C0 50
        bne  L1B6E                      ; 1B77  D0 F5
        ldx  #<FCB_PRINTER              ; 1B79  A2 CD
        ldy  #>FCB_PRINTER              ; 1B7B  A0 0E
        jsr  IO_WRITE                   ; 1B7D  20 6D 0C
        bcs  FATAL_OUTPUT               ; 1B80  B0 02

L1B82:
        rts                             ; 1B82  60

FATAL_INPUT:
        brk                             ; 1B83  00

FATAL_OUTPUT:
        jsr  CLALL                      ; 1B84  20 E7 FF
        lda  #$00                       ; 1B87  A9 00
        sta  IO_INITED                  ; 1B89  8D 41 0B
        brk                             ; 1B8C  00

; ----------------------------------------------------------------------
;  COBOL reserved words: {len, token, text}..., $FF  (alphabetical).
;  The token byte is what COSYN stores in place of the word.
; ----------------------------------------------------------------------
RESERVED_WORDS:
        .byte  6,$12,"ACCEPT"           ; 1B8D
        .byte 12,$26,"ACCEPT-1-KEY"     ; 1B95
        .byte  6,$6C,"ACCESS"           ; 1BA3
        .byte  3,$13,"ADD"              ; 1BAB
        .byte  9,$55,"ADVANCING"        ; 1BB0
        .byte  5,$56,"AFTER"            ; 1BBB
        .byte 10,$4B,"ALPHABETIC"       ; 1BC2
        .byte  3,$76,"ARE"              ; 1BCE
        .byte  6,$69,"ASSIGN"           ; 1BD3
        .byte  2,$57,"AT"               ; 1BDB
        .byte  6,$F0,"AUTHOR"           ; 1BDF
        .byte  6,$58,"BEFORE"           ; 1BE7
        .byte  2,$53,"BY"               ; 1BEF
        .byte  5,$15,"CLOSE"            ; 1BF3
        .byte  5,$67,"COMMA"            ; 1BFA
        .byte 13,$F8,"CONFIGURATION"    ; 1C01
        .byte  8,$64,"CURRENCY"         ; 1C10
        .byte  4,$FE,"DATA"             ; 1C1A
        .byte 12,$F5,"DATE-WRITTEN"     ; 1C20
        .byte 11,$2C,"DEBUG-BREAK"      ; 1C2E
        .byte 15,$2E,"DEBUG-TRACE-OFF"  ; 1C3B
        .byte 14,$2F,"DEBUG-TRACE-ON"   ; 1C4C
        .byte 13,$66,"DECIMAL-POINT"    ; 1C5C
        .byte  9,$52,"DEPENDING"        ; 1C6B
        .byte  7,$16,"DISPLAY"          ; 1C76
        .byte  6,$17,"DIVIDE"           ; 1C7F
        .byte  8,$62,"DIVISION"         ; 1C87
        .byte  4,$18,"ELSE"             ; 1C91
        .byte  3,$59,"END"              ; 1C97
        .byte 11,$F7,"ENVIRONMENT"      ; 1C9C
        .byte  5,$48,"EQUAL"            ; 1CA9
        .byte  5,$50,"ERROR"            ; 1CB0
        .byte  4,$19,"EXIT"             ; 1CB7
        .byte  2,$E2,"FD"               ; 1CBD
        .byte  4,$70,"FILE"             ; 1CC1
        .byte  4,$FD,"FILE"             ; 1CC7
        .byte 12,$FC,"FILE-CONTROL"     ; 1CCD
        .byte  6,$79,"FILLER"           ; 1CDB
        .byte 14,$14,"FILTER-NUMERIC"   ; 1CE3
        .byte  4,$4D,"FROM"             ; 1CF3
        .byte  2,$1A,"GO"               ; 1CF9
        .byte 11,$2C,"DEBUG-BREAK"      ; 1CFD
        .byte 15,$2E,"DEBUG-TRACE-OFF"  ; 1D0A
        .byte 14,$2F,"DEBUG-TRACE-ON"   ; 1D1B
        .byte  6,$4C,"GIVING"           ; 1D2B
        .byte  7,$47,"GREATER"          ; 1D33
        .byte 14,$F1,"IDENTIFICATION"   ; 1D3C
        .byte  2,$1B,"IF"               ; 1D4C
        .byte  5,$7E,"INDEX"            ; 1D50
        .byte  7,$7C,"INDEXED"          ; 1D57
        .byte  5,$5A,"INPUT"            ; 1D60
        .byte 12,$FB,"INPUT-OUTPUT"     ; 1D67
        .byte 12,$F4,"INSTALLATION"     ; 1D75
        .byte  4,$54,"INTO"             ; 1D83
        .byte  7,$5B,"INVALID"          ; 1D89
        .byte  2,$44,"IS"               ; 1D92
        .byte  3,$5C,"I-O"              ; 1D96
        .byte  3,$2A,"KEY"              ; 1D9B
        .byte  5,$74,"LABEL"            ; 1DA0
        .byte  4,$49,"LESS"             ; 1DA7
        .byte  4,$5E,"LINE"             ; 1DAD
        .byte  5,$5F,"LINES"            ; 1DB3
        .byte  4,$6D,"MODE"             ; 1DBA
        .byte  4,$1D,"MOVE"             ; 1DC0
        .byte  8,$1E,"MULTIPLY"         ; 1DC6
        .byte  4,$1C,"NEXT"             ; 1DD0
        .byte  3,$43,"NOT"              ; 1DD6
        .byte  7,$45,"NUMERIC"          ; 1DDB
        .byte 15,$F9,"OBJECT-COMPUTER"  ; 1DE4
        .byte  6,$7A,"OCCURS"           ; 1DF5
        .byte  2,$73,"OF"               ; 1DFD
        .byte  7,$78,"OMITTED"          ; 1E01
        .byte  2,$4E,"ON"               ; 1E0A
        .byte  4,$1F,"OPEN"             ; 1E0E
        .byte 12,$6A,"ORGANIZATION"     ; 1E14
        .byte  6,$60,"OUTPUT"           ; 1E22
        .byte  7,$20,"PERFORM"          ; 1E2A
        .byte  3,$42,"PIC"              ; 1E33
        .byte  7,$42,"PICTURE"          ; 1E38
        .byte  9,$E1,"PROCEDURE"        ; 1E41
        .byte 10,$F3,"PROGRAM-ID"       ; 1E4C
        .byte  6,$6F,"RANDOM"           ; 1E58
        .byte  4,$21,"READ"             ; 1E60
        .byte  6,$61,"RECORD"           ; 1E66
        .byte  7,$75,"RECORDS"          ; 1E6E
        .byte  8,$6E,"RELATIVE"         ; 1E77
        .byte  7,$51,"ROUNDED"          ; 1E81
        .byte  3,$7F,"RUN"              ; 1E8A
        .byte  7,$63,"SECTION"          ; 1E8F
        .byte  8,$F6,"SECURITY"         ; 1E98
        .byte  6,$68,"SELECT"           ; 1EA2
        .byte  8,$4A,"SENTENCE"         ; 1EAA
        .byte 10,$6B,"SEQUENTIAL"       ; 1EB4
        .byte  3,$27,"SET"              ; 1EC0
        .byte  4,$65,"SIGN"             ; 1EC5
        .byte  4,$4F,"SIZE"             ; 1ECB
        .byte 15,$F2,"SOURCE-COMPUTER"  ; 1ED1
        .byte 13,$FA,"SPECIAL-NAMES"    ; 1EE2
        .byte  8,$77,"STANDARD"         ; 1EF1
        .byte  6,$71,"STATUS"           ; 1EFB
        .byte  4,$22,"STOP"             ; 1F03
        .byte  8,$23,"SUBTRACT"         ; 1F09
        .byte  4,$46,"THAN"             ; 1F13
        .byte  7,$80,"THROUGH"          ; 1F19
        .byte  4,$40,"THRU"             ; 1F22
        .byte  5,$7B,"TIMES"            ; 1F28
        .byte  2,$41,"TO"               ; 1F2F
        .byte  5,$7D,"USAGE"            ; 1F33
        .byte  5,$72,"VALUE"            ; 1F3A
        .byte 15,$E0,"WORKING-STORAGE"  ; 1F41
        .byte  5,$24,"WRITE"            ; 1F52
        .byte $FF                       ; 1F59  end of table

; Tokeniser work area (used by COEDIT, COSYN, COSYNP, CORD); the initial
; contents are leftovers.  TK_ENTRY ($51 bytes, cleared per word, ends with
; TK_AREA_A) receives a symbol-table entry while it is being built,
; NAME_LEN/NAME_TEXT the word being scanned.  END_REC_TYPE is the constant 03
; that the line inserter writes after the last record in memory.
END_REC_TYPE:
        .byte $20,$12,$00               ; 1F5A
TK_ENTRY:
        .byte $A2,$00,$20,$5E,$28,$20,$38,$1F,$AE,$5F,$08,$8A,$29,$0F,$E0,$20; 1F5D
        .byte $90,$02,$69,$09,$E0,$10,$90,$02,$69,$09,$AA,$CA,$8A,$0A,$AA,$BD; 1F6D
        .byte $1B,$26,$85,$0A,$BD,$1C,$26,$85,$0B,$A0,$00,$B1,$0A,$20,$80,$27; 1F7D
        .byte $C8,$C0,$15,$D0,$F6,$CE,$03,$09,$30,$0A,$F0,$08,$A9,$2A,$20,$80; 1F8D
        .byte $27,$4C,$92,$1F,$A9,$5E,$20,$80,$27,$20,$7E,$27,$EE,$6F,$08,$EE; 1F9D
TK_AREA_A:
        .byte $5B                       ; 1FAD

; CHECK_6_DIGITS: RESULT = 0 if the 6 bytes at (PTR1) are all '0'-'9',
; else non-zero.  Used to test whether columns 1-6 of INBUF hold a line number.
CHECK_6_DIGITS:
        lda  #$06                       ; 1FAE  A9 06
        sta  RESULT                     ; 1FB0  85 28

L1FB2:
        ldy  #$00                       ; 1FB2  A0 00

L1FB4:
        lda  (PTR1),y                   ; 1FB4  B1 FB
        cmp  K_ZERO,y                   ; 1FB6  D9 A2 0F
        beq  L1FBF                      ; 1FB9  F0 04
        bcs  L1FC6                      ; 1FBB  B0 09
        bcc  L1FE4                      ; 1FBD  90 25

L1FBF:
        iny                             ; 1FBF  C8
        cpy  #$01                       ; 1FC0  C0 01
        bne  L1FB4                      ; 1FC2  D0 F0
        beq  L1FDA                      ; 1FC4  F0 14

L1FC6:
        ldy  #$00                       ; 1FC6  A0 00

L1FC8:
        lda  (PTR1),y                   ; 1FC8  B1 FB
        cmp  K_NINE,y                   ; 1FCA  D9 A4 0F
        beq  L1FD3                      ; 1FCD  F0 04
        bcs  L1FE4                      ; 1FCF  B0 13
        bcc  L1FDA                      ; 1FD1  90 07

L1FD3:
        iny                             ; 1FD3  C8
        cpy  #$01                       ; 1FD4  C0 01
        bne  L1FC8                      ; 1FD6  D0 F0
        beq  L1FDA                      ; 1FD8  F0 00

L1FDA:
        inc  PTR1                       ; 1FDA  E6 FB
        bne  L1FE0                      ; 1FDC  D0 02
        inc  PTR1H                      ; 1FDE  E6 FC

L1FE0:
        dec  RESULT                     ; 1FE0  C6 28
        bne  L1FB2                      ; 1FE2  D0 CE

L1FE4:
        rts                             ; 1FE4  60
TK_COLUMN:
        .byte $7D                       ; 1FE5

; Result of PARSE_QUOTED
NAME_LEN:
        .byte $08                       ; 1FE6
NAME_TEXT:
        .byte $AD                       ; 1FE7
NAME_TEXT1:
        .byte $7E,$08,$7D,$5A,$26,$8D,$7E,$08,$98,$20,$80,$27,$C6,$18,$10,$CA; 1FE8
        .byte $60,$48,$4A,$4A,$4A,$4A,$20,$04,$20,$68,$29,$0F,$18,$69,$30,$C9; 1FF8
        .byte $3A,$30,$03,$18,$69,$07,$4C,$80,$27,$F3,$10,$F0,$10,$ED,$10,$EA; 2008
        .byte $10,$E7,$10,$E4,$10,$E1,$10,$E1,$10,$DE,$10,$DB,$10,$D8,$10,$D5; 2018
        .byte $10,$D2,$10,$1C,$2A,$3A,$2B,$21,$12,$1E,$12,$F3,$11,$83,$11; 2028
TK_CLASS:
        .byte $AD,$10                   ; 2037
TK_WORD_COL:
        .byte $35                       ; 2039
TK_EOL:
        .byte $11                       ; 203A
TK_INT_DIGITS:
        .byte $20                       ; 203B
TK_FRAC_DIGITS:
        .byte $11                       ; 203C
TK_LIT_FLAG:
        .byte $11                       ; 203D
TK_LIT_LEN:
        .byte $11                       ; 203E
TK_PIC_NEXT:
        .byte $4A,$EA                   ; 203F

; 1 while PRINT-ON is active
PRINTER_ON:
        .byte $4D                       ; 2041

CMD_PRINT_ON:
        lda  #$01                       ; 2042  A9 01
        cmp  PRINTER_ON                 ; 2044  CD 41 20
        beq  L205B                      ; 2047  F0 12
        bcs  PRINTER_OPEN               ; 2049  B0 02
        bcc  PRINTER_OPEN               ; 204B  90 00

PRINTER_OPEN:
        lda  #$01                       ; 204D  A9 01
        sta  PRINTER_ON                 ; 204F  8D 41 20
        ldx  #<FCB_PRINTER              ; 2052  A2 CD
        ldy  #>FCB_PRINTER              ; 2054  A0 0E
        jsr  IO_OPEN                    ; 2056  20 BB 0B
        bcs  FATAL_PRINTER              ; 2059  B0 01

L205B:
        rts                             ; 205B  60

FATAL_PRINTER:
        brk                             ; 205C  00

CMD_PRINT_OFF:
        lda  #$01                       ; 205D  A9 01
        cmp  PRINTER_ON                 ; 205F  CD 41 20
        beq  L2068                      ; 2062  F0 04
        bcs  L205B                      ; 2064  B0 F5
        bcc  L205B                      ; 2066  90 F3

L2068:
        ldx  #<FCB_PRINTER              ; 2068  A2 CD
        ldy  #>FCB_PRINTER              ; 206A  A0 0E
        jsr  IO_CLOSE                   ; 206C  20 0F 0D
        bcs  FATAL_PRINTER              ; 206F  B0 EB
        lda  #$00                       ; 2071  A9 00
        sta  PRINTER_ON                 ; 2073  8D 41 20
        rts                             ; 2076  60

DISK_ERR_MENU:
        jsr  DISK_ERROR                 ; 2077  20 33 19
        jmp  MAIN_MENU                  ; 207A  4C A4 17

; EDIT_COMPILE: entered from COEDIT - compile the program and, when done,
; reload COEDIT and continue it at $228A.
EDIT_COMPILE:
        lda  #$00                       ; 207D  A9 00
        sta  EDIT_DIRTY                 ; 207F  8D 9C 0E
        lda  #<EDIT_COMPILE_BACK        ; 2082  A9 8F
        sta  AFTER_COMPILE              ; 2084  8D EF 18
        lda  #>EDIT_COMPILE_BACK        ; 2087  A9 20
        sta  D18F0                      ; 2089  8D F0 18
        jmp  RUN_COSYN                  ; 208C  4C BE 18

EDIT_COMPILE_BACK:
        jsr  ENSURE_EDITOR              ; 208F  20 F3 0D
        lda  #$00                       ; 2092  A9 00
        cmp  RESULT                     ; 2094  C5 28
        beq  L209C                      ; 2096  F0 04
        bcs  L20AA                      ; 2098  B0 10
        bcc  L20AA                      ; 209A  90 0E

L209C:
        lda  #<K_CR                     ; 209C  A9 A5
        sta  PTR1                       ; 209E  85 FB
        lda  #>K_CR                     ; 20A0  A9 0F
        sta  PTR1H                      ; 20A2  85 FC
        jsr  PRINT_LINE                 ; 20A4  20 0B 1B
        jmp  ED_RESUME                  ; 20A7  4C 8A 22  COEDIT: continue after compile

L20AA:
        jmp  MAIN_MENU                  ; 20AA  4C A4 17
        .byte $EA                       ; 20AD

; ASK_ABORT: show the drive status and "ENTER RETURN KEY TO ABORT OR ANY
; OTHER KEY TO CONTINUE"; RETURN sets USER_ABORT.
ASK_ABORT:
        jsr  DISK_ERROR                 ; 20AE  20 33 19
        lda  #<MSG_RETURN_ABORT         ; 20B1  A9 22
        sta  PTR1                       ; 20B3  85 FB
        lda  #>MSG_RETURN_ABORT         ; 20B5  A9 11
        sta  PTR1H                      ; 20B7  85 FC
        jsr  PRINT_LINE                 ; 20B9  20 0B 1B
        ldx  #<FCB_KBD                  ; 20BC  A2 B5
        ldy  #>FCB_KBD                  ; 20BE  A0 0E
        jsr  IO_GETKEY                  ; 20C0  20 7A 0D
        bcs  L20D7                      ; 20C3  B0 12
        lda  K_CR                       ; 20C5  AD A5 0F
        cmp  INBUF                      ; 20C8  CD D9 0E
        beq  L20D1                      ; 20CB  F0 04
        bcs  L20D6                      ; 20CD  B0 07
        bcc  L20D6                      ; 20CF  90 05

L20D1:
        lda  #$01                       ; 20D1  A9 01
        sta  USER_ABORT                 ; 20D3  8D 0E 17

L20D6:
        rts                             ; 20D6  60

L20D7:
        brk                             ; 20D7  00

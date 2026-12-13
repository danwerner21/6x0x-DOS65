;______________________________________________________________________________
;  sound.asm - PSG driver, ticked once a frame by frame_end
;
;  Channel A  effects: shot, dive whistle, shield, extra ship, ready
;  Channel B  the swarm's pulse: two low notes that quicken as bugs fall
;  Channel C  explosions: shaped noise; the big ones add a falling tone
;  A tune (music.asm) takes channels B and C while it plays.
;  PSG clock 2 MHz: period = 125000 / Hz.
;______________________________________________________________________________

SFX_SHOT        = 0
SFX_DIVE        = 1
SFX_SHIELD      = 2
SFX_LIFE        = 3
SFX_READY       = 4
SFX_BLOCK       = 5
SFX_CLEAR       = 6
SFX_CRACK       = 7
SFX_COMB        = 8
SFX_HIVE        = 9

BOOM_SMALL      = 0
BOOM_BIG        = 1

; mixer (register 7, 0 = on): tones A B, noise C; tone C only for big
; booms.  Bits 7-6 = 0 keep the joystick port an input.
MIX_SMALL       = %00011100
MIX_BIG         = %00011000

;----------------------------------------------------------------
; Low level (8255 at $E230, as in Wyrmhold / Bit Sweeper)
;----------------------------------------------------------------
psg_init:
        LDA     #%10000000
        STA     ppiControl
        LDA     #%00010000
        STA     ppiPortC
        LDA     #$00
        STA     ppiPortB
        LDX     #0
@c:
        TXA
        LDY     #0
        PHX
        JSR     psgwr
        PLX
        INX
        CPX     #14
        BNE     @c
        LDA     #7
        LDY     #MIX_SMALL
        JSR     psgwr
        STZ     sfx_on
        STZ     boom_on
        STZ     drone_on
        STZ     mus_on
        RTS

; psg_silence - all volumes 0
psg_silence:
        LDA     #8
        LDY     #0
        JSR     psgwr
        LDA     #9
        LDY     #0
        JSR     psgwr
        LDA     #10
        LDY     #0
        JMP     psgwr

; psgwr - write Y to PSG register A (trashes A)
psgwr:
        STA     ppiPortB
        LDA     #%00011100      ; latch address
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        LDA     #%00010000      ; inactive
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        TYA
        STA     ppiPortB
        STA     ppiPortB
        STA     ppiPortB
        LDA     #%00010100      ; write
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        LDA     #%00010000      ; inactive
        STA     ppiPortC
        RTS

; psgrd - read PSG register A into Y (trashes A)
psgrd:
        STA     ppiPortB
        LDA     #%00011100
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        LDA     #%00010000
        STA     ppiPortC
        STA     ppiPortC
        LDA     #%10000010      ; port B input
        STA     ppiControl
        LDA     #%00011000      ; read
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        LDA     ppiPortB
        TAY
        LDA     #%10000000      ; port B output
        STA     ppiControl
        LDA     #%00010000
        STA     ppiPortC
        RTS

; tone - channel X (0-2) period tmp0/tmp1, volume A
tone:
        PHA
        TXA
        ASL     A               ; period registers 2X, 2X+1
        STA     tmp2
        LDY     tmp0
        JSR     psgwr
        LDA     tmp2
        INC     A
        LDY     tmp1
        JSR     psgwr
        PLA
        TAY
        TXA
        CLC
        ADC     #8
        JMP     psgwr

; quiet - channel X volume 0
quiet:
        TXA
        CLC
        ADC     #8
        LDY     #0
        JMP     psgwr

;----------------------------------------------------------------
; snd_tick - once a frame
;----------------------------------------------------------------
snd_tick:
        JSR     sfx_tick
        LDA     mus_on          ; a tune owns B and C
        BEQ     @g
        JMP     mus_tick
@g:
        JSR     drone_tick
        JMP     boom_tick

; snd_stop - everything off (pause, game over)
snd_stop:
        STZ     sfx_on
        STZ     mus_on
        STZ     boom_on
        STZ     drone_on
        JMP     psg_silence

;----------------------------------------------------------------
; Effects (channel A).  Each is a sweep: start period, change per frame
; (signed), frames per sweep, volume, number of sweeps, flags (bit 0 =
; beep: sound only every other 4 frames).
;----------------------------------------------------------------
; sfx_play - start effect A (replaces the one playing)
sfx_play:
        LDX     attract         ; the title is quiet
        BEQ     @go
        RTS
@go:
        TAX
        LDA     sx_p0lo,X
        STA     sfx_p
        STA     sfx_p0
        LDA     sx_p0hi,X
        STA     sfx_p+1
        STA     sfx_p0+1
        LDA     sx_dlo,X
        STA     sfx_d
        LDA     sx_dhi,X
        STA     sfx_d+1
        LDA     sx_len,X
        STA     sfx_len
        STA     sfx_left
        LDA     sx_vol,X
        STA     sfx_vol
        LDA     sx_reps,X
        STA     sfx_reps
        LDA     sx_flags,X
        STA     sfx_flags
        LDA     #1
        STA     sfx_on
        RTS

;                 SHOT  DIVE  SHIELD LIFE  READY BLOCK CLEAR CRACK
sx_p0lo:
        .BYTE   <56,  <120, <320,  <110, <260, <70,  <200, <36, <90, <420
sx_p0hi:
        .BYTE   >56,  >120, >320,  >110, >260, >70,  >200, >36, >90, >420
sx_dlo:
        .BYTE   <14,  <4,   <-12,  <0,   <-7,  <40,  <-6,  <22, <30, <9
sx_dhi:
        .BYTE   >14,  >4,   >-12,  >0,   >-7,  >40,  >-6,  >22, >30, >9
sx_len:
        .BYTE   9,    44,   20,    48,   24,   5,    20,   5,   4,   56
sx_vol:
        .BYTE   11,   9,    11,    12,   10,   11,   11,   13,  10,  12
sx_reps:
        .BYTE   1,    1,    2,     1,    3,    1,    4,    3,   1,   1
sx_flags:
        .BYTE   0,    0,    0,     1,    0,    0,    0,    0,   0,   0

sfx_tick:
        LDX     #0
        LDA     sfx_on
        BNE     @on
        JMP     quiet
@on:
        LDA     sfx_p
        STA     tmp0
        LDA     sfx_p+1
        AND     #$0F
        STA     tmp1
        LDA     sfx_vol
        LDY     sfx_flags
        BEQ     @v
        PHA
        LDA     sfx_left
        AND     #4
        TAY
        PLA
        CPY     #0
        BNE     @v
        LDA     #0
@v:
        JSR     tone
        CLC
        LDA     sfx_p
        ADC     sfx_d
        STA     sfx_p
        LDA     sfx_p+1
        ADC     sfx_d+1
        STA     sfx_p+1
        DEC     sfx_left
        BNE     @r
        DEC     sfx_reps
        BEQ     @end
        LDA     sfx_len
        STA     sfx_left
        LDA     sfx_p0
        STA     sfx_p
        LDA     sfx_p0+1
        STA     sfx_p+1
@r:
        RTS
@end:
        STZ     sfx_on
        RTS

;----------------------------------------------------------------
; The swarm's pulse (channel B): two low notes in turn, each starting
; loud and fading.  The gap between them shrinks as the bugs fall.
;----------------------------------------------------------------
drone_tick:
        LDX     #1
        LDA     drone_on
        BNE     @on
        JMP     quiet
@on:
        DEC     drone_t
        BPL     @hold
        LDA     bugs_left       ; gap = 7 + bugs left
        CLC
        ADC     #7
        STA     drone_t
        LDA     drone_note
        EOR     #1
        STA     drone_note
        LDA     #7
        STA     drone_vol
@hold:
        LDY     drone_note
        LDA     dr_lo,Y
        STA     tmp0
        LDA     dr_hi,Y
        STA     tmp1
        LDA     drone_vol
        CMP     #3
        BCC     @v
        LDA     frame_ctr
        AND     #3
        BNE     @v0
        DEC     drone_vol
@v0:
        LDA     drone_vol
@v:
        JMP     tone

dr_lo:
        .BYTE   <1276, <1136    ; about G2, A2
dr_hi:
        .BYTE   >1276, >1136

;----------------------------------------------------------------
; Explosions (channel C).  boom_play A = BOOM_SMALL / BOOM_BIG.  Noise
; that deepens as it fades; the big one also sweeps a tone down.
; A small boom does not cut a big one short.
;----------------------------------------------------------------
boom_play:
        LDX     attract
        BNE     @r
        LDX     mus_on          ; (a tune has channel C and the mixer)
        BNE     @r
        TAX
        BNE     @set            ; big always plays
        LDA     boom_on
        BEQ     @set
        LDA     boom_kind
        BEQ     @set
        LDA     boom_vol+1
        CMP     #8
        BCS     @r              ; a big one is still loud
@set:
        STX     boom_kind
        LDA     bm_vol,X
        STA     boom_vol+1
        STZ     boom_vol
        LDA     bm_dec,X
        STA     boom_dec
        LDA     bm_np,X
        STA     boom_np
        LDA     bm_npdiv,X
        STA     boom_npdiv
        STA     boom_npt
        SETW16  boom_tp, 300
        LDA     #1
        STA     boom_on
        LDA     #7
        LDY     bm_mix,X
        JMP     psgwr
@r:
        RTS

;               SMALL  BIG
bm_vol:
        .BYTE   14,    15
bm_dec:
        .BYTE   $B0,   $40      ; volume lost per frame (1/256)
bm_np:
        .BYTE   3,     6        ; first noise period
bm_npdiv:
        .BYTE   2,     3        ; frames per noise period step
bm_mix:
        .BYTE   MIX_SMALL, MIX_BIG

boom_tick:
        LDX     #2
        LDA     boom_on
        BNE     @on
        JMP     quiet
@on:
        LDA     #6              ; noise period
        LDY     boom_np
        JSR     psgwr
        DEC     boom_npt
        BNE     @np
        LDA     boom_npdiv
        STA     boom_npt
        LDA     boom_np
        CMP     #31
        BCS     @np
        INC     boom_np
@np:
; tone C: deepening sweep (only heard on a big boom; the mixer has it off
; for small ones)
        CLC
        LDA     boom_tp
        ADC     #18
        STA     boom_tp
        STA     tmp0
        LDA     boom_tp+1
        ADC     #0
        AND     #$0F
        STA     boom_tp+1
        STA     tmp1
        LDA     boom_vol+1
        LDX     #2
        JSR     tone
; fade
        SEC
        LDA     boom_vol
        SBC     boom_dec
        STA     boom_vol
        LDA     boom_vol+1
        SBC     #0
        STA     boom_vol+1
        BEQ     @end
        BPL     @r
@end:
        STZ     boom_on
@r:
        RTS

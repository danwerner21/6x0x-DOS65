;______________________________________________________________________________
;  sound.asm - PSG driver, ticked once a frame by frame_end
;
;  Channel A  effects: touchdown chime, low fuel beep, out of fuel,
;             throttle and tilt clicks, ready, shower alarm, meteor impact
;  Channel B  quiet, or a tune's bass (music.asm)
;  Channel C  the engine: noise that rises and grows with the throttle;
;             a crash takes it for the explosion (noise and a falling tone);
;             while a tune plays, its melody
;  On the title (attract set) effects and the crash are silent.
;  PSG clock 2 MHz: period = 125000 / Hz.
;______________________________________________________________________________

SFX_LAND        = 0
SFX_LOWFUEL     = 1
SFX_EMPTY       = 2
SFX_CLICK       = 3
SFX_THROT       = 4
SFX_READY       = 5
SFX_WRONG       = 6
SFX_ALARM       = 7
SFX_IMPACT      = 8

; mixer (register 7, 0 = on).  Bits 7-6 = 0 keep the joystick port an
; input.  Engine: tones A B, noise C.  Crash: tone C as well.
MIX_ENGINE      = %00011100
MIX_CRASH       = %00011000

;----------------------------------------------------------------
; Low level (8255 at $E230, as in Swarmfall)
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
        LDY     #MIX_ENGINE
        JSR     psgwr
        STZ     sfx_on
        STZ     boom_on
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
        BEQ     @nm
        JMP     mus_tick
@nm:
        LDX     #1              ; channel B: quiet
        JSR     quiet
        LDA     boom_on
        BEQ     @eng
        JMP     boom_tick
@eng:
        JMP     engine_tick

; snd_stop - everything off (pause, game over)
snd_stop:
        STZ     sfx_on
        STZ     boom_on
        JSR     mus_off
        JMP     psg_silence

;----------------------------------------------------------------
; Effects (channel A).  Each is a sweep: start period, change per frame
; (signed), frames per sweep, volume, number of sweeps, flags (bit 0 =
; beep: sound only every other 4 frames).
;----------------------------------------------------------------
; sfx_play - start effect A (replaces the one playing).  Keeps X.
sfx_play:
        PHX
        LDX     attract
        BNE     @q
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
@q:
        PLX
        RTS

;                 LAND  LOWF  EMPTY CLICK THROT READY WRONG ALARM IMPACT
sx_p0lo:
        .BYTE   <240, <90,  <150, <40,  <160, <260, <300, <70,  <500
sx_p0hi:
        .BYTE   >240, >90,  >150, >40,  >160, >260, >300, >70,  >500
sx_dlo:
        .BYTE   <-8,  <0,   <20,  <0,   <-12, <-7,  <12,  <5,   <45
sx_dhi:
        .BYTE   >-8,  >0,   >20,  >0,   >-12, >-7,  >12,  >5,   >45
sx_len:
        .BYTE   16,   8,    30,   2,    3,    24,   14,   12,   10
sx_vol:
        .BYTE   12,   10,   12,   7,    8,    10,   10,   13,   10
sx_reps:
        .BYTE   4,    1,    1,    1,    1,    3,    2,    6,    1
sx_flags:
        .BYTE   0,    0,    0,    0,    0,    0,    0,    0,    0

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
; The engine (channel C): while it burns, noise whose pitch rises and
; volume grows with the throttle, with a little flutter
;----------------------------------------------------------------
engine_tick:
        LDX     #2
        LDA     paused
        BNE     @q
        JSR     burning
        BCS     @on
@q:
        JMP     quiet
@on:
        LDA     thr             ; noise period 28 - 1.5 x throttle
        LSR     A
        CLC
        ADC     thr
        STA     tmp0
        SEC
        LDA     #28
        SBC     tmp0
        TAY
        LDA     #6
        JSR     psgwr
        LDA     thr             ; volume 4 + throttle / 2, flutter -1
        LSR     A
        CLC
        ADC     #4
        STA     tmp0
        LDA     frame_ctr
        AND     #2
        BEQ     @v
        DEC     tmp0
@v:
        LDY     tmp0
        LDA     #10
        JMP     psgwr

;----------------------------------------------------------------
; The crash (channel C): noise that deepens as it fades, with a tone
; sweeping down.  Then the mixer goes back to the engine's.
;----------------------------------------------------------------
boom_play:
        LDA     attract
        BEQ     @go
        RTS
@go:
        LDA     mus_on          ; the crash cuts a tune short
        BEQ     @m
        JSR     mus_off
@m:
        LDA     #15
        STA     boom_vol+1
        STZ     boom_vol
        LDA     #$38
        STA     boom_dec
        LDA     #6
        STA     boom_np
        LDA     #3
        STA     boom_npdiv
        STA     boom_npt
        SETW16  boom_tp, 300
        LDA     #1
        STA     boom_on
        LDA     #7
        LDY     #MIX_CRASH
        JMP     psgwr

boom_tick:
        LDX     #2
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
        LDA     #7
        LDY     #MIX_ENGINE
        JSR     psgwr
        LDX     #2
        JMP     quiet
@r:
        RTS

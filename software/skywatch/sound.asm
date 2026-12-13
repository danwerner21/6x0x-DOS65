;______________________________________________________________________________
;  sound.asm - PSG driver, ticked once a frame by frame_end (from Vanguard)
;
;  Channel A  effects: the gun, hits, alerts, a bomb's whistle
;  Channel B  a hum: a drone's whine rising as it dives, a warhead's
;             whistle falling as it falls
;  A tune (music.asm) takes channels B and C while it plays.
;  Channel C  explosions: noise that deepens as it fades, with a falling
;             tone (flak bursts, bombers, bombs on the ground)
;  On the title pages (attract set) effects, the hum and explosions are
;  silent.
;  PSG clock 2 MHz: period = 125000 / Hz.  Lengths are in frames (30 a
;  second).
;______________________________________________________________________________
SFX_FIRE        = 0             ; the gun fires
SFX_EMPTY       = 1             ; it cannot yet
SFX_HIT         = 2             ; a bomber destroyed
SFX_TOWN        = 3             ; a town hit
SFX_WAVE        = 4             ; a wave beaten
SFX_ALERT       = 5             ; a wave coming
SFX_CLICK       = 6             ; the fuse set
SFX_DROP        = 7             ; a bomb released (a falling whistle)
SFX_LOAD        = 8             ; a round loaded
SFX_GUNHIT      = 9             ; the gun is hit (an alarm)
SFX_READY       = 10            ; the gun repaired

; mixer (register 7, 0 = on).  Bits 7-6 = 0 keep the joystick port an
; input.  Quiet: tones A B, noise C.  Explosion: tone C as well.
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
        BEQ     @hum
        JMP     mus_tick
@hum:
        LDX     #1              ; channel B: the hum (a drone diving, a
        LDA     attract         ; warhead falling), or quiet
        BNE     @bq
        LDA     hum_vol
        BEQ     @bq
        LDA     hum_per
        STA     tmp0
        STZ     tmp1
        LDA     hum_vol
        JSR     tone
        BRA     @c
@bq:
        JSR     quiet
@c:
        LDA     boom_on
        BEQ     @eng
        JMP     boom_tick
@eng:
        LDX     #2              ; channel C: quiet
        JMP     quiet

; snd_stop - everything off (pause, game over)
snd_stop:
        STZ     mus_on
        STZ     sfx_on
        STZ     hum_vol
        STZ     boom_on
        LDA     #7
        LDY     #MIX_ENGINE
        JSR     psgwr
        JMP     psg_silence

;----------------------------------------------------------------
; Effects (channel A).  Each is a sweep: start period, change per frame
; (signed), frames per sweep, volume, number of sweeps, flags (bit 0 =
; beep: sound only every other 4 frames).
;----------------------------------------------------------------
; sfx_soft - effect A unless one is playing.  Keeps X.
sfx_soft:
        PHA
        LDA     sfx_on
        BNE     @no
        PLA
        BRA     sfx_play
@no:
        PLA
        RTS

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

;                 FIRE  EMPTY HIT   TOWN  WAVE  ALERT CLICK DROP  LOAD  GUNHIT READY
sx_p0lo:
        .BYTE   <900, <400, <300, <1200,<240, <70,  <160, <60,  <700, <180,  <300
sx_p0hi:
        .BYTE   >900, >400, >300, >1200,>240, >70,  >160, >60,  >700, >180,  >300
sx_dlo:
        .BYTE   <60,  <0,   <40,  <50,  <-12, <4,   <-12, <6,   <-200,<30,   <-40
sx_dhi:
        .BYTE   >60,  >0,   >40,  >50,  >-12, >4,   >-12, >6,   >-200,>30,   >-40
sx_len:
        .BYTE   4,    3,    10,   12,   8,    6,    2,    30,   2,    6,     4
sx_vol:
        .BYTE   13,   8,    12,   14,   12,   12,   6,    6,    9,    14,    11
sx_reps:
        .BYTE   1,    1,    1,    1,    4,    4,    1,    1,    1,    6,     2
sx_flags:
        .BYTE   0,    0,    0,    0,    0,    0,    0,    0,    0,    0,     0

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
; An explosion (channel C): noise that deepens as it fades, with a tone
; sweeping down.  A = how fast it fades (1/256ths of the volume a frame:
; $C0 a flak burst, $70 a bomber, $50 a town hit).  Then the mixer goes back.
;----------------------------------------------------------------
; Keeps X and Y.
boom_play:
        PHY
        LDY     attract
        BNE     @q
        LDY     mus_on          ; an explosion cuts a tune short,
        BEQ     @go
        LDY     over_t          ; but not the valley's last
        BNE     @q
        PHA
        PHX
        JSR     mus_off
        PLX
        PLA
@go:
        STA     boom_dec
        LDA     #15
        STA     boom_vol+1
        STZ     boom_vol
        LDA     #6
        STA     boom_np
        LDA     #2
        STA     boom_npdiv
        STA     boom_npt
        SETW16  boom_tp, 300
        LDA     #1
        STA     boom_on
        LDA     #7
        LDY     #MIX_CRASH
        JSR     psgwr
@q:
        PLY
        RTS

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
        ADC     #36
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

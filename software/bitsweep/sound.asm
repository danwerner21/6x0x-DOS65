;______________________________________________________________________________
;  sound.asm - PSG driver, ticked once a frame by frame_end
;
;  Channel A  effects (bit chirps, surge, virus caught, robot lost, ...)
;  Channel B  background hum (changes while viruses are quarantined or
;             eyes are going home); the jingle's bass while it plays
;  Channel C  jingle melody
;  PSG clock 2 MHz: period = 125000 / Hz (note tables in data.inc).
;______________________________________________________________________________

; effect numbers = offsets into the sfx tables
SFX_BIT1        = 0
SFX_BIT2        = 1
SFX_POWER       = 2
SFX_EAT         = 3
SFX_DIE         = 4
SFX_LIFE        = 5
SFX_CLEAR       = 6
SFX_TICK        = 7
SFX_BONUS       = 8

MIX_TONES       = %00111000     ; tones A B C on, noise off, ports input

;----------------------------------------------------------------
; Low level (8255 at $E230, as in Wyrmhold / dbasic)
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
        LDY     #MIX_TONES
        JSR     psgwr
        STZ     sfx_on
        STZ     hum_on
        STZ     mus_on
        LDA     #$FF
        STA     hum_kind        ; so the first hum_set takes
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
; Effects.  Each is a sweep: start period, change per frame (signed),
; frames per sweep, volume, number of sweeps, flags (bit 0 = beep: sound
; only every other 4 frames).
;----------------------------------------------------------------
; sfx_play - start effect A (replaces the one playing)
sfx_play:
        LDX     demo_mode       ; the demo is silent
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

;                 BIT1  BIT2  POWER EAT   DIE   LIFE  CLEAR TICK  BONUS
sx_p0lo:  .BYTE   <170, <230, <420, <700, <140, <110, <300, <90,  <260
sx_p0hi:  .BYTE   >170, >230, >420, >700, >140, >110, >300, >90,  >260
sx_dlo:   .BYTE   <20,  <-20, <-14, <-40, <9,   <0,   <-8,  <0,   <-18
sx_dhi:   .BYTE   >20,  >-20, >-14, >-40, >9,   >0,   >-8,  >0,   >-18
sx_len:   .BYTE   4,    4,    24,   16,   56,   48,   30,   2,    10
sx_vol:   .BYTE   11,   11,   12,   13,   13,   12,   12,   9,    12
sx_reps:  .BYTE   1,    1,    1,    2,    2,    1,    2,    1,    3
sx_flags: .BYTE   0,    0,    0,    0,    0,    1,    0,    0,    0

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
; next frame's period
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
; Hum on channel B: the period glides between two limits.  Its kind
; follows the game: normal, quarantine (viruses blue), eyes going home,
; or the two rush kinds near the end of a board (faster and higher).
;----------------------------------------------------------------
HUM_NORMAL      = 0
HUM_SCARED      = 1
HUM_EYES        = 2
HUM_RUSH1       = 3             ; HUM_RUSH1-1+rush, so keep them in order
HUM_RUSH2       = 4

hum_lo:   .WORD   150, 300, 70,  135, 120
hum_hi:   .WORD   210, 340, 100, 195, 180
hum_step: .BYTE   3,   8,   6,   5,   8
hum_vol:  .BYTE   5,   6,   6,   5,   6

hum_tick:
        LDX     #1
        LDA     hum_on
        BNE     @on
        JMP     quiet
@on:
        LDA     hum_kind
        ASL     A
        TAY                     ; word index
; move: up (hum_dir 0) or down
        LDA     hum_dir
        BNE     @down
        LDX     hum_kind
        CLC
        LDA     hum_p
        ADC     hum_step,X
        STA     hum_p
        LDA     hum_p+1
        ADC     #0
        STA     hum_p+1
; at or past the top?
        LDA     hum_p+1
        CMP     hum_hi+1,Y
        BCC     @out
        BNE     @flipd
        LDA     hum_p
        CMP     hum_hi,Y
        BCC     @out
@flipd:
        LDA     #1
        STA     hum_dir
        BRA     @out
@down:
        LDX     hum_kind
        SEC
        LDA     hum_p
        SBC     hum_step,X
        STA     hum_p
        LDA     hum_p+1
        SBC     #0
        STA     hum_p+1
        BCC     @flipu          ; wrapped below 0
; at or below the bottom?
        LDA     hum_p+1
        CMP     hum_lo+1,Y
        BCC     @flipu
        BNE     @out
        LDA     hum_p
        CMP     hum_lo,Y
        BEQ     @flipu
        BCS     @out
@flipu:
        STZ     hum_dir
        LDA     hum_lo,Y
        STA     hum_p
        LDA     hum_lo+1,Y
        STA     hum_p+1
@out:
        LDA     hum_p
        STA     tmp0
        LDA     hum_p+1
        STA     tmp1
        LDX     hum_kind
        LDA     hum_vol,X
        LDX     #1
        JMP     tone

; hum_set - kind A (restarts the glide when the kind changes)
hum_set:
        CMP     hum_kind
        BEQ     @r
        STA     hum_kind
        ASL     A
        TAY
        LDA     hum_lo,Y
        STA     hum_p
        LDA     hum_lo+1,Y
        STA     hum_p+1
        STZ     hum_dir
@r:
        RTS

;----------------------------------------------------------------
; Jingle: two voices (B bass, C melody), each a list of note, frames
; pairs.  Note 0 = rest, $FF = end.  note n = MIDI 35+n.
;----------------------------------------------------------------
SONG_START      = 0
SONG_TITLE      = 1
SONG_CLEAR      = 2
SONG_OVER       = 3

; mus_start - play song A (replaces any song playing)
mus_start:
        TAX
        LDA     song_b_lo,X
        STA     mus_pb
        STA     mus_sb
        LDA     song_b_hi,X
        STA     mus_pb+1
        STA     mus_sb+1
        LDA     song_t_lo,X
        STA     mus_pc
        STA     mus_sc
        LDA     song_t_hi,X
        STA     mus_pc+1
        STA     mus_sc+1
        LDA     song_loop,X
        STA     mus_loop
        LDA     song_top,X
        STA     mus_top
        LDA     song_floor,X
        STA     mus_floor
        STZ     mus_tb
        STZ     mus_tc
        LDA     #1
        STA     mus_on
        RTS

;                 START          TITLE          CLEAR          OVER
song_b_lo:  .BYTE <jingle_bass,  <title_bass,   <clear_bass,   <over_bass
song_b_hi:  .BYTE >jingle_bass,  >title_bass,   >clear_bass,   >over_bass
song_t_lo:  .BYTE <jingle_tune,  <title_tune,   <clear_tune,   <over_tune
song_t_hi:  .BYTE >jingle_tune,  >title_tune,   >clear_tune,   >over_tune
song_loop:  .BYTE 0,             1,             0,             0
song_top:   .BYTE 13,            11,            13,            12
song_floor: .BYTE 7,             5,             7,             6

mus_tick:
        LDA     mus_on
        BNE     @on
        RTS
@on:
        STZ     tmp3            ; voices still playing
        LDX     #1
        JSR     voice
        LDX     #2
        JSR     voice
        LDA     tmp3
        BNE     @r
        LDA     mus_loop
        BEQ     @stop
        LDA     mus_sb          ; round again
        STA     mus_pb
        LDA     mus_sb+1
        STA     mus_pb+1
        LDA     mus_sc
        STA     mus_pc
        LDA     mus_sc+1
        STA     mus_pc+1
        STZ     mus_tb
        STZ     mus_tc
        RTS
@stop:
        STZ     mus_on
        LDX     #1
        JSR     quiet
        LDX     #2
        JMP     quiet
@r:
        RTS

; voice - X = channel 1 (bass, mus_pb) or 2 (tune, mus_pc)
voice:
        STX     mv_ch           ; tone / psgwr keep X, but reload it anyway
        LDA     mv_ptrofs-1,X
        TAY                     ; 0 = mus_pb, 2 = mus_pc
        LDA     mus_pb,Y
        STA     strp
        LDA     mus_pb+1,Y
        STA     strp+1
        LDA     (strp)
        CMP     #$FF
        BEQ     @done
        INC     tmp3
        LDA     mus_tb-1,X      ; frames into this note
        BNE     @hold
; start the note
        LDA     (strp)
        BEQ     @rest
        TAY
        LDA     note_lo-1,Y
        STA     tmp0
        LDA     note_hi-1,Y
        STA     tmp1
        LDA     mus_top
        JSR     tone
        BRA     @count
@rest:
        JSR     quiet
        BRA     @count
@hold:
; simple decay: volume top - frames/2, not below floor
        LDA     (strp)
        BEQ     @count
        LDA     mus_tb-1,X
        LSR     A
        STA     tmp0
        LDA     mus_top
        SEC
        SBC     tmp0
        BCC     @floor          ; long note: would go below 0
        CMP     mus_floor
        BCS     @vol
@floor:
        LDA     mus_floor
@vol:
        TAY
        TXA
        CLC
        ADC     #8
        JSR     psgwr
@count:
        LDX     mv_ch
        INC     mus_tb-1,X
        LDY     #1
        LDA     (strp),Y        ; note length
        CMP     mus_tb-1,X
        BNE     @r
        STZ     mus_tb-1,X      ; next note
        LDA     mv_ptrofs-1,X
        TAY
        CLC
        LDA     mus_pb,Y
        ADC     #2
        STA     mus_pb,Y
        BCC     @r
        LDA     mus_pb+1,Y
        ADC     #0
        STA     mus_pb+1,Y
@r:
        RTS
@done:
        RTS

mv_ptrofs:      .BYTE   0, 2

; MIDI note -> data value
        .DEFINE N(m) (m-35)

; "Power-on self test": an original 4-bar fanfare, C major, 8 frames a beat
jingle_tune:
        .BYTE   N(72),8, N(76),8, N(79),8, N(84),8
        .BYTE   N(83),8, N(79),8, N(76),8, N(79),8
        .BYTE   N(81),8, N(77),8, N(74),8, N(77),8
        .BYTE   N(79),8, N(83),8, N(86),16
        .BYTE   N(84),30, 0,2
        .BYTE   $FF
jingle_bass:
        .BYTE   N(48),16, N(55),16
        .BYTE   N(52),16, N(59),16
        .BYTE   N(53),16, N(50),16
        .BYTE   N(55),16, N(43),16
        .BYTE   N(48),30, 0,2
        .BYTE   $FF

; "Clock Cycle": the title loop, A minor, 8 bars, an eighth = 7 frames
TE = 7
TQ = 14
title_tune:
        .BYTE   N(69),TQ, N(72),TQ, N(76),TE, N(74),TE, N(72),TE, N(71),TE
        .BYTE   N(69),TQ, N(64),TQ, N(69),TE, N(71),TE, N(72),TE, N(74),TE
        .BYTE   N(76),TQ, N(79),TQ, N(77),TE, N(76),TE, N(74),TE, N(72),TE
        .BYTE   N(74),2*TQ, N(71),TQ, N(67),TQ
        .BYTE   N(72),TQ, N(76),TQ, N(81),TE, N(79),TE, N(76),TE, N(72),TE
        .BYTE   N(74),TQ, N(77),TQ, N(81),TE, N(79),TE, N(77),TE, N(74),TE
        .BYTE   N(76),TE, N(74),TE, N(72),TE, N(71),TE, N(72),TQ, N(69),TQ
        .BYTE   N(71),TQ, N(68),TQ, N(69),2*TQ-2, 0,2
        .BYTE   $FF
title_bass:
        .BYTE   N(45),TQ, N(52),TQ, N(45),TQ, N(52),TQ
        .BYTE   N(45),TQ, N(52),TQ, N(45),TQ, N(52),TQ
        .BYTE   N(48),TQ, N(55),TQ, N(48),TQ, N(55),TQ
        .BYTE   N(43),TQ, N(50),TQ, N(43),TQ, N(50),TQ
        .BYTE   N(45),TQ, N(52),TQ, N(45),TQ, N(52),TQ
        .BYTE   N(50),TQ, N(57),TQ, N(50),TQ, N(57),TQ
        .BYTE   N(48),TQ, N(55),TQ, N(41),TQ, N(48),TQ
        .BYTE   N(40),TQ, N(47),TQ, N(45),TQ, N(52),TQ-2, 0,2
        .BYTE   $FF

; "Board Clear": a rising fanfare
clear_tune:
        .BYTE   N(72),5, N(76),5, N(79),5, N(84),10, N(79),5, N(84),5, N(88),20, 0,5
        .BYTE   $FF
clear_bass:
        .BYTE   N(48),15, N(52),10, N(55),10, N(48),20, 0,5
        .BYTE   $FF

; "Shutdown": game over, falling in A minor
over_tune:
        .BYTE   N(69),10, N(67),10, N(64),10, N(65),20, N(64),36, 0,4
        .BYTE   $FF
over_bass:
        .BYTE   N(45),30, N(50),20, N(45),36, 0,4
        .BYTE   $FF

;----------------------------------------------------------------
; snd_tick - once a frame.  The jingle owns B and C while it plays.
;----------------------------------------------------------------
snd_tick:
        JSR     sfx_tick
        LDA     mus_on
        BEQ     @hum
        JMP     mus_tick
@hum:
        JMP     hum_tick

; snd_stop - everything off (pause, game over)
snd_stop:
        STZ     sfx_on
        STZ     hum_on
        STZ     mus_on
        JMP     psg_silence

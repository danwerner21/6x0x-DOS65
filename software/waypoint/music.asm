;______________________________________________________________________________
;  music.asm - two-voice tunes: bass on channel B, melody on channel C
;  (the player is Swarmfall's)
;
;  While a tune plays it owns channels B and C: the engine and the crash
;  wait (snd_tick), and the mixer has all three tones on and the noise
;  off.  Effects on channel A carry on.  Each voice is a list of note,
;  frames pairs; note 0 = rest, $FF = end; note n = MIDI 35+n (note_lo /
;  note_hi in data.inc).  A note starts at the song's top volume and
;  decays by one every 2 frames down to its floor.
;
;  The tunes are original, in A minor.
;______________________________________________________________________________

SONG_START      = 0             ; a game starts, a moon is cleared, a high score
SONG_TITLE      = 1             ; the title (loops)
SONG_OVER       = 2             ; game over

MIX_MUSIC       = %00111000     ; tones A B C on, noise off, ports input

; mus_start - play song A (replaces any tune playing)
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
        STZ     boom_on
        LDA     #1
        STA     mus_on
        LDA     #7
        LDY     #MIX_MUSIC
        JMP     psgwr

;                 START          TITLE          OVER
song_b_lo:
        .BYTE   <start_bass,   <title_bass,   <over_bass
song_b_hi:
        .BYTE   >start_bass,   >title_bass,   >over_bass
song_t_lo:
        .BYTE   <start_tune,   <title_tune,   <over_tune
song_t_hi:
        .BYTE   >start_tune,   >title_tune,   >over_tune
song_loop:
        .BYTE   0,             1,             0
song_top:
        .BYTE   12,            10,            11
song_floor:
        .BYTE   6,             5,             5

; mus_tick - once a frame while a tune plays (from snd_tick)
mus_tick:
        STZ     mus_live        ; voices still playing
        LDX     #1
        JSR     voice
        LDX     #2
        JSR     voice
        LDA     mus_live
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
@r:
        RTS
@stop:
; mus_off - the game's mixer back, B and C quiet
mus_off:
        STZ     mus_on
        LDA     #7
        LDY     #MIX_ENGINE
        JSR     psgwr
        LDX     #1
        JSR     quiet
        LDX     #2
        JMP     quiet

; voice - X = channel 1 (bass, mus_pb) or 2 (melody, mus_pc)
voice:
        STX     mus_ch
        LDA     mv_ptrofs-1,X
        TAY                     ; 0 = mus_pb, 2 = mus_pc
        LDA     mus_pb,Y
        STA     strp
        LDA     mus_pb+1,Y
        STA     strp+1
        LDA     (strp)
        CMP     #$FF
        BEQ     @r
        INC     mus_live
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
; decay: top - frames/2, not below the floor
@hold:
        LDA     (strp)
        BEQ     @count
        LDA     mus_tb-1,X
        LSR     A
        STA     tmp0
        LDA     mus_top
        SEC
        SBC     tmp0
        BCC     @floor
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
        LDX     mus_ch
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

mv_ptrofs:
        .BYTE   0, 2

        .DEFINE N(m) (m-35)

; "Lift-off": up and away, about 1.2 s
start_tune:
        .BYTE   N(76),6, N(81),6, N(83),6, N(84),12, N(83),6, N(81),6
        .BYTE   N(88),30, 0,2
        .BYTE   $FF
start_bass:
        .BYTE   N(45),18, N(52),12, N(45),12, N(57),30, 0,2
        .BYTE   $FF

; "Waypoint": the title loop, 8 bars of 4 beats, an eighth = 9 frames
WE              = 9
WQ              = 18
title_tune:
        .BYTE   N(69),WQ, N(72),WE, N(76),WE, N(81),WQ, N(79),WQ
        .BYTE   N(76),2*WQ, N(74),WQ, N(72),WQ
        .BYTE   N(77),WQ, N(76),WE, N(74),WE, N(72),WQ, N(74),WQ
        .BYTE   N(76),3*WQ, N(71),WQ
        .BYTE   N(72),WQ, N(76),WE, N(79),WE, N(84),WQ, N(83),WQ
        .BYTE   N(81),2*WQ, N(79),WQ, N(76),WQ
        .BYTE   N(77),WQ, N(81),WQ, N(79),WE, N(77),WE, N(76),WE, N(74),WE
        .BYTE   N(76),WQ, N(72),WQ, N(69),2*WQ-2, 0,2
        .BYTE   $FF
title_bass:
        .BYTE   N(45),WQ, N(52),WQ, N(45),WQ, N(52),WQ
        .BYTE   N(45),WQ, N(52),WQ, N(45),WQ, N(52),WQ
        .BYTE   N(41),WQ, N(48),WQ, N(41),WQ, N(48),WQ
        .BYTE   N(40),WQ, N(47),WQ, N(40),WQ, N(47),WQ
        .BYTE   N(48),WQ, N(43),WQ, N(48),WQ, N(43),WQ
        .BYTE   N(45),WQ, N(52),WQ, N(45),WQ, N(52),WQ
        .BYTE   N(41),WQ, N(48),WQ, N(43),WQ, N(50),WQ
        .BYTE   N(45),WQ, N(52),WQ, N(45),WQ, N(52),WQ-2, 0,2
        .BYTE   $FF

; "Lost Signal": game over, falling to A
over_tune:
        .BYTE   N(84),12, N(83),12, N(81),12, N(79),12, N(76),12, N(69),40, 0,4
        .BYTE   $FF
over_bass:
        .BYTE   N(45),24, N(41),24, N(40),24, N(45),40, 0,4
        .BYTE   $FF

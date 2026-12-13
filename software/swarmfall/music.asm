;______________________________________________________________________________
;  music.asm - two-voice tunes: bass on channel B, melody on channel C
;
;  While a tune plays it owns channels B and C: the swarm's pulse and the
;  explosions wait (snd_tick), and the mixer has all three tones on and
;  the noise off.  Effects on channel A carry on.  Each voice is a list of
;  note, frames pairs; note 0 = rest, $FF = end; note n = MIDI 35+n
;  (note_lo / note_hi in data.inc).  A note starts at the song's top
;  volume and decays by one every 2 frames down to its floor.
;
;  The tunes are original, all in D minor.
;______________________________________________________________________________

SONG_START      = 0             ; a game starts, or a new high score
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
        RTS
@stop:
        STZ     mus_on
        LDA     #7              ; back to the game's mixer
        LDY     #MIX_SMALL
        JSR     psgwr
        LDX     #1
        JSR     quiet
        LDX     #2
        JMP     quiet
@r:
        RTS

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

; "Launch": a rising call to arms, about 1.2 s
start_tune:
        .BYTE   N(74),6, N(77),6, N(81),6, N(86),12, N(84),6, N(81),6
        .BYTE   N(86),30, 0,2
        .BYTE   $FF
start_bass:
        .BYTE   N(50),18, N(57),12, N(50),12, N(62),30, 0,2
        .BYTE   $FF

; "Swarmfall": the title loop, 8 bars of 4 beats, an eighth = 8 frames
TE              = 8
TQ              = 16
title_tune:
        .BYTE   N(74),TQ, N(69),TE, N(74),TE, N(77),TQ, N(76),TE, N(74),TE
        .BYTE   N(72),TE, N(74),TE, N(76),TE, N(77),TE, N(69),2*TQ
        .BYTE   N(81),TQ, N(79),TE, N(77),TE, N(79),TQ, N(77),TE, N(76),TE
        .BYTE   N(77),TE, N(76),TE, N(74),TE, N(72),TE, N(74),2*TQ
        .BYTE   N(74),TQ, N(81),TQ, N(84),TE, N(81),TE, N(79),TE, N(77),TE
        .BYTE   N(79),TQ, N(82),TQ, N(81),TE, N(79),TE, N(77),TE, N(76),TE
        .BYTE   N(77),TE, N(79),TE, N(81),TE, N(77),TE, N(76),TQ, N(72),TQ
        .BYTE   N(74),TQ+TE, N(69),TE, N(74),2*TQ-2, 0,2
        .BYTE   $FF
title_bass:
        .BYTE   N(50),TQ, N(57),TQ, N(50),TQ, N(57),TQ
        .BYTE   N(45),TQ, N(52),TQ, N(45),TQ, N(52),TQ
        .BYTE   N(53),TQ, N(48),TQ, N(53),TQ, N(48),TQ
        .BYTE   N(50),TQ, N(57),TQ, N(50),TQ, N(57),TQ
        .BYTE   N(50),TQ, N(57),TQ, N(50),TQ, N(57),TQ
        .BYTE   N(55),TQ, N(50),TQ, N(55),TQ, N(50),TQ
        .BYTE   N(53),TQ, N(48),TQ, N(48),TQ, N(55),TQ
        .BYTE   N(50),TQ, N(45),TQ, N(50),TQ, N(45),TQ-2, 0,2
        .BYTE   $FF

; "Last Light": game over, falling to D
over_tune:
        .BYTE   N(81),12, N(79),12, N(77),12, N(76),12, N(74),40, 0,4
        .BYTE   $FF
over_bass:
        .BYTE   N(50),24, N(46),24, N(38),40, 0,4
        .BYTE   $FF

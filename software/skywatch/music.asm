;______________________________________________________________________________
;  music.asm - two-voice tunes: bass on channel B, melody on channel C
;  (the player is Swarmfall's, as in Waypoint and Vanguard)
;
;  While a tune plays it owns channels B and C: the hum and explosions
;  wait (snd_tick), and the mixer has all three tones on and the noise
;  off.  Effects on channel A carry on.  Each voice is a list of note,
;  frames pairs; note 0 = rest, $FF = end; note n = MIDI 35+n (note_lo /
;  note_hi in data.inc).  A note starts at the song's top volume and
;  decays by one every 2 frames down to its floor.
;
;  The tunes are Skywatch's own, in A minor (the dawn's in C major).
;______________________________________________________________________________

SONG_START      = 0             ; a game starts, a high score
SONG_TITLE      = 1             ; the title (loops)
SONG_OVER       = 2             ; the valley falls
SONG_DAWN       = 3             ; a night survived

MIX_MUSIC       = %00111000     ; tones A B C on, noise off, ports input

; mus_start - play song A (replaces any tune playing).  It plays on the
; title pages too (attract silences only effects and explosions).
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

;                 START          TITLE          OVER           DAWN
song_b_lo:
        .BYTE   <start_bass,   <title_bass,   <over_bass,    <dawn_bass
song_b_hi:
        .BYTE   >start_bass,   >title_bass,   >over_bass,    >dawn_bass
song_t_lo:
        .BYTE   <start_tune,   <title_tune,   <over_tune,    <dawn_tune
song_t_hi:
        .BYTE   >start_tune,   >title_tune,   >over_tune,    >dawn_tune
song_loop:
        .BYTE   0,             1,             0,             0
song_top:
        .BYTE   12,            10,            11,            12
song_floor:
        .BYTE   6,             5,             5,             6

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
        BEQ     mus_off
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

; "Stand To": the crew to the gun, a rising call, about 3 s
start_tune:
        .BYTE   N(69),8, N(72),8, N(76),8, N(81),16, N(79),8, N(76),8
        .BYTE   N(81),32, 0,2
        .BYTE   $FF
start_bass:
        .BYTE   N(45),32, N(52),16, N(45),32, 0,2
        .BYTE   $FF

; "Night Watch": the title loop, 8 bars of 4 beats, a beat = 20 frames
SQ              = 20
SE              = 10
title_tune:
        .BYTE   N(76),SQ, N(72),SE, N(69),SE, N(71),SQ, N(72),SQ
        .BYTE   N(74),SQ, N(72),SE, N(71),SE, N(69),2*SQ
        .BYTE   N(76),SQ, N(79),SE, N(77),SE, N(76),SQ, N(74),SQ
        .BYTE   N(72),SQ, N(71),SQ, N(69),SQ, N(68),SQ
        .BYTE   N(69),SQ, N(72),SE, N(76),SE, N(81),SQ, N(79),SQ
        .BYTE   N(77),SQ, N(76),SE, N(74),SE, N(72),2*SQ
        .BYTE   N(71),SQ, N(72),SE, N(74),SE, N(76),SQ, N(68),SQ
        .BYTE   N(69),2*SQ, N(64),SQ, N(68),SQ-2, 0,2
        .BYTE   $FF
title_bass:
        .BYTE   N(45),SQ, N(52),SQ, N(45),SQ, N(52),SQ
        .BYTE   N(50),SQ, N(45),SQ, N(50),SQ, N(45),SQ
        .BYTE   N(48),SQ, N(55),SQ, N(48),SQ, N(55),SQ
        .BYTE   N(52),SQ, N(47),SQ, N(52),SQ, N(44),SQ
        .BYTE   N(45),SQ, N(52),SQ, N(45),SQ, N(52),SQ
        .BYTE   N(41),SQ, N(48),SQ, N(41),SQ, N(48),SQ
        .BYTE   N(43),SQ, N(50),SQ, N(52),SQ, N(44),SQ
        .BYTE   N(45),SQ, N(52),SQ, N(45),SQ, N(40),SQ-2, 0,2
        .BYTE   $FF

; "The Valley Falls": game over, down to A
over_tune:
        .BYTE   N(81),12, N(76),12, N(74),12, N(72),12, N(71),12, N(69),40, 0,4
        .BYTE   $FF
over_bass:
        .BYTE   N(45),24, N(41),24, N(40),24, N(45),32, 0,4
        .BYTE   $FF

; "First Light": dawn, a night survived
dawn_tune:
        .BYTE   N(72),8, N(76),8, N(79),8, N(84),24, N(83),8, N(84),32, 0,2
        .BYTE   $FF
dawn_bass:
        .BYTE   N(48),24, N(55),24, N(48),40, 0,2
        .BYTE   $FF

;______________________________________________________________________________
;  sound.asm - AY-3-8910 PSG: frame-ticked music and effects, joystick
;
;  PSG access ported from software/dbasic/ay38910.asm (PPI at $E230).
;  psgwr: A=register, Y=value        psgrd: A=register -> Y=value
;
;  AY register map:
;    0/1  ch A tone period (lo / hi 4 bits)
;    2/3  ch B tone period
;    4/5  ch C tone period
;    6    noise period (5 bits)
;    7    mixer: bit clear = enabled. 0-2 tone A/B/C, 3-5 noise A/B/C
;    8/9/10 ch A/B/C volume (0-15, bit4 = use envelope)
;    11/12 envelope period
;    13   envelope shape
;______________________________________________________________________________

PPI_BASE        = $E230
ppiPortA        = PPI_BASE+0
ppiPortB        = PPI_BASE+1
ppiPortC        = PPI_BASE+2
ppiControl      = PPI_BASE+3

;----------------------------------------------------------------
; psg_init - put the PSG into a known, silent state
;----------------------------------------------------------------
psg_init:
        LDA     #%10000000
        STA     ppiControl
        LDA     #%00010000
        STA     ppiPortC
        LDA     #$00
        STA     ppiPortB
        JSR     clrpsg
        JMP     snd_stop        ; the driver starts silent

;----------------------------------------------------------------
; clrpsg - zero all 16 registers, then disable all channels
;----------------------------------------------------------------
clrpsg:
        LDX     #00
        LDY     #00
@cp1:
        TXA
        JSR     psgwr
        INX
        CPX     #16
        BNE     @cp1
        LDA     #07
        LDY     #%00111111      ; all tone + noise disabled
        JSR     psgwr
        RTS

;----------------------------------------------------------------
; psgwr - write Y into PSG register A     (trashes A)
;----------------------------------------------------------------
psgwr:
        STA     ppiPortB        ; select register
        LDA     #%00011100      ; latch address
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        LDA     #%00010000      ; inactive
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        TYA
        STA     ppiPortB        ; store data
        STA     ppiPortB
        STA     ppiPortB
        LDA     #%00010100      ; latch data
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        LDA     #%00010000      ; inactive
        STA     ppiPortC
        RTS

;----------------------------------------------------------------
; psgrd - read PSG register A into Y      (trashes A)
;----------------------------------------------------------------
psgrd:
        STA     ppiPortB        ; select register
        LDA     #%00011100      ; latch address
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        LDA     #%00010000      ; inactive
        STA     ppiPortC
        STA     ppiPortC
        LDA     #%10000010
        STA     ppiControl
        LDA     #%00011000      ; latch data
        STA     ppiPortC
        STA     ppiPortC
        STA     ppiPortC
        LDA     ppiPortB        ; read data
        TAY
        LDA     #%10000000
        STA     ppiControl
        LDA     #%00010000      ; inactive
        STA     ppiPortC
        RTS

;==============================================================================
; The sound driver (AV_OVERHAUL.md section 10).  snd_tick runs once per
; 60 Hz frame, from frame_wait, so anything that waits a frame (the idle
; loop, glides, effects, getkey_block) keeps the sound going and nothing
; blocks for a sound any more.
;
;   Music: up to three voices (channel A right, B centre, C left), each a
;   list of (note, length) byte pairs: note 0 = rest, 1-60 = C2-B6
;   (note_lo/hi below), $FF = loop to the start, $FE = the end (a
;   jingle).  Length is in units of mu_spd frames.  A song is: speed,
;   then for A, B, C a volume byte (bit 4 = AY envelope) and the
;   track's offset from the song's start (0 = voice off).  The region
;   songs and jingles come from art/music.txt via WYRMHOLD.GFX: the
;   jingles are copied into RAM once (mus_init), a region's song into
;   mus_sbuf when the place changes (mus_region).  A jingle stops the
;   song; when it ends the region's song starts again.
;
;   Effects: one at a time (one more waits its turn), a list of 4-byte
;   steps: frames, control (volume 0-15, +$80 = noise instead of tone),
;   period low, period high (noise: low = noise period), ended by a 0.
;   An effect takes channel A, C or both (centre) from the music; effects
;   caused by a monster play on its side of the hero (snd_at_mon).
;
; The PSG clock is a 2 MHz oscillator: tone period = 2000000 / (16 * Hz).
;==============================================================================
PSG_CLOCK       = 2000000
snd_p           = $37           ; zero page: the driver's own pointer (2)
SX_A            = $01           ; effect channel bits (mixer tone bits)
SX_C            = $04
SX_BOTH         = SX_A|SX_C
ENV_DECAY       = %00000000     ; envelope shape: single decay
ENV_PERIOD      = $1800         ; envelope length (plucked lead)

;----------------------------------------------------------------
; snd_stop - silence everything and forget the song and effects.
; psg_silence - the same (old name).                trashes A,X,Y
;----------------------------------------------------------------
psg_silence:
snd_stop:
        STZ     mu_jing
        STZ     mu_on
        STZ     mu_on+1
        STZ     mu_on+2
        STZ     sx_cnt
        STZ     sx_q
        LDA     #SX_BOTH
        STA     sx_side
        LDX     #2
@v:
        TXA
        CLC
        ADC     #8
        LDY     #0
        JSR     psgwr
        DEX
        BPL     @v
        LDA     #%00111111      ; all off; bits 6-7 = 0 (joystick inputs)
        STA     mix
        TAY
        LDA     #7
        JMP     psgwr

;----------------------------------------------------------------
; mu_play - start song A/Y (lo/hi).                  trashes A,X,Y
;----------------------------------------------------------------
mu_play:
        STA     snd_p
        STY     snd_p+1
        LDA     #11             ; the envelope a lead voice may use
        LDY     #<ENV_PERIOD
        JSR     psgwr
        LDA     #12
        LDY     #>ENV_PERIOD
        JSR     psgwr
        LDA     (snd_p)
        STA     mu_spd
        LDY     #1
        LDX     #0
@ch:
        LDA     (snd_p),Y       ; volume
        STA     mu_vol,X
        INY
        LDA     (snd_p),Y       ; track offset
        STA     mu_lo,X
        INY
        ORA     (snd_p),Y
        STA     mu_on,X         ; nonzero offset: voice on
        CLC                     ; offset + the song's address
        LDA     mu_lo,X
        ADC     snd_p
        STA     mu_lo,X
        STA     mu_blo,X
        LDA     (snd_p),Y
        ADC     snd_p+1
        STA     mu_hi,X
        STA     mu_bhi,X
        INY
        STZ     mu_cnt,X        ; first note on the next tick
        STZ     mu_snd,X
        INX
        CPX     #3
        BNE     @ch
        RTS

;----------------------------------------------------------------
; sfx_play - start effect A (SFX_*) on the channels in sx_side, or
; queue it if one is playing.  sx_side goes back to centre.
;                                                   trashes A,X,Y
;----------------------------------------------------------------
sfx_play:
        LDX     sx_side
        LDY     #SX_BOTH
        STY     sx_side
        LDY     sx_cnt
        BEQ     @now
        STA     sx_q            ; busy: play it next
        STX     sx_qside
        RTS
@now:
        STX     sx_mask
        ASL     A
        TAX
        LDA     sfx_tab,X
        STA     sx_lo
        LDA     sfx_tab+1,X
        STA     sx_hi
        JSR     sx_step
        JMP     snd_mix

;----------------------------------------------------------------
; snd_at_mon - the next effect comes from monster monidx: play it on
; its side (left = C, right = A; centre if in line).   keeps X,Y
;----------------------------------------------------------------
snd_at_mon:
        PHX
        LDX     monidx
        LDA     mon_x,X
        PLX
        CMP     px
        BEQ     @c
        BCC     @l
        LDA     #SX_A           ; to the right
        BRA     @s
@l:
        LDA     #SX_C
        BRA     @s
@c:
        LDA     #SX_BOTH
@s:
        STA     sx_side
        RTS

;----------------------------------------------------------------
; snd_tick - one frame of sound.  Uses only its own variables and
; snd_p (callers' tmp0-tmp3 and pointers survive).  trashes A,X,Y
;----------------------------------------------------------------
snd_tick:
        LDA     sx_cnt          ; the effect
        BEQ     @music
        DEC     sx_cnt
        BNE     @music
        JSR     sx_step
@music:
        LDX     #0
@ch:
        LDA     mu_on,X
        BEQ     @next
        LDA     mu_cnt,X
        BEQ     @event
        DEC     mu_cnt,X
        BRA     @next
@event:
        JSR     mu_event
@next:
        INX
        CPX     #3
        BNE     @ch
; fall through
;----------------------------------------------------------------
; snd_mix - mixer from who owns each channel (keeps bits 6-7 at 0).
;----------------------------------------------------------------
snd_mix:
        LDA     #%00111111
        LDX     #0
@ch:
        STA     mx_t
        JSR     sx_owns
        BEQ     @mus
        LDA     sx_nz           ; the effect's tone or noise
        BEQ     @tone
        LDA     mx_t
        AND     mx_noise,X
        BRA     @nx
@mus:
        LDA     mu_on,X
        BEQ     @off
@tone:
        LDA     mx_t
        AND     mx_tone,X
        BRA     @nx
@off:
        LDA     mx_t
@nx:
        INX
        CPX     #3
        BNE     @ch
        CMP     mix
        BEQ     @same
        STA     mix
        TAY
        LDA     #7
        JMP     psgwr
@same:
        RTS
mx_tone:
        .BYTE   %11111110, %11111101, %11111011
mx_noise:
        .BYTE   %11110111, %11101111, %11011111

; sx_owns - Z=0 if the effect is playing on channel X.  Keeps X,Y.
sx_owns:
        LDA     sx_cnt
        BEQ     @no
        LDA     sx_mask
        AND     ch_bit,X
@no:
        RTS
ch_bit:
        .BYTE   SX_A, $02, SX_C

;----------------------------------------------------------------
; mu_event - voice X takes its next (note, length).    keeps X
;----------------------------------------------------------------
mu_event:
        LDA     mu_lo,X
        STA     snd_p
        LDA     mu_hi,X
        STA     snd_p+1
        LDA     (snd_p)
        CMP     #$FE
        BNE     @more
        JMP     mu_end          ; a jingle's voice is done (too far to branch)
@more:
        CMP     #$FF
        BNE     @note
        LDA     mu_blo,X        ; end: back to the start
        STA     snd_p
        LDA     mu_bhi,X
        STA     snd_p+1
        LDA     (snd_p)
@note:
        STA     mu_n
        LDY     #1
        LDA     (snd_p),Y       ; length * speed - 1 frames
        STA     mu_t
        LDA     #0
        LDY     mu_spd
@mul:
        CLC
        ADC     mu_t
        DEY
        BNE     @mul
        DEC     A
        STA     mu_cnt,X
        CLC                     ; past the event
        LDA     snd_p
        ADC     #2
        STA     mu_lo,X
        LDA     snd_p+1
        ADC     #0
        STA     mu_hi,X
        LDY     mu_n
        BEQ     @rest
        LDA     note_lo-1,Y
        STA     mu_plo,X
        LDA     note_hi-1,Y
        STA     mu_phi,X
        LDA     mu_vol,X
        BRA     @vol
@rest:
        LDA     #0
@vol:
        STA     mu_snd,X
        JSR     sx_owns         ; an effect has the channel: hold off
        BNE     mu_done
; fall through
;----------------------------------------------------------------
; mu_out - write voice X's note to its channel.        keeps X
;----------------------------------------------------------------
mu_out:
        TXA
        ASL     A
        PHA
        LDY     mu_plo,X
        JSR     psgwr
        PLA
        INC     A
        LDY     mu_phi,X
        JSR     psgwr
        JSR     mu_loud         ; Y = its volume (0 with music off)
        TXA
        CLC
        ADC     #8
        JSR     psgwr
        LDA     mu_snd,X        ; envelope voice: retrigger it
        AND     #$10
        BEQ     mu_done
        LDA     #13
        LDY     #ENV_DECAY
        JSR     psgwr
mu_done:
        RTS

; mu_loud - Y = voice X's volume as heard: the song in SND_ALL only;
; a jingle (treasure, quest...) in SND_FX too: it tells of an event.
;                                                    keeps X
mu_loud:
        LDY     #0
        LDA     snd_mode
        BEQ     @on
        CMP     #SND_FX
        BNE     @r
        LDA     mu_jing
        BEQ     @r
@on:
        LDY     mu_snd,X
@r:
        RTS

;----------------------------------------------------------------
; snd_toggle - M: music and effects -> effects only -> silence ->
; ... (snd_mode).  The driver runs on unchanged - only the volumes
; reaching the PSG are gated (mu_loud, sx_step) - so songs keep their
; place and jingles their length.  The notes sounding now are sent
; again at the new loudness.                         trashes A,X,Y
;----------------------------------------------------------------
SND_ALL         = 0
SND_FX          = 1
SND_OFF         = 2
snd_toggle:
        LDA     snd_mode
        INC     A
        CMP     #SND_OFF+1
        BCC     @set
        LDA     #SND_ALL
@set:
        STA     snd_mode
        LDX     #0
@ch:
        JSR     sx_owns         ; an effect's channel: its next step
        BNE     @nx
        LDA     mu_on,X
        BEQ     @nx
        JSR     mu_out          ; keeps X
@nx:
        INX
        CPX     #3
        BNE     @ch
        LDA     snd_mode
        CMP     #SND_OFF
        BNE     @done
        LDX     #2              ; silence: an effect's note too
@z:
        TXA
        CLC
        ADC     #8
        LDY     #0
        JSR     psgwr
        DEX
        BPL     @z
@done:
        RTS
snd_mode:                       ; SND_* (not saved: a setting, not a game)
        .BYTE   SND_ALL

;----------------------------------------------------------------
; mu_end - voice X of a jingle is done.  When all are, the region's
; song starts again (if there is one).                 keeps X
;----------------------------------------------------------------
mu_end:
        STZ     mu_on,X
        STZ     mu_snd,X
        JSR     sx_owns         ; an effect has it: it mutes it at its end
        BNE     @all
        TXA
        CLC
        ADC     #8
        LDY     #0
        JSR     psgwr
@all:
        LDA     mu_on
        ORA     mu_on+1
        ORA     mu_on+2
        BNE     @done
        STZ     mu_jing
        LDA     mus_cur
        BMI     @done           ; $FF: no song (title, end screens)
        PHX
        LDA     #<mus_sbuf
        LDY     #>mus_sbuf
        JSR     mu_play
        PLX
@done:
        RTS

;----------------------------------------------------------------
; sx_step - the effect's next step, or its end (give the channels
; back to the music, start the queued effect).
;----------------------------------------------------------------
sx_step:
        LDA     sx_lo
        STA     snd_p
        LDA     sx_hi
        STA     snd_p+1
        LDA     (snd_p)
        BNE     @play
; end
        STZ     sx_cnt
        LDX     #0
@give:
        LDA     sx_mask
        AND     ch_bit,X
        BEQ     @gn
        LDA     mu_on,X
        BEQ     @mute
        JSR     mu_out          ; the music's note (or its rest)
        BRA     @gn
@mute:
        TXA                     ; no music on it: silent
        CLC
        ADC     #8
        LDY     #0
        JSR     psgwr
@gn:
        INX
        CPX     #3
        BNE     @give
        STZ     sx_mask
        LDA     sx_q            ; the queued one
        BEQ     @none
        STZ     sx_q
        LDX     sx_qside
        STX     sx_side
        JMP     sfx_play
@none:
        RTS
@play:
        STA     sx_cnt
        LDY     #1
        LDA     (snd_p),Y
        STA     sx_ctl
        AND     #$80
        STA     sx_nz
        INY
        LDA     (snd_p),Y
        STA     sx_plo
        INY
        LDA     (snd_p),Y
        STA     sx_phi
        CLC
        LDA     snd_p
        ADC     #4
        STA     sx_lo
        LDA     snd_p+1
        ADC     #0
        STA     sx_hi
        LDA     sx_nz
        BEQ     @ch
        LDA     #6              ; noise period
        LDY     sx_plo
        JSR     psgwr
@ch:
        LDX     #0
@c:
        LDA     sx_mask
        AND     ch_bit,X
        BEQ     @cn
        LDA     sx_nz
        BNE     @v
        TXA                     ; tone period
        ASL     A
        PHA
        LDY     sx_plo
        JSR     psgwr
        PLA
        INC     A
        LDY     sx_phi
        JSR     psgwr
@v:
        TXA
        CLC
        ADC     #8
        PHA
        LDA     sx_ctl
        AND     #$0F
        TAY
        LDA     snd_mode        ; silence: the effect runs, unheard
        CMP     #SND_OFF
        BCC     @loud
        LDY     #0
@loud:
        PLA
        JSR     psgwr
@cn:
        INX
        CPX     #3
        BNE     @c
        RTS

;----------------------------------------------------------------
; joy_key - joystick 1 as keys for the game loop: up/down/left/right
; = W S A D, fire A = T (talk/use), fire B = G (guard).  A new press
; answers at once and repeats every JOY_REPEAT frames while held (the
; game loop calls this about once a frame).  A = key or 0.
;----------------------------------------------------------------
JOY_FIRST       = 15            ; frames before the first repeat
JOY_REPEAT      = 12
joy_key:
        LDA     #$0E
        JSR     psgrd           ; -> Y
        TYA
        EOR     #$FF
        AND     #$3F            ; 1 = pressed
        BEQ     @none
        CMP     joy_last
        BEQ     @held
        STA     joy_last
        LDY     #JOY_FIRST
        BRA     @key
@held:
        DEC     joy_rep
        BNE     @no
        LDY     #JOY_REPEAT
@key:
        STY     joy_rep
        LDX     #0              ; first pressed line wins
@bit:
        LSR     A
        BCS     @hit
        INX
        BRA     @bit
@hit:
        LDA     joy_keys,X
        RTS
@none:
        STZ     joy_last
@no:
        LDA     #0
        RTS
joy_keys:
        .BYTE   "wsadtg"

;----------------------------------------------------------------
; Effects.  Each sfx_NAME starts its script; the ones a monster
; causes play on its side.  (Lengths are frames.)
;----------------------------------------------------------------
        .MACRO  SFX_T frames, vol, period; a tone
        .BYTE   frames, vol, <(period), >(period)
        .ENDMACRO
        .MACRO  SFX_N frames, vol, noise; noise
        .BYTE   frames, $80|(vol), noise, 0
        .ENDMACRO

SFX_GUARD       = 1
SFX_GUARD_HIT   = 2
SFX_TALK        = 3
SFX_FORD        = 4
SFX_STEAL       = 5
SFX_REGEN       = 6
SFX_WAKE        = 7
SFX_BLOCKED     = 8
SFX_HIT         = 9
SFX_HURT        = 10
SFX_CRITICAL    = 11
SFX_POISON      = 12
SFX_BREATH_WARN = 13
SFX_BREATH      = 14
SFX_KILLED      = 15
SFX_TREASURE    = 16
SFX_DOOR        = 17

sfx_guard:
        LDA     #SFX_GUARD
        JMP     sfx_play
sfx_guard_hit:
        JSR     snd_at_mon
        LDA     #SFX_GUARD_HIT
        JMP     sfx_play
sfx_talk:
        LDA     #SFX_TALK
        JMP     sfx_play
sfx_ford:
        LDA     #SFX_FORD
        JMP     sfx_play
sfx_steal:
        JSR     snd_at_mon
        LDA     #SFX_STEAL
        JMP     sfx_play
sfx_regen:
        JSR     snd_at_mon
        LDA     #SFX_REGEN
        JMP     sfx_play
sfx_wake:
        JSR     snd_at_mon
        LDA     #SFX_WAKE
        JMP     sfx_play
sfx_blocked:
        LDA     #SFX_BLOCKED
        JMP     sfx_play
sfx_hit:
        JSR     snd_at_mon
        LDA     #SFX_HIT
        JMP     sfx_play
sfx_hurt:
        JSR     snd_at_mon
        LDA     #SFX_HURT
        JMP     sfx_play
sfx_critical:
        JSR     snd_at_mon
        LDA     #SFX_CRITICAL
        JMP     sfx_play
sfx_poison:
        LDA     #SFX_POISON
        JMP     sfx_play
sfx_breath_warn:
        JSR     snd_at_mon
        LDA     #SFX_BREATH_WARN
        JMP     sfx_play
sfx_breath:
        LDA     #SFX_BREATH     ; it fills the screen: centre
        JMP     sfx_play
sfx_killed:
        JSR     snd_at_mon
        LDA     #SFX_KILLED
        JMP     sfx_play
sfx_treasure:
        LDA     #SFX_TREASURE
        JMP     sfx_play
sfx_door:
        LDA     #SFX_DOOR
        JMP     sfx_play

sfx_tab:
        .WORD   0, sx_guard, sx_guard_hit, sx_talk, sx_ford, sx_steal
        .WORD   sx_regen, sx_wake, sx_blocked, sx_hit, sx_hurt, sx_critical
        .WORD   sx_poison, sx_breath_warn, sx_breath, sx_killed, sx_treasure
        .WORD   sx_door

; (the old busy-wait sounds, about 3 frames per old delay unit)
sx_guard:                       ; short steady brace tone
        SFX_T   9, 8, $0200
        .BYTE   0
sx_guard_hit:                   ; clipped impact on a guarded blow
        SFX_T   3, 7, $0180
        SFX_N   3, 5, 14
        .BYTE   0
sx_talk:                        ; soft two-note prompt
        SFX_T   3, 5, $0300
        SFX_T   3, 5, $0280
        .BYTE   0
sx_ford:                        ; splash
        SFX_N   6, 8, 12
        SFX_T   3, 5, $0260
        .BYTE   0
sx_steal:                       ; sly dip
        SFX_T   3, 6, $0180
        SFX_T   3, 5, $0240
        SFX_N   3, 7, 18
        .BYTE   0
sx_regen:                       ; low rising pulse
        SFX_T   3, 7, $0300
        SFX_T   3, 8, $0280
        SFX_T   3, 9, $0200
        .BYTE   0
sx_wake:                        ; dry rattle
        SFX_N   3, 7, 10
        SFX_T   3, 6, $01C0
        .BYTE   0
sx_blocked:                     ; low buzz
        SFX_N   9, 10, 20
        .BYTE   0
sx_hit: ; quick high zap
        SFX_T   6, 12, $00C0
        SFX_T   6, 10, $0140
        .BYTE   0
sx_hurt:                        ; low impact
        SFX_T   9, 11, $0280
        SFX_N   6, 8, 14
        .BYTE   0
sx_critical:                    ; bright double strike
        SFX_T   6, 15, $0080
        SFX_T   9, 15, $0050
        .BYTE   0
sx_poison:                      ; uneasy hiss
        SFX_N   9, 9, 8
        SFX_N   6, 9, 18
        .BYTE   0
sx_breath_warn:                 ; rising intake
        SFX_T   6, 9, $0320
        SFX_T   9, 12, $0220
        .BYTE   0
sx_breath:                      ; dragon fire
        SFX_N   15, 15, 3
        SFX_N   12, 11, 10
        .BYTE   0
sx_killed:                      ; falling crash
        SFX_N   8, 13, 12
        SFX_N   7, 10, 20
        .BYTE   0
sx_treasure:                    ; bright rising arpeggio
        SFX_T   6, 13, $0150
        SFX_T   6, 13, $00FC
        SFX_T   9, 13, $00A8
        .BYTE   0
sx_door:                        ; two-tone chime
        SFX_T   6, 11, $0180
        SFX_T   9, 11, $0120
        .BYTE   0

;----------------------------------------------------------------
; Region music and jingles (art/music.txt, packed into video memory).
;----------------------------------------------------------------
; mus_init - after gfx_load: the jingles into RAM, no song yet.
mus_init:
        LDA     #<(VRAM_MC2+MUS_JING_OFF)
        STA     ptr
        LDA     #>(VRAM_MC2+MUS_JING_OFF)
        STA     ptr+1
        LDA     #<mus_jbuf
        STA     dstp
        LDA     #>mus_jbuf
        STA     dstp+1
        LDA     #<MUS_JING_LEN
        STA     mc_n
        LDA     #>MUS_JING_LEN
        STA     mc_n+1
        LDA     #MUS_JING_PG
        JSR     mus_copy
        LDA     #$FF
        STA     mus_cur
        RTS

; mus_copy - copy mc_n bytes from ptr (in bank B, mapped to page A)
; to dstp.                                  trashes A,X,Y, ptr, dstp
mus_copy:
        TAY
        LDA     #$01
        LDX     #$0B
        JSR     SETPAGE
        LDA     #$01
        STA     PC6502_ACT_TASK
        LDY     #0
@byte:
        LDA     mc_n
        ORA     mc_n+1
        BEQ     @done
        LDA     (ptr),Y
        STA     (dstp),Y
        INY
        BNE     @count
        INC     ptr+1
        INC     dstp+1
@count:
        LDA     mc_n
        BNE     @lo
        DEC     mc_n+1
@lo:
        DEC     mc_n
        BRA     @byte
@done:
        JMP     vid_exit

;----------------------------------------------------------------
; mus_region - render_view calls this every view: when the place
; (or the dragon's nearness) calls for another song, copy it into
; mus_sbuf and play it - after the jingle, if one is playing.
;                                           trashes A,X,Y, ptr, dstp
;----------------------------------------------------------------
        .ASSERT <VRAM_MC2 = 0, error, "mus_region: VRAM_MC2 page-aligned"
mus_region:
        LDA     mus_lock        ; the victory screen keeps its own music
        BNE     @same
        JSR     mus_want
        CMP     mus_cur
        BEQ     @same
        STA     mus_cur
        TAX
        LDA     mus_off_lo,X
        STA     ptr
        LDA     mus_off_hi,X
        CLC
        ADC     #>VRAM_MC2
        STA     ptr+1
        LDA     mus_len_lo,X
        STA     mc_n
        LDA     mus_len_hi,X
        STA     mc_n+1
        LDA     #<mus_sbuf
        STA     dstp
        LDA     #>mus_sbuf
        STA     dstp+1
        LDA     mus_pg,X
        JSR     mus_copy        ; (the driver only runs in frame_wait)
        LDA     mu_jing
        BNE     @same           ; mu_end starts it
        LDA     #<mus_sbuf
        LDY     #>mus_sbuf
        JMP     mu_play
@same:
        RTS

; mus_want - A = the song for here: the place's, or the boss's in
; the dungeon while the dragon is on screen (a little further once
; its music has started, so it doesn't flip at the edge).  trashes X,Y
BOSS_NEAR_X     = 10            ; the view is 20 x 10 tiles
BOSS_NEAR_Y     = 5
mus_want:
        LDX     loc
        CPX     #LOC_DUNG
        BEQ     @dung
        LDA     loc_song,X
        RTS
@dung:
        LDX     #MAXMON-1
@m:
        LDA     mon_type,X
        CMP     #M_BOSS
        BEQ     @boss
        DEX
        BPL     @m
@calm:
        LDA     #MU_DUNGEON
        RTS
@boss:
        LDA     #0              ; slack
        LDY     mus_cur
        CPY     #MU_BOSS
        BNE     @slack
        LDA     #4
@slack:
        STA     mus_t
        LDA     mon_x,X
        SEC
        SBC     px
        BCS     @xp
        EOR     #$FF
        INC     A
@xp:
        SEC
        SBC     mus_t
        BCC     @y
        CMP     #BOSS_NEAR_X
        BCS     @calm
@y:
        LDA     mon_y,X
        SEC
        SBC     py
        BCS     @yp
        EOR     #$FF
        INC     A
@yp:
        SEC
        SBC     mus_t
        BCC     @near
        CMP     #BOSS_NEAR_Y
        BCS     @calm
@near:
        LDA     #MU_BOSS
        RTS

        .ASSERT LOC_WORLD = 0 && LOC_TOWN = 1 && LOC_DUNG = 2 && LOC_CASTLE = 3 && LOC_SHRINE = 4 && LOC_BARROW = 5, error, "loc_song order"
loc_song:
        .BYTE   MU_OVERWORLD, MU_TOWN, MU_DUNGEON, MU_CASTLE, MU_SHRINE, MU_DUNGEON
mus_pg:
        .REPEAT MUS_SONGS, i
            .BYTE   .IDENT(.SPRINTF("MUS_%d_PG", i))
            .ENDREPEAT
mus_off_lo:
            .REPEAT MUS_SONGS, i
                .BYTE   <.IDENT(.SPRINTF("MUS_%d_OFF", i))
                .ENDREPEAT
mus_off_hi:
                .REPEAT MUS_SONGS, i
                    .BYTE   >.IDENT(.SPRINTF("MUS_%d_OFF", i))
                    .ENDREPEAT
mus_len_lo:
                    .REPEAT MUS_SONGS, i
                        .BYTE   <.IDENT(.SPRINTF("MUS_%d_LEN", i))
                        .ENDREPEAT
mus_len_hi:
                        .REPEAT MUS_SONGS, i
                            .BYTE   >.IDENT(.SPRINTF("MUS_%d_LEN", i))
                            .ENDREPEAT

;----------------------------------------------------------------
; Jingles: each stops the song, plays once, then the song starts
; again.  jg_win / jg_death end the game: nothing follows them.
;----------------------------------------------------------------
jg_quest:
                            LDA     #<(mus_jbuf+JG_QUEST)
                            LDY     #>(mus_jbuf+JG_QUEST)
                            BRA     jg_play
jg_item:
                            LDA     #<(mus_jbuf+JG_ITEM)
                            LDY     #>(mus_jbuf+JG_ITEM)
                            BRA     jg_play
jg_level:
                            LDA     #<(mus_jbuf+JG_LEVEL)
                            LDY     #>(mus_jbuf+JG_LEVEL)
                            BRA     jg_play
jg_rest:
                            LDA     #<(mus_jbuf+JG_REST)
                            LDY     #>(mus_jbuf+JG_REST)
                            BRA     jg_play
jg_win:
                            LDX     #$FF
                            STX     mus_cur
                            LDA     #<(mus_jbuf+JG_WIN)
                            LDY     #>(mus_jbuf+JG_WIN)
                            BRA     jg_play
jg_death:
                            LDX     #$FF
                            STX     mus_cur
                            LDA     #<(mus_jbuf+JG_DEATH)
                            LDY     #>(mus_jbuf+JG_DEATH)
jg_play:
                            LDX     #1
                            STX     mu_jing
                            JMP     mu_play

;----------------------------------------------------------------
; music_start - the title theme.
;----------------------------------------------------------------
music_start:
                            STZ     mu_jing
                            LDA     #<song_title
                            LDY     #>song_title
                            JMP     mu_play

;----------------------------------------------------------------
; Note periods for the 2 MHz PSG clock, C2-B6 (notes 1-60):
; period = round(2000000 / (16 * Hz)), A4 = 440 Hz.
; tools/validate.py recomputes them from PSG_CLOCK.
;----------------------------------------------------------------
note_lo:
                            .BYTE   <1911, <1804, <1703, <1607, <1517, <1432, <1351, <1276, <1204, <1136, <1073, <1012; C2-B2
                            .BYTE   <956, <902, <851, <804, <758, <716, <676, <638, <602, <568, <536, <506; C3-B3
                            .BYTE   <478, <451, <426, <402, <379, <358, <338, <319, <301, <284, <268, <253; C4-B4
                            .BYTE   <239, <225, <213, <201, <190, <179, <169, <159, <150, <142, <134, <127; C5-B5
                            .BYTE   <119, <113, <106, <100, <95, <89, <84, <80, <75, <71, <67, <63; C6-B6
note_hi:
                            .BYTE   >1911, >1804, >1703, >1607, >1517, >1432, >1351, >1276, >1204, >1136, >1073, >1012
                            .BYTE   >956, >902, >851, >804, >758, >716, >676, >638, >602, >568, >536, >506
                            .BYTE   >478, >451, >426, >402, >379, >358, >338, >319, >301, >284, >268, >253
                            .BYTE   >239, >225, >213, >201, >190, >179, >169, >159, >150, >142, >134, >127
                            .BYTE   >119, >113, >106, >100, >95, >89, >84, >80, >75, >71, >67, >63
C2                                  = 1
Cs2                                 = 2
D2                                  = 3
Ds2                                 = 4
E2                                  = 5
F2                                  = 6
Fs2                                 = 7
G2                                  = 8
Gs2                                 = 9
A2                                  = 10
As2                                 = 11
B2                                  = 12
C3                                  = 13
Cs3                                 = 14
D3                                  = 15
Ds3                                 = 16
E3                                  = 17
F3                                  = 18
Fs3                                 = 19
G3                                  = 20
Gs3                                 = 21
A3                                  = 22
As3                                 = 23
B3                                  = 24
C4                                  = 25
Cs4                                 = 26
D4                                  = 27
Ds4                                 = 28
E4                                  = 29
F4                                  = 30
Fs4                                 = 31
G4                                  = 32
Gs4                                 = 33
A4                                  = 34
As4                                 = 35
B4                                  = 36
C5                                  = 37
Cs5                                 = 38
D5                                  = 39
Ds5                                 = 40
E5                                  = 41
F5                                  = 42
Fs5                                 = 43
G5                                  = 44
Gs5                                 = 45
A5                                  = 46
As5                                 = 47
B5                                  = 48
C6                                  = 49
Cs6                                 = 50
D6                                  = 51
Ds6                                 = 52
E6                                  = 53
F6                                  = 54
Fs6                                 = 55
G6                                  = 56
Gs6                                 = 57
A6                                  = 58
As6                                 = 59
B6                                  = 60

;----------------------------------------------------------------
; The title theme: song TITLE in art/music.txt, written out by
; tools/pack_assets.py (it plays before WYRMHOLD.GFX is loaded).
;----------------------------------------------------------------
                            .INCLUDE "title_song.inc"

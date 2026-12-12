;______________________________________________________________________________
;  ending.asm - the illustrated victory and defeat screens (AV_OVERHAUL.md
;  Phase 6 step 3).  Both stay in map mode with the HUD rows as the text
;  box (end_rows); neither needs sprite patterns of its own.
;
;  victory: the view fades from the throne room out to the castle and its
;  river (the title's view), the WYRMHOLD logo comes up, fireworks (the
;  chest sparkle, recolored at random) burst over the castle, the fanfare
;  plays and then the title theme.
;  defeat: the place where the hero fell drains to a dying red, the hero
;  lies fallen (upside down), and the falling jingle plays.
;______________________________________________________________________________

END_SPARK0      = 8             ; fireworks: sprites 8-15 (the logo is 0-7)
END_SPARKS      = 8
END_SETTLE      = 120           ; frames before a key counts (2 s): keys
                                ; still coming from the fight are eaten
SPF_FALLEN      = $05           ; shown, upside down
        .assert SP_SPARKLE2 = SP_SPARKLE+1, error, "sparkle frames"

;----------------------------------------------------------------
; victory - the champion's screen; returns after a key.
;----------------------------------------------------------------
victory:
        JSR     jg_win          ; the fanfare (no region song after it)
        LDA     #1              ; the place's song stays away
        STA     mus_lock
        JSR     mon_clear_all   ; nobody left on the map
        STZ     turn_phase      ; full daylight
        STZ     pfacing         ; the hero faces us
        LDA     #LOC_WORLD
        STA     loc
        LDA     #TTL_PX
        STA     px
        LDA     #TTL_PY
        STA     py
        JSR     render_view     ; fades out the hall, in on the castle
        JSR     end_rows
        LDX     #9
        LDY     #20
        JSR     locate
        LDA     #C_HUDLOC
        STA     CURCOLOR
        PRINTMSG win1
        LDA     #' '        ; (a FARCALL trashes A: load it each time)
        JSR     putc
        LDA     #' '
        JSR     putc
        LDA     discovery_flags
        AND     #DISC_BARROW
        BNE     @crowned
        PRINTMSG win2
        LDA     #C_HUDVAL
        STA     CURCOLOR
        LDX     #20
        LDY     #21
        JSR     locate
        PRINTMSG win3
        BRA     @win4
@crowned:
        PRINTMSG win2_crown
        LDA     #C_HUDVAL
        STA     CURCOLOR
        LDX     #16
        LDY     #21
        JSR     locate
        PRINTMSG win3_crown
@win4:
        LDX     #14
        LDY     #22
        JSR     locate
        PRINTMSG win4
        LDA     #COLOR(P_FOAM, HUDBG)
        STA     CURCOLOR
        LDX     #2
        LDY     #23
        JSR     locate
        PRINTMSG win_credit1
        LDA     #' '
        JSR     putc
        PRINTMSG win_credit2
        LDA     #C_HUDHINT
        STA     CURCOLOR
        LDX     #62
        LDY     #23
        JSR     locate
        PRINTMSG anykey
; the logo, and the fireworks start hidden
        JSR     cg_enter
        LDA     #$01
        STA     VRAM_TEXT+VREG_SPRHOLD
        JSR     ttl_logo
        LDA     #$02
        STA     VRAM_TEXT+VREG_SPRHOLD
        JSR     cg_exit
        STZ     ttl_t
        STZ     end_song
        JSR     drainkeys
        LDA     #END_SETTLE
        STA     ttl_n
@settle:
        JSR     end_frame
        JSR     getkey          ; (read and ignored)
        DEC     ttl_n
        BNE     @settle
        JSR     drainkeys
@wait:
        JSR     end_frame
        JSR     getkey
        BEQ     @wait
        RTS

; end_frame - one victory frame: sound, water, a firework, and the
; title theme once the fanfare is over.
end_frame:
        JSR     frame_wait
        INC     ttl_t
        LDA     ttl_t
        AND     #IDLE_FLOW-1
        BNE     @spark
        JSR     anim_tick
@spark:
        LDA     ttl_t
        AND     #$07
        BNE     @music
        JSR     end_spark
@music:
        LDA     mu_jing
        ORA     end_song
        BNE     @done
        INC     end_song
        JMP     music_start     ; after the fanfare, the theme
@done:
        RTS

; end_spark - the next firework (one of END_SPARKS, in turn) bursts
; somewhere over the castle in a random color; the rest twinkle.
end_spark:
        LDA     ttl_t           ; which one: (ttl_t / 8) mod 8
        LSR     A
        LSR     A
        LSR     A
        AND     #END_SPARKS-1
        STA     ttl_q
        LDA     #36             ; x = 8 * (1..36)
        JSR     rng_d
        ASL     A
        ASL     A
        ASL     A
        STA     ttl_px
        STZ     ttl_px+1
        ROL     ttl_px+1        ; (36*8 = 288 needs the ninth bit)
        LDA     #9              ; y = 44 + 6 * (1..9)
        JSR     rng_d
        STA     ttl_py
        ASL     A
        CLC
        ADC     ttl_py
        ASL     A
        CLC
        ADC     #44
        STA     ttl_py
        LDA     #16             ; color offset 0-15
        JSR     rng_d
        DEC     A
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        ORA     #$01            ; shown, normal size
        STA     ttl_fl
        JSR     cg_enter
        LDA     ttl_q
        CLC
        ADC     #END_SPARK0
        TAX
        LDA     ttl_t           ; the two frames, by turns
        LSR     A
        LSR     A
        LSR     A
        LSR     A
        AND     #$01
        CLC
        ADC     #SP_SPARKLE
        JSR     ttl_putf
        JMP     cg_exit

;----------------------------------------------------------------
; defeat - game_over_common (wyrmhold.asm) calls this with the cause
; line in numarg: the world drains to red, the hero falls.
;----------------------------------------------------------------
defeat:
        JSR     jg_death
        JSR     cg_enter        ; the hero, fallen where he stood
        LDA     #<(VPCX*16)
        STA     ttl_px
        LDA     #>(VPCX*16)
        STA     ttl_px+1
        LDA     #VPCY*16
        STA     ttl_py
        LDA     #SPF_FALLEN
        STA     ttl_fl
        LDX     #SPN_HERO
        LDA     #SP_HERO_D1
        JSR     ttl_putf
        JSR     cg_exit
        LDX     #0              ; the colors drain to a dying red
@red:
        LDA     dth_r,X
        STA     pal_f
        LDA     dth_gb,X
        STA     pal_f+1
        STA     pal_f+2
        PHX
        JSR     pal_apply
        LDA     #6
        JSR     frames_wait
        PLX
        INX
        CPX     #4
        BNE     @red
        JSR     end_rows
        LDX     #28
        LDY     #20
        JSR     locate
        LDA     #COLOR(P_FLAME, HUDBG)
        STA     CURCOLOR
        PRINTMSG over1
        LDX     #16
        LDY     #21
        JSR     locate
        LDA     #C_HUDVAL
        STA     CURCOLOR
        LDA     numarg
        LDY     numarg+1
        JSR     prmsg
        LDX     #6
        LDY     #22
        JSR     locate
        PRINTMSG over2
        LDA     #' '
        JSR     putc
        PRINTMSG over3
        LDA     #C_HUDHINT
        STA     CURCOLOR
        LDX     #62
        LDY     #23
        JSR     locate
        PRINTMSG anykey
        JMP     end_settle
dth_r:                          ; red, green+blue scale (of 8), step by step
        .BYTE   8, 7, 7, 6
dth_gb:
        .BYTE   6, 4, 3, 2

;----------------------------------------------------------------
; end_settle - wait END_SETTLE frames eating every key (a fight's
; keys, still repeating, would end the screen unseen), then wait for
; a fresh one.                                         trashes A,X,Y
;----------------------------------------------------------------
end_settle:
        JSR     drainkeys
        LDA     #END_SETTLE
        STA     ttl_n
@eat:
        JSR     frame_wait      ; (the jingle plays on)
        JSR     getkey
        DEC     ttl_n
        BNE     @eat
        JSR     drainkeys
        JMP     getkey_block

;----------------------------------------------------------------
; end_rows - the four text rows as one blank box (the HUD's bar).
;----------------------------------------------------------------
end_rows:
        JSR     vid_enter
        LDA     #HUDY0
        JSR     hud_blank_row
        LDA     #HUDY0+1
        JSR     hud_blank_row
        LDA     #MSGY0
        JSR     hud_blank_row
        LDA     #MSGY0+1
        JSR     hud_blank_row
        JMP     vid_exit

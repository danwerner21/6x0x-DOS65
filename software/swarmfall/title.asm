;______________________________________________________________________________
;  title.asm - the title: intro page, attract demo, high scores, in turn
;
;  The intro: the stars hold still and twinkle, the SWARMFALL logo is
;  drawn in one column at a time and then shimmers, and the cast is shown
;  with its points in a small tile font.  Then a demo: a swarm flies in
;  and the computer flies the gunship (silently, scoring nothing) until
;  the ship is lost, the wave is cleared or DEMO_FRAMES pass.  Then the
;  high score table (scores.asm).  The title tune plays throughout.
;  Space / fire starts a game from any page; ESC quits.
;
;  (tools/pack.py reads the TTEXT lines and PREVIEW notes here to draw
;  its preview of this page.)
;______________________________________________________________________________

TITLE_FRAMES    = 600           ; the intro: 10 s
DEMO_FRAMES     = 1500          ; the demo: 25 s at most

; tile text: string at tile col,row in palette color colr (Mixed mode
; tile rows 0-19; cells mapped: JSR cells_on)
        .MACRO  TTEXT col, row, str, colr
        LDA     #colr
        STA     txt_color
        LDX     #col
        LDY     #row
        LDA     #<str
        STA     strp
        LDA     #>str
        STA     strp+1
        JSR     tile_text
        .ENDMACRO

;----------------------------------------------------------------
; title_screen - C clear = start a game, C set = quit to DOS/65
;----------------------------------------------------------------
title_screen:
        LDA     #1
        STA     attract         ; effects silent, scores nothing
        STZ     in_game
        STZ     drone_on
        STZ     lvl
        JSR     title_quiet
        LDA     #30             ; ignore a fire button still held
        STA     ready_t
        LDA     #SONG_TITLE
        JSR     mus_start
@intro:
        JSR     intro_show
@il:
        JSR     title_input
        BCS     @quit
        BNE     @play
        JSR     intro_step
        JSR     timers
        JSR     frame_end
        JSR     title_tick
        BNE     @il
        JSR     demo_show
@dl:
        JSR     title_input
        BCS     @quit
        BNE     @play
        JSR     demo_ai
        JSR     world_step
        JSR     frame_end
        JSR     demo_over
        BNE     @dl
        JSR     scores_show
@hl:
        JSR     title_input
        BCS     @quit
        BNE     @play
        JSR     timers
        JSR     frame_end
        JSR     title_tick
        BNE     @hl
        BRA     @intro
@play:
        CLC
        RTS
@quit:
        SEC
        RTS

; title_input - C set: quit.  Otherwise A <> 0 (Z clear): start.
title_input:
        JSR     read_input
        LDA     k_quit
        BNE     @q
        LDA     ready_t
        BEQ     @k
        DEC     ready_t
        LDA     #0
        CLC
        RTS
@k:
        LDA     k_fire
        ORA     k_start
        CLC
        RTS
@q:
        SEC
        RTS

; title_tick - count title_t down; Z set when it reaches 0
title_tick:
        LDA     title_t
        BNE     @d
        DEC     title_t+1
@d:
        DEC     title_t
        LDA     title_t
        ORA     title_t+1
        RTS

; title_quiet - nothing in play: objects, bursts, shot, shield, ship
title_quiet:
        LDX     #NOBJ-1
@o:
        STZ     ostate,X
        STZ     oflags,X
        DEX
        BPL     @o
        STZ     exp_t
        STZ     exp_t+1
        STZ     shot_on
        STZ     shield_t
        STZ     shield_cd
        STZ     shield_cd+1
        STZ     ship_vis
        STZ     stutter_t
        STZ     hive_on
        STZ     death_t
        LDA     #1              ; no ship in play, so no dives
        STA     ship_dead
        RTS

; title_text - the text rows under every page
title_text:
        JSR     txt_on
        LDY     #ROW_INFO
        JSR     clear_row
        TEXTAT  26, ROW_MSG, s_press, TC_MSG
        TEXTAT  4, ROW_HELP, s_help, TC_HELP
        LDA     #1
        STA     hud_dirty
        JMP     vid_off

;----------------------------------------------------------------
; The intro page
;----------------------------------------------------------------
intro_show:
        SETW16  title_t, TITLE_FRAMES
        LDA     #1
        STA     stars_hold
        STZ     scroll_y
        STZ     stutter_t
        STZ     logo_cols
        JSR     title_quiet
; the cast: a mite, a hornet and a queen beside their lines, the ship at
; the foot
        LDX     #2
@c:
        JSR     obj_stop
        LDA     #BS_FORM
        STA     ostate,X
        TXA
        STA     b_kind,X        ; object 0 mite, 1 hornet, 2 queen
        LDA     #2
        STA     b_hp,X          ; (a whole shell)
        LDA     #CAST_X
        STA     ox_lo,X
        STZ     ox_hi,X
        LDA     cast_y,X
        STA     oy_lo,X
        STZ     oy_hi,X
        DEX
        BPL     @c
        SETW16  ship_x, CAST_X
        LDA     #1
        STA     ship_vis
        JSR     draw_stars
        JSR     cells_on
        TTEXT   13, 6, t_story1, $05
        TTEXT   17, 7, t_story2, $05
        TTEXT   32, 9, t_mite, $09
        TTEXT   32, 12, t_hornet, $0D
        TTEXT   32, 15, t_queen, $07
        TTEXT   43, 16, t_queen2, $0F
        TTEXT   32, 18, t_ship1, $0B
        TTEXT   32, 19, t_ship2, $0F
        JSR     vid_off
        JSR     title_text
        JMP     pace_reset

CAST_X          = 104
; PREVIEW MITE1 104 68
; PREVIEW HORNET1 104 92
; PREVIEW QUEEN1 104 116
; PREVIEW SHIP1 104 142
cast_y:
        .BYTE   68, 92, 116

; intro_step - draw the logo in, a column a frame; then make it shimmer
intro_step:
        JSR     cells_on
        LDX     logo_cols
        CPX     #LOGO_W
        BCS     @shim
        LDY     #LOGO_ROWS-1
@r:
        JSR     logo_row_ptrs
        LDA     logo_idx,Y      ; this row's start in logo_map
        CLC
        ADC     logo_cols
        TAX
        LDA     logo_map,X
        BNE     @g
        LDA     #G_BLANK        ; clears any star there
@g:
        PHY
        LDY     logo_cols
        STA     (vptr),Y
        LDA     #0
        STA     (c2ptr),Y
        PLY
        LDA     shimmer,Y
        PHY
        LDY     logo_cols
        STA     (cptr),Y
        PLY
        DEY
        BPL     @r
        INC     logo_cols
        JMP     vid_off
@shim:
        DEC     logo_wait
        BPL     @off
        LDA     #5
        STA     logo_wait
        INC     logo_phase
        LDY     #LOGO_ROWS-1
@sr:
        JSR     logo_row_ptrs
        TYA
        CLC
        ADC     logo_phase
        AND     #3
        TAX
        LDA     shimmer,X
        PHY
        LDY     #LOGO_W-1
@sc:
        STA     (cptr),Y
        DEY
        BPL     @sc
        PLY
        DEY
        BPL     @sr
@off:
        JMP     vid_off

shimmer:
        .BYTE   $04, $05, $06, $07; white, yellow, orange, red

; logo_row_ptrs - vptr / cptr / c2ptr to logo row Y's first tile.  Keeps Y.
logo_row_ptrs:
        LDA     logo_rlo,Y
        STA     vptr
        STA     cptr
        STA     c2ptr
        LDA     logo_rhi,Y
        STA     vptr+1
        CLC
        ADC     #>(WIN_COLOR-WIN)
        STA     cptr+1
        LDA     logo_rhi,Y
        CLC
        ADC     #>(WINB-WIN)
        STA     c2ptr+1
        RTS

logo_rlo:
        .REPEAT LOGO_ROWS, I
            .BYTE   <(WIN+(LOGO_TOP+I)*80+LOGO_COL)
            .ENDREP
logo_rhi:
            .REPEAT LOGO_ROWS, I
                .BYTE   >(WIN+(LOGO_TOP+I)*80+LOGO_COL)
                .ENDREP
logo_idx:
                .REPEAT LOGO_ROWS, I
                    .BYTE   I*LOGO_W
                    .ENDREP

; tile_text - 0-terminated string strp at tile col X, row Y, color
; txt_color, in the small tile font (cells mapped)
tile_text:
                    JSR     txt_addr        ; vptr / cptr; c2ptr is $1000 above vptr
                    LDA     vptr
                    STA     c2ptr
                    LDA     vptr+1
                    CLC
                    ADC     #>(WINB-WIN)
                    STA     c2ptr+1
                    LDY     #0
@l:
                    LDA     (strp),Y
                    BEQ     @d
                    SEC
                    SBC     #32
                    CMP     #64
                    BCC     @m
                    LDA     #0              ; outside 32-95: a space
@m:
                    TAX
                    LDA     font_map,X
                    STA     (vptr),Y
                    LDA     txt_color
                    STA     (cptr),Y
                    LDA     #0
                    STA     (c2ptr),Y
                    INY
                    BNE     @l
@d:
                    RTS

;----------------------------------------------------------------
; The demo: a swarm flies in and the computer flies the ship
;----------------------------------------------------------------
demo_show:
                    SETW16  title_t, DEMO_FRAMES
                    JSR     title_quiet
                    STZ     stars_hold
                    JSR     draw_stars
                    JSR     title_text
                    JSR     txt_on
                    TEXTAT  36, ROW_INFO, s_demo, TC_LABEL
                    JSR     vid_off
                    SETW16  ship_x, SHIP_X0 ; a ship, as ship_spawn but quietly
                    STZ     ship_dead
                    LDA     #1
                    STA     ship_vis
                    STA     lives
                    STZ     mv_dir
                    STZ     ready_t
                    LDA     title_type      ; each kind of wave in turn
                    STA     wave_type
                    INC     A
                    CMP     #NTITLETYPES
                    BCC     @t
                    LDA     #0
@t:
                    STA     title_type
                    JSR     wave_setup
                    JMP     pace_reset

; demo_over - Z set when the demo is done: the ship lost (and its
; explosion over), the wave cleared, or time up
demo_over:
                    LDA     bugs_left
                    BEQ     @done
                    LDA     ship_dead
                    BEQ     @t
                    LDA     death_t
                    BEQ     @done
@t:
                    JMP     title_tick
@done:
                    LDA     #0
                    RTS

;----------------------------------------------------------------
; demo_ai - the computer's turn at the controls (after title_input, so
; it sets mv_dir / k_fire / k_shield over the real input).  A stinger or
; diving bug close above: shield if it is ready, else move away from it.
; Otherwise: under the nearest bug, and fire when lined up.
;----------------------------------------------------------------
demo_ai:
                    LDA     ship_dead
                    BEQ     @go
                    RTS
@go:
                    LDA     #255
                    STA     ai_best
                    STA     ai_tgt
                    LDX     #O_STING
@s:
                    LDA     ostate,X
                    BEQ     @sn
                    JSR     ai_danger
                    BCS     @flee
@sn:
                    INX
                    CPX     #O_STING+NSTING
                    BNE     @s
                    LDX     #NBUGS-1
@b:
                    LDA     ostate,X
                    BEQ     @bn
                    LDA     oy_hi,X
                    BNE     @bn             ; above the screen
                    LDA     ostate,X
                    CMP     #BS_PEEL
                    BCC     @tg
                    CMP     #BS_RETURN
                    BEQ     @tg
                    JSR     ai_danger       ; flying: a danger when close
                    BCS     @flee
@tg:
                    JSR     dx_ship         ; the nearest across is the target
                    CMP     ai_best
                    BCS     @bn
                    STA     ai_best
                    STX     ai_tgt
@bn:
                    DEX
                    BPL     @b
                    STZ     mv_dir
                    LDX     ai_tgt
                    BMI     @r              ; nothing about
                    JSR     dx_ship
                    STA     tmp1
                    LDA     #1              ; target to the right: go right
                    BCS     @d
                    LDA     #$FF
@d:
                    LDY     tmp1
                    CPY     #3
                    BCS     @mv
                    LDA     #0              ; close enough: stay
@mv:
                    STA     mv_dir
                    LDA     tmp1            ; lined up: fire
                    CMP     #8
                    BCS     @r
                    LDA     #1
                    STA     k_fire
@r:
                    RTS
@flee:
                    LDA     shield_t        ; shield ready and the danger close: up
                    ORA     shield_cd
                    ORA     shield_cd+1
                    BNE     @away
                    LDA     oy_lo,X
                    CMP     #108
                    BCC     @away
                    LDA     #1
                    STA     k_shield
                    STZ     mv_dir
                    RTS
@away:
                    JSR     dx_ship
                    LDA     #$FF            ; it is to the right: go left
                    BCS     @fl
                    LDA     #1
@fl:
                    STA     mv_dir
                    RTS

; ai_danger - object X on screen, low down and within 22 steps across of
; the ship?  C set if so.  Keeps X.
ai_danger:
                    LDA     oy_hi,X
                    BNE     @no
                    LDA     oy_lo,X
                    CMP     #84
                    BCC     @no
                    CMP     #156
                    BCS     @no
                    JSR     dx_ship
                    CMP     #22
                    BCC     @yes
@no:
                    CLC
                    RTS
@yes:
                    SEC
                    RTS

; dx_ship - A = |object X's x - ship_x| (255 if farther), C set if the
; object is right of the ship (or level).  Keeps X.
dx_ship:
                    SEC
                    LDA     ox_lo,X
                    SBC     ship_x
                    STA     tmp0
                    LDA     ox_hi,X
                    SBC     ship_x+1
                    BMI     @neg
                    BEQ     @p
                    LDA     #255
                    SEC
                    RTS
@p:
                    LDA     tmp0
                    SEC
                    RTS
@neg:
                    CMP     #$FF
                    BNE     @far
                    LDA     tmp0
                    BEQ     @far            ; -256
                    EOR     #$FF
                    INC     A
                    CLC
                    RTS
@far:
                    LDA     #255
                    CLC
                    RTS

s_demo:
                    .BYTE   "- DEMO -",0

t_story1:
                    .BYTE   "A SWARM OF SPACE BUGS IS FALLING ON THE COLONY WORLDS.",0
t_story2:
                    .BYTE   "ONE GUNSHIP STANDS IN THE WAY. HOLD THE LINE!",0
t_mite:
                    .BYTE   "MITE       30 POINTS     60 WHEN DIVING",0
t_hornet:
                    .BYTE   "HORNET     50 POINTS    100 WHEN DIVING",0
t_queen:
                    .BYTE   "QUEEN     150 POINTS    400 WHEN DIVING",0
t_queen2:
                    .BYTE   "ARMOURED - TAKES TWO HITS",0
t_ship1:
                    .BYTE   "YOUR GUNSHIP: ONE SHOT AT A TIME",0
t_ship2:
                    .BYTE   "UP RAISES THE SHIELD - NO FIRING BEHIND IT",0

;______________________________________________________________________________
;  title.asm - title screen and attract demo
;
;  The title board (art/title.txt) wipes in column by column, the cast is
;  introduced one at a time with names, then the copper glows while the
;  game waits.  After about 10 s the robot plays a round on its own (the
;  demo: silent, scores nothing); then the title comes round again.
;______________________________________________________________________________

TW_TIMEOUT      = 0             ; title_wait results
TW_START        = 1
TW_QUIT         = 2

CAST_Y          = 14*8
DEMO_FRAMES     = 1500          ; at most 25 s

; title_screen - C clear = start a game, C set = quit to DOS/65
title_screen:
@again:
        JSR     title_show
        CMP     #TW_START
        BEQ     @start
        CMP     #TW_QUIT
        BEQ     @quit
        JSR     run_demo
        CMP     #TW_START
        BNE     @again          ; ESC or the demo ended: title again
@start:
        JSR     title_leave
        CLC
        RTS
@quit:
        JSR     title_leave
        SEC
        RTS

; title_leave - glow off (copper back to normal), cast hidden, rows clear
title_leave:
        JSR     snd_stop
        STZ     glow_on
        LDA     #2
        STA     pal_flash
        LDA     #1
        STA     hide_all
        STA     hide_robot
        JSR     txt_on
        LDY     #21
        JSR     clear_row
        LDY     #ROW_MSG
        JSR     clear_row
        JMP     vid_off

;----------------------------------------------------------------
; title_show - the whole title sequence.  A = TW_*.
;----------------------------------------------------------------
title_show:
        JSR     snd_stop
        LDA     #SONG_TITLE
        JSR     mus_start
        LDA     #1
        STA     hide_all
        STA     hide_robot
        STZ     pop_t
        STZ     bonus_t
        STZ     bonus_t+1
        STZ     robot_dying
        STZ     glow_on
        STZ     board           ; the title is in copper
        LDA     #2
        STA     pal_flash
        LDA     #1
        STA     hud_dirty
        JSR     txt_on
        LDY     #21
        JSR     clear_row
        LDY     #ROW_MSG
        JSR     clear_row
        TEXTAT  10, ROW_HELP, s_help, TC_HELP
        JSR     vid_off
        JSR     cast_place
; wipe the board in, one column a frame
        STZ     tw_col
@wipe:
        SETW16  strp, title_init
        LDA     tw_col
        JSR     draw_col
        LDA     tw_col
        AND     #3
        BNE     @nt
        LDA     #SFX_TICK
        JSR     sfx_play
@nt:
        LDA     #1
        JSR     title_wait
        BEQ     @wn
        JMP     @out            ; start or quit
@wn:
        INC     tw_col
        LDA     tw_col
        CMP     #MAZE_W
        BNE     @wipe
        JSR     pace_reset
; the cast, one at a time: robot, then viruses 0-3
        STZ     tw_col          ; cast member
@cast:
        LDX     tw_col
        CPX     #NVIRUS
        BCC     @virus
        STZ     hide_robot
        BRA     @name
@virus:
        STZ     vhide,X
@name:
        STZ     hide_all
        JSR     txt_on
        LDX     tw_col
        LDA     cast_col,X
        STA     txt_color
        LDA     cast_name_lo,X
        STA     strp
        LDA     cast_name_hi,X
        STA     strp+1
        LDA     cast_tx,X
        TAX
        LDY     #21
        JSR     put_text
        JSR     vid_off
        LDA     #SFX_BIT2
        JSR     sfx_play
        LDA     #30
        JSR     title_wait
        BNE     @out
        INC     tw_col
        LDA     tw_col
        CMP     #NVIRUS+1
        BNE     @cast
; ready to play
        LDA     #<s_press
        LDY     #>s_press
        LDX     #26
        JSR     message
        LDA     #1
        STA     glow_on
        LDA     #250
        JSR     title_wait
        BNE     @out
        LDA     #250
        JSR     title_wait
        BNE     @out
        LDA     #TW_TIMEOUT
@out:
        RTS

; cast_place - robot left, viruses in a row, all hidden, looking left
cast_place:
        LDX     #ACT_ROBOT
@a:
        LDA     cast_xlo,X
        STA     ax_lo,X
        LDA     cast_xhi,X
        STA     ax_hi,X
        LDA     #CAST_Y
        STA     ay,X
        LDA     #DIR_LEFT
        STA     adir,X
        DEX
        BPL     @a
        LDA     #DIR_RIGHT
        STA     adir+ACT_ROBOT
        LDX     #NVIRUS-1
@v:
        LDA     #VS_ACTIVE
        STA     vstate,X
        STZ     vfright,X
        LDA     #1
        STA     vhide,X
        DEX
        BPL     @v
        LDA     #1
        STA     robot_moving
        STZ     hide_all        ; hidden one by one through vhide / hide_robot
        RTS

;                 virus 0   1     2     3     robot
cast_xlo:
        .BYTE   <(12*8), <(19*8), <(26*8), <(33*8), <(5*8)
cast_xhi:
        .BYTE   >(12*8), >(19*8), >(26*8), >(33*8), >(5*8)
; name, text color and column (centred under the sprite: col 2*cell+1-len/2)
;                 cast 0-3 = viruses, 4 = robot
cast_col:
        .BYTE   $06, $07, $08, $09, $0D
cast_tx:
        .BYTE   22, 35, 50, 64, 10
cast_name_lo:
        .BYTE   <s_n0, <s_n1, <s_n2, <s_n3, <s_n4
cast_name_hi:
        .BYTE   >s_n0, >s_n1, >s_n2, >s_n3, >s_n4

s_n0:
        .BYTE   "HUNTER",0
s_n1:
        .BYTE   "AMBUSHER",0
s_n2:
        .BYTE   "PINCER",0
s_n3:
        .BYTE   "DRIFTER",0
s_n4:
        .BYTE   "YOU",0

;----------------------------------------------------------------
; title_wait - A frames of title idling (robot walks on the spot,
; viruses look about, the RNG is stirred).  A = TW_* (Z set = timeout).
;----------------------------------------------------------------
title_wait:
        STA     wf_n
@l:
        INC     seed
        BNE     @s
        INC     seed+1
@s:
        INC     robot_anim
        LDA     frame_ctr       ; every 64 frames the faces turn
        AND     #63
        BNE     @in
        LDX     #NVIRUS-1
@turn:
        TXA
        CLC
        ADC     frame_ctr
        ROL     A
        ROL     A
        ROL     A
        AND     #3
        STA     adir,X
        DEX
        BPL     @turn
@in:
        JSR     read_input
        LDA     k_quit
        BNE     @quit
        LDA     k_start
        BNE     @start
        JSR     frame_end
        DEC     wf_n
        BNE     @l
        LDA     #TW_TIMEOUT
        RTS
@quit:
        LDA     #TW_QUIT
        RTS
@start:
        LDA     seed            ; the RNG must never be all zero
        ORA     seed+1
        BNE     @ok
        INC     seed
@ok:
        LDA     #TW_START
        RTS

;----------------------------------------------------------------
; draw_col - column A of the 40x19 board at strp (maze or title_init)
;----------------------------------------------------------------
draw_col:
        STA     tmp0
        JSR     cells_on
        LDY     #0
@r:
        STY     tmp1
; index = row*40 + column
        CLC
        LDA     row40_lo,Y
        ADC     tmp0
        STA     cnt
        LDA     row40_hi,Y
        ADC     #0
        STA     cnt+1
; the code there
        CLC
        LDA     strp
        ADC     cnt
        STA     ptr
        LDA     strp+1
        ADC     cnt+1
        STA     ptr+1
        LDA     (ptr)
        TAX
; VRAM offset = index * 2
        LDA     cnt
        ASL     A
        STA     vptr
        STA     cptr
        STA     c2ptr
        LDA     cnt+1
        ROL     A
        PHA
        CLC
        ADC     #>WIN
        STA     vptr+1
        PLA
        PHA
        CLC
        ADC     #>WIN_COLOR
        STA     cptr+1
        PLA
        CLC
        ADC     #>WINB
        STA     c2ptr+1
        JSR     put_cell
        LDY     tmp1
        INY
        CPY     #MAZE_H
        BNE     @r
        JMP     vid_off

; put_cell - cell code X at vptr / cptr / c2ptr (cells mapped)
put_cell:
        LDY     #0
        LDA     cell_gl,X
        STA     (vptr),Y
        LDA     cell_c1,X
        STA     (cptr),Y
        LDA     cell_c2,X
        STA     (c2ptr),Y
        INY
        LDA     cell_gr,X
        STA     (vptr),Y
        LDA     cell_c1,X
        STA     (cptr),Y
        LDA     cell_c2,X
        STA     (c2ptr),Y
        RTS

row40_lo:
        .REPEAT MAZE_H, I
            .BYTE   <(I*MAZE_W)
            .ENDREP
row40_hi:
            .REPEAT MAZE_H, I
                .BYTE   >(I*MAZE_W)
                .ENDREP

;----------------------------------------------------------------
; run_demo - the robot plays level 1 on its own until it is caught,
; clears the board or DEMO_FRAMES pass.  Silent; scores nothing.
; A = TW_START if the player pressed start, else TW_TIMEOUT.
;----------------------------------------------------------------
run_demo:
                JSR     snd_stop        ; the demo is silent
                LDA     #1
                STA     demo_mode
                STZ     glow_on
                LDA     #2
                STA     pal_flash
                STZ     lvl
                STZ     board
                LDA     lives
                PHA
                JSR     txt_on
                LDY     #21
                JSR     clear_row
                JSR     vid_off
                JSR     maze_reset
                JSR     reset_actors
                STZ     hide_all
                STZ     hide_robot
                LDA     #<s_demo
                LDY     #>s_demo
                LDX     #22
                JSR     message
                SETW16  demo_t, DEMO_FRAMES
@loop:
                JSR     read_input
                LDA     k_start
                BNE     @start
                LDA     k_quit
                BNE     @end
                JSR     demo_steer
                JSR     robot_update
                JSR     bonus_check
                JSR     targets_prep
                JSR     viruses_update
                JSR     check_hits
                BNE     @lost
                LDA     bits_left
                ORA     bits_left+1
                BEQ     @end
                JSR     game_timers
                JSR     frame_end
                LDA     demo_t
                BNE     @d
                DEC     demo_t+1
@d:
                DEC     demo_t
                LDA     demo_t
                ORA     demo_t+1
                BNE     @loop
                BRA     @end
@lost:
                JSR     lose_life       ; the short-circuit, without the sound
@end:
                LDA     #TW_TIMEOUT
                BRA     @out
@start:
                LDA     #TW_START
@out:
                STA     tmp3
                PLA
                STA     lives
                STZ     demo_mode
                STZ     hum_on
                LDA     #1
                STA     hud_dirty
                JSR     clear_message
                LDA     tmp3
                RTS

;----------------------------------------------------------------
; demo_steer - at each cell the robot picks the open way (not back)
; that scores best: a bit ahead +8, a live virus within 2 cells of it
; -24, a quarantined one +12, plus a little randomness.  Back only when
; there is no other way.
;----------------------------------------------------------------
demo_steer:
                LDX     #ACT_ROBOT
                JSR     is_aligned
                BEQ     @go
                RTS
@go:
                LDX     #NVIRUS-1
@vc:
                JSR     near_cell
                LDA     cx
                STA     dvx,X
                LDA     cy
                STA     dvy,X
                DEX
                BPL     @vc
                LDX     #ACT_ROBOT
                JSR     act_cell
                LDA     #$80
                STA     ds_best         ; -128: anything beats it
                LDA     #$FF
                STA     ds_dir
                STZ     tmp2
@d:
                LDA     adir+ACT_ROBOT
                EOR     #2
                CMP     tmp2
                BEQ     @nx             ; not straight back
                LDA     tmp2
                JSR     next_cell
                CMP     #C_OPEN_END
                BCS     @nx
                STA     tmp3
                JSR     rand
                AND     #3
                STA     ds_sc
                LDA     tmp3
                CMP     #C_BIT
                BEQ     @bit
                CMP     #C_POWER
                BNE     @vir
@bit:
                LDA     ds_sc
                CLC
                ADC     #8
                STA     ds_sc
@vir:
                JSR     ds_viruses
; signed: is ds_sc > ds_best?
                LDA     ds_sc
                SEC
                SBC     ds_best
                BEQ     @nx
                BVC     @nov
                EOR     #$80
@nov:
                BMI     @nx
                LDA     ds_sc
                STA     ds_best
                LDA     tmp2
                STA     ds_dir
@nx:
                INC     tmp2
                LDA     tmp2
                CMP     #4
                BNE     @d
                LDA     ds_dir
                BPL     @set
                LDA     adir+ACT_ROBOT  ; dead end: back
                EOR     #2
@set:
                STA     want
                RTS

; ds_viruses - add to ds_sc for every live virus within 2 cells of nx, ny
ds_viruses:
                LDX     #NVIRUS-1
@v:
                LDA     vstate,X
                CMP     #VS_ACTIVE
                BNE     @vn
                LDA     dvx,X
                SEC
                SBC     nx
                JSR     abs8
                STA     tmp0
                LDA     dvy,X
                SEC
                SBC     ny
                JSR     abs8
                CLC
                ADC     tmp0
                CMP     #3
                BCS     @vn
                LDA     vfright,X
                BEQ     @bad
                LDA     ds_sc
                CLC
                ADC     #12
                STA     ds_sc
                BRA     @vn
@bad:
                LDA     ds_sc
                SEC
                SBC     #24
                STA     ds_sc
@vn:
                DEX
                BPL     @v
                RTS

abs8:
                BPL     @r
                EOR     #$FF
                CLC
                ADC     #1
@r:
                RTS

s_demo:
                .BYTE   "DEMO  -  PRESS SPACE OR FIRE TO PLAY",0

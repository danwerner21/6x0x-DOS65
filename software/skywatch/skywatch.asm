;______________________________________________________________________________
;  SKYWATCH - a night of air defence over a valley, for the 6502PC
;  (DOS/65) with the ISA video and sound cards.
;
;  One gun battery on a mound in the middle of the valley, four towns
;  on the valley floor, bombers coming over in waves.  The gun is laid,
;  not pointed: set the barrel's elevation and the shell's fuse, fire,
;  and the shell arcs up and bursts into flak where the fuse runs out.
;  A marker shows where it will burst.  Flak destroys bombers and bombs
;  near it.  A bomb that reaches a town damages it; three ruin it.  When
;  every town is ruined the night is lost.
;
;  Video: Multicolor 80 + Mixed.  Sky and valley are tiles (tools/pack.py);
;  the gun, shells, flak, bombers and bombs are sprites.  Instruments and
;  messages are in text rows 20-23.  Sound: PSG, ticked once a frame.
;  Timing: busy-wait frames, kept at 30 a second against the RTC seconds
;  tick (game.asm, pace).
;
;  Build: make (ca65 / ld65, loads at $0800, exits through $0100).
;  Art: art/*.txt -> tools/shapes.py, tools/scene.py, tools/pack.py ->
;  data.inc (committed).
;______________________________________________________________________________
        .PSC02

        .SEGMENT "TEA"
        .ORG    $0800

        .INCLUDE "defines.asm"

;==============================================================================
; Entry
;==============================================================================
start:
        CLD
        LDA     #0
        STA     SHOWCRSR
        JSR     psg_init
        LDA     #FC_SETMODE
        STA     farfunct
        LDA     #1
        JSR     DO_FARCALL      ; 80-column text, cleared: a known state
        JSR     qs_init
        JSR     vid_init
        SETW16  wait16, WAIT_START
        STZ     pace_ok
        SETW16  seed, $1944
        STZ     hiscore
        STZ     hiscore+1
        STZ     hiscore+2
        STZ     score
        STZ     score+1
        STZ     score+2
        STZ     wave
        STZ     level
        STZ     dawn_d
        STZ     paused
        STZ     attract
        STZ     hud_on
        STZ     glow_t
        STZ     hum_vol
        STZ     gun_hurt
        STZ     reloading
        LDA     #MAG_SIZE
        STA     ammo
        STZ     joy_prev
        STZ     turn_t
        STZ     v_t
        STZ     msg_t
        STZ     kq_n
        STZ     frame_ctr
        LDA     #TC_MSG
        STA     msg_color
        STZ     g_col
        JSR     hs_load         ; (the high score table; sets hiscore)
@front:
        JSR     title_screen
        BCS     @quit
        JSR     play_game
        BRA     @front
@quit:
        JSR     restore_all
        JMP     BOOT

; data first: its constants size tables in the code
        .INCLUDE "data.inc"
        .INCLUDE "math.asm"
        .INCLUDE "video.asm"
        .INCLUDE "sound.asm"
        .INCLUDE "objects.asm"
        .INCLUDE "game.asm"
        .INCLUDE "music.asm"
        .INCLUDE "title.asm"
        .INCLUDE "scores.asm"

;==============================================================================
; Variables
;==============================================================================
; the objects: slots 0 .. NOBJ-1, and NOBJ the aim's ghost shell
o_type:
        .RES    NOBJ+1          ; OT_*
o_xf:
        .RES    NOBJ+1          ; x: fraction, whole (signed 16)
o_xl:
        .RES    NOBJ+1
o_xh:
        .RES    NOBJ+1
o_yf:
        .RES    NOBJ+1          ; y: fraction, whole (signed 16)
o_yl:
        .RES    NOBJ+1
o_yh:
        .RES    NOBJ+1
o_vxl:
        .RES    NOBJ+1          ; velocity 8.8, signed
o_vxh:
        .RES    NOBJ+1
o_vyl:
        .RES    NOBJ+1
o_vyh:
        .RES    NOBJ+1
o_t:
        .RES    NOBJ+1          ; shell: fuse; flak, blast: life
o_mxl:
        .RES    NOBJ+1          ; bomber: where it lets go (x, signed 16)
o_mxh:
        .RES    NOBJ+1
o_dr:
        .RES    NOBJ+1          ; bomber: its bomb has gone

n_type:
        .RES    NTYPES          ; how many of each in the sky (each frame)
n_shells        = n_type+OT_SHELL
n_bombers       = n_type+OT_BOMBER
n_bombs         = n_type+OT_BOMB
n_drones        = n_type+OT_DRONE
n_heads         = n_type+OT_HEAD
dr_y:
        .RES    1               ; the lowest drone diving (0 none)
wh_y:
        .RES    1               ; the lowest warhead on the screen (0 none)
vo_pat:
        .RES    1               ; place: the pattern and flags
vo_flag:
        .RES    1

; the gun
g_ang:
        .RES    1               ; from straight up, signed (256ths of a turn)
g_fuse:
        .RES    1               ; frames
fire_cd:
        .RES    1
turn_t:
        .RES    1
turn_dir:
        .RES    1               ; 1 right, $FF left
v_t:
        .RES    1               ; up / down held
v_dir:
        .RES    1               ; 1 down, $FF up
aim_xf:
        .RES    1               ; the aim point: x (16 bits) and fraction,
aim_xl:
        .RES    1
aim_xh:
        .RES    1
aim_yf:
        .RES    1               ; y and fraction
aim_y:
        .RES    1
aim_v:
        .RES    2               ; its speed, 8.8
aim_idle:
        .RES    1               ; frames since it moved
ammo:
        .RES    1               ; rounds in the magazine
reloading:
        .RES    1
load_t:
        .RES    1               ; frames to the next round loaded
gun_hurt:
        .RES    1               ; frames until the gun is mended (0: fine)

; the towns and the waves
town_hp:
        .RES    NTOWNS
town_dirty:
        .RES    NTOWNS
towns_up:
        .RES    1
wave:
        .RES    1
level:
        .RES    1               ; how hard (objects.asm): the wave, at most 24
w_bomb:
        .RES    1               ; still to come this wave: bombers,
w_drone:
        .RES    1               ; drones,
w_head:
        .RES    1               ; warheads (in this order: w_bomb-1+kind)
w_kind:
        .RES    1
w_max:
        .RES    1               ; bombers and drones at once
w_gap:
        .RES    1               ; frames between them
spawn_t:
        .RES    1
gap_t:
        .RES    1               ; frames to the next wave (0: one is on)
dawn_d:
        .RES    1               ; the sky: 0 night .. 8 dawn
mb_len:
        .RES    1               ; the message being built
over_t:
        .RES    1               ; frames left after the valley falls
score:
        .RES    3               ; BCD, low byte first
hiscore:
        .RES    3
sb_v:
        .RES    2               ; spawn_bomber, raider_new
sb_cap:
        .RES    2
sb_h:
        .RES    1
sb_t:
        .RES    1
sb_c:
        .RES    1
sb_m:
        .RES    2
msg_buf:
        .RES    64

; the card
s_xl:
        .RES    NSPR            ; sprite shadows
s_xh:
        .RES    NSPR
s_yl:
        .RES    NSPR
s_yh:
        .RES    NSPR
s_pat:
        .RES    NSPR
s_fl:
        .RES    NSPR
td_col:
        .RES    1               ; town_draw
td_row:
        .RES    1
frame_ctr:
        .RES    1
hud_on:
        .RES    1
pal_dirty:
        .RES    1
glow_t:
        .RES    1               ; the horizon glows (a town hit)
txt_color:
        .RES    1
msg_color:
        .RES    1
msg_t:
        .RES    1
g_val:
        .RES    1               ; a gauge
g_max:
        .RES    1
g_px:
        .RES    1
g_col:
        .RES    1               ; its color (0: by how full)
ic_n:
        .RES    1               ; a row of icons
ic_cells:
        .RES    1
ic_gl:
        .RES    1
ic_on:
        .RES    1
ic_off:
        .RES    1

; input
k_fire:
        .RES    1
k_reload:
        .RES    1
k_start:
        .RES    1
k_pause:
        .RES    1
k_quit:
        .RES    1
kq:
        .RES    KQ_SIZE         ; keys found since the last frame
kq_n:
        .RES    1
kq_i:
        .RES    1
pw_cnt:
        .RES    2
jy:
        .RES    1
joy_prev:
        .RES    1
joy_t:
        .RES    1
attract:
        .RES    1               ; the title pages (effects silent, no high score)
paused:
        .RES    1

; sound
sfx_on:
        .RES    1
sfx_p:
        .RES    2
sfx_p0:
        .RES    2
sfx_d:
        .RES    2
sfx_len:
        .RES    1
sfx_left:
        .RES    1
sfx_vol:
        .RES    1
sfx_reps:
        .RES    1
sfx_flags:
        .RES    1
boom_on:
        .RES    1
boom_vol:
        .RES    2
boom_dec:
        .RES    1
boom_np:
        .RES    1
boom_npdiv:
        .RES    1
boom_npt:
        .RES    1
boom_tp:
        .RES    2
hum_per:
        .RES    1               ; channel B's hum: period (x 16 us)
hum_vol:
        .RES    1               ; and volume (0: quiet)

; music
mus_on:
        .RES    1
mus_pb:
        .RES    2               ; where each voice is: bass,
mus_pc:
        .RES    2               ; melody (mus_pb+2: mv_ptrofs)
mus_sb:
        .RES    2               ; where they start (a loop)
mus_sc:
        .RES    2
mus_tb:
        .RES    1               ; frames into each voice's note
mus_tc:
        .RES    1
mus_loop:
        .RES    1
mus_top:
        .RES    1
mus_floor:
        .RES    1
mus_live:
        .RES    1
mus_ch:
        .RES    1

; the title and the demo
title_t:
        .RES    2               ; frames left on this page
guard:
        .RES    1               ; frames a key is ignored
logo_on:
        .RES    1
ix_dir:
        .RES    1               ; the intro's aim point: across,
iy_dir:
        .RES    1               ; up and down
fire_tmr:
        .RES    1               ; frames to its next shot
da_best:
        .RES    1               ; demo_ai
da_slot:
        .RES    1
da_x:
        .RES    3               ; where the target will be (fraction, 16)
da_y:
        .RES    3
da_ex:
        .RES    1
da_ey:
        .RES    1
da_dx:
        .RES    1
da_dy:
        .RES    1
da_far:
        .RES    1

; the high score table
hs_score:
        .RES    HS_N*3          ; BCD, low byte first
hs_name:
        .RES    HS_N*3
hs_hl:
        .RES    1               ; the line being entered ($FF none)
hs_i:
        .RES    1
hs_o:
        .RES    1
hs_z:
        .RES    1
ent_pos:
        .RES    1               ; the initial being typed (3: done)
ent_ofs:
        .RES    1
wf_n:
        .RES    1
ln_buf:
        .RES    20
hs_fcb:
        .RES    33
hs_buf:
        .RES    128

wait16:
        .RES    2
pace_ok:
        .RES    1
pace_sec:
        .RES    1
pace_frames:
        .RES    1

prog_end:
        .ASSERT prog_end <= SQ1_LO, error, "the program runs into the square tables"

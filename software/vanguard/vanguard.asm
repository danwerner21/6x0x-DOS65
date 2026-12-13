;______________________________________________________________________________
;  VANGUARD - a patrol cruiser on the frontier, for the 6502PC (DOS/65)
;  with the ISA video and sound cards.
;
;  The Vanguard holds a sector against raiders.  Two views at once: the
;  scanner (the whole sector from above, the Vanguard in the middle,
;  turned to its heading) and the forward view (what lies ahead, in
;  perspective, behind the crosshair).  Steer and set the speed; the
;  beam strikes what is on the crosshair and costs energy; torpedoes fly
;  straight and are few.  Shields take hits while they last, then the
;  hull.
;
;  Video: Multicolor 80 + Mixed.  Panels and stars are tiles (one-dot
;  glyphs from tools/pack.py); ships and shots are sprites.  Instruments
;  and messages are in text rows 20-23.  Sound: PSG, ticked once a frame.
;  Timing: busy-wait frames, kept at 30 a second against the RTC seconds
;  tick (game.asm, pace).
;
;  Build: make (ca65 / ld65, loads at $0800, exits through $0100).
;  Art: art/*.txt -> tools/shapes.py, tools/pack.py -> data.inc (committed).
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
        JSR     vid_init
        SETW16  wait16, WAIT_START
        STZ     pace_ok
        SETW16  seed, $1969
        STZ     hiscore
        STZ     hiscore+1
        STZ     hiscore+2
        STZ     score
        STZ     score+1
        STZ     score+2
        STZ     paused
        STZ     attract
        STZ     hud_on
        STZ     p_dead
        STZ     p_spd
        STZ     beam_t
        STZ     hit_t
        STZ     map_on
        STZ     map_redraw
        STZ     jump_t
        STZ     joy_prev
        STZ     turn_t
        STZ     msg_t
        STZ     p_mode
        STZ     kq_n
        LDA     #START_SHIPS
        STA     ships
        LDA     #TORP_START
        STA     torps
        LDA     #SHIELD_FULL
        STA     shields
        LDA     #HULL_FULL
        STA     hull
        LDA     #ENERGY_FULL
        STA     energy
        LDA     #TC_MSG
        STA     msg_color
        STZ     mus_on
        STZ     logo_on
        STZ     demo
        JSR     stars_init
        JSR     qs_init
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
        .INCLUDE "frontier.asm"
        .INCLUDE "music.asm"
        .INCLUDE "title.asm"
        .INCLUDE "scores.asm"

;==============================================================================
; Variables
;==============================================================================
; the objects: slots 0 .. NOBJ-1, the Vanguard at PL
o_type:
        .RES    NOBJ+1          ; OT_*
o_xf:
        .RES    NOBJ+1          ; x: fraction, whole (lo, hi 0-3)
o_xl:
        .RES    NOBJ+1
o_xh:
        .RES    NOBJ+1
o_yf:
        .RES    NOBJ+1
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
o_h:
        .RES    NOBJ+1          ; heading
o_t:
        .RES    NOBJ+1          ; life / timer
o_hp:
        .RES    NOBJ+1          ; beam hits left
o_cd:
        .RES    NOBJ+1          ; frames until it may fire
o_st:
        .RES    NOBJ+1          ; raider: 0 attacking, 1 breaking off
o_eh:
        .RES    NOBJ+1          ; raider: the heading it breaks off on
o_aux:
        .RES    NOBJ+1          ; raider: its slant on the attack
o_fl:
        .RES    NOBJ+1          ; raider: damaged (flickers) this long
o_cl:
        .RES    NOBJ+1          ; Shade: frames it stays visible (0: cloaked)
o_vis:
        .RES    NOBJ+1          ; in the forward view this frame
o_fu:
        .RES    NOBJ+1          ; how far ahead (units of 4)
o_qx:
        .RES    NOBJ+1          ; steps right of the crosshair
; the Vanguard
p_spd:
        .RES    1               ; 0-4
p_dead:
        .RES    1               ; frames until the next ship (0: alive)
shields:
        .RES    1
hull:
        .RES    1
energy:
        .RES    1
torps:
        .RES    1
ships:
        .RES    1
beam_t:
        .RES    1               ; the beam's lines glow
beam_cd:
        .RES    1
beam_fire:
        .RES    1               ; fired this frame: beam_check
torp_cd:
        .RES    1
turn_t:
        .RES    1
turn_dir:
        .RES    1               ; 1 right, $FF left
turn_last:
        .RES    1               ; the way it last turned
turn_idle:
        .RES    1               ; frames since it last turned
turn_v:
        .RES    2               ; turning rate, 8.8
p_hf:
        .RES    1               ; the heading's fraction
hit_t:
        .RES    1               ; the red flush
dmg:
        .RES    1
p_mode:
        .RES    1               ; power: 0 balanced, 1 shields, 2 weapons
beam_dmg:
        .RES    1
score:
        .RES    3               ; BCD, low byte first
hiscore:
        .RES    3
; the raiders
n_darts:
        .RES    1
fire_wait:
        .RES    1
bolt_dmg:
        .RES    1               ; a bolt's damage this shift
sh_wait:
        .RES    1               ; frames before the shields recharge
d_brg:
        .RES    1
d_dist:
        .RES    1
d_want:
        .RES    1
d_diff:
        .RES    1
d_rate:
        .RES    1
fb_h:
        .RES    1
sp_type:
        .RES    1
sp_off:
        .RES    2
fb_src:
        .RES    1
bc_best:
        .RES    1
bc_slot:
        .RES    1
; the frontier
sec_raid:
        .RES    NSECT           ; raiders in each sector (not the Vanguard's)
sec_post:
        .RES    NSECT           ; its outpost's health (0: none)
shift:
        .RES    1               ; the patrol shift, from 1
shift_secs:
        .RES    1               ; seconds left in it
sec_t:
        .RES    1               ; frames to the next second
fleet_t:
        .RES    1               ; seconds to the next fleet move
reinf_t:
        .RES    1               ; fleet moves to the next reinforcements
n_posts:
        .RES    1               ; outposts standing
fallen:
        .RES    1               ; the last one has gone
cur_sec:
        .RES    1               ; the Vanguard's sector
in_sector:
        .RES    1               ; 0 before the first
was_hostile:
        .RES    1               ; raiders here to clear
depot_slot:
        .RES    1               ; the depot's slot, or $FF
docked:
        .RES    1               ; 0, 1 repairing, 2 done
map_on:
        .RES    1
map_redraw:
        .RES    1
map_cur:
        .RES    1               ; the map's cursor (a sector)
cur_dx:
        .RES    1               ; cursor moves this frame
cur_dy:
        .RES    1
jump_t:
        .RES    1               ; frames left in a jump
jump_dest:
        .RES    1
es_new:
        .RES    1               ; scratch: enter_sector, shift_setup
es_n:
        .RES    1
ss_n:
        .RES    1
sr_w:
        .RES    1
sr_s:
        .RES    1
ft_said:
        .RES    1
fm_from:
        .RES    1               ; fleet_move
fm_to:
        .RES    1
fm_x:
        .RES    1
fm_y:
        .RES    1
fm_d:
        .RES    1
fm_n:
        .RES    1
np_best:
        .RES    1
np_d:
        .RES    1
sd_a:
        .RES    1
sd_t:
        .RES    1
sd_u:
        .RES    1
mb_len:
        .RES    1               ; the message being built
msg_buf:
        .RES    MSG_MAX+1
mc_s:
        .RES    1               ; map_contents
mc_col:
        .RES    1
mc_row:
        .RES    1
mc_raid:
        .RES    1
mc_colr:
        .RES    1
ln_g:
        .RES    1
; maths and the view
mk:
        .RES    1
sv_h:
        .RES    1
rxl:
        .RES    1
rxh:
        .RES    1
ryl:
        .RES    1
ryh:
        .RES    1
nr_r:
        .RES    1
at_dx:
        .RES    1
at_dy:
        .RES    1
at_ax:
        .RES    1
at_ay:
        .RES    1
at_t:
        .RES    1
hsin:
        .RES    1
hcos:
        .RES    1
pdx:
        .RES    1
pdy:
        .RES    1
p_f8:
        .RES    1               ; forward, scaled to 128-255
p_rec:
        .RES    1               ; its reciprocal (rec_tab)
pq:
        .RES    1
pqy:
        .RES    1
fu:
        .RES    1
vo_t:
        .RES    1
vo_t2:
        .RES    1
vo_pat:
        .RES    1
vo_flag:
        .RES    1
fs_b:
        .RES    NFAR            ; far stars: bearing, row, color
fs_y:
        .RES    NFAR
fs_c:
        .RES    NFAR
ds_x:
        .RES    NDUST           ; dust: x, y (a 256 pattern), height
ds_y:
        .RES    NDUST
ds_z:
        .RES    NDUST
; the dots
dot_x:
        .RES    2
dot_y:
        .RES    1
ac_col:
        .RES    1
ac_t:
        .RES    1
ac_t2:
        .RES    1
ac_lo:
        .RES    1
ac_hi:
        .RES    1
n_new:
        .RES    1
n_old:
        .RES    1
new_lo:
        .RES    MAXCELLS
new_hi:
        .RES    MAXCELLS
new_gl:
        .RES    MAXCELLS
new_col:
        .RES    MAXCELLS
old_lo:
        .RES    MAXCELLS
old_hi:
        .RES    MAXCELLS
ov_map:
        .RES    OV_BYTES
; sprites, written to the card each frame
s_xl:
        .RES    NSPR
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
; screen
frame_ctr:
        .RES    1
hud_on:
        .RES    1
pal_dirty:
        .RES    1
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
k_beam:
        .RES    1
k_torp:
        .RES    1
k_start:
        .RES    1
k_pause:
        .RES    1
k_quit:
        .RES    1
k_power:
        .RES    1
k_map:
        .RES    1
k_jump:
        .RES    1
kq:
        .RES    KQ_SIZE         ; keys found since the last frame
kq_n:
        .RES    1
kq_i:
        .RES    1
pw_cnt:
        .RES    2
in_spd:
        .RES    1               ; 1 up, $FF down, $80+n set
jy:
        .RES    1
joy_prev:
        .RES    1
joy_t:
        .RES    1
guard:
        .RES    1
attract:
        .RES    1               ; the front page: no sound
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
; music
mus_on:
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
mus_pb:
        .RES    2               ; (mus_pb, mus_pc in a row: voice)
mus_pc:
        .RES    2
mus_sb:
        .RES    2
mus_sc:
        .RES    2
mus_tb:
        .RES    1               ; (mus_tb, mus_tc in a row)
mus_tc:
        .RES    1
; the title and the demo
title_t:
        .RES    2               ; frames left on this page
logo_on:
        .RES    1
demo:
        .RES    1               ; the demo is running
demo_t:
        .RES    1               ; its frames, up to 255
demo_wait:
        .RES    1
da_best:
        .RES    1               ; demo_ai
da_slot:
        .RES    1
da_d:
        .RES    1
da_ad:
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
ln_buf:
        .RES    20
ent_pos:
        .RES    1
ent_ofs:
        .RES    1
wf_n:
        .RES    1
hs_fcb:
        .RES    33
hs_buf:
        .RES    128
; pacing
wait16:
        .RES    2
pace_ok:
        .RES    1
pace_sec:
        .RES    1
pace_frames:
        .RES    1

prog_end:
        .ASSERT prog_end <= SQ1_LO, error, "the program must end below the square tables"

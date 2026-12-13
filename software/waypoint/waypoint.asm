;______________________________________________________________________________
;  WAYPOINT - supply runs on a frontier moon, for the 6502PC (DOS/65)
;  with the ISA video and sound cards.
;
;  A cargo lander carries supplies between pads on a moon's surface.
;  Tilt it and work the throttle against gravity with the fuel you have;
;  set down upright, slowly, with both feet on the pad under the beacon.
;
;  Video: Multicolor 80 + Mixed.  The ground is drawn in tiles made from
;  a height profile (tools/pack.py); the lander, its flame and explosions
;  are sprites.  Instruments and messages are in text rows 20-23.
;  Sound: PSG, ticked once a frame.  Timing: busy-wait frames, kept at
;  60 Hz against the RTC seconds tick (game.asm, pace).
;
;  Three moons, each its own route, gravity, colours and hazards (wind,
;  survey drones, meteor showers: hazards.asm); five deliveries clear one.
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
        JSR     hs_load
        SETW16  wait16, WAIT_START
        STZ     pace_ok
        SETW16  seed, $1969
        STZ     cam_x
        STZ     cam_x+1
        STZ     hiscore
        STZ     hiscore+1
        STZ     hiscore+2
        STZ     score
        STZ     score+1
        STZ     score+2
        STZ     paused
        STZ     attract
        STZ     mus_on
        STZ     logo_on
        STZ     hud_on
        STZ     demo_n
        STZ     burst_t
        LDA     #TC_MSG
        STA     msg_color
        LDX     #NDEBRIS-1
@d:
        STZ     d_life,X
        DEX
        BPL     @d
@front:
        JSR     title_screen
        BCS     @quit
        JSR     play_game
        JSR     keep_high
        BRA     @front
@quit:
        JSR     restore_all
        JMP     BOOT

; data first: its constants size tables in the code
        .INCLUDE "data.inc"
        .INCLUDE "video.asm"
        .INCLUDE "sound.asm"
        .INCLUDE "game.asm"
        .INCLUDE "hazards.asm"
        .INCLUDE "music.asm"
        .INCLUDE "scores.asm"
        .INCLUDE "title.asm"

;==============================================================================
; Variables
;==============================================================================
; the lander (x, y: fraction, then 16-bit whole steps; lo / hi in a row)
lx_f:
        .RES    1
lx_lo:
        .RES    1
lx_hi:
        .RES    1
ly_f:
        .RES    1
ly_lo:
        .RES    1
ly_hi:
        .RES    1
vx_s:
        .RES    1               ; velocity: 1/65536, 1/256, whole (signed)
vx_f:
        .RES    1
vx_i:
        .RES    1
vy_s:
        .RES    1
vy_f:
        .RES    1
vy_i:
        .RES    1
tilt:
        .RES    1               ; -4 (left) .. 4 (right), 22.5 degrees each
thr:
        .RES    1               ; throttle 0-16
fuel:
        .RES    2
fuel_msg:
        .RES    1               ; "out of fuel" said
ls_state:
        .RES    1               ; LS_*
ls_pad:
        .RES    1               ; the pad it stands on / last stood on
target:
        .RES    1               ; the pad to deliver to
crash_t:
        .RES    1
beep_t:
        .RES    1
cam_x:
        .RES    2               ; world x at the screen's left edge
scx:
        .RES    2               ; cam_x mod 320: the card's scroll X
map_lo:
        .RES    1               ; the card's map holds world columns map_lo..+79
cargo:
        .RES    1               ; this job's cargo (0-7)
bonus:
        .RES    2               ; time bonus left, BCD, low byte first
bonus_t:
        .RES    1
; moons
moon:
        .RES    1               ; 0 .. NMOONS-1
level:
        .RES    1               ; times round all the moons
jobs:
        .RES    1               ; deliveries on this moon
next_moon:
        .RES    1               ; set by a delivery that finishes the moon
; hazards
wind:
        .RES    1               ; -9 .. 9 (+ pushes right)
wind_tgt:
        .RES    1
wind_t:
        .RES    1
drx_lo:
        .RES    MAX_DRONES
drx_hi:
        .RES    MAX_DRONES
dr_dir:
        .RES    MAX_DRONES      ; 1 right, $FF left
shw_w:
        .RES    2               ; frames to the next shower's warning
shw_t:
        .RES    2               ; frames of shower left
warn_t:
        .RES    1
met_t:
        .RES    1
shw_dir:
        .RES    1               ; 1: meteors drift right
h_hit:
        .RES    1               ; a drone / meteor met the lander this frame
m_st:
        .RES    NMET            ; 0 none, 1 falling, 2.. a puff counting down
m_xf:
        .RES    NMET
m_xlo:
        .RES    NMET
m_xhi:
        .RES    NMET
m_yf:
        .RES    NMET
m_ylo:
        .RES    NMET
m_yhi:
        .RES    NMET
m_vxf:
        .RES    NMET
m_vxi:
        .RES    NMET
m_vyf:
        .RES    NMET
m_vyi:
        .RES    NMET
; explosion
burst_t:
        .RES    1
burst_pat:
        .RES    1
burst_x:
        .RES    2
burst_y:
        .RES    2
d_life:
        .RES    NDEBRIS
d_xf:
        .RES    NDEBRIS
d_xlo:
        .RES    NDEBRIS
d_xhi:
        .RES    NDEBRIS
d_yf:
        .RES    NDEBRIS
d_ylo:
        .RES    NDEBRIS
d_yhi:
        .RES    NDEBRIS
d_vxf:
        .RES    NDEBRIS
d_vxi:
        .RES    NDEBRIS
d_vyf:
        .RES    NDEBRIS
d_vyi:
        .RES    NDEBRIS
; input (k_start k_pause k_quit in this order: key_map)
k_start:
        .RES    1
k_pause:
        .RES    1
k_quit:
        .RES    1
in_tilt:
        .RES    1               ; this frame: -1 / 0 / 1
in_thr:
        .RES    1               ; 1 up, $FF down, $80 cut, $81-$89 set 0-8
joy_prev:
        .RES    1
joy_t:
        .RES    1
; game
score:
        .RES    3               ; BCD, low byte first
hiscore:
        .RES    3
lives:
        .RES    1
in_game:
        .RES    1
paused:
        .RES    1
hud_dirty:
        .RES    1
txt_color:
        .RES    1
msg_color:
        .RES    1
msg_len:
        .RES    1
msg_buf:
        .RES    64
frame_ctr:
        .RES    1
wf_n:
        .RES    1
flash_t:
        .RES    1
tw_wait:
        .RES    1
tw_phase:
        .RES    1
; drawing a column
dc_map:
        .RES    1
dc_world:
        .RES    1
dc_srow:
        .RES    1
dc_pad:
        .RES    1
dc_solid:
        .RES    1
dc_row:
        .RES    1
; pacing
wait16:
        .RES    2
pace_ok:
        .RES    1
pace_frames:
        .RES    1
pace_sec:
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
        .RES    2               ; 8.8, high byte = PSG volume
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

; title, music, scores
attract:
        .RES    1               ; the title: effects silent
logo_on:
        .RES    1
hud_on:
        .RES    1               ; the instruments are drawn
ready_t:
        .RES    1
title_t:
        .RES    2
demo_n:
        .RES    1               ; the demo's last target pad
demo_flown:
        .RES    1
demo_wait:
        .RES    1
demo_tt:
        .RES    1
demo_dx:
        .RES    1
demo_alt:
        .RES    1
demo_want:
        .RES    1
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
hs_score:
        .RES    HS_N*3
hs_name:
        .RES    HS_N*3
hs_hl:
        .RES    1
hs_i:
        .RES    1
hs_o:
        .RES    1
hs_z:
        .RES    1
ent_pos:
        .RES    1
ent_ofs:
        .RES    1
ln_buf:
        .RES    20
hs_fcb:
        .RES    33
hs_buf:
        .RES    128

; the current moon (data.inc: ground, col_*, pad_*, gravity ... are in
; here).  It reuses the sprite patterns' memory: they are only needed
; once, when vid_init loads them into the card.
moon_work       = pattern_data
        .ASSERT MOON_SIZE <= NPATTERNS*128, error, "moon_work must fit in pattern_data"

prog_end:
        .ASSERT prog_end <= $A000, error, "program must end below $A000 (video window)"

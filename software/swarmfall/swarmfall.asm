;______________________________________________________________________________
;  SWARMFALL - a space shooter for the 6502PC (DOS/65) with the ISA video
;  and sound cards.
;
;  A gunship holds the bottom of the screen while a swarm of space bugs
;  hangs in formation above it, swaying and breathing, and peels off to
;  dive.  Mites home straight in; hornets weave and drop stingers.  The
;  ship has one shot at a time and a short shield on a recharge.
;
;  Video: Multicolor 80 + Mixed.  The 80x20 tile map is a starfield; the
;  card's Y scroll moves it down for falling stars (no redrawing), and
;  palette entries 1-3 twinkle.  Everything that moves is a sprite (all
;  32 are used).  Score and messages are in text rows 20-23.
;  Sound: PSG, ticked once a frame.  Timing: busy-wait frames, kept at
;  60 Hz against the RTC seconds tick (game.asm, pace).
;
;  Build: make (ca65 / ld65, loads at $0800, exits through $0100).
;  Art: art/*.txt -> tools/pack.py -> data.inc (committed).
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
        SETW16  seed, $5EED
        LDA     #(FX_MIN+FX_MAX)/2
        STA     fx_c
        LDA     #1
        STA     fx_dir
        JSR     hs_load         ; the high score table (SWARMFAL.HI)
        STZ     score
        STZ     score+1
        STZ     score+2
@title:
        JSR     title_screen
        BCS     @quit
        JSR     play_game
        BRA     @title
@quit:
        JSR     restore_all
        JMP     BOOT

; data first: its constants (LOGO_*, SP_*, ...) size tables in the code
        .INCLUDE "data.inc"
        .INCLUDE "video.asm"
        .INCLUDE "sound.asm"
        .INCLUDE "music.asm"
        .INCLUDE "objects.asm"
        .INCLUDE "game.asm"
        .INCLUDE "title.asm"
        .INCLUDE "hive.asm"
        .INCLUDE "scores.asm"

;==============================================================================
; Variables (zeroed in the .COM file; set up again where it matters)
;==============================================================================
; objects: 0-17 bugs, 18-20 stingers, 21-26 shards
ox_lo:
        .RES    NOBJ
ox_hi:
        .RES    NOBJ
oxf:
        .RES    NOBJ
oy_lo:
        .RES    NOBJ
oy_hi:
        .RES    NOBJ
oyf:
        .RES    NOBJ
ovxf:
        .RES    NOBJ
ovxi:
        .RES    NOBJ
ovyf:
        .RES    NOBJ
ovyi:
        .RES    NOBJ
opat:
        .RES    NOBJ
oflags:
        .RES    NOBJ
ostate:
        .RES    NOBJ            ; bugs: BS_*; stingers, shards: 0 off, 1 on
; bugs only
b_kind:
        .RES    NBUGS
b_col:
        .RES    NBUGS
b_row:
        .RES    NBUGS
b_timer:
        .RES    NBUGS           ; BS_PEND countdown
b_fire:
        .RES    NBUGS           ; frames to the next stinger
b_hp:
        .RES    NBUGS           ; hits left (queens 2)
b_head:
        .RES    NBUGS           ; entry loop: heading 0-31
b_turn:
        .RES    NBUGS           ; entry loop: +1 / -1 per turn
b_seg:
        .RES    NBUGS           ; entry loop: frames so far
sh_life:
        .RES    NSHARD
; formation
fx_c:
        .RES    1               ; centre x
fx_dir:
        .RES    1               ; +1 / -1
col_x:
        .RES    FCOLS
row_y:
        .RES    3
divers:
        .RES    1               ; bugs out of the formation and attacking
dive_t:
        .RES    1
bugs_left:
        .RES    1
; explosions (2 bursts)
exp_t:
        .RES    2
exp_len:
        .RES    2
exp_div:
        .RES    2
exp_big:
        .RES    2
exp_xlo:
        .RES    2
exp_xhi:
        .RES    2
exp_ylo:
        .RES    2
exp_yhi:
        .RES    2
exp_pat:
        .RES    2
exp_flags:
        .RES    2
exp_next:
        .RES    1
; ship
ship_x:
        .RES    2
ship_dead:
        .RES    1
ship_vis:
        .RES    1
death_t:
        .RES    1
shot_on:
        .RES    1
shot_x:
        .RES    2
shot_y:
        .RES    1
shield_t:
        .RES    1
shield_cd:
        .RES    2
sh_disp:
        .RES    1               ; shield state shown: 0 ready 1 active 2 charge
mv_dir:
        .RES    1               ; $FF left, 0 still, 1 right
kb_dir:
        .RES    1               ; last left / right key
kb_t:
        .RES    1               ; frames that key still moves the ship
ready_t:
        .RES    1
; input (this order: key_map indexes from k_fire)
k_fire:
        .RES    1
k_shield:
        .RES    1
k_start:
        .RES    1
k_pause:
        .RES    1
k_quit:
        .RES    1
; game
score:
        .RES    3               ; BCD, low byte first
hiscore:
        .RES    3
lives:
        .RES    1
next_life:
        .RES    1               ; BCD ten thousands of the next extra ship
lvl:
        .RES    1               ; table index 0-7
wave_bcd:
        .RES    1
wave_type:
        .RES    1               ; WT_*
title_type:
        .RES    1               ; the title's swarm page shows each in turn
in_game:
        .RES    1
attract:
        .RES    1               ; title: silent, no score
hud_dirty:
        .RES    1
txt_color:
        .RES    1
frame_ctr:
        .RES    1
wf_n:
        .RES    1
; screen effects
scroll_y:
        .RES    1
star_div:
        .RES    1
stutter_t:
        .RES    1
flash_t:
        .RES    1
tw_wait:
        .RES    1
tw_phase:
        .RES    1
stars_hold:
        .RES    1               ; 1: stars do not fall (intro page)
; the hive (hive.asm)
hive_on:
        .RES    1               ; 1: the hive wave is under way
hv_state:
        .RES    1               ; HV_*
hive_y:
        .RES    1               ; screen y of its top row (signed)
hive_m0:
        .RES    1               ; tile map row of its top row
hv_row:
        .RES    1               ; entering: next row to draw (7..0)
hv_go:
        .RES    1               ; entering: rows have started to appear
hv_div:
        .RES    1               ; descending: frames to the next step
hv_t:
        .RES    1               ; blowing up: frames left
hv_grow:
        .RES    1               ; frames to the next comb regrowth
hv_sting:
        .RES    1               ; frames to the next stinger from the hive
hv_gt:
        .RES    1               ; frames to the next guard flight
hv_cell:
        .RES    1               ; the cell being worked on
hive_cells:
        .RES    HIVE_W*HIVE_H
; title
title_t:
        .RES    2
logo_cols:
        .RES    1               ; logo columns drawn so far
logo_wait:
        .RES    1
logo_phase:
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
drone_on:
        .RES    1
drone_t:
        .RES    1
drone_note:
        .RES    1
drone_vol:
        .RES    1
boom_on:
        .RES    1
boom_kind:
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
        .RES    2               ; bass: where it is, where it started
mus_pc:
        .RES    2               ; melody (must follow mus_pb: voice)
mus_sb:
        .RES    2
mus_sc:
        .RES    2
mus_tb:
        .RES    1               ; frames into the bass note
mus_tc:
        .RES    1               ; (must follow mus_tb)
; the attract demo
ai_best:
        .RES    1
ai_tgt:
        .RES    1
; high scores (scores.asm)
hs_score:
        .RES    HS_N*3          ; BCD, low byte first, best first
hs_name:
        .RES    HS_N*3
hs_i:
        .RES    1
hs_o:
        .RES    1
hs_z:
        .RES    1
hs_hl:
        .RES    1               ; the line being entered, or $FF
ent_ofs:
        .RES    1               ; its offset in the tables
ent_pos:
        .RES    1               ; the initial being typed (3 = all done)
joy_prev:
        .RES    1
ln_buf:
        .RES    20
hs_fcb:
        .RES    33
hs_buf:
        .RES    128

prog_end:
        .ASSERT prog_end <= $A000, error, "program must end below $A000 (video window)"

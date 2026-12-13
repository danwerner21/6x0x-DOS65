;______________________________________________________________________________
;  BIT SWEEPER - a maze game for the 6502PC (DOS/65) with the ISA video
;  and sound cards.
;
;  A repair robot sweeps the data bits off a circuit board while four
;  computer viruses hunt it.  Surge capacitors quarantine the viruses for
;  a few seconds, and then the robot can catch them.
;
;  Video: Multicolor 80 + Mixed.  The board is 40x19 cells of 8x8 pixels
;  (two 4x8 tiles each) in tile rows 0-18, spare robots in row 19, score
;  and messages in text rows 20-23.  Robot and viruses are hardware
;  sprites (a virus is a one-color body plus a face sprite in front).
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
        SETW16  seed, $ACE1
        STZ     hiscore
        STZ     hiscore+1
        STZ     hiscore+2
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

        .INCLUDE "video.asm"
        .INCLUDE "sound.asm"
        .INCLUDE "actors.asm"
        .INCLUDE "game.asm"
        .INCLUDE "title.asm"

; maze row addresses
mrow_lo:
        .REPEAT MAZE_H, I
            .BYTE   <(maze+I*MAZE_W)
            .ENDREP
mrow_hi:
            .REPEAT MAZE_H, I
                .BYTE   >(maze+I*MAZE_W)
                .ENDREP

                .INCLUDE "data.inc"

;==============================================================================
; Variables (zeroed in the .COM file; set up again where it matters)
;==============================================================================
; actors 0-3 viruses, 4 robot
ax_lo:
                .RES    5
ax_hi:
                .RES    5
ay:
                .RES    5
adir:
                .RES    5
aacc:
                .RES    5
; viruses
vstate:
                .RES    NVIRUS
vfright:
                .RES    NVIRUS
vrev:
                .RES    NVIRUS
vrel:
                .RES    NVIRUS
vhide:
                .RES    NVIRUS
vbody_pat:
                .RES    NVIRUS
vbody_flags:
                .RES    NVIRUS
vface_pat:
                .RES    NVIRUS
vface_flags:
                .RES    NVIRUS
vspd:
                .RES    1
vspd_fr:
                .RES    1
vspd_tun:
                .RES    1
rush:
                .RES    1               ; 0, 1 or 2 (see RUSH1_BITS)
; robot
want:
                .RES    1
robot_spd:
                .RES    1
robot_anim:
                .RES    1
robot_moving:
                .RES    1
robot_pat:
                .RES    1
robot_flags:
                .RES    1
robot_dying:
                .RES    1
hide_robot:
                .RES    1
hide_all:
                .RES    1
; game
score:
                .RES    3               ; BCD, low byte first
hiscore:
                .RES    3
lives:
                .RES    1
life_given:
                .RES    1
lvl:
                .RES    1               ; table index 0-7
level_bcd:
                .RES    1
board:
                .RES    1               ; board index 0..NBOARDS-1
first_life:
                .RES    1
bits_left:
                .RES    2
fright_t:
                .RES    2
eat_chain:
                .RES    1
mode_idx:
                .RES    1
mode_left:
                .RES    1
mode_sub:
                .RES    1
mode_inf:
                .RES    1
frame_ctr:
                .RES    1
blink:
                .RES    1
bit_tone:
                .RES    1
m_secs:
                .RES    1
rcx:
                .RES    1
rcy:
                .RES    1
v0cx:
                .RES    1
v0cy:
                .RES    1
hit_cx:
                .RES    1
hit_cy:
                .RES    1
pop_t:
                .RES    1
pop_x:
                .RES    2
pop_y:
                .RES    1
pop_pat:
                .RES    1
wf_n:
                .RES    1
flash_n:
                .RES    1
; input (k_start, k_pause, k_quit must stay in this order)
k_start:
                .RES    1
k_pause:
                .RES    1
k_quit:
                .RES    1
; video
sp_pat:
                .RES    1
sp_flags:
                .RES    1
dq_n:
                .RES    1
dq_lo:
                .RES    DQ_MAX
dq_hi:
                .RES    DQ_MAX
dq_code:
                .RES    DQ_MAX
hud_dirty:
                .RES    1
txt_color:
                .RES    1
pal_flash:
                .RES    1
; pacing
wait16:
                .RES    2
pace_ok:
                .RES    1
pace_sec:
                .RES    1
pace_frames:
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
hum_on:
                .RES    1
hum_kind:
                .RES    1
hum_p:
                .RES    2
hum_dir:
                .RES    1
mus_on:
                .RES    1
mus_pb:
                .RES    2               ; bass pointer; tune pointer follows
mus_pc:
                .RES    2
mus_tb:
                .RES    1               ; frames into the bass note; tune's follows
mus_tc:
                .RES    1
mv_ch:
                .RES    1
mus_sb:
                .RES    2               ; song start pointers, for looping
mus_sc:
                .RES    2
mus_loop:
                .RES    1
mus_top:
                .RES    1               ; note start volume
mus_floor:
                .RES    1               ; volume a held note decays to
; title and demo
glow_on:
                .RES    1
tw_col:
                .RES    1
demo_mode:
                .RES    1
demo_t:
                .RES    2
dvx:
                .RES    NVIRUS
dvy:
                .RES    NVIRUS
ds_best:
                .RES    1
ds_sc:
                .RES    1
ds_dir:
                .RES    1
; bonus items
bonus_t:
                .RES    2               ; frames left on the board, 0 = none
bonus_item:
                .RES    1
hist_n:
                .RES    1
hist:
                .RES    HIST_MAX
; the board being played
maze:
                .RES    MAZE_SIZE

prog_end:
                .ASSERT prog_end <= $A000, error, "program must end below $A000 (video window)"

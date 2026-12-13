;______________________________________________________________________________
;  objects.asm - the gun, its shells and flak, the bombers and their bombs
;
;  Slots 0 .. NOBJ-1 hold what is in the sky; slot NOBJ is a scratch
;  slot the aim marker flies a ghost shell in.  A position is a signed
;  16-bit whole (o_xl/o_xh, o_yl/o_yh, the middle of the thing, in sprite
;  steps) with a fraction (o_xf, o_yf); a velocity is 8.8 signed.  y
;  grows downward.  Each slot has its own sprite.
;______________________________________________________________________________

; clear_objs - every slot empty, every sprite hidden
clear_objs:
        LDX     #NOBJ
@l:
        STZ     o_type,X
        DEX
        BPL     @l
        LDX     #NSPR-1
@s:
        STZ     s_fl,X
        DEX
        BPL     @s
        RTS

; new_slot - a free slot -> X, C clear; none: C set
new_slot:
        LDX     #NOBJ-1
@l:
        LDA     o_type,X
        BEQ     @f
        DEX
        BPL     @l
        SEC
        RTS
@f:
        CLC
        RTS

; at_x - slot X at whole x A (low), u16+1 (high); y = mr; fractions 0
at_x:
        STA     o_xl,X
        LDA     u16+1
        STA     o_xh,X
        LDA     mr
        STA     o_yl,X
        LDA     mr+1
        STA     o_yh,X
        STZ     o_xf,X
        STZ     o_yf,X
        RTS

; move - slot X one frame along its velocity.  Keeps X.
move:
        CLC
        LDA     o_xf,X
        ADC     o_vxl,X
        STA     o_xf,X
        LDA     o_xl,X
        ADC     o_vxh,X
        STA     o_xl,X
        LDA     #0
        LDY     o_vxh,X
        BPL     @x
        LDA     #$FF
@x:
        ADC     o_xh,X
        STA     o_xh,X
        CLC
        LDA     o_yf,X
        ADC     o_vyl,X
        STA     o_yf,X
        LDA     o_yl,X
        ADC     o_vyh,X
        STA     o_yl,X
        LDA     #0
        LDY     o_vyh,X
        BPL     @y
        LDA     #$FF
@y:
        ADC     o_yh,X
        STA     o_yh,X
        RTS

; fall - move, then gravity.  Keeps X.
fall:
        JSR     move
        CLC
        LDA     o_vyl,X
        ADC     #GRAV
        STA     o_vyl,X
        BCC     @r
        INC     o_vyh,X
@r:
        RTS

;----------------------------------------------------------------
; The gun.  The player moves the aim point (aim_x, aim_y: where the
; shell is to burst) straight across and up and down; the gun lays
; itself: its angle g_ang (256ths of a turn from straight up, signed,
; + right) and fuse g_fuse (frames) come from aim_ang / aim_fuse
; (tools/pack.py: for each 4 x 4 steps of the sky, the pair that bursts
; nearest it).  A key moves the point for KEY_TURN frames; held, it
; speeds up from AIM_VMIN to AIM_VMAX.  A drone that reaches the gun
; puts it out for GUN_HURT frames: it cannot fire.
;----------------------------------------------------------------
gun_step:
        LDA     turn_t          ; moving?
        ORA     v_t
        BNE     @mv
        LDA     aim_idle        ; still: count the frames
        INC     A
        BEQ     @lay
        STA     aim_idle
        BRA     @lay
@mv:
        LDA     aim_idle        ; after a pause: slow again
        CMP     #TURN_GAP
        BCC     @acc
        SETW16  aim_v, AIM_VMIN
        BRA     @go
@acc:
        CLC
        LDA     aim_v
        ADC     #<AIM_ACC
        STA     aim_v
        LDA     aim_v+1
        ADC     #>AIM_ACC
        STA     aim_v+1
        CMP     #>AIM_VMAX
        BCC     @go
        SETW16  aim_v, AIM_VMAX
@go:
        STZ     aim_idle
        JSR     aim_x_move
        JSR     aim_y_move
@lay:
        JSR     lay
        LDA     gun_hurt        ; out of action: no firing
        BEQ     @fire
        DEC     gun_hurt
        BNE     @out
        LDA     #SFX_READY
        JSR     sfx_play
        LDA     #TC_GOOD
        STA     msg_color
        LDA     #<s_ready
        LDY     #>s_ready
        JMP     say
@out:
        RTS
@fire:
        JMP     gun_fire

; aim_x_move - across by aim_v while turn_t, kept to AIM_XMIN .. AIM_XMAX
aim_x_move:
        LDA     turn_t
        BEQ     @r
        DEC     turn_t
        LDA     turn_dir
        BMI     @l
        CLC
        LDA     aim_xf
        ADC     aim_v
        STA     aim_xf
        LDA     aim_xl
        ADC     aim_v+1
        STA     aim_xl
        LDA     aim_xh
        ADC     #0
        STA     aim_xh
        BEQ     @r              ; (under 256)
        LDA     aim_xl
        CMP     #<(AIM_XMAX+1)
        BCC     @r
        LDA     #<AIM_XMAX
        STA     aim_xl
        STZ     aim_xf
@r:
        RTS
@l:
        SEC
        LDA     aim_xf
        SBC     aim_v
        STA     aim_xf
        LDA     aim_xl
        SBC     aim_v+1
        STA     aim_xl
        LDA     aim_xh
        SBC     #0
        STA     aim_xh
        BMI     @lo
        BNE     @r
        LDA     aim_xl
        CMP     #AIM_XMIN
        BCS     @r
@lo:
        LDA     #AIM_XMIN
        STA     aim_xl
        STZ     aim_xh
        STZ     aim_xf
        RTS
        .ASSERT AIM_XMAX >= 256 && AIM_XMAX < 320 && AIM_XMIN < 256, error, "aim_x limits"

; aim_y_move - up and down by aim_v while v_t, kept to AIM_YMIN .. AIM_YMAX
aim_y_move:
        LDA     v_t
        BEQ     @r
        DEC     v_t
        LDA     v_dir
        BMI     @u
        CLC
        LDA     aim_yf
        ADC     aim_v
        STA     aim_yf
        LDA     aim_y
        ADC     aim_v+1
        BCS     @hi
        CMP     #AIM_YMAX+1
        BCC     @set
@hi:
        LDA     #AIM_YMAX
        STZ     aim_yf
@set:
        STA     aim_y
@r:
        RTS
@u:
        SEC
        LDA     aim_yf
        SBC     aim_v
        STA     aim_yf
        LDA     aim_y
        SBC     aim_v+1
        BCC     @lo
        CMP     #AIM_YMIN
        BCS     @set
@lo:
        LDA     #AIM_YMIN
        STZ     aim_yf
        BRA     @set

; lay - g_ang and g_fuse for the aim point: aim_ang / aim_fuse at row
; (aim_y - AIM_Y0) / 4, column aim_x / 4
lay:
        LDA     aim_xh          ; the column: x / 4 (x < 320)
        LSR     A
        LDA     aim_xl
        ROR     A
        LSR     A
        STA     tmp0
        SEC                     ; the row
        LDA     aim_y
        SBC     #AIM_Y0
        LSR     A
        LSR     A
        STA     t16             ; row x 80 = row x 64 + row x 16
        STZ     t16+1
        ASL     t16
        ASL     t16
        ASL     t16
        ASL     t16
        ROL     t16+1           ; x 16
        LDA     t16
        STA     u16
        LDA     t16+1
        STA     u16+1
        ASL     u16
        ROL     u16+1
        ASL     u16
        ROL     u16+1           ; x 64
        CLC
        LDA     t16
        ADC     u16
        STA     t16
        LDA     t16+1
        ADC     u16+1
        STA     t16+1
        CLC                     ; + the column
        LDA     t16
        ADC     tmp0
        STA     t16
        BCC     @p
        INC     t16+1
@p:
        CLC
        LDA     #<aim_ang
        ADC     t16
        STA     ptr
        LDA     #>aim_ang
        ADC     t16+1
        STA     ptr+1
        LDA     (ptr)
        STA     g_ang
        CLC
        LDA     #<aim_fuse
        ADC     t16
        STA     ptr
        LDA     #>aim_fuse
        ADC     t16+1
        STA     ptr+1
        LDA     (ptr)
        STA     g_fuse
        RTS
        .ASSERT (AIM_YMAX - AIM_Y0) / 4 < AIM_ROWS && AIM_YMIN >= AIM_Y0, error, "the aim point stays in the table"

;----------------------------------------------------------------
; gun_fire - the magazine holds MAG_SIZE rounds.  Empty, it reloads by
; itself, a round each LOAD_FRAMES; R (or button 2) reloads early.
; The gun cannot fire until the magazine is full again.
;----------------------------------------------------------------
gun_fire:
        LDA     fire_cd
        BEQ     @rl
        DEC     fire_cd
@rl:
        LDA     k_reload        ; reload now?
        BEQ     @ld
        LDA     ammo
        CMP     #MAG_SIZE
        BCS     @ld
        LDA     reloading
        BNE     @ld
        JSR     start_reload
@ld:
        LDA     reloading       ; reloading: no firing until it is full
        BEQ     @k
        DEC     load_t
        BNE     @r
        LDA     #LOAD_FRAMES
        STA     load_t
        INC     ammo
        LDA     #SFX_LOAD
        JSR     sfx_soft
        LDA     ammo
        CMP     #MAG_SIZE
        BCC     @r
        STZ     reloading
        RTS
@k:
        LDA     k_fire
        BEQ     @r
        LDA     fire_cd
        BNE     @r
        LDA     n_shells
        CMP     #MAX_SHELLS
        BCS     @empty
        JSR     new_slot
        BCS     @empty
        JSR     launch
        LDA     #OT_SHELL
        STA     o_type,X
        LDA     g_fuse
        STA     o_t,X
        INC     n_shells
        LDA     #FIRE_WAIT
        STA     fire_cd
        LDA     #SFX_FIRE
        JSR     sfx_play
        DEC     ammo
        BNE     @r
        JMP     start_reload
@empty:
        LDA     #FIRE_WAIT
        STA     fire_cd
        LDA     #SFX_EMPTY
        JMP     sfx_soft
@r:
        RTS

start_reload:
        LDA     #1
        STA     reloading
        LDA     #LOAD_FRAMES
        STA     load_t
        RTS

; launch - slot X: a shell leaving the muzzle at the gun's angle (at the
; pivot, along its velocity twice).  Keeps X.
launch:
        LDA     #<PIVOT_X
        STZ     u16+1
        .ASSERT PIVOT_X < 256, error, "the pivot's x fits a byte"
        STZ     mr+1
        LDY     #PIVOT_Y
        STY     mr
        JSR     at_x
        LDY     g_ang
        LDA     #SHELL_K
        STA     mb
        LDA     sin_tab,Y
        JSR     smul
        LDA     mr
        STA     o_vxl,X
        LDA     mr+1
        STA     o_vxh,X
        TYA
        CLC
        ADC     #64
        TAY
        LDA     #SHELL_K
        STA     mb
        LDA     sin_tab,Y       ; up: minus the cosine
        EOR     #$FF
        INC     A
        JSR     smul
        LDA     mr
        STA     o_vyl,X
        LDA     mr+1
        STA     o_vyh,X
        JSR     move
        JMP     move

; aim - the marker at the aim point (in the scratch slot)
aim:
        LDX     #NOBJ
        LDA     aim_xl
        STA     o_xl,X
        LDA     aim_xh
        STA     o_xh,X
        LDA     aim_y
        STA     o_yl,X
        STZ     o_yh,X
        LDA     #SP_MARKER
        STA     vo_pat
        LDA     #SPF_SHOWN
        STA     vo_flag
        LDY     #SPR_MARK
        JMP     place

; barrel - the barrel's sprite: one of BARREL0-8 for |angle|, flipped
; for the left
barrel:
        LDA     g_ang
        JSR     abs8
        CLC
        ADC     #4
        LSR     A
        LSR     A
        LSR     A
        CMP     #8
        BCC     @p
        LDA     #8
@p:
        CLC
        ADC     #SP_BARREL0
        STA     s_pat+SPR_BARREL
        LDX     #SPF_SHOWN
        LDA     g_ang
        BPL     @f
        LDX     #SPF_SHOWN|SPF_FLIPH
@f:
        LDA     gun_hurt        ; out of action: it flickers
        BEQ     @sf
        LDA     frame_ctr
        AND     #4
        BEQ     @sf
        LDX     #0
@sf:
        STX     s_fl+SPR_BARREL
        LDA     #PIVOT_X-8
        STA     s_xl+SPR_BARREL
        STZ     s_xh+SPR_BARREL
        LDA     #PIVOT_Y-8
        STA     s_yl+SPR_BARREL
        STZ     s_yh+SPR_BARREL
        RTS
        .ASSERT SP_BARREL8 = SP_BARREL0+8, error, "the barrels in a row"

;----------------------------------------------------------------
; place - sprite Y at slot X's position, pattern vo_pat, flags vo_flag
; (16 steps, or 32 with SPF_DOUBLE), hidden if any of it would be off
; the sky (left, right, top) or below the tile rows.  Keeps X.
;----------------------------------------------------------------
place:
        LDA     #8
        BIT     vo_flag
        .ASSERT SPF_DOUBLE = 8, error, "BIT tests the double bit"
        BEQ     @h
        LDA     #16
@h:
        STA     tmp3            ; half the size
        SEC                     ; x - half: 0 .. 320 - size
        LDA     o_xl,X
        SBC     tmp3
        STA     t16
        LDA     o_xh,X
        SBC     #0
        STA     t16+1
        BMI     @hide
        LDA     tmp3            ; the right: x + half <= 320
        ASL     A
        CLC
        ADC     t16
        STA     u16
        LDA     t16+1
        ADC     #0
        CMP     #>320
        BCC     @y
        BNE     @hide
        LDA     u16
        CMP     #<320+1
        BCS     @hide
@y:
        SEC                     ; y - half: SKY_TOP .. 160 - size
        LDA     o_yl,X
        SBC     tmp3
        STA     u16
        LDA     o_yh,X
        SBC     #0
        BNE     @hide           ; (negative, or far below)
        LDA     u16
        CMP     #SKY_TOP
        BCC     @hide
        CMP     #160
        BCS     @hide
        CLC
        ADC     tmp3
        ADC     tmp3
        CMP     #160+1
        BCS     @hide
        LDA     t16
        STA     s_xl,Y
        LDA     t16+1
        STA     s_xh,Y
        LDA     u16
        STA     s_yl,Y
        LDA     #0
        STA     s_yh,Y
        LDA     vo_pat
        STA     s_pat,Y
        LDA     vo_flag
        STA     s_fl,Y
        RTS
@hide:
        LDA     #0
        STA     s_fl,Y
        RTS

;----------------------------------------------------------------
; obj_step - every slot one frame, then its sprite.  Counts what is in
; the sky first (n_shells, n_bombers, n_bombs).
;----------------------------------------------------------------
obj_step:
        LDX     #NTYPES-1
@z:
        STZ     n_type,X
        DEX
        BPL     @z
        LDX     #NOBJ-1
@c:
        LDY     o_type,X
        LDA     n_type,Y
        INC     A
        STA     n_type,Y
        DEX
        BPL     @c
        STZ     dr_y
        STZ     wh_y
        LDX     #NOBJ-1
@l:
        LDA     o_type,X
        BEQ     @n
        ASL     A
        TAY
        LDA     step_jmp,Y
        STA     @j+1
        LDA     step_jmp+1,Y
        STA     @j+2
@j:
        JSR     $FFFF           ; (the type's step)
@n:
        TXA
        TAY
        LDA     o_type,X
        BEQ     @off
        JSR     look            ; -> vo_pat, vo_flag
        JSR     place
        BRA     @nx
@off:
        LDA     #0
        STA     s_fl,Y
@nx:
        DEX
        BPL     @l
; the hum: the lowest drone diving (rising as it nears the gun), else the
; lowest warhead (falling as it falls)
        LDA     dr_y
        BEQ     @w
        SEC
        LDA     #PIVOT_Y+30
        SBC     dr_y
        STA     hum_per
        LDA     #9
        STA     hum_vol
        RTS
@w:
        LDA     wh_y
        BEQ     @q
        CLC
        ADC     #60
        STA     hum_per
        LDA     #7
        STA     hum_vol
        RTS
@q:
        STZ     hum_vol
        RTS

step_jmp:
        .WORD   0, shell_step, flak_step, bomber_step, bomb_step, blast_step
        .WORD   drone_step, head_step
        .ASSERT (* - step_jmp) / 2 = NTYPES, error, "a step for each type"

; look - slot X's pattern and flags -> vo_pat, vo_flag.  Keeps X, Y.
look:
        LDA     #SPF_SHOWN
        STA     vo_flag
        LDA     o_type,X
        CMP     #OT_SHELL
        BNE     @b
        LDA     #SP_SHELL
        BRA     @p
@b:
        CMP     #OT_BOMB
        BNE     @bb
        LDA     #SP_BOMB
        BRA     @p
@bb:
        CMP     #OT_BOMBER
        BEQ     @br
        CMP     #OT_DRONE
        BEQ     @dr
        CMP     #OT_HEAD
        BNE     @fl
        JSR     @flip           ; a warhead: straight, or slanting
        LDA     o_dr,X
        CLC
        ADC     #SP_WARHEAD0
        BRA     @p
@dr:
        JSR     @flip           ; a drone: level, or diving
        LDA     o_dr,X
        CLC
        ADC     #SP_DRONE
        BRA     @p
@br:
        JSR     @flip
        LDA     #SP_BOMBER
        BRA     @p
; going left: flipped
@flip:
        LDA     o_vxh,X
        BPL     @f
        LDA     #SPF_SHOWN|SPF_FLIPH
        STA     vo_flag
@f:
        RTS
@fl:
        LDA     o_type,X        ; flak, a blast: 5 stages by age, doubled
        PHY                     ; after the flash
        LDY     #FLAK_LIFE
        CMP     #OT_FLAK
        BEQ     @age
        LDY     #BLAST_LIFE
@age:
        STY     tmp0
        SEC
        LDA     tmp0
        SBC     o_t,X           ; age 0 ..
        LDY     #0
@st:
        CMP     #4
        BCC     @sd
        SBC     #4
        INY
        CPY     #4
        BCC     @st
@sd:
        TYA
        BEQ     @one
        LDA     #SPF_SHOWN|SPF_DOUBLE
        STA     vo_flag
@one:
        TYA
        CLC
        ADC     #SP_FLAK1
        PLY
@p:
        STA     vo_pat
        RTS
        .ASSERT SP_FLAK5 = SP_FLAK1+4, error, "the bursts in a row"
        .ASSERT SP_DRONEDIVE = SP_DRONE+1 && SP_WARHEAD1 = SP_WARHEAD0+1, error, "pairs in a row"

;----------------------------------------------------------------
; The steps (slot X; each keeps X)
;----------------------------------------------------------------
; a shell: falls along its arc until its fuse is done, then bursts; gone
; if it leaves the sides or reaches the ground
shell_step:
        JSR     fall
        LDA     o_xh,X          ; x 0-319 still
        BEQ     @y
        CMP     #1
        BNE     @kill
        LDA     o_xl,X
        CMP     #<320
        BCS     @kill
@y:
        LDA     o_yh,X          ; above the top: still flying
        BMI     @fuse
        BNE     @kill
        LDA     o_yl,X
        CMP     #GROUND_Y
        BCS     @kill
@fuse:
        DEC     o_t,X
        BNE     @r
        LDA     #OT_FLAK
        STA     o_type,X
        LDA     #FLAK_LIFE
        STA     o_t,X
        LDA     #$C0
        JMP     boom_play
@kill:
        STZ     o_type,X
@r:
        RTS

; flak: while hot it destroys any raider, bomb or warhead near it
flak_step:
        DEC     o_t,X
        BEQ     @gone
        LDA     o_t,X
        CMP     #FLAK_HOT
        BCC     @r
        LDY     #NOBJ-1
@l:
        LDA     o_type,Y
        PHX
        TAX
        LDA     fk_kind,X
        PLX
        CMP     #0
        BEQ     @n
        CMP     #1
        BNE     @sm
        LDA     #FLAK_RX        ; a bomber or a drone
        STA     tmp0
        LDA     #FLAK_RY
        STA     tmp1
        BRA     @t
@sm:
        LDA     #FLAK_RB        ; a bomb or a warhead
        STA     tmp0
        STA     tmp1
@t:
        JSR     near
        BCC     @n
        JSR     kill
@n:
        DEY
        BPL     @l
@r:
        RTS
@gone:
        STZ     o_type,X
        RTS

; by type: what flak does to it (0 nothing, 1 a raider, 2 something
; small), and its score (BCD hundreds)
;                NONE SHELL FLAK BOMBER BOMB BLAST DRONE HEAD
fk_kind:
        .BYTE   0,   0,    0,   1,     2,   0,    1,    2
fk_score:
        .BYTE   0,   0,    0,   $01,   $01, 0,    $03,  $02
        .ASSERT OT_BOMBER = 3 && OT_BOMB = 4 && OT_DRONE = 6 && OT_HEAD = 7, error, "fk_ tables by type"

; kill - slot Y, destroyed by flak: it goes up in a blast.  Keeps X, Y.
kill:
        PHX
        PHY
        LDX     o_type,Y
        LDA     fk_score,X
        JSR     add_score
        LDA     fk_kind,X
        STA     tmp2
        LDA     #OT_BLAST
        STA     o_type,Y
        LDA     #BLAST_LIFE
        STA     o_t,Y
        LDA     tmp2
        CMP     #1
        BNE     @small
        LDA     #SFX_HIT
        JSR     sfx_play
        LDA     #$70
        BRA     @b
@small:
        LDA     #$A0
@b:
        JSR     boom_play
        PLY
        PLX
        RTS

; near - slots X and Y within tmp0 across and tmp1 down: C set.  Keeps X, Y.
near:
        SEC
        LDA     o_xl,Y
        SBC     o_xl,X
        STA     t16
        LDA     o_xh,Y
        SBC     o_xh,X
        JSR     @small
        BCS     @no
        CMP     tmp0
        BCS     @no
        SEC
        LDA     o_yl,Y
        SBC     o_yl,X
        STA     t16
        LDA     o_yh,Y
        SBC     o_yh,X
        JSR     @small
        BCS     @no
        CMP     tmp1
        BCS     @no
        SEC
        RTS
@no:
        CLC
        RTS
; |A:t16| -> A, C clear if under 128 (else C set)
@small:
        CMP     #0
        BEQ     @pos
        CMP     #$FF
        BNE     @big
        LDA     t16
        BPL     @big
        EOR     #$FF
        INC     A
        CLC
        RTS
@pos:
        LDA     t16
        BMI     @big
        CLC
        RTS
@big:
        SEC
        RTS

; a bomber: flies across; over its mark it lets its bomb go; gone off
; the far side
bomber_step:
        JSR     move
        LDA     o_dr,X
        BNE     @edge
        LDA     o_vxh,X         ; past the mark yet?
        BMI     @lft
        LDA     o_xl,X
        CMP     o_mxl,X
        LDA     o_xh,X
        SBC     o_mxh,X
        BVC     @v1
        EOR     #$80
@v1:
        BMI     @edge           ; (x < mark)
        BRA     @drop
@lft:
        LDA     o_mxl,X
        CMP     o_xl,X
        LDA     o_mxh,X
        SBC     o_xh,X
        BVC     @v2
        EOR     #$80
@v2:
        BMI     @edge           ; (mark < x)
@drop:
        INC     o_dr,X
        PHX
        STX     tmp2
        JSR     new_slot
        BCS     @nd
        LDY     tmp2            ; the bomb: just under the bomber, its speed
        LDA     o_xl,Y
        STA     o_xl,X
        LDA     o_xh,Y
        STA     o_xh,X
        CLC
        LDA     o_yl,Y
        ADC     #4
        STA     o_yl,X
        LDA     o_yh,Y
        ADC     #0
        STA     o_yh,X
        STZ     o_xf,X
        STZ     o_yf,X
        LDA     o_vxl,Y
        STA     o_vxl,X
        LDA     o_vxh,Y
        STA     o_vxh,X
        STZ     o_vyl,X
        STZ     o_vyh,X
        LDA     #OT_BOMB
        STA     o_type,X
        LDA     #SFX_DROP
        JSR     sfx_soft
@nd:
        PLX
@edge:
        LDA     o_xh,X          ; gone off either side (x < -16, x >= 336)
        BMI     @neg
        BEQ     @r
        LDA     o_xl,X
        CMP     #<336
        BCC     @r
        BRA     @gone
@neg:
        LDA     o_xl,X
        CMP     #<-16
        BCS     @r
@gone:
        STZ     o_type,X
@r:
        RTS

; a bomb: falls; on the ground it goes off, and a town under it is hit
bomb_step:
        JSR     fall
        LDA     o_yh,X
        BMI     @r
        BNE     land
        LDA     o_yl,X
        CMP     #GROUND_Y
        BCS     land
@r:
        RTS

; land - slot X reaches the ground: a blast, and a town under it is hit
land:
        LDA     #GROUND_Y-10    ; (the blast stands on the ground)
        STA     o_yl,X
        STZ     o_yh,X
        LDA     #OT_BLAST
        STA     o_type,X
        LDA     #BLAST_LIFE
        STA     o_t,X
        LDY     #NTOWNS-1       ; which town (x in its span)?
@t:
        SEC
        LDA     o_xl,X
        SBC     town_mid,Y
        STA     t16
        LDA     o_xh,X
        SBC     town_midh,Y
        BEQ     @rt
        CMP     #$FF
        BNE     @nx
        LDA     t16             ; left of the middle: -TOWN_W/2 < x - mid
        CMP     #<(256-TOWN_W/2+1)
        BCS     @town
        BRA     @nx
@rt:
        LDA     t16
        CMP     #TOWN_W/2
        BCC     @town
@nx:
        DEY
        BPL     @t
@miss:
        LDA     #$90
        JMP     boom_play
@town:
        LDA     town_hp,Y
        BEQ     @miss           ; (already ruined)
        DEC     A
        STA     town_hp,Y
        LDA     #1              ; to be drawn again
        STA     town_dirty,Y
        LDA     #20
        STA     glow_t
        LDA     #SFX_TOWN
        JSR     sfx_play
        LDA     #$50
        JMP     boom_play

; a warhead: falls straight; on the ground, as a bomb
head_step:
        JSR     move
        LDA     o_yh,X
        BMI     @r              ; (still above the top)
        BNE     @land
        LDA     o_yl,X
        CMP     wh_y            ; the lowest, for the hum
        BCC     @g
        STA     wh_y
@g:
        CMP     #GROUND_Y
        BCC     @r
@land:
        JMP     land
@r:
        RTS

; a drone: flies across toward the gun until it is as far from the gun
; across as it is above it, then dives on it at 45 degrees.  Reaching
; the gun's height it goes off, and near the gun it puts it out.
drone_step:
        JSR     move
        LDA     o_dr,X
        BNE     @dive
        SEC                     ; tmp0 = how far above the gun
        LDA     #PIVOT_Y
        SBC     o_yl,X
        STA     tmp0
        LDA     o_vxh,X         ; t16 = how far from it across, ahead
        BMI     @lf
        SEC
        LDA     #<PIVOT_X
        SBC     o_xl,X
        STA     t16
        LDA     #>PIVOT_X
        SBC     o_xh,X
        BRA     @cmp
@lf:
        SEC
        LDA     o_xl,X
        SBC     #<PIVOT_X
        STA     t16
        LDA     o_xh,X
        SBC     #>PIVOT_X
@cmp:
        BMI     @go             ; (past it: dive now)
        BNE     @r
        LDA     tmp0
        CMP     t16
        BCC     @r              ; (still further across than up)
@go:
        INC     o_dr,X          ; down as fast as across
        LDA     o_vxh,X
        BPL     @vp
        SEC
        LDA     #0
        SBC     o_vxl,X
        STA     o_vyl,X
        LDA     #0
        SBC     o_vxh,X
        STA     o_vyh,X
        RTS
@vp:
        LDA     o_vxl,X
        STA     o_vyl,X
        LDA     o_vxh,X
        STA     o_vyh,X
@r:
        RTS
@dive:
        LDA     o_yl,X          ; the lowest, for the hum
        CMP     dr_y
        BCC     @h
        STA     dr_y
@h:
        CMP     #PIVOT_Y-4
        BCC     @r
        LDA     #OT_BLAST       ; at the gun's height: it goes off
        STA     o_type,X
        LDA     #BLAST_LIFE
        STA     o_t,X
        SEC                     ; near the gun?
        LDA     o_xl,X
        SBC     #<PIVOT_X
        STA     t16
        LDA     o_xh,X
        SBC     #>PIVOT_X
        BEQ     @rt
        CMP     #$FF
        BNE     @miss
        LDA     t16
        CMP     #<(256-DRONE_HIT+1)
        BCS     gun_hit
        BRA     @miss
@rt:
        LDA     t16
        CMP     #DRONE_HIT
        BCC     gun_hit
@miss:
        LDA     #$70
        JMP     boom_play

; gun_hit - a drone has reached the gun: out of action a while.  Keeps X.
gun_hit:
        LDA     #GUN_HURT
        STA     gun_hurt
        STZ     turn_t
        LDA     #SFX_GUNHIT
        JSR     sfx_play
        LDA     #$40
        JSR     boom_play
        LDA     #TC_BAD
        STA     msg_color
        PHX
        LDA     #<s_gunhit
        LDY     #>s_gunhit
        JSR     say
        LDA     #3*FPS
        STA     msg_t
        PLX
        RTS

; a blast: burns out
blast_step:
        DEC     o_t,X
        BNE     @r
        STZ     o_type,X
@r:
        RTS

;----------------------------------------------------------------
; spawn_bomber - a bomber at one edge, at one of the heights, aimed at a
; town still standing (its mark: where a bomb let go will land on it,
; give or take a little).  C set if no room.
;----------------------------------------------------------------
spawn_bomber:
        SETW16  sb_v, $A0
        SETW16  sb_cap, $180
        LDA     #OT_BOMBER
        JSR     raider_new
        BCC     @ok
        RTS
@ok:
        JMP     bomber_aim

; raider_new - a slot for a raider of type A, at one of the heights, at
; speed sb_v + $10 a level, at most sb_cap (-> sb_v).  C set if no room.
raider_new:
        PHA
        JSR     new_slot
        PLA
        BCC     @ok
        RTS
@ok:
        STA     o_type,X
        STZ     o_dr,X
        STZ     o_xf,X
        STZ     o_yf,X
        STZ     o_vyl,X
        STZ     o_vyh,X
@band:
        JSR     rand            ; the height: one of the bands
        AND     #7
        CMP     #BOMBER_BANDS
        BCS     @band
        STA     ma
        LDA     #12
        STA     mb
        JSR     umul8
        LDA     mr
        CLC
        ADC     #BOMBER_Y0
        STA     o_yl,X
        STZ     o_yh,X
; the speed
        LDA     level
        CMP     #24
        BCC     @w
        LDA     #24
@w:
        STZ     tmp1
        ASL     A
        ASL     A
        ASL     A
        ASL     A
        ROL     tmp1
        CLC
        ADC     sb_v
        STA     sb_v
        LDA     tmp1
        ADC     sb_v+1
        STA     sb_v+1
        CMP     sb_cap+1        ; above the cap?
        BCC     @k
        BNE     @cap
        LDA     sb_v
        CMP     sb_cap
        BCC     @k
@cap:
        LDA     sb_cap
        STA     sb_v
        LDA     sb_cap+1
        STA     sb_v+1
@k:
        CLC
        RTS

; bomber_aim - slot X (a new bomber): its side, and its mark: where a
; bomb let go lands on the town it picks.  C clear.
bomber_aim:
; how far a bomb carries: frames to fall from here x the speed
@fall:
        LDA     #GROUND_Y-4
        SEC
        SBC     o_yl,X
        STA     sb_h            ; steps to fall
        STZ     sb_t
        STZ     t16             ; the fall, 8.8
        STZ     t16+1
        STZ     u16             ; its speed, 8.8
        STZ     u16+1
@f:
        INC     sb_t
        CLC
        LDA     t16
        ADC     u16
        STA     t16
        LDA     t16+1
        ADC     u16+1
        STA     t16+1
        CLC
        LDA     u16
        ADC     #GRAV
        STA     u16
        BCC     @f1
        INC     u16+1
@f1:
        LDA     t16+1
        CMP     sb_h
        BCC     @f
        LDA     sb_t            ; carry = (speed lo x t) / 256 + speed hi x t
        STA     ma
        LDA     sb_v
        STA     mb
        JSR     umul8
        LDA     mr+1
        STA     sb_c
        LDA     sb_v+1
        BEQ     @tg
        CLC
        LDA     sb_c
        ADC     sb_t
        STA     sb_c
; the town
@tg:
        JSR     town_mark
        JMP     bomber_side

; town_mark - sb_m: the middle of a town still standing, give or take
; a little (-8 .. +7).  Keeps X.
town_mark:
        LDA     towns_up
        BNE     @pick
        LDA     #0
        BRA     @have
@pick:
        JSR     rand
        AND     #3
        .ASSERT NTOWNS = 4, error, "a town from two bits"
        TAY
        LDA     town_hp,Y
        BEQ     @pick
        TYA
@have:
        TAY
        JSR     rand            ; the mark: the town's middle -8 .. +7
        AND     #15
        SEC
        SBC     #8
        STA     tmp0
        LDA     #0
        BIT     tmp0
        BPL     @j
        LDA     #$FF
@j:
        STA     tmp1
        CLC
        LDA     town_mid,Y
        ADC     tmp0
        STA     sb_m
        LDA     town_midh,Y
        ADC     tmp1
        STA     sb_m+1
        RTS

; bomber_side - slot X from the left or the right; its mark sb_c short
; of sb_m.  C clear.
bomber_side:
; which side: left -> flying right, the mark left of the town by the carry
        JSR     rand
        BMI     @fromr
        LDA     sb_v
        STA     o_vxl,X
        LDA     sb_v+1
        STA     o_vxh,X
        LDA     #<-16
        STA     o_xl,X
        LDA     #>-16
        STA     o_xh,X
        SEC
        LDA     sb_m
        SBC     sb_c
        STA     o_mxl,X
        LDA     sb_m+1
        SBC     #0
        STA     o_mxh,X
        CLC
        RTS
@fromr:
        SEC
        LDA     #0
        SBC     sb_v
        STA     o_vxl,X
        LDA     #0
        SBC     sb_v+1
        STA     o_vxh,X
        LDA     #<335
        STA     o_xl,X
        LDA     #>335
        STA     o_xh,X
        CLC
        LDA     sb_m
        ADC     sb_c
        STA     o_mxl,X
        LDA     sb_m+1
        ADC     #0
        STA     o_mxh,X
        CLC
        RTS

;----------------------------------------------------------------
; spawn_drone - a drone at one edge, at one of the heights, faster than
; the bombers.  C set if no room.
;----------------------------------------------------------------
spawn_drone:
        SETW16  sb_v, $E0
        SETW16  sb_cap, $1C0
        LDA     #OT_DRONE
        JSR     raider_new
        BCC     @ok
        RTS
@ok:
        JSR     rand
        BMI     @fromr
        LDA     sb_v
        STA     o_vxl,X
        LDA     sb_v+1
        STA     o_vxh,X
        LDA     #<-16
        STA     o_xl,X
        LDA     #>-16
        STA     o_xh,X
        CLC
        RTS
@fromr:
        SEC
        LDA     #0
        SBC     sb_v
        STA     o_vxl,X
        LDA     #0
        SBC     sb_v+1
        STA     o_vxh,X
        LDA     #<335
        STA     o_xl,X
        LDA     #>335
        STA     o_xh,X
        CLC
        RTS

;----------------------------------------------------------------
; spawn_head - a warhead from above the top, falling on a town still
; standing: down at hv (faster in later waves), across a little either
; way, so it starts that far the other way.  C set if no room.
;----------------------------------------------------------------
HEAD_FALL       = GROUND_Y - (HEAD_Y0 - 256); steps it falls
spawn_head:
        JSR     new_slot
        BCC     @ok
        RTS
@ok:
        LDA     #OT_HEAD
        STA     o_type,X
        STZ     o_xf,X
        STZ     o_yf,X
        LDA     #HEAD_Y0
        STA     o_yl,X
        LDA     #$FF
        STA     o_yh,X
        LDA     level           ; its speed down: by the level
        SEC
        SBC     #3
        BCS     @w
        LDA     #0
@w:
        CMP     #HV_N
        BCC     @w1
        LDA     #HV_N-1
@w1:
        TAY
        LDA     hv_lo,Y
        STA     o_vyl,X
        LDA     hv_hi,Y
        STA     o_vyh,X
        LDA     hv_n,Y
        STA     mb              ; frames to fall
        JSR     rand            ; across: -$40 .. +$3F (8.8)
        AND     #$7F
        SEC
        SBC     #$40
        STA     o_vxl,X
        LDA     #0
        STA     o_dr,X
        BIT     o_vxl,X
        BPL     @vp
        LDA     #$FF
@vp:
        STA     o_vxh,X
        LDA     o_vxl,X         ; slanting enough to show it
        JSR     abs8
        STA     ma
        CMP     #$28
        BCC     @st
        INC     o_dr,X
@st:
        JSR     umul8           ; how far across it goes: mr+1
        JSR     town_mark       ; -> sb_m
        LDA     o_vxh,X
        BMI     @l
        SEC                     ; going right: starts left of the mark
        LDA     sb_m
        SBC     mr+1
        STA     o_xl,X
        LDA     sb_m+1
        SBC     #0
        STA     o_xh,X
        CLC
        RTS
@l:
        CLC
        LDA     sb_m
        ADC     mr+1
        STA     o_xl,X
        LDA     sb_m+1
        ADC     #0
        STA     o_xh,X
        CLC
        RTS

; warheads' speed down by the level (from level 3), and frames to fall
hv_lo:
        .LOBYTES $C0, $E0, $100, $120, $140
hv_hi:
        .HIBYTES $C0, $E0, $100, $120, $140
HV_N            = * - hv_hi
hv_n:
        .BYTE   HEAD_FALL*256/$C0, HEAD_FALL*256/$E0, HEAD_FALL*256/$100
        .BYTE   HEAD_FALL*256/$120, HEAD_FALL*256/$140
        .ASSERT HEAD_FALL*256/$C0 < 256, error, "a warhead falls within 255 frames"

;----------------------------------------------------------------
; add_score - A (BCD) hundreds onto the score; the high score follows
;----------------------------------------------------------------
add_score:
        PHX
        PHY
        SED
        CLC
        ADC     score+1
        STA     score+1
        LDA     score+2
        ADC     #0
        STA     score+2
        CLD
        LDA     attract         ; (not the demo's)
        BNE     @r
        LDX     #2              ; above the high score?
@c:
        LDA     score,X
        CMP     hiscore,X
        BCC     @r
        BNE     @hi
        DEX
        BPL     @c
        BRA     @r
@hi:
        LDX     #2
@h:
        LDA     score,X
        STA     hiscore,X
        DEX
        BPL     @h
@r:
        PLY
        PLX
        RTS

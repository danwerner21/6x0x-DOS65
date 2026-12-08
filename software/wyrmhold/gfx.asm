;______________________________________________________________________________
;  gfx.asm - WYRMHOLD.GFX asset loader and palette control
;
;  The art lives in WYRMHOLD.GFX (built by tools/pack_assets.py from
;  art/*.txt), not in the .COM file.  Format, version GFX_VERSION:
;     "WYRMGFX", version byte
;     chunks:  $01 VRAM : page, offset lo, offset hi, length lo, length hi,
;                         data -> physical page `page` at offset 0-$FFF
;              $02 GLYPH: first glyph, count (1-255), count*8 bytes
;                         -> character generator
;              $00 END
;     $1A padding to a whole 128-byte record
;  The palette goes to the registers page, the HUD and entity glyphs
;  straight to the character generator, and the two terrain glyph sets
;  (with their metatile tables) to the VRAM asset store, pages
;  GS_PAGE0+set; gfx_use_set brings one of them into play.
;
;  Read with PEM sequential reads, one record at a time.  PEM calls run
;  with task 0 active, so the loader drops out of the video mapping before
;  each read and maps back in afterwards (gfx_map says what to restore).
;______________________________________________________________________________

PEM_CONOUT      = 2
PEM_OPEN        = 15
PEM_CLOSE       = 16
PEM_READSEQ     = 20
PEM_SETDMA      = 26

GC_END          = $00
GC_VRAM         = $01
GC_GLYPH        = $02
MT_BYTES        = MT_FIELDS*MT_MAX

        .assert GS_MT_OFF = GS_COUNT*8, error, "set table must follow the set's glyphs"
        .assert (GS_MT_OFF .mod 256) = 0, error, "gfx_use_set copies whole pages of glyphs"
        .assert GS_MT_OFF+MT_BYTES <= $1000, error, "a glyph set must fit one 4K page"
        .assert GS_FIRST+GS_COUNT = 256, error, "glyph sets end at glyph 255"
        .assert GS_WORLD = LOC_WORLD, error, "render_view uses loc as the set number outdoors"

;----------------------------------------------------------------
; gfx_check - stop with a message before touching the screen if
; WYRMHOLD.GFX can't be opened.
;----------------------------------------------------------------
gfx_check:
        JSR     gfx_open
        BCC     @ok
        JMP     gfx_err_missing
@ok:
        JMP     gfx_close

;----------------------------------------------------------------
; gfx_load - copy every chunk of WYRMHOLD.GFX to the card.  Leaves
; task 0 active and the firmware's bank B on text page 1.  Exits to
; DOS with a message if the file is missing, short or the wrong
; version.  Call pal_on afterwards to show the palette it loaded.
;----------------------------------------------------------------
gfx_load:
        JSR     gfx_open
        BCC     @opened
        JMP     gfx_err_missing
@opened:
        LDX     #0
@magic:
        JSR     gfx_getbyte
        CMP     gfx_magic,X
        BEQ     @mok
        JMP     gfx_err_bad
@mok:
        INX
        CPX     #8
        BNE     @magic
@chunk:
        JSR     gfx_getbyte
        CMP     #GC_VRAM
        BEQ     @vram
        CMP     #GC_GLYPH
        BEQ     @glyph
        CMP     #GC_END
        BEQ     @end
        JMP     gfx_err_bad
@end:
        LDA     #$FF            ; no glyph set in play yet
        STA     cur_set
        JSR     vid_exit
        JMP     gfx_close

@vram:
        JSR     gfx_getbyte
        STA     gfx_page
        JSR     gfx_getbyte
        STA     gfx_off
        JSR     gfx_getbyte
        STA     gfx_off+1
        JSR     gfx_getbyte
        STA     gfx_len
        JSR     gfx_getbyte
        STA     gfx_len+1
        LDA     #0
        STA     gfx_kind        ; 0 = plain VRAM copy
        BRA     @begin

@glyph:
        JSR     gfx_getbyte
        STA     gfx_first
        JSR     gfx_getbyte     ; count -> bytes = count*8
        STA     gfx_len
        LDA     #0
        STA     gfx_len+1
        ASL     gfx_len
        ROL     gfx_len+1
        ASL     gfx_len
        ROL     gfx_len+1
        ASL     gfx_len
        ROL     gfx_len+1
        LDA     #VIDEOBANK      ; registers page ($F8)
        STA     gfx_page
        LDA     #1
        STA     gfx_kind        ; 1 = character generator
        BRA     @begin

@begin:
        LDA     #1
        STA     gfx_map
        JSR     gfx_mapin
        LDA     gfx_kind
        BEQ     @data
        LDA     gfx_first
        STA     VRAM_TEXT+VREG_CGADDR
@data:
        LDA     gfx_len
        ORA     gfx_len+1
        BEQ     @dend
        JSR     gfx_getbyte
        LDX     gfx_kind
        BNE     @cg
        JSR     gfx_putv
        BRA     @dnext
@cg:
        STA     VRAM_TEXT+VREG_CGDATA
@dnext:
        LDA     gfx_len
        BNE     @dlo
        DEC     gfx_len+1
@dlo:
        DEC     gfx_len
        BRA     @data
@dend:
        LDA     #0
        STA     gfx_map
        JSR     vid_exit
        JMP     @chunk

;----------------------------------------------------------------
; gfx_mapin - bank A of task 1 = gfx_page, task 1 active.
;----------------------------------------------------------------
gfx_mapin:
        LDA     #$01
        LDX     #$0A
        LDY     gfx_page
        JSR     SETPAGE
        LDA     #$01
        STA     PC6502_ACT_TASK
        RTS

; gfx_putv - store A at $A000+gfx_off, advance gfx_off.  The pointer
; is rebuilt each time so nothing in zero page has to survive a PEM call.
gfx_putv:
        PHA
        LDA     gfx_off
        STA     ptr
        LDA     gfx_off+1
        AND     #$0F
        CLC
        ADC     #>VRAM_TEXT
        STA     ptr+1
        PLA
        STA     (ptr)
        INC     gfx_off
        BNE     @d
        INC     gfx_off+1
@d:
        RTS

;----------------------------------------------------------------
; gfx_use_set - put glyph set A (GS_WORLD / GS_INSIDE) in play: copy
; its GS_COUNT glyphs from the asset store into the character
; generator (glyphs GS_FIRST-255) and its metatile table into
; mt_data.  Map cells on screen change shape as their glyphs are
; replaced, so blank the map first.     trashes A,X,Y, ptr, dstp
;----------------------------------------------------------------
gfx_use_set:
        STA     cur_set
        CLC
        ADC     #GS_PAGE0
        TAY
        LDA     #$01
        LDX     #$0B            ; bank B = the set's asset store page
        JSR     SETPAGE
        LDA     #$01
        LDX     #$0A            ; bank A = registers / char generator
        LDY     #VIDEOBANK
        JSR     SETPAGE
        LDA     #$01
        STA     PC6502_ACT_TASK
        LDA     #GS_FIRST
        STA     VRAM_TEXT+VREG_CGADDR
        LDA     #<VRAM_MC2      ; the set starts at $B000
        STA     ptr
        LDA     #>VRAM_MC2
        STA     ptr+1
        LDY     #0
        LDX     #>GS_MT_OFF     ; glyphs: whole pages
@glyph:
        LDA     (ptr),Y
        STA     VRAM_TEXT+VREG_CGDATA
        INY
        BNE     @glyph
        INC     ptr+1
        DEX
        BNE     @glyph
        LDA     #<mt_data       ; ptr is at the table now
        STA     dstp
        LDA     #>mt_data
        STA     dstp+1
        LDX     #>MT_BYTES      ; whole pages of the table
        BEQ     @part
@page:
        LDA     (ptr),Y
        STA     (dstp),Y
        INY
        BNE     @page
        INC     ptr+1
        INC     dstp+1
        DEX
        BNE     @page
@part:
        CPY     #<MT_BYTES      ; then the rest
        BEQ     @done
        LDA     (ptr),Y
        STA     (dstp),Y
        INY
        BRA     @part
@done:
        JMP     vid_exit

;----------------------------------------------------------------
; gfx_getbyte - next file byte in A.  Keeps X,Y.  Reads the next
; record when the buffer is used up; a missing record here means the
; file is short, which is fatal.
;----------------------------------------------------------------
gfx_getbyte:
        PHX
        PHY
        LDY     gfx_pos
        BPL     @have           ; 0-127: still in this record
        JSR     vid_exit        ; PEM runs in task 0
        LDA     #<gfx_fcb
        LDY     #>gfx_fcb
        LDX     #PEM_READSEQ
        JSR     PEM
        CMP     #0
        BEQ     @read
        JMP     gfx_err_bad     ; end of file inside the data
@read:
        LDA     gfx_map
        BEQ     @nomap
        JSR     gfx_mapin
@nomap:
        LDY     #0
@have:
        LDA     gfx_buf,Y
        INY
        STY     gfx_pos
        PLY
        PLX
        RTS

;----------------------------------------------------------------
; gfx_open - open WYRMHOLD.GFX on the current drive.  C=1 if it
; isn't there.  gfx_close - close it.
;----------------------------------------------------------------
gfx_open:
        LDX     #32
@c:
        LDA     gfx_fcb_init,X
        STA     gfx_fcb,X
        DEX
        BPL     @c
        LDA     #<gfx_fcb
        LDY     #>gfx_fcb
        LDX     #PEM_OPEN
        JSR     PEM
        CMP     #$FF
        BEQ     @missing
        LDA     #<gfx_buf
        LDY     #>gfx_buf
        LDX     #PEM_SETDMA
        JSR     PEM
        LDA     #128
        STA     gfx_pos         ; empty: the first getbyte reads
        LDA     #0
        STA     gfx_map
        CLC
        RTS
@missing:
        SEC
        RTS

gfx_close:
        LDA     #<gfx_fcb
        LDY     #>gfx_fcb
        LDX     #PEM_CLOSE
        JMP     PEM

;----------------------------------------------------------------
; Fatal asset errors: put the console back, say what is wrong on
; the DOS console, and exit.
;----------------------------------------------------------------
gfx_err_missing:
        LDA     #<gfx_msg_missing
        LDY     #>gfx_msg_missing
        BRA     gfx_die
gfx_err_bad:
        LDA     #<gfx_msg_bad
        LDY     #>gfx_msg_bad
gfx_die:
        STA     @p+1            ; patch the LDA below (nothing in zero
        STY     @p+2            ; page has to survive the PEM calls)
        JSR     console_restore
        LDY     #0
@p:
        LDA     $FFFF,Y
        BEQ     @x
        PHY
        LDX     #PEM_CONOUT
        JSR     PEM
        PLY
        INY
        BNE     @p
@x:
        JMP     BOOT

;----------------------------------------------------------------
; pal_on / pal_off - show the custom palette (loaded from the file)
; or the card's built-in one.
;----------------------------------------------------------------
pal_on:
        LDA     #$01
        BRA     pal_set
pal_off:
        LDA     #$02
pal_set:
        PHA
        JSR     cg_enter        ; bank A = registers page
        PLA
        STA     VRAM_TEXT+VREG_PALSEL
        JMP     cg_exit

;==============================================================================
; Palette effects (AV_OVERHAUL.md section 8).  The table at $0100 of the
; registers page can be read back; pal_save keeps the loaded colors in
; pal_base, and pal_apply writes every entry except the UI's (0, 14,
; 15) scaled by pal_f (red, green, blue: 0 = black .. 8 = as drawn).
;   pal_look A  - fade level A (0-8) times the tint of the time of day
;                 (overworld only; turn_phase / 32 picks one of 8 rows)
;   fade_out / fade_in - eight steps through black, two frames each
;==============================================================================
PAL_TABLE       = VRAM_TEXT+$0100

pal_save:
        JSR     cg_enter
        LDX     #47
@c:
        LDA     PAL_TABLE,X
        STA     pal_base,X
        DEX
        BPL     @c
        STZ     pal_tod         ; the file's colors are full daylight
        JMP     cg_exit

; pal_scale - A = A * ps_f / 8 (ps_f 0-8; 8 keeps A).  Keeps X,Y.
pal_scale:
        STA     ps_v
        LDA     ps_f
        CMP     #8
        BCC     @part
        LDA     ps_v
        RTS
@part:
        STZ     ps_r
        LSR     ps_v            ; v/2
        AND     #4
        BEQ     @b1
        LDA     ps_v
        STA     ps_r
@b1:
        LSR     ps_v            ; v/4
        LDA     ps_f
        AND     #2
        BEQ     @b0
        LDA     ps_r
        CLC
        ADC     ps_v
        STA     ps_r
@b0:
        LSR     ps_v            ; v/8
        LDA     ps_f
        AND     #1
        BEQ     @d
        LDA     ps_r
        CLC
        ADC     ps_v
        STA     ps_r
@d:
        LDA     ps_r
        RTS

pal_apply:
        JSR     cg_enter
        LDX     #3              ; entries 1-13
        LDY     #0              ; channel
@e:
        LDA     pal_f,Y
        STA     ps_f
        LDA     pal_base,X
        JSR     pal_scale
        STA     PAL_TABLE,X
        INY
        CPY     #3
        BNE     @n
        LDY     #0
@n:
        INX
        CPX     #14*3
        BNE     @e
        JMP     cg_exit

; pal_tint - A = the time-of-day row (0-7): turn_phase / 32 outdoors,
; 0 (daylight) indoors.  Keeps X,Y.
; pal_full - every entry as loaded (end screens).
pal_full:
        LDA     #8
        STA     pal_f
        STA     pal_f+1
        STA     pal_f+2
        JMP     pal_apply

pal_tint:
        LDA     loc
        BNE     @day
        LDA     turn_phase
        LSR     A
        LSR     A
        LSR     A
        LSR     A
        LSR     A
        RTS
@day:
        LDA     #0
        RTS

pal_look:
        STA     ps_lvl
        JSR     pal_tint
        STA     pal_tod
; pal_dim - fade level ps_lvl of the time-of-day row on show (pal_tod)
pal_dim:
        LDA     pal_tod
        STA     ps_v            ; row * 3
        ASL     A
        CLC
        ADC     ps_v
        TAX
        LDY     #0
@c:
        LDA     ps_lvl
        STA     ps_f
        LDA     tod_tint,X
        JSR     pal_scale
        STA     pal_f,Y
        INX
        INY
        CPY     #3
        BNE     @c
        JMP     pal_apply

; time of day: red, green, blue scale for turn_phase / 32 = 0-7
; (a day is 256 turns: four of daylight, dusk, two of night, dawn)
tod_tint:
        .BYTE   8, 8, 8
        .BYTE   8, 8, 8
        .BYTE   8, 8, 8
        .BYTE   8, 8, 8
        .BYTE   8, 6, 5         ; dusk
        .BYTE   5, 5, 7         ; night (mild: the HUD shares the palette)
        .BYTE   5, 5, 7
        .BYTE   7, 7, 8         ; dawn

fade_out:                       ; (in the tint on show: loc is the new place)
        LDA     #7
@s:
        PHA
        STA     ps_lvl
        JSR     pal_dim
        LDA     #2
        JSR     frames_wait
        PLA
        DEC     A
        BPL     @s
        RTS
fade_in:
        LDA     #1
@s:
        PHA
        JSR     pal_look
        LDA     #2
        JSR     frames_wait
        PLA
        INC     A
        CMP     #9
        BNE     @s
        RTS

;----------------------------------------------------------------
; anim_tick - show the next frame of the flowing glyphs (water) of the
; glyph set in play: copy them from the set's animation block in the
; asset store (GS_ANIM_OFF: count, 16 glyph numbers, ANIM_FRAMES
; frames of count*8 bytes) into the character generator.
;----------------------------------------------------------------
ANIM_BLOCK      = VRAM_MC2+GS_ANIM_OFF  ; with the set's page in bank B

anim_tick:
        LDA     cur_set
        BMI     @none           ; no set yet ($FF)
        CLC
        ADC     #GS_PAGE0
        TAY
        LDA     #$01
        LDX     #$0B            ; bank B = the set's asset store page
        JSR     SETPAGE
        JSR     cg_enter        ; bank A = registers, task 1 active
        LDA     ANIM_BLOCK
        BEQ     @out
        STA     an_n
        LDA     an_f            ; next frame
        INC     A
        AND     #ANIM_FRAMES-1
        STA     an_f
        LDA     #<(ANIM_BLOCK+16)       ; ptr = frames + an_f * an_n * 8
        STA     ptr
        LDA     #>(ANIM_BLOCK+16)
        STA     ptr+1
        LDX     an_f
        BEQ     @copy
@skip:
        LDA     an_n
        ASL     A
        ASL     A
        ASL     A               ; n*8 (n <= 16: no carry out)
        CLC
        ADC     ptr
        STA     ptr
        BCC     @sk
        INC     ptr+1
@sk:
        DEX
        BNE     @skip
@copy:
        LDX     #0              ; glyph index
@g:
        LDA     ANIM_BLOCK+1,X
        STA     VRAM_TEXT+VREG_CGADDR
        LDY     #0
@b:
        LDA     (ptr),Y
        STA     VRAM_TEXT+VREG_CGDATA
        INY
        CPY     #8
        BNE     @b
        LDA     ptr
        CLC
        ADC     #8
        STA     ptr
        BCC     @gn
        INC     ptr+1
@gn:
        INX
        CPX     an_n
        BNE     @g
@out:
        JMP     vid_exit        ; bank B back to text page 1, task 0
@none:
        RTS
        .assert (ANIM_FRAMES & (ANIM_FRAMES-1)) = 0, error, "anim_tick wraps an_f with a mask"

gfx_magic:
        .BYTE   "WYRMGFX", GFX_VERSION
gfx_fcb_init:
        .BYTE   0               ; current drive
        .BYTE   "WYRMHOLD"      ; name
        .BYTE   "GFX"           ; type
        .RES    21, 0           ; extent, counts, map, next record
gfx_msg_missing:
        .BYTE   "WYRMHOLD.GFX not found.  Copy it to the same drive as WYRMHOLD.COM.",13,10,0
gfx_msg_bad:
        .BYTE   "WYRMHOLD.GFX is damaged or from another build.  Copy the matching one.",13,10,0

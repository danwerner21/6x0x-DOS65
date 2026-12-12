# Wyrmhold Audio-Visual Overhaul Plan

Status: approved 2026-12-07 with all three recommendations (section 14). The hardware test
program `mctest/` (section 12) passed every check on the 6502PC on 2026-12-07. Phase 1 is
built and passed every hardware check on 2026-12-07 (`HARDWARE_TESTS.md`). Phase 2 step 1
(multicolor renderer, placeholder art) built and passed every check on 2026-12-07. Step 2
(glyph sets, interior styles, first art pass, menus on text page 2) built (link end `$898C`)
and passed every check on 2026-12-07; the castle floor has been reworked since. Phase 3 step 1
(hero, monsters, king and fire lane as hardware sprites) built (link end `$89E9`) and passed every
hardware check on 2026-12-07. Step 2 (effects, chest glints, townsfolk, the 32x32 dragon) built
(link end `$8D37`) and passed every hardware check on 2026-12-07. Phase 4 step 1 (hardware
scroll glide and sprite tweens) built (link end `$815D`) and passed every hardware check on
2026-12-07. Phase 4 steps 1b (facing views, idle motion) and 2 (flowing water, fades, day and night,
shake) built and passed every check on 2026-12-07 (link end `$84EA`). Phase 4 is complete.
Companion mockup: `tools/mc-mockup.html`. Open it in a browser. It draws one frame under the
video card's real rules (four colors per 4x8 cell, 16x16 sprites, 9-bit palette, four text
rows) and checks the art against those limits.

## 1. Recommendation in one paragraph

Move gameplay from 80-column text with 2x2-character metatiles to **80-column Multicolor tile
mode with Mixed on**. That gives a full-width 320x160 map of 16x16 four-color-per-cell
metatiles (a 20x10 tile view) above four crisp 80-column text rows for the status bar and
message log. Draw the hero, monsters, NPCs and effects as **hardware sprites**. Give the game
its own **16-color palette** and use palette swaps for regions, time of day, fades and damage
flashes. Use **hardware scrolling** so every step glides, and **animate glyphs** for water,
torches and flags. On the sound side, replace the busy-wait effects with a **frame-ticked sound
driver** that plays regional music and layers effects over it, and add **joystick** input. Ship the art in a
separate `WYRMHOLD.GFX` file that is loaded straight into video RAM, so the `.COM` file does
not grow much.

## 2. What a game like this should look and feel like

Wyrmhold is a compact top-down adventure. Its closest relatives are early console and computer
RPGs that play on a 16x16 tile grid. The feel those games share comes from a short list of
traits, and each one maps onto something the new hardware can do.

| Trait | What it means on screen | Today | With the new hardware |
|-------|-------------------------|-------|-----------------------|
| Terrain recedes and actors pop | Terrain uses mid-value, low-contrast textures. Characters have dark outlines and bright accents. | Entities share their cell's two colors, so a monster recolors the grass it stands on. | Terrain uses four-color cells, and actors are 15-color sprites drawn on top. |
| The world is never still | Water ripples, flags wave and torches flicker even while the player waits. | Static | Glyph redefinition, 64 bytes per animated tile family per frame. |
| Movement has weight | The hero faces the direction of travel and has a two-frame walk; the map glides one tile per step. | Snaps a whole tile at a time | Hardware X/Y scroll plus sprite tweening |
| Every action answers | A hit flashes the target, a big blow shakes the screen, and each outcome has its own sound. | Text plus a few blocking beeps | Sprite color-offset flash, scroll jitter, layered effects |
| Places have mood | Each region and interior has its own palette, and map changes fade through black. | Per-town color tables only | 48-byte palette tables, fades, day/night |
| Music always plays | Regional themes, short jingles for events, effects layered over the music | Title theme only; gameplay is silent | Frame-ticked three-voice driver |
| The HUD is read at a glance | Icons and gauges rather than labels; short framed text windows | Text side panel | Icon glyphs and an eight-step health gauge in the text rows |

Pixel-art craft notes that apply here, from tile-art tutorials (sources at the end):

- Keep the tile count small and well used. Vary a common tile with a second variant so large
  fields don't show a grid; the game already does this with `tile_variant`.
- Build each material as a short ramp (shadow, base, highlight) rather than dithering.
- Check tiles zoomed out at normal viewing size, and check seams by tiling them.
- Spread visual weight evenly inside a tile, and keep terrain detail away from the center
  where the actors stand.

## 3. What the new hardware offers and what it is for

| Card feature (reference section) | Wyrmhold use |
|----------------------------------|--------------|
| Multicolor tile mode, 80 col (video 7) | Map: 320x160 pixels; each 4x8 cell has FG/BG + FG2/BG2 |
| Mixed (video 7.5) | Rows 20-23 stay normal 80-column text: HUD and message log, still printable through the firmware |
| Sprites, 32 x 16x16, 15 colors, flip, color offset, hold (video 7.8) | Hero, monsters, NPCs, breath/slash/sparkle effects, hit flash, recolored variants |
| Hardware scroll + edge mask (video 7.7) | One-tile glide per step; screen shake |
| Custom palette, 512 colors (video 5.2) | Wyrmhold palette, regional palettes, fades, flashes, day/night |
| Chargen rewrite visible immediately (video 4.6) | Animated water, torches, flags; per-location glyph sets |
| Page flip (video 4.6) | Full-screen text menus on page 2; returning needs no redraw |
| Scanline emulation, register `$00` (video 5) | Optional CRT look, toggled in the field guide |
| AY stereo: A right, B center, C left (sound 9) | Melody centered on B; bass and effects placed left/right |
| Hardware envelope + noise (sound 6.6-6.7) | Bass "buzz" and plucks; noise drums |
| Joysticks on PSG ports (sound 8) | Stick moves; Fire A = Talk/Use, Fire B = Guard |
| IO card: PS/2 keyboard and mouse, LPT status LEDs | The firmware console already handles the keyboard. A mouse adds nothing to grid movement. The two LPT status LEDs could mirror low-HP and poison as a novelty, but this is optional. Leave the IEC port alone. |

## 4. Screen layout

```
 row  0 +--------------------------------------------------------------------+
        |                                                                    |
        |   MAP: 80 x 20 multicolor cells = 20 x 10 metatiles (16x16 px)     |
        |   hero sprite at tile (10,5); monsters/NPCs/effects are sprites    |
        |   left cell column + top cell row hidden by the scroll mask        |
 row 19 +--------------------------------------------------------------------+
 row 20  [heart] HP [########--] 34/40  [star] LV 3  XP 120/200  [coin] 45  [bread] 230 ...
 row 21   NORTHREACH   Quest: Seek King Aldren in the hall of Wyrmhold Castle.
 row 22    older message (dim)
 row 23  > newest message (bright)
```

- The side panel goes away. Its fields move into rows 20-21; the warnings it showed
  (POISONED, LOW FOOD) take the right-hand end of row 21 in red or gold.
- Shops, the field guide, long dialog, the title and the endings use **text page 2 at
  `$2000`/`$2800`**: turn Multicolor off and Text on, then select page 2. Sprites are not drawn
  in Text mode, so they vanish on their own. Page 1 and the tile map are untouched, so going
  back is three register writes with no redraw. This needs a small direct-VRAM print routine
  for page 2, because the firmware prints only to page 1.
- Never call `FC_SCNCLR` during gameplay. The firmware clear wipes `$1000`-`$1FFF`, which is
  the tile map.

## 5. Video RAM and CPU mapping

| VRAM | Physical page | Contents |
|------|---------------|----------|
| `$0000`-`$000F` registers, `$0100` palette, `$0200` sprite table | `$F8` | Mapped to bank A only while touching them |
| `$1000` glyph bytes, `$1800` color bytes (incl. text rows 20-23) | `$F9` | Task 1 bank A (`$A000`) |
| `$2000`-`$2F7F` text page 2 (menus) | `$FA` | Mapped on demand |
| `$3000`-`$377F` multicolor second color pair | `$FB` | Task 1 bank B (`$B000`) |
| `$3800`-`$3FFF` | `$FB` | Spare (multicolor page 2 isn't used) |
| `$4000`-`$5FFF` sprite patterns 0-63 | `$FC`-`$FD` | Written at load time |
| `$6000`-`$7FFF` asset store: spare glyph sets, songs, palettes | `$FE`-`$FF` | Readable on-card SRAM, used as a ROM |

Writing one cell needs three stores with the same `Y`: `(vptr),Y` for the glyph at `$A000+off`,
`(cptr),Y` for the color at `$A800+off`, and `(c2ptr),Y` for the second color at `$B000+off`.
`c2ptr` is simply `vptr + $1000`. The firmware uses task 1 bank B for its own work during
FARCALLs, so `vid_enter` must set **both** banks every time. It already calls SETPAGE every
time, so this costs one extra SETPAGE call.

## 6. Glyph budget (one 256-glyph generator shared by text and tiles)

| Glyphs | Use |
|--------|-----|
| 0 | Leave alone |
| 1-31 | Text-format HUD glyphs: heart, coin, bread, potion, sword, shield, star, key, skull, gauge steps 0-7, window corners. The UI never prints codes below 32, so these slots are free. |
| 32-127 | Stock font for the text rows (mixed case is used everywhere, so keep all of it) |
| 128-159 | Always-loaded multicolor glyphs, loaded once from `WYRMHOLD.GFX`. Since Next Plan step 2 (GFX version 7) they hold the terrain glyphs that do not fit a full set: `pack_assets.py` spills a set's 97th glyph and on into them (29 of 32 used, all by the inside set's decorations). |
| 160-255 | Per-location multicolor set (96), reloaded during the fade on every map change |

The mockup measures what textured 16x16 terrain really costs: **9 metatiles need 65 unique
glyphs**, about 7 each, because grass, forest and stone textures rarely repeat at 4x8 cell
size. So each glyph set holds about 16-20 metatiles. That is enough for the overworld (17
terrains plus variants, with some plain cells shared) and, separately, for interiors (floor,
wall, door, stairs, shop, chest, throne, altar, rubble, torches). Swapping sets on map changes
is what makes it fit. The 2025 note that "only the low 128 glyphs display" was about the old
firmware. The V1.6 reference documents all 256; **verify this first** (section 12).

## 7. Sprites

| Sprite # | Use |
|----------|-----|
| 0-1 | Front-most effects: slash arc, hit spark, sparkle |
| 2 | Hero |
| 3-14 | Monsters (`MAXMON` = 12, one-to-one with the monster arrays) |
| 15-22 | NPCs: king, townsfolk, guards (towns get walking people) |
| 23-26 | Dragon (2x2 composite, 32x32) or breath segments |
| 27-31 | Ambient: birds or clouds over the overworld, chest glint |

Patterns, about 60 of the 64 available at `$4000`-`$5FFF`: hero in 3 facings x 2 frames
(left is right flipped); 7 monster types x 2 frames; Warden 2; dragon 4 tiles x 2; NPCs 4 x 2;
effects about 10. Recolored variants such as an orc chieftain, a poisoned hero tint, or a
white hit flash cost nothing, because they use the color-offset nibble. Every multi-sprite
update is wrapped in the hold register (`$17`) so a frame never shows half a move.

## 8. Palette

The mockup's "Wyrmhold 16", every value on the card's 8-level grid:

| # | Role | RGB | # | Role | RGB |
|---|------|-----|---|------|-----|
| 0 | ink (UI ground, outlines) | `000024` | 8 | night (sprite outline, deep shadow) | `242449` |
| 1 | deep sea / UI blue | `2449B6` | 9 | grass | `499224` |
| 2 | pine | `244924` | 10 | meadow | `92DB49` |
| 3 | shallows | `49B6DB` | 11 | foam | `B6FFFF` |
| 4 | crimson | `B62424` | 12 | flame | `FF6D24` |
| 5 | plum | `6D2492` | 13 | skin | `FFB692` |
| 6 | earth | `924924` | 14 | gold | `FFDB49` |
| 7 | stone | `B6B692` | 15 | bone | `FFFFDB` |

- Sprites can't show entry 0 (pixel value 0 is transparent), so outlines use entry 8.
- Entries 0, 14 and 15 are the UI's colors and stay fixed in every palette and fade, so the
  text rows always read.
- `CO_*` names in `defines.asm` keep their meaning except 9 (was bright blue, now grass) and 13
  (was bright magenta, now skin). Rename these when the palette goes in.
- Planned tables: overworld day/dusk/night (time from the turn counter), each town, the
  dungeon (cold and dim), the shrine (green and drowned), the dragon's lair (ember). Effects:
  an 8-step fade through black on every map change, a 2-frame red wash when the hero is hurt,
  and a white flash for dragon breath.

## 9. Motion and timing

- The card gives no vertical-blank signal. Use a calibrated `frame_wait` busy loop of about
  16.7 ms, measured once on hardware and kept as a constant, like `MUS_TICKDELAY` today.
- **Idle loop:** `getkey_block` already polls. Each pass waits one frame, then advances
  animation (water every ~8 frames, torches every ~5), ticks the sound driver, reads the
  joystick, and idles the sprites (snake tongue flip, skeleton bob).
- **A step:** 4 sub-steps of 4 pixels, one per frame. Each sub-step sets scroll X or Y, moves
  the sprites under hold, and writes the one cell column (20 cells) or row (80 cells) that the
  mask hides. Monster moves for the turn glide during the same 4 frames. A step takes about
  67 ms on screen, plus game logic.
- Scroll bookkeeping: cell column `c` of the ring holds world cell column `w mod 80`. X =
  `(camera_cell_x*4 + sub) mod 320`. Y = `(camera_cell_y*8 + sub) mod 160` in Mixed mode.
  Sprite screen X = `world_px - camera_px`.
- **Screen shake:** jitter scroll by ±1 step for 6 frames on a critical hit, troll smash or
  dragon breath.
- **Fallback:** Phase 2 ships a tile-snap renderer (full redraw, about 1600 cells x 3 bytes),
  and Phase 4 replaces it with scrolling. If the scroll path has trouble on hardware, the game
  still works.

## 10. Sound

- **Driver:** one `snd_tick` per frame drives three voices. B, center, carries the melody. C,
  left, carries bass with software volume envelopes, or the hardware envelope for a "buzz"
  bass. A, right, carries harmony and arpeggios plus noise drums (hi-hat: very short high
  noise; snare: noise plus a falling tone; kick: a fast falling tone).
- **Effects as data:** the ~20 `sfx_*` busy-wait routines become short frame scripts (period,
  volume and noise per frame). An effect borrows voice A, or C, or both for big ones, and the
  music resumes when it finishes. Nothing blocks any more. Effects from a monster on the left
  of the hero prefer C (left speaker), and from the right prefer A.
- **Music:** title (existing theme, rearranged), overworld, town, dungeon, shrine, boss loop.
  Jingles: quest given, item found, level up, rest, victory, death. Estimate about 2.5 KB.
  Songs live in the VRAM asset store and are copied into a 1 KB buffer when the map changes.
- **Notes:** the current table is diatonic C major and implies a PSG clock of about 2.11 MHz
  (C4 = period 504). Generate a full chromatic table from one `PSG_CLOCK` constant in the
  asset packer; minor keys need it for the dungeon and shrine.
- **Joystick:** read PSG register `$0E` once per frame (`psgrd` already does the port turn
  around), as `~value & $3F`. Repeat after about 200 ms while held. The mixer already keeps
  bits 6-7 at 0, which the joystick ports need.

## 11. Assets, memory and build

- *(Since Next Plan step 4, data read only outside drawing — interior map sources and
  message-log text — sits in `high.asm`, assembled at `$A000`-`$B7FF` (plain RAM in task 0,
  below DOS/65 at `$B800`) after padding; see improvements.md.)* At the time of this plan the image ran from `$0800` to `$81A0`, including 4.6 KB of map BSS. Banks A and B
  are remapped during drawing, so the hard ceiling is `$9FFF`, and the validator's target is
  `$9000`.
- New code adds about 5 KB: renderer about 2 KB, sprites about 1 KB, sound driver about 1.5 KB,
  loader about 0.3 KB, plus a 1 KB song buffer. The old `tiles.asm`, `metatiles.asm` and
  `title.asm` bitmaps go away, saving about 3 KB. **The art does not go in the `.COM` file.**
- `WYRMHOLD.GFX` is a record file loaded at start-up through PEM sequential reads (open,
  set DMA, read 128-byte records; check the function numbers in `dos65_docs`). Each record is
  copied straight to its VRAM address: sprite patterns, palettes, glyph sets and songs. Glyph
  sets for other locations stay in the `$6000` asset store and are copied into the character
  generator during fades. If the file is missing, print a clear message and exit.
- `tools/pack_assets.py` reads `art/*.txt` hex grids in the same format as the mockup's arrays
  (16 rows x 16 hex digits; `.` means transparent in sprites). It rejects any cell with more
  than four colors, removes duplicate glyphs, and writes `WYRMHOLD.GFX` plus `assets.inc`
  (glyph numbers, metatile tables, palette and song addresses). `make validate` gains these
  checks, and the Makefile adds a `cpmcp` for the `.GFX` file.
- Metatile table: 8 glyph numbers, plus color pairs per cell or one shared pair per tile when
  all cells agree.

## 12. Verify on hardware first (a small `MCTEST.COM` before any game changes)

1. All 256 glyphs can be redefined and display in Multicolor mode.
2. Task 1 can map bank A to `$F9` and bank B to `$FB` together, and the mapping survives a
   FARCALL once `vid_enter` re-applies it.
3. Multicolor 80 + Mixed shows the firmware's page-1 prints in rows 20-23.
4. A palette written at `$0100` (bank A = `$F8`) and selected with `$10` = `$01` shows correctly.
5. A sprite set up through `$0200` with its pattern at `$4000` appears; flip and color offset
   work; hold/release is atomic.
6. Scroll registers `$11`-`$14` move the map and mask the edges in Mixed mode.
7. Busy-loop count per 16.7 ms frame, for `frame_wait`.
8. PSG pitch: does A4 = period 300 sound like 440 Hz? This confirms the clock.
9. Joystick read returns `$3F` with nothing pressed.

## 13. Phases

Each phase ends buildable, playable, and with its checks added to `HARDWARE_TESTS.md`. The
code can't be assembled on the edit machine, so phases stay small.

1. **Foundation.** Hardware test program; asset packer and `WYRMHOLD.GFX` loader; palette load;
   two-bank `vid_enter`; HUD glyphs; the two-row HUD in rows 20-21. The old renderer keeps
   running on the custom palette.
   *As built:* `art/palette.txt` + `art/hud.txt` -> `tools/pack_assets.py` -> `WYRMHOLD.GFX`
   and `assets.inc`; loader in `gfx.asm`. The side panel is gone already: the text-mode map
   spans rows 0-19 at full width (40 x 10 world tiles until Phase 2 makes tiles 4 cells wide).
   The file is loaded right after the title, because its HUD glyphs take slots 1-31 that the
   title scene still uses; start-up only checks that the file opens. Still needed from the
   MCTEST summary before Phases 4-5: frame units per 60 Hz frame and the PSG clock.
   *MCTEST summary (2026-12-07):* 25 delay units per 60 Hz frame, 1512 units/s, CPU about
   1962 kHz (`FRAME_UNITS` in `sprites.asm`). The PSG clock reading is still to come.
2. **Multicolor terrain, tile-snap.** Mode switch to Multicolor 80 + Mixed; metatile tables;
   `render_view` rewritten as a full redraw; overworld and interior glyph sets; menus on text
   page 2. *Exit:* every map plays correctly with the new art.
   *Step 1 as built:* `art/tiles.txt` (placeholder art) -> metatile table `mt_data` (25 fields
   x `MT_MAX`, loaded from the `.GFX` file) + glyphs 128-255; `render_view` blits 4x2-cell
   metatiles; entities are tiles drawn over their terrain's ground color until Phase 3. Shop
   and help switch to plain text over a blanked map (`map_hide`) instead of page 2 for now;
   `full_redraw` switches back. One shared 128-glyph set (121 used); per-location sets are
   step 2.
   *Step 2 as built:* glyphs 128-159 are the entities (shared); 160-255 belong to one of two
   sets, `world` and `inside` (`set` lines in `art/tiles.txt`). The packer writes each set's
   96 glyphs plus its full metatile table (`MT_MAX` = 64) into the VRAM asset store, page
   `$FE` (world) or `$FF` (inside); `gfx_use_set` copies one into the character generator and
   `mt_data` when `render_view` sees the player has gone between the overworld and an
   interior, after blanking the map rows. Interiors pick art per place through
   `interior_tile_mt` (world.asm): Eastmere, Valehaven, dungeon, castle, shrine, 17 entries
   each. The shop and help panels draw on text page 2 (`page2_show` / `page2_hide`); while
   page 2 is up `locate` and `putc` write it directly, so going back is a register write and
   no redraw. `GFX_VERSION` 3; the RAM table chunk (`$03`) is gone.
3. **Sprites.** Hero with facing and walk frames; monsters; the king and townsfolk; effects for
   slash, hit flash, breath lane and treasure sparkle; dragon composite.
   *Step 1 as built:* `art/sprites.txt` (`sprite NAME`, or `from OTHER` with `up N`, `down N`,
   `flip`, recolors) -> 128-byte patterns in VRAM chunks to pages `$FC`/`$FD`, `SP_*` in
   `assets.inc`; `GFX_VERSION` 4. `sprites.asm`: `spr_init` (after `gfx_load`), `spr_off` (in
   `console_restore`), `sprites_update` (end of `render_view`, under the hold register):
   sprite 2 hero (`pfacing` x `pwalk`; left is right flipped), 3-14 monsters (`mtype_spr` +
   `turn_phase` bit for frame 2, flipped to face the hero), 15 the king, 23-31 the fire lane.
   The entity tiles and their ground-color blit are gone; shared glyphs 128-159 are free.
   Map pixels and sprite pixels are both 2x2 screen pixels, so tiles are square on screen.
   *Step 2 as built:* `sprite32` in `sprites.txt` packs a 32x32 picture as four patterns; the
   dragon is its slot sprite plus 16-18, nudged half a tile left and a tile up (`spr_dx`,
   `spr_dy`), quarters swapped when mirrored, wings flapping turn by turn. Effects run mid-turn
   over the last picture: `fx_slash` (sprite 0, two frames, flipped by facing), `fx_hit_mon` /
   `fx_hit_hero` (color offset 7 on, off, on, off, three frames each, via the `spr_fl` shadow,
   since the table can't be read back). `frame_wait` is the MCTEST-calibrated busy wait.
   Chest glints use 19-22 outside towns. Townsfolk (6 per town, sprites 16-21) start from
   `folk_start_*`, wander floor and road tiles on town turns (`folk_act`), and swap places
   with the hero when walked into.
4. **Motion.** Hardware scroll glide; monster tweening; water, torch and flag glyph animation;
   map-change fades; shake; overworld day/night.
   *Step 1 as built:* `scroll.asm` owns `render_view`. Map rows 0-19 are a ring: screen
   column 0 shows ring column `scr_c`, screen row 0 shows ring row `scr_r2`/2 (scroll X =
   `scr_c`*4, Y = `scr_r2`*4). `map_mode_on` sets the mask to `$03` (left cell column and
   top cell row hidden, ink). A turn where the hero stepped one tile, or stood still, is a
   4-frame `glide`: one cell column (sideways) or half a cell row (up/down) per frame, the
   hidden edge rewritten with `ring_col` / `ring_row` (right and down before the frame, left
   and up after it). Anything else (first draw, new place, the reed ford) is `draw_ring`, a
   full draw at the current ring offset. `sprites_update` writes the scroll registers under
   the sprite hold and moves each sprite by (hero's step - its own step) x `tw_r` (12, 8, 4,
   0 pixels), from what was shown last (`view_snap`: `opx`, `omon_*`, `ofolk_*`). `spr_at`
   accepts one tile beyond each edge so sprites slide in. `settile` sets `map_dirty` (redraw
   after the glide, chest list rescanned); chests are listed once (`chest_scan`) rather than
   scanned every frame. To make room, the overworld is decoded in place over `ow_src`, once
   per game (it never changes in play), freeing the 4 KB `owmap` buffer; `leave_interior`
   no longer re-decodes it.
   *Step 1b as built (link end `$821A`, passed every hardware check 2026-12-07):* monsters and people have front, back and side views (`NAME`,
   `NAME_U`, `NAME_S`; the bob is a one-pixel `spr_dy` nudge, so the old frame-2 patterns
   are gone; 48/64 sprites). Monsters look at the hero (`mon_face`); people face the way they
   walk (`folk_face`). `idle_tick` runs from the game loop on every frame without a key:
   every 32 frames it flips `anim_ph` (bob, wings, glints, fire lane) and every 128 in a
   town the people take a step (`folk_act` + `render_view`, so they glide). The game stays
   turn-based.
   *Step 2 as built (link end `$84EA`, passed every hardware check 2026-12-07):* `flow NAME` in `tiles.txt`: the tile and its copies get 8 frames (the
   picture moved 2 pixels right each), every cell drawn in the whole tile's colors (at most
   4) and shared only with cells that move the same way in every frame; the packer writes
   an animation block at `GS_ANIM_OFF` (`$A00`) in each set's asset page (count, 16 glyph
   numbers, frames). `anim_tick` (gfx.asm) copies the next frame into the character
   generator every 16 idle frames. Water flows (8 glyphs per set). `GFX_VERSION` 5. Palette:
   `pal_save` keeps the loaded colors; `pal_apply` scales entries 1-13 by `pal_f` (0-8 per
   channel), never the UI's 0, 14, 15. `pal_look` = fade level x time-of-day tint
   (`tod_tint`, `turn_phase`/32, overworld only; night kept mild since the HUD shares the
   palette). `render_view` fades out (in the tint on show) when the place changes and in
   after the draw; otherwise it re-tints when the time of day changes. `fx_shake` moves the
   map scroll only (by -2 steps, so the edges stay valid) for 6 frames on a critical hit,
   a troll's blow and dragon fire. Townsfolk wander on their own clocks (`folk_wait`, ticked every
   8 idle frames and every town turn), keep a heading (`folk_hd`) and turn or pause 1 in 8. Torches and flags have no art yet; a frame-based
   (not flowing) animation would be needed for them.
5. **Sound.** Frame-ticked driver; effects as data; regional music and jingles; stereo
   placement; joystick.
   *Step 1 as built (link end `$83E3`, passed every hardware check 2026-12-07):* `sound.asm` is a frame-ticked driver: `frame_wait` calls `snd_tick`
   first, so every glide, fade, idle frame and `getkey_block` poll plays sound, and nothing
   busy-waits for a sound any more. The PSG clock is taken as exactly 2 MHz (a precise
   oscillator): period = 2000000 / (16 x Hz), `note_lo`/`note_hi` cover C2-B6 (A4 = 284),
   and the validator recomputes them from `PSG_CLOCK`. Music (`mu_play`): a speed byte,
   then per voice A, B, C a volume byte (bit 4 = envelope) and a track of note/length
   events with a loop point. Effects (`sfx_play`) are short scripts (`SFX_T` tone /
   `SFX_N` noise steps, at about 3 frames per old busy-wait unit), one playing and one
   queued; an effect borrows the channels it needs and gives them back to the music
   (`mu_out`) or silences them when it ends. Stereo: the hero's sounds play centre (B);
   a monster's (`snd_at_mon`) play left (C) or right (A) by its column against the
   hero's. `snd_mix` builds register 7 with bits 6-7 kept 0 so the joystick ports stay
   inputs. `joy_key` reads joystick 1 (register `$0E`, active low) in the game loop and
   returns W/S/A/D/T/G, first repeat after 15 frames, then every 12. The title runs its
   music on frames; `psg_silence` = `snd_stop`.
   *Step 2 as built (link end `$8785`, passed every hardware check 2026-12-07):* songs and jingles are written in `art/music.txt` (`song`/`jingle NAME
   speed=F bar=U`, voice lines `A`/`B`/`C` with a volume or `env`, notes `Fs4:4`, `r:2`, `|`
   bars). The packer checks every bar and that a song's voices loop together, compiles each
   item (header with track offsets, tracks ended by `$FF` loop or `$FE` end) and places them
   in video memory nothing else uses (`$FB` `$800`-`$FFF`, then the set pages after their
   animation blocks); `GFX_VERSION` 6. `mus_init` copies the jingle block (248 bytes) into
   RAM after `gfx_load`; `render_view` calls `mus_region`, which copies the place's song into
   `mus_sbuf` (341 bytes at most) when it changes and plays it. Songs: overworld, town,
   dungeon, castle, shrine, and the boss song in the dungeon while the dragon is on screen
   (4 tiles of slack once it plays). Jingles (`jg_quest`, `jg_item`, `jg_level`, `jg_rest`,
   `jg_win`, `jg_death`) stop the song; when all their voices reach `$FE`, `mu_end` restarts
   the region's song (none after `jg_win`/`jg_death`). Level-up, victory and defeat are no
   longer effects; shop purchases and potions keep the treasure effect. The title song stays
   in the program (it plays before the asset file is loaded) and uses track offsets too.
   Noise drums are not done (the driver's music voices are tone only).
   *Title rework:* the user preferred the new songs, so the title theme was rewritten in
   their style (16 bars, D minor rising to F, lead on B, harp arpeggios on A, walking bass
   on C) as `song TITLE` in `music.txt`; the packer writes it to the generated
   `title_song.inc` (sound.asm includes it) instead of video memory, since the title plays
   before the asset file is loaded. Phase 5 is complete.
6. **Screens.** Title with logo, animated dragon sprite and fade-in; dialog windows with a
   32x32 speaker portrait (2x2 sprites); shop and field guide restyled on page 2;
   illustrated victory and defeat screens. Steps: 1 the title, 2 dialog windows with
   portraits, 3 shop and field guide on page 2 and the illustrated endings.
   *Step 1 as built (link end `$8634`, passed every hardware check 2026-12-07):* `WYRMHOLD.GFX` now loads before the title (with `pal_save`,
   `mus_init`, `spr_init` and the one in-place `decode_world`), and the title is drawn with
   the game's own art: `ttl_scene` (title.asm) shows the overworld around the castle
   (`render_view` at 32,14) in map mode with the map colors black, prints the text rows, and
   puts the logo on sprites 0-7: eight letters `LOGO_W`..`LOGO_D` (sprites.txt, beveled
   gold made only of GOLD, BONE and NIGHT, so the fade doesn't touch them) at double size
   (flag `$08`; 64x64 screen pixels each). The dragon (`DRAGON`/`DRAGON2`, double size,
   sprites 8-11) walks left to right along the river every 18 seconds or so. `title_screen`
   fades the world in over 64 frames, then waits as before (keys ignored for the first 200
   frames); `ttl_frame` ticks the sound, the water and the dragon. On a key the picture fades
   out, the song is forgotten (`mus_cur` = `$FF`), sprites are cleared and the colors come
   back for `new_game`. The text-mode title (tiles.asm glyphs, block letters, `putcell`,
   `fillrow_vram`, the built-in palette names) is gone; `cg_enter`/`cg_exit` moved to
   video.asm and the old tiles.asm is in `retired/`.
   *Step 2 as built:* `dialog` (ui.asm, macro `DIALOG who, line1, line2`) shows a speaker's
   portrait (`sprite32 PORT_KING` / `PORT_FOLK`, opaque in a gold frame) at double size on
   sprites 0, 1, 3, 4 at the bottom left of the map, and turns the four text rows into the
   speech box: the name (line 1 up to "Name: ", in gold), the words from column 4, and
   "- any key -". It drains the key that opened it, waits for the next, then hides the
   portrait, calls `sprites_update` (monster slots 3-4), `draw_panel` and `msg_redraw`; the
   lines stay in the message log. All five of King Aldren's speeches and the town rumors
   use it. The portraits take the last 8 sprite patterns (64/64); more speakers would need
   portraits copied in from spare video memory when a window opens.
   *Step 3 as built:* text page 2 gets frame glyphs (hud.txt slots 10-15, 24-26: a gold
   double rule with corners and divider joins, and a stipple). `p2_box` (video.asm) paints
   the whole page from a `p2_frames` entry (box, up to four rule rows): stipple outside, frame
   and rules, `C_SHOPBG` inside. The shop (48x20 box) shows its name between coins, each ware
   with its HUD icon, the gear and purse with sword, shield and coin; the field guide uses the
   same frame with three ruled sections. The endings (ending.asm) stay in map mode with the
   text rows as the box: victory fades from the hall to the title's castle view in daylight
   (`mus_lock` keeps the place's song away), puts up the logo, and bursts fireworks (the chest
   sparkle on sprites 8-15, random place and color offset) while the fanfare and then the
   title theme play; defeat keeps the view, drains the palette to red (`pal_f` steps), lays
   the hero upside down (flag `$05`) and plays the falling jingle. No new sprite patterns.
   Both endings ignore keys for 2 seconds (`end_settle`), so a fight's held or repeating
   keys can't dismiss them unseen. Passed every hardware check 2026-12-07, link end `$89DB`.

After Phase 6, retire `wyrm-hires/` and `wyrm-onetile/`. The new path supersedes both.
*Done 2026-12-07:* both moved to `retired/` (with the old tiles.asm and a README); nothing
builds them. **The overhaul is complete:** Phase 6 step 3 (link end `$89DB`) passed every
hardware check on 2026-12-07.

## 14. Decisions (all recommendations taken, 2026-12-07)

- **Layout:** full-width map with a text-row HUD (recommended; required for hardware
  scrolling), or keep a side panel drawn in multicolor tiles (narrower map, chunky 4-pixel
  font, no hardware scroll).
- **Assets:** a separate `WYRMHOLD.GFX` file (recommended), or everything inside the `.COM`
  file (simpler copy, but tight against `$9FFF`).
- **Movement:** glide scrolling (recommended), or keep tile-snap with sprites only.

## Sources

- [Pixelblog 20 - Top Down Tiles (Slynyrd)](https://slynyrd.com/blog/2019/8/27/pixelblog-20-top-down-tiles)
- [Pixelblog 36 - 8-bit Adventure (Slynyrd)](https://www.slynyrd.com/blog/2022/1/25/pixelblog-36-8-bit-adventure)
- [Pixelblog 28 - Side View Tiles (Slynyrd)](https://slynyrd.com/blog/2020/5/21/pixelblog-28-side-view-tiles)
- [Using Metatiles to Maximize for Retro Consoles (Mega Cat Studios)](https://megacatstudios.com/blogs/retro-development/metatiles)
- [NESdev forum: Techniques for large world maps](https://nesdev.nes.science/f10/t9540.xhtml)
- [Furnace tracker: AY envelope guide](https://tildearrow.org/furnace/doc/latest/9-guides/envelope.html)
- [General Instrument AY-3-8910 (Wikipedia)](https://en.wikipedia.org/wiki/General_Instrument_AY-3-8910)
- [The Noise Channel: Hearing and Cheering the AY-3-8910 (Paleotronic)](https://paleotronic.com/2018/10/12/the-noise-channel-hearing-and-cheering-the-ay-3-8910/)

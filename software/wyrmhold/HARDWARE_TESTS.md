# Wyrmhold Hardware Test Backlog

Use this file as the running verification list while development continues
without local 6502PC access.

Status values:

- **Passed:** verified by a remote build or on real hardware.
- **Pending:** implemented but not yet exercised on real hardware.
- **Retest:** previously passed behavior affected by later changes.
- **Failed:** defect reproduced; add a short note and leave it listed.

## Build And Startup

| Status | Test |
|--------|------|
| **Passed** | Persistent-encounter source built successfully remotely (June 15, 2026). |
| **Passed** | Title-timing RNG build link map ends at `$7337`, below the `$9000` target. |
| **Passed** | Local static validator completes with no errors; known legacy conditions remain warnings. |
| **Passed** | Run `make validate` on the remote Linux build host. |
| **Passed** | Title-timing RNG revision built successfully remotely (June 15, 2026). |
| **Passed** | In-game-help revision built successfully remotely (June 15, 2026). |
| **Passed** | Reed-ford shortcut revision built successfully remotely (June 16, 2026). |
| **Passed** | Varied chest rewards revision built successfully remotely (June 17, 2026). |
| **Passed** | Shop equipment-effects revision built successfully remotely (June 17, 2026). |
| **Passed** | Town-rumor interaction revision built successfully remotely (June 18, 2026). |
| **Passed** | Town-palette revision built successfully remotely (June 18, 2026). |
| **Passed** | Water-shimmer presentation revision built successfully remotely (June 18, 2026). |
| **Passed** | Overworld row-width cleanup revision built successfully remotely (June 18, 2026). |
| **Passed** | Metatile-label cleanup revision built successfully remotely (June 18, 2026). |
| **Passed** | Duplicate-metatile-art cleanup revision built successfully remotely (June 18, 2026). |
| **Passed** | Title-version-label revision built successfully remotely (June 19, 2026). |
| **Passed** | Victory-screen-polish revision built successfully remotely (June 19, 2026). |
| **Passed** | Defeat-screen-polish revision built successfully remotely (June 19, 2026). |
| **Passed** | Field-guide-version-label revision built successfully remotely (June 19, 2026). |
| **Passed** | Interaction-text-polish revision built successfully remotely (June 19, 2026). |
| **Passed** | Potion-consumable revision built successfully remotely (June 19, 2026). |
| **Passed** | Potion-shop revision built successfully remotely (June 19, 2026). |
| **Passed** | Shop-feedback-sfx revision built successfully remotely (June 19, 2026). |
| **Passed** | Poison-countdown-status revision built successfully remotely (June 20, 2026). |
| **Passed** | Low-food-status revision built successfully remotely (June 20, 2026). |
| **Passed** | Low-health-status revision built successfully remotely (June 20, 2026). |
| **Passed** | Shop-panel-refresh revision built successfully remotely (June 20, 2026). |
| **Passed** | Status-warning-color revision built successfully remotely (June 20, 2026). |
| **Passed** | Field-guide-status-warning revision built successfully remotely (June 20, 2026). |
| **Passed** | Field-guide-shop-info revision built successfully remotely (June 20, 2026). |
| **Passed** | Shop-invalid-key-feedback revision built successfully remotely (June 20, 2026). |
| **Passed** | Yorn-invalid-key-feedback revision built successfully remotely (June 20, 2026). |
| **Passed** | Yorn-invalid-key-text revision built successfully remotely (June 20, 2026). |
| **Passed** | Quit-cancel-feedback revision built successfully remotely (June 20, 2026). |
| **Passed** | Overworld-invalid-key-feedback revision built and validated successfully remotely (June 20, 2026). |
| **Passed** | Field-guide-return-text revision built successfully remotely (June 20, 2026). |
| **Passed** | Potion-refusal-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Guard-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Contextual-use-refusal-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Town-talk-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Castle-talk-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Waystone-reread-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Reed-ford-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Shop-exit-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Thief-steal-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Troll-regen-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Skeleton-wake-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Guarded-hit-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Calm-water-variant revision built successfully remotely (June 20, 2026). |
| **Passed** | Field-guide-open-sfx revision built successfully remotely (June 20, 2026). |
| **Passed** | Potion-panel-label revision built successfully remotely (June 20, 2026). |
| **Passed** | Treasure-reward-sfx revision built successfully remotely (June 20, 2026). |
| **Pending** | Build and validate the current overworld-route-sightline revision remotely. |
| **Passed** | Launch from DOS/65, view title, dismiss title, and reach the overworld. |
| **Passed** | Launch twice with noticeably different title-screen wait times; confirm initial monster placement differs. |
| **Passed** | Confirm both a rapid title keypress and a long wait begin normally without a frozen or repeating RNG. |
| **Pending** | Using the same title key after different delays produces different encounter or damage sequences. |
| **Passed** | Quit with `Q`, confirm both Yes and No paths, and verify a clean DOS/65 return. |
| **Passed** | At the quit confirmation prompt, invalid keys play the blocked cue, show `Press Y or N.`, and keep waiting for `Y` or `N`. |
| **Passed** | At the quit confirmation prompt, pressing `N` returns to the game and shows `Adventure continues.` |
| **Passed** | Press an invalid overworld command key; confirm it plays the blocked cue, shows `Press ? for help.`, and does not consume a monster/status turn. |
| **Passed** | Press `T` where no contextual action is available in the overworld, castle, and non-interactive locations; confirm it plays the blocked cue, shows the proper message, and does not consume a turn. |

## Audio-Visual Overhaul: MCTEST (run before Phase 1)

Build with `cd mctest && make`, run `MCTEST`, then copy the summary screen here.

Run 2026-12-07 (second build, after the bank B fix in `vid_off`): every check passed.
The first run stopped showing prompts at group 2 because the firmware console writes through
task 1 bank B and the test had left it mapped to `$FB`.
See `AV_OVERHAUL.md` section 12 for why each check matters.

| Status | Test | Measured / notes |
|--------|------|------------------|
| **Passed** | MCTEST builds remotely and starts | |
| **Passed** | 1 Frame timing calibrated from the RTC | units/frame, units/s, CPU kHz: |
| **Passed** | 2 One-second blink matches a watch | |
| **Passed** | 3 Mixed-mode text rows readable under multicolor tiles | |
| **Passed** | 4 Glyphs 2-31 and 128-255 redefinable; four colors per cell | |
| **Passed** | 5 Bank A = `$F9` and bank B = `$FB` together; readback | bank B after FARCALL kept / changed: |
| **Passed** | 6 Custom palette shows and reads back | |
| **Passed** | 7 Palette fade is smooth | |
| **Passed** | 8 Sprites visible and moving | |
| **Passed** | 9 Sprite flip H/V and double size | |
| **Passed** | 10 Sprite color offset | |
| **Passed** | 11 Hardware scroll X/Y with wrap | |
| **Passed** | 12 Scroll edge mask | |
| **Passed** | 13 Text rows stay still while scrolling | |
| **Passed** | 14 Glyph animation (water) | |
| **Passed** | 15 Text page 2 flip, return without redraw | |
| **Passed** | 16 Scanline emulation register | |
| **Passed** | 17 PSG stereo: A right, C left, B center | |
| **Passed** | 18 PSG envelope pluck and noise | |
| **Passed** | 19 PSG clock from the tuner | period / clock Hz: |
| **Passed** | 20 Joysticks | idle values: |

## Audio-Visual Overhaul: Phase 1 (assets, palette, HUD)

Still the text-mode renderer; this phase adds the art file, the custom palette
and the new screen layout. `make` now also packs `WYRMHOLD.GFX` and copies it
to the disk image next to `WYRMHOLD.COM`.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely: `pack_assets.py` runs (or is up to date), ca65/ld65 succeed, both files reach the image (2026-12-07, clean). |
| **Passed** | Validator passes against the remote build, including the new asset and HUD-layout checks (146/146). |
| **Passed** | Link map ends at `$853A` (was `$81A0`), below the `$9000` target. |
| **Passed** | Title screen looks exactly as before (built-in palette, title glyphs intact). |
| **Passed** | After a key on the title the screen goes blank briefly, then the game appears in the Wyrmhold 16 colors. |
| **Passed** | Map fills rows 0-19 across the full width; the hero is in the middle (column 40, rows 10-11). |
| **Passed** | Row 20: heart, HP, 8-cell gauge, `hp/max`, star LV, XP, coin gold, bread food, potion count, sword weapon, shield armor. Icons look like what they are. |
| **Passed** | HP gauge shrinks as HP drops, turns orange at 10 HP or less, green while poisoned. |
| **Passed** | Row 21: place name (region in the overworld, town name, interior name), Quest objective, key icon after the Wyrm Key is found. |
| **Passed** | Row 21 status: skull + "Poison: n", HP low, Food low (gold); terrain hints in the overworld; otherwise "Healthy". |
| **Passed** | Rows 22-23: older message dim, newest bright. |
| **Passed** | Help (`?`) and shop panels still draw cleanly over the map and restore it on exit. |
| **Passed** | Interiors (towns, dungeon, castle, shrine) show wall beyond their 32-column edge; nothing garbles. |
| **Passed** | Victory and defeat screens are readable in the new palette. |
| **Passed** | Quit (`Q`, `Y`) returns to a normal DOS console: built-in colors, cursor on. |
| **Passed** | Rename `WYRMHOLD.GFX` and run: the game exits at once with "WYRMHOLD.GFX not found" on the console. |

## Audio-Visual Overhaul: Phase 2 step 1 (multicolor map, placeholder art)

The map is now drawn in Multicolor 80 + Mixed mode from `art/tiles.txt`
(placeholder art: the mockup's terrain, simple interiors, and entities as
tiles until Phase 3 sprites). `tools/pack_assets.py --preview sheet.png`
draws every tile as the game will.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely; packer reports 40 tiles using 121/128 multicolor glyphs. |
| **Passed** | Link map ends at `$86B6`, below `$9000` (the old 2x2 text art, `metatiles.asm`, is gone). |
| **Passed** | Title screen colors look as they did before Phase 1 (title has its own built-in-palette colors again). |
| **Passed** | Overworld: rows 0-19 show 20 x 10 multicolor tiles; grass, forest, mountains, water, roads, bridges, towns, castle, dungeon mouth, hills, marsh all recognisable. |
| **Passed** | Grass, forest and water alternate between two layouts so large areas don't look like a grid; the pattern stays put as you walk. |
| **Passed** | Hero is in the middle (tile 10,5), drawn on the ground color of the tile under him. |
| **Passed** | Monsters show as their own tiles (orc, snake, skeleton, thief, troll; Warden; dragon), each on the ground color of its tile. |
| **Passed** | Rows 20-23 (HUD and messages) are still normal text under the multicolor map, icons intact. |
| **Passed** | Eastmere and Valehaven interiors look different (water, floor, walls, doors, shop counters recolored). |
| **Passed** | Dungeon, castle (King Aldren on the throne in royal colors) and shrine render; walls show beyond the 32-column edge. |
| **Passed** | Dragon's warned fire lane shows as flame tiles. |
| **Passed** | `?` help: the map area goes blank, the panel is readable text; any key brings the map back. |
| **Passed** | Shop: same - readable panel over a blank map, map returns on leaving. |
| **Passed** | Victory / defeat screens are plain readable text (no multicolor garbage). |
| **Passed** | Quit returns to a normal DOS text console (Multicolor and Mixed off). |
| **Passed** | Movement speed: a step redraws without a long visible wipe. |

## Audio-Visual Overhaul: Phase 2 step 2 (glyph sets, interior styles, first art pass)

Two 96-glyph terrain sets now live in the card's spare VRAM and are swapped in when
you go indoors or back out. Each interior has its own look. Shop and help use text
page 2. Copy both `WYRMHOLD.COM` and the new `WYRMHOLD.GFX` (version 3: an old file
stops the game with the "damaged or from another build" message).

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely; packer reports 51 tiles, entities 27/32, world 88/96, inside 87/96 (89/96 after the castle floor rework). |
| **Passed** | Link map ends below `$9000` (`$898C`). |
| **Passed** | Overworld: same terrains as step 1, plus a second, lower twin-peaked mountain mixed in and wildflower grass; the castle flies a red pennant; hills are rounded mounds. |
| **Passed** | Enter Eastmere: the map goes black for a moment, then brown flagstone ground, pale stone buildings, stone cobble streets, harbor water. No stray or garbled cells from the overworld art. |
| **Passed** | Leave Eastmere: the overworld comes back exactly right (the world set is swapped back in). Repeat in and out a few times. |
| **Passed** | Valehaven: grass lawns, peach plaster walls, green door, dark mill pond, brown cobble road; clearly different from Eastmere. |
| **Passed** | Dungeon: dark flagstones, purple rock walls, black water with blue glints, plank bridge; the treasure chest sits on the dark floor and becomes floor when taken; stairs up visible. |
| **Passed** | Castle: (first pass: khaki/brown checks - too busy on the monitor, reworked below), dark blue stone walls, iron-bound great door, crimson-and-gold carpet to the throne; King Aldren drawn on it. |
| **Passed** | Sunken Shrine: white marble floor with blue grout, white pillared walls, bright blue pool, pale stairs. |
| **Passed** | Monsters and the hero look as before in every place, on the ground color of the tile under them. |
| **Passed** | Dragon's fire lane still shows in the dungeon. |
| **Passed** | `?` help: the whole screen switches to a centred panel (no HUD); any key brings back the map and HUD instantly, with no redraw. |
| **Passed** | Shop: centred panel on its own screen; buy something - gold line updates; `X` returns instantly to the map, then the HUD shows the new gold and the farewell message appears. |
| **Passed** | After help or shop, the map and HUD are exactly as they were (nothing left over from the panel). |
| **Passed** | Victory / defeat screens and Quit to DOS still show normal text (page 1). |
| **Passed** | Movement speed is the same as step 1; going through a door adds only a brief blank. |
| **Pending** | Castle floor rework: big pale flagstones with thin dark joints; rooms and the dark walls read clearly, no zigzag; King Aldren and the carpet stand out. |

## Audio-Visual Overhaul: Phase 3 step 1 (hardware sprites)

The hero, monsters, King Aldren and the dragon's fire lane are now hardware
sprites over the map (`art/sprites.txt`, patterns at VRAM `$4000`) instead of map
tiles, so they keep their own colors on any ground. Copy the new
`WYRMHOLD.GFX` (version 4) with the `.COM`.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely; packer reports 23/64 sprites, 41 tiles, world 88/96, inside 89/96. Link end `$89E9` (below `$9000`). |
| **Passed** | The hero stands in the middle of the map, drawn whole, with no colored square behind him (the terrain shows around his outline). |
| **Passed** | The hero faces the way you last tried to move: down (face and sword), up (back of the head), right (side view, sword forward), left (the side view mirrored). He also turns when bumping a wall or attacking. |
| **Passed** | Walking swaps between two leg poses each step. |
| **Passed** | Monsters (orc, snake, skeleton, thief, troll, Warden, dragon) are sprites on clean ground, bob a pixel every turn, and turn to face the hero (the snake's head points at him). |
| **Passed** | Monsters walking off the edge of the view disappear; none show over the HUD rows. Killed monsters vanish. |
| **Passed** | King Aldren shows on his throne in the castle and nowhere else. |
| **Passed** | The dragon's warned fire lane shows as flickering flame sprites (colors swap each turn) and is gone after the breath. |
| **Passed** | Going in and out of towns, the dungeon, the castle and the shrine leaves no stray sprites behind. |
| **Passed** | Help, shop, victory/defeat screens: no sprites show over the text. Back on the map they are where they were. |
| **Passed** | Quit to DOS: no sprites left on the DOS screen. |

## Audio-Visual Overhaul: Phase 3 step 2 (effects, townsfolk, the big dragon)

Copy the new `WYRMHOLD.GFX` (still version 4, but new sprites) with the `.COM`.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely; packer reports 39/64 sprites. Link end `$8D37` (below `$9000`, read from the build's `wyrmhold.map`). |
| **Passed** | Attack a monster: a white sword stroke sweeps over it (about a tenth of a second), turned to match the hero's facing, then the monster flickers in odd colors a few times. |
| **Passed** | A monster hits the hero, or the dragon's fire catches him: the hero flickers the same way. |
| **Passed** | The flicker and stroke feel quick, not sluggish; the game doesn't hang after them. Monsters that die still disappear. |
| **Passed** | Dungeon: a small gold-and-white glint sits over each unopened chest and twinkles between two spots turn by turn; it's gone once the chest is taken. |
| **Passed** | The dragon is a big 2x2 beast standing on its tile (overlapping half a tile to each side and a tile above), flaps its wings each turn, and faces the hero. Hitting it flashes all four parts together. |
| **Passed** | The fire lane still shows, and the dragon fight plays as before. |
| **Passed** | Eastmere and Valehaven: six people each (men, women, guards with spears) wander the streets and roads a step at a time, facing the way they walk; they never stand on walls, water, doors or the shop counter. |
| **Passed** | Walk into a person: you swap places with them (they step aside), no message, no stuck spots by the door. |
| **Passed** | Leave town: the people are gone outside, and come back at their starting places next visit. |
| **Passed** | Help, shop and quit still hide every sprite. |

## Audio-Visual Overhaul: Phase 4 step 1 (gliding map, moving sprites)

Each step now slides the map one tile over four frames with the card's
hardware scroll (`scroll.asm`), and every monster and townsperson slides
from its old tile to its new one at the same time. The leftmost quarter-tile
column and the top half-tile row of the map are now a thin dark border: the
scroll mask hides them, and new map edges are drawn there out of sight.
The overworld is now decoded once, in place over its source, which frees
4 KB. The `.GFX` file is unchanged.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely. Link end `$815D` (below `$9000`; the 4 KB overworld buffer is gone). |
| **Passed** | The map has a thin dark strip down its left edge and along its top; it never shows stray tiles or flicker. The HUD and message rows don't move. |
| **Passed** | Walk right, left, up and down on the overworld: the map slides smoothly one tile per step (no jump, no tearing); the hero stays in the middle. |
| **Passed** | While walking, no wrong tiles appear at any edge: the newly revealed column or row shows the right terrain, including along the far edge of the overworld (water). |
| **Passed** | Monsters walk smoothly from tile to tile in step with the map, whether the hero moves or stands still (guard `G`, or attacking). |
| **Passed** | Sprites slide in and out at the map's edges; none ever draws over the HUD or message rows, even when walking up or down. |
| **Passed** | In a town, walk into a person: the two of you slide past each other. People wandering about slide too. |
| **Passed** | The dragon (4 sprites) moves as one piece, and its fire lane slides with the map. |
| **Passed** | Take a chest in the dungeon: the chest tile becomes floor and its glint disappears on that same step. |
| **Passed** | Enter and leave a town, the castle, the shrine and the dungeon several times: each entry draws the place whole, with no leftovers; back outside the overworld is intact (roads, river, towns all where they were). |
| **Passed** | Bumping a wall or a blocked move turns the hero without sliding anything. Help, shop and quit still work and return to the same view. |
| **Passed** | The game feels as responsive as before (one step is about a tenth of a second); holding a key doesn't make it fall far behind. |
| **Passed** | Quit to DOS: the DOS screen is normal (not shifted, no dark strip). |

## Audio-Visual Overhaul: Phase 4 step 1b (facing views, idle motion)

Monsters and townsfolk get back and side views (`art/sprites.txt`), and the
world stirs while the game waits for a key. It is still turn-based: monsters
never act between keypresses. Copy the new `WYRMHOLD.GFX` (48/64 sprites) with
the `.COM`.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely; packer reports 48/64 sprites. Link end `$821A`. |
| **Passed** | Monsters look at the hero: front view when he is below them, back view when above, side view (mirrored for left) when he is more to one side. Walk around one and watch it turn. |
| **Passed** | Standing still, monsters bob a pixel about twice a second, neighbours out of step; the dragon flaps, chest glints twinkle and the fire lane flickers, all without a key. |
| **Passed** | Standing still in a town, people take a step every couple of seconds, sliding from tile to tile and facing the way they walk (back when walking up, side views when walking sideways). |
| **Passed** | Walking into a person: they slide past and end up facing back the way you came. |
| **Passed** | Standing still never costs food, never lets a monster move or attack, and messages don't change. |
| **Passed** | Keys still respond at once while all this goes on (no lost or late keys). |
| **Passed** | The new views look right: orc, snake, skeleton, thief, troll, Warden, man, woman, guard (spear stays in hand). |

## Audio-Visual Overhaul: Phase 4 step 2 (flowing water, fades, day and night, shake)

Copy the new `WYRMHOLD.GFX` (**version 5**; the old file is refused) with the `.COM`.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely; packer reports "flowing glyphs: world 8, inside 8". Link end `$84EA`. |
| **Passed** | Standing still, overworld water drifts slowly to the right (one small step every quarter second), smoothly, with no seams flashing at tile edges. River, lakes and the sea all move together. |
| **Passed** | Water also drifts in Eastmere's harbor, Valehaven's mill pond, the dungeon and the shrine. Nothing else on the map changes shape. |
| **Passed** | Going in or out of any place, the screen fades to black and back in (about a quarter second each way); the glyph swap is never visible. The HUD's bright text stays readable throughout. |
| **Passed** | Overworld time of day (a day is 256 turns): after about 128 turns dusk warms the colors, then night is darker and bluer for about 64 turns, then dawn, then full day. Interiors are always daylight. |
| **Passed** | At night the HUD and message text are dimmer but still easy to read. |
| **Passed** | A critical hit, a troll's blow, and dragon fire each jolt the map for about a tenth of a second; it settles back exactly in place (no shifted or stale edges). |
| **Passed** | Victory and defeat screens show full, normal colors even if reached at night. |
| **Passed** | Townsfolk wander naturally: each on their own timing (not all at once), walking several steps the same way, now and then turning or pausing, turning away from walls; about one step every half second to second each. Keys still respond at once. |
| **Passed** | Quit to DOS: normal DOS colors. |

## Audio-Visual Overhaul: Phase 5 step 1 (frame-ticked sound driver, joystick)

Only the `.COM` changes; `WYRMHOLD.GFX` stays at version 5. Note periods assume the PSG's 2 MHz clock.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely with no range errors. Link end `$83E3`. |
| **Passed** | Title music plays in tune (A4 = 440 Hz; check one note against a tuner if one is handy), at a steady tempo, with all three voices; it keeps playing while the title waits and stops cleanly on a key. |
| **Passed** | Every sound effect is heard and sounds right: attack, hurt, guard, guarded hit, critical, poison, talk, door, treasure, level-up, killed, skeleton wake, thief steal, troll regeneration, dragon breath warning and breath, blocked step, ford, victory and defeat. |
| **Passed** | Effects no longer pause the game: the map glide and keys respond while a sound plays. |
| **Passed** | Two sounds at once (e.g. a hit that kills, or a hurt right after an attack) both play, one after the other, not cut off. |
| **Passed** | Stereo: a monster's sounds (its hit, wake, steal, regeneration, breath warning, killed) come from its side of the screen (left or right of the hero); the hero's own sounds are centred. |
| **Passed** | No stuck or droning note after the shop, the field guide (page 2), a message that waits for a key, the victory screen or the defeat screen. |
| **Passed** | Joystick 1: up/down/left/right move the hero (W/S/A/D); holding a direction repeats after a short pause; fire A talks (T), fire B guards (G). The keyboard still works the same. |
| **Passed** | Quit to DOS: silence, and the keyboard and joystick ports behave normally. |

## Audio-Visual Overhaul: Phase 5 step 2 (region music and jingles)

Copy the new `WYRMHOLD.GFX` (**version 6**; the old file is refused) with the `.COM`.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely with no range errors; the packer reports "music: 6 songs (largest 341 bytes), jingles 248 bytes". Link end `$8785`. |
| **Passed** | A new game starts the overworld song (a striding tune in D major) as soon as the map appears; it loops without a gap or a stuck note. |
| **Passed** | Each place has its own song, which changes as the screen fades: towns (a light three-step in F), the dungeon (slow, A minor), Castle Aldren (a stately procession), the shrine (a harp over still water). Leaving brings the overworld song back. |
| **Passed** | In the dungeon, the fast boss song starts when the dragon comes on screen and the dungeon song returns when it is out of sight (no flipping back and forth at the edge). After the dragon dies, only the dungeon song. |
| **Passed** | Jingles: a chest, cache, waystone or the Wyrm Key plays the item chime; a level-up or the cairn plays the level jingle; the king's commission (and the finale) plays the horn call; healing at a shop plays the rest cadence. After each one, the place's song starts again. |
| **Passed** | Effects still play over the music (attacks, hurts, doors, buying), the melody (centre) carries on under them, and nothing is left droning. |
| **Passed** | Victory screen plays the fanfare and the defeat screen the falling jingle, then silence until a key. |
| **Passed** | The title theme is unchanged. Quit to DOS: silence. |

## Audio-Visual Overhaul: Phase 5 title theme rework

Only the `.COM` changes (`WYRMHOLD.GFX` is unchanged at version 6). Commit the new generated `title_song.inc`.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely; the packer reports "title 391 bytes" and writes `title_song.inc`. Link end `$888F`. |
| **Passed** | The title plays the new theme: D minor rising to F, a lead in the centre, plucked harp arpeggios on the right, a walking bass on the left, at the overworld song's pace; it loops (about 30 seconds) without a gap. |
| **Passed** | A key still ends the title cleanly (no stuck note) and the overworld song starts with the map. |

## Audio-Visual Overhaul: Phase 6 step 1 (title screen)

Copy the new `WYRMHOLD.GFX` (still version 6, but it now has 56 sprites: the logo letters) with the `.COM`.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely; the packer reports "56/64 sprites". Link end `$8634` (it should drop: the old title glyphs and block letters are gone). |
| **Passed** | Start-up: the screen is dark, the big gold WYRMHOLD logo and the text rows appear at once, then the overworld around Wyrmhold Castle fades in under them over about a second, with the title theme playing. |
| **Passed** | The logo is eight large beveled gold letters across the top, evenly spaced, nothing cut off by the hidden top row or the edges. |
| **Passed** | The castle sits in its moat below the logo, with roads around it and the river along the bottom; the water flows. |
| **Passed** | Every 18 seconds or so the dragon (big, double size) walks in from the left along the river, flapping its wings, and out at the right; no pieces of it lag or tear, and it passes cleanly off both edges. |
| **Passed** | Text rows: the summons line in gold, the prompt and version on the next row, the two key lines below; nothing stale. |
| **Passed** | Keys pressed during the first 3 seconds are ignored (as before); after that any key fades the picture out and the game starts normally (intro message, overworld song, hero at the start). |
| **Passed** | In the game nothing is left of the title: no logo or dragon sprites, normal colors, glyphs and HUD intact. Quit to DOS is normal. |

## Audio-Visual Overhaul: Phase 6 step 2 (dialog windows with portraits)

Copy the new `WYRMHOLD.GFX` (still version 6; now 64/64 sprites with the two portraits) with the `.COM`.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely; the packer reports "64/64 sprites". Link end: ____. |
| **Passed** | Talk to King Aldren (T next to the throne) at each stage: commission, reminder, unlock, "the way is open", finale. Each opens a window: his portrait (crown, white beard, red robe, gold frame) large at the bottom left of the map, "King Aldren" in gold on row 20, his words below, "- any key -" at the bottom right. |
| **Passed** | The unlock speech (no "Name:" at its start) shows no name line, just the words, with his portrait. |
| **Passed** | In Eastmere and Valehaven, T away from a shop opens a window with the villager portrait and the speaker's name ("Eastmere sailor", "Valehaven healer", ...) and their words. |
| **Passed** | The T that opens a window doesn't close it; the next key does. The music keeps playing while it is open. |
| **Passed** | On closing: the portrait is gone, the HUD rows are back, and the message log shows the speech's lines. Townsfolk, the king's sprite and the hero are as before; nothing stale on the map. |
| **Passed** | At night (overworld towns after dusk) the portrait takes the night tint like the map; the text stays readable. |
| **Passed** | The finale speech closes into the victory screen normally. |

## Audio-Visual Overhaul: Phase 6 step 3 (framed shop and field guide, illustrated endings)

Copy the new `WYRMHOLD.GFX` (still version 6; 26 HUD glyphs now: the frame pieces) with the `.COM`.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely; the packer reports "26 HUD glyphs". Link end: ____. |
| **Passed** | Shop (both towns): the page is a dim plum stipple with a gold double-line frame in the middle; the corners and the three divider rows join the sides cleanly (no gaps or stubs). |
| **Passed** | Shop contents: the shop's name between two coins, centred; each ware with its icon (heart, bread, sword, shield, potion) in colour; "X) Leave the shop"; sword, shield and coin beside the weapon, armor and gold lines; the last word from the counter below the bottom rule. Buying redraws it cleanly. |
| **Passed** | Field guide (? anywhere): the same frame with "FIELD GUIDE" between two stars, three sections between rules, the objective, the return prompt and the version at the bottom right; closes on the next key. |
| **Passed** | Victory (the finale speech, then a key): the throne room fades out and the castle by the river fades in, in full daylight; the WYRMHOLD logo appears; fireworks burst over the castle in changing colours; the hero stands before the castle facing you. |
| **Passed** | Victory text rows: "*** VICTORY! ***  King Aldren names thee Champion of Wyrmhold!" in gold, the two closing lines, the credits and "Press any key..." with nothing stale. The fanfare plays, then the title theme. Keys in the first 2 s are ignored; then a key returns to DOS. |
| **Passed** | Defeat (by wounds and by starvation): the map stays where the hero fell and drains to a dark red over about half a second; the hero lies upside down; the falling jingle plays; "*** THOU HAST FALLEN ***" in flame, the right cause line, the epitaph and "Press any key...". Keys from the fight (even held or still repeating) are ignored for 2 s, so the screen always shows; then a key returns to DOS. |
| **Passed** | Quit to DOS after either ending: normal DOS colors and console. |

## Next Plan step 1: save and load

Build: `make` (now also assembles `save.asm`). The save is `WYRMHOLD.SAV` on the current drive.

| Status | Test |
|--------|------|
| **Passed** | With no `WYRMHOLD.SAV`, the title reads "Press any key to begin thy quest" exactly as before, and any key starts a new game. |
| **Passed** | Outdoors, press `V`: the soft talk cue, "Thy journey is saved." in the log, no turn passes (monsters don't move), the music carries on after at most a short pause. `DIR` afterwards shows `WYRMHOLD.SAV` (1 record). |
| **Passed** | Inside a town, the castle, the shrine and the dungeon, `V` plays the blocked cue and says "Thou mayst save only under the open sky."; nothing is written. |
| **Passed** | Quit and run again: the title reads "C: continue thy quest   other keys: begin anew", clear of the version label. `C` (or `c`) resumes at the saved spot with the same health, food, gold, XP, level, potions, weapon, armor, objective, poison, and time-of-day tint, with "Thy journey resumes." and monsters a few tiles away. |
| **Passed** | With a save on disk, pressing any key other than `C` at the title starts a fresh game (the save stays on disk until the next `V`). |
| **Passed** | Save at each quest stage (before the king, seeking the key, key in hand, lair open, dragon slain) and continue: the castle, shrine and dungeon behave as they did for that stage. |
| **Passed** | Save twice in a row and continue: the second save wins and `DIR` still shows one `WYRMHOLD.SAV`. |
| **Passed** | The field guide's controls line reads `G:guard T:use P:potion V:save Q:quit`, and the title's second keys line lists `V: save`, both fitting cleanly. |
| **Passed** | (If convenient) A save from a build with a different overworld, or a damaged `WYRMHOLD.SAV`, is ignored: the title offers only a new quest. |

## Next Plan step 2: the overworld redrawn

Build: `make`. Only the overworld changed (interiors come next). A save made before this
build is refused on purpose (the map sum changed): the title offers only a new quest.
`py -I tools/map_preview.py OUT.png` draws the map with the game's art for comparison.

| Status | Test |
|--------|------|
| **Passed** | Title: the castle stands on its rocky islet in the lake, just under the logo, with the bridge and the road below; the dragon walks across the lake and the road. The victory screen shows the same view. |
| **Passed** | New game: the hero starts on the road south of the lake, the castle in view to the north-east. The road crosses the bridge onto the islet; stepping on the castle enters it, and leaving puts the hero back beside it. |
| **Passed** | The road east crosses the river bridge and climbs to Eastmere on its bay; entering and leaving Eastmere works. |
| **Passed** | The road south runs through the Vale to Valehaven on the Valebrook (the town is beside the road, not on it), over the brook bridge, past the waystone, to the south bridge and the causeway into the marsh. |
| **Passed** | The Northwood cache (18,4), the cairn (13,25) and the waystone (24,38) each trigger once, as before. The waystone now reads "castle north; dragon lair east in the peaks; shrine south". |
| **Passed** | The reed ford: `T` at the causeway's end (22,56) crosses to the shrine island (19,56) and back. Walking round instead takes the long way through the western marsh (about 40 steps). The shrine (17,56) is entered from its island. |
| **Passed** | The dragon's lair (51,33) sits in a hollow in the Eastern Peaks, reached by the gorge south off the Eastmere road, or by the narrow cleft north from the Fenward (over the south bridge). Sealed until the key is returned, open after. |
| **Passed** | Rumors match the map: the Eastmere scout points to the gorge south of the road; the Valehaven trader to the road north to the castle bridge. |
| **Passed** | Region names change at rows 21 and 44 as before; monsters still appear around the hero everywhere, including across the river and in the Fenward. |
| **Passed** | Scrolling along coasts, across bridges and through the marsh shows no stray tiles, and the water still flows. |
| **Passed** | Looks: coasts, the lake, the river and the brook, the forests, the Greyspine and the Eastern Peaks read as natural shapes; no area feels like empty filler. Note anything that should change. |

## Next Plan step 2: the interiors redrawn

Build: `make`. Copy the new `WYRMHOLD.GFX` (**version 7**, 52 tiles; the old file is refused)
with the `.COM`. Saves from the previous build still load (only the interiors changed).
`py -I tools/map_preview.py OUT.png --place eastmere` (or valehaven, castle, shrine, dung)
draws a map with the game's art.

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely; the packer reports "52 tiles; glyphs: shared 29/32, ..., inside 96/96". Link end: `$8C8C`. |
| **Passed** | The title, the overworld and its towns' icons look as before (the world set did not change). |
| **Passed** | Eastmere: enter on the main street with the gate just south. The bay along the top with three wooden piers; barrels on the quay; the mosaic square with its basin; houses with doorways; flower beds. Walk out along each pier. |
| **Passed** | Eastmere's outfitter is the building on the north side of the square (door on its south side); `T` beside the counter opens the shop, `T` elsewhere talks. |
| **Passed** | Valehaven: lawns, the brook across the town with the lane bridge and a footbridge to the west, the mill pond's race with its footbridge, fields, orchard trees, flower beds; the trader's building north of the brook. |
| **Passed** | Townsfolk (six per town) start on the streets and in the houses, walk only on paving and lanes (not on gardens, fields or bridges), and still step aside for the hero. |
| **Passed** | Castle: through the gatehouse (two columns) and the courtyard garden, into the great hall of columns; the carpet runs to King Aldren on his gold-and-red throne at the top. `T` from below or beside the throne speaks to him; elsewhere it says "Walk the carpet to the throne to address King Aldren." The guard room and chapel open off the courtyard. |
| **Passed** | Sunken Shrine: from the stairs, the gallery of marble columns; the causeway across the drowned nave between sunken columns; the east landing down into the sanctum, whose mosaic ring surrounds the bright pool. The crypt (south of the gallery) is the other way in. The Wyrm Warden waits in the sanctum's south-east. |
| **Passed** | Dragon's lair: broken columns in the upper halls, a chest in the side vault off the long gallery, the black water crossed by planks via the rock island, the bone crypt, and the dragon's hall with the hoard chest. The skeleton, thief and troll stand in the hall, on the island and in the dragon's hall; the dragon in the hall's south-east. Breath lanes still show and can be dodged. |
| **Passed** | Columns, barrels, trees and the throne block the hero with the blocked cue; flowers, lawn, fields, mosaic and bones are walked over with no food, poison or status effect beyond an ordinary indoor step. |
| **Passed** | Scrolling around each interior shows no stray glyphs; the decorations keep their look after leaving and re-entering, and the overworld art is untouched after coming out. |

## Next Plan step 3a: survival (natural healing, more health)

Build: `make`. Only the `.COM` changes (`WYRMHOLD.GFX` stays version 7). Saves still load;
a continued game keeps its old maximum health (only a new hero starts with 40).

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely. Link end: `$8CC6`. |
| **Passed** | A new game starts at 40/40 health. |
| **Passed** | Wounded, fed and not poisoned, health climbs by 1 about every 4 turns (steps, waits, fights), indoors and out, and stops at the maximum. |
| **Passed** | Pressing `G` repeatedly heals about twice as fast (1 per 2 guarded turns); monsters still move each turn. |
| **Passed** | While poisoned, health only falls (no healing) until the poison ends or is cured; with no provisions left there is no healing. |
| **Passed** | A level-up raises maximum health by 10 and heals fully; the level stops at 12 (further kills give XP but no level-up). |
| **Passed** | The field guide's combat line reads "Bump to attack. Wounds mend; G rests." and fits. |
| **Passed** | Overall: a first run feels hard but fair; note roughly how far you get and how long it takes. *(User: "it's better now.")* |

## Next Plan step 3b: the lair's chests stay opened

Build: `make`. Only the `.COM` changes. Saves still load (the chests use two spare bits of
the saved discovery flags).

| Status | Test |
|--------|------|
| **Passed** | `make` builds remotely. Link end: `$8D0B`. |
| **Passed** | In the lair, open the side-vault chest (off the long gallery) and the hoard chest (dragon's hall); leave and come back: both are gone (plain floor, no glint) and give nothing more. |
| **Passed** | Open only one, leave and return: the other is still there and can be opened. |
| **Passed** | Save outdoors after opening one, quit, continue, re-enter the lair: the opened one stays empty. A new game has both chests again. |

## Next Plan step 4: data moved to the $A000 window

Build: `make` (new file `high.asm`; `dos65.cfg` is unchanged). Only the `.COM` changes; it is
larger on disk (about 44 KB: the gap up to `$A000` is zeros) but the program ends lower.
Saves still load. In `wyrmhold.map` the TEA line now ends at the top of `high.asm` (`$B601`);
the program's own end is the exported symbol `tea_end`.

| Status | Test |
|--------|------|
| **Failed** | First build (a second linker segment `HIGH`): linked, but the system locked up on start. Cause: ca65's `.ORG` counter is shared by all segments, so labels after each switch were wrong. Replaced by `high.asm` below. |
| **Passed** | `make` builds with no errors. `wyrmhold.map` exports `tea_end` = `$770A` (link end: `$770A`) and `high_end` = `$B602`; TEA runs `$0800`-`$B601`. |
| **Passed** | The game loads and starts as before; the title, music and graphics are unchanged. |
| **Passed** | Enter and leave each interior (both towns, castle, shrine, lair): each map looks exactly as in the last build. |
| **Passed** | Message-log text reads correctly (no garbage): the welcome line, entering places, combat lines (hits, misses, poison, the troll, the dragon's breath), level-up, chest rewards, discoveries, saving ("Thy journey is saved."), the quit prompt, the shrine and the sealed lair. |
| **Passed** | Dialogs (King Aldren, townsfolk), the shop, the field guide and both endings read correctly. |
| **Passed** | Quit to DOS: the prompt works and another program (for example `DIR`) runs normally. |

## Next Plan step 5a: the Barrow of the First King

Build: `make` (new file `barrow.asm`). Copy the new `WYRMHOLD.GFX` too (still version 7; 56 tiles:
four recolors for the barrow, no new glyphs or sprites). The overworld did not change, so
saves still load. `py -I tools/map_preview.py OUT.png --place barrow` draws the map.

| Status | Test |
|--------|------|
| **Passed** | `make` builds. `tea_end` = `$7D8D` (high_end `$B602`, 510 bytes below `$B800`). |
| **Passed** | Step on the cairn (13,25) the first time: the blessing as before, then "Beneath the cairn a stair descends. Press T to go down." `T` on the cairn (now or later, with or without the blessing already taken) goes down; the dungeon music plays. |
| **Passed** | The barrow: earthen floor, grey stone walls, grey columns, bones in the niches, the pale paving of the tomb. Stairs up at the top left; `<` returns to the cairn with the overworld monsters as they were. |
| **Passed** | Six skeletons keep it (stair hall, processional way, hall of niches, guard chamber, two in the tomb) and wake as usual. |
| **Passed** | The Barrow King: a giant skeleton (double size) standing on his tile in the tomb, facing the hero; still until the hero comes within 4 tiles, then the wake cue and a shake, and (since step 5b) his speech window: see step 5b. He takes hits on his own tile, hits hard (up to 9), and is named in combat lines. Nothing of him is left on screen when he moves or dies. |
| **Passed** | Killing him: the quest jingle, then (since step 5b) his last words in a window, the second line "Old strength fills thee: +10 maximum health, and 100 gold."; health full, gold +100, plus XP. Going down again: "The barrow is still..." and no monsters. Saved and continued, the barrow stays empty. |
| **Passed** | With the crown, Aldren's last words end "The First King's crown! Rise, Champion, heir to the old throne." and the victory screen reads "Aldren names thee Champion and Heir of Wyrmhold!" / "The First King's crown shines on Wyrmhold again." Without it, both are as before. |
| **Passed** | Eastmere's first rumor (before meeting the king) now reads "Eastmere gossip: a First King sleeps beneath the western cairn." |

## Next Plan step 5b: more speakers

Build: `make` (no new files; `WYRMHOLD.GFX` unchanged). The new faces are the two portraits drawn
with the sprite color offset (flag bits 7-4), so no new art. Saves still load.

| Status | Test |
|--------|------|
| **Passed** | `make` builds. `tea_end` = `$7F41` (link end: `$7F41`), `high_end` = `$B527`. |
| **Passed** | King Aldren and the Eastmere folk look exactly as before (offset 0). |
| **Passed** | `T` in Valehaven away from the counters: the folk portrait is recolored: light green background, white hair, brown face, dark green robe, blue frame. No pixel of it is see-through. |
| **Passed** | Enter the Sunken Shrine while the Warden lives (after Aldren's commission): the map is drawn first, then the talk cue and a window "Drowned Priestess" (cream background, red hair, pale face, grey robe): "Black water took my shrine; its Warden keeps the Key." / "It strides twice to thy once. Let it come to thee, and guard (G) when hurt." Entered again later: "The Sunken Shrine lies quiet..." in the log only. |
| **Passed** | Kill the Warden: after the turn the Priestess again: "The Warden is fallen, and the lost Wyrm Key is thine!" / "Bear it to King Aldren at Wyrmhold Castle. My waters may rest now." The key is given (Aldren opens the lair as before). |
| **Passed** | In the barrow, come within 4 tiles of the King: the wake cue and shake, then a window "Barrow King" with the king's portrait recolored (dark green background, pale crown, orange beard, green face, blue robe, purple frame): "Who breaks the sleep of the First King? Kneel, thief, and die!" (one line). Once the window closes he fights as before. |
| **Passed** | Kill the King: his window "At last... rest. Take my crown, heir, and rule better than I." / "Old strength fills thee: +10 maximum health, and 100 gold."; reward as before. |
| **Passed** | Every window: closing it brings back the map's monsters, the hero, the HUD and the log (the log ends with the speech's two lines); the portrait leaves nothing behind. |

## Alongside: the sound option

Build: `make` (no new files; `WYRMHOLD.GFX` unchanged). Saves still load.

| Status | Test |
|--------|------|
| **Passed** | `make` builds. `tea_end` = `$7FDD` (link end: `$7FDD`). |
| **Passed** | In play, `M` (or `m`): "Sound: effects only." with the talk cue; the region's song stops at once, but effects (combat, doors, blocked moves) and jingles (treasure, quest, level up) still sound. No turn passes (monsters don't move). |
| **Passed** | `M` again: "Sound: off." and nothing sounds, including a jingle or effect already playing; play on through combat, a chest and a door: silence, and no clicks or hum. |
| **Passed** | `M` again: "Sound: music and effects. (M changes it.)" with the talk cue; the song comes back at the right place in its tune (not restarted), and effects sound. |
| **Passed** | Change areas (town, interior, region) with music off: no song; turn it back on there: that area's song plays. |
| **Passed** | The setting holds after a game over and a new game, or after loading a save (it is not saved: a fresh start of the program has sound on). |
| **Passed** | `?` field guide shows "Move: W A S D or H J K L  M:sound" inside its frame. |

## Fix: overworld water seams

The overworld picked water's two pictures (WATER and WATER2, the same waves 8 pixels apart) in a
checkerboard, so beside every water tile was the other one. Each tile's waves loop within the tile,
so a wave drifting to a tile edge vanished and a different one popped in next door. Now every tile
in a row of water has the same picture, and the rows alternate. Build: `make`
(`WYRMHOLD.GFX` unchanged). Saves still load.

| Status | Test |
|--------|------|
| **Passed** | `make` builds. `tea_end` = `$7FE1` (link end: `$7FE1`). |
| **Passed** | Wait on the overworld beside the sea and a river: the waves drift right smoothly across tile edges, with no jump, seam or popping. Rows of tiles are offset by half a tile, so the sea shows no square grid. |
| **Passed** | Town canals and harbor, dungeon and shrine water drift as before. |

## Extras: gentle quest, quest notes, more talk

Build: `make` (no new files; `WYRMHOLD.GFX` unchanged). Saves still load (the gentle mark is
the spare top bit of `discovery_flags`, already in the save).

| Status | Test |
|--------|------|
| **Passed** | `make` builds (after fixing a wrong `.assert` in town.asm). `tea_end` = `$8595`. |
| **Pending** | Title, no save: "Any key: begin thy quest     E: a gentler quest", clear of the version. With a save: "C: continue   E: a gentler quest   other keys: begin anew". The bottom line now ends "M: sound  ?: help  Q: quit". |
| **Pending** | `E`: a new quest, and the log adds "A gentle quest: foes strike softer, wounds mend faster, gold comes freer." Any other key (not C): a normal quest with no such line. |
| **Pending** | Gentle: monster hits are about half (a 1 stays 1); dragon fire 3-6; health returns about one point every 2 turns walking, faster guarding; monster gold drops are larger. Normal quests unchanged. |
| **Pending** | Gentle: save (`V`), quit, continue (`C`): still gentle (field guide bottom left: "Gentle quest"). A normal quest's guide has no such mark. |
| **Pending** | Field guide (`?`): the shop tip now sits under the terrain lines; under the objective, "Found: nothing yet" at first, then e.g. "Found: Cache, Cairn, Waystone, Key, Crown" as each is found (Key only while carried). Everything inside the frame. |
| **Pending** | Town talk (`T` away from counters): the first talk gives the old line; the next gives a second voice for the same stage (e.g. Eastmere: "Eastmere fisher: the king's road runs west..."); they alternate. Valehaven likewise, in its own colors. |
| **Pending** | Aldren with the First King's crown, before the key: "The First King's crown, out of the barrow! Thou art bold." / "Yet the Wyrm Key lies lost in the Sunken Shrine...". With the lair open: "The way is open..." / "Wear the First King's crown into the lair, and let the dragon see it." Without the crown: as before. |

## Quest And Locations

| Status | Test |
|--------|------|
| **Passed** | Receive the Wyrm Key quest from King Aldren. |
| **Passed** | Defeat the Wyrm Warden, receive the key, and return to Aldren to open the lair. |
| **Pending** | Enter and leave Eastmere, Valehaven, the castle, Sunken Shrine, and dragon dungeon. |
| **Pending** | From the new-game start, the road visibly leads to the castle bridge and on to Eastmere without cross-country wandering. *(Map redrawn in Next Plan step 2; see that section.)* |
| **Pending** | From Valehaven or the waystone, the road south fades into a causeway across the marsh toward the reed ford and the Sunken Shrine. |
| **Pending** | Defeat the dragon, see the return-to-Aldren objective, and trigger the ending at the castle. |
| **Pending** | Verify chest rewards can grant gold, provisions, healing, lore XP, poison cure/full heal, a stored potion, and an equipment upgrade, each with a reward cue. |
| **Pending** | Verify shop purchases, healing, provisions, and equipment upgrades still work after receiving chest rewards. |
| **Pending** | While the shop menu remains open, gold, food, equipment, HP, poison, and potion changes update on the right-side panel after each purchase. |
| **Pending** | Buy healing potions from Eastmere and Valehaven; confirm Valehaven is cheaper, gold decreases, potion count rises, and the side panel redraws cleanly. |
| **Pending** | Try buying a potion with a full pouch and with insufficient gold; confirm the shop shows the proper refusal and does not change gold or potion count. |
| **Pending** | Press an invalid key in the shop menu; confirm it plays the blocked cue, shows `Choose 1-5, or X to leave.`, and keeps the menu open. |
| **Passed** | Leave a shop with `X`; confirm it plays the door cue, restores the map and panel, and shows the farewell message. |
| **Pending** | Shop purchases play a reward cue, while unaffordable, full-pouch, and max-equipment refusals play the blocked cue without making the menu feel sluggish. |
| **Pending** | Pressing `P` with a stored potion heals up to 20 HP, cures poison, decrements the potion count, and consumes a monster/status turn. |
| **Pending** | Pressing `P` with no potion, or while fully healthy and unpoisoned, plays the blocked cue, shows a message, and does not consume a turn. |
| **Passed** | Shop panel shows current weapon and armor names plus their actual trait text after every purchase. |
| **Pending** | Pressing `T` away from shop counters in Eastmere and Valehaven plays a soft talk cue and shows town-specific rumor text for each quest state. |
| **Pending** | Castle and town non-shop interaction messages play appropriate talk/refusal cues, read naturally, and fit the message log. |
| **Passed** | Eastmere uses its dense coastal map and displays `Eastmere` in the panel. |
| **Passed** | Valehaven uses its open canal map and displays `Valehaven` in the panel. |
| **Passed** | Eastmere and Valehaven use visibly distinct palettes while keeping floor, wall, water, shop counter, exit, and player contrast clear. |
| **Passed** | Eastmere sells cheaper equipment; Valehaven sells cheaper healing, more provisions, and cheaper potions. |

## Regions And Encounters

| Status | Test |
|--------|------|
| **Passed** | `Where` shows `Northreach` in rows 0-20, `Wyrmhold Vale` in rows 21-43, and `Sunken March` in rows 44-63. |
| **Passed** | Crossing rows 20/21 and 43/44 updates the displayed region without visual corruption. |
| **Pending** | Northreach favors orcs and skeletons; Wyrmhold Vale is mixed; Sunken March favors snakes, thieves, and trolls. |
| **Pending** | After Aldren opens the dragon's lair, newly spawned overworld groups feel noticeably tougher. |
| **Passed** | Entering and leaving an interior restores surviving overworld monsters at the same coordinates, with their previous health and behavior state. |
| **Pending** | Returning from an interior only adds reinforcements when fewer than three overworld monsters remain. |
| **Pending** | Repeatedly entering and leaving locations does not create a fresh full encounter group each time. |

## Terrain Identity

| Status | Test |
|--------|------|
| **Passed** | Roads and bridges display `Road: saves ration` and do not consume the normal travel ration. |
| **Passed** | Forests display `Forest cover`; monsters more than five cells away stop pursuing until the player leaves cover or comes closer. |
| **Passed** | Hills display `High ground +2` and add exactly two damage to player attacks. |
| **Pending** | Marshes display `Marsh: costly`, consume two base rations, and can poison the player. |
| **Pending** | Leather reduces marsh poison frequency; plate adds its extra ration cost on every terrain. |
| **Pending** | Poison status overrides terrain text, shows the remaining poison count, and returns to terrain/healthy text when cured or expired. |
| **Pending** | At 10 HP or fewer, the status panel shows `HP low`; above that, normal food/terrain/healthy text returns. |
| **Pending** | At 25 provisions or fewer, the status panel shows `Food low`; above that, normal terrain/healthy text returns. |
| **Pending** | Poison, `HP low`, and `Food low` status warnings use a visibly stronger warning color than normal terrain and healthy text. |

## Handcrafted Discoveries

| Status | Test |
|--------|------|
| **Pending** | Reaching the hunter's cache deep in the Northwood at `(18,4)` awards 40 gold and 75 provisions once. |
| **Pending** | Reaching the hilltop cairn in the western hill country at `(13,25)` grants five maximum health, fully heals, and cures poison once. |
| **Pending** | Reaching the waystone on the road south of Valehaven at `(24,38)` displays its route clue once; pressing `T` there plays the talk cue and displays it again. |
| **Pending** | Pressing `T` at the reed ford endpoints `(19,56)` (shrine island) and `(22,56)` (end of the causeway) plays the ford cue, crosses to the other side, costs 6 HP and up to 20 provisions, and consumes a turn. |
| **Pending** | The reed ford refuses crossing at 6 HP or less and refuses if a monster occupies the destination. |
| **Pending** | Discovery rewards persist after entering and leaving interiors and do not trigger a second time. |
| **Pending** | Discovery and chest reward messages/sounds are noticeable without disrupting the turn loop. |

## Combat And Monster Identity

| Status | Test |
|--------|------|
| **Pending** | Snake surges, can poison, and leather armor sometimes resists venom. |
| **Pending** | Skeleton guards until approached and wakes with its own cue; thief steals with its own cue then flees; troll moves slowly and regenerates with its own cue. |
| **Pending** | `G` guard plays its brace cue, consumes a turn, guarded melee impacts use their own cue, and guard reduces melee damage without blocking theft, poison, or dragon breath. |
| **Pending** | Dagger critical hits, sword reliability, and axe damage variance are perceptibly distinct. |
| **Pending** | Plate armor consumes an extra provision per successful step. |
| **Pending** | Dragon breath warning lane renders clearly, can be dodged, deals damage, and clears correctly. |

## Presentation And Regression

| Status | Test |
|--------|------|
| **Pending** | Press `?` from the overworld and every interior; the field guide opens with a soft cue, does not consume a turn, and closes on the next key. |
| **Pending** | The field guide border, controls, terrain hints, status-warning note, shop/supply note, current objective, and return-to-map prompt fit cleanly with no stale characters. |
| **Passed** | Field guide shows `Version 0.9-dev` near the bottom without crowding the return prompt. |
| **Passed** | Closing the field guide fully restores the viewport, panel, monsters, breath warning, and message log. |
| **Passed** | Player, monsters, terrain, landmarks, and breath glyphs render in the correct order and orientation. |
| **Passed** | Title screen shows `Version 0.9-dev` under the summons line without stale characters or layout crowding. |
| **Passed** | Water and town canal texture remains calm during movement while still avoiding an obvious repeated grid. |
| **Passed** | Bridge, floor, door, road, and mountain-variant art still reads clearly after duplicate-pattern cleanup. |
| **Passed** | Panel values, region names, objective text, status text, messages, and shop text fit without stale characters. |
| **Pending** | Side panel displays the `Potions:` count cleanly as it changes. |
| **Passed** | Attack, hurt, guard, guarded impact, talk, field guide, skeleton wake, thief steal, troll regeneration, critical, poison, door, treasure, quest, victory, and defeat sounds are distinct and not excessively slow. |
| **Pending** | Victory screen shows the Champion line, closing narrative, DOS/65/6502PC credits, and prompt without stale characters. |
| **Passed** | Defeat screen shows the wound/starvation cause, closing narrative, and prompt without stale characters. |
| **Passed** | Death by wounds and starvation both show the correct defeat cause line. |
| **Pending** | Complete a new-game-to-victory playthrough without a dead end or crash. |

## Balance Notes

Record playthrough observations here before changing values.

| Date | Build | Area/System | Observation | Follow-up |
|------|-------|-------------|-------------|-----------|
| | | | | |

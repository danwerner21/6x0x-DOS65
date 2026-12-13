# Swarmfall

An original space shooter for the 6502PC running DOS/65 with the ISA video and
sound cards. Your gunship holds the bottom of the screen while a swarm of space
bugs hangs in formation above it over a field of falling stars. The bugs peel
off and dive at you, and the hornets drop stingers as they come.

## Playing

Run `SWARMFAL` from DOS/65. The title plays its theme and cycles through three
pages: an intro (the logo, the story and the points for each bug), a demo in
which the computer flies the gunship against a swarm, and the high score table.
Press space or fire on any of them to start; ESC returns to DOS/65.

The table keeps the five best scores with initials, in `SWARMFAL.HI` on the
current drive (written after each new entry; if the disk refuses, the table
still lasts until you quit). When a game ends with a score good enough for it,
type your initials (Backspace or Left takes one back) and press Enter or
space. With a joystick, push up or down to pick each letter and press fire to
move on.

| Control | Keyboard | Joystick |
|---|---|---|
| Move | Hold Left / Right arrow (or A / D) | Left / right |
| Stop | Let go (or Down arrow / S) | Let go of the stick |
| Fire | Space | Fire 1 |
| Shield | Up arrow (or W) | Fire 2, or up |
| Pause | P | |
| Quit | ESC | |

The keyboard reports only key presses and their autorepeat, not when a key is
let go. Each press or repeat moves the ship for a moment (`KB_HOLD` frames in
`game.asm`), so holding a key moves it and letting go stops it. When you first
hold a key the ship nudges, pauses for the keyboard's repeat delay, then moves
steadily. A joystick steers directly.

You have one shot on screen at a time. The shield protects you for 1.5 seconds
and destroys any bug that flies into it, but you cannot fire while it is up,
and it takes 5 seconds to recharge. Row 21 shows whether it is ready.

| Bug | In formation | Diving |
|---|---|---|
| Mite | 30 | 60 |
| Hornet | 50 | 100 |
| Queen | 150 | 400 |

Mites home straight in on the ship. Hornets leave in pairs and weave from side
to side. Queens are armoured: the first hit cracks the shell and the second
destroys her. They dive slowly and bring two mites along as escorts. A bug shot
while it is flying in or diving scores the higher value.

The waves come in a cycle of four:

| Wave | Formation | Entry |
|---|---|---|
| The Swarm | Hornets on top, two rows of mites | Drops straight into place |
| Hornet Storm | Two rows of hornets, one of mites; attacks come sooner and one more bug can be out at once | Streams in from both top corners in looping arcs |
| Queen's Guard | Four queens flanked by hornets, two rows of mites | Streams in from both top corners in looping arcs |
| The Hive | A great hive with six guards hanging below it | Slides down from the top, then sinks slowly toward the ship |

The Hive is the boss wave. Shoot a tunnel up through it to the glowing core in
the middle: one shot into the core destroys the whole hive.

| Hive cell | Shots | Points |
|---|---|---|
| Comb (yellow and orange) | 1, and it grows back | 10 |
| Armour (violet, along the bottom rim) | 2: the first cracks it | 30 |
| Hull (grey plating) | Cannot be broken | |
| Core (pulsing red and white) | 1: the hive is destroyed | 2000 |

The guards dive like any swarm. When all six are down, new ones come out of the
hive a few seconds later. The hive also drops stingers of its own, often from
right above the ship.

Each wave is faster, the bugs attack more often,
and the last few bugs attack twice as often. You start with 3 ships and get one
extra at 10,000 points, then another every 20,000 (up to 7 ships in all).
From the second hive on, its comb grows back faster.

## Building

On the build machine, run `make` in this folder. It uses ca65, ld65, srec_cat
and cpmcp, the same chain as Bit Sweeper and Wyrmhold, and copies `SWARMFAL.COM`
into `bin/6502PC/DOS65_6502PC.IMG`. It also copies `SWARMFAL.COM` to `bin/6502PC`. `make pretty` reformats the source with pretty6502.

The art lives in `art/` as plain text:

| File | Contents |
|---|---|
| `palette.txt` | The 16 custom colours and the star twinkle ramp |
| `sprites.txt` | The 16×16 sprites |
| `hive.txt` | The boss hive: 32×8 cells of comb, armour, hull and core |

`tools/shapes.py` draws the explosion, debris and shield sprites into
`sprites.txt`, and makes the cracked queen sprites from the whole ones. `tools/pack.py` checks the art, scatters the starfield and writes
`data.inc`. It also builds the intro lettering: the logo from 5×7 block letters
(two letter rows per tile) and a small 3×5 tile font for the intro text.
`data.inc` is committed, so a plain `make` does not need Python;
`make data` regenerates it after an art change. To see a game scene and the
sprite sheet, run `python3 tools/pack.py --png preview.png`; it also writes
`preview_intro.png`, the intro page as `title.asm` lays it out, and
`preview_hive.png`, the hive with its guards. The hive's cell pictures (8×8,
two tiles each) and colours are in `pack.py` (`HIVE_ART`, `HIVE_CELLS`).

## How it works

| Area | Details |
|---|---|
| Video | Multicolor 80 + Mixed. The 80×20 tile map holds a starfield that the card's vertical scroll moves down one step every other frame, so the stars fall with no redrawing. Palette entries 1–3 belong to the stars and step through a twinkle ramp. Text rows 20–23 hold the score and messages. |
| Sprites | All 32 are used: 6 explosion shards, 2 bursts, the shield, the ship, its shot, 3 stingers and 18 bugs. An explosion fades from white to red by changing the sprite's colour offset. |
| Movement | Everything that moves has a 16-bit position with a fraction byte and a signed 8.8 velocity. Peeling bugs climb and curve out under a steady pull, then dive; mites and queens steer toward the ship and hornets toward a point that swaps sides. Looping entries follow a heading (32 directions, from a sine table) that turns every 4 frames. |
| Sound | Channel A plays effects, channel B the swarm's pulse (faster as bugs fall) and channel C explosions: noise that deepens as it fades, with a falling tone added for the ship. A tune takes channels B and C while it plays (bass and melody). |
| The Hive | The hive is drawn into the tile map one row at a time and brought down by the same vertical scroll as the stars. The map is exactly as tall as the screen, so a row is only drawn when it lines up with the top edge (it would show at the bottom otherwise). A shot's tip is turned into a cell by its distance below the hive's top and its x. |
| Timing | Busy-wait frames kept at 60 Hz against the RTC seconds tick, as in Bit Sweeper. |

| File | Contents |
|---|---|
| `swarmfall.asm` | Entry point and variables |
| `defines.asm` | Constants, zero page and macros |
| `video.asm` | Card set-up, starfield, sprite table, palette effects, text rows |
| `sound.asm` | PSG driver: effects, pulse, explosions |
| `objects.asm` | Formation, dives, stingers, explosions, collisions |
| `game.asm` | Game flow, ship, input, scoring, pacing |
| `title.asm` | Title loop, intro page, the attract demo and its pilot (each wave type in turn, not the hive), tile text |
| `scores.asm` | High score table: SWARMFAL.HI, the score page, initials entry |
| `music.asm` | Two-voice tunes: title theme, launch fanfare, game over |
| `hive.asm` | The boss wave: the hive's entry, cells, guards, stingers and break-up |
| `data.inc` | Generated art data |

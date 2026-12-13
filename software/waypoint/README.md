# Waypoint

An original lander game for the 6502PC running DOS/65 with the ISA video and
sound cards. You fly a cargo lander that carries supplies between the pads
of a route across a frontier moon, about three screens wide. Five deliveries
clear a moon and take you on to the next of three, each with its own ground,
colours, gravity and hazards. Tilt it and
work the throttle against gravity with the fuel you have, then set it down
upright and slowly, with both feet on the pad under the green beacon.

## Playing

Run `WAYPOINT` from DOS/65. The title cycles through three pages to a tune:
the first moon with the WAYPOINT logo and what to do, a demo in which the
autopilot flies a delivery, and the five best scores. Press space or fire on
any of them to fly; ESC returns to DOS/65. A score that makes the table is
entered with three initials (type them, or joystick up / down and fire) and
kept in `WAYPOINT.HI`.

Each job names its cargo and the pad it goes to ("CARRY SEEDS TO MINE"); the
pad's name also shows at the right of the top instrument row. The view
scrolls to follow the lander. When the target pad is off screen, a blinking
green arrow at that edge of the screen points the way, at the pad's height.
While the lander flies above the top of the screen, a white mark at the top
shows where it is.

| Moon | Pads | Pull | Wind | Meteor showers | Drones |
|---|---|---|---|---|---|
| TALLOW (grey) | 5 | normal | none | every 50 s | 1 |
| CINDER (rust) | 4, far apart | lighter | gusts up to 5 | every 40 s | 1 |
| RIME (ice) | 5, narrow | heavy | gusts up to 9 | every 32 s | 2 |

The bottom row shows the moon, the job (1 OF 5) and the wind: an arrow the way
it blows and its strength. Gusts change every couple of seconds and push the
lander sideways while it flies. Survey drones fly back and forth over parts of
the route; touching one is a crash. Before a meteor shower a warning sounds:
for the next eight seconds rocks fall at a slant around you, and a hit in
flight is a crash. A lander standing on a pad is safe, so that is the place
to be. Clearing a moon is worth 1000 and a spare lander (up to 6 spares).
After the third moon you go round again, with the showers coming 5 seconds
sooner each time (never closer than 15 s).

| Control | Keyboard | Joystick |
|---|---|---|
| Tilt | Left / Right arrow (or A / D), one step a press; hold to keep turning | Left / right |
| Throttle | Up / Down arrow (or W / S) one step; 0-8 set it directly to 0, 2 .. 16 | Up / down |
| Cut the engine | Space | Fire |
| Pause | P | |
| Quit | ESC | |

The keyboard reports key presses and their autorepeat, not when a key is let
go, so the engine has a throttle that stays where you put it (0 to 16) rather
than a key to hold. On the first moon the lander sinks slowly at 4 and climbs
slowly at 5 (lighter CINDER hovers at 4, heavy RIME needs 6); 16 is three and
a half times the first moon's pull. Tilt goes 22.5 degrees a step, up to 90 each way, and the engine pushes
along the lander's axis. You can't tilt while standing on a pad.

A landing holds if the lander is upright (one tilt step off is
forgiven; it settles straight), both feet are on a pad, it comes
down no faster than the green limit on the VERT readout and drifts no faster
than the green limit on ACROSS. Anything else that touches the ground is a
crash. Fuel burns with the throttle setting (a full tank lasts
about 45 seconds of hovering); when it runs out the engine stops.

| Delivery | Points |
|---|---|
| Feather landing (very soft) | 300 |
| Good landing | 200 |
| Firm landing (within the limit) | 100 |
| Dead centre on the pad (extra) | 100 |
| Time bonus (extra) | what TIME still shows |

TIME starts at 200 plus 100 for each pad between here and the target, and
drops 5 every half second while you fly. A delivery fills the tanks and
brings the next job, from that pad. Landing on any other pad is a fuel stop:
the tanks are filled, and a lost lander comes back on the last pad it stood
on. You have 3 landers.

## Building

On the build machine, run `make` in this folder. It uses ca65, ld65, srec_cat
and cpmcp, the same chain as Swarmfall, and copies `WAYPOINT.COM` into
`bin/6502PC/DOS65_6502PC.IMG`. It also copies `WAYPOINT.COM` to `bin/6502PC`. `make pretty` reformats the source with pretty6502.

| File | Contents |
|---|---|
| `art/palette.txt` | The 16 custom colours and the star twinkle ramp |
| `art/lander.txt` | The lander, its flames and the beacon, drawn upright |
| `art/moon1.txt` .. `moon3.txt` | One per moon: name, gravity, wind, shower gap, rock colours, drones, then the route's points and named pads, 1024 steps across |
| `art/sprites.txt` | Made by `tools/shapes.py` |

`tools/shapes.py` rotates the lander and flames to 22.5, 45, 67.5 and 90
degrees (the game mirrors them for the other side) and draws the explosion and
debris. `tools/pack.py` makes the ground's tiles from the terrain heights
(when there are more than the 128 tile slots, it merges the least used into
the ones that look most like them, and says how many pixels that cost),
scatters stars, works out the lander's bottom edge at each tilt for the
collision test, and writes `data.inc`. `data.inc` is committed, so a plain
`make` does not need Python; `make data` rebuilds it after an art change.
`python3 tools/pack.py --png preview.png` draws the moon, the lander on its pad
and the sprite sheet.

## How it works

| Area | Details |
|---|---|
| Video | Multicolor 80 + Mixed. Each tile column of the ground is a small record: its first surface tile and up to 4 surface glyphs; above is space (now and then a star), below is rock that darkens with depth. Text rows 20-23 hold the instruments. |
| Title | The tile glyphs all belong to the moon, so the logo is eight double-size sprites (one a letter, made by `tools/shapes.py`) and the score pages switch the card to plain 80-column text. The demo's autopilot sets tilt and throttle each frame: it climbs to a cruising height, tilts toward the speed it wants (more the farther the pad), and over the pad comes straight down slowly. |
| Memory | The current moon's working copy (`moon_work`) sits on top of the sprite patterns, which are only needed once, when they are loaded into the card. |
| Moons | Each moon is packed into a block of the same shape (ground heights, column records, pads, gravity, wind, colours, drones). `load_moon` blacks out the tiles, copies the block to `moon_work` (where all the code looks), loads that moon's 128 ground glyphs and its rock colours. |
| Scrolling | The world is 256 tile columns; the card's map is 80, world column w in map column w mod 80. The screen's left tile column is hidden (register `$14`), so whenever the camera sits on a tile boundary one map column is out of sight and is loaded with the next world column. The camera stops on each boundary for that, so it moves up to 4 steps (one column) a frame. Scroll and sprites are written together under the sprite hold. |
| Flight | Position: 16-bit steps plus a fraction. Velocity: three bytes (whole, 1/256, 1/65536 of a step a frame). Gravity adds 2/256 a frame each frame on the first moon; each throttle step adds 112/65536 along the lander's axis. |
| Collision | For each of the sprite's 16 columns, its lowest pixel at this tilt against the ground's height there. |
| Sound | Channel A effects, channel C the engine (noise rising with the throttle) and the crash. |
| Timing | Busy-wait frames kept at 60 Hz against the RTC seconds tick, as in Swarmfall. |

| File | Contents |
|---|---|
| `waypoint.asm` | Entry point and variables |
| `defines.asm` | Constants, zero page and macros |
| `video.asm` | Card set-up, drawing the ground, sprites, palette, instruments |
| `sound.asm` | PSG driver: effects, engine, crash |
| `game.asm` | Game flow, moons, flight, touchdown and crashes, input, scoring, pacing |
| `hazards.asm` | Wind, survey drones, meteor showers |
| `title.asm` | The title's pages, the logo, the demo's autopilot |
| `music.asm` | Two-voice tunes (Swarmfall's player): lift-off, title, game over |
| `scores.asm` | The high score table, its file and initials entry (Swarmfall's) |
| `data.inc` | Generated art data |

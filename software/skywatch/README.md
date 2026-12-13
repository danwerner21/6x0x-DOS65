# Skywatch

An original air-defence game for the 6502PC under DOS/65, with the ISA
video and sound cards.

It is night over a valley. One gun battery stands on a mound in the middle,
with four towns on the valley floor. Raiders come over in waves. Move the
aim marker to where you want a shell to burst, and the gun sets its own
elevation and fuse to burst there. Each shell arcs up under gravity and
bursts into flak where its fuse runs out. Flak
destroys any raider, bomb or warhead close to it. A bomb or warhead that
reaches a town damages it, and a third hit ruins it. When every town is
ruined, the game is over.

## Controls

| Key | Joystick | Action |
|---|---|---|
| Arrows (W / A / S / D) | stick | Move the aim marker. A tap moves it a little; held, it speeds up within a second to six steps a frame. |
| Space or Enter | button 1 | Fire. Up to four shells can be in the air at once. |
| R | button 2 | Reload the magazine before it is empty. |
| P | | Pause, and P again to go on. |
| Esc | | Quit the game; on the title, return to DOS/65. |

## The title

The title cycles through three pages, with the title tune playing:

1. **The intro**: the valley, the SKYWATCH logo bobbing across the sky, and
   the gun firing at a wandering aim marker by itself.
2. **A demo**: a real game from wave 3, played silently by an autopilot.
   It leads its target by the fuse time.
3. **The high scores**: the top five, with initials.

Space, any arrow, or a joystick button starts a game from any page.
Esc returns to DOS/65.

## High scores

The top five scores are kept in `SKYWATCH.HI` on the current drive. If the
file is missing or damaged, a built-in table is used. A score that makes
the table is entered after the game: type up to three initials and press
Enter or Space (Backspace takes one back). With a joystick, up and down
pick the letter and the button moves on.

## Music

Four short original tunes on channels B and C: one as a game starts (and
for a new high score), the title's loop, one at dawn, and one when the
valley falls. While a tune plays, the drone's hum waits. An explosion cuts
a tune short, except the game-over tune.

## The raiders

- **Bombers** cross the sky at one of five heights. Each one picks a town
  that is still standing and drops its bomb so that it falls onto that
  town.
- **Drones** (from wave 2) cross faster. When a drone is as far from the
  gun sideways as it is above it, it dives straight at the gun at 45°, with
  a rising whine. If it gets there, the gun is out of action for four
  seconds.
- **Warheads** (from wave 3) fall from above the top of the screen onto a
  town, with a falling whistle. They are small, so the flak has to burst
  close to them.

## Waves and nights

- Wave *n* brings 3 + *n* bombers (up to 15), *n* − 1 drones (up to 8)
  and, from wave 3, 2(*n* − 2) warheads (up to 10). At most 2 + *n*/2
  bombers and drones (never more than five) are in the sky at once, and
  two warheads. Raiders fly faster in later waves.
- A wave is beaten when the last raider is gone and every bomb has fallen.
  Each town still standing scores 200.
- Four waves make a night. The sky lightens a little after each wave. At
  dawn, after the fourth, each town standing scores 500 and each damaged
  town is mended by one hit. Then the next night begins, dark again.

## The magazine

The gun holds 12 rounds. When it is empty it reloads by itself, one round
at a time, which takes about two and a half seconds. Press R to top it up
early. The gun cannot fire until the reload is finished.

## Scoring

- Shooting down a bomber or a bomb scores 100, a warhead 200 and a drone
  300.
- Each town standing scores 200 at the end of a wave, and 500 at dawn.

## The instruments

- Row 20: the score, the barrel's elevation, the fuse gauge and the wave.
- Row 21: the towns, the raiders still to come or in the sky, the
  magazine, and the gun's state (RELOADING, GUN HIT).
- Row 22: messages.
- Row 23: the high score and the keys (in the demo: "- DEMO -").

## Building

`make` assembles `SKYWATCH.COM` with ca65 and ld65, and copies it to the
disk image and to `bin/6502PC`. `make pretty` reformats the source with pretty6502. The art is generated into `data.inc`, which is committed, so
Python is only needed after the art or the tools change (`make data`):

- `tools/shapes.py` turns `art/craft.txt` into `art/sprites.txt`: the
  barrel at nine angles, the shell, the aim marker, the bomber, the bomb,
  five flak stages, the drone (level and diving), the warhead (straight
  and slanting), and the eight letters of the title logo.
- `tools/scene.py` draws the valley into `art/valley.txt`: the ridge, the
  floor, the mound, the stars, and each town as intact, damaged and ruined.
- `tools/pack.py` cuts the valley into 4×8 tiles, adds the dawn sky
  colours, and writes `data.inc`. It also builds the aim table. For each
  4×4 patch of the sky, it flies the game's own shell at every angle and
  fuse, and keeps the pair that bursts nearest. Only a small patch just
  above the gun is out of reach, because of the shortest fuse.
  Use `--png OUT` to render a preview.

## Plan

1. The battery view: the gun with elevation and fuse, shell arcs, flak,
   bombers and bombs, town damage. *(built; tests deferred)*
2. More threats (warheads, diving drones), ammunition and reloading, sound.
   *(built; tests deferred)*
3. A radar map with zones, raid tracks, interceptors and night/dawn was
   built, tried and dropped: two linked screens made the game hard to
   follow. What stayed is the night as a backdrop: four waves a night, the
   sky lightening toward a dawn bonus. *(built, played)*
   Step 3c replaced laying the gun by hand with a directly moved aim
   marker. *(built, played)*
4. Title, music, demo and high scores. *(built, played)*
5. Balance. After playing, the gameplay felt right as it stands, so nothing
   was changed. *(done)*

# Vanguard

An original starship-command game for the 6502PC under DOS/65, using the ISA
video card and the PSG sound card.

You command the patrol cruiser *Vanguard* and hold a frontier of sixteen
sectors against raiders. Two views are on screen at once:

- **The scanner** (left): the whole 1024 × 1024 sector from above, with the
  *Vanguard* in the middle, turned to its heading. Raiders show as red blips,
  their bolts in yellow, your torpedoes in cyan and explosions in orange. The
  sector wraps at its edges.
- **The forward view** (right): what lies ahead, in perspective, behind the
  crosshair. Far stars swing past as you turn and near dust streams by at
  speed.

Press M and the scanner becomes **the frontier map** (see below).

Below the views are the instruments, in the game's own font: score, shield,
hull and energy gauges, the time left in the shift, torpedoes, speed and
heading (degrees). The bottom row shows the high score, your sector, the
raiders in it, your ships and the power setting.
A tap of a turn key turns a few degrees; holding it turns faster and faster.

## The title

The intro shows the VANGUARD logo over both views while the cruiser
circles by the depot. Next comes a demo: the autopilot opens the map, jumps
to B3 and hunts the raiders there. Last is the table of the five best
captains. The pages repeat, with the title march playing throughout. Space,
T or fire launches a game from any page, and Esc returns to DOS/65.

A score that makes the table is entered after the game. Type three
initials, using Backspace or Left to take one back, then press Enter. With a
joystick, up and down pick a letter and fire moves on. The table is saved in
`VANGUARD.HI` on the current drive.

## Controls

| Key | Joystick | Action |
|---|---|---|
| Left / Right (or A / D) | left / right | turn |
| Up / Down (or W / S), 0–4 | up / down | speed |
| Space | fire 1 (hold) | beam: hits what is on the crosshair, costs energy |
| T or Enter | fire 2 | torpedo: flies straight; 10, reloaded at the depot |
| E | | power: balanced / to the shields / to the weapons |
| M | | the frontier map, open / shut |
| J (or Enter on the map) | fire 2 (map open) | jump to the sector under the map's cursor (J with the map shut opens it) |
| arrows (map open) | stick (map open) | move the map's cursor |
| P | | pause |
| Esc | | leave the game (on the title: back to DOS/65) |

What you meet:

- **Talon**: the common raider, with claw wings and a red eye. Three beam hits destroy it.
- **Wedge**: a heavy arrowhead with orange drives. It is slow
  and takes five beam hits, but fires two bolts at once.
- **Shade**: fast and fragile. It is cloaked, with no blip on
  the scanner and only a dim outline ahead, until it closes in to fire.
- **Mines** (in empty sectors): they sit still and blink on the scanner, and go
  off if you pass close. Shoot them for points.
- **Asteroids**: they drift and tumble. Ramming one hurts, and one in the
  line of fire takes the beam meant for what is behind it.

Power (E) shifts energy. **Shields** refill them twice as fast, but the beam
costs more and fires slower. **Weapons** make every beam hit count double
and fire faster, but the shields hardly refill.

Energy recharges slowly by itself and feeds the shields, which start to
recharge only three seconds after the last hit. Hits drain the shields
first; once they are down, the hull takes damage. When the hull fails, the
ship is lost. Clearing every raider in a sector earns a bonus of 500.

## The frontier

The frontier is 4 × 4 sectors, A1 at the top left to D4. There are four
outposts (C2, A3, D3, C4) and the depot (B4), where the *Vanguard* starts.
Raiders gather along the top. Every ten seconds the fleets move a sector
toward the nearest outpost, and any outpost with raiders in its sector loses
health (8 when built). Only your own sector is flown; the rest are counts on
the map.

The map shows each sector's name and its raiders (icon and count). It also
shows an outpost and its health (green, yellow under 5, red under 3,
blinking while under attack), the depot, and where you are. Move the
blinking cursor with the arrows. The message row gives the jump's cost: 40
energy for each sector of distance, counting diagonals as one. Press J to
jump. The screen flashes white and you arrive in the middle of the new
sector, with its outpost or depot ahead. If raiders move into your sector,
they jump in to fight.

At the depot, stop beside it (speed 0 or 1) to dock. The shields, energy and
hull refill, and the torpedoes reload.

A patrol shift lasts three minutes (TIME, top right). When it ends, every
outpost still standing earns 500, the outposts are rebuilt, and a new shift
starts with more raiders, who fire sooner and hit harder. Wedges and Shades
grow commoner with each shift. If the last outpost falls, the frontier is lost and the game
ends, as it does when your last ship is lost.

## Building

`make` assembles with ca65/ld65 and copies `VANGUARD.COM` onto the DOS/65
disk image. The art lives in `art/`. `tools/shapes.py` makes
`art/sprites.txt` from `art/ships.txt`, and `tools/pack.py` makes `data.inc` (the instruments' font comes from `art/hud.txt`, the map's tiles from `art/map.txt`).
`data.inc` is committed, so the build machine does not need Python;
`make data` regenerates it.

| File | Contents |
|---|---|
| `vanguard.asm` | entry, variables |
| `defines.asm` | hardware, constants, zero page, macros |
| `math.asm` | multiply, divide, bearing, perspective projection |
| `video.asm` | card set-up, panels, dots, sprites, palette, instruments |
| `sound.asm` | PSG driver: effects, drive noise, explosions |
| `objects.asm` | raiders, bolts, torpedoes, explosions; the view |
| `game.asm` | front page, play loop, the *Vanguard*, input, pacing |
| `frontier.asm` | sectors, outposts, fleets, jumps, docking, the shift, the map |
| `music.asm` | two-voice tunes: launch, the title march, game over |
| `title.asm` | intro, logo, attract demo and its autopilot |
| `scores.asm` | the high score table, `VANGUARD.HI`, entering initials |

## Plan

1. Flight and combat core with both views (done)
2. More raider kinds (a heavier Wedge, a cloaking Shade), mines and asteroids,
   energy split between shields and weapons (done)
3. The frontier: a 4 × 4 map of sectors, jumps, outposts to defend, a depot
   to dock at for repairs, a patrol shift to survive (done)
4. Title, music, demo, high scores (done)
5. Balance (slower energy, shield recharge delay, deadlier raiders, harder shifts; being tested)

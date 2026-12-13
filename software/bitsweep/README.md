# Bit Sweeper

An original maze game for the 6502PC running DOS/65 with the ISA video and sound
cards. A small repair robot sweeps the data bits off a circuit board while four
computer viruses hunt it. A surge capacitor quarantines the viruses for a few
seconds; while they are blue the robot can catch them and send them back to the
quarantine bay.

## Playing

Run `BITSWEEP` from DOS/65.

The title screen builds the "BIT SWEEPER" logo out of circuit traces and introduces
the cast one at a time. After about 10 seconds the robot plays a round on its own
as a silent demo that scores nothing, and then the title comes round again. Press
Space or fire at any point to play.

| Control | Action |
|---|---|
| Arrow keys, W A S D, or joystick 1 | Steer. The robot keeps going until it hits a wall, so you can press a turn early and it is taken at the next junction. |
| Space, Enter, or fire | Start a game |
| P | Pause or resume |
| ESC | During a game or the demo, back to the title; on the title, back to DOS/65 |

| Item | Points |
|---|---|
| Data bit | 10 |
| Surge capacitor | 50 |
| Viruses caught during one surge | 250, 500, 1000, 2000 |
| Bonus item | Resistor 100 (level 1), diode 300 (level 2), chip 500 (levels 3–4), memory stick 1000 (levels 5–6), gold CPU 2000 (level 7 on) |

A bonus item appears just below the bay after 70 and again after 170 bits on each
board, and stays for 10 seconds. Items you collect show as small icons at the
right of the bottom row, newest on the right, up to seven.

There are four boards, each with its own trace colour: copper for levels 1–2,
silver for 3–4, gold for 5–6 and teal for 7–8. After that the four boards repeat.

You start with 3 robots and get one extra at 10,000 points. The side tunnels wrap
around the board, and viruses slow down inside them.

The four viruses behave differently:

| Virus | When chasing |
|---|---|
| Red | Heads straight for the robot. |
| Lime | Aims 3 cells ahead of the robot. |
| Violet | Works with red to close in from the other side. |
| Orange | Chases from a distance but backs off to its corner when within 6 cells. |

The viruses alternate between short spells in their home corners and longer
spells of chasing. Each level is faster, and the quarantine is shorter.

Near the end of a board the pressure rises. With 40 bits left the hum quickens
and the chasing viruses get slightly faster, and with 15 left both step up again.

## Building

On the build machine, run `make` in this folder. It uses ca65, ld65, srec_cat and
cpmcp, the same chain as Wyrmhold, and copies `BITSWEEP.COM` into
`bin/6502PC/DOS65_6502PC.IMG`. It also copies `BITSWEEP.COM` to `bin/6502PC`. `make pretty` reformats the source with pretty6502.

The art lives in `art/` as plain text:

| File | Contents |
|---|---|
| `palette.txt` | The 16 custom colours |
| `boards.txt` | The boards in play order, with each one's trace colours |
| `maze.txt`, `maze2.txt`, `maze3.txt`, `maze4.txt` | The boards, 40×19 cells each |
| `title.txt` | The title logo, drawn as traces |
| `sprites.txt` | The 16×16 sprites |

`tools/pack.py` checks every board and writes `data.inc`. `data.inc` is committed, so
a plain `make` does not need Python; `make data` regenerates it after an art
change. To render the board and sprite sheet as an image, run
`python3 tools/pack.py --png preview.png`; add `--board N` for another board
(0 is the first) or `--title` for the title screen.

The maze checker requires:

- every open cell can be reached;
- there are no dead ends and no 2×2 open or wall blocks;
- there are exactly 4 surge capacitors;
- the bay door is at cells 19–20 of row 8, with open lanes on row 7 above it
  and row 11 below the bay.

## How it works

| Area | Details |
|---|---|
| Video | Multicolor 80 + Mixed. The board fills tile rows 0–18; each 8×8 cell is two 4×8 tiles, so a cell's video offset is twice its maze index. Row 19 shows spare robots and text rows 20–23 hold the score and messages. Wall traces are generated from each wall cell's neighbours (glyphs $80 and up). |
| Sprites | One for the robot. Each virus is a one-colour body sprite (the colour offset picks red, lime, violet, orange, quarantine blue or flash white) with a face sprite in front. |
| Movement | Positions are in pixels. Speeds are in 1/64 pixel per frame. Turns are decided only when an actor is exactly on a cell. |
| Timing | The 6502PC has no frame interrupt. Each frame ends with a busy wait, and the wait length is adjusted against the RTC seconds tick until 60 frames fit in a second (`game.asm`, `pace`). |
| Sound | Channel A plays effects and B the background hum; songs use B and C together. All are original: the start jingle, the looping title tune, the board-clear fanfare and the game-over phrase. Everything is ticked once a frame. |

| File | Contents |
|---|---|
| `bitsweep.asm` | Entry point and variables |
| `defines.asm` | Constants, zero page, macros |
| `video.asm` | Card set-up, board drawing, sprite table, text rows |
| `sound.asm` | PSG driver, effects, hum, jingle |
| `actors.asm` | Grid movement, robot, virus state machine and targeting, collisions |
| `game.asm` | Game flow, timers, scoring, input, frame pacing |
| `title.asm` | Title sequence, attract demo and the demo robot's steering |

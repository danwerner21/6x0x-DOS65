# Bit Sweeper hardware tests

This is the running checklist for the real 6502PC.

| Status | Meaning |
|---|---|
| **Passed** | Verified on hardware |
| **Pending** | Not yet tried |
| **Failed** | Add a short note |

## Step 1: playable core (built 2026-12-12)

The user reported on 2026-12-12 that it looks and plays well, the speeds are about right, and the music and sound are good. The rows still marked Pending were not confirmed one by one.

| Status | Test |
|---|---|
| **Passed** | `make` builds with no errors (2026-12-12). The program ends at `$32EB`, so `prog_end` is `$32EC`. |
| **Passed** | The title shows the copper-trace board, the robot below the bay, the four viruses at the bay, the score line, and the help line. |
| **Passed** | Space or fire starts a game. "READY!" shows and the start jingle plays once. |
| **Pending** | Arrow keys, WASD and the joystick all steer. A turn pressed early is taken at the next junction. |
| **Passed** | Bits vanish when collected, the score rises by 10, and the chirp alternates between two pitches. |
| **Passed** | Game speed feels steady. The robot crosses the full width of the board in about 5 seconds on level 1. |
| **Passed** | Capacitors blink. Collecting one turns the viruses blue, they reverse, and they flash white near the end. |
| **Passed** | Catching a blue virus pauses briefly, shows 250 / 500 / 1000 / 2000, and its eyes go back to the bay and come out again. |
| **Passed** | A normal virus catches the robot: freeze, short-circuit animation, one spare icon fewer. |
| **Pending** | Viruses leave the bay one after another, at roughly 0, 1, 7 and 12 seconds into level 1. |
| **Pending** | Tunnels wrap left/right, and viruses are slower inside them. |
| **Passed** | Clearing the board flashes the traces, and the next level is faster. |
| **Pending** | P pauses and resumes. ESC goes to the title, and ESC on the title returns to DOS/65 with a normal text screen and font. |
| **Pending** | The high score is kept between games in the same run. |

## Step 3: title screen and attract demo (built 2026-12-12)

The user reported on 2026-12-12 that the title and demo work well.

| Status | Test |
|---|---|
| **Passed** | `make` builds (2026-12-12, after a fix to the `cast_x` byte range). The program ends at `$39BE`. |
| **Pending** | The title draws the board left to right with a tick every few columns. "BIT SWEEPER" reads clearly as copper traces. |
| **Pending** | The viruses appear one at a time with coloured names (HUNTER, AMBUSHER, PINCER, DRIFTER), then the robot appears with YOU. |
| **Pending** | The robot walks on the spot, the virus faces look about, and the copper glows while "PRESS SPACE OR FIRE TO START" shows. |
| **Pending** | Space or fire at any moment in the title or demo starts a game with the normal board, normal colours and the jingle. |
| **Pending** | After about 10 seconds the demo starts: the real board, the robot steering itself, mostly toward bits and away from viruses. It is silent, and the score and high score do not change. |
| **Pending** | The demo ends when the robot is caught, the board is clear, or after about 25 seconds, and then the title wipes in again. |
| **Pending** | ESC during the demo goes to the title, and ESC on the title quits to DOS/65 cleanly. |

## Step 2: music (built 2026-12-12)

The user reported on 2026-12-12 that it sounds great.

| Status | Test |
|---|---|
| **Passed** | `make` builds (2026-12-12). The program ends at `$3B19`. |
| **Passed** | The title plays the looping tune "Clock Cycle" from the start of the wipe, softer than the game sounds. It loops without a gap or a stuck note. |
| **Passed** | The demo is silent, and the title tune starts again when the title comes back. |
| **Passed** | Starting a game stops the title tune, and the start jingle plays as before. Its last note fades instead of jumping to a strange buzz (volume fix). |
| **Passed** | Clearing a board plays a rising fanfare during the four flashes, and the next level starts after it finishes. |
| **Passed** | Game over plays a short falling phrase under "GAME OVER". |
| **Passed** | ESC from the title quits with the sound off. |

## Step 1: bonus items (built 2026-12-12)

The user reported on 2026-12-12 that the bonus items work well.

| Status | Test |
|---|---|
| **Passed** | `make` builds (2026-12-12). The program ends at `$409C`. |
| **Passed** | After 70 bits a resistor appears just below the bay; it appears again after 170 bits. If not collected, it disappears after about 10 seconds. |
| **Passed** | Driving over it plays a chime, shows "100" there for about 1.5 seconds, adds 100 to the score, and adds a resistor icon at the right of row 19. |
| **Passed** | Later levels give the diode (300), chip (500), memory stick (1000) and gold CPU (2000), each with the matching score. |
| **Passed** | The item disappears when the robot is lost or the board is cleared, and never shows on the title. |
| **Passed** | The icon row keeps the 7 newest, oldest on the left, and starts empty in a new game. |
| **Passed** | The demo robot can collect an item silently, with no score and no icon. |

## Step 4: more boards (built 2026-12-12)

The user reported on 2026-12-12 that the new boards work well.

| Status | Test |
|---|---|
| **Passed** | `make` builds (2026-12-12). The program ends at `$4A18` (three more boards of 760 bytes each). |
| **Passed** | Levels 1-2 use the first board in copper, as before. |
| **Passed** | Level 3 starts on a new board with silver traces. Level 5 brings a gold board and level 7 a teal one. Level 9 goes back to the copper board. |
| **Passed** | The traces flash white when a board is cleared, then the next board appears in its own colour. |
| **Passed** | On every board the 4 capacitors blink, the tunnels wrap, and the viruses leave and re-enter the bay normally. |
| **Passed** | The bonus item appears after 70 and 170 bits on each board, and clearing every bit ends the level. |
| **Passed** | After a game over on a later board, the title screen is copper again and the demo plays on the first board. |

## Step 5: end-of-board rush (built 2026-12-12)

The user reported on 2026-12-12 that the end-of-board rush works well.

| Status | Test |
|---|---|
| **Passed** | `make` builds (2026-12-12). The program ends at `$4A54`. |
| **Passed** | With 40 bits left, the background hum glides faster and slightly higher. With 15 left, it is faster again. |
| **Passed** | At the same points the chasing viruses are a little quicker. The change should be noticeable without making the last bits unfair. |
| **Passed** | A surge still switches to the quarantine hum and the slow blue viruses. After it ends, the rush hum returns. |
| **Passed** | The next board, or a new game, starts with the normal hum and normal virus speed. |


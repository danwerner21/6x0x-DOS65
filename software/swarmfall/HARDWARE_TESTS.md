# Swarmfall hardware tests

Results from the 6502PC. "Not tried" means the build is waiting to be run.

## Step 1: core game (built 2026-12-12)

The user reported on 2026-12-12 that the graphics and sound look good, but the keyboard
controls did not work. Step 1b below changes them.

| Status | Test |
|---|---|
| **Passed** | `make` builds with no errors. |
| **Passed** | `SWARMFAL` starts on the title: stars fall slowly down the screen and twinkle, and the swarm flies in from the top and settles into 3 rows that sway and breathe. Score and high score show in row 20. |
| **Passed** | ESC on the title returns to DOS/65 with the normal text screen and cursor. |
| **Passed** | Space or joystick fire starts a game. "READY" shows with a rising chirp, and the low two-note pulse of the swarm starts. |
| **Passed** | The ship moves left and right with the arrows (tap to start, down to stop) and with a joystick, and stops at both screen edges. |
| **Passed** | Space fires one shot at a time with a zap. A hit bug bursts into a white-yellow-red explosion with three bits of debris flying off, and an explosion sound plays. The score goes up. |
| **Passed** | Bugs peel off with a whistle, arcing up and out, then dive. Mites home in; hornets go in pairs and weave. Diving bugs drop red stingers, leave through the bottom, come back in at the top and return to their places. |
| **Passed** | A stinger or a diving bug that reaches the ship destroys it: a large explosion, a screen flash, a deep rumble, and the stars stop for a moment. After the attack is over, the next ship arrives. |
| **Passed** | Up arrow (or fire 2) raises the dome shield for 1.5 seconds. Stingers bounce off it with a click, and a bug that flies into it is destroyed. Row 21 shows ACTIVE, then CHARGE for 5 seconds, then READY. |
| **Passed** | Clearing all 18 bugs shows "WAVE CLEARED", then the next wave flies in, faster, and the wave number goes up. |
| **Passed** | At 10,000 points an extra ship is added with a chime. Losing the last ship shows "GAME OVER", and the title returns with the high score kept. |
| **Passed** | P pauses and resumes; ESC during a game returns to the title. |

## Step 1b: keyboard by autorepeat, intro page (built 2026-12-12)

| Status | Test |
|---|---|
| **Passed** | `make` builds with no errors (2026-12-12; the first try failed until `data.inc` was included before the code). The program ends at `$3204`. |
| **Passed** | The title opens on the intro page. The stars stand still and twinkle, and the SWARMFALL logo is drawn in from left to right, then its colours ripple through white, yellow, orange and red. |
| **Passed** | Under the logo are two story lines, a flapping mite and a hornet with their points, and the gunship with two lines about the shot and shield. Rows 22-23 show "PRESS SPACE OR FIRE TO START" and the controls. |
| **Passed** | After about 10 seconds the swarm page follows: the stars fall and the swarm flies in. After 10 more seconds the intro comes back. Space or fire starts a game from either page; ESC quits. |
| **Passed** | In a game, holding Left or Right moves the ship: a nudge, a short pause, then steady movement while the key repeats. Letting go stops it within a moment. A tap gives a small nudge. Down stops it at once. |
| **Passed** | Holding space fires repeatedly (one shot on screen at a time). Up raises the shield. |
| **Passed** | A joystick still steers directly, and the keyboard works again as soon as the stick is let go. |

The user reported on 2026-12-12 that step 1b looks and sounds great and the right key
works, but the left key did nothing. Cause: left's action code `$FF` was taken for a
button flag in `key_map`, so it never moved the ship (and wrote into the wrong
variable). Fixed; needs a rebuild.

| Status | Test |
|---|---|
| **Passed** | Left arrow, A and a now move the ship left exactly as Right does. The user played through a couple of waves with no problems (2026-12-12). |

## Step 2: wave types, looping entries, queens (built 2026-12-12)

The user reported on 2026-12-12 that step 2 works and plays perfectly.

| Status | Test |
|---|---|
| **Passed** | `make` builds with no errors (2026-12-12). The program ends at `$3744`. |
| **Passed** | Wave 1 is The Swarm, as before. "WAVE CLEARED" is followed by "HORNET STORM": two rows of hornets and one of mites stream in from both top corners, each bug looping round below the formation before gliding into place. Bugs are upside down while they climb. |
| **Passed** | In the Hornet Storm, dives come noticeably more often. Hornets still leave in pairs from the same row. |
| **Passed** | Wave 3 is "QUEEN'S GUARD": four red queens with gold crowns in the top row, entering on the same loops. |
| **Passed** | The first hit on a queen gives a metallic clink and a spray of shell pieces, and the queen shows a cracked shell. The second hit destroys her in a double-size blast with a rumble. Score: 150 in place, 400 diving (no points for the crack). |
| **Passed** | A diving queen falls more slowly than the others and brings up to two mites from the row below as escorts. |
| **Passed** | Wave 4 is The Swarm again, faster. Losing a ship mid-wave and respawning works on every wave type. |
| **Passed** | Shooting a bug while it is looping in scores the diving value. |
| **Passed** | The intro page now has a queen line ("ARMOURED - TAKES TWO HITS"), and the title's swarm page shows each wave type in turn. |


## Step 3: The Hive, the boss wave (built 2026-12-12)

| Status | Test |
|---|---|
| **Passed** | `make` builds with no errors (2026-12-12). The program ends at `$3E3C`. |
| **Passed** | Test key: pressing H on the title starts a game straight at wave 4, the hive (removed in step 4). |
| **Passed** | Wave 4 is now "THE HIVE" (a low, falling tone). The stars race down and the hive slides in from the top, row by row, with no stray hive rows showing at the bottom of the screen. It then sinks slowly and stops near the top of the screen. |
| **Passed** | The hive shows grey hull plating along the top and sides, yellow-and-orange comb, a violet armoured rim along the bottom and a red-and-white core under the top plating in the middle that pulses. |
| **Passed** | Six guards (mites and hornets in turn) drop out of the hive's underside, hang below it without swaying, and dive as usual. When all six are shot, new ones come out a few seconds later. |
| **Passed** | Shooting comb breaks a cell with a pop and a few shell pieces (+10). Armour cracks with a clink on the first hit and breaks on the second (+30). Hull blocks the shot with a dull tone. Broken comb grows back about once a second. |
| **Passed** | The hive drops stingers from its underside, often right above the ship. The shield stops them. |
| **Passed** | A shot into the core: a flash and a big blast. The guards burst and the stingers vanish (+2000). The hive breaks up piece by piece for about 2.5 seconds, then the rest vanishes in a flash and the stars come back. "WAVE CLEARED" follows, then wave 5 is The Swarm again. |
| **Passed** | Losing a ship during the hive wave and respawning works. Losing the last ship returns to the title, where the hive is gone and the swarm page shows only the three normal waves. |

The user reported on 2026-12-12 that the hive looks good, but one pixel line flashed at
the bottom of the screen as each hive row came in, and the wave was very, very hard:
only a few seconds of survival, because the guards hung too close to the ship. Causes
and changes:

- The flash: each row was drawn on the frame its tile row lined up, but the card got
  the new scroll value only at the end of that frame, so for one frame the row's top
  line sat at the bottom. Rows are now drawn while the lined-up scroll is already shown.
- The hive stops with its top at y 8 instead of 24, so the guards hang about 67 steps
  above the ship instead of about 35.
- The hive's stingers come half as often (2 x the wave's stinger gap + 0-63 frames),
  and only a quarter of them, not half, are aimed above the ship.
- At most 2 guards dive at once, and the "last few attack twice as often" rule no
  longer applies to the guards (there are never more than six, so it was always on).

| Status | Test |
|---|---|
| **Passed** | `make` builds with no errors (2026-12-12). The program ends at `$3E58`. |
| **Passed** | No line flashes at the bottom while the hive comes in. |
| **Passed** | The hive wave is hard but survivable for a good while; the core can be reached. |

The user reported on 2026-12-12 that the hive works well now.

## Step 4: title, attract demo, music, high scores (built 2026-12-12)

| Status | Test |
|---|---|
| **Passed** | `make` builds with no errors (2026-12-12). The program ends at `$47AE`. |
| **Passed** | The H test key is gone: H on the title does nothing. |
| **Passed** | The title plays a looping two-voice theme (bass and melody) across all its pages; effects stay silent there. |
| **Passed** | The title cycles: intro (10 s), then "- DEMO -": a swarm flies in and the computer flies the gunship, moving under bugs, firing, dodging or raising the shield when something comes close. The demo ends when its ship is lost, the wave is cleared or after 25 s. |
| **Passed** | Then the "TOP GUNNERS" page: five lines (1ST-5TH, score, initials), at first ACE 5000, ZAP 4000, ION 3000, SKY 2000, BUG 1000. Then the intro again. Space or fire starts a game from any page. |
| **Passed** | Starting a game plays a short rising fanfare; the swarm's pulse starts after it. Game over plays a falling phrase. P pauses (music stops) and resumes. |
| **Passed** | A game ending with more than 1000 points: the table shows with the new line in cyan, its first initial blinking, a fanfare, and the entry message. Typing letters fills it in (with a click), Backspace or Left takes one back, Enter or space finishes. With a joystick: up / down change the letter, fire moves on (and finishes on the third). |
| **Passed** | The new line stays in place for a moment, then the title. The HUD's HIGH shows the table's best score. |
| **Passed** | Quit with ESC, run SWARMFAL again: the table is as it was (SWARMFAL.HI is on the disk). A score lower than the 5th place goes straight back to the title. A tie with a line goes below it. |
| **Passed** | ESC during a game with a high enough score also offers the entry. |

The user reported on 2026-12-12 that step 4 works well.

## Step 5: balance (built 2026-12-12)

| Status | Test |
|---|---|
| **Passed** | `make` builds with no errors (2026-12-12). The program ends at `$47CB`. |
| **Passed** | Extra ships at 10,000, 30,000, 50,000 and so on, each with the chime; never more than 6 spare ships shown, and no chime once full. |
| **Passed** | The first hive (wave 4) plays as before. The second (wave 8) regrows its comb a little faster (36 frames a cell instead of 45). |
| **Passed** | A long game (8+ waves): note any wave that feels too easy, too hard, or too long. |

The user reported on 2026-12-12 that everything feels about right. All five steps are done.

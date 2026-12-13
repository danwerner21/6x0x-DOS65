# Vanguard hardware tests

Results from the 6502PC. "Not tried" means the build is waiting to be run.

## Step 1: flight and combat core (built 2026-12-12)

First build: looks good, difficulty about right. Turning too coarse (a tap
turned about 21 degrees), and the instruments looked plain. Changed in step 1b.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. Note where the program ends. |
| Passed | Front page: the scanner frame on the left with the cruiser in the middle; the forward view on the right with its left edge line, the crosshair, and stars drifting sideways as the view turns slowly. Rows 20–21 show the instruments; row 22 shows the launch message; row 23 shows the keys. ESC returns to DOS/65 with the screen back to normal. |
| Passed | Space (or fire) launches: "RAIDERS INBOUND" and an alert sound; two red blips on the scanner. |
| Passed | Turning: Left / Right turn the ship (one press gives a short turn; holding keeps it turning). The cruiser on the scanner rotates through 16 directions. Far stars sweep across the forward view the opposite way. HEADING counts in degrees. |
| Passed | Speed: Up / Down step it 0–4 (a click), and 0–4 set it directly. Dust streams toward you faster at higher speed. The blips drift on the scanner as the sector moves past. The drive noise rises with the speed. |
| Passed | Raiders: they turn toward you, grow from small to large as they close in, and weave a little up and down. Up close, they break off and come round again. When lined up, they fire yellow bolts that grow as they come in. |
| Passed | Hits: a bolt that reaches you flushes the screen red with a sound; SHIELDS drop. With the shields down, HULL drops instead, with a harsher sound. Energy refills the shields over time. |
| Passed | Beam: Space shows two cyan lines flashing to the crosshair with a zap, and costs ENERGY. A raider on the crosshair (within range) flickers on the first hit and explodes on the second, with a bang and +100. With energy too low you hear only a dull click. The beam also knocks down bolts. |
| Passed | Torpedo: T (or fire 2) launches a cyan blip that flies straight ahead and shrinks into the distance. A raider it reaches explodes. TORPS counts down; at 0 you hear a click and it shows red. |
| Passed | Clearing a wave: "SECTOR CLEAR +500" with a chime; then the next wave arrives with one more raider (up to six); torpedoes refill to 10. |
| Passed | Losing a ship: the hull runs out, there is a long explosion, the screen flushes red, and "THE VANGUARD IS LOST". After a moment: "SPARE SHIP READY" with shields, hull and energy full. With no ships left: "GAME OVER", then the front page. HIGH keeps the best score. |
| Passed | P pauses (and is silent); P again continues; ESC in a game returns to the front page. |
| Passed | Speed: the game runs smoothly at about 30 frames a second with six raiders and shots about. Note any slowdown. |

## Step 1b: instruments font, finer turning (built 2026-12-12)

Instruments look much better. Turning better but a bit slow; the raider's
shape and colour disliked. Changed in step 1c.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. |
| Passed | Rows 20-23 use the game's squared font. Labels sit on grey plates with rounded ends, and no two plates touch. Row 21 starts further right than row 20. |
| Passed | SHIELDS, HULL and ENERGY are outlined gauges that fill a pixel at a time: green, then yellow under half, red under a quarter. Firing the beam visibly shortens the ENERGY gauge, which then creeps back. |
| Passed | TORPS shows ten torpedo icons; spent ones go dim. SPEED shows four pips; unused ones are dim. HEADING shows three digits and a degree mark. |
| Passed | Bottom row in a game: HIGH, WAVE, a raider icon for each raider left, a ship icon for each ship, and "P PAUSE  ESC QUIT". On the front page, the row shows the keys instead. |
| Passed | The message row (RAIDERS INBOUND and so on) uses the new font too. After ESC to DOS/65, the normal font is back. |
| Passed | Turning: a quick tap of Left / Right turns only a few degrees, so you can line up a raider exactly. Holding the key (or the stick) starts slowly and speeds up to about the old rate within a second. Reversing starts slowly again. |

## Step 1c: turning rate, new raider (built 2026-12-12)

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. |
| Passed | Turning: a tap is about 5 degrees. Held, it reaches full rate (a little faster than the very first build) in about half a second. |
| Passed | Raiders are Talons: two gunmetal claw wings round a pod with a red eye. They stay recognisable, eye included, down to the smallest far size. Scanner blips are red. |

## Step 2: Wedges, Shades, mines, asteroids, power (built 2026-12-12)

Looks excellent, but slows right down with many objects in the forward view.
Changed in step 2b.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. Note where the program ends. |
| Passed | Wave 1: two Talons and three asteroids. The asteroids are grey blips on the scanner, and lumpy grey rocks ahead that drift and tumble (they flip as they turn). Near ones are big. Ramming one hurts: a burst and a red flush. |
| Passed | Asteroids: the beam chips one (it flickers) and breaks it on the third hit, for no points. A torpedo breaks it at once. A raider behind an asteroid on the crosshair is shielded by it. |
| Passed | Wave 2: "WEDGES: HEAVY ARMOUR, TWIN BOLTS". A Wedge is a gunmetal arrowhead with orange drives, slower and slower to turn than a Talon. It fires two bolts in a narrow V and takes four beam hits (it flickers after each). It is worth 300. |
| Passed | Mines from wave 2: orange blips that blink on the scanner, and grey spiked balls with a red core ahead. Passing within about 14 units sets one off (a heavy hit). Beam or torpedo destroys one for 100. |
| Passed | Wave 3: "SHADES: CLOAKED UNTIL THEY STRIKE". A Shade has no blip, and ahead shows only as a faint outline, until it closes in. Then a rising shimmer sounds, a slate manta with green eyes appears with a blip, and it fires. It goes dark again later. One hit kills it (500); hitting it while cloaked also works. |
| Passed | E cycles the power, with a two-tone click and a message. Row 23 shows POWER: BALANCE (white), SHIELDS (cyan) or WEAPONS (yellow). SHIELDS: the gauge refills visibly faster, the beam drains more energy and fires slower. WEAPONS: a Talon dies to one beam hit, the beam fires faster, and the shields barely refill. |
| Passed | Front page row 23 lists the keys, including E POWER and P PAUSE. |
| Failed | Busy waves (wave 5+: six raiders, asteroids, three mines, bolts): note any slowdown or stutter. Slowed way down. |

## Step 2b: faster perspective maths (built 2026-12-12)

Much smoother. But steering by keyboard stutters while everything else moves
normally. Changed in step 2c.

The multiply is now by quarter-square tables (built at start-up at
$9800-$9FFF), and the projection's two divides are a reciprocal table and
one multiply. The projection's working values are in zero page, and there
are 8 dust points instead of 10. Checked in Python: the multiply is exact for
all byte pairs, and the projection is within 2 steps of exact.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. |
| Passed | Everything looks as before: raiders, shots, asteroids and stars in the right places, moving smoothly, the beam hitting what is on the crosshair. |
| Passed | Busy waves (wave 5+, or many asteroids and raiders ahead at once): still smooth, or much less slowdown than before. Note how bad it gets at the worst. |

## Step 2c: keyboard queue (built 2026-12-12)

Keyboard steering smooth.

The firmware decodes one keyboard byte per FARCALL 20 and has no buffer.
Arrow keys are two bytes each repeat (three on release), so reading once a
frame fell behind the 30-a-second repeats. The keyboard is now polled all
through each frame's idle wait into an 8-key queue, and every queued key is
handled each frame. The turn ramp no longer restarts during the key's
first-repeat delay.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. |
| Passed | Holding Left / Right: one short turn, a brief pause (the keyboard's repeat delay), then a smooth turn that speeds up, with no stutter. It stops promptly on release, with no extra turning afterward. |
| Passed | Taps still turn a few degrees each. Up / Down speed steps, Space, T, E and P all respond at once. |
| Not tried | Joystick for comparison: left / right turn smoothly from the start. |

## Step 3: the frontier (built 2026-12-12)

Waves are replaced by a 4 × 4 frontier of sectors. It has four outposts
(C2, A3, D3, C4) and the depot (B4, the start). Raider fleets move toward
the outposts every 10 seconds, and a patrol shift lasts 4 minutes. M opens
the map in the scanner's panel, and J jumps.

All the new functions work well. The program ends at $5AAC.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. Note where the program ends in the MAP. |
| Passed | Start: "SECTOR B4 - DEPOT - ALL QUIET". The depot (a cyan-grey station) sits ahead, about 150 units north, with a cyan blip on the scanner. Row 20 shows TIME 4:00 counting down; row 23 shows SECTOR B4. Front-page help lists M MAP and J JUMP. |
| Passed | Fly up to the depot and slow to speed 0 or 1 beside it: "DOCKED AT THE DEPOT - REPAIRING". After firing some torpedoes and taking damage, the gauges and torpedoes refill, then "REPAIRS DONE - TORPEDOES LOADED". Speeding up undocks. |
| Passed | M: the scanner becomes a 4 × 4 grid of blue lines with sector names. It shows raider icons with red counts along the top, outposts with green health digits, the depot, and a cyan marker in B4. The scanner's blips and ship are gone while it is open. M again restores the scanner. |
| Passed | Map cursor: the arrows (and the stick) move a blinking yellow name. Turning stops while the map is open. The message row shows "JUMP TO xx: nn ENERGY - J TO GO" (40 a sector, diagonals count as 1); on your own sector it shows the map help. |
| Passed | J: a rising sound and a white flash. You arrive mid-flash in the new sector with the map shut and "SECTOR xx - ..." naming its outpost or raiders. An outpost (a station sprite) sits ahead. Raiders there attack as before. Clearing them all gives "SECTOR CLEAR +500". With too little energy: "NOT ENOUGH ENERGY TO JUMP THAT FAR". J with the map shut opens it. |
| Passed | Fleets: within a minute or two, map counts change as raiders move toward outposts. An outpost with raiders on it blinks and loses health about every 10 s, with "OUTPOST xx UNDER ATTACK", and at 0 "OUTPOST xx DESTROYED". Raiders moving into your sector: "RAIDERS JUMPING IN" and new blips. |
| Passed | Shift end (TIME turns red under 0:30, then 0:00): "SHIFT 1 OVER - OUTPOSTS HELD: n OF 4 +500 EACH". The score rises, outposts are rebuilt on the map, more raiders appear at the top, and TIME restarts at 4:00. |
| Passed | Losing every outpost: "THE FRONTIER HAS FALLEN - GAME OVER", then the front page. Losing the last ship still ends the game as before. ESC with the map open, then a new game: the front page and the new game show the scanner, not the map. |
| Passed | Speed: with the map open and raiders in view, the game still runs at full speed. |

## Step 4: title, music, demo, high scores (built 2026-12-12)

The front page is replaced by three title pages in turn: an intro with a
sprite logo, an attract demo flown by an autopilot, and the high score
table. The table is kept in VANGUARD.HI. Music plays on channels B and C:
a launch call at the start of a game and at each shift's end, the title
march, and a game-over phrase.

All step 4 tests pass.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. The program ends at $6A7F. |
| Passed | Intro: VANGUARD in big white-to-cyan letters bobs across the top. The cruiser circles slowly; the depot swings past ahead and shows as a blip. Rows 20-23: two lines about the game, PRESS SPACE OR FIRE TO LAUNCH, and the keys. The title march plays, a looping two-voice tune. |
| Passed | Demo, after about 12 s: the HUD appears with "- DEMO -" on row 23 and the map is open. The cursor moves from B4 up to B3, the map says the jump costs 40, then the Vanguard jumps (white flash; effects stay silent). In B3 it turns to the raiders, fires the beam when they are on the crosshair and torpedoes Wedges. It ends when they are gone, it is destroyed, or after 45 s. Note how well it flies. |
| Passed | High score page: plain text in the game's font, with V A N G U A R D, TOP CAPTAINS, and five lines (CPT 5000 down to CDT 1000). Then back to the intro. |
| Passed | Space, T or fire on any title page launches a game; ESC quits to DOS/65 with the normal font and screen back. A key held from the game before does not skip straight past the title. |
| Passed | A game starts with the launch call (the drive's noise returns after it). At a shift's end the same call plays. An explosion cuts a tune short. Losing the game plays the falling game-over phrase. |
| Passed | A score above the 5th line: the entry page shows NEW HIGH SCORE!, with the new line in cyan and the next initial blinking. Letters, Backspace / Left and Enter work. With a joystick, up / down change the letter and fire moves on. The table is shown finished, then the title. |
| Passed | The table survives quitting and restarting VANGUARD.COM (VANGUARD.HI on the disk). The HIGH readout in a game shows the table's best. A demo's score never changes HIGH. |
| Passed | ESC with the map open, then the high score page: the page stays clean (no map drawn over it). |

## Step 5: balance (built 2026-12-12)

Overall the game feels balanced, but the shields regenerated too quickly.
Their refill is halved: balanced power gives +1 every 8th frame (empty to
full in about 17 s, was about 8.5 s), and power to the shields +1 every 4th
frame (was every 2nd). Weapons power and docking are unchanged.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. |
| Failed | Balanced power: after a few hits, the SHIELDS gauge creeps back up about half as fast as before. Fights feel more dangerous, but still fair. |
| Not tried | Power to the shields (E): refills visibly faster than balanced, about as fast as balanced used to be. |
| Not tried | Docking at the depot still refills the shields quickly. |

Result: shields still refilled to full between raider shots, and energy
refilled between beam shots even when firing fast, so there was no reason
to save shots or avoid hits. The game is fun but too easy. Changed in
step 5b.

## Step 5b: energy, shield delay, harder shifts (built 2026-12-12)

- Energy recharges +1 every other frame (was every frame): empty to full
  in about 17 s.
- The shields do not recharge for 3 s after any hit. Then they refill at
  the step 5 rate: +1 every 8th frame, or every 4th with power to the
  shields.
- Each shift is harder: raiders fire every 44, 38, 32, 26, then 20 frames,
  plus a random wait (was 55, 50, 45...), and a bolt does 10 damage in
  shift 1, then 2 more each shift up to 20.
- Shifts are 3 minutes (was 4), so the difficulty rises sooner.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. |
| Failed | Under steady fire the shields fall and stay down, and only creep back once the hits stop for a few seconds. Turning away or using power to the shields now matters. |
| Not tried | Firing the beam as fast as it goes drains ENERGY visibly within a fight, and it takes many seconds to come back. Wasted shots cost something. |
| Not tried | TIME starts at 3:00. Shift 2 and later feel clearly harder: raiders fire more often and bolts hit harder. |
| Not tried | Docking at the depot still refills shields, energy, hull and torpedoes quickly. |

Result: still far too easy. Sitting still under attack from two raiders
took almost 30 s to die, and raiders were easy to kill. Measured from the
code: each raider fires once or twice per attack run, then takes seconds
to come round, so it averages about 10 damage every 4 s. The hull took
only half the damage the shields let through, so the Vanguard could take
about 128 damage. The beam reached 400 units against the raiders' 200, so
they could be shot before they were in range. Changed in step 5c.

## Step 5c: deadlier raiders (built 2026-12-12)

- The hull takes all the damage the shields do not stop (was half). The
  Vanguard can take about 96 damage, not 128.
- Raiders fire much more often on an attack run: every 28, 24, 20, 16,
  then 12 frames by shift, plus 0-15 (was 44 down to 20).
- The beam reaches 260 units (was 400), a little past the raiders' 200,
  and must be within 7 steps of the crosshair (was 9).
- A Talon takes 3 beam hits (was 2), a Wedge 5 (was 4). A torpedo still
  kills anything.
- Aim: sitting still against two Talons in shift 1, death in about 15 s.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. |
| Passed | Sit still against two raiders in shift 1: note how long until the ship is lost (aim about 15 s). |
| Passed | Fighting back: Talons need three hits, so the crosshair must stay on them. The beam no longer hits raiders far beyond their own firing range. |
| Passed | A fight is winnable but costs shields and energy. Docking, power to the shields and breaking away are worth using. |
| Passed | Demo: the autopilot still fights convincingly, and sometimes loses. |

Result: balance much better. Step 5 complete: all five steps done.

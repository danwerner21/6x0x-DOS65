# Waypoint hardware tests

Results from the 6502PC. "Not tried" means the build is waiting to be run.

## Step 1: flight core (built 2026-12-12)

First build: looks, flies and sounds good, but far too hard. Eased: gravity
3/256 to 2/256, thrust step 288 to 224 (hover just over 2), fuel burns every
other frame, safe speeds down $C0 to $F0 and across $60 to $A0, one tilt step
forgiven on touchdown, pads 8 steps wider, grades at $50 / $A0.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. Note where the program ends. |
| Passed | The moon: grey ground with a lit rim, darker rock below, a tall ridge in the middle, a valley, two pads with pulsing amber lights; stars twinkle above. The lander stands on the left pad (the depot); a green beacon bobs over the right pad (the outpost). |
| Passed | Rows 20-21: SCORE, HIGH, LANDERS, a green 16-mark FUEL bar; ALT, ACROSS, VERT, TILT, THRUST. Row 23: the controls. Space or fire starts; ESC quits to DOS/65 with the screen back to normal. |
| Passed | Throttle: Up / Down step it (a click), 0-8 set it, space cuts it. The THRUST readout follows. On the pad the flame shows; at 3 the lander lifts off slowly. The engine roars louder and higher with the throttle. |
| Passed | In the air, Left / Right tilt it a step a press (hold to keep turning) up to 90 degrees; the picture and the flame turn, and the push follows the tilt. No tilting on the pad. |
| Passed | ACROSS and VERT show speed with an arrow, green while a landing would hold, red when too fast. ALT counts down to the ground. |
| Passed | Landing upright and slowly on the outpost: a chime, "DELIVERED!" with the grade and points (and DEAD CENTRE if centred), the tanks refill, the beacon moves to the depot. |
| Passed | Landing on the pad you came from: "LANDED - THE BEACON MARKS THE DELIVERY", no points. |
| Passed | Crashes, each with its reason: tilted, off the pad, too fast down, sliding sideways; flying into the ridge. A flash, a blast, debris that falls and settles on the ground, a rumble. A spare lander is used; after a moment a fresh one stands on the last pad it was on. |
| Passed | Fuel runs down with the throttle; below a quarter the bar is red and a beep sounds in flight; at empty "OUT OF FUEL!" and the engine stops. |
| Passed | The sides of the screen stop the lander; it can't climb far above the top. Losing the last lander: GAME OVER, then the front page with the high score kept. P pauses (engine silent) and resumes. |

Played after the easing: works well. Asked for a marker showing where the
lander is while above the top of the screen (added in step 2).

## Step 2: the route and missions (built 2026-12-12, passed: program ends $4D0E; "game play is spot on, looks and sounds great")

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. Note where the program ends. |
| Passed | Front page: the lander on DEPOT at the left; row 20 ends "TO" and a pad name in green; the beacon (if that pad is on screen) or a blinking green arrow at the right edge at the pad's height. The leftmost 8 pixels of the moon are black. |
| Passed | Flying right and left: the view scrolls smoothly once the lander leaves the middle third; no torn or wrong columns at either edge; sprites stay put on the ground (debris, the beacon). The far ends stop the view (and the lander). |
| Passed | The whole route: DEPOT, MESA (high plateau), CRATER (deep, between two rims), MINE (past the spire), RELAY (high, past the big mountain). Ground looks right everywhere (the packer merged some tiles: look for odd steps in slopes). |
| Passed | Lift-off shows "CARRY <cargo> TO <pad>". TIME on row 21 starts at 200 + 100 per pad apart and drops 5 every half second in flight only. |
| Passed | Delivering: "DELIVERED!  <grade>  [DEAD CENTRE +100]  TIME +n", the score goes up by all of it; a new job from that pad. |
| Passed | Landing on another pad: "FUEL STOP - TANKS FILLED", no points. Crash afterwards: the new lander starts on that pad. |
| Passed | Climbing above the top: a white mark at the top over the lander; it can go about 6 lander heights up. ALT keeps counting. |

## Step 3: hazards and three moons (built 2026-12-12, passed: program ends $86CA; "gameplay is good")

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. Note where the program ends (must be below $A000). |
| Passed | Front page as before (TALLOW, grey); a survey drone flies back and forth past the MINE. Row 23: the help line. |
| Passed | In a game row 23 shows "TALLOW  JOB 1 OF 5  WIND  0". After each delivery the job number goes up. |
| Passed | About 50 s in: red "METEOR SHOWER COMING - A PAD IS SAFE" and an alarm; 2.5 s later meteors fall at a slant around the view for 8 s, puffing where they hit (a thud). One hitting the lander in flight: "CRASHED - HIT BY A METEOR". Standing on a pad: no harm. |
| Passed | Flying into the drone: "CRASHED - HIT A SURVEY DRONE". The drone faces the way it flies, rotors and lights blinking. |
| Passed | Fifth delivery: after the delivery message, "MOON CLEARED!  +1000 AND A SPARE LANDER" (score up, a spare more); then the screen goes black for a moment and CINDER comes up: rust red rock, FORGE pad on the left, new job. |
| Passed | CINDER: lighter pull (hovers at a lower throttle), WIND changes every couple of seconds with its arrow and strength; the lander drifts with it in flight, not on a pad. Four pads. One drone between KILN and SMELT. |
| Passed | RIME after five more: ice-blue rock, heavier pull, strong gusts, narrow pads, two drones. After RIME: back to TALLOW, showers sooner. |
| Passed | Game over and the front page: back on TALLOW with its grey colours. Ground looks right on all three moons (the packer merged tiles: CINDER's worst merge was 10 pixels in a tile; look for an odd step). |

## Step 4: title, music, demo, high scores (built 2026-12-12, passed: "looks good")

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. Note where the program ends. |
| Passed | Start-up: the title tune (A minor, loops). TALLOW with the lander on DEPOT, the beacon over MESA, WAYPOINT in big yellow letters with red shadows bobbing in a wave across the sky; the drone flying; rows 20-23: what to do, PRESS SPACE OR FIRE, the keys. No instruments. |
| Passed | After 10 s the demo: instruments on, "- DEMO -" on row 23, the lander lifts off by itself, climbs, flies to MESA (then CRATER, MINE, RELAY on later rounds) and lands; no effects or engine sound, the tune carries on. Note how often it lands safely. |
| Passed | Then the scores page in plain text: W A Y P O I N T, TOP  PILOTS, NAV 5000 .. DOC 1000. After 7 s back to the intro, the moon drawn cleanly. |
| Passed | Space / fire on each page starts a game: the lift-off tune, then the engine as before. ESC on the title returns to DOS/65 with the screen normal. |
| Passed | Clearing a moon plays the lift-off tune. A crash during a tune cuts it short for the explosion. Game over plays a short falling tune. |
| Passed | A score above 1000: the entry page (text), the line pulsing amber, initials by keys or joystick; then the table again with the new line, saved: quit and run again, it is still there (WAYPOINT.HI on the disk). |

## Step 5: balance (built 2026-12-12, passed: "perfect now")

Played through: "everything feels about right", but wanted finer thrust.
Throttle now 0-16 in steps of 112 (was 0-8 of 224; full thrust the same):
fuel burns every 4th frame (same rate), flame sizes 1-6 / 7-12 / 13-16,
engine pitch and volume by throttle / 2, THRUST bar 16 marks (TIME moved to
column 70), keys 0-8 set 0, 2 .. 16, the demo's autopilot doubled to match.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. |
| Passed | Up / Down step the throttle one of 16 marks; 0-8 set 0, 2 .. 16; on TALLOW 4 sinks slowly, 5 climbs slowly. Flame and engine sound grow smoothly. Fuel lasts as before. |
| Passed | Row 21 fits: THRUST bar 16 marks, TIME after it at the right. |
| Passed | The demo still flies and lands. |


# Skywatch hardware tests

Results from the 6502PC. "Not tried" means the build is waiting to be run.

## Step 1: the battery view (built 2026-12-13; program ends at $415A)

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. The program ends at $415A (the limit is $9800). |
| Not tried | Front page: a night sky with stars, darkening toward the top; the ridge, the valley floor, the gun's mound with its barrel pointing straight up, and four towns. Row 20 shows "S K Y W A T C H", row 22 shows "PRESS SPACE TO MAN THE GUN", and row 23 shows the keys. ESC returns to DOS/65 with the screen back to normal. |
| Not tried | Space starts a game. The plates read SCORE, ELEV, FUSE and WAVE on row 20, TOWNS and BOMBERS on row 21, and HIGH on row 23. After a moment you hear an alert and see "WAVE 1 - BOMBERS INBOUND"; BOMBERS shows 5. |
| Not tried | Aiming: Left / Right turn the barrel (a tap moves it a little, and holding it speeds up). It stops a little short of level on each side. ELEV counts down from 90 degrees and shows L or R. A cyan diamond marker shows where a shell would burst, and it moves with the barrel. |
| Not tried | Fuse: Up / Down change the FUSE gauge with a click. The marker moves along the arc: further out and higher with a longer fuse. |
| Not tried | Firing: Space fires with a sound. The shell flies along an arc and bursts where the marker was: a flash, a ring of fire, then grey smoke, with a bang. A fifth shell cannot be fired while four are in the air (a dull click). |
| Not tried | Bombers fly across from either side at different heights, facing the way they fly. Each one drops a bomb with a falling whistle, and the bomb falls in an arc toward a town. |
| Not tried | Flak: a burst near a bomber destroys it (an explosion, +100 on SCORE, BOMBERS counts down). A burst near a falling bomb sets the bomb off in the air (+100). Old smoke does nothing. |
| Not tried | Town hits: a bomb that lands on a town shows a blast, a deep boom, and a red glow on the horizon. The town redraws as damaged, then ruined after its third hit. On TOWNS its icon turns from green to yellow, then dark. A bomb that misses blasts the ground harmlessly. |
| Not tried | Wave end: when the last bomber is gone and its bomb has fallen, you hear a chime and see "WAVE BEATEN - 200 FOR EACH TOWN STANDING". SCORE rises, and a damaged town is mended by one step. Wave 2 then brings 7 bombers, slightly faster, with three in the sky at once. |
| Not tried | Game over: when all four towns are ruined, "THE VALLEY HAS FALLEN - GAME OVER" appears in red. A few seconds later you return to the front page. HIGH keeps the best score. |
| Not tried | P pauses (silently) and P again goes on. ESC in a game returns to the front page. |
| Not tried | Joystick: left / right aim, up / down set the fuse, and either button fires (it keeps firing while held). |
| Not tried | Speed: the game runs smoothly at about 30 frames a second with five bombers, bombs and four shells in the air. Note any slowdown. |

The user deferred the step 1 tests and moved on to step 2. The step 2 build
includes everything above.

## Step 2: drones, warheads, the magazine, sound (built 2026-12-13; program ends at $4800)

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. The program ends at $4800. |
| Not tried | Row 21 shows TOWNS, RAIDS (the total still to come or in the sky), and AMMO with 12 shell icons. Row 23 now includes "R RELOAD". |
| Not tried | Wave 1: "WAVE 1 - RAIDERS INBOUND", and RAIDS shows 4 (bombers only). |
| Not tried | Magazine: each shot dims one shell icon. After the 12th shot, "RELOADING" appears in yellow. The icons fill one at a time with a click, and the gun won't fire until all 12 are back (about 2.5 seconds). R (or button 2) part-way through the magazine reloads early. |
| Not tried | Drones (wave 2 onward, RAIDS 6 on wave 2): smaller and faster than bombers. Each crosses toward the gun, then turns nose-down and dives at 45° straight at the gun, with a whine that rises as it closes. Flak destroys it (+300). |
| Not tried | Gun hit: a drone that reaches the gun explodes with an alarm. "THE GUN IS HIT - REPAIRING" appears in red, with "GUN HIT" on row 21, and the barrel flickers. For about 4 seconds the gun won't turn or fire. Then a chirp and "THE GUN IS READY". |
| Not tried | Warheads (wave 3 onward, RAIDS 11 on wave 3): appear at the top and fall steeply, some slanting a little, toward a town, with a whistle that falls as they fall. Flak close to one destroys it (+200). One that lands damages the town, like a bomb. |
| Not tried | No more than two warheads fall at once. Bombers and drones together keep to the wave's limit (3 at once on wave 2). |
| Not tried | Wave end waits until every drone, warhead and bomb is gone, and then gives the bonus. |
| Not tried | P pauses and silences the whine and whistle. They don't restart until play goes on. |
| Not tried | Speed: still smooth at 30 frames a second on wave 4 or later, with everything in the air. |

The user deferred the step 2 tests and moved on to step 3. In step 3, waves
are replaced by nights and raids, so the wave lines in the tables above
(WAVE n, RAIDS counts) no longer apply.

## Step 3: the radar map, zones, raids, fighters, the night (built 2026-12-13; program ends at $5716) - DROPPED

Built and played: too complicated. It was hard to know which screen to be
on or how the two fitted together. Combining the map with the battery view
was the wrong choice, so it was taken out in step 3b.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. The program ends at $5716. |
| Dropped | A new game starts at zone 2 (BRENMOOR on row 21). After a second, "NIGHT 1 - 22:00" appears with an alert. Row 20 shows NIGHT 1 and a clock counting up from 22:00, about 2.5 game minutes a second. |
| Dropped | Around 22:10: "RAID INBOUND - ..." names a zone. |
| Dropped | M (or Tab) opens the map: dark green ground with a dotted grid, the digits 1–4 above four groups of four town icons and a gun, the airfield in the middle at the bottom with two fighters parked beside it, a white cursor, and the raid as an orange diamond creeping down toward its zone. Row 23 shows the map's keys. M again returns to the valley, redrawn as it was, with the gun's keys back. |
| Dropped | Cursor: arrows (or the stick) move it around the map, held keys keep it moving, and it stays on the map. |
| Dropped | Fighters: Space on a bomber raid gives "FIGHTERS AWAY", and a fighter flies out to it. On reaching it: "FIGHTERS SHOT DOWN n" (1–3) and +100 each. The fighter flies back, blinks beside the field while it rearms (10 seconds), then is ready again. Space on the field gives "FIGHTERS READY: n". A third send while both are out gives "NO FIGHTERS READY". |
| Dropped | Arrival at the manned zone: "RAID OVER BRENMOOR", and its bombers come into the valley's sky as before. OVER on row 21 counts them down. |
| Dropped | Arrival elsewhere: "<ZONE> IS UNDER ATTACK", and that zone's digit blinks red on the map. Every second and a half that zone loses a raider; some turns give "<ZONE> - A TOWN IS HIT" in red, and on the map that zone's town icons turn yellow, then red. |
| Dropped | Moving: Space on another zone gives "THE CREW IS MOVING TO <ZONE>". ZONE shows "ON THE ROAD", the target's gun blinks yellow, and M won't close the map. After 3 seconds the valley view returns with that zone's towns as they stand: "MANNING THE GUN AT <ZONE>" and a full magazine. Raiders left in the old zone's sky are waiting there again, and the map shows its digit blinking. |
| Dropped | Space on your own zone on the map closes the map. |
| Dropped | Dawn: from 04:00 the sky slowly lightens toward blue-violet at the top and orange at the horizon. A town hit still flashes the horizon. No raids come after 04:00. At 05:00, once all is clear: "DAWN - n TOWNS STAND, 200 EACH", damaged towns are mended a step, then "NIGHT 2 - 22:00" and the sky is dark again. |
| Dropped | Night 2: some raids are warhead salvos ("WARHEADS INBOUND", red chevrons, fast). Space on one gives "FIGHTERS CANNOT CATCH WARHEADS". Bomber raids now include drones. |
| Dropped | Game over: when two zones have lost every town, "TWO ZONES HAVE FALLEN - GAME OVER", then the front page. |
| Dropped | Front page: the night sky (not dawn), "FOUR VALLEYS, ONE GUN CREW, AND A LONG NIGHT", and the keys line. |
| Dropped | Speed: smooth with the map open, several raids, both fighters out, and a fight in the valley. |

## Step 3b: back to the battery alone; nights as a backdrop (built 2026-12-13; program ends at $499B)

The map, zones, fighters and crew moves are gone. Waves are back as in
step 2, with drones from wave 2 and warheads from wave 3. Every four waves
make a night.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. The program ends at $499B. |
| Not tried | Front page: a dark night sky, "ONE GUN, FOUR TOWNS, AND A LONG NIGHT", and the keys line. |
| Not tried | A game starts in the valley as in step 2. "NIGHT 1 - WAVE 1 - RAIDERS INBOUND" appears. Row 20 shows WAVE; row 21 shows TOWNS, RAIDERS (counting down as they are destroyed or leave), AMMO, and RELOADING / GUN HIT. Row 23 shows "ARROWS AIM  UP/DOWN FUSE  SPACE FIRE  R RELOAD  P PAUSE  ESC QUIT". M does nothing. |
| Not tried | Wave end: "WAVE BEATEN - 200 FOR EACH TOWN STANDING", and the sky gets a little lighter after waves 1, 2 and 3. |
| Not tried | After wave 4: the sky turns to dawn (blue-violet at the top, orange at the horizon), "DAWN - NIGHT 1 HELD - 500 A TOWN, DAMAGE MENDED", +500 for each standing town, and each damaged town is redrawn a step better. After a pause: "NIGHT 2 - WAVE 5 - RAIDERS INBOUND", and the sky is dark again. |
| Not tried | A town hit still flashes the horizon red, at night and at dawn. |
| Not tried | Drones, warheads, the magazine, gun hits and sounds all behave as in the step 2 table. |
| Not tried | Game over when every town is ruined: "THE VALLEY HAS FALLEN - GAME OVER", then the front page. |

Played: much better, and it is clear what to do. But the controls were
disliked. The aim marker moved along a curve (elevation and fuse), too
slowly to react. Changed in step 3c.

## Step 3c: the aim marker moved directly (built 2026-12-13)

The arrows now move the burst point itself, straight across and up and
down. The gun takes its angle and fuse from a table made by
`tools/pack.py`, which flies the game's own shell for every angle and fuse.

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. The program ends at $5C6F. |
| Not tried | The cyan diamond starts in the middle of the sky. Left / Right move it straight across and Up / Down straight up and down (also W / A / S / D and the stick). A tap moves it a little (about 6 steps). Held, it speeds up within about a second to cross the screen in under 2 seconds. It stops at the screen's edges, above the towns, and below the top. |
| Not tried | The barrel swings to follow the marker. ELEV and the FUSE gauge change with it: higher and further means a longer fuse. |
| Not tried | Firing: the shell arcs up and bursts on, or within a step or two of, the marker, anywhere in the sky. The exception is a small patch right above the gun, where it bursts a little higher. |
| Not tried | Hitting bombers, drones, bombs and warheads feels quicker and easier than before. |
| Not tried | While the gun is hit (by a drone), the marker still moves but the gun won't fire. |
| Not tried | Row 23: "ARROWS AIM  SPACE FIRE  R RELOAD  P PAUSE  ESC QUIT". |

## Step 4: title, music, demo and high scores (built 2026-12-13)

| Status | Test |
|---|---|
| Passed | `make` builds with no errors. The program ends at $6CEB (the limit is $9800). |
| Passed | Start-up: the intro page. The valley, with SKYWATCH in large letters across the sky, each letter bobbing a little after the one before. The aim marker wanders slowly; the gun follows it and fires about every 1.5 seconds; the shells burst on the marker. No gunfire or explosion sounds. Rows 20-23: the tag line, how to play, "PRESS SPACE OR FIRE ...", the keys. |
| Passed | The title tune ("Night Watch", A minor, about 21 seconds) plays and loops through all three title pages. |
| Passed | After about 12 seconds: the demo. Wave 3 begins ("WAVE 3 - RAIDERS INBOUND"), row 23 shows "- DEMO - ...". The marker chases the lowest raider, leads it, slows near it and fires. No effects or explosions are heard; the tune carries on. The score counts but the HIGH figure does not change. |
| Passed | The demo ends after about 40 seconds, or about 4 seconds after the valley falls. Then the high score page: plain text, "S K Y W A T C H", "TOP GUNNERS", five lines (first time: ACE 8000, GUN 6000, OWL 4000, FOX 2000, SKY 1000). After 7 seconds: back to the intro. |
| Passed | Space, an arrow or a joystick button starts a game from each page (keys held from before are ignored for a second). Esc on any page returns to DOS/65 with the screen restored. |
| Passed | A game starts with a short rising call ("Stand To"). Firing during it cuts it short; that's expected. |
| Passed | Dawn (after wave 4) plays "First Light". |
| Passed | When the valley falls, "The Valley Falls" plays in full, with no explosions cutting in. |
| Passed | A score above 1000: after the game, the entry page. Initials can be typed, Backspace / Left takes one back, Enter or Space finishes. The joystick works too: up / down change the letter, the button moves on. The start tune plays. The table is shown with the new line. |
| Passed | Run SKYWATCH again: the new table and the HIGH figure are kept (SKYWATCH.HI on the current drive). |
| Passed | Esc during a game with a high enough score also goes to the entry page. |
| Passed | In a game: no logo, all the usual sprites (shells, flak, raiders) still show. With many raiders at once nothing goes missing (22 object slots now, was 24). |

User report, 2026-12-13: "looks good, game play feels fine." The rows were passed on that overall
report, not checked one by one.

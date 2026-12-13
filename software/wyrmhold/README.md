# Wyrmhold

Wyrmhold is an original top-down fantasy role-playing game for the **6502PC** running
**DOS/65**, written in 65C02 assembly (ca65). All of its maps, monsters, text, art, music
and sound effects are original work for this project.

A dragon sleeps beneath the eastern peaks, sealed in by an old ward. King Aldren of
Wyrmhold needs a champion to recover the lost Wyrm Key, break the ward, and end the
wyrm. You explore a scrolling overworld, trade in two towns, fight monsters in turn-based
combat, and descend into a shrine, a crypt and the dragon's lair. A full run takes about
30 to 60 minutes.

- A 64x64 tile overworld in the video card's multicolor tile mode, gliding one tile per
  step, with day and night.
- The hero, monsters, townsfolk and effects are hardware sprites; the dragon and the
  Barrow King are giants.
- Music for each region and place on the AY-3-8910, with sound effects over it.
- Two towns, a castle, a shrine, a crypt and the dragon's lair, each with its own look.
- Dialog windows with portraits, a field guide, a saved game, and a gentler difficulty.

This file has three parts: [playing the game](#playing-wyrmhold), [building
it](#building), and [how it works](#how-it-works) for anyone reading or changing the
code.

---

# Playing Wyrmhold

## What you need

- A 6502PC with the memory-mapped video card (multicolor mode and sprites) and the
  AY-3-8910 sound board.
- DOS/65 with **`WYRMHOLD.COM`** and **`WYRMHOLD.GFX`** on the same drive. The `.GFX` file
  holds the art and music and must come from the same build as the `.COM` file. If it is
  missing or doesn't match, the game says so and returns to DOS.
- A joystick in port 1, if you like (optional).

Run `WYRMHOLD` from the drive that holds both files.

## Starting a game

The title screen shows the overworld, the Wyrmhold logo and a passing dragon while the
theme plays. Then press:

| Key | |
|-----|--|
| **C** | Continue your saved journey (offered only when there is a good save) |
| **E** | Begin a **gentle quest** |
| any other key | Begin a new quest |

A **gentle quest** is the same adventure with softer edges: monsters and dragon fire do
half damage (at least 1), wounds mend twice as fast, and monsters drop twice the gold. The
choice is kept in your save, and the field guide shows "Gentle quest" at the bottom. If
the game feels too hard, try it.

## The screen

```text
+------------------------------------------------------------------+
|                                                                  |
|               the map: 20 x 10 tiles, the hero centred           |
|                                                                  |
+------------------------------------------------------------------+
| (heart) HP ######## 34/40  (star) LV 3  XP 120  (coin) 45  (bread) 230 ...
| Northreach   Quest: Find the Wyrm Key   (key)   Road: saves ration
| The Orc hits you for 3!                                          |
| You hit the Orc for 6!                                           |
+------------------------------------------------------------------+
```

- **Status bar, first row:** health (a gauge and the numbers), level, experience, gold,
  provisions, healing potions, weapon, armor.
- **Status bar, second row:** where you are (a region outdoors, or the place's name), the
  current objective, a key once you carry the Wyrm Key, and your status: the ground under
  you, or a warning. Warnings (poisoned, health low, food low) show in yellow.
- **Message log:** the last two things that happened.

## Controls

| Key | Action |
|-----|--------|
| `W` `A` `S` `D` (or `K` `H` `J` `L`) | Move north, west, south, east. Walk into a monster to attack it. |
| `T` | Talk, search, or use where you stand: shop counters, people, the king, stairs, the cairn, the reed ford, the waystone |
| `G` | Guard for a turn: blows land 2 lighter, and wounds mend faster |
| `P` | Drink a healing potion |
| `V` | Save your journey (outdoors only) |
| `M` | Sound: music and effects, effects only, or off |
| `?` | Field guide: controls, tips, the current objective, and what you have found |
| `Q` | Quit to DOS (asks first) |
| `1`-`5`, `X` | In a shop: buy, or leave |

A joystick in port 1 also works: the stick moves, fire A is `T` and fire B is `G`.

The game is turn-based. Moving, attacking, guarding and drinking a potion each take a
turn, and then the monsters act. The field guide, saving, the sound key and refused
actions take no turn. While you wait, the world stays still apart from water, idle
townsfolk and a little animation.

## Your hero

You begin with 40 health, 50 gold, 250 provisions, a dagger and plain clothes.

### Health and healing

- **Wounds mend on their own:** one point every 4 turns, as long as you have food and are
  not poisoned. A guarded turn counts double, so `G` is also "rest".
- **Healing potions** (`P`) restore up to 20 health and cure poison. You can carry 9.
- **Shops** heal you fully for a few gold.
- **Leveling up** heals you fully.
- If your health reaches 0, the journey ends.

### Provisions

Every step costs food:

| Ground | Cost per step |
|--------|---------------|
| Roads and bridges | free |
| Most ground, and indoors | 1 |
| Marsh | 2 |
| Wearing plate armor | +1 on every step |

If your provisions run out, you starve. Buy more in either town; Valehaven sells them
cheaper. "Food low" warns you at 25.

### Poison

Snakes and marshes can poison you. Poison takes 1 health a turn for a few turns and stops
natural healing. A potion cures it. Leather armor halves your chance of being poisoned.

### Experience and levels

Defeated monsters give experience. You reach the next level at 20 times your current
level (level 2 at 20 XP, level 3 at 40, and so on), up to level 12. Each level adds 10 to
your maximum health and heals you fully.

## Combat

Walk into a monster to attack it. After your move, every monster nearby takes its turn:
moving toward you, or attacking if it is beside you.

### Weapons

| Weapon | Damage | Notes |
|--------|--------|-------|
| Fists | 1-2 | |
| Dagger | 1-4 | One blow in four is a critical hit for +4. You start with it. |
| Sword | 4-7 | Steady |
| Axe | 1-12 | Hits hard, but unevenly |

Fighting from **hills** adds 2 to your blows.

### Armor

| Armor | Blows reduced by | Notes |
|-------|------------------|-------|
| Clothes | 0 | You start with it. |
| Leather | 1 | Resists venom: half the chance of poison from snakes and marshes |
| Chain | 2 | Balanced |
| Plate | 4 | The best defense, but eats an extra provision every step |

A blow always does at least 1. Guarding (`G`) takes another 2 off each blow, still
leaving at least 1. Dragon fire ignores armor and guarding.

### Monsters

| Monster | Health | Hits up to | XP | Gold | Habits |
|---------|--------|------------|----|------|--------|
| Orc | 6 | 4 | 3 | up to 3 | Plain fighters |
| Snake | 4 | 3 | 2 | - | Surges two steps at a time; its bite can poison |
| Skeleton | 8 | 5 | 5 | up to 2 | Stands guard until you come near, then wakes with a rattle |
| Thief | 5 | 3 | 4 | up to 11 | Steals up to 8 gold and runs; fights if you have no gold |
| Troll | 14 | 7 | 10 | up to 7 | Slow, but regenerates; its blows shake the ground |
| Wyrm Warden | 24 | 8 | 25 | - | Guards the Wyrm Key; surges two steps at a time |
| Barrow King | 50 | 9 | 60 | - | A giant skeleton in the optional crypt |
| The dragon | 40 | 12 | 50 | up to 39 | Breathes fire down a warned lane |

Monsters on the overworld depend on the region: **Northreach** (the north) has more orcs
and skeletons, **Wyrmhold Vale** (the middle) a mix, and the **Sunken March** (the
southern marsh) snakes, thieves and trolls. After the king opens the dragon's lair, new
groups are tougher. Forests hide you from monsters more than five steps away.

**The dragon's breath:** when the dragon shares a row or column with you, it marks a lane
of fire on the map and breathes along it on its next turn, for 6-12 damage. Step out of
the lane before it breathes.

## Places

![The overworld](docs/overworld.png)

*The whole overworld (made by `tools/map_preview.py`). It shows every place, so skip it if
you would rather explore.*

| Place | Where | What is there |
|-------|-------|---------------|
| **Wyrmhold Castle** | North, in the middle, across a bridge (you start nearby) | King Aldren and the quest |
| **Eastmere** | Northeast, on the coast | The outfitter: cheaper arms and armor |
| **Valehaven** | West of centre, on the river | The market: cheaper healing, food and potions |
| **The Sunken Shrine** | Far south, on an island in the marsh | The Wyrm Warden and the Wyrm Key |
| **The dragon's lair** | East, in the peaks | The dragon (sealed until the king opens it) |
| **The hilltop cairn** | West, in the hill country | A blessing, and a stair down to the **Barrow of the First King** |
| **The hunter's cache** | North, deep in the Northwood | Supplies |
| **The waystone** | On the road south of Valehaven | A clue to the way |
| **The reed ford** | In the marsh, beside the shrine island | A dangerous shortcut (`T`) |

Walk onto a town, the castle, a shrine or a lair to go in. Inside, a `<` stair (or the
gate in a town) takes you back out to where you came in.

### Shops

Stand at a shop counter and press `T`. Each "better" item is one step up (dagger to sword
to axe; clothes to leather to chain to plate).

| Item | Eastmere outfitter | Valehaven market |
|------|--------------------|------------------|
| 1) Heal to full | 15 gold | 5 gold |
| 2) Provisions | +75 for 25 gold | +150 for 15 gold |
| 3) Better weapon | 45 gold | 75 gold |
| 4) Better armor | 35 gold | 65 gold |
| 5) Healing potion | 30 gold | 12 gold |

The shop shows your gold and gear with their traits, and keeps them up to date as you buy.

### Chests and discoveries

- **Chests** in the lair hold one of: a purse of gold, provisions, a healing draught,
  old charts (experience), a saint's cordial (full health and no poison), a healing
  potion, or a better weapon or armor. Opened chests stay empty, even after a save.
- **The hunter's cache:** 40 gold and 75 provisions, once.
- **The hilltop cairn:** +5 maximum health, full healing and a cure, once. Then `T` on it
  goes down into the Barrow.
- **The waystone:** a clue to where things are; `T` repeats it.
- **The reed ford:** `T` at either end crosses the marsh channel at once, for 6 health and
  up to 20 provisions. It refuses when you have 6 health or less, or a monster blocks the
  far side.

## People

Press `T` near people to talk. A window opens with the speaker's portrait and words; any
key closes it, and the words stay in the message log.

- **King Aldren** sets the quest and moves it on at each stage.
- **Townsfolk** away from the counters pass on rumors that change as the quest moves on.
  Two people in each town take turns, so talk twice. Some rumors point to places off the
  road.
- Some places and foes have something to say when you arrive.

## The quest

The objective on the status bar always says what to do next:

1. **Seek Wyrmhold Castle.** Talk to King Aldren.
2. **Find the Wyrm Key.** It lies in the Sunken Shrine, guarded by the Wyrm Warden.
3. **Return to the ruler.** Aldren breaks the ward on the lair, heals you and gives you
   provisions.
4. **Enter the dragon's lair** and slay the dragon.
5. **Return to King Aldren** for the ending.

**Optional:** the Barrow of the First King lies beneath the hilltop cairn. Its guardians
are tough, and its king tougher. Taking his crown gives +10 maximum health, a full heal
and 100 gold, and changes the ending.

## Saving and loading

Press `V` anywhere on the overworld to save. There is one save, in `WYRMHOLD.SAV` on the
current drive, and each save replaces it. The game reads the save only when it starts:
to continue later, quit with `Q`, run `WYRMHOLD` again, and press `C` on the title screen.
You continue where you saved, with fresh monsters around you.

A save made by a build with a different overworld map or save format is refused, and the
title does not offer `C`. Saves keep working across builds that change neither.

## Sound

`M` switches between music and effects, effects only, and silence. With effects only, the
short tunes for treasure, quests and level-ups still play, because they tell you something
happened. The setting lasts until you leave the game; a fresh start has sound on.

## Tips for new adventurers

- **Talk to the king first,** then read the objective. The field guide (`?`) repeats it.
- **Buy leather early** if you are heading for the marsh; it halves the poison risk.
- **Carry potions.** Valehaven sells them for 12 gold. They also cure poison.
- **Rest with `G`** when no monster is near: it mends twice as fast as walking.
- **Keep to the roads.** They cost no food.
- **Fight from hills** for +2 damage, and retreat into forests to shake off pursuers.
- **Watch the dragon's lane.** When it marks the fire, step sideways out of it.
- **Save before a big fight** (outdoors, before you go in).
- **If it is too hard, start a gentle quest** (`E` on the title).

---

# Building

Builds run on Linux with cc65 (`ca65`, `ld65`), `srec_cat`, the cpmtools `cpmcp` and
`cpmrm`, and Python 3:

```sh
cd software/wyrmhold
make              # WYRMHOLD.COM and WYRMHOLD.GFX, copied into the disk image
make validate     # static checks of the sources and art (run after every change)
make assets       # repack the art into WYRMHOLD.GFX and assets.inc only
make clean        # remove build outputs
make pretty       # reformat every source file (originals copied to backup/)
```

`make` assembles `wyrmhold.asm` (which includes every other source file), links it with
`dos65.cfg` at `$0800`, converts it to `wyrmhold.com` with `srec_cat`, and copies
`WYRMHOLD.COM` and `WYRMHOLD.GFX` into `../../bin/6502PC/DOS65_6502PC.IMG`.

`WYRMHOLD.GFX`, `assets.inc` and `title_song.inc` are made from the text files in `art/`
by `tools/pack_assets.py`; `make` reruns it when the art changes. All three are
committed, so a build without art changes doesn't need Python.

`PYTHON=...` picks a different Python launcher. On Windows, run the tools with
`py -I`, for example `py -I tools/validate.py`.

After a build, `wyrmhold.map` lists the real end of the program as the symbols
`tea_end` and `high_end` (see [Memory](#memory)). The `TEA` segment line in the map ends
at `high_end`, not at `tea_end`.

---

# How it works

## The hardware

| Part | How Wyrmhold uses it |
|------|----------------------|
| Video card | **Multicolor tile mode with Mixed on:** a 320x160 map of 4x8-pixel cells (each up to four colors) above four 80-column text rows. A 16x16 tile is 4x2 cells. |
| Sprites | 32 hardware sprites, 16x16 in 15 colors, double size for the giants. The hero, monsters, people, the fire lane, slashes and sparkles. |
| Scrolling | Hardware X/Y scroll glides the map one tile per step; sprites are tweened to match. |
| Palette | A custom 16-color palette (`art/palette.txt`), re-tinted for day and night, fades and flashes. |
| Character generator | Terrain glyphs and their animation frames are rewritten at run time; text-row glyphs carry the status-bar icons. |
| AY-3-8910 | A three-voice, frame-ticked driver: region songs and jingles, with effects borrowing a voice. |
| Joystick | Read through the AY's I/O port. |
| DOS/65 | PEM file calls load `WYRMHOLD.GFX` and read and write `WYRMHOLD.SAV`; FARCALL for the console. |

[VIDEO_PROGRAMMERS_REFERENCE.md](../../dos65_docs/VIDEO_PROGRAMMERS_REFERENCE.md) and
[SOUND_PROGRAMMERS_REFERENCE.md](../../dos65_docs/SOUND_PROGRAMMERS_REFERENCE.md) (in `dos65_docs`)
describe the video card and sound board.
[AV_OVERHAUL.md](docs/history/AV_OVERHAUL.md) is the design behind the graphics and sound.

## Memory

| Range | Contents |
|-------|----------|
| `$0000`-`$00FF` | Zero page: pointers and scratch (`defines.asm`), `$32` is the system's FARCALL number |
| `$0800`-`tea_end` | The program and everything the game reads while the video card is paged in |
| `tea_end`-`$9FFF` | Free (padding in the `.COM` file) |
| `$A000`-`high_end` | `high.asm`: interior maps and message-log text |
| `$B800`- | DOS/65 |

The video card is mapped in at `$A000` only briefly, by `vid_enter`/`cg_enter`, with task
1 active; everything else runs with task 0 and plain RAM at `$A000`. So anything read
while the video is paged in (status bar, dialog and shop text, field guide text, strings
printed with `PRINTMSG`) **must stay below `$A000`**. Text only ever printed to the message
log (`PRINTMSG_MSG`, which copies it to a buffer first) and the interior map sources (read
by the map decoder) live in `high.asm`. Assembly-time checks stop the build if the program
reaches `$A000` or `high.asm` reaches `$B800`.

In video RAM, the asset store holds the two terrain glyph sets with their metatile tables
and animation frames (one page each), the 64 sprite patterns (two pages), and the music.
About 1.6 KB of video RAM is free; all 64 sprite patterns and the indoor glyph set are
full, so new art has to reuse or recolor what is there.

## Program flow

`wyrmhold.asm` starts by selecting 80-column mode, loading `WYRMHOLD.GFX` into video
RAM, decoding the overworld, reading any save and showing the title. `start_game` then
continues the save or begins a new (or gentle) quest, and `game_loop` runs until the
hero dies, wins or quits.

Each pass of `game_loop` checks for the end of the game, reads a key (or the joystick),
and either acts or, with no key, runs `idle_tick` (water, bobbing sprites, wandering
townsfolk, sound). An action that takes a turn is followed by `mon_act` (every monster
acts) and `process_status` (poison and natural healing), then `full_redraw`, then
`dlg_pending` (a speech that the turn raised).

### Places

`loc` says where the hero is: `LOC_WORLD` (0), `LOC_TOWN`, `LOC_DUNG`, `LOC_CASTLE`,
`LOC_SHRINE`, `LOC_BARROW`. The overworld is decoded once into its own buffer. Each
interior is decoded from its map source into `locmap` when entered (`decode_*` in
`world.asm`), so it is always fresh; anything that must stay changed (opened lair
chests, the slain Barrow King) is a bit in `discovery_flags` and is applied after
decoding. Map sources are rows of characters (`#` wall, `.` floor, `<` stair, `$` chest
and so on), and `terrain_mt` picks the art: outdoors a tile or its variant, indoors the
place's row of `interior_tile_mt`.

### Monsters

Up to 12 monsters live in parallel tables (`mon_type`, `mon_x`, `mon_y`, `mon_hp`,
`mon_state`). Their types' stats are tables in `entity.asm` (`mtype_hp`, `mtype_atk`,
`mtype_xp`, `mtype_gold`, `mtype_spr`). `mon_act` gives each its turn: most step toward
the hero or attack (`mon_step_or_attack`); special types have their own routine (snakes
and the Warden surge, skeletons and the Barrow King wake, thieves steal and flee, trolls
regenerate, the dragon arms and fires its breath). Overworld monsters are saved and
restored around interiors, and spawned by region from encounter tables.

### Text, dialog and quests

- `PRINTMSG_MSG label` adds a line to the two-line message log.
- `DIALOG speaker, line1, line2` opens a speech window: a speaker is a portrait plus a
  color offset (`DLG_*` in `ui.asm`), so one portrait makes several faces. Speeches raised
  in the middle of a turn are queued in `dlg_pend` and shown after the redraw.
- `queststate` (0-5) drives the objective, the king's words and the rumors;
  `discovery_flags` records the one-time discoveries, the lair chests, the crown and the
  gentle quest.

### Sound

`sound.asm` is ticked once a frame. Songs and jingles are compiled from `art/music.txt`;
the region's song is copied into a RAM buffer when the place changes, and jingles play
over it, then the song resumes. Effects (`sfx_*`) borrow voice A, C or both for their
length. The `M` setting gates only the volumes that reach the chip, so the music keeps its
place while muted.

### Saving

`WYRMHOLD.SAV` is one 128-byte record: `"WYRMSAV"`, a version byte, a checksum of the
decoded overworld, the state block (`px` through `attack_flags` in `wyrmhold.asm`), a
check byte and padding. Saving is allowed only outdoors, because every interior is rebuilt
when entered, so the state block is the whole journey. Change the state block and you must
bump `SAVE_VERSION` in `save.asm`; spare bits in existing bytes (as the gentle quest uses)
keep old saves working.

## Art and assets

The art is plain text in `art/`, packed by `tools/pack_assets.py`:

| File | Contents |
|------|----------|
| `palette.txt` | The 16 colors (each channel on the card's 8-level grid) |
| `tiles.txt` | 16x16 map tiles as hex digits, in glyph sets (`world`, `inside`); copies with `from OTHER [shift N] [a=b ...]` cost no glyphs; `flow NAME` makes a tile drift |
| `sprites.txt` | 16x16 sprites (`.` transparent), copies with moves, flips and recolors, and 32x32 `sprite32` pictures (the portraits, the dragon) |
| `hud.txt` | The status-bar icons, as 7x8 text-mode glyphs |
| `music.txt` | Songs and jingles: voices, volumes, notes and lengths, checked bar by bar |

Each file's header explains its format. The packer checks the card's limits (four colors
per cell, glyph and sprite counts, video RAM) and writes:

- `WYRMHOLD.GFX`: a header (`"WYRMGFX"` and `GFX_VERSION`), then chunks (video RAM data,
  character generator glyphs) loaded straight into the video card at start-up.
- `assets.inc`: the numbers the code uses (`SP_*` sprites, `MT_*` tiles, `HG_*` icons,
  music offsets).
- `title_song.inc`: the title theme, which plays before the `.GFX` file is loaded.

Bump `GFX_VERSION` when the file's layout changes; the game refuses a mismatched file.

## Source layout

| File | Purpose |
|------|---------|
| `wyrmhold.asm` | Entry point, main loop, game state, title and end strings; includes the rest, `high.asm` last |
| `defines.asm` | System equates, palette and color constants, tile, monster and quest constants, zero page |
| `macro.asm` | 16-bit helpers, `FARCALL`, `PRINTMSG`, `DIALOG` |
| `gfx.asm` | Loads `WYRMHOLD.GFX`; glyph sets, palettes, fades, day and night, flowing water |
| `video.asm` | Video paging, text rows, framed text pages, `terrain_mt` |
| `scroll.asm` | Map drawing and hardware-scroll glides |
| `sprites.asm` | The hero, monsters, townsfolk and effects as sprites; idle animation |
| `sound.asm` | PSG driver: songs, jingles, effects, the sound option, joystick |
| `world.asm` | Overworld and Barrow maps, tile properties, interior styles, map decoding |
| `high.asm` | Interior maps and message-log text (the `$A000` window) |
| `player.asm` | Movement, food, terrain, discoveries, chests, potions, place changes |
| `entity.asm` | Monsters: tables, spawning, regional encounters, behavior |
| `combat.asm` | Combat, the gentle quest, status effects, healing over time, levels |
| `town.asm` | Shops and townsfolk rumors |
| `castle.asm` | King Aldren and the quest's progress |
| `shrine.asm` | The Sunken Shrine, the Drowned Priestess and the Wyrm Key |
| `barrow.asm` | The Barrow of the First King |
| `ui.asm` | Status bar, message log, dialog windows, speeches, field guide |
| `title.asm` | Title screen |
| `ending.asm` | Victory and defeat screens |
| `save.asm` | Saving and loading `WYRMHOLD.SAV`; `start_game` |
| `rng.asm` | Random numbers (seeded by the title's timing) |
| `art/` | Palette, tiles, sprites, icons and music, as text |
| `docs/` | Images for this file; `docs/history/` holds the design plans the game was built from |
| `tools/` | Asset packer, validator, map preview, art editors and mockups |
| `mctest/` | The video-mode test program run before the graphics overhaul |

## Tools

| Tool | Use |
|------|-----|
| `tools/pack_assets.py` | Art to `WYRMHOLD.GFX`, `assets.inc`, `title_song.inc` (`make assets`) |
| `tools/validate.py` | Static checks (`make validate`): map sizes and reachability, tile and sprite tables, text that must fit its box, sound and dialog wiring, the save block, the link map, the Makefile |
| `tools/map_preview.py OUT.png [--place NAME]` | Draws the overworld, or an interior: `eastmere`, `valehaven`, `dung`, `castle`, `shrine`, `barrow` |
| `tools/metatile-editor.html`, `tools/mc-mockup.html` | Browser tools for drawing tiles and checking a frame against the card's rules |

## Working on the code

- **Run `make validate` after every change.** It knows many of the rules below and fails
  loudly. It cannot assemble, so build too.
- **One segment only.** The program is one `TEA` segment at `.ORG $0800`; ca65's absolute
  program counter is shared between segments, so a second segment gives wrong addresses.
  `high.asm` is placed by padding to `$A000` instead.
- **Strings read with the video paged in stay below `$A000`** (see [Memory](#memory)).
- **FARCALL trashes A**, `rowbase` trashes `tmp0`, and `prmsg` uses `strp` as scratch:
  don't hold values there across those calls.
- **Branches reach 127 bytes.** When code grows, a `B..` may need to become a `JMP`.
- **A flowing tile's left and right neighbours must use the same art,** or its drifting
  picture is cut at the tile edges.
- **New art has to fit.** Sprite patterns and the indoor glyph set are full: recolor a
  tile (`from OTHER a=b`), reuse a sprite at double size, or recolor a portrait with a
  sprite color offset.

### Adding things

- **A rumor:** add a line to `town_rumors` or `town_rumors2` in `town.asm` (two towns by six
  quest stages; at most 75 letters after the speaker's name).
- **A speech in the middle of a turn:** add an `SPK_*` and a row to the `spk_*` tables in
  `ui.asm`, then `LDA #SPK_x` / `STA dlg_pend` where it happens.
- **A monster type:** add a column to each `mtype_*` table in `entity.asm`, a name to
  `mon_names` in `combat.asm`, raise `NUM_MTYPE`, and give it a sprite.
- **A map tile:** add it to `art/tiles.txt` (a recolor if the glyph set is full), map it in
  `interior_tile_mt` or `tile_variant`, and `make assets`.
- **An interior:** a map source (in `high.asm` if it is only decoded), a `decode_*`
  routine, a `LOC_*`, a row of `interior_tile_mt`, an entry in `loc_song`, and an `enter_*`
  routine that sets the place up.

## Testing

Hardware results are kept in `HARDWARE_TESTS.md`: each change gets a section of tests,
marked Passed when they work on the 6502PC. The plan and the history of each step are in
[docs/history/improvements.md](docs/history/improvements.md).

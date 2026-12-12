# Wyrmhold

Wyrmhold is an original top-down fantasy RPG for the **6502PC** running **DOS/65**, written
in 65C02 assembly (ca65). All of its maps, monsters, text, art, music and sound effects are
original work for this project.

The map is drawn in the video card's multicolor tile mode: a 20x10 view of 16x16 tiles that
glides one tile per step, with the hero, monsters, townsfolk and effects as hardware
sprites. Four 80-column text rows below the map hold the status bar and the message log.
The AY-3-8910 plays music for each region and place, with sound effects mixed over it.

## The quest

King Aldren of Wyrmhold needs the lost Wyrm Key before the dragon's lair can be opened.
Visit the castle for your commission, gather supplies and rumors in Eastmere and
Valehaven, cross the Sunken March to the Sunken Shrine, and defeat the Wyrm Warden for the
key. Bring it to Aldren, who opens the lair. Slay the dragon there, then return to the
castle.

Off the main road, a hilltop cairn in the western hills hides the **Barrow of the First
King**. It is optional and dangerous. Its king's crown makes you stronger and changes the
ending.

A full run takes about 30 to 60 minutes.

## What you need

- A 6502PC with the memory-mapped video card (multicolor mode and sprites) and the AY-3-8910
  sound board.
- DOS/65 with **`WYRMHOLD.COM`** and **`WYRMHOLD.GFX`** on the same drive. The `.GFX` file
  holds the art and music and must come from the same build as the `.COM` file. If it is
  missing or does not match, the game says so and returns to DOS.
- A joystick in port 1 (optional).

## Playing

Run `WYRMHOLD` from the drive that holds both files. On the title screen, press any key
to begin a new quest, or **C** to continue a saved one (shown only when a save is there).

| Key | Action |
|-----|--------|
| `W` `A` `S` `D` (or `K` `H` `J` `L`) | Move north, west, south, east. Walk into a monster to attack it. |
| `T` | Talk, search, or use where you stand: shop counters, people, stairs, the cairn, the reed ford |
| `G` | Guard for a turn: blows land 2 lighter, and wounds mend faster |
| `P` | Drink a healing potion (heals up to 20, cures poison) |
| `V` | Save the journey (outdoors only) |
| `M` | Sound: music and effects, effects only, or off |
| `?` | Field guide: controls, terrain, and the current objective |
| `Q` | Quit to DOS (asks first) |
| `1`-`5`, `X` | In a shop: buy, or leave |

A joystick in port 1 works too: the stick moves, fire A is `T` and fire B is `G`.

Moving, fighting, guarding and drinking take a turn. The field guide, saving, the sound
key and refused actions do not.

### Tips

- **Wounds mend as you go**, one point every few turns, as long as you are fed and not
  poisoned. Guarding speeds it up. Potions from the towns are your emergency healing.
- **Watch your provisions.** Each step costs food. Roads cost less, and marshes cost more
  and can poison you. You can buy food in both towns.
- **Terrain matters.** Forests hide you from distant monsters, and hills add 2 to your blows.
- **Gear has character.** Daggers can strike critically, swords are steady, axes hit hard
  but unevenly. Leather resists venom, chain is balanced, and plate guards best but eats
  more food.
- **Monsters have habits.** Snakes surge and poison, skeletons wait until you come near,
  thieves steal and run, and trolls regenerate. The dragon's breath runs along a marked
  lane, so step out of it.
- **Talk to people** (`T`). Townsfolk rumors change as the quest moves on, and some point
  to places off the road.

### Saving and loading

Press `V` anywhere on the overworld to save. There is one save, in `WYRMHOLD.SAV` on the
current drive, and each save replaces it. The game reads the save only when it starts.
To continue later, quit with `Q` and run `WYRMHOLD` again, then press `C` on the title
screen.

A save made by a build with a different overworld map or save format is refused, and the
title does not offer `C`. Saves keep working across builds that change neither.

## Building

Builds run on Linux with cc65 (`ca65`, `ld65`), `srec_cat`, the cpmtools `cpmcp` and
`cpmrm`, and Python 3:

```sh
cd software/wyrmhold
make
```

The Makefile assembles `wyrmhold.asm` (which includes every other source file), links it
with `dos65.cfg` at `$0800`, converts it to `wyrmhold.com`, and copies `WYRMHOLD.COM` and
`WYRMHOLD.GFX` into `../../bin/6502PC/DOS65_6502PC.IMG`.

`WYRMHOLD.GFX` and `assets.inc` are made from the text files in `art/` by
`tools/pack_assets.py`. `make` reruns it when the art changes, and `make assets` runs it on
its own. Both outputs are committed, so a build without art changes doesn't need Python.

### Memory

The program loads at `$0800`. Code and everything the game reads while the video card is
paged in must end below `$A000`. Interior maps and message-log text live in `high.asm`,
which is placed at `$A000` and must end below DOS/65 at `$B800`. Assembly-time checks stop
the build if either limit is passed. `wyrmhold.map` lists the real ends as the symbols
`tea_end` and `high_end`. The `TEA` segment line in the map ends at `high_end`, not at
`tea_end`.

### Checking

```sh
make validate
```

`tools/validate.py` is a static check of the sources and art: map sizes and reachability,
tile and sprite tables, text that must fit its box, sound and dialog wiring, the save
block, and the link map. Run it after every change. `PYTHON=...` picks a different Python
launcher. On Windows, use `py -I tools/validate.py`.

`tools/map_preview.py OUT.png` draws the overworld, and `--place NAME` draws an interior:
`eastmere`, `valehaven`, `dung`, `castle`, `shrine` or `barrow`.

Hardware test results are kept in `HARDWARE_TESTS.md`. The plan and design notes are in
`improvements.md` and `AV_OVERHAUL.md`.

## Source layout

| File | Purpose |
|------|---------|
| `wyrmhold.asm` | Entry point, main loop, game state, includes; `high.asm` last |
| `defines.asm` | System equates, palette, tile and monster constants, zero page |
| `macro.asm` | 16-bit helpers, FARCALL, message and dialog macros |
| `gfx.asm` | Loads `WYRMHOLD.GFX` into video RAM; palettes, fades |
| `video.asm` | Video paging, the map and text rows, framed text pages |
| `scroll.asm` | Map drawing, hardware-scroll glides, sprite movement |
| `sprites.asm` | The hero, monsters, townsfolk and effects as sprites |
| `sound.asm` | PSG driver: region music, jingles, effects, sound option, joystick |
| `world.asm` | Overworld and Barrow maps, tile properties, map decoding |
| `high.asm` | Interior maps and message-log text (the `$A000` window) |
| `player.asm` | Movement, map changes, discoveries, chests, potions |
| `entity.asm` | Monsters: spawning, regional encounters, behavior |
| `combat.asm` | Combat, status effects, healing over time, levels |
| `town.asm` | Shops and townsfolk rumors |
| `castle.asm` | King Aldren and the quest's progress |
| `shrine.asm` | The Sunken Shrine and the Wyrm Key |
| `barrow.asm` | The Barrow of the First King |
| `ui.asm` | Status bar, message log, dialog windows, field guide |
| `title.asm` | Title screen |
| `ending.asm` | Victory and defeat screens |
| `save.asm` | Saving and loading `WYRMHOLD.SAV` |
| `rng.asm` | Random numbers |
| `art/` | Palette, tiles, sprites, status-bar icons and music, as text |
| `tools/` | Asset packer, validator, map preview, art editors and mockups |
| `mctest/` | The video-mode test program run before the graphics overhaul |
| `retired/` | Earlier renderers, kept for reference only; not built |

`VIDEO_PROGRAMMERS_REFERENCE.md` and `SOUND_PROGRAMMERS_REFERENCE.md` describe the video
card and sound board as the game uses them.

# Retired sources

Kept for reference only; nothing here is built. The game is `software/wyrmhold`
(the multicolor renderer, AV_OVERHAUL.md Phases 1-6), which supersedes all of it.

- `wyrm-hires/` - the early 140x192 hires renderer (hires.asm).
- `wyrm-onetile/` - the early one-glyph-per-tile text renderer.
- `tiles.asm` - the text-mode title's small glyphs and the old `cg_enter`/`cg_exit`
  (now in video.asm), retired with the old title in Phase 6 step 1.

Both renderer copies still carry the old `game_over_common` "THOU HAST FALLEN printed
twice" bug (the cause pointer parked in `strp`); it was fixed only in the main game.
Delete this folder whenever it is no longer wanted; git history keeps it.

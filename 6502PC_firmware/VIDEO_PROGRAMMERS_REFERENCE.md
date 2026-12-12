# ISA Video Card - Programmer's Reference

This document covers everything software needs to drive the ISA memory-mapped video card: how the
card appears on the bus, the memory map, the control registers, the format of every video mode, the
character generator and the color palette.

Applies to board revision V1.6 and the firmware in `pico/`.

---

## 1. How the card works

The card has two parts:

* **32 KB of SRAM** that sits in ISA memory space. The host reads and writes it like any other memory.
* **A Raspberry Pi Pico** that watches the ISA bus. Every time the host writes to video memory, the
  Pico stores the same byte in its own copy of video memory and acts on it. One Pico core watches
  the bus and the other generates the VGA picture.

What this means for software:

* **Write only.** The Pico never drives the bus. Reads from the window return whatever is in the
  SRAM, which is the last value the host wrote there. Reading back the screen works, but there is
  no status to read.
* **Registers are memory locations.** The control registers are at the start of the window, and
  tables such as the palette follow them. A read returns the last value written to that byte, not
  the state of the card.
* **No wait states or handshaking.** Write at full bus speed. The one exception is the flash save
  command (see [section 4.4](#44-device-commands-register-04)).
* **The display updates continuously.** Each frame is drawn from video memory at 60 Hz. Page,
  mode and palette changes wait for the start of the next frame, so they never tear
  ([section 4.6](#46-when-changes-take-effect)). There is no vertical-blank interrupt or status.

## 2. The memory window

The card decodes a 32 KB block of the ISA 1 MB memory space. Address lines A19-A15 are compared
against DIP switch SW2, so the window can start at any 32 KB boundary.

| SW2 switch | Address line |
|------------|--------------|
| 1          | A15          |
| 2          | A16          |
| 3          | A17          |
| 4          | A18          |
| 5          | A19          |

A switch that is **ON** (closed) matches a **0** on that address line. A switch that is **OFF**
(open) matches a **1**.

| Window base | SW2 1 2 3 4 5         |
|-------------|-----------------------|
| `F8000`     | OFF OFF OFF OFF OFF   |
| `F0000`     | ON  OFF OFF OFF OFF   |
| `E8000`     | OFF ON  OFF OFF OFF   |
| `E0000`     | ON  ON  OFF OFF OFF   |
| `D8000`     | OFF OFF ON  OFF OFF   |
| `D0000`     | ON  OFF ON  OFF OFF   |
| `C8000`     | OFF ON  ON  OFF OFF   |

Pick a block that nothing else in the system uses.

**All addresses in the rest of this document are offsets from the window base.** For example, with
the window at `F8000`, offset `$1000` is ISA address `F9000`.

### 2.1 Writing above the window

The Pico's video memory runs from `$0000` to `$9FFF`, which is more than the 32 KB window. The
Pico watches **every** ISA memory write and builds a 16-bit offset from it:

* bits 14-0 come from address lines A14-A0
* bit 15 is 0 when the write is inside the window and 1 when it is anywhere else

So there are two ways to write video memory:

| Offsets         | Write to                                          | Read back? |
|-----------------|---------------------------------------------------|------------|
| `$0000`-`$7FFF` | the window: ISA address = base + offset           | Yes, from the on-card SRAM |
| `$8000`-`$9FFF` | any 32 KB block **other than** the window: ISA address = block + (offset - `$8000`) | No |

Example with the window at `F8000`: offset `$8000` can be written at ISA address `F0000`, and
offset `$9000` at `F1000`. Any other 32 KB block works just as well.

Writes outside the window go only to the Pico. Nothing on the card stores them, so a read from
that address returns whatever normally lives there. Keep a copy in host memory if you need to
read these areas back.

Video memory ends at `$9FFF`. Writes that map above `$9FFF` are ignored.

## 3. Memory map

| Offset          | Size  | Contents                                   |
|-----------------|-------|--------------------------------------------|
| `$0000`-`$000F` | 16    | Control registers                          |
| `$0010`-`$00FF` | 240   | Extended registers ([section 4](#4-control-registers)) |
| `$0100`-`$012F` | 48    | Palette table ([section 5.2](#52-custom-palette)) |
| `$0130`-`$01FF` | 208   | Reserved for future tables                 |
| `$0200`-`$02FF` | 256   | Sprite table ([section 7.8](#78-sprites))   |
| `$0300`-`$0FFF` | 3328  | Reserved for future tables                 |
| `$1000`-`$177F` | 1920  | Text page 1 - characters                   |
| `$1800`-`$1F7F` | 1920  | Text page 1 - colors                       |
| `$2000`-`$277F` | 1920  | Text page 2 - characters                   |
| `$2800`-`$2F7F` | 1920  | Text page 2 - colors                       |
| `$3000`-`$377F` | 1920  | Multicolor page 1 - second color pair      |
| `$3800`-`$3F7F` | 1920  | Multicolor page 2 - second color pair      |
| `$2000`-`$547F` | 13440 | Hires / Quad Hires page 1                  |
| `$6000`-`$947F` | 13440 | Hires / Quad Hires page 2                  |
| `$2000`-`$3A3F` | 6720  | Mono Hires page 1                          |
| `$6000`-`$7A3F` | 6720  | Mono Hires page 2                          |
| `$2000`-`$88FF` | 26880 | Double Hires (one page only)               |
| `$4000`-`$7FFF` | 16384 | Default sprite pattern area (128 patterns, movable) |

Lores and Double Lores use the text page areas ([section 8](#8-lores-and-double-lores)).

The sizes above are for 80 column layouts. A 40 column page uses only the first 960 bytes of each
area, for example `$1000`-`$13BF`.

The areas overlap on purpose, as on the Apple II. Text page 2, the multicolor pages and Hires page 1
all share memory, so a program can't keep separate contents in them at the same time.

**Don't use `$0010`-`$0FFF` as scratch memory.** Writes to the reserved parts are ignored today,
but later firmware will give them meaning.

### 3.1 Upper memory

Offsets `$0000`-`$7FFF` are written through the window and can be read back. Offsets
`$8000`-`$9FFF` are written outside the window and are write-only ([section 2.1](#21-writing-above-the-window)).
Two display areas cross the `$8000` line:

| Area                       | Through the window (`$7FFF` and below) | Outside the window (`$8000` and up) |
|----------------------------|----------------------------------------|-------------------------------------|
| Hires / Quad Hires page 2  | rows 0-116 (row 117 starts at `$7FFE`) | rows 117-191, up to `$947F`         |
| Double Hires               | rows 0-174 (row 175 starts at `$7FB4`) | rows 175-191, up to `$88FF`         |

A row that starts just below `$8000` has its first bytes in the window and the rest above it.
Calculate the offset of each byte and route the write by whether it is below `$8000`.

## 4. Control registers

The original registers are at offsets `$00`-`$0F`. Extended registers for newer features start at
`$10` and can go up to `$FF`. Unassigned registers (currently `$0F` and `$18`-`$FF`) and undefined
values are ignored.

### 4.1 Register summary

| Reg   | Name                     | Write                                          |
|-------|--------------------------|------------------------------------------------|
| `$00` | Scanline emulation       | `$01` on, `$02` off                            |
| `$01` | Display page             | `$01` page 1, `$02` page 2                     |
| `$02` | Character generator address | glyph number 0-255                          |
| `$03` | Character generator data | one glyph row byte                             |
| `$04` | Device command           | `$00`, `$01`, `$02` (see 4.4)                  |
| `$05` | Text mode                | `$01` on, `$02` off                            |
| `$06` | Lores mode               | `$01` on, `$02` off                            |
| `$07` | Double Lores             | `$01` on, `$02` off                            |
| `$08` | Hires mode               | `$01` on, `$02` off                            |
| `$09` | Double Hires             | `$01` on, `$02` off                            |
| `$0A` | 80 column                | `$01` on, `$02` off                            |
| `$0B` | Mixed                    | `$01` on, `$02` off                            |
| `$0C` | Quad Hires               | `$01` on, `$02` off                            |
| `$0D` | Mono Hires               | `$01` on, `$02` off                            |
| `$0E` | Multicolor tile mode     | `$01` on, `$02` off                            |
| `$10` | Palette select           | `$01` custom palette table, `$02` built-in palette |
| `$11` | Scroll X, low byte       | 0-255, held until `$12` is written ([7.7](#77-scrolling)) |
| `$12` | Scroll X, high byte      | 0 or 1; applies the X position (0-319)         |
| `$13` | Scroll Y                 | 0-191 (0-159 in Mixed mode)                    |
| `$14` | Scroll mask              | bit 0 hide left column, bit 1 hide top row, bits 7-4 color |
| `$15` | Sprite pattern base      | patterns start at value x `$100` (default `$40`) ([7.8](#78-sprites)) |
| `$16` | Sprites                  | `$01` on, `$02` off                            |
| `$17` | Sprite table hold        | `$01` hold, `$02` release                      |

### 4.2 On/off registers

For registers `$00`, `$05`-`$0E`, `$10`, `$16` and `$17`, bit 0 turns the feature on and bit 1 turns it off. Other bits
are ignored. If both bits are set, the feature ends up off. Writing `$00` changes nothing.

Register `$01` works the same way: bit 0 selects page 1 and bit 1 selects page 2.

Registers `$02`, `$03` and `$11`-`$15` take a value instead.

### 4.3 Power-on state

| Setting            | State at power-on                         |
|--------------------|-------------------------------------------|
| Text mode          | **on**                                    |
| All other modes and flags | off                                |
| Page               | 1                                         |
| Palette            | built-in                                  |
| Multicolor scroll  | X = 0, Y = 0, nothing hidden              |
| Sprites            | off, hold off, pattern base `$4000`      |
| Scanline emulation | from saved configuration, otherwise off   |
| Character set      | from saved configuration, otherwise the built-in font |
| Pico video memory  | all zero                                  |
| On-card SRAM       | random                                    |

Because the Pico's copy starts at zero and the SRAM starts random, clear the video memory you are
going to use at start-up so reads match the screen.

### 4.4 Device commands (register `$04`)

| Value | Command                                                               |
|-------|-----------------------------------------------------------------------|
| `$00` | Load defaults: scanline emulation off, built-in character set         |
| `$01` | Load the saved configuration from flash (defaults if none is saved)   |
| `$02` | Save the current configuration to flash                               |

The saved configuration holds **only** the scanline emulation setting and the full character
generator (all 256 glyphs). Modes, page, palette, scroll position, sprite settings and video
memory aren't saved.

Saving erases and programs a flash sector. While that happens the Pico stops watching the bus,
so **writes made during a save are lost**. After `$02`, wait at least half a second before writing
to the card again.

### 4.5 Choosing a mode

Text (`$05`), Lores (`$06`), Hires (`$08`) and Multicolor (`$0E`) are separate flags. **Turn on
exactly one of them.** If more than one is on, the card draws each in turn, one per frame, and the
screen flickers.

The other flags change how the main mode is drawn:

| Flag                  | Applies to                                             |
|-----------------------|--------------------------------------------------------|
| Double Lores `$07`    | Lores                                                  |
| Double Hires `$09`    | Hires                                                  |
| Quad Hires `$0C`      | Hires                                                  |
| Mono Hires `$0D`      | Hires                                                  |
| 80 column `$0A`       | Text, Multicolor, and the text rows of Mixed mode      |
| Mixed `$0B`           | Lores, Hires, Multicolor                               |
| Page `$01`            | everything except Double Hires                         |

If more than one Hires variation is on, Mono beats Quad, which beats Double.

Example register writes for each mode (`$01` = on, `$02` = off):

| Mode              | `$05` | `$06` | `$07` | `$08` | `$09` | `$0A` | `$0C` | `$0D` | `$0E` |
|-------------------|-------|-------|-------|-------|-------|-------|-------|-------|-------|
| Text 40 column    | 01    | 02    |       | 02    |       | 02    |       |       | 02    |
| Text 80 column    | 01    | 02    |       | 02    |       | 01    |       |       | 02    |
| Multicolor 40     | 02    | 02    |       | 02    |       | 02    |       |       | 01    |
| Multicolor 80     | 02    | 02    |       | 02    |       | 01    |       |       | 01    |
| Lores             | 02    | 01    | 02    | 02    |       |       |       |       | 02    |
| Double Lores      | 02    | 01    | 01    | 02    |       |       |       |       | 02    |
| Hires             | 02    | 02    |       | 01    | 02    |       | 02    | 02    | 02    |
| Double Hires      | 02    | 02    |       | 01    | 01    |       | 02    | 02    | 02    |
| Quad Hires        | 02    | 02    |       | 01    | 02    |       | 01    | 02    | 02    |
| Mono Hires        | 02    | 02    |       | 01    | 02    |       | 02    | 01    | 02    |

Blank cells don't matter for that mode. Set Mixed (`$0B`) and Page (`$01`) as needed.

### 4.6 When changes take effect

The card reads its settings once, just before it starts drawing each frame, and uses them for the
whole frame. So a change made in the middle of a frame never shows on only part of the screen.

| Change                                                        | Takes effect              |
|---------------------------------------------------------------|---------------------------|
| Mode and variation flags (`$05`-`$0E`), page (`$01`)          | start of the next frame   |
| Palette select (`$10`) and palette table (`$0100`-`$012F`)    | start of the next frame   |
| Multicolor scroll and mask (`$12`-`$14`)                     | start of the next frame   |
| Sprite table (`$0200`-`$02FF`), registers `$15`-`$17`      | start of the next frame   |
| Sprite patterns                                               | as soon as the beam reaches it |
| Video memory (text, colors, graphics)                         | as soon as the beam reaches it |
| Character generator (`$02`/`$03`)                             | as soon as the beam reaches it |
| Scanline emulation (`$00`)                                    | next line                 |

A frame lasts 16.7 ms (60 Hz). The card has no way to tell the host when a frame starts, so use a
host timer where timing matters.

**Double buffering.** For smooth animation, show one page while drawing the other:

1. Draw the next picture into the page that isn't being shown.
2. Flip by writing register `$01`. The flip happens at the start of the next frame.
3. Wait at least 17 ms before drawing into the page you just hid. Until then it may still be on
   screen.

Double buffering works in Text, Multicolor, Lores, Hires, Quad Hires and Mono Hires. Double Hires
has only one page.

## 5. Display output and colors

* VGA 640x480 at 60 Hz (25.2 MHz pixel clock), 3 bits each of red, green and blue.
* Every mode draws each source line twice, so 192 source lines become 384 screen lines. A
  48-line black border sits above and below.
* Text, Lores and Hires images are 560 pixels wide with a 40 pixel black border on the left.
  Multicolor images use the full 640 pixel width.
* Scanline emulation (register `$00`) replaces the second copy of each line with black, to look
  like a CRT.

### 5.1 Palette

All modes take their colors from one 16-entry palette, and a color in video memory is always a
4-bit index into it. The palette can be the built-in one below or a custom one loaded by the host
([section 5.2](#52-custom-palette)).

Built-in palette:

| Index | Color          | RGB           |
|-------|----------------|---------------|
| 0     | Black          | `00 00 00`    |
| 1     | Blue           | `00 00 AA`    |
| 2     | Green          | `00 AA 00`    |
| 3     | Cyan           | `00 AA AA`    |
| 4     | Red            | `AA 00 00`    |
| 5     | Magenta        | `AA 00 AA`    |
| 6     | Brown          | `AA 55 00`    |
| 7     | Light gray     | `AA AA AA`    |
| 8     | Dark gray      | `55 55 55`    |
| 9     | Bright blue    | `00 00 FF`    |
| 10    | Bright green   | `00 FF 00`    |
| 11    | Bright cyan    | `00 FF FF`    |
| 12    | Bright red     | `FF 00 00`    |
| 13    | Bright magenta | `FF 00 FF`    |
| 14    | Yellow         | `FF FF 00`    |
| 15    | White          | `FF FF FF`    |

The two-color modes (Quad and Mono Hires) use palette entry 0 for 0 bits and entry 15 for 1 bits.
With the built-in palette that is black and white.

### 5.2 Custom palette

Each of the 16 palette entries can be set to any of 512 colors (8 levels each of red, green and
blue).

**Palette table.** 16 entries of 3 bytes at `$0100`-`$012F`:

| Offset              | Contents                  |
|---------------------|---------------------------|
| `$0100 + index*3`     | Red, 0-255                |
| `$0100 + index*3 + 1` | Green, 0-255              |
| `$0100 + index*3 + 2` | Blue, 0-255               |

Write full 8-bit values, as in an HTML color such as `#FF8000`. The card rounds each channel to the
nearest of its 8 levels:

| Level | 0   | 1    | 2    | 3    | 4    | 5    | 6    | 7    |
|-------|-----|------|------|------|------|------|------|------|
| Value | `00` | `24` | `49` | `6D` | `92` | `B6` | `DB` | `FF` |

**Turning it on.** Register `$10`: `$01` uses the palette table and `$02` goes back to the built-in
palette. At power-on the built-in palette is used and the table is all zero (black). **Fill all 16
entries before selecting the custom palette.**

The table is in the window, so it can be read back. Switching between the built-in and custom
palettes doesn't change the table. Writing the RGB values from the built-in table in
[section 5.1](#51-palette) gives exactly the built-in colors, which is a good starting point.

Changes to the table take effect at the start of the next frame. Updating entries frame by frame
gives fades and color cycling without redrawing anything. To fade, scale all three channels of
each entry towards 0. To cycle colors, rotate entries in the table.

## 6. Text mode

24 rows of 40 or 80 characters. Each character cell is 7x8 pixels and has its own foreground and
background color.

### 6.1 Layout

All screen memory is linear, one row after another with no gaps.

| Item           | Page 1                         | Page 2                         |
|----------------|--------------------------------|--------------------------------|
| Character byte | `$1000 + row*cols + col`       | `$2000 + row*cols + col`       |
| Color byte     | `$1800 + row*cols + col`       | `$2800 + row*cols + col`       |

`cols` is 40 or 80 depending on register `$0A`. Rows run 0-23 from the top and columns run from
the left.

### 6.2 Character byte

The character byte is a glyph number 0-255 in the character generator
([section 10](#10-character-generator)).

### 6.3 Color byte

| Bits | Meaning                       |
|------|-------------------------------|
| 3-0  | Foreground color (palette index) |
| 7-4  | Background color (palette index) |

`$1F` is white on blue. `$0F` is white on black.

There is no hardware cursor, blinking or inverse attribute. Use colors or glyphs for those.

### 6.4 Pixel size

| Mode      | Screen pixels per character |
|-----------|-----------------------------|
| 40 column | 14x16                       |
| 80 column | 7x16                        |

## 7. Multicolor tile mode

Multicolor mode turns each character cell into a tile with **four** colors. It uses the same
character grid, the same character and color bytes, and the same character generator as text mode.
It adds one more byte per cell for a second pair of colors.

Turn it on with register `$0E` = `$01` (and text mode off, see [4.5](#45-choosing-a-mode)).

### 7.1 Layout

| Item             | Page 1                     | Page 2                     |
|------------------|----------------------------|----------------------------|
| Tile (glyph) byte | `$1000 + row*cols + col`  | `$2000 + row*cols + col`   |
| Color byte       | `$1800 + row*cols + col`   | `$2800 + row*cols + col`   |
| Multicolor byte  | `$3000 + row*cols + col`   | `$3800 + row*cols + col`   |

`cols` is 40 or 80 depending on register `$0A`.

### 7.2 Tile colors

| Byte            | Bits 3-0 | Bits 7-4 |
|-----------------|----------|----------|
| Color byte      | FG       | BG       |
| Multicolor byte | FG2      | BG2      |

### 7.3 Tile pixels

A tile is 4 pixels wide and 8 rows tall. Each row comes from one character generator byte, with
2 bits per pixel. Bits 1-0 are the leftmost pixel.

| Bits | 7-6     | 5-4     | 3-2     | 1-0     |
|------|---------|---------|---------|---------|
| Pixel | 3 (right) | 2     | 1       | 0 (left) |

| Pixel value | Color |
|-------------|-------|
| `00`        | BG2   |
| `01`        | BG    |
| `10`        | FG2   |
| `11`        | FG    |

Example: a row that is FG, FG2, BG, BG2 from left to right is `00 01 10 11` in binary, which is
`$1B`.

All 8 bits of the glyph byte are used here, while text mode uses only bits 0-6. Glyphs designed
for multicolor won't look right as text, and the other way round.

### 7.4 Resolution

| 80 column flag | Tiles  | Pixels    | Screen pixels per tile pixel |
|----------------|--------|-----------|------------------------------|
| off            | 40x24  | 160x192   | 4x2                          |
| on             | 80x24  | 320x192   | 2x2                          |

The image is the full 640x384 pixels.

### 7.5 Mixed mode

With Mixed (`$0B`) on, rows 0-19 are tiles and rows 20-23 are normal text. The text rows use the
same character and color bytes, drawn as 7x8 text. Scrolling moves only the tile rows
([7.7](#77-scrolling)).

### 7.6 Sharing the character generator

There is one 256-glyph character generator. To show text and tiles at different times, either keep
the text glyphs and tile glyphs in different glyph numbers, or reload the character generator when
switching modes.

### 7.7 Scrolling

The tile map can be scrolled smoothly in both directions. The map wraps around at its edges, so
the screen is a window into a map that repeats: scroll far enough right and the left side of the
map comes back in at the right edge.

**Units.** Scroll positions are in small steps, so the same numbers work in 40 and 80 column mode:

| Register        | Range                      | One step         | Steps per tile                   |
|-----------------|----------------------------|------------------|----------------------------------|
| X (`$11`/`$12`) | 0-319                      | 2 screen pixels  | 4 (80 column) or 8 (40 column)   |
| Y (`$13`)       | 0-191 (0-159 in Mixed mode) | 2 screen lines (one glyph row) | 8                  |

X = 0, Y = 0 shows the map in its normal place. Increasing X moves the picture left (the view moves
right). Increasing Y moves the picture up (the view moves down). Values past the end wrap around.

The tile at the top-left corner of the screen is map column X / steps-per-tile and map row Y / 8.
The remainder is how far that tile has scrolled off the edge.

**Setting X.** X needs two bytes. Write the low byte to `$11` first, then the high byte to `$12`.
The low byte is held until the high byte is written, and the two take effect together, so the
picture never jumps to a half-written position. Always write both, even when the high byte hasn't
changed. Y is one byte, so a single write to `$13` is enough.

Like page flips, scroll changes take effect at the start of the next frame
([4.6](#46-when-changes-take-effect)).

**Mixed mode.** Only tile rows 0-19 scroll. The map wraps after row 19 (Y = 160 is the same as
Y = 0) and the four text rows at the bottom stay in place.

**Edge tiles and the scroll mask.** When X is not a whole number of tiles, the tile column cut off
at the left edge and the tile column cut off at the right edge are the **same** map column. Its
right part shows at the left edge and its left part at the right edge. Top and bottom work the
same way for rows. When you scroll through a map that is larger than the screen, that column has
to show old data at one edge and new data at the other, which it can't do.

Register `$14` hides the edge so you can update it out of sight:

| Bits | Meaning                                                                   |
|------|---------------------------------------------------------------------------|
| 0    | Hide the leftmost tile column (8 screen pixels in 80 column mode, 16 in 40 column mode) |
| 1    | Hide the top tile row (16 screen lines)                                   |
| 3-2  | Reserved, write 0                                                         |
| 7-4  | Palette entry to fill the hidden area with                                |

The hidden area is always at the screen edge; it doesn't move with the scroll. With the left
column hidden, 39 (or 79) columns are visible; with the top row hidden, 23 rows (19 in Mixed mode).

**Scrolling through a large map.** Keep a larger world map in host memory and copy it into the
tile map a column (or row) at a time. Map column `c` holds world column `w` when `c = w mod cols`.
Scrolling right one step at a time with the left column hidden:

1. Set X. Wait one frame (17 ms) so it is on screen.
2. If X is a multiple of the steps per tile, the tile column at the left edge is now completely
   hidden. Write the world column that comes in next at the right edge into it: world column
   X / steps-per-tile + cols.
3. Add one to X and repeat.

Scrolling left, down and up work the same way: always rewrite the column or row that is fully
hidden, with the data that will appear next at the opposite edge. See
[example 12.7](#127-smooth-scrolling-in-multicolor-mode).

Scrolling and page flipping can be used together. The scroll position applies to whichever page is
shown.

### 7.8 Sprites

Up to 32 sprites can be drawn over the tiles. Each sprite is a 16x16 pixel picture in up to 15
colors plus transparent. Sprites can be placed anywhere, including partly off screen, and moved
one step at a time, independently of the tiles.

**Turning them on.** Register `$16`: `$01` shows sprites, `$02` hides them all. Each sprite also has
its own "shown" bit in the sprite table. At power-on sprites are off and the table is all zero.

**Size.** A sprite pixel is the same size as an 80 column tile pixel: 2x2 screen pixels, so a
sprite is 32x32 screen pixels. At double size a sprite pixel is 4x4 screen pixels (the size of a 40
column tile pixel) and the sprite is 64x64 screen pixels.

#### Sprite table

The table at `$0200`-`$02FF` has 8 bytes per sprite. Sprite *n* starts at `$0200 + n*8`.

| Byte | Contents                                                                      |
|------|-------------------------------------------------------------------------------|
| 0    | X, low byte                                                                    |
| 1    | X, high byte                                                                   |
| 2    | Y, low byte                                                                    |
| 3    | Y, high byte                                                                   |
| 4    | Pattern number, 0-255                                                         |
| 5    | Flags (below)                                                                 |
| 6-7  | Reserved, write 0                                                             |

| Flag bits | Meaning                                                               |
|-----------|-----------------------------------------------------------------------|
| 0         | Shown                                                                 |
| 1         | Flip horizontally (mirror left-right)                                 |
| 2         | Flip vertically (upside down)                                         |
| 3         | Double size                                                           |
| 7-4       | Color offset, added to every non-transparent pixel value (wraps at 16) |

**Position.** X and Y are signed 16-bit numbers (-32768 to 32767) giving the top-left corner of the
sprite on the **screen**, in the same steps as scrolling: X in 2 screen pixels, Y in 2 screen lines.

* X = 0 is the left edge of the screen, X = 319 the last visible step.
* Y = 0 is the top of the tile area, Y = 191 the last visible line (159 in Mixed mode).
* Negative values and values past the edge are clipped, so a sprite can slide on and off any edge.
  A sprite is 16 steps across (32 at double size), so X = -16 is just off the left edge.

Sprite positions are on the screen, not in the tile map: scrolling doesn't move sprites. To keep
a sprite in one place in the map, subtract the scroll position from its map position.

**Overlap.** Sprite 0 is in front of sprite 1, which is in front of sprite 2, and so on. All sprites
are in front of the tiles. The scroll mask ([7.7](#77-scrolling)) also hides sprites, so they can
enter from behind the hidden left column or top row.

#### Patterns

A pattern is 128 bytes: 16 rows of 8 bytes, top row first. Each byte holds two pixels, 4 bits each:

| Bits | 7-4         | 3-0        |
|------|-------------|------------|
| Pixel | right      | left       |

This is the same order as 16-color Hires. Pixel value 0 is transparent. Values 1-15 are palette
entries, after adding the color offset from the flags. For example, with offset 4 a pixel value of
14 shows palette entry 2 (14 + 4 = 18, wraps to 2). The color offset lets one pattern be drawn in
several color schemes.

Pattern *n* is at **pattern base + n x 128**. The pattern base is register `$15` x `$100`; the
default is `$40`, so patterns start at `$4000`.

| Pattern base | Patterns | Area                                                  |
|--------------|----------|-------------------------------------------------------|
| `$40` (default) | 0-127 | `$4000`-`$7FFF`, which multicolor mode doesn't otherwise use |

`$4000`-`$7FFF` is the recommended place: it is in the window, so it can be read back, and nothing
else in multicolor mode uses it. A sprite whose pattern would run past `$9FFF` isn't drawn. Avoid
patterns above `$7FFF`. That area is only written through addresses outside the window
([2.1](#21-writing-above-the-window)), so the host's ordinary memory writes change it.

#### Updating sprites

The card copies the sprite table at the start of each frame and uses that copy for the whole
frame, so a sprite never tears. Changes to patterns show as soon as the beam reaches them.

A frame can start while you are part way through updating the table. Then some sprites move this
frame and the rest next frame, and a position that crosses a 256 boundary can be read with one new
byte and one old byte. To update several sprites together, use the hold register `$17`:

1. Write `$01` to `$17`. The card keeps using its last copy of the table.
2. Update the table.
3. Write `$02` to `$17`. The new table is copied at the start of the next frame.

Register `$15` (pattern base) is also read only when the table is copied.

#### Limits

All 32 sprites can be on the same line. There is no option to put a sprite behind the tiles.

There is no collision detection in hardware, because the host can't read anything back from the
card. [Example 12.9](#129-sprite-collision-detection) shows how to check collisions in software,
pixel-accurate and matching the screen.

## 8. Lores and Double Lores

Block graphics in 16 colors. Each byte holds two blocks stacked vertically, so each text row is two
blocks tall.

| Bits | Block |
|------|-------|
| 3-0  | Upper block color |
| 7-4  | Lower block color |

| Mode         | Blocks | Bytes per row | Block size on screen |
|--------------|--------|---------------|----------------------|
| Lores        | 40x48  | 40            | 14x16 pixels         |
| Double Lores | 80x48  | 80            | 7x16 pixels          |

Byte address = page base + `row*bytes_per_row + col`, with `row` 0-23 (each row holds two blocks).

**The page select is reversed for Lores.** With page 1 selected, Lores reads from `$2000`. With
page 2 selected, it reads from `$1000`. (In Mixed mode the four text rows still come from the
normal text page.)

With Mixed on, block rows 0-39 (text rows 0-19) are graphics and text rows 20-23 are text.

## 9. Hires modes

All hires modes are 192 lines, stored linearly from the page base with no gaps:
`address = base + line*bytes_per_line + byte`.

| Mode         | Flags              | Pixels   | Colors | Bytes per line | Pixels per byte | Page 1 base | Page 2 base |
|--------------|--------------------|----------|--------|----------------|-----------------|-------------|-------------|
| Hires        | `$08`              | 140x192  | 16     | 70             | 2               | `$2000`     | `$6000`     |
| Double Hires | `$08`+`$09`        | 280x192  | 16     | 140            | 2               | `$2000`     | (none)      |
| Quad Hires   | `$08`+`$0C`        | 560x192  | 2      | 70             | 8               | `$2000`     | `$6000`     |
| Mono Hires   | `$08`+`$0D`        | 280x192  | 2      | 35             | 8               | `$2000`     | `$6000`     |

**16-color modes (Hires, Double Hires).** Each byte is two pixels. Bits 3-0 are the left pixel and
bits 7-4 the right pixel, each a palette index.

**2-color modes (Quad, Mono Hires).** Each byte is eight pixels. **Bit 7 is the leftmost pixel.**
1 = palette entry 15 (white), 0 = palette entry 0 (black).

**Mixed.** With Mixed on, lines 0-159 are graphics and text rows 20-23 are shown below them.

Double Hires ignores the page register and always uses `$2000`.

Parts of Hires page 2 and Double Hires are above `$7FFF` and are written outside the window. See
[section 3.1](#31-upper-memory).

## 10. Character generator

The character generator holds 256 glyphs of 8 bytes each (2048 bytes). Byte 0 of a glyph is the
top row. At power-on it holds the saved character set, or the built-in Apple IIe enhanced font if
none is saved.

**Text mode** uses bits 0-6 of each row, bit 0 being the leftmost pixel. Bit 7 is ignored.
**Multicolor mode** uses all 8 bits as four 2-bit pixels ([section 7.3](#73-tile-pixels)).

### 10.1 Loading glyphs

1. Write the first glyph number to register `$02`. This sets the load address to glyph x 8.
2. Write the glyph rows, top first, to register `$03`. Each write stores one byte and moves to the
   next. After 8 bytes the address is at the next glyph, so whole runs of glyphs can be written
   without touching `$02` again. The address wraps from the end of glyph 255 to glyph 0.

The character generator can't be read back. To keep a custom set after power-off, save it with
device command `$02` ([4.4](#44-device-commands-register-04)).

## 11. Known limitations and quirks

* **No read-back of card state.** Registers and the character generator are write-only. Keep a
  copy in software if you need to know the current mode.
* **No frame timing signal.** Changes wait for the next frame, but the host can't tell when that
  is ([section 4.6](#46-when-changes-take-effect)).
* **`$8000`-`$9FFF` is write-only.** It's written through addresses outside the window and has no
  on-card SRAM behind it ([section 2.1](#21-writing-above-the-window)).
* **Lores page select is reversed** ([section 8](#8-lores-and-double-lores)).
* **Double Hires has only one page.**
* **Scrolling and sprites are for Multicolor mode only.** Text, Lores and Hires ignore those
  registers. In Mixed mode, sprites aren't drawn over the four text rows.
* **No sprite collision detection in hardware.** The host can't read results back. Check in
  software instead ([example 12.9](#129-sprite-collision-detection)).
* **Flash save pauses bus watching** ([4.4](#44-device-commands-register-04)).

## 12. Programming examples

These examples use C with a `far` pointer to the window, as on a real-mode x86 host. Adapt the
base address and the pointer type to your system.

```c
#define VIDEO_BASE   0xF8000UL
volatile unsigned char far *vram = (volatile unsigned char far *)0xF8000000UL; /* F800:0000 */

#define REG(n)       vram[(n)]
#define ON           0x01
#define OFF          0x02

#define TEXT1        0x1000
#define COLOR1       0x1800
#define MULTIC1      0x3000
#define PALETTE      0x0100
```

### 12.1 80 column text

```c
void text80_init(void)
{
    unsigned i;

    REG(0x06) = OFF;  REG(0x08) = OFF;  REG(0x0E) = OFF;
    REG(0x0B) = OFF;  REG(0x01) = ON;          /* page 1 */
    REG(0x0A) = ON;                            /* 80 columns */
    REG(0x05) = ON;                            /* text mode */

    for (i = 0; i < 80 * 24; i++) {
        vram[TEXT1 + i]  = ' ';
        vram[COLOR1 + i] = 0x1F;               /* white on blue */
    }
}

void put_char(unsigned row, unsigned col, unsigned char ch, unsigned char color)
{
    unsigned offset = row * 80 + col;
    vram[TEXT1 + offset]  = ch;
    vram[COLOR1 + offset] = color;
}
```

### 12.2 Defining a multicolor tile

```c
/* Glyph 0x80: a 4x8 tile. Each byte is one row, bits 1-0 = left pixel.
   00 = BG2, 01 = BG, 10 = FG2, 11 = FG */
static const unsigned char tile[8] = {
    0x00, 0x55, 0xAA, 0xFF, 0x1B, 0xE4, 0x55, 0x00
};

void load_tile(unsigned char glyph, const unsigned char *rows)
{
    unsigned i;
    REG(0x02) = glyph;
    for (i = 0; i < 8; i++)
        REG(0x03) = rows[i];
}
```

### 12.3 Multicolor tile screen

```c
void multic40_init(void)
{
    unsigned i;

    load_tile(0x80, tile);

    REG(0x05) = OFF;  REG(0x06) = OFF;  REG(0x08) = OFF;
    REG(0x0B) = OFF;  REG(0x01) = ON;          /* page 1 */
    REG(0x0A) = OFF;                           /* 40 tiles across */
    REG(0x0E) = ON;                            /* multicolor mode */

    for (i = 0; i < 40 * 24; i++) {
        vram[TEXT1 + i]   = 0x80;              /* tile glyph */
        vram[COLOR1 + i]  = 0x0F;              /* BG = black,  FG  = white  */
        vram[MULTIC1 + i] = 0x4E;              /* BG2 = red,   FG2 = yellow */
    }
}
```

### 12.4 Plotting a 16-color Hires pixel

```c
void hires_plot(unsigned x, unsigned y, unsigned char color)   /* x 0-139, y 0-191 */
{
    unsigned offset = 0x2000 + y * 70 + (x >> 1);
    unsigned char b = vram[offset];            /* reads back from on-card SRAM */

    if (x & 1)
        b = (b & 0x0F) | (color << 4);         /* right pixel */
    else
        b = (b & 0xF0) | (color & 0x0F);       /* left pixel */
    vram[offset] = b;
}
```

### 12.5 Loading a custom palette

```c
/* 16 entries of red, green, blue (0-255) */
static const unsigned char my_palette[16][3] = {
    {0x00,0x00,0x00}, {0x00,0x00,0xAA}, {0x00,0xAA,0x00}, {0x00,0xAA,0xAA},
    {0xAA,0x00,0x00}, {0xAA,0x00,0xAA}, {0xFF,0x80,0x00}, {0xAA,0xAA,0xAA},  /* 6 = orange */
    {0x55,0x55,0x55}, {0x00,0x00,0xFF}, {0x00,0xFF,0x00}, {0x00,0xFF,0xFF},
    {0xFF,0x00,0x00}, {0xFF,0x00,0xFF}, {0xFF,0xFF,0x00}, {0xFF,0xFF,0xFF}
};

void palette_load(const unsigned char pal[16][3])
{
    unsigned i;
    for (i = 0; i < 16; i++) {
        vram[PALETTE + i*3]     = pal[i][0];
        vram[PALETTE + i*3 + 1] = pal[i][1];
        vram[PALETTE + i*3 + 2] = pal[i][2];
    }
    REG(0x10) = ON;                            /* use the custom palette */
}

/* Fade: level 0 = black, 8 = full brightness. Call once per frame for each step. */
void palette_fade(const unsigned char pal[16][3], unsigned level)
{
    unsigned i, c;
    for (i = 0; i < 16; i++)
        for (c = 0; c < 3; c++)
            vram[PALETTE + i*3 + c] = (unsigned char)((pal[i][c] * level) / 8);
}
```

### 12.6 Double-buffered animation in multicolor mode

```c
#define FRAME_MS  17

void animate(void)
{
    unsigned char show = 1;                    /* page being displayed */

    for (;;) {
        /* The hidden page's tile, color and second color areas */
        unsigned tiles  = (show == 1) ? 0x2000 : 0x1000;
        unsigned colors = tiles + 0x0800;
        unsigned multi  = (show == 1) ? 0x3800 : 0x3000;
        unsigned i;

        /* 1. Draw into the hidden page */
        for (i = 0; i < 40 * 24; i++) {
            vram[tiles + i]  = next_tile(i);
            vram[colors + i] = next_color(i);
            vram[multi + i]  = next_color2(i);
        }

        /* 2. Flip. It takes effect at the start of the next frame. */
        show = (show == 1) ? 2 : 1;
        REG(0x01) = (show == 1) ? 0x01 : 0x02;

        /* 3. Wait until the old page is off the screen before drawing into it */
        delay_ms(FRAME_MS);
    }
}
```

`next_tile()`, `next_color()`, `next_color2()` and `delay_ms()` stand for your own code.

### 12.7 Smooth scrolling in multicolor mode

Scrolls a wide world map to the right in 40 column multicolor mode, one step (2 screen pixels) per
frame. The left tile column is hidden so the column that is about to come in at the right edge can
be written out of sight.

```c
#define COLS            40
#define STEPS_PER_TILE  8          /* 40 column mode; use 4 in 80 column mode */
#define SCROLL_STEPS    320        /* X wraps at 320 in both modes */

static void set_scroll_x(unsigned x)
{
    REG(0x11) = (unsigned char)(x & 0xFF);   /* low byte is held ...           */
    REG(0x12) = (unsigned char)(x >> 8);     /* ... until the high byte applies */
}

/* Copy world column wx into tile map column mc */
static void draw_column(unsigned mc, unsigned long wx)
{
    unsigned row;
    for (row = 0; row < 24; row++) {
        unsigned i = row * COLS + mc;
        vram[TEXT1 + i]   = world_tile(wx, row);
        vram[COLOR1 + i]  = world_color(wx, row);
        vram[MULTIC1 + i] = world_color2(wx, row);
    }
}

void scroll_right(void)
{
    unsigned long x = 0;           /* position in the world, in steps */
    unsigned c;

    REG(0x14) = 0x01;              /* hide the left column, filled with palette entry 0 */
    for (c = 0; c < COLS; c++)     /* the first screenful */
        draw_column(c, c);

    for (;;) {
        set_scroll_x((unsigned)(x % SCROLL_STEPS));
        delay_ms(FRAME_MS);        /* now on screen */

        if (x % STEPS_PER_TILE == 0) {
            /* The left column is fully hidden: load the column that comes in next */
            unsigned long wc = x / STEPS_PER_TILE;
            draw_column((unsigned)(wc % COLS), wc + COLS);
        }
        x++;
    }
}
```

`world_tile()`, `world_color()` and `world_color2()` return the tile, color and multicolor bytes
of your world map. To scroll vertically, do the same with register `$13`, bit 1 of `$14`, and whole
rows instead of columns.

### 12.8 Sprites

Loads a pattern and moves sprites around, updating them all in the same frame.

```c
#define SPRITES   0x0200
#define PATTERNS  0x4000                 /* default pattern base, register $15 = $40 */

#define SPR_SHOWN   0x01
#define SPR_FLIP_H  0x02
#define SPR_FLIP_V  0x04
#define SPR_DOUBLE  0x08

/* Copy a 16x16 pattern (128 bytes, low nibble = left pixel, 0 = transparent) */
void load_pattern(unsigned char n, const unsigned char far *data)
{
    unsigned i;
    for (i = 0; i < 128; i++)
        vram[PATTERNS + n * 128 + i] = data[i];
}

void set_sprite(unsigned char n, int x, int y, unsigned char pattern,
                unsigned char flags, unsigned char color_offset)
{
    volatile unsigned char far *s = vram + SPRITES + n * 8;
    s[0] = (unsigned char)(x & 0xFF);
    s[1] = (unsigned char)((x >> 8) & 0xFF);
    s[2] = (unsigned char)(y & 0xFF);
    s[3] = (unsigned char)((y >> 8) & 0xFF);
    s[4] = pattern;
    s[5] = (unsigned char)((color_offset << 4) | flags);
}

void hide_sprite(unsigned char n)
{
    vram[SPRITES + n * 8 + 5] = 0;
}

void sprite_demo(const unsigned char far *ship)
{
    int x = -16, n;

    load_pattern(0, ship);
    for (n = 0; n < 32; n++)
        hide_sprite(n);
    REG(0x16) = ON;                          /* sprites on */

    for (;;) {
        REG(0x17) = ON;                      /* hold: update the table out of sight */
        set_sprite(0, x, 40, 0, SPR_SHOWN, 0);                     /* player */
        set_sprite(1, 300 - x, 100, 0, SPR_SHOWN | SPR_FLIP_H, 4); /* enemy, mirrored, recolored */
        REG(0x17) = OFF;                     /* release: all moves show in the same frame */

        delay_ms(FRAME_MS);
        if (++x > 320)
            x = -16;
    }
}
```

### 12.9 Sprite collision detection

The card can't report collisions, because the host can't read anything back from the Pico
([section 11](#11-known-limitations-and-quirks)). The host already knows every sprite's position,
pattern and flags, so it can check collisions itself. These routines give the same answer as the
picture on screen. They are pixel-accurate: two sprites collide only where non-transparent pixels
overlap on a visible part of the screen. They handle double size, both flips, sprites partly off
screen and the scroll mask.

**How it works.** When a pattern is loaded, the host also builds a 16-bit mask for each of its rows,
with one bit per pixel set where the pixel isn't transparent. A collision test first compares the
two sprites' boxes, which rules out most pairs at once. Only when the boxes overlap does it compare
the masks of the rows the two sprites share, shifted into line with each other. A double-size
sprite's mask is stretched to 32 bits so that every bit is one step, whatever the size.

```c
#define SCREEN_W  320               /* steps across */
#define MAX_PATTERNS 128            /* patterns 0-127 at the default base $4000 */

/* Host copy of a sprite. Keep it in step with what you write to the sprite table. */
struct spr {
    int x, y;                       /* position, as in sprite table bytes 0-3 */
    unsigned char pattern;          /* byte 4 */
    unsigned char flags;            /* byte 5: SPR_SHOWN, SPR_FLIP_H, SPR_FLIP_V, SPR_DOUBLE */
};

/* The visible area, in steps. Change these to match the screen (see "Matching the screen" below).
   Collisions count only where both sprites can be seen. Set clip_to_view to 0 to count them
   anywhere, on screen or off. */
int view_left = 0, view_top = 0, view_bottom = 192;
int clip_to_view = 1;

static unsigned short pmask[MAX_PATTERNS][16];   /* row masks, bit 15 = leftmost pixel */
static unsigned char  rev8[256];                 /* bit order reversed */
static unsigned short expand8[256];              /* each bit doubled */

/* Build the lookup tables. Call once at start-up. */
void collision_init(void)
{
    unsigned i, b;
    for (i = 0; i < 256; i++) {
        unsigned char r = 0;
        unsigned short e = 0;
        for (b = 0; b < 8; b++) {
            if (i & (1 << b)) {
                r |= (unsigned char)(0x80 >> b);
                e |= (unsigned short)(3U << (b * 2));
            }
        }
        rev8[i] = r;
        expand8[i] = e;
    }
}

/* Build the row masks for pattern n from the same 128 bytes you load into the card.
   Call it together with load_pattern() from example 12.8. */
void make_collision_mask(unsigned char n, const unsigned char far *data)
{
    unsigned r, p;
    for (r = 0; r < 16; r++) {
        unsigned short m = 0;
        for (p = 0; p < 16; p++) {
            unsigned char b = data[r * 8 + (p >> 1)];
            unsigned char v = (p & 1) ? (b >> 4) : (b & 0x0F);  /* low nibble = left pixel */
            if (v != 0)
                m |= (unsigned short)(0x8000U >> p);
        }
        pmask[n][r] = m;
    }
}

static int spr_size(const struct spr *s)
{
    return (s->flags & SPR_DOUBLE) ? 32 : 16;
}

/* Non-transparent pixels of sprite s on screen line y, one bit per step.
   Bit 31 is the step at the sprite's X position. y must be within the sprite. */
static unsigned long row_mask(const struct spr *s, int y)
{
    int r = y - s->y;
    unsigned short m;

    if (s->flags & SPR_DOUBLE)
        r >>= 1;                                    /* double size: each row shows twice */
    if (s->flags & SPR_FLIP_V)
        r = 15 - r;
    m = pmask[s->pattern][r];
    if (s->flags & SPR_FLIP_H)
        m = (unsigned short)(((unsigned short)rev8[m & 0xFF] << 8) | rev8[m >> 8]);
    if (s->flags & SPR_DOUBLE)
        return ((unsigned long)expand8[m >> 8] << 16) | expand8[m & 0xFF];
    return (unsigned long)m << 16;
}

/* Clear the bits of a row mask that fall outside the visible columns */
static unsigned long clip_row(unsigned long m, int x)
{
    long cut = (long)view_left - x;                 /* steps hidden at the left */
    if (cut > 0)
        m = (cut >= 32) ? 0 : (m & (0xFFFFFFFFUL >> cut));
    cut = (long)x + 32 - SCREEN_W;                  /* steps past the right edge */
    if (cut > 0)
        m = (cut >= 32) ? 0 : (m & (0xFFFFFFFFUL << cut));
    return m;
}

/* 1 if the visible, non-transparent pixels of two sprites overlap */
int sprites_collide(const struct spr *a, const struct spr *b)
{
    int sa, sb;
    long top, bottom, d, y;                         /* long: positions can be far apart */

    if (!(a->flags & SPR_SHOWN) || !(b->flags & SPR_SHOWN))
        return 0;

    /* Make a the one further left */
    if (b->x < a->x) {
        const struct spr *t = a;
        a = b;
        b = t;
    }
    sa = spr_size(a);
    sb = spr_size(b);

    /* Boxes: horizontal overlap, then the shared visible lines */
    d = (long)b->x - a->x;                          /* how far b is right of a */
    if (d >= sa)
        return 0;
    top = (a->y > b->y) ? a->y : b->y;
    bottom = ((long)a->y + sa < (long)b->y + sb) ? (long)a->y + sa : (long)b->y + sb;
    if (clip_to_view) {
        if (top < view_top)
            top = view_top;
        if (bottom > view_bottom)
            bottom = view_bottom;
    }

    /* Pixels: line up b's row with a's and look for a common bit */
    for (y = top; y < bottom; y++) {
        unsigned long ma = row_mask(a, (int)y);
        if (clip_to_view)
            ma = clip_row(ma, a->x);
        if (ma != 0 && (ma & (row_mask(b, (int)y) >> (int)d)) != 0)
            return 1;
    }
    return 0;
}

/* Number of the first sprite that sprite n touches, or -1. Pass your copy of all 32 sprites. */
int sprite_hit(const struct spr list[32], int n)
{
    int i;
    for (i = 0; i < 32; i++)
        if (i != n && sprites_collide(&list[n], &list[i]))
            return i;
    return -1;
}
```

Typical use, after moving the sprites for a frame:

```c
struct spr sprite[32];              /* your copy of the sprite table */

    collision_init();                                    /* once */
    load_pattern(0, ship);           make_collision_mask(0, ship);
    load_pattern(1, rock);           make_collision_mask(1, rock);
    ...
    hit = sprite_hit(sprite, 0);                         /* is the player touching anything? */
    if (hit >= 0)
        explode(hit);
```

**Matching the screen.** Set `view_bottom` to 160 in Mixed mode, because sprites aren't drawn over
the text rows. When the scroll mask hides the left column (register `$14` bit 0), set `view_left`
to the width of one tile in steps: 8 in 40 column mode, 4 in 80 column mode. When it hides the top
row (bit 1), set `view_top` to 8. Sprites touching only in a hidden area then don't count. To count
collisions off screen and in hidden areas too, set `clip_to_view` to 0.

**Speed.** Most pairs are rejected by the box test after a few comparisons. A pair whose boxes
overlap costs one or two table lookups and a 32-bit AND per shared line: at most 16 lines, or 32
when a double-size sprite is involved. Checking one sprite against all the others each frame is
cheap even on an 8088. To check every pair, loop `i` from 0 to 30 and `j` from `i + 1` to 31.

**Patterns above 127.** `pmask` holds patterns 0-127, the ones at the default base. If you move
the pattern base (register `$15`) and use more patterns, enlarge `MAX_PATTERNS` to match.


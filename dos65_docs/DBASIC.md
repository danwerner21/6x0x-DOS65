# DBASIC

DBASIC is Lee Davison's Enhanced BASIC 2.22 for the 6502, ported to
DOS/65. It adds commands for DOS/65 disks and files, the printer, the
real-time clock, the PSG sound card and, on the 6502PC, the video card.

Everything in standard Enhanced BASIC works as described in its manual,
[Enhanced_BASIC_reference_manual.pdf](Enhanced_BASIC_reference_manual.pdf)
in this folder. This guide covers only what DBASIC adds or changes.

## Versions

| File on disk | System | Console | Extras |
|---|---|---|---|
| `DBASIC.COM` | 6x0x, Nhyodyne, Duodyne 6502, 6502PC | the DOS/65 console | disk, printer, clock, sound |
| `DBASICMP.COM` | 6502PC with the ISA video card | the video card and keyboard | disk, printer, clock, sound, screen and graphics |
| `DBASIC.CO6` | Duodyne 65816 | the DOS/65 console | disk, printer, clock |

On the Duodyne 6502 disk image, `DBASIC.COM` is stored as `DBASIC.CO6`.

## Starting and leaving

```
A>DBASIC
Memory size ?
```

Press Enter to use all free memory. DBASIC prints the bytes free and
`Ready`.

| Command | Action |
|---|---|
| `KILL` | Leave DBASIC and return to DOS/65. |

The program in memory is lost when you leave, so save it first.

## Programs on disk

Programs are saved as `.BAS` files. The drive letter is required, and the
name is typed without quotes or an extension (up to 8 characters).

| Command | Action |
|---|---|
| `SAVE A:NAME` | Save the program in memory as `NAME.BAS` on drive A. |
| `LOAD A:NAME` | Load `NAME.BAS` from drive A, replacing the program in memory. |
| `DIR A:` | List the files on drive A. |

If the drive letter is missing, DBASIC reports a `Drive missing` error. If
the file cannot be opened, read or written, it reports an `I/O` error.

## Data files

A program can create, read and write its own files. Data goes to and from
the file in records of 128 bytes, held in a string.

DBASIC keeps the file's control block (its FCB) in a string variable you
name when you open it; pass the same variable to every later command for
that file. Drive numbers are 0 for the current drive, 1 for A, 2 for B, and
so on.

| Command | Action |
|---|---|
| `OPEN drive, mode, name$, f$` | Open the file `name$` (for example `"DATA.TXT"`) and keep its FCB in `f$`. Mode 0 opens an existing file; mode 1 (or any other number) creates a new one. |
| `FILEWRITE f$, d$` | Write `d$` as the next 128-byte record. A shorter string is padded with zero bytes; only the first 128 characters of a longer one are written. |
| `FILEREAD f$, d$` | Read the next record into `d$` (128 characters). |
| `CLOSE f$` | Close the file. Always close a file you've written to, or the last records may be lost. |
| `DELETE drive, name$` | Erase a file. |
| `RENAME drive, old$, new$` | Rename a file. |

Notes:

- Creating a file (mode 1) does not check for an existing one. `DELETE` it
  first, or the directory will hold two files with the same name.
- `FILEREAD` does not report the end of the file. Write a record count at
  the start of the file, or end the data with a marker of your own.

Example: write two records, then read them back.

```basic
10 DELETE 0,"NOTES.DAT"
20 OPEN 0,1,"NOTES.DAT",F$
30 FILEWRITE F$,"FIRST RECORD"
40 FILEWRITE F$,"SECOND RECORD"
50 CLOSE F$
60 OPEN 0,0,"NOTES.DAT",F$
70 FOR I=1 TO 2
80 FILEREAD F$,D$
90 PRINT LEFT$(D$,13)
100 NEXT I
110 CLOSE F$
```

## Printer

| Command | Action |
|---|---|
| `LPRINT ...` | Like `PRINT`, but to the DOS/65 list device (the printer). |
| `LLIST` | Like `LIST`, but to the list device. |

## Clock

These functions read the real-time clock. They take no arguments.

| Function | Returns |
|---|---|
| `SECOND` | 0-59 |
| `MINUTE` | 0-59 |
| `HOUR` | 0-23 |
| `DAY` | the day of the month, 1-31 |
| `MONTH` | 1-12 |
| `YEAR` | the last two digits of the year, 0-99 |

```basic
10 PRINT HOUR;":";MINUTE;":";SECOND
```

Set the clock with the RTC or NVSET utility (see [UTILITIES.md](UTILITIES.md)).

## Sound

These commands drive the AY-3-8910 PSG on the sound card (through the 8255
at `$E230`, as on the 6502PC). They are in `DBASIC.COM` and `DBASICMP.COM`,
not in the Duodyne 65816 version. Channels are 0, 1 and 2 (the PSG's A, B
and C).

| Command | Action |
|---|---|
| `SOUND ch, period` | Set a channel's tone period (0-4095). With the card's 2 MHz clock, the pitch is 125000 / period Hz: `SOUND 0,284` is about 440 Hz. |
| `VOLUME ch, vol` | Set a channel's volume, 0 (off) to 15. 16 lets the envelope set it. |
| `VOICE shape, period` | Set the envelope: its shape (0-15) and its period (0-65535). Used by channels at volume 16. |
| `NOISE ch, period` | Set the noise period (0-31) and switch the channel from tone to noise. |
| `TONE ch` | Switch the channel back from noise to tone. |
| `CON(n)` | Read a joystick: `CON(0)` reads PSG port A, `CON(1)` port B. A bit is 0 while pressed: 1 up, 2 down, 4 left, 8 right, 16 button 1, 32 button 2. |

```basic
10 SOUND 0,284: VOLUME 0,12
20 FOR I=1 TO 500: NEXT I
30 VOLUME 0,0
40 IF (CON(0) AND 16)=0 THEN PRINT "FIRE!"
```

## Screen and graphics (DBASICMP only)

`DBASICMP.COM` adds commands for the 6502PC's ISA video card. In the other
versions they give a `Syntax` error.

| Command | Action |
|---|---|
| `SCRCLR` | Clear the screen. |
| `LOCATE col, row` | Move the cursor (from 0, 0 at the top left). |
| `COLOR fg, bg, cfg, cbg` | Set the text colours (foreground and background) and the cursor's colours, each 0-15. |
| `SCREEN mode [, sub [, full]]` | Set the screen mode (see below). |
| `PLOT x, y, colour` | Set one pixel (or block, in low-resolution modes). |
| `LINE x1, y1, x2, y2, colour` | Draw a line. |
| `PATTERN n, b1, b2, ... b8` | Redefine character `n` (0-255) with eight rows of bits, top row first. |
| `SPEEK(addr)` | Read a byte of video memory (0-32767). |
| `SPOKE addr, value` | Write a byte of video memory. |

`SCREEN` modes:

| `mode` | `sub` | `full` |
|---|---|---|
| 0 text | 0 = 40 columns, 1 = 80 columns, 2 = 40 columns multicolour, 3 = 80 columns multicolour | |
| 1 low resolution | 0 = single, 1 = double | 0 = mixed with text, 1 = full screen |
| 2 high resolution | 0 = single, 1 = double, 2 = quad, 3 = mono | 0 = full screen, 1 = mixed with text |

Note that the third number means opposite things in modes 1 and 2.

Video memory, for `SPEEK` and `SPOKE`:

| Address | Contents |
|---|---|
| `$1000-$177F` | Text page 1 |
| `$1800-$1F7F` | Colour page 1 |
| `$2000-$277F` | Text page 2 |
| `$2800-$2F7F` | Colour page 2 |
| `$3000-$377F` | Multicolour page 1 |
| `$3800-$3F7F` | Multicolour page 2 |
| `$2000-$5FFF` | High-resolution page 1 (shares memory with text page 2) |

The video card itself is described in
[VIDEO_PROGRAMMERS_REFERENCE.md](VIDEO_PROGRAMMERS_REFERENCE.md),
and the sound card in
[SOUND_PROGRAMMERS_REFERENCE.md](SOUND_PROGRAMMERS_REFERENCE.md).

## Removed

The `IRQ` and `NMI` commands and the `TWOPI` constant of standard Enhanced
BASIC are not in DBASIC.

## Error messages added

| Message | Cause |
|---|---|
| `I/O` | A file could not be opened, read, written or closed. |
| `Drive missing` | `SAVE`, `LOAD` or `DIR` without a drive letter. |

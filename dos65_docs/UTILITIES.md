# DOS/65 Utilities

This guide covers the DOS/65 utilities written or ported for this project:
file transfer, floppy formatting, the clock and NVRAM, the screen editor,
and the Infocom story interpreter. The original DOS/65 tools (ASM, EDIT,
DEBUG, SYSGEN, BASIC-E) have their own manuals in this folder as PDFs.

| Program | What it does | Systems |
|---|---|---|
| [XMR](#xmr-and-xms-xmodem-file-transfer) | Receive a file over the serial port (XMODEM) | All |
| [XMS](#xmr-and-xms-xmodem-file-transfer) | Send a file over the serial port (XMODEM) | All |
| [FORMAT](#format-floppy-disk-formatter) | Low-level format a floppy disk | Systems with the floppy controller |
| [NVSET](#nvset-clock-and-start-up-settings) | Set the clock, the start-up console and the DSKY | 6x0x |
| [RTC](#rtc-real-time-clock-utility) | Read, set and test the DS1302 real-time clock | Systems with a DS1302 |
| [SEDIT](#sedit-screen-editor) | Full-screen text editor for an ANSI/VT100 terminal | All, with an ANSI terminal |
| [ZIP](#zip-infocom-story-interpreter) | Play Infocom version 3 story files such as ZORK1.Z3 | All |
| ASSIGN | Show or change which device and slice each drive letter uses | All |

---

## XMR and XMS: XMODEM file transfer

XMR receives a file from a PC terminal program, and XMS sends one to it,
using the XMODEM protocol on the primary serial port. They are the
quickest way to move files on and off a running DOS/65 system.

Both always use the serial port, even when the console is somewhere else
(the video card or the Propeller console), so the PC's terminal program
must be connected to the primary serial port (9600 baud, 8 bits, no
parity, 1 stop bit).

### Receiving a file (XMR)

```
A>XMR FILENAME.EXT
```

1. Type the command with the name the file should have on the DOS/65
   disk. A drive letter may be given (`XMR B:GAME.COM`).
2. XMR prints `Send data using the xmodem protocol from your terminal
   emulator now...`
3. In the terminal program, start an XMODEM send of the file. XMR accepts
   XMODEM with CRC or with a checksum, and 128-byte or 1K blocks.
4. When the transfer ends XMR prints the number of bytes received and
   returns to the prompt.

Notes:

- XMR creates the file without checking for an existing one. If a file of
  that name is already on the disk, erase it first (`ERA FILENAME.EXT`), or
  the directory will hold two files with the same name.
- XMODEM sends whole 128-byte blocks, so the received file is rounded up
  to a multiple of 128 bytes. That is normal for DOS/65 files.
- XMR waits about 30 tries for the sender to start before giving up.

### Sending a file (XMS)

```
A>XMS FILENAME.EXT
```

1. XMS prints `Prepare your terminal emulator to receive data now...`
2. In the terminal program, start an XMODEM receive (CRC or checksum).
3. XMS sends the file in 128-byte blocks, then prints the number of bytes
   sent.

### Error codes

If something goes wrong, either program prints a status number:

| Status | Meaning |
|---|---|
| -1 | The transfer was cancelled from the PC. |
| -2 | No transfer started: the PC never answered. |
| -3 | XMR: too many blocks had to be sent again. |
| -4 | XMS: a block could not be delivered after repeated tries. |
| -5 | XMS: the PC did not acknowledge the end of the file. |

---

## FORMAT: floppy disk formatter

FORMAT does a low-level format of a floppy disk on the floppy controller
(the DIO v3 card on the 6x0x, or the Nhyodyne floppy card). It formats
both sides, as MFM with nine 512-byte sectors on each track, and fills
every sector with `E5`, which DOS/65 reads as an empty directory. The disk
is ready to use as soon as FORMAT finishes.

```
A>FORMAT
```

1. Choose the disk type:
   - `1` 5.25 inch, 360K, 40 tracks
   - `2` 3.5 inch, 720K, 80 tracks
2. Choose the drive: `1` for drive 0, `2` for drive 1.
3. Insert the disk. **Everything on it will be erased.** Press Enter to
   format it, or Esc to quit without formatting.

If the controller reports a problem, FORMAT stops with `DISK ERROR 1` to
`DISK ERROR 5`. Check the drive, the cable and the disk, and try again.

To use a floppy as a DOS/65 drive, map it with ASSIGN, for example
`ASSIGN C:=FD0: /525` for a 5.25 inch disk in drive 0 (`/35`, 3.5 inch,
is the default).

---

## NVSET: clock and start-up settings

NVSET is for the **6x0x**. The 6x0x keeps its start-up settings in the
spare RAM of its DS1302 clock chip, which a battery keeps alive. NVSET
sets them, along with the clock.

```
A>NVSET
```

NVSET shows each setting and asks whether to change it. Answer `Y` to
change it; any other key keeps it.

1. **Time and date.** It shows the current time, for example
   `Current System time is 9:41:07 PM 12/13/26`. To change it, type the
   time as `HH:MM:SS A` or `HH:MM:SS P` (12-hour, with A or P), then the
   date as `MM/DD/YY`. Each is shown again for you to confirm with `Y`.
2. **Console.** The console used from power-on:
   - `1` the internal console (the Propeller video and keyboard)
   - `2` serial port 1
3. **DSKY.** The front-panel display and keypad fitted, if any:
   - `1` none
   - `2` the original DSKY
   - `3` the DSKY Next Generation

The settings take effect at the next power-on or reset. If the NVRAM has
never been set (or the battery has been removed), the BIOS writes the
defaults at start-up. The NVRAM layout is in the
[6x0x README](../6x0x_firmware/README.md#ds1302-nvram-memory-map).

---

## RTC: real-time clock utility

RTC reads, sets and tests the DS1302 real-time clock. It is a menu-driven
program: it prints the list of commands and an `RTC>` prompt, and each
command is one key (upper or lower case).

```
A>RTC
```

| Key | Command |
|---|---|
| `T` | Show the time, as `YY-MM-DD HH:MM:SS`. |
| `S` | Set the clock. Type the time as `HH:MM` (24-hour) and the date as `MM/DD/YY`. The seconds start from 00. |
| `A` | Start the clock (it sets the seconds to 00, which also clears the chip's stop bit). Use this on a new chip that isn't counting. |
| `L` | Show the time over and over: Space for the next reading, any other key to stop. |
| `R` | Raw reads of the clock registers, one per Space press; any other key stops. |
| `C` | Turn on the trickle charger (one diode, 2 kΩ), for a rechargeable cell or supercapacitor. |
| `N` | Turn off the trickle charger. Use this with a non-rechargeable battery. |
| `D` | A timing test of the clock interface (for developers). |
| `H` | Show the list of commands again. |
| `E` | Exit to DOS/65. |

The hours are kept in 24-hour form. NVSET shows and sets the same clock
in 12-hour form.

---

## SEDIT: screen editor

SEDIT is a full-screen text editor for an ANSI or VT100 terminal on the
console, such as a terminal program on a PC connected to the serial port.
It edits plain text files of 80-column lines.

```
A>SEDIT FILENAME.EXT
```

If the file exists it is loaded; otherwise SEDIT starts with an empty
buffer, and the name is used when you save. The text fills rows 1-20 of
the screen. Row 23 shows the mode: `OM` (overwrite) or `IM` (insert).
SEDIT starts in overwrite mode.

### Keys

| Key | Action |
|---|---|
| Arrow keys | Move the cursor. |
| Page Up / Page Down | Move a screenful through the file. |
| Enter | Split the line at the cursor. |
| Backspace | Delete the character to the left of the cursor. SEDIT accepts both `$08` and `$7F` for it. |
| Delete | Delete the character under the cursor (`ESC [3~`). |
| Insert | Switch between overwrite and insert, the same as F4 (`ESC [2~`). |
| F3 | Leave SEDIT (without saving). |
| F4 | Switch between overwrite and insert. |
| F7 | Save the file under its name. |
| F8 | Save as: asks for a new file name. |
| F12 | Delete everything from the cursor to the end of the file. |

The function and editing keys are the codes a VT220/xterm terminal sends
(F3 and F4 as `ESC O R` / `ESC O S`; F7, F8 and F12 as `ESC [18~`,
`ESC [19~` and `ESC [24~`; Insert, Delete, Page Up and Page Down as
`ESC [2~`, `ESC [3~`, `ESC [5~` and `ESC [6~`). If your terminal sends
different codes, set it to a VT220 or xterm keyboard. A terminal set to
send `$7F` for the Delete key makes Delete act as Backspace; set it to
send `ESC [3~` instead.

### Notes

- Save before pressing F3: SEDIT does not ask.
- "Save as" accepts only proper DOS/65 file names, and the drive must be
  given (for example `A:NOTES.TXT`).
- SEDIT holds the whole file in memory, padded to 80 columns a line, so a
  file can have up to a few hundred lines. A larger file is refused with
  `FILE TOO LARGE, OPERATION ABORTED`.
- SEDIT sends XON when it is ready for a key and XOFF while it redraws, so
  leave XON/XOFF flow control on in the terminal program.

---

## ZIP: Infocom story interpreter

ZIP plays Infocom interactive fiction. It runs **version 3** story files
(`.Z3`), which covers most of the classic Infocom titles, including the
Zork trilogy, Planetfall, Enchanter, Deadline and The Hitchhiker's Guide to
the Galaxy. Version 4 and 5 stories (`.Z4`, `.Z5`) do not run.

```
A>ZIP ZORK1.Z3
```

ZIP shows `The story is loading ...`, then starts the game. Type commands
at the `>` prompt as usual. `ZIPTEST.Z3` is a test story that checks the
interpreter.

- **Saving a game:** type `SAVE` and give a file name at the `File Name:`
  prompt. Use letters and digits; any other character becomes `_`. The save
  goes on the current drive. Use a new name for each save; ZIP does not
  check for an existing file.
- **Restoring:** type `RESTORE` and give the same name.
- **Leaving:** type `QUIT`, then press Return at
  `Press [RETURN] to continue.`

On the Duodyne systems the interpreter is on the disk image as `ZIP.CO6`.

If ZIP stops with `Internal error nn`, the number says what went wrong.
The ones you're most likely to see are 12 (a read past the end of the
story: the file is damaged, or isn't a version 3 story) and 14 (the disk
could not be read).

---

## ASSIGN: drive assignments

ASSIGN shows or changes which device, unit and slice each DOS/65 drive
letter uses. Large SD cards and IDE disks are split into slices, each a
separate DOS/65 drive.

```
A>ASSIGN              show the current assignments
A>ASSIGN /?           show the usage
A>ASSIGN C:=FD0:      drive C is floppy unit 0
A>ASSIGN C:=IDE0:1    drive C is IDE unit 0, slice 1
```

Devices: `SD0:` (SD card), `FD0:` and `FD1:` (floppy units 0 and 1),
`PPIDE0:` and `PPIDE1:` (primary and secondary PPIDE disks). For a floppy,
add `/35` (3.5 inch, the default) or `/525` (5.25 inch).

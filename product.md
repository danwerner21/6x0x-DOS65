# DOS/65 for the 6x0x, 6502PC, Nhyodyne and Duodyne — Product Plan

This document describes what "finished" looks like for DOS/65 on these machines. It covers what the system should feel like to use, what quality bar it should meet, and what work gets it there. [TODO.md](TODO.md) is the list of known defects; this document is the direction. Where the two meet, the TODO item number is given.

The goal is a system that is **fast, consistent and obvious to use**, on every supported machine, without growing past what a 1–8 MHz 6502 with 48 KB of program space can carry.

---

## 1. Ground rules

Every proposal in this document has to pass these rules. They also apply to anything added later.

1. **Speed beats features.** If a feature makes the prompt, disk I/O or console output noticeably slower, it doesn't go in, or it goes into a separate program that you only pay for when you run it.
2. **Every resident byte costs every program.** Code added to the CCM, PEM or SIM takes RAM away from every program, permanently. Resident code is for things every program needs (I/O, the file system, line editing) and for the handful of commands people type constantly. Everything else is a program on disk.
3. **One way to do each thing.** The same keys, the same option syntax, the same message style and the same disk-error handling everywhere: in the CCM, in the utilities, and on all five machines.
4. **Quiet when it works, clear when it doesn't.** No banners or chatter on success. Errors say what failed and what to do next, in one line.
5. **Serial at 9600 baud is the baseline.** About 960 characters per second means a full 80×24 screen takes two seconds. Output should be terse, and nothing should redraw the screen when a line would do.
6. **Never hang, never silently corrupt.** Every failure ends at a prompt with a message. It never ends in a lock-up, and never in "it worked" when it didn't.
7. **No gold plating.** Each feature below states its cost. If it can't justify that cost on a 1 MHz machine, it waits.

### What this system will not try to be

These would cost more than they give on this hardware:
- multitasking or background jobs;
- subdirectories or long file names (keep the 8.3, CP/M-compatible flat directory);
- a full-screen shell or menu system as the default interface;
- command history beyond one recalled line;
- networking in the base system;
- colour or "themes" in system output;
- updating the ROM from inside DOS/65, or swapping files with a PC through a FAT partition (XMODEM and cpmtools cover file transfer).

Programs can do any of these for themselves; the base system stays small.

---

## 2. Where things stand

The base is good:
- a CP/M-compatible file system and disk layout shared with RomWBW;
- one OS source serving five machines through the FARCALL driver interface;
- a capable set of programs: an assembler, editors, BASIC, Pascal, COBOL, the Z-machine and games.

[TODO.md](TODO.md) lists the defects to fix first; several of them lose data. Once those are fixed, the remaining gap to a polished product is roughly:
- about half testing and release work;
- about a quarter documentation;
- about a quarter user experience and file-system work.

User experience is the part people actually see, so it is covered in the most detail below.

---

## 3. User experience

### 3.1 The console model

**Today:**
- Line editing uses console codes from the SIM's `sysdef` table, which are ADM-3A style (forward-space `$0C`, clear-to-end-of-line `$01`). They misbehave on modern ANSI and VT100 terminals.
- Full-screen programs either assume ANSI (SEDIT, SpeedScript's ANSI build) or call video FARCALLs that exist only on the 6502PC (`#37`–`#39`).
- The README's bug list already notes that "sedit needs to be terminal independent".

**Target:** one small console-control interface that every program uses, so the same program behaves the same on a serial terminal and on the built-in video.

- **One new PEM function, "console control"** (function 36, the next free number). A sub-function code is passed in Y:
  - `0`: clear screen and home the cursor
  - `1`: clear to end of line
  - `2`: move the cursor to X, Y
  - `3`: reverse video on
  - `4`: reverse video off
  - `5`: return the screen size (columns, rows)
  - `6`: cursor on/off
- **The driver decides how to do it.**
  - Serial drivers send the ANSI sequence (`ESC[2J`, `ESC[K`, `ESC[row;colH`, `ESC[7m`/`ESC[0m`).
  - Video drivers act on screen memory directly (the existing `#37`/`#38` code).
  - A console with no way to do something returns "not supported", and the program falls back. For example, without "clear to end of line" it writes spaces.
- **Cost:** about 40 bytes in the PEM for dispatch, and about 60–100 bytes of ANSI sequences in each serial driver, which lives in the driver bank rather than in program space.
- **What it gives:**
  - SEDIT, SpeedScript and the games need one build instead of one per console type.
  - Line editing (3.2) can use clear-to-end-of-line correctly.
  - `MORE` paging (3.5) can erase its prompt cleanly.
- **Screen size:** comes from the driver (80×24 for serial, 40/80×24 for video), replacing the fixed `sysdef` bytes.
- **Not included:** colour, scrolling regions, and terminal type detection. Plain ANSI covers every terminal emulator in use today.

### 3.2 Typing a command line

Everything typed at the prompt, and every program that reads a line (PEM function 10), uses the same editor in the PEM. That makes it the most-used code in the system, so it has to be right and it has to be small.

| Key | Action | Notes |
|---|---|---|
| Backspace (`$08`) or Delete (`$7F`) | Delete the character to the left | Both keys, so every terminal works out of the box ([TODO P4-1](TODO.md)) |
| Ctrl-X or Ctrl-U | Erase the whole line | Done as backspace-space-backspace for each character, so it works on any terminal without cursor codes |
| Ctrl-R | Retype the line on a new line | Kept |
| Ctrl-W | Recall the previous line for editing | The single most useful convenience. Costs one 128-byte buffer and about 30 bytes of code |
| Return | Accept the line | |
| Ctrl-C (at the start of a line) | Return to the CCM (warm boot) | Kept |
| Ctrl-P | Echo console output to the printer on/off | Kept, but only on machines with a printer driver |
| Ctrl-S / Ctrl-Q | Pause / resume output | Make Ctrl-Q the documented resume key; today any key resumes |
| Ctrl-C (while output is paused) | Abort the running program | Kept |

**Not included:**
- Cursor movement within the line (left/right arrows). Arrow keys arrive as multi-byte escape sequences, parsing them costs bytes and timing logic in the PEM, and the payoff on short command lines is small.
- Tab completion and a history list.

Ctrl-W covers the common case: repeating or fixing the last command.

**Typing ahead must work.** Characters typed while a program loads or a directory prints are currently lost, because the serial drivers aren't interrupt-driven ([TODO P4-3](TODO.md)). An interrupt-driven receive buffer of 32–64 bytes in each serial driver makes typing ahead reliable. It's a big improvement in how fast the system feels, for very little code.

### 3.3 The prompt and the current drive

- **Prompt: `A>`, unchanged.** It's short, recognisable, and the same as CP/M.
- **The current drive is kept when a program exits**, whether it exits through `RTS` or a warm boot ([TODO P2-2](TODO.md)). Today, programs that exit by warm boot drop you back to A:.
- **Returning to the prompt is instant.** A warm boot doesn't re-read A:'s directory ([TODO P2-3](TODO.md), [P3-3](TODO.md)), and fixed disks keep their allocation maps until Ctrl-C.
- **Asking for a drive that has nothing assigned** gives `E: NOT ASSIGNED`, not a disk error ([TODO P2-11](TODO.md)).

### 3.4 Command conventions

Every command, built-in or on disk, follows the same rules. This is the biggest single step toward a uniform system, and it costs almost nothing at run time.

- **Syntax:** `COMMAND source [destination] [/OPTIONS]`
  - The destination may be just a drive (`COPY FOO.TXT B:`).
  - Options always start with `/`, come last, and are single letters where possible (`/V` verify, `/Q` quiet, `/P` pause after each screenful).
  - Wildcards (`*` and `?`) work wherever more than one file makes sense: `DIR`, `ERA`, `COPY`, `TYPE` and `XDIR`. In particular COPY must accept wildcards; today it rejects them.
- **`/?` on any command** prints a short usage summary (at most 6 lines) and exits. No program starts with an unprompted banner.
- **Lower case is accepted everywhere** and file names are shown in upper case, as today.
- **Confirmations:**
  - Destructive commands ask before acting on more than one file (`ERA *.*`, `COPY *.* B:` over existing files).
  - The question is always in the form `ERASE 14 FILES (Y/N)?`.
  - Only Y continues; any other key cancels.
  - `/Y` skips the question, for use in batch files.
- **Results:** one summary line when something was done in bulk (`14 FILES COPIED`), and nothing for a single-file success.
- **Abort:** Ctrl-C stops any long-running command, cleanly, at the next convenient point. Commands that write files close what they have written and say so (`COPY ABORTED - 3 OF 14 FILES COPIED`).

These rules go in a short "Conventions" page in the user documentation (section 5). A small shared library (section 6.3) makes them easy to follow in both assembler and C utilities.

### 3.5 Messages and paging

**Message format.** Upper case, one line, the object first and then the problem:

```
FOO.COM: NOT FOUND
B: DISK FULL
B: DIRECTORY FULL
C: READ ERROR (TRACK 23, SECTOR 4)
B: READ-ONLY
COPY: TOO MANY FILES
```

No "PEM ERROR ON" prefixes, no question-mark-only replies (today a bad command just echoes `FOO?`), and the same wording in every program. Keeping the standard message texts in the PEM, where they already are, also saves space in each utility.

**Disk errors offer a real choice:**
```
C: READ ERROR (TRACK 23, SECTOR 4) - R)ETRY, I)GNORE, A)BORT?
```
- **Retry** repeats the operation (it often works on a floppy).
- **Ignore** carries on, as Return does today.
- **Abort** returns to the prompt on a drive that works. It must never loop back into the failing drive ([TODO P2-3](TODO.md)).

This costs about 30 bytes in the PEM over today's version.

**Paging.**
- Anything that can print more than a screenful (`TYPE`, `DIR`, `XDIR`, `HELP`) pauses after each screenful with `-- MORE --`:
  - Space shows the next page;
  - Return shows one more line;
  - Q, Esc or Ctrl-C stops.
- The prompt is erased afterwards with console control (3.1), so it doesn't stay on screen.
- Paging is on by default for these commands; `/N` turns it off (for capture to a file or printer).
- The page length is the screen height from console control.
- Paging is **not** a global console setting. That would break full-screen programs. It's done by the commands that need it, using a shared routine (about 60 bytes) in the CCM, which programs on disk can also call through a fixed address.

### 3.6 Built-in commands and programs on disk

**Built into the CCM** (always available, cost RAM): `DIR`, `ERA`, `REN`, `TYPE`, `SAVE`, `LOAD`, `GO`, and drive changes. These stay. The improvements are deliberately small:

- **DIR:**
  - keep it short and fast, several names per line as today;
  - add paging (3.5);
  - show a read-only marker (`*`) instead of hiding the bit;
  - end with one line: `14 FILES, 212K FREE`.
  - Working out free space needs only a count of the allocation map, which is in memory; about 40 bytes and no disk access.
- **TYPE:** paging, and a clean stop on Ctrl-C.
- **ERA:** says `NOT FOUND` when nothing matches; confirms when the name is ambiguous (3.4); reports how many files it erased.
- **REN:** unchanged, apart from messages in the standard form.
- **Programs with other types:** typing `NAME` still runs `NAME.COM` (or `.CO6`). Programs with other types aren't run directly; run them through their interpreter (`DBASIC PROG`). That rule is simple, and is better than file-type associations held in memory.

**Programs on disk** (cost only disk space and a moment to load), with consistent names:

| Command | Purpose | Status |
|---|---|---|
| `COPY` | Copy files; wildcards; `/V` verify; asks before overwriting | Exists; needs wildcards, verify and the conventions |
| `XDIR` | Sorted directory with sizes, attributes and free space; `/S` system files | New (C) |
| `HELP` | `HELP` lists topics; `HELP COPY` shows one page | New; reads one text file, `HELP.TXT` |
| `SUBMIT` | Run a batch file (3.7) | New |
| `ASSIGN` | Show and change drive assignments. With no arguments it lists the drives, then the disk devices by name and size (`IDE0  64M`, `MD1  384K ROM`) | Exists; needs fixes ([TODO P2-16](TODO.md)); the device list comes from section 8.2 |
| `MODE` | Console device, serial speed, printer: `MODE CON:SERIAL`, `MODE CON:VIDEO` | New; replaces poking the `CONSOLE` byte |
| `DATE` / `TIME` | Show and set the clock | Merge from the existing `RTC` and `NVSET` |
| `ATTRIB` | Set or clear read-only and system flags | New; needs PEM support ([TODO P4-7](TODO.md)) |
| `CHKDSK` | Check and optionally repair a drive (section 7) | New |
| `FORMAT` | Format a floppy; refuses to run on machines without a supported controller | Exists; platform checks needed ([TODO P2-17](TODO.md)) |
| `SYSGEN` | Write the OS to the boot area | Replaces `WRITEOS` ([TODO P1-8](TODO.md)) |
| `XMR` / `XMS` | XMODEM receive and send | Exist; need fixes ([TODO P1-7](TODO.md), [P2-15](TODO.md)) |
| `VER` | One line: OS version, machine, program space, ROM version | New, very small |
| `MON` | Return to the ROM monitor (or to CP/M on the Z80-hosted boards) | New; replaces `CPM.CO6` and `GO $xxxx` |
| `TALK` | Connect the console to another serial device (a second port, the ESP32, a modem) until Ctrl-Z | New, small. Reliable only with a serial receive buffer ([TODO P4-3](TODO.md)) |
| `CPUSPD` | Report the measured CPU clock; set it only on boards whose hardware can change it | New, small. Measures against the RTC's seconds where there is one |
| `TIMER` | Show the clock ticking (an RTC check), or run as a stopwatch | New, very small |
| `FDU` | Floppy diagnostic: choose the drive type, format, verify, and read-test every sector | New; only on boards with a floppy controller. `FORMAT` stays the simple everyday command |
| `SLABEL` | Show or set a short label for each slice, so `ASSIGN` and the boot menu show names rather than numbers | New, small. Store the label where RomWBW keeps its slice labels, so a shared disk shows the same names under both |

None of these is resident, and each follows the conventions in 3.4.

All of these live on the **search drive** (A: by default), so they work from any drive without copies on every disk ([TODO P4-5](TODO.md)).

### 3.7 Batch files and start-up

- **SUBMIT** in the CP/M style:
  - `SUBMIT FILE` runs `FILE.SUB`, with `$1`…`$9` replaced by the arguments.
  - The CCM reads `$$$.SUB` one line at a time and echoes each line after the prompt, so you can see what's running.
  - Ctrl-C at the prompt cancels the batch.
  - About 80–100 bytes in the CCM ([TODO P4-4](TODO.md)).
- **Start-up file:** on cold boot only, if `A:STARTUP.SUB` exists, it runs. That's the place for `MODE`, `ASSIGN` and `DATE` settings.
- **One command per line.** No `;` command chaining; batch files cover that need without adding parsing code to the CCM.

### 3.8 Start-up, the boot menu and the monitor

**DOS/65 start-up:**
- **Cold boot** shows the logo (it's part of the system's character, and it's only shown once), followed by **one** status line:
  ```
  DOS/65 3.1  6502PC  ROM 1.4  46K FREE  A: IDE0.0  C: USB0.0
  ```
  then runs `STARTUP.SUB` if present, then shows the prompt.
- **Warm boot** prints nothing but a new prompt.
- **The time from reset to prompt** should be under one second, not counting the start-up file or an auto-boot delay, on every machine.

#### Today

Getting from power-on to `A>` is different on every board, and on two of them the monitor can't boot DOS/65 at all:

| Board | How DOS/65 starts | Monitor boot command | Room for more ROM code |
|---|---|---|---|
| 6x0x | From the monitor | `B uu dd` (unit, device code in hex) | Some. The monitor fills `$F000-$FC42` and the drivers `$C000-$D2A8`. The DS1302's RAM already holds the console and DSKY settings |
| 6502PC | From the monitor | `B`: IDE boot area only, no choice of unit or slice | Very little. The ROM image is `$F000-$FFFF`, about 450 bytes free in the serial build. The drivers are loaded from disk |
| Nhyodyne | `DOS65` from CP/M; the Z80 loader loads the drivers and OS | `B uu dd` exists in its monitor | The MBC ROM build isn't finished |
| Duodyne 6502 | `DUODOS65` from CP/M | `B`, `W`, `Z` are reserved but give an error | Its own ROM (`rom02`); room not measured |
| Duodyne 65816 | `DUODOS65` from CP/M | None. Supermon 816 is third-party and has no boot command | Room not measured |

Other problems with today's process:
- Device codes are typed in hex (`B 00 40`).
- You can't choose the slice to boot from.
- Changing the console means poking `>003A 04`, and the address differs on the Duodyne.
- A failed boot can leave the machine hung.
- There is no help.

On the Z80-hosted boards, RomWBW owns power-on and its own boot menu, so "boot" there means the CP/M loader command.

#### Target: one boot experience on every board

The same few commands, with the same letters and meanings everywhere. On ROM-based boards they are part of the monitor; on the Z80-hosted boards they are arguments to the loader.

| Monitor command | Loader equivalent (Z80-hosted boards) | Action |
|---|---|---|
| `B` | `DOS65` | Boot the default unit and slice |
| `B unit[.slice]` | `DOS65 unit[.slice]` | Boot a chosen unit and slice, by unit number or name: `B 1.3`, `B IDE0.3` |
| `U` | `DOS65 /U` | List boot units: number, name, size, and the label of each bootable slice (from `SLABEL`) |
| `N` | — | Show and change saved settings: console, default boot unit and slice, auto-boot on/off and delay. Only on boards with NVRAM |
| `W unit[.slice]` | — | Write the OS image in memory to a boot area, for bring-up. Asks `(Y/N)?` |
| `Z unit[.slice]` | — | Clear a slice's directory, for bring-up. Asks `(Y/N)?` and says plainly that data will be lost |
| `?` | `DOS65 /?` | One screen of help |

The existing monitor letters (`A C D F G H J L M R T > ;` and the number conversions) stay as they are. `U`, `N` and `?` are free in Supermon today.

**Behaviour:**
- **Start-up message.** The monitor prints one line saying how to boot:
  ```
  SUPERMON 6502PC  B=BOOT  U=UNITS  ?=HELP
  ```
- **Auto-boot.** If it is turned on, the board boots the default unit and slice after a short delay unless a key is pressed:
  ```
  BOOT IDE0.0 IN 3 - ANY KEY FOR MONITOR
  ```
  The delay is in seconds, at most 9. Set it to 0 for an immediate boot, or turn auto-boot off.
- **Boot failures** come back to the monitor prompt with one line, such as `IDE0.0: NO SYSTEM`, `IDE0: NOT READY` or `BAD BOOT IMAGE`. They never hang. The boot loader checks a signature and the image's length before jumping to it.
- **Choosing the console:**
  - `N` sets the console at power-on; no more poking `CONSOLE`.
  - Optionally, on boards with both serial and video consoles (6x0x, 6502PC), the monitor's input loop also watches the other console, and pressing Space twice there moves the console to it. This costs about 30 bytes and needs no settings.
- **Without NVRAM** (or if its signature is bad) the defaults chosen at build time apply: console, unit 0 slice 0, auto-boot off.
- **Hand-over.** The boot passes the chosen unit and slice to DOS/65, so A: is the drive you booted from, whatever its device.

#### Fitting it into each board

- **6x0x.** All of it goes in ROM. The settings go in the DS1302's RAM next to the console byte the BIOS already keeps (`$21`, `$22`), for example `$23`-`$25` for unit, slice and delay.
- **6502PC.** About 450 bytes isn't enough for all of it, so split it in two:
  - **In ROM:** `B` with an optional unit, auto-boot from a byte saved in the RTC if its RAM allows (otherwise a build setting), and the failure messages.
  - **On disk:** `U`, `N`, `W` and `Z` become a small second-stage menu loaded from the boot area of the default unit, or simply become DOS/65 programs (`ASSIGN` and `SYSGEN` already cover most of it).
  - Never let the second stage be needed to recover the first. If it's missing, the ROM still boots by unit number.
- **Nhyodyne and Duodyne (both boards).**
  - The Z80 loaders get the unit, slice and `/U` arguments, and use the CPU-unit argument they currently ignore ([TODO P2-18](TODO.md)), as `/C n`.
  - The Nhyodyne and Duodyne 6502 monitors get the same commands as above where their ROMs are used.
  - The Duodyne 65816's Supermon 816 gets `B` and `U` as a small front-end in our own ROM code, without editing the third-party monitor.

#### The monitor generally

- **Same letters and the same messages on every board,** documented once in the README. Where a board can't do something, the command says `NOT ON THIS BOARD` rather than being missing or meaning something else.
- **Bring-up without fiddly S19 timing.** Ready-to-boot disk images, a ROM disk (section 7.5) and `W`/`Z` mean most people never need `L` with character delays. Keep `L` for developers.
- **Not included:** a full-screen menu, a disk browser, or XMODEM in ROM. ROM space is better spent on booting reliably.

### 3.9 The same on every machine

- **Same command names, keys and messages on all five machines.** The differences (which devices exist, which console) live in **one table** in the README and in `ASSIGN` and `MODE` output, nowhere else.
- **Same program files.** Utilities and applications run unmodified everywhere. That needs the shared ABI (section 8, [TODO P5-3](TODO.md)). Until then, each board's disk image is built from the same source.
- **Same disk image layout.** Every machine ships with a ready-to-boot image laid out the same way:
  - A: holds the system and utilities, `HELP.TXT` and `STARTUP.SUB`;
  - other drives are empty or hold applications;
  - where the board has them, the RAM disk and ROM disk appear as the same drive letters on every machine (section 7.5).
- **Same program file type everywhere?** `.COM` versus `.CO6` exists so that programs can share a disk with CP/M on the Z80-hosted boards. Keep it, but make it invisible: the CCM already chooses the right type, and the documentation should say "program" instead of naming the extension.

### 3.10 Performance targets

These are the user-visible measures to check on every release, at each machine's normal clock speed:

| Measure | Target |
|---|---|
| Reset to prompt (no start-up file) | under 1 s |
| Program exit to prompt | under 0.2 s (no directory re-read) |
| Start a 16 KB program from CF/IDE | under 0.5 s |
| `DIR` of 64 files (on screen, at 9600 baud) | limited by the line speed, with no visible pause before output starts |
| Copy a 100 KB file between drives on the same CF/IDE device | under 5 s |
| Echo of a typed character | immediate; no lost keys while output is printing |

[TODO P3-1](TODO.md) (sector cache) and [P3-2](TODO.md) (track calculation) are what make the disk targets reachable. Interrupt-driven serial input makes the typing target reachable.

### 3.11 Resident size budget

| Part | Today | Budget after the changes above |
|---|---|---|
| CCM | 2,042 bytes | about 2,400 bytes (SUBMIT, search drive, DIR summary, paging routine, the "last good drive" byte) |
| PEM | about 3.2 KB | about +150 bytes (console control dispatch, Ctrl-W recall, Retry/Ignore/Abort, range checks) |
| SIM | about 2.3 KB | about +200 bytes for the sector cache, offset by removing the per-driver caches and the DSKY calls |

That's about 0.75 KB in total, which reduces program space by under 2%. Growing the CCM beyond 2,048 bytes first needs [TODO P2-9](TODO.md), and the Duodyne 65816 first needs [TODO P2-8](TODO.md).

The boot menu (3.8), device classes and units (8.2) and the ROM and RAM disks (7.5) cost **no program space**: they live in ROM or in the driver bank. The constraint there is ROM space, which is tightest on the 6502PC (about 450 bytes free). That's why its boot menu is split between ROM and disk.

---

## 4. Testing and quality

The goal is to catch any regression on any machine before it ships. The 6x0x boot failure ([TODO P1-1](TODO.md)) went out because nothing exercises all five builds.

- **The 6502PC emulator.** This already exists: [PC6502Emulator](https://github.com/danwerner21/PC6502Emulator), with ready-to-run Windows and Linux releases. It runs the unmodified `rom.hex`, `pcdos65.s19` and `DOS65_6502PC.IMG` from `bin/6502PC/`, and emulates the real hardware (MMU, serial, XT-IDE, RTC, keyboard, video and sound), so the 6502PC drivers are tested along with the OS. No separate emulator build of DOS/65 is needed. What's left to do:
  - **Scripted runs:** the serial console is already on standard input and output, and the clock can be unthrottled (`cpu_hz = 0`). Add a test script that waits for each prompt, sends the next command, checks the output, and stops with a pass or fail result or a timeout. Run it on a copy of the disk image, or with `disk_write_back = false`.
  - **A second drive:** the emulator has one XT-IDE disk, and the supplied image covers drive A only. The two-device copy test below needs a second emulated device; until then it runs on real hardware only.
  - **The other four machines:** the emulator covers the 6502PC only. The 6x0x, Nhyodyne and both Duodyne builds share the OS source but not the drivers, memory map or boot code. For now they get build checks and real-hardware tests. Whether to emulate them too is a later decision.
- **`FSTEST` program**, run in the emulator and on real hardware:
  - create, write, read back and compare files of 0, 1, 127, 128, 129 and 16,385 records (across extent boundaries), and a file larger than COPY's buffer;
  - rename, delete, wildcard search, and fill the disk and directory until they're full;
  - copy between two drives on different device types (this catches the [P1-4](TODO.md) class of bug);
  - finish with `CHKDSK` reporting no errors.
- **`CONTEST` program:** exercises console control, line editing, paging and Ctrl-C, for checking by eye on each console type.
- **Release checklist:** build all five platforms; run `FSTEST` in the 6502PC emulator; boot each real machine; run `FSTEST` and `CONTEST`; check the performance targets (3.10).
- **Build checks:** `.ASSERT`s for OS size limits, for the FARCALL table length, and for the CCM size used by utilities, so the build fails instead of the machine.

## 5. Documentation

Today there are a README, per-machine READMEs, the original Leary PDFs, and references for utilities, video and sound. Target set:

| Document | For | Contents |
|---|---|---|
| `README.md` | Everyone | What it is, supported machines (one table), getting started, where everything else is |
| `USER_GUIDE.md` | Users | Prompt and keys (3.2), command conventions (3.4), built-ins, utilities (merged from `UTILITIES.md`), batch files, drives and `ASSIGN`, error messages and what to do about each |
| `HELP.TXT` | Users, on the machine | The same command summaries, one screen each, read by `HELP` |
| `PROGRAMMERS_GUIDE.md` | Program writers | Memory map per machine; zero-page rules; every PEM function with exact entry and exit registers and error codes; console control; FCB and directory format; how to exit; the shared ABI include; examples in assembler and C |
| `FARCALL_REFERENCE.md` | Driver and port writers | Every FARCALL function: number, registers in and out, registers preserved, errors, required or optional; the device classes, the unit table and how a driver adds its units (8.2) |
| `DISK_FORMAT.md` | Tool writers | DCBs, slice layout, block and extent rules, `cpmtools` disk definitions, what `CHKDSK` checks |
| `PORTING.md` | Port writers | Section 9 |
| `CHANGELOG.md` | Everyone | What changed in each release |

The original Leary manuals stay as the historical reference. The new documents describe this distribution as it actually behaves.

## 6. Builds and releases

- **Builds on Windows, Linux and macOS:** make every include path match the case of the file on disk ([TODO P5-4](TODO.md)), use plain `make`, and require nothing beyond cc65, srecord, cpmtools and z80asm.
- **Build server:** every push builds all five platforms and the utilities, then boots the 6502PC build and runs `FSTEST` in the [emulator](https://github.com/danwerner21/PC6502Emulator).
- **Versions:** one version number for the whole distribution (for example `3.1`), shown by `VER` and in the cold-boot line, and tagged in git.
- **Release bundle per machine:** ROM image, boot image, a ready-to-boot disk image, a checksum file, and the documents from section 5.
- **Source tree hygiene:** only source and the `bin/` release files in git, no `.lst` or intermediate files ([TODO P5-5](TODO.md)), and pattern rules in the Makefiles.

### 6.3 Shared program library

A small library of the routines every utility needs, available in both assembler (an include) and C (in `rbc.lib`):
- parse the command line into file names and `/` options;
- expand wildcards;
- print standard messages;
- ask the Y/N question;
- page output;
- check for Ctrl-C.

This is what makes the conventions in 3.4 cheap to follow, rather than something each program reimplements slightly differently.

### 6.4 Licensing

DOS/65 itself is Richard Leary's, distributed as shareware for non-profit, educational and private use. A "professional" distribution should state clearly:
- which parts are Leary's and under his terms;
- which parts are new work (firmware, drivers, utilities, applications), and under what licence;
- the terms of the third-party code (Supermon, the XMODEM code under LGPL, Infocom-format games and so on).

A short `LICENSE.md` with that breakdown avoids surprises for anyone redistributing disk images.

## 7. File system

Keep the CP/M-2.2-compatible format. It's simple, fast, and shared with RomWBW. Make it robust and slightly richer.

### 7.1 Robustness

- **Defensive checks** so a damaged disk can never hang or spread corruption ([TODO P1-5](TODO.md), [P1-6](TODO.md), [P2-4](TODO.md), [P2-5](TODO.md)).
- **Removable media safety:** directory checksums for floppies, or disk-change detection ([TODO P1-9](TODO.md)).

### 7.2 CHKDSK

- Checks every directory entry: block numbers in range, no block used twice, sensible record counts, legal names.
- Reports in plain terms (`FOO.TXT: BLOCK 4123 OUT OF RANGE`).
- With `/F`, fixes what it can: removes bad entries, frees lost blocks, and moves damaged files' readable parts to `FILE0001.CHK`.
- It's a program on disk with no resident cost.

### 7.3 File attributes

Read-only and system, stored in the high bits of the file type, compatible with CP/M ([TODO P4-7](TODO.md)). Enforced by the PEM, shown by `DIR`/`XDIR`, set by `ATTRIB`.

### 7.4 Date stamps, and what's not included

- **Date stamps: optional and later.** They need directory space and code in the PEM. If added, use the CP/M 3 / RomWBW timestamp format, so shared disks stay compatible. Until then, the PEM must at least skip those directory entries safely ([TODO P2-4](TODO.md)).
- **Not included:** user areas (they add confusion for little gain on 8 MB drives), subdirectories, long names, and the hd1k disk layout.

### 7.5 ROM and RAM disks

**Why they matter:**
- **A ROM disk** means a board with blank or missing storage still boots to `A>` with the core tools. That turns bring-up from "send S19 files with character delays" into "boot, `Z` the card, `SYSGEN`, `COPY` the tools".
- **A RAM disk** is a fast scratch drive: assembler temporary files, a compile-edit loop, a place to copy files to while swapping floppies.

**Today:** only the Nhyodyne has them, as the memory disk driver (`MD: UNITS=2 RAMDISK=256KB ROMDISK=384KB`). Because each drive letter's disk parameters are fixed in the SIM, they can only be A: (RAM) and B: (ROM). ROM writes return an error, but the drive isn't marked read-only ([TODO P2-11](TODO.md)).

**Target:**
- **Disk units like any other.** Each is an ordinary disk unit (`MD0` RAM, `MD1` ROM), listed by `ASSIGN` and the boot menu, and assignable to any drive letter. That needs the right disk parameters to follow the unit rather than the letter (section 8.2).
- **Default letters.** The same on every board that has them: RAM disk `G:` and ROM disk `H:`, the last two of the eight drives the PEM supports today ([TODO P2-10](TODO.md)). The boot drive stays A:, and `ASSIGN` can move either.
- **RAM disk behaviour:**
  - Formatted automatically the first time it's used: the driver checks for a signature in the first directory sector and clears the directory if it's missing.
  - Keeps its contents across a reset; lost at power-off unless the RAM is battery-backed. `DIR` shows nothing special. The cold-boot status line shows `G: RAM 256K` so users know what it is.
- **ROM disk behaviour:**
  - Read-only everywhere: the PEM reports `H: READ-ONLY` rather than a disk error.
  - Its contents are the core set, built from `bin/` by the Makefile so they're never stale: `ASSIGN`, `COPY`, `SYSGEN`, `FORMAT`, `CHKDSK`, `XMR`, `HELP`, `STAT` or `XDIR`, and `SUBMIT`.
  - If commands are searched on a second drive ([TODO P4-5](TODO.md)), the ROM disk is the natural search drive, so the core tools work from any drive even on an empty card.

**What each board can do** (check the RAM and ROM sizes fitted before committing to a size):

| Board | RAM disk | ROM disk |
|---|---|---|
| Nhyodyne | Exists (256 KB) | Exists (384 KB) |
| Duodyne 6502 | Port the Nhyodyne memory disk driver; it uses the same kind of bank latch | Same, if the ROM has room beyond the monitor and drivers |
| Duodyne 65816 | Easy: spare RAM banks are directly addressable with long addressing | Only if the board's ROM has spare space |
| 6502PC | Possible: the MMU can map spare physical 4 KB pages, as it does for the drivers and video | Not practical: the ROM image is `$F000-$FFFF`. The ready-to-boot disk image takes its place |
| 6x0x | Possible if RAM beyond the 64 KB the OS uses is fitted; the MMU maps 4 KB pages | Possible: the MMU already maps ROM pages, so a larger EPROM could hold one |

**Cost:** nothing in program space. The driver lives in the driver bank, and on the MMU boards it is a few hundred bytes of page-mapping copy loops.

## 8. Ecosystem, devices and program compatibility

### 8.1 Shared definitions

- **One ABI include, `dos65abi.inc`** (and a matching C header): PEM function numbers, FARCALL numbers, fixed addresses (FCB, buffer, vectors), the console-control codes and the zero-page rules ([TODO P5-3](TODO.md)).
- **One entry vector at the same address on every machine** for FARCALL, and the console device selected through `MODE` or a PEM call rather than by writing a byte whose address differs between boards. Together these let one program file run on all five machines.
- **Program checklist** for anything on the official disk images:
  - follows the conventions in 3.4;
  - uses console control (3.1) rather than hard-coded escape sequences;
  - exits cleanly back to the same drive;
  - supports `/?`.
- **The existing applications** (SEDIT, SpeedScript, DBASIC, Pascal, the games) move to console control as they're touched, so each needs only one build.

### 8.2 Device classes and unit numbers

**Today:**
- Each kind of device has its own FARCALL numbers: IDE is `#60`-`#62`, SD/memory disk/CH375 `#63`-`#65`, floppy `#66`-`#68`, and serial, ESP32 and video consoles each have their own.
- The SIM's drive table encodes the device kind in the top nibble (`$00` memory disk, `$10` SD/USB, `$20` floppy, `$30` IDE, `$90` unassigned). The SIM picks the FARCALL from that nibble.
- Each drive letter has fixed disk parameters (DCB), so a drive letter only works with the kind of device it was built for. That's why the Nhyodyne's memory disks are stuck on A: and B:.
- The console is a FARCALL number written into `CONSOLE`, at a different address on each board.
- As a result:
  - every new device kind means editing the SIM, ASSIGN and the dispatcher on every board;
  - `ASSIGN` needs per-board builds and hex codes;
  - nothing can list "what's attached to this machine".

**Target: devices grouped into classes, with units numbered at boot.** The idea is the one RomWBW's HBIOS uses, sized for a 6502:

- **Classes:** disk, character (serial and console), video, sound, RTC, and the front panel (DSKY).
- **Units:**
  - At start-up each driver finds its hardware and adds one entry per unit to a small table in the driver bank. Each entry holds class, kind, the driver's own unit number, flags (present, removable, read-only, bootable), size, and a short name: `IDE0`, `SD0`, `USB0`, `FD0`, `MD0`, `SER0`, `VID0`.
  - Units are numbered within each class in a fixed order per board, so numbers stay the same from boot to boot while the hardware does.
- **Class calls** (new FARCALLs, numbered as a block):
  - **System:** count the units in a class; get a unit's entry.
  - **Disk:** read a sector, write a sector, unit status / media check (disk unit, 32-bit sector number).
  - **Character:** input, output, input status, and configure (speed) for a character unit.
  - The class call looks up the unit and jumps to the driver, about 20 cycles of overhead, which is nothing beside a sector transfer.
- **Disk parameters follow the unit.** The SIM picks the DCB from the unit's kind and size when a drive is selected: an 8 MB hd512 slice, a 256 KB RAM disk, a 1.44 MB floppy. Any drive letter can then hold any unit. The drive table becomes (disk unit, slice) pairs.
- **The console becomes a character unit number.** `MODE CON:SER1` or `MODE CON:VID0` sets it, the monitor's `N` saves it, and programs never need its address.
- **What uses it:**
  - `ASSIGN` (`C:=IDE0.3`, or `C:=1.3`; no arguments lists units);
  - the boot menu's `U`;
  - `MODE` and `TALK`;
  - the cold-boot status line;
  - the port kit, where a new device becomes "write a driver and add its units", with no SIM or utility changes.
- **Compatibility:** the old per-device FARCALL numbers stay as aliases until the OS, ASSIGN and the applications have moved over, then go in a major release.
- **Cost:** in the driver bank, about 150-250 bytes of code plus about 10 bytes per unit. In the OS, the SIM gets smaller, because its per-device branching goes away. No program space is lost.
- **Not included:** hot-plugging, units discovered after boot, and dynamic loading of drivers. The table is built once at start-up.

## 9. Adding a new machine

**Today:** a port means copying the most similar machine's folders and editing them. Expect about 1–2 weeks for a machine similar to an existing one, and 3–6 weeks for new storage hardware or an unusual memory map.

**Target:** a port kit that brings this down to a few days.

1. **FARCALL contract** (`FARCALL_REFERENCE.md`): which functions are required (console, one disk device, init), which are optional, and the standard "not supported" return for the rest.
2. **Template folder** (`platform_template/`): `dosdefn`, dispatcher with every slot filled, pager stub, Makefile, and a README skeleton, with clearly marked "fill this in" sections.
3. **Platform data out of shared code:** DCB tables and default drive assignments live in each platform folder, so a port doesn't touch `simrbc.asm`.
4. **Shared drivers:** one copy each of the IDE, 16550, 6551, floppy, CH375 and RTC drivers, with options set by the platform ([TODO P5-1](TODO.md)).
5. **Conformance:** a port is "supported" when it builds on the build server, boots, and passes `FSTEST` and `CONTEST`.
6. **Interrupts: a simple rule, not a framework.** On the 65xx this is a small matter. There's one IRQ line, and polling a short chain of devices costs a few cycles each. Today only serial input needs an interrupt. The kit should state:
   - the IRQ handler polls each interrupting driver in turn;
   - each driver's handler checks its own device, saves what it uses, and returns quickly;
   - unknown interrupts are cleared and counted, never left to loop;
   - `BRK` and `NMI` go to the monitor ([TODO P2-19](TODO.md) covers today's handler bugs).

   RomWBW needs more machinery here because of the Z80's interrupt modes; the 6502 doesn't.
7. **`PORTING.md`:**
   - hardware minimums: a 6502 or 65C02; RAM from `$0000` to the top of the OS; I/O outside that range; and a 512-byte-sector storage device;
   - a step-by-step checklist;
   - a bring-up order: serial output from the ROM, monitor, FARCALL console, disk read, disk write, boot.

---

## 10. Order of work

1. **Make it safe:** the P1 items in [TODO.md](TODO.md).
2. **Make it provable:** scripted runs in the existing 6502PC emulator, `FSTEST`, build-time size checks, and builds on all host systems (section 4, [TODO P5-4](TODO.md)).
3. **Make it fast:** the sector cache, track calculation, warm-boot changes and interrupt-driven serial input ([TODO P3](TODO.md), [P4-3](TODO.md)).
4. **Make it consistent:**
   - console control (3.1);
   - line editing (3.2);
   - the messages and Retry/Ignore/Abort (3.5);
   - the shared program library (6.3);
   - updating the existing utilities to the conventions (3.4).
5. **Give it a device model:** device classes and unit numbers (8.2, [TODO P4-10](TODO.md)), with the disk parameters following the unit. Do this before the boot menu, ROM/RAM disks and the device-listing utilities, which all get simpler on top of it.
6. **Make it complete:**
   - the boot menu and uniform monitor commands (3.8, [TODO P4-9](TODO.md));
   - ROM and RAM disks (7.5, [TODO P4-11](TODO.md));
   - SUBMIT and the start-up file, the search drive, the DIR summary;
   - `HELP`, `MODE`, `XDIR`, `CHKDSK`, `ATTRIB`, `VER` and `MON`;
   - the smaller utilities: `TALK`, `CPUSPD`, `TIMER`, `FDU` and `SLABEL` ([TODO P4-12](TODO.md)).
7. **Make it portable and documented:** the ABI include, the port kit (with the interrupt rule), and the documents in section 5.
8. **Release:** version, changelog, per-machine bundles, licence statement.

Steps 1–3 are mostly invisible to users but are what make everything after them trustworthy. Step 4 is where the system starts to feel like one product rather than a collection of programs.

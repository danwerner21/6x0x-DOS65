# 6x0x-DOS65
## DOS/65 for the Retrobrew Computers 6x0x, the 6502PC, the Nhyodyne and the Duodyne

[DOS/65 IS A PRODUCT OF RICHARD A. LEARY.](http://www.z80.eu/dos65.html)

DOS/65 software and documentation are provided as shareware for non-profit, educational, or private use. Any other use is prohibited without approval of Richard A. Leary.

Ported to the Retrobrew Computers 6x0x, and since to the 6502PC, Nhyodyne and Duodyne, by Dan Werner

Please note that this version of DOS/65 uses the ROMWBW track/sector mapping and is thus not compatible with disk images created with the old distribution.  Please backup your data prior to installing this version.


## todo:
1. add images of backplane in an atx case
1. add 6x0x backplane repo to wiki
1. MD support FOR 6X0X
1. RAMDISK support FOR 6502PC

1. Make format system independent
1. re-test entire system for all targets
1. build image files for all targets
1. Add disk images for all systems and Clean up docs
1. Add RTC support for NHYODYNE
1. Add ROM support for NHYODYNE
1. ADD IEC SUPPORT
1. SpeedScript (SPSCANSI) build for the Duodyne 65816 board
1. Test SpeedScript (SPSCANSI) on the 6x0x: needs a 65C02; check whether the Propeller console handles enough VT100


1. IO ASSIGNMENT?
1. punwrt (SERIAL, ETH,  OR CASSETTE SUPPORT) s19?
1. rdrinp (SERIAL, ETH,  OR CASSETTE SUPPORT) s19?


## BUGS
1. DSKY GETKEY DISPLAY BUG
1. POSSIBLE? FD0 Software bug (fd1 works fine . . )
1. sedit needs to be terminal independent 

---

## Supported Systems

 System | CPU | DOS/65 starts from | Firmware and instructions | Binaries
------ | --- | ------------------ | ------------------------- | --------
[Retrobrew Computers 6x0x](https://retrobrewcomputers.org/doku.php?id=boards:sbc:6x0x-atx-6u:start) | 6502 or 65816 | its own ROM, booting from SD card, IDE or floppy | [6x0x_firmware](6x0x_firmware/README.md) | `bin/6x0x`
6502PC | 6502 | its own ROM, booting from IDE | [6502PC_firmware](6502PC_firmware/README.md) | `bin/6502PC`
Nhyodyne | 6502 | RomWBW CP/M on the Z80 (`DOS65.COM`) | [nhyodyne_firmware](nhyodyne_firmware/README.md) | `bin/nhyodyne`
Duodyne, 6502 board | 6502 | RomWBW CP/M on the Z80 (`DUODOS65.COM`) | [duodyne02_firmware](duodyne02_firmware/README.md) | `bin/duodyne02`
Duodyne, 65816 board | 65816 | RomWBW CP/M on the Z80 (`DUODOS65.COM`) | [duodyne_firmware](duodyne_firmware/README.md) | `bin/duodyne`

Each system's folder has a README covering its hardware set-up, programming its ROM, getting DOS/65 running, its own monitor commands and console settings, and its build. The programs every system uses are in `bin/common`, and `bin/blanks` holds an empty disk image.

## Getting Started

You need one of the systems above with a 6502 or 65816 processor installed, a supported console, and supported fixed storage.

1. Set up the hardware and program the ROM, as the README for your system describes.
1. Get DOS/65 running. The 6x0x and the 6502PC load it from the monitor over the serial port and then boot it from disk; the Nhyodyne and Duodyne start it from CP/M. The 6502PC and Duodyne have ready-made disk images in their `bin` folders, which skip most of this.
1. Copy the utilities across, as described below.

### Loading the DOS/65 Utilities

Once DOS/65 is running and XMR is on the disk, XMR can receive the remaining programs from a terminal program on your PC over XMODEM (9600 baud, 8 data bits, no parity, 1 stop bit). Type:

```
XMR FILENAME.COM
```

then send the file from your terminal software, one file at a time. On the Nhyodyne and Duodyne, DOS/65 programs have the file type `.CO6` instead of `.COM`.

The utilities are:

* ALLOC.COM
* ASSIGN.COM
* ASM.COM
* BCOMPILE.COM
* COMPARE.COM
* COPY.COM
* DBASIC.COM
* DEBUG.COM
* EDIT.COM
* FORMAT.COM
* MKCOM.COM
* NVSET.COM
* RUN.COM
* RTC.COM
* SEDIT.COM
* XMS.COM
* ZIP.COM
* PLANET.Z3
* ZORK1.Z3
* ZIPTEST.Z3
* SPSC.COM (FOR 6502PC WITH MEMORY MAPPED VIDEO)
* SPSCANSI.COM (SPEEDSCRIPT FOR A SERIAL ANSI/VT100 CONSOLE: 6502PC, 6x0x, NHYODYNE, DUODYNE 6502 BOARD; NEEDS A 65C02)
* DBASICMP.COM (FOR 6502PC WITH MEMORY MAPPED VIDEO)
* PASCAL.COM, PRUN.COM (PASCAL/65 COMPILER AND P-CODE RUNTIME)
* WYRMHOLD.COM, WYRMHOLD.GFX (FOR 6502PC WITH ISA VIDEO AND SOUND CARDS)
* BITSWEEP.COM (FOR 6502PC WITH ISA VIDEO AND SOUND CARDS)
* SWARMFAL.COM (FOR 6502PC WITH ISA VIDEO AND SOUND CARDS)
* WAYPOINT.COM (FOR 6502PC WITH ISA VIDEO AND SOUND CARDS)
* VANGUARD.COM (FOR 6502PC WITH ISA VIDEO AND SOUND CARDS)
* SKYWATCH.COM (FOR 6502PC WITH ISA VIDEO AND SOUND CARDS)

## Documentation

The `dos65_docs` folder holds the original DOS/65 manuals (PDF) and guides to the programs added for this port:

* [UTILITIES.md](dos65_docs/UTILITIES.md): XMR and XMS (XMODEM file transfer), FORMAT, NVSET, RTC, SEDIT, ZIP (the Infocom story interpreter) and ASSIGN
* [DBASIC.md](dos65_docs/DBASIC.md): DBASIC, Enhanced BASIC with DOS/65 disk, file, printer, clock, sound and graphics commands
* [VIDEO_PROGRAMMERS_REFERENCE.md](dos65_docs/VIDEO_PROGRAMMERS_REFERENCE.md): programming the 6502PC's ISA video card
* [SOUND_PROGRAMMERS_REFERENCE.md](dos65_docs/SOUND_PROGRAMMERS_REFERENCE.md): programming the 6502PC's sound card (AY-3-8910 PSG)

## Software for the 6502PC

The `software` folder also holds a word processor, a Pascal compiler and a set of original games for the 6502PC. Each one's own README has the full instructions. `make` builds them and copies them onto the 6502PC disk image (`bin/6502PC/DOS65_6502PC.IMG`). Pascal/65 and the five arcade games below also copy their .COM files into `bin/6502PC`.

### SpeedScript

| Program | Folder | Description |
|---|---|---|
| SPSC | [software/speedscript](software/speedscript) | SpeedScript, the small word processor first published in COMPUTE!, ported from the Commodore 64 version to the 6502PC with the memory-mapped video card (80 columns). |
| SPSCANSI | [software/speedscript](software/speedscript) | The same SpeedScript built for a serial ANSI/VT100 terminal as the console. It also runs on the 6x0x, the Nhyodyne and the Duodyne 6502 board (with a 65C02); see its README. |

### Pascal/65

| Program | Folder | Description |
|---|---|---|
| PASCAL, PRUN | [software/pascal](software/pascal) | A Pascal compiler that produces P-code, and the runtime that runs it. See the [user manual](software/pascal/USER_MANUAL.md). |

### Games

The games need the 6502PC with the ISA video card and the PSG sound card. A joystick on the sound card's port is optional.

| Program | Folder | Description |
|---|---|---|
| WYRMHOLD | [software/wyrmhold](software/wyrmhold) | A top-down fantasy role-playing game: explore a scrolling overworld, two towns and three dungeons, and end the dragon beneath the eastern peaks. Needs WYRMHOLD.GFX on the same disk. |
| BITSWEEP | [software/bitsweep](software/bitsweep) | A maze game: a repair robot sweeps the data bits off a circuit board while four viruses hunt it. |
| SWARMFAL | [software/swarmfall](software/swarmfall) | A space shooter: hold the bottom of the screen against a swarm of diving space bugs. |
| WAYPOINT | [software/waypoint](software/waypoint) | A lander game: fly supplies between landing pads across three moons, against gravity and with limited fuel. |
| VANGUARD | [software/vanguard](software/vanguard) | Starship command: hold a frontier of sixteen sectors against raiders with the patrol cruiser *Vanguard*, using a scanner, a forward view and a sector map. |
| SKYWATCH | [software/skywatch](software/skywatch) | Air defence: one gun battery and four towns in a valley; set where each shell bursts to bring down bombers, drones and warheads, wave after wave, through the night. |

Each arcade game has a title page with a demo. Swarmfall, Waypoint, Vanguard and Skywatch also keep their high scores in a `.HI` file on the current drive.

## Monitor Commands

Each system's 6502 or 65816 board has a machine language monitor in ROM. The 6x0x, the 6502PC, the Nhyodyne and the Duodyne 6502 board use versions of Jim Butterfield's SUPERMON; complete instructions and the original source are [here](https://github.com/danwerner21/supermon64). The Duodyne 65816 board uses Supermon 816 by BCS Technology. Numbers are typed in hex.

These commands are the same on every system:

 Command | Description
------- | -----------
A | Assemble (`.` also works, except on the 65816)
C | Compare two memory ranges
D | Disassemble
F | Fill memory
G | Go: run code at an address
H | Hunt (search) memory
J | Run code as a subroutine
L | Load a Motorola S19 file sent to the serial port
M | Display memory
R | Display the registers
T | Transfer (copy) memory
\> | Modify memory, for example `>003A 04`
; | Modify the registers
$ + & % | Convert a number from hex, decimal, octal or binary (on the 65816, octal is `@`)

From DOS/65, `GO $FFF3` runs the ROM's S19 loader without going back to the monitor.

The `B` (boot) and `W` (write OS) commands, and the 65816 monitor's differences, are described in each system's README.

## Console Redirection

The console is the device DOS/65 uses for its prompt, for keyboard input and for program output. A byte in zero page, `CONSOLE` (at `$003A` on all systems except the Duodyne 6502 board, where it is at `$060F`), selects it. It holds the number of the first BIOS function of the console's driver, and every console call is passed on to that driver, so changing the byte switches the console at once. On every system, `04` is serial port 1 (9600 baud, 8 data bits, no parity, 1 stop bit); to switch to it from the monitor prompt, type:
```
>003A 04
```
The other values, and how the console at power-on is chosen, depend on the system; see its README.

The [XMR and XMS](dos65_docs/UTILITIES.md#xmr-and-xms-xmodem-file-transfer) file transfer programs always use the serial port, whatever the console is.

## Building

Everything is built with `make`, from the top of the repository or from a single folder. The tools needed are [cc65](https://cc65.github.io/) (ca65 and ld65), [SRecord](https://srecord.sourceforge.net/) (srec_cat), and cpmtools (cpmcp and cpmrm, using the `wbw_hd512` format in each folder's `diskdefs`) to copy programs onto the disk images. The Nhyodyne and Duodyne loaders also need `z80asm`. `make pretty` reformats the sources with pretty6502.

Each system's firmware is in its own folder, and its build copies the results into that system's `bin` folder; the build options are in that folder's README. DOS/65 itself (`dos65_os`) is built for each memory layout: at `$B800` for the 6x0x and the 6502PC, and at `$D000` for the Nhyodyne and Duodyne. The utilities are in `dos65_utilities`, and the other programs in `software`.

Drives and slices do not need a custom ROM. The device, unit and slice behind each drive letter can be changed while DOS/65 is running with [ASSIGN](dos65_docs/UTILITIES.md#assign-drive-assignments).

## Memory Map

The memory map as a program sees it. DOS/65 sits at `$B800` on the 6x0x and the 6502PC, and at `$D000` on the Nhyodyne and Duodyne, so the space for programs ends at `$B7FF` or `$CFFF`. The I/O addresses for each system are in its README.

 From | To | Description
------ | ---- | ----------------------------
0000 | 00FF | Zero page. DOS/65 and the BIOS use `$02-$45` and `$EC-$F5`; `$32` is the FARCALL function number and `$3A` the console. The rest is free for programs.
0100 | 0102 | Warm boot: `JMP` back to DOS/65
0103 | 0105 | PEM entry: `JSR $0103` with the function number in X
0106 | 0106 | I/O status
0107 | 0127 | Default FCB (the first file name on the command line)
0128 | 01A7 | Default disk buffer
01A8 | 01FF | 6502 stack
0200 | 02FF | Memory move and paging routines, driver storage
0300 | 03FF | Monitor input buffer
0400 | 05FF | Disk host buffer
0600 | 07FF | Driver working storage (disk, DSKY, video cursor)
0800 | B7FF or CFFF | Transient program area (TEA): programs load and run at `$0800`
B800 or D000 | | DOS/65: CCM (command processor), PEM and SIM
E000 | EFFF | I/O (see the system's README)
F000 | FFFF | ROM: the monitor and BIOS. `$FFF0` DO_FARCALL (BIOS functions, number in `$32`), `$FFF3` the S19 loader, `$FFFA` the 6502 vectors

On the 6x0x and the 6502PC, the BIOS drivers are not in this map: they sit at `$C000` in a second MMU task (task 1), which DO_FARCALL switches to for the length of each call.

# DOS/65 on the Duodyne 6502 Board

On the Duodyne, DOS/65 runs on the 6502 processor board alongside the Z80 running RomWBW. This folder holds the 6502 board's ROM (its SUPERMON monitor), the DOS/65 drivers (serial port, IDE, floppy and the clock), and the Z80 loader that starts DOS/65 from CP/M. The 65816 processor board has its own folder, [duodyne_firmware](../duodyne_firmware).

The general DOS/65 information (the utilities, the common monitor commands, the console byte and the memory map) is in the [main README](../README.md).

## Starting DOS/65

Copy `bin/duodyne02/DUODOS65.COM` to a CP/M drive and run it from the CP/M prompt:
```
DUODOS65
```
It loads DOS/65 and hands the machine over to the 6502. The console is the serial port (9600 baud, 8 data bits, no parity, 1 stop bit). On this board the console byte is at `$060F`, not `$003A`.

## Programs

On this system DOS/65 runs programs with the file type `.CO6`, so they can share a disk with CP/M's `.COM` files. When you copy a program over, give it the `.CO6` type (for example `XMR ALLOC.CO6`).

`bin/duodyne02/hd512_duodyne.img` already holds the utilities, DBASIC and the Z-machine games, as `.CO6` files. ASSIGN and PRPDRV are built for this board in particular. The other Duodyne-specific programs are in `bin/duodyne02`, and the programs every system uses are in `bin/common`.

## Monitor Commands

The 6502 board's monitor has the [commands every monitor has](../README.md#monitor-commands). `B`, `W` and `Z` are reserved for boot, write-OS and clear-directory, but give an error for now, so DOS/65 is started with DUODOS65.COM.

## Building

`make` in this folder builds the ROM image (`rom02.hex`) and `DUODOS65.COM`, and copies `DUODOS65.COM` to `bin/duodyne02`. It needs `z80asm` for the Z80 loader as well as the cc65 tools.

## Memory Map

DOS/65 runs at `$D000`, so programs have `$0800-$CFFF`. The rest of the map is in the [main README](../README.md#memory-map).

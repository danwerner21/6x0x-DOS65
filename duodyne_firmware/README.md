# DOS/65 on the Duodyne 65816 Board

On the Duodyne, DOS/65 runs on the 65816 processor board alongside the Z80 running RomWBW. This folder holds the 65816 ROM (the Supermon 816 monitor), the DOS/65 drivers (serial port, IDE and the clock), and the Z80 loader that starts DOS/65 from CP/M. The 6502 processor board has its own folder, [duodyne02_firmware](../duodyne02_firmware).

The general DOS/65 information (the utilities, the common monitor commands, the console byte and the memory map) is in the [main README](../README.md).

## Starting DOS/65

`DUODOS65.COM` is on the disk image `bin/duodyne/hd512_duodyne.img`, and also in `bin/duodyne`. From the CP/M prompt, run:
```
DUODOS65
```
It loads DOS/65 and hands the machine over to the 65816. The console is the serial port (9600 baud, 8 data bits, no parity, 1 stop bit).

## Programs

On this system DOS/65 runs programs with the file type `.CO6`, so they can share a disk with CP/M's `.COM` files. When you copy a program over, give it the `.CO6` type (for example `XMR ALLOC.CO6`).

`hd512_duodyne.img` already holds the utilities, DBASIC and the Z-machine games, as `.CO6` files. Some of them are 65816 builds with their own names in the `bin` folders: `XMR816.COM`, `XMS816.COM` and `ZIP816.COM` in `bin/common`, and `DBASIC816.COM` and `BCOMP816.COM` in `bin/duodyne`. On the disk image they are stored under the usual names (`XMR.CO6`, `DBASIC.CO6` and so on).

## Monitor Commands

The 65816 board uses Supermon 816 by BCS Technology. It has the [commands every monitor has](../README.md#monitor-commands) except `.` for assemble, and no boot command. It takes 24-bit addresses (bank and address, for example `M 002000 0020FF`). Any number can be typed with a radix symbol (`$` hex, `+` decimal, `@` octal, `%` binary); hex is the default.

## Building

`make` in this folder builds the ROM image (`rom816.hex`), `dos65_d000.s19` and `DUODOS65.COM`. It copies `dos65_d000.s19` and `DUODOS65.COM` to `bin/duodyne`, and puts `DUODOS65.COM` on `hd512_duodyne.img`. It needs `z80asm` for the Z80 loader as well as the cc65 tools.

## Memory Map

DOS/65 runs at `$D000`, so programs have `$0800-$CFFF`. The rest of the map is in the [main README](../README.md#memory-map).

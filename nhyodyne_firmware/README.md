# DOS/65 on the Nhyodyne

On the Nhyodyne, DOS/65 runs on the 6502 processor board alongside the Z80 running RomWBW. This folder holds the DOS/65 drivers (serial port, IDE, the memory disk, floppy and the DSKY), the SUPERMON monitor, and the Z80 loader that starts DOS/65 from CP/M.

The general DOS/65 information (the utilities, the common monitor commands, the console byte and the memory map) is in the [main README](../README.md).

## Starting DOS/65

Copy `bin/nhyodyne/DOS65.COM` and `bin/nhyodyne/DOS65DRV.SYS` to a CP/M drive. From the CP/M prompt, run:
```
DOS65
```
DOS65.COM loads the drivers from `DOS65DRV.SYS` (on the same drive), loads DOS/65, and hands the machine over to the 6502. If more than one 6502 board is installed, give the CPU unit (0-9) as an argument, for example `DOS65 1`.

The console is serial port 1 (9600 baud, 8 data bits, no parity, 1 stop bit).

## Programs

On this system DOS/65 runs programs with the file type `.CO6`, so they can share a disk with CP/M's `.COM` files. When you copy a program over, give it the `.CO6` type (for example `XMR ALLOC.CO6`).

As the disk is shared with CP/M, you can put programs on it from CP/M (with RomWBW's XMODEM, for example) as long as they get the `.CO6` type. From DOS/65, copy them across with XMR; see [Loading the DOS/65 Utilities](../README.md#loading-the-dos65-utilities) in the main README. The Nhyodyne-specific programs are in `bin/nhyodyne`, and the programs every system uses are in `bin/common`.

## Monitor Commands

Besides the [commands every monitor has](../README.md#monitor-commands), the Nhyodyne monitor has:

 Command | Description
------- | -----------
B uu dd | Boot DOS/65 from unit `uu` of device `dd`: it reads the boot sector into `$0400` and runs it. Devices: `3D` IDE, `40` the memory disk, `43` floppy.

## Building

`make` in this folder builds `dos65.com` and `dos65drv.sys` and copies them to `bin/nhyodyne`. It needs `z80asm` for the Z80 loader as well as the cc65 tools.

`make rom.bin` builds an MBC ROM image with the monitor and drivers in ROM, copied to `bin/nhyodyne/mbcrom.bin`. ROM support for the Nhyodyne is still on the TODO list.

DOS/65 itself is built in `dos65_os` at `$D000` (`dos65_d000.s19`).

## Memory Map

DOS/65 runs at `$D000`, so programs have `$0800-$CFFF`. The rest of the map is in the [main README](../README.md#memory-map).

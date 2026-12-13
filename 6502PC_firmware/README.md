# DOS/65 on the 6502PC

This folder holds the 6502PC firmware: the BIOS and the SUPERMON monitor in ROM, the DOS/65 drivers (serial port, IDE, CH375 USB, the ESP32 console, the ISA video card, the clock) and the loader that makes `pcdos65.s19`, the loadable DOS/65 image.

The general DOS/65 information (the utilities, the common monitor commands, the console byte and the memory map) is in the [main README](../README.md). The 6502PC's ISA video and sound cards are documented in the [video](../dos65_docs/VIDEO_PROGRAMMERS_REFERENCE.md) and [sound](../dos65_docs/SOUND_PROGRAMMERS_REFERENCE.md) programmer's references.

## Bringing Up the System

### Program the ROM

Program `bin/6502PC/rom.hex` into your EPROM or EEPROM. Selection and use of a suitable EPROM programmer is beyond the scope of this document. See [Building](#building) for the console choices.

### The Quick Way: the Disk Image

`bin/6502PC/DOS65_6502PC.IMG` is a ready-made disk with DOS/65 in its boot area and the utilities, DBASIC, SpeedScript, Pascal/65 and the games already on it. Write it to your media, then type `B` and press Enter at the monitor prompt to boot.

### From an Empty Disk

The serial port runs at 9600 baud, 8 data bits, no parity, 1 stop bit.

1. **Clear the boot device.** DOS/65 is sensitive to garbage in the boot and directory areas of a new device. At the monitor prompt, type `L` and press Enter, then send `bin/common/clrdir.s19` from a terminal program on your PC as a file dump (the system appears to freeze while it waits). Start it with `G 0800` and follow the prompts. Do this only on a NEW device: on a drive in use, DATA WILL BE LOST.
1. **Load DOS/65.** Type `L` and press Enter, and send `bin/6502PC/pcdos65.s19`.
1. **Write it to the disk.** Type `W` and press Enter, and press `Y` to confirm. This writes the image to the boot area of the IDE disk.
1. **Boot.** Type `B` and press Enter.

If your terminal program sends the file too quickly (you see `?` characters in the echoed stream), add a delay between characters and lines; on TeraTerm, 5 ms between characters and 10 ms between lines works well. Press Enter after each transfer to get a clean prompt.

Then copy the utilities across with XMR; see [Loading the DOS/65 Utilities](../README.md#loading-the-dos65-utilities) in the main README. The 6502PC-specific programs are in `bin/6502PC`, and the programs every system uses are in `bin/common`.

## Monitor Commands

Besides the [commands every monitor has](../README.md#monitor-commands), the 6502PC monitor has:

 Command | Description
------- | -----------
B | Boot DOS/65 from the boot area of the IDE disk: it loads the boot image into `$0800-$7FFF` and runs it.
W | Write the image in `$0800-$7FFF` (for example, `pcdos65.s19` just loaded with `L`) to the boot area of the IDE disk. It asks for `Y` to confirm.

## Console

The byte at `$003A` (`CONSOLE`) selects the console:

 Value | Console
------ | -------
04 | serial port 1
09 | the ESP32 console: video and keyboard
0E | ESP32 video, keyboard on the keyboard controller
13 | the ISA video card and its keyboard

The console at power-on is set by the ROM (see below).

## Building

`make` in this folder builds `rom.hex`, the DOS/65 drivers and `pcdos65.s19`, and copies `rom.hex` and `pcdos65.s19` to `bin/6502PC`.

The BIOS is assembled three ways: for a serial console (the default), with `-D ESP` for the ESP32 console, and with `-D VIDEO` for the ISA video card. `rom.hex` is made of the serial build and the video build. To use the ESP32 build instead of the video one, swap the two `srec_cat ... rom.h2` lines in the `rom.hex` rule of the Makefile.

DOS/65 itself is built in `dos65_os` at `$B800` (`dos65_pc6502.s19`).

## Memory Map

DOS/65 runs at `$B800`, so programs have `$0800-$B7FF`. `$E000-$EEFF` is the ISA bus (the sound card's 8255 is at `$E230`), and the on-board devices are at `$EF00`: the serial port at `$EF84` and the MMU at `$EFD0-$EFE7`. `$FFF6` is SETPAGE, which maps a physical page into a bank. The rest of the map is in the [main README](../README.md#memory-map).

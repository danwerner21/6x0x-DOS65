# DOS/65 on the Retrobrew Computers 6x0x

This folder holds the ROM firmware for the [6x0x SBC](https://retrobrewcomputers.org/doku.php?id=boards:sbc:6x0x-atx-6u:start): the BIOS, the SUPERMON monitor, and the drivers for the serial port, the Propeller console and SD card (ParPortProp), IDE, floppy, the DS1302 clock and the DSKY. The Propeller firmware is in `BusPortProp/`.

The general DOS/65 information (the utilities, the common monitor commands, the console byte and the memory map) is in the [main README](../README.md).

## Jumper Settings

See the Retrobrew Computers Wiki [here](https://retrobrewcomputers.org/doku.php?id=boards:sbc:6x0x-atx-6u:start) for instructions on setting the jumpers for your hardware. As this version of DOS/65 uses the MMU, it is important that:
 * there must be no jumper on K17
 * XJ6 must be jumpered from 1 to 3 (no pin 2)
 * XK1 is on 5 & 6
 * pin 2 of XK2 must be jumpered to GND (not 1 or 3)

To use floppy drives with DOS/65, the CPU must be running at 2 MHz or better.

## Bringing Up the System

### Program the ROM

Program `bin/6x0x/rom.hex` into your EPROM or EEPROM. It should provide sane defaults; see [Building](#building) for the options. Selection and use of a suitable EPROM programmer is beyond the scope of this document.

### Program the Propeller EEPROM

The folder `BusPortProp/FullColorTerm` holds the source code and binary image for the Propeller microcontroller that handles the keyboard, video, sound and SD card interface. There are two versions of the Propeller firmware: `ParPortPropFullColor.eeprom`, a full-color terminal using a 1280×1024 tile driver, and `ParPortPropOriginal.eeprom`, an alternate version for older monitors using a different Propeller driver.

The Propeller EEPROM (U25) can be programmed:

1. with a standalone EEPROM programmer;
1. through a serial cable to the serial port on the 6x0x;
1. with a PropPlug adapter from Parallax.

For #1, selection and use of a suitable programmer is beyond the scope of this document.

For #2 or #3, download the Propeller Tool from Parallax (free). It includes documentation on using either a serial cable or a PropPlug. In a nutshell:

* Start the Propeller Tool
* Use File → Open… to select and open the `.eeprom` file
* Choose “Load EEPROM” from the “Object Info” dialog box

When the system starts, you should see:

```
        RetroBrew Computers 6x0x

         .d8888b.            .d8888b.
        d88P  Y88b          d88P  Y88b
        888                 888    888
        888d888b.  888  888 888    888 888  888
        888P  Y88b `Y8bd8P' 888    888 `Y8bd8P'
        888    888   X88K   888    888   X88K
        Y88b  d88P .d8  8b. Y88b  d88P .d8  8b.
          Y8888P   888  888   Y8888P   888  888

        SD CARD: INITIALIZED
        PPIDE: NOT FOUND

        PC  SR AC XR YR SP   V1.2
        ; F06F 35 29 08 00 FF

```
(The register values and hardware messages may be different for your build.)

### Switch the Console to the Serial Port (optional)

It is convenient, but not essential, to move the console to the serial port so that everything can be done from your PC (9600 baud, 8 data bits, no parity, 1 stop bit). At the monitor prompt, type:
```
>003A 04
```
then continue with a terminal program on your PC attached to the primary serial port, using either:
* P25, TTL levels serial, pin 1 = lower left, above pin 16 of left MAX232
* P31, RS232 levels serial, pin 1 = lower left, above pin 9 of left MAX232

### Sending S19 Files

Several steps below load a Motorola S19 file into memory. At the monitor's `.` prompt, type:
```
L <press the enter key>
```
The 6x0x will appear to freeze, but it is waiting for an S19 file on the serial port. From a terminal program on your PC, do a file dump of the file. You may need to tell your terminal program to insert a delay between characters and between lines so the characters are not sent too quickly; on TeraTerm, 5 ms between characters and 10 ms between lines works well. If the transfer is working, you should see the file echoed to your terminal window. You should not see any `?` characters in the stream; if you do, there was a checksum error and you need to increase the delays. When the transfer is complete, the 6x0x returns to the `.` prompt. Some terminal programs send extra control characters after the file, so it is a good idea to press Enter after each transfer to get a clean prompt.

### Clear the Boot Device

DOS/65 is sensitive to garbage in the boot and directory areas of its storage devices, so a new device must be cleared first with CLRDIR. You can skip this step if you imaged your media with one of the disk images in the `bin` folders.

Load `bin/common/clrdir.s19` (see [Sending S19 Files](#sending-s19-files)), then start it with:
```
G 0800 <press the enter key>
```
and follow the prompts to clear the first slice of each device attached to the 6x0x.

You only need to do this on a NEW device that has never been used with this version of DOS/65. If it is run on a drive in use, DATA WILL BE LOST.

This version supports the RomWBW concept of "slices", which lets DOS/65 divide a large drive into several. For now it is only important to clear the first few tracks of the device (eventually you should clear the first few tracks of each slice you use). More information on slices is in the RomWBW documentation.

### Load the OS into RAM

Load `bin/6x0x/dos65_b800.s19` the same way, then start DOS/65 with:
```
G B800 <press the enter key>
```

If DOS/65 has started, you should see:
```
DOS/65 ON THE 6x0x RBC
SD CARD: INITIALIZED
PPIDE : NOT PRESENT

A>
```

Your 6x0x is now running DOS/65. Your SD card is drive A, and you can run any of the built-in DOS commands.

### Save the OS to the Boot Area of the SD Card

Next, load a few key programs onto the SD card and save the OS into its boot area, so the system can boot without an attached PC.

Start with a program that calls the BIOS S19 loader. At the `A>` prompt, type:
```
GO $FFF3
```
This calls the BIOS S19 loader, which waits for an S19 file just like the monitor's `L` command. Send `bin/common/s19.s19`. When DOS/65 returns to the `A>` prompt, type:
```
SAVE 1 A:S19.COM
```
You have saved your first utility to the SD card.

The next utility is WRITEOS, which copies the running DOS/65 to the boot area of a drive. Type:
```
S19
```
and send `bin/common/writeos.s19`. At the `A>` prompt, type:
```
SAVE 5 A:WRITEOS.COM
```

Now run WRITEOS to copy DOS/65 to the SD card:
```
WRITEOS
```
The 6x0x should respond with:
```
WRITEOS - WRITE DOS/65 FROM MEMORY TO BOOT TRACK

SELECT DRIVE:
(I) IDE PRIMARY
(S) SD CARD
(F) FLOPPY A:
```
Type `S` (in capitals) to write the running image to the SD card. You can now power off the 6x0x and boot DOS/65 from the SD card by typing:
```
B 00 40
```
at the monitor prompt (see [Monitor Commands](#monitor-commands)).

### Load XMR

Finally, load XMR, the XMODEM receiver, which makes copying the rest of the programs much quicker. At the `A>` prompt, type:
```
S19
```
send `bin/common/xmr.s19`, wait for the prompt, and type:
```
SAVE 17 A:XMR.COM
```

The rest of the utilities can now be sent with XMR; see [Loading the DOS/65 Utilities](../README.md#loading-the-dos65-utilities) in the main README. The 6x0x-specific programs are in `bin/6x0x`, and the programs every system uses are in `bin/common`.

## Monitor Commands

Besides the [commands every monitor has](../README.md#monitor-commands), the 6x0x monitor has:

 Command | Description
------- | -----------
B uu dd | Boot DOS/65 from unit `uu` of device `dd`: it reads the boot sector into `$0400` and runs it. Devices: `3D` IDE, `40` SD card, `43` floppy. For example, `B 00 40` boots from the SD card.

## Console

The byte at `$003A` (`CONSOLE`) selects the console:

 Value | Console
------ | -------
04 | serial port 1
09 | the Propeller console: video and PS/2 keyboard

The console at power-on is set by the NVRAM in the DS1302 clock chip. Use [NVSET](../dos65_docs/UTILITIES.md#nvset-clock-and-start-up-settings) to choose the Propeller console or serial port 1.

## Building

`make` in this folder builds `rom.hex` and copies it to `bin/6x0x`. Build options are in `bios_options.asm`; at present the only option is `DSKYOSC`, the oscillator frequency of a DSKY Next Generation. The start-up console and the DSKY type are not build options; they are kept in NVRAM and set with NVSET.

DOS/65 itself is built in `dos65_os` at `$B800` (`dos65_b800.s19`).

## Memory Map

DOS/65 runs at `$B800`, so programs have `$0800-$B7FF`. The I/O space is at `$E000`, with the MMU registers at `$EA00`. The rest of the map is in the [main README](../README.md#memory-map).

## DS1302 NVRAM Memory Map

 Location | Description
------ | -----------------------
00 | Seconds
01 | Minutes
02 | Hours
03 | Date
04 | Month
05 | Day
06 | Year
07 | Control
08 | Charger Control
1F | Clock Burst
20 | NV RAM SIGNATURE (A5=VALID)
21 | DEFAULT CONSOLE
22 | DSKY SETTING
23-3E | UNUSED
3F | RAM Burst

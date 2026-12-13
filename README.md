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


1. IO ASSIGNMENT?
1. punwrt (SERIAL, ETH,  OR CASSETTE SUPPORT) s19?
1. rdrinp (SERIAL, ETH,  OR CASSETTE SUPPORT) s19?


## BUGS
1. DSKY GETKEY DISPLAY BUG
1. POSSIBLE? FD0 Software bug (fd1 works fine . . )
1. sedit needs to be terminal independent 

---

## System install

### REQUIRED FOR OPERATION

1. 6502PC, Duodyne, Nhyodyne, or 6x0x WITH A 6502 or 65816  PROCESSOR INSTALLED, 
1. Supported console 
1. Supported fixed storage 



### Jumper Settings
For the 6x0x
See the Retrobrew computers Wiki [here](https://retrobrewcomputers.org/doku.php?id=boards:sbc:6x0x-atx-6u:start) for instructions on setting the jumpers for your particular hardware configuration.   Note that as this version of DOS/65 uses the MMU, it is important that:
 * there must be no jumper on K17
 * XJ6 must be jumpered from 1 to 3 (no pin 2)
 * xk1 is on 5&6
 * pin 2 of xk2 must be jumpered to GND (not 1 or 3)

 Also, to utilize floppy drives with DOS/65 the CPU must be running at 2Mhz or better.

For the other platforms, see the appropriate hardware documentation

### BRINGING UP THE SYSTEM
#### Program the rom image on to EPROM or EEPROM from the bin folder in this repo
The default build ROM.HEX file in the bin folders for each system can be programmed into your selected ROM chip type and should provide sane defaults.

See the "Building a Custom ROM Image" section for details on what configuration options are available and how to build a custom ROM image.

Selection and use of a suitable EPROM programmer is required and beyond the scope of this document.


#### Program the ParPortProp.eeprom rom image to the 6x0x board
In this repo in the folder 6x0x_firmware/BusPortProp/FullColorTerm is the source code and binary image for the Propeller microcontroller that handles the Keyboard, Video, Sound, and SD card interface for the 6x0x.  Note that there are two versions of the Propeller firmware, “ParPortPropFullColor.eeprom” which is a full-color terminal using a 1280×1024 tile driver and “ParPortPropOriginal.eeprom” which is an alternate version for older monitors using a different Propeller driver.

Programming of the Propeller EEPROM(U25) can be accomplished in any of the following ways:

1. Via a standalone EEPROM programmer
1. Via a serial cable to the serial port on the 6x0x
1. Via a PropPlug adapter available from Parallax

For #1, selection and use of a suitable programmer is required and beyond the scope of this document.

For #2 or #3, you must download the Propeller Tool from Parallax (free). This tool includes documentation on using either a serial cable or a PropPlug to program your device. In a nutshell, you will follow this procedure to program your selected eeprom file:

* Start the Propeller Tool
* Use File → Open… to select and open ParPortProp.eeprom
* Choose “Load EEPROM” from the subsequent “Object Info” dialog box.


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
(note that the register values and hardware initialization messages may be different for your build)

At this juncture it is convenient (but not essential) to redirect the console to the serial port so that all operations can be done from your attached PC. (9600 baud, 8 data bits, no parity, 1 stop bit)

To do this type:
```
>003A 04
```
at the monitor prompt, then you can continue to interact with the 6x0x system using a terminal program on your PC attached to the 6x0x SBC on the Primary serial port using either:
* P25, TTL levels serial, pin 1 = lower left, above pin 16 of left MAX232
* P31, RS232 levels serial, pin 1 = lower left, above pin 9 of left MAX232


#### Clear the Boot Device
DOS/65 is a bit sensitive to garbage that is in the boot and directory areas of its storage devices.  Therefore it is important to have a way to clear these areas.   The CLRDIR program included in this repo provides a program to accomplish this task.

You can skip this step (and all of the OS load steps) if you imaged your media with one of the predefined images that are included in the BIN folders.  If you use a disk image, just type "B <ENTER>" at the prompt to boot your system.

To load the clrdir program into RAM, type:
```
L <press the enter key>
```
The 6x0x will appear to freeze, but it is actually waiting for a Motorola “S19” file to be sent to the serial port from your PC.  From a terminal program on your PC (9600 baud, 8 data bits, no parity, 1 stop bit), do a file dump of the “clrdir.s19” from the bin folder of this repo.  You may need to tell your terminal program to insert a delay between characters and between lines in order to ensure that you do not send the characters too quickly.  On my TeraTerm, 5ms between characters and 10ms between lines seems to work out about right.  If the file transfer is working normally, you should see the s19 file echoed to your pc terminal window.   You should not see any “?” characters in the stream, if you do, there was a checksum error and you need to increase your delay settings.   When the transfer is complete the 6x0x screen should return to the “.” Prompt.  Note that some terminal programs will insert some extra control characters after sending S19 files.  It will probably be necessary to hit "enter" after any of the file transmissions referenced in this document complete, just to be sure you have a clean prompt with no extra characters.

To start clrdir type:
```
G 0800 <press the enter key>
```

Then follow the on screen prompts to clear the first slice of any devices you have attached to the 6x0x system.

Prior to starting DOS/65 with an attached SD card or IDE device it is important to run this command on a blank device.  Note that you only need to run this command on a NEW device that has never been used with this version of DOS/65 before-- if it is ran on an existing drive DATA WILL BE LOST.

This version supports the ROMWBW concept of "Slices" to allow large drives to be partitioned off to allow DOS/65 to make use of a much larger device.   See the "Building a Custom ROM Image" section of this document for more information.  For now, it is only important to clear the first few tracks of the device (eventually it will be important to ensure that you have cleared the first few tracks of each Slice).   More information on slices can be found in the RomWBW documentation.


#### load the OS into RAM (6x0x)
To load the OS image into RAM, at the 6x0x “.” prompt type:
```
L <press the enter key>
```
Just like with the clrdir.s19 load, the 6x0x will appear to freeze. Now do a file dump of the “dos65.s19” from the bin folder of this repo . .  and just like before it is a good idea to hit "enter" after any of the file transmissions referenced in this document complete, just to be sure you have a clean prompt with no extra characters.

To start DOS/65 type:
```
G B800 <press the enter key>
```

This will start DOS/65.  If DOS has started successfully you should see:
```
DOS/65 ON THE 6x0x RBC
SD CARD: INITIALIZED
PPIDE : NOT PRESENT

A>
```

CONGRATULATIONS! Your 6x0x SBC is now running DOS/65.   You should be able to see your SD card as drive "A" and can now run any of the internal DOS commands.

#### Save the running OS in RAM on to the boot area of the SD card (6x0x)
The next steps we need to accomplish is to load a few key programs on to the SD card, and save the OS into the boot area of the SD card to allow us to boot the system without an attached PC.

We want to begin by loading a DOS/65 program that will access the BIOS S19 file loader.

At the DOS/65 “A>” prompt type:
```
GO $FFF3
```
This calls the BIOS S19 loader and just like before is now waiting for you to dump a s19 file to the serial port from your PC terminal program.   The file we want to send now is the "S19.S19" file from the bin folder of the repo.  Once the file is sent, DOS/65 should return to a "A>" prompt.
On the 6x0x “A>” prompt type:
```
SAVE 1 A:S19.COM
```
You have just saved your first utility to the DOS/65 SD disk!

The next utility we want to save to the SD card is the "WRITEOS" utility.  This program will copy the running version of DOS/65 to a selected drive.   To upload this utility type:

```
S19
```
at the DOS/65 prompt. . .  and again the 6x0x is now waiting for you to dump a s19 file to the serial port from your PC terminal program.   The file we want to send now is the "WRITEOS.S19" file from the bin folder of the repo.  Once the file is sent, DOS/65 should return to a "A>" prompt.
On the 6x0x “A>” prompt type:
```
SAVE 5 A:WRITEOS.COM
```

Once this is complete, you can then call the WRITEOS.COM program to copy DOS/65 to the SD Card.
On the 6x0x “A>” prompt type:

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

Type:
```
S
```
(make sure it is in caps) to write the running image to the SD card and . . .  That's it!  you should now be able to power off your 6x0x system and boot DOS/65 from the SD card by typing:
```
B 00 40
```
from the system monitor's prompt (unit 0 of the SD card; see [Monitor Commands](#monitor-commands)).


#### load the OS into RAM (Others)
To load the OS image into RAM, at the prompt type:
```
L <press the enter key>
```
Just like with the clrdir.s19 load, the system will appear to freeze. Now do a file dump of the “pcdos65.s19” (for the 6502PC . ) from the bin folder of this repo . .  and just like before it is a good idea to hit "enter" after any of the file transmissions referenced in this document complete, just to be sure you have a clean prompt with no extra characters.

Once the load is completed type:
```
W <press the enter key>
```

This will write the DOS/65 image to disk. then type:
```
B <press the enter key>
```
to boot the system.
 

 
##### Load XMR
 On the 6x0x “A>” prompt type:
```
S19
```
 Dump XMR.S19 from the bin folder in the repo to serial port from your PC terminal program, wait for the 6x0x to return to the prompt when the load is complete.

On the 6x0x “A>” prompt type:
```
SAVE 17 A:XMR.COM
```


#### Load the remaining DOS/65 utilities to the SD Card

Now that we have the capability of doing a direct X-Modem transfer, we can use the XMR.COM program to quickly and easily receive files using a terminal program.

To use the XMR program simply type:

```
XMR FILENAME.COM
```

then use your terminal software to upload the following utilities (one at a time):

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
* SPSCANSI.COM (SPEEDSCRIPT FOR 6502PC WITH SERIAL ANSI/VT100 CONSOLE)
* DBASICMP.COM (FOR 6502PC WITH MEMORY MAPPED VIDEO)
* PASCAL.COM, PRUN.COM (PASCAL/65 COMPILER AND P-CODE RUNTIME)
* WYRMHOLD.COM, WYRMHOLD.GFX (FOR 6502PC WITH ISA VIDEO AND SOUND CARDS)
* BITSWEEP.COM (FOR 6502PC WITH ISA VIDEO AND SOUND CARDS)
* SWARMFAL.COM (FOR 6502PC WITH ISA VIDEO AND SOUND CARDS)
* WAYPOINT.COM (FOR 6502PC WITH ISA VIDEO AND SOUND CARDS)
* VANGUARD.COM (FOR 6502PC WITH ISA VIDEO AND SOUND CARDS)
* SKYWATCH.COM (FOR 6502PC WITH ISA VIDEO AND SOUND CARDS)

### Documentation

The `dos65_docs` folder holds the original DOS/65 manuals (PDF) and guides to the programs added for this port:

* [UTILITIES.md](dos65_docs/UTILITIES.md): XMR and XMS (XMODEM file transfer), FORMAT, NVSET, RTC, SEDIT, ZIP (the Infocom story interpreter) and ASSIGN
* [DBASIC.md](dos65_docs/DBASIC.md): DBASIC, Enhanced BASIC with DOS/65 disk, file, printer, clock, sound and graphics commands
* [VIDEO_PROGRAMMERS_REFERENCE.md](dos65_docs/VIDEO_PROGRAMMERS_REFERENCE.md): programming the 6502PC's ISA video card
* [SOUND_PROGRAMMERS_REFERENCE.md](dos65_docs/SOUND_PROGRAMMERS_REFERENCE.md): programming the 6502PC's sound card (AY-3-8910 PSG)

### Software for the 6502PC

The `software` folder also holds a word processor, a Pascal compiler and a set of original games for the 6502PC. Each one's own README has the full instructions. `make` builds them and copies them onto the 6502PC disk image (`bin/6502PC/DOS65_6502PC.IMG`). Pascal/65 and the five arcade games below also copy their .COM files into `bin/6502PC`.

#### SpeedScript

| Program | Folder | Description |
|---|---|---|
| SPSC | [software/speedscript](software/speedscript) | SpeedScript, the small word processor first published in COMPUTE!, ported from the Commodore 64 version to the 6502PC with the memory-mapped video card (80 columns). |
| SPSCANSI | [software/speedscript](software/speedscript) | The same SpeedScript built for a serial ANSI/VT100 terminal as the console. |

#### Pascal/65

| Program | Folder | Description |
|---|---|---|
| PASCAL, PRUN | [software/pascal](software/pascal) | A Pascal compiler that produces P-code, and the runtime that runs it. See the [user manual](software/pascal/USER_MANUAL.md). |

#### Games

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

### Monitor Commands

Each system's ROM starts in a machine language monitor. The 6x0x, the 6502PC, the Nhyodyne and the Duodyne 6502 board use versions of Jim Butterfield's SUPERMON; complete instructions and the original source are [here](https://github.com/danwerner21/supermon64). The Duodyne 65816 board uses Supermon 816 by BCS Technology. Numbers are typed in hex.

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

#### 6x0x

 Command | Description
------- | -----------
B uu dd | Boot DOS/65 from unit `uu` of device `dd`: it reads the boot sector into `$0400` and runs it. Devices: `3D` IDE, `40` SD card, `43` floppy. For example, `B 00 40` boots from the SD card.

#### 6502PC

 Command | Description
------- | -----------
B | Boot DOS/65 from the boot area of the IDE disk: it loads the boot image into `$0800-$7FFF` and runs it.
W | Write the image in `$0800-$7FFF` (for example, `pcdos65.s19` just loaded with `L`) to the boot area of the IDE disk. It asks for `Y` to confirm.

#### Nhyodyne

 Command | Description
------- | -----------
B uu dd | Boot DOS/65 from unit `uu` of device `dd`, as on the 6x0x. Devices: `3D` IDE, `40` the memory disk, `43` floppy.

#### Duodyne

The Duodyne monitors have no working boot command (on the 6502 board, `B`, `W` and `Z` are reserved for boot, write-OS and clear-directory, but give an error for now). DOS/65 is started with `DUODOS65.COM`, in `bin/duodyne` and `bin/duodyne02`.

On the 65816 board, Supermon 816 takes 24-bit addresses (bank and address, for example `M 002000 0020FF`). Any number can be typed with a radix symbol (`$` hex, `+` decimal, `@` octal, `%` binary); hex is the default.

### Console Redirection

The console is the device DOS/65 uses for its prompt, for keyboard input and for program output. On the 6x0x, the 6502PC and the Nhyodyne, the byte at `$003A` (`CONSOLE`) selects it. It holds the number of the first BIOS function of the console's driver, and every console call is passed on to that driver, so changing the byte switches the console at once.

 Value | 6x0x | 6502PC | Nhyodyne
------ | ---- | ------ | --------
04 | serial port 1 | serial port 1 | serial port 1 (the default)
09 | the Propeller console: video and PS/2 keyboard (the default) | the ESP32 console: video and keyboard | -
0E | - | ESP32 video, keyboard on the keyboard controller | -
13 | - | the ISA video card and its keyboard | -

To switch the console from the monitor prompt, change the byte with the `>` command, for example to the serial port:
```
>003A 04
```
The serial port runs at 9600 baud, 8 bits, no parity, 1 stop bit.

The console in use at power-on is set:
* on the **6x0x**, by the NVRAM in the DS1302 clock chip. Use [NVSET](dos65_docs/UTILITIES.md#nvset-clock-and-start-up-settings) to choose the internal console or serial port 1;
* on the **6502PC**, by the ROM: the BIOS is built for the serial port, the ESP32 or the video card (see below);
* on the **Nhyodyne** and **Duodyne**, it is the serial port. (On the Duodyne the console byte is at `$060F` on the 6502 board.)

The [XMR and XMS](dos65_docs/UTILITIES.md#xmr-and-xms-xmodem-file-transfer) file transfer programs always use the serial port, whatever the console is.

### Building a Custom ROM Image

Everything is built with `make`, from the top of the repository or from a single folder. The tools needed are [cc65](https://cc65.github.io/) (ca65 and ld65), [SRecord](https://srecord.sourceforge.net/) (srec_cat), and cpmtools (cpmcp and cpmrm, using the `wbw_hd512` format in each folder's `diskdefs`) to copy programs onto the disk images. `make pretty` reformats the sources with pretty6502.

Each system's firmware is in its own folder, and its build copies the results into that system's `bin` folder:

* **6x0x** (`6x0x_firmware`): `make` builds `rom.hex` into `bin/6x0x`. Build options are in `bios_options.asm`; at present the only option is `DSKYOSC`, the oscillator frequency of a DSKY Next Generation. The start-up console and the DSKY type are not build options; they are kept in NVRAM and set with NVSET.
* **6502PC** (`6502PC_firmware`): the BIOS is assembled three ways: for a serial console (the default), with `-D ESP` for the ESP32 console, and with `-D VIDEO` for the ISA video card. `rom.hex` is made of the serial build and the video build. To use the ESP32 build instead of the video one, swap the two `srec_cat ... rom.h2` lines in the `rom.hex` rule of the Makefile. The same folder builds the DOS/65 drivers and `pcdos65.s19`, the loadable OS image.
* **Nhyodyne** (`nhyodyne_firmware`): builds `dos65.com`, the drivers (`dos65drv.sys`) and the MBC ROM image (`mbcrom.bin`) into `bin/nhyodyne`.
* **Duodyne** (`duodyne_firmware` for the 65816, `duodyne02_firmware` for the 6502): builds the ROM images and the DOS/65 loader into `bin/duodyne` and `bin/duodyne02`.

DOS/65 itself (`dos65_os`) is built for each memory layout: at `$B800` for the 6x0x and the 6502PC, and at `$D000` for the Nhyodyne and Duodyne.

Drives and slices do not need a custom ROM. The device, unit and slice behind each drive letter can be changed while DOS/65 is running with [ASSIGN](dos65_docs/UTILITIES.md#assign-drive-assignments).

### Memory Map

The memory map as a program sees it on the **6x0x** and the **6502PC** (DOS/65 at `$B800`). On the Nhyodyne and Duodyne, DOS/65 starts at `$D000`, so programs have up to `$CFFF`.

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
0800 | B7FF | Transient program area (TEA): `.COM` programs load and run at `$0800`
B800 | D8xx | DOS/65: CCM (command processor), PEM and SIM
E000 | EFFF | I/O. 6x0x: the I/O space at `$E000`, MMU registers at `$EA00`. 6502PC: the ISA bus (the sound card's 8255 is at `$E230`), and the on-board devices at `$EF00` (serial port at `$EF84`, MMU at `$EFD0-$EFE7`)
F000 | FFFF | ROM: the monitor and BIOS. `$FFF0` DO_FARCALL (BIOS functions, number in `$32`), `$FFF3` the S19 loader, `$FFF6` SETPAGE (6502PC), `$FFFA` the 6502 vectors

The BIOS drivers are not in this map: they sit at `$C000` in a second MMU task (task 1), which DO_FARCALL switches to for the length of each call.


### DS1302 NVRAM Memory Map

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

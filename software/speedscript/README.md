SpeedScript Fork
--------------------
SpeedScript is a very small but full-featured word processor, originally written 
by Charles Brannon, and published in Compute Magazine for various 8-bit
computers. This project is a port of the Commodore 64 version of SpeedScript
to the 6502PC running DOS/65 with the memory mapped video card.

SpeedScript 3.1 for the Commodore 64 was the starting point. It is
one patch away from being SpeedScript 3.2, but this is the version which
had the source code published in print.  You can read the original book
[on archive.org]: https://archive.org/details/Computes_Speedscript



The program works in 80 column mode. 

Command Keys:

* `<RIGHT>`:cursor right
* `<LEFT>`: cursor left
* `<DEL>`:  delete character at cursor
* `Ctrl+D`: delete (S,W,P)
* `Ctrl+S`: home (top of text)
* `<INS>`:  insert mode toggle
* `Ctrl+Q`: erase all text (with confirm)
* `Ctrl+E`: erase (S,W,P)
* `Ctrl+L`: load file
* `Ctrl+V`: save file
* `<F2>`:   save file (alternate for `Ctrl+V`)
* `Ctrl+R`: insert buffer
* `Ctrl+X`: switch (cut to buffer)
* `Ctrl+Z`: go to end of text
* `Ctrl+\`: format code
* `Ctrl+Y`: delete line
* `Ctrl+A`: alpha (go to top of screen)
* `Ctrl+K`: kill buffer
* `Ctrl+H`: hunt/search (backspace handled before here)
* `Ctrl+_`: show free memory
* `Ctrl+C`: tab
* `Ctrl+J`: replace start
* `Ctrl+G`: search and replace
* `<DOWN>`: paragraph down
* `<UP>`:   paragraph up
* `Ctrl+W`: word left
* `Ctrl+U`: word right
* `<F3>`:   return to os
* `<F1>`:   disk catalog
* `<F9>`:   print




Serial / ANSI Terminal Version
------------------------------
`spscansi.com` is built from the same source with the `ANSI` symbol
defined (`ca65 -D ANSI ...`; `make` builds both versions). It runs when
the DOS/65 console is set to the serial port, and drives an 80x24
VT100/ANSI terminal through the BIOS console functions.

* Only changed characters are sent, and the terminal's scrolling region
  is used when the text scrolls, so it works at 9600 baud.
* Keys typed while the screen is updating are held in a small type-ahead
  buffer.
* Arrow keys, Insert, Delete, F1, F2, F3 and F9 work as above. Home and
  End map to `Ctrl+S` (home) and `Ctrl+Z` (end of text). `F2` is handy
  on terminals that take `Ctrl+V` as paste (e.g. Windows Terminal).
* Turn **off** XON/XOFF flow control in the terminal: `Ctrl+S` and
  `Ctrl+Q` are editor commands.
* The command line is white on blue in overwrite mode and black on cyan
  in insert mode (reverse / bold reverse on monochrome terminals).

### Other systems

The ANSI version uses only the BIOS console functions and DOS/65 file
calls, so it is not tied to the 6502PC. `make` also copies it to:

| System | File | Notes |
|---|---|---|
| 6x0x | `bin/6x0x/spscansi.com`, `spscansi.s19` | |
| Nhyodyne | `bin/nhyodyne/spscansi.co6` | |
| Duodyne 6502 board | `bin/duodyne02/spscansi.co6`, and on `hd512_duodyne.img` | A separate build (`spscduo.com`, `-D DUODYNE02`), because this board's `DO_FARCALL` is at `$0200` rather than `$FFF0` |

On every system it needs:

* a **65C02** (or 65816): it is assembled with `.PSC02` and uses 65C02
  instructions, so it will not run on an original NMOS 6502;
* a console that is an **80x24 VT100/ANSI terminal**, normally the serial
  port. Whether the 6x0x's Propeller console handles enough VT100 has
  not been tried.

On the Nhyodyne and Duodyne, DOS/65 programs have the type `.CO6`, which
is why those copies are named `spscansi.co6`. These versions have only
been tested on the 6502PC so far. There is no version for the Duodyne
65816 board yet.

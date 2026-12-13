# ISA Sound Card - Programmer's Reference

This document covers everything software needs to drive the ISA sound card: how the card appears
on the bus, the I/O map, the 8255 that connects the sound chip to the bus, the sound chip's
registers, the joystick ports and the audio output.

Applies to board revision V0.96 (`schematicv0.96.pdf`).

---

## 1. How the card works

The card has two main chips:

* **An AY-3-8910 programmable sound generator (PSG).** It has three square-wave tone channels, one
  noise generator, one envelope generator and two 8-bit I/O ports. A YM2149 fits the same socket
  and is programmed the same way.
* **An 8255 parallel interface (PPI)** that sits in ISA I/O space. The PSG is not on the ISA bus.
  Software reaches it through the 8255: port B carries the PSG's data and register address, and
  three bits of port C drive the PSG's bus control lines.

The two joystick connectors are wired to the PSG's I/O ports, so joysticks are read through the
PSG as well.

What this means for software:

* **Every PSG access takes several I/O writes.** You set up a value on 8255 port B, then pulse the
  PSG control lines on port C ([section 5](#5-talking-to-the-psg)).
* **Reading the PSG means turning 8255 port B around.** Port B is an output while you write and
  must be switched to an input before you read. Joystick reads need this too.
* **No wait states or handshaking.** Each step is an ordinary I/O cycle, and the PSG is fast enough
  that no delays are needed between steps.
* **No interrupts and no DMA.** The PSG plays on its own once its registers are set. Anything that
  changes over time, such as a melody, is driven by the host's own timer.
* **The pitch depends on the host.** The PSG is clocked from the ISA bus clock
  ([section 6.1](#61-clock)), so the same register values give different pitches on different
  machines.

## 2. The I/O address

The card decodes a 16 byte block of ISA I/O space. Address lines A9-A4 are compared against DIP
switch SW2 by a 74LS688, so the block can start at any 16 byte boundary from `$000` to `$3F0`.

| SW2 switch | Address line |
|------------|--------------|
| 1          | A9           |
| 2          | A8           |
| 3          | A7           |
| 4          | A6           |
| 5          | A5           |
| 6          | A4           |

A switch that is **ON** (closed) matches a **0** on that address line. A switch that is **OFF**
(open) matches a **1**.

| Base address | SW2 1 2 3 4 5 6           |
|--------------|---------------------------|
| `$220`       | OFF ON  ON  ON  OFF ON    |
| `$280`       | OFF ON  OFF ON  ON  ON    |
| `$2A0`       | OFF ON  OFF ON  OFF ON    |
| `$300`       | OFF OFF ON  ON  ON  ON    |
| `$310`       | OFF OFF ON  ON  ON  OFF   |
| `$330`       | OFF OFF ON  ON  OFF OFF   |

Pick a block that nothing else in the system uses. Address lines A10-A15 aren't decoded, so the
card also answers at every multiple of `$400` above its base. Most ISA hosts only use the first
`$400` addresses, so this rarely matters.

**All port addresses in the rest of this document are offsets from the base.** For example, with
the base at `$300`, offset 3 is I/O port `$303`.

## 3. I/O map

Only address lines A0 and A1 reach the 8255. A2 and A3 aren't decoded, so the four registers repeat
four times in the 16 byte block.

| Offset | Also at         | 8255 register | Connected to                                  |
|--------|-----------------|---------------|-----------------------------------------------|
| 0      | 4, 8, `$C`      | Port A        | Nothing - free                                |
| 1      | 5, 9, `$D`      | Port B        | PSG data/address bus DA7-DA0                  |
| 2      | 6, `$A`, `$E`   | Port C        | Bits 2-4: PSG control lines (see below)       |
| 3      | 7, `$B`, `$F`   | Control       | 8255 mode word and port C bit set/reset       |

Use offsets 0-3. The mirrors may be given other uses in a later revision.

### 3.1 Port C bits

| Bit | PSG pin | Signal |
|-----|---------|--------|
| 0   | -       | Not connected |
| 1   | -       | Not connected |
| 2   | 27      | BDIR   |
| 3   | 29      | BC1    |
| 4   | 28      | BC2    |
| 5   | -       | Not connected |
| 6   | -       | Not connected |
| 7   | -       | Not connected |

## 4. The 8255

The 8255 is always used in **mode 0** (simple input/output). Only two mode words are needed:

| Mode word | Port A | Port B     | Port C | Use                                |
|-----------|--------|------------|--------|------------------------------------|
| `$80`     | output | **output** | output | Normal: writing PSG registers      |
| `$82`     | output | **input**  | output | Reading a PSG register             |

Write the mode word to offset 3.

Port A isn't connected to anything on this board. Leave it as an output.

### 4.1 Things to know about the 8255

* **Writing a mode word clears every output latch to 0**, including port C. This makes all three
  PSG control lines low, which the PSG treats as "inactive", so a mode change never sends a stray
  command to the PSG. Write the port C idle value ([section 5.1](#51-psg-bus-commands)) again
  after every mode word.
* **After reset all three 8255 ports are inputs.** Until software writes a mode word, the PSG
  control lines float. Write the mode word before anything else ([section 7](#7-power-on-and-reset)).
* **Reading a port that is set as an output returns the output latch**, not the state of the PSG.
* **Port C bit set/reset.** Writing `0000 nnn s` (binary) to offset 3 sets (`s` = 1) or clears
  (`s` = 0) port C bit `nnn` without touching the other bits. For example `$05` sets bit 2 (BDIR)
  and `$04` clears it. This works, but writing the whole of port C at once, as this document does,
  takes the same number of bus cycles and changes the control lines together.

## 5. Talking to the PSG

### 5.1 PSG bus commands

BDIR, BC1 and BC2 select what the PSG does with its data bus. This card always holds BC2 high
except straight after an 8255 mode word.

| Command            | BDIR | BC1 | BC2 | Port C value |
|--------------------|------|-----|-----|--------------|
| Inactive (idle)    | 0    | 0   | 1   | `$10`        |
| Read register      | 0    | 1   | 1   | `$18`        |
| Write register     | 1    | 0   | 1   | `$14`        |
| Latch address      | 1    | 1   | 1   | `$1C`        |
| Inactive (after a mode word) | 0 | 0 | 0 | `$00`     |

**Never write `$08` to port C** (BC1 high with BC2 low). The PSG reads that as "latch address" too,
and would latch whatever is on port B.

**Never write `$18` (read) while port B is an output.** The PSG and the 8255 would both drive the
data bus.

### 5.2 Writing a PSG register

Port B must be an output (mode word `$80`) and port C at idle (`$10`).

| Step | Write to | Value          | What happens                         |
|------|----------|----------------|--------------------------------------|
| 1    | offset 1 | register 0-15  | Register number onto the PSG bus     |
| 2    | offset 2 | `$1C`          | Latch address                        |
| 3    | offset 2 | `$10`          | Idle                                 |
| 4    | offset 1 | data           | Data onto the PSG bus                |
| 5    | offset 2 | `$14`          | Write register                       |
| 6    | offset 2 | `$10`          | Idle                                 |

The PSG keeps the latched register number. To write the same register again, for example to change
a volume repeatedly, you can skip steps 1-3.

### 5.3 Reading a PSG register

| Step | Write to / read from | Value         | What happens                              |
|------|----------------------|---------------|-------------------------------------------|
| 1    | write offset 1       | register 0-15 | Register number onto the PSG bus          |
| 2    | write offset 2       | `$1C`         | Latch address                             |
| 3    | write offset 2       | `$10`         | Idle                                      |
| 4    | write offset 3       | `$82`         | Port B becomes an input; port C goes to `$00` |
| 5    | write offset 2       | `$18`         | Read register: PSG drives its data bus    |
| 6    | **read** offset 1    | -             | The register value                        |
| 7    | write offset 2       | `$10`         | Idle: PSG releases its data bus           |
| 8    | write offset 3       | `$80`         | Port B back to output; port C goes to `$00` |
| 9    | write offset 2       | `$10`         | Idle                                      |

Every PSG register can be read back. Reading registers 0-13 returns the value last written, except
that on the AY-3-8910 unused bits read as 0 ([section 6.2](#62-register-summary)). Reading registers 14 and 15
returns the joystick inputs ([section 8](#8-joysticks)).

### 5.4 Register numbers above 15

The PSG answers only to register numbers `$00`-`$0F`. Its chip-select pins are wired for that
range, and the high four bits of the number written in step 1 must be 0. Latching any other number
deselects the PSG: later writes are ignored and reads return nothing useful (the data bus floats).

## 6. The sound chip

### 6.1 Clock

The PSG's clock pin is wired straight to the ISA **CLK** line (pin B20), the bus clock. It isn't
divided on the card. All pitches and envelope times depend on it.

| Host bus clock | Typical host   |
|----------------|----------------|
| 4.77 MHz       | PC and XT      |
| 6 or 8 MHz     | AT and clones  |

Check your own system. Define the clock once in your code (`PSG_CLOCK` in
[section 11](#11-programming-examples)) and calculate periods from it, so the same program plays in
tune on any host.

The AY-3-8910 is rated for clocks up to 2 MHz. Most ISA bus clocks are faster than that. On a YM2149
pin 26 (SEL) is left open, which keeps its internal clock divider off, so it also runs at the full
bus clock. See [section 10](#10-known-limitations-and-quirks).

### 6.2 Register summary

| Reg   | Name                 | Bits used | Contents                                           |
|-------|----------------------|-----------|----------------------------------------------------|
| `$00` | Channel A tone, fine | 7-0       | Tone period, low 8 bits                            |
| `$01` | Channel A tone, coarse | 3-0     | Tone period, high 4 bits                           |
| `$02` | Channel B tone, fine | 7-0       |                                                    |
| `$03` | Channel B tone, coarse | 3-0     |                                                    |
| `$04` | Channel C tone, fine | 7-0       |                                                    |
| `$05` | Channel C tone, coarse | 3-0     |                                                    |
| `$06` | Noise period         | 4-0       | 1-31                                               |
| `$07` | Mixer and I/O enable | 7-0       | [section 6.4](#64-mixer-register-07)               |
| `$08` | Channel A amplitude  | 4-0       | [section 6.5](#65-amplitude-registers-08-0a)       |
| `$09` | Channel B amplitude  | 4-0       |                                                    |
| `$0A` | Channel C amplitude  | 4-0       |                                                    |
| `$0B` | Envelope period, fine | 7-0      | Envelope period, low 8 bits                        |
| `$0C` | Envelope period, coarse | 7-0    | Envelope period, high 8 bits                       |
| `$0D` | Envelope shape       | 3-0       | [section 6.7](#67-envelope-shape-register-0d)      |
| `$0E` | I/O port A           | 7-0       | Joystick 1 ([section 8](#8-joysticks))             |
| `$0F` | I/O port B           | 7-0       | Joystick 2                                         |

### 6.3 Tone and noise periods

Each tone channel counts down a 12-bit period (1-4095):

```
tone frequency  = PSG_CLOCK / (16 x period)
period          = PSG_CLOCK / (16 x frequency)
```

The noise generator uses a 5-bit period (1-31) with the same formula. It is a single source shared
by all three channels.

A period of 0 behaves like 1.

| Bus clock  | Period for A4 (440 Hz) | Lowest tone (period 4095) |
|------------|------------------------|---------------------------|
| 1.79 MHz   | 254                    | 27.3 Hz                   |
| 2 MHz      | 284                    | 30.5 Hz                   |
| 4.77 MHz   | 678                    | 72.8 Hz                   |
| 6 MHz      | 852                    | 91.6 Hz                   |
| 8 MHz      | 1136                   | 122.1 Hz                  |

At ISA bus speeds the lowest notes are out of reach: at 8 MHz nothing below about B2 can be played.
High notes, on the other hand, are tuned more accurately than on a slower clock.

### 6.4 Mixer (register `$07`)

The bits are **active low**: 0 turns the source on.

| Bit | Meaning when 0                 |
|-----|--------------------------------|
| 0   | Tone on channel A              |
| 1   | Tone on channel B              |
| 2   | Tone on channel C              |
| 3   | Noise on channel A             |
| 4   | Noise on channel B             |
| 5   | Noise on channel C             |
| 6   | I/O port A is an **input**     |
| 7   | I/O port B is an **input**     |

**Always keep bits 6 and 7 at 0.** The PSG's I/O ports are wired to the joystick connectors, which
are inputs. Setting bit 6 or 7 makes the PSG drive those pins.

Common values:

| Value | Effect                                          |
|-------|-------------------------------------------------|
| `$38` | Tone on A, B and C; noise off                   |
| `$3F` | Everything off                                  |

Build other values from the table: start with `$3F` and clear the bit for each source you want.
For example, tone on A and noise on C is `$3F` with bits 0 and 5 cleared, which is `$1E`.

### 6.5 Amplitude (registers `$08`-`$0A`)

| Bits | Meaning                                               |
|------|-------------------------------------------------------|
| 3-0  | Fixed level, 0 (silent) to 15 (loudest)               |
| 4    | 1 = follow the envelope generator; bits 3-0 ignored   |
| 7-5  | Unused                                                |

The levels are logarithmic, about 3 dB per step.

### 6.6 Envelope

The envelope generator is shared by every channel that has bit 4 set in its amplitude register.
Its 16-bit period (registers `$0B` and `$0C`, 1-65535) sets how long one ramp takes:

```
one ramp (16 steps) = 256 x period / PSG_CLOCK   seconds
```

At 4.77 MHz the longest ramp (period 65535) is about 3.5 seconds; at 8 MHz it is about 2.1 seconds.

### 6.7 Envelope shape (register `$0D`)

| Bit | Name      | Meaning                                                 |
|-----|-----------|---------------------------------------------------------|
| 0   | Hold      | Stop after the first ramp                               |
| 1   | Alternate | Reverse direction after each ramp                       |
| 2   | Attack    | 1 = first ramp goes up, 0 = first ramp goes down        |
| 3   | Continue  | 0 = one ramp, then silence (bits 0 and 1 ignored)       |

| Value         | Shape                                     |
|---------------|-------------------------------------------|
| `$00`-`$03`   | `\___` decay, then silent                 |
| `$04`-`$07`   | `/___` attack, then silent                |
| `$08`         | `\\\\` repeating decay (sawtooth)         |
| `$09`         | `\___` decay, then silent                 |
| `$0A`         | `\/\/` repeating decay-attack (triangle)  |
| `$0B`         | `\¯¯¯` decay, then hold at full level     |
| `$0C`         | `////` repeating attack (sawtooth)        |
| `$0D`         | `/¯¯¯` attack, then hold at full level    |
| `$0E`         | `/\/\` repeating attack-decay (triangle)  |
| `$0F`         | `/___` attack, then silent                |

**Writing register `$0D` restarts the envelope**, even if the value hasn't changed. Write it once
per note to retrigger a note's envelope. Don't rewrite it while a repeating shape plays, or the
shape starts over.

A repeating envelope with a short period can be used as a waveform in its own right: with shape
`$08` or `$0C` the pitch is `PSG_CLOCK / (256 x period)`.

### 6.8 Differences in the YM2149

The YM2149 is register compatible. Its envelope has 32 steps instead of 16, so ramps are smoother,
and its fixed levels are slightly different. Software written for one plays correctly on the other.

## 7. Power-on and reset

The ISA RESET line resets both the 8255 and the PSG.

| Part          | State after reset                                                   |
|---------------|---------------------------------------------------------------------|
| 8255          | All ports inputs. PSG control lines float until a mode word is written |
| PSG registers | All 0: every amplitude 0, so the card is **silent**                 |
| PSG mixer     | `$00`: all tones and noise on (silent because the amplitudes are 0), I/O ports inputs |

Initialize in this order:

1. Write mode word `$80` to offset 3.
2. Write `$10` (idle) to offset 2.
3. Write all PSG registers `$00`-`$0D` with known values. Write the mixer last, with bits 6 and 7
   at 0.

There is no software reset for the PSG. To silence it, set the three amplitude registers to 0, or
set the mixer to `$3F` and the amplitudes to 0.

## 8. Joysticks

The two DB9 connectors take Atari-style digital joysticks. Joystick 1 is on PSG I/O port A
(register `$0E`) and joystick 2 on PSG I/O port B (register `$0F`). Each line has a 4.7 kΩ pull-up,
so **a pressed switch reads 0**.

| Bit | Joystick 1 (reg `$0E`) | Joystick 2 (reg `$0F`) | DB9 pin |
|-----|------------------------|------------------------|---------|
| 0   | Up                     | Up                     | 1       |
| 1   | Down                   | Down                   | 2       |
| 2   | Left                   | Left                   | 3       |
| 3   | Right                  | Right                  | 4       |
| 4   | Fire A                 | Fire A                 | 6       |
| 5   | Fire B                 | Fire B                 | 9       |
| 6   | Not connected (reads 1) | Not connected (reads 1) | -    |
| 7   | Not connected (reads 1) | Not connected (reads 1) | -    |

| DB9 pin | Signal |
|---------|--------|
| 5       | Not connected (no paddles) |
| 7       | +5 V   |
| 8       | Ground |

Read the joysticks with the register read sequence in [section 5.3](#53-reading-a-psg-register).
To get a value where 1 means pressed, invert it and keep the low six bits: `(~value) & 0x3F`.

The mixer's bits 6 and 7 must be 0 for the ports to be inputs ([section 6.4](#64-mixer-register-07)).

Reading the joysticks doesn't disturb the sound that is playing. The only lasting effect is that
the PSG's latched register number changes to `$0E` or `$0F`.

## 9. Audio output

The stereo output is a 3.5 mm jack (J8). The three channels are mixed like this:

| Channel | Jack                    |
|---------|-------------------------|
| A       | Right (ring)            |
| B       | Both sides (centre)     |
| C       | Left (tip)              |

Each channel goes through a 10 kΩ resistor, so B is at about the same level as A and C on each
side. Use channel B for sounds that should be centred, such as a melody, and A and C for sounds
that should come from one side.

### 9.1 Jumpers and trimmers

| Part | Purpose |
|------|---------|
| P2 pins 1-2 | Ties channel C to channel B |
| P2 pins 3-4 | Ties channel A to channel B |
| RV1  | Right output level |
| RV2  | Left output level  |

With no jumpers on P2 the output is stereo as in the table above. With both jumpers on, all three
channels are joined and both sides carry the same mono mix. The jumpers can't be read by software.

## 10. Known limitations and quirks

* **The PSG is clocked from the bus clock.** Pitch changes with the host, and the clock is above
  the AY-3-8910's 2 MHz rating on most ISA systems ([section 6.1](#61-clock)).
* **The IRQ jumper block J2 has no interrupt source** in this revision. The card never raises an
  interrupt. Leave J2 unjumpered.
* **AEN isn't decoded.** The card doesn't ignore DMA cycles, so a DMA transfer to an I/O address
  that falls in the card's block would also reach the 8255. Choose a base address that no DMA
  device uses.
* **A2 and A3 aren't decoded.** The four 8255 registers repeat through the 16 byte block
  ([section 3](#3-io-map)).
* **8255 port A and port C bits 0, 1 and 5-7 aren't connected.**
* **Register numbers above `$0F` deselect the PSG** ([section 5.4](#54-register-numbers-above-15)).

## 11. Programming examples

These examples use C with `outp()` and `inp()`, as in Turbo C, Borland C or Open Watcom on an x86
host. Adapt the I/O calls and the base address to your system.

```c
#include <conio.h>              /* outp(), inp() */

#define SND_BASE    0x300       /* set to match SW2 */
#define PPI_A       (SND_BASE + 0)
#define PPI_B       (SND_BASE + 1)
#define PPI_C       (SND_BASE + 2)
#define PPI_CTRL    (SND_BASE + 3)

#define PPI_WRITE   0x80        /* mode 0, port B output */
#define PPI_READ    0x82        /* mode 0, port B input  */

#define PSG_IDLE    0x10        /* BC2                  */
#define PSG_RD      0x18        /* BC2 + BC1            */
#define PSG_WR      0x14        /* BC2 + BDIR           */
#define PSG_ADDR    0x1C        /* BC2 + BC1 + BDIR     */

#define PSG_CLOCK   4772727UL   /* ISA CLK in Hz - set to match your host */
```

### 11.1 Low-level access

```c
static void psg_latch(unsigned char reg)
{
    outp(PPI_B, reg);
    outp(PPI_C, PSG_ADDR);
    outp(PPI_C, PSG_IDLE);
}

void psg_write(unsigned char reg, unsigned char value)
{
    psg_latch(reg);
    outp(PPI_B, value);
    outp(PPI_C, PSG_WR);
    outp(PPI_C, PSG_IDLE);
}

unsigned char psg_read(unsigned char reg)
{
    unsigned char value;

    psg_latch(reg);
    outp(PPI_CTRL, PPI_READ);   /* port B input, port C = $00 */
    outp(PPI_C, PSG_RD);
    value = inp(PPI_B);
    outp(PPI_C, PSG_IDLE);
    outp(PPI_CTRL, PPI_WRITE);  /* port B output, port C = $00 */
    outp(PPI_C, PSG_IDLE);
    return value;
}
```

### 11.2 Initialization

```c
void psg_init(void)
{
    unsigned char r;

    outp(PPI_CTRL, PPI_WRITE);
    outp(PPI_C, PSG_IDLE);

    for (r = 0x00; r <= 0x0D; r++)
        psg_write(r, 0);

    psg_write(0x07, 0x3F);      /* all sources off, I/O ports inputs */
}
```

### 11.3 Playing a tone

```c
void psg_tone(unsigned char channel, unsigned int hz, unsigned char volume)
{
    unsigned long period = PSG_CLOCK / (16UL * hz);
    unsigned char mixer;

    if (period > 4095) period = 4095;
    if (period < 1)    period = 1;

    psg_write(channel * 2,     (unsigned char)(period & 0xFF));
    psg_write(channel * 2 + 1, (unsigned char)(period >> 8));
    psg_write(0x08 + channel,  volume & 0x0F);

    mixer = psg_read(0x07);
    mixer &= ~(1 << channel);   /* tone on                      */
    mixer &= 0x3F;              /* keep the I/O ports as inputs */
    psg_write(0x07, mixer);
}

void psg_off(unsigned char channel)
{
    psg_write(0x08 + channel, 0);
}

/* Example: A4 on channel B (centre), full volume */
/* psg_tone(1, 440, 15); */
```

### 11.4 A note with an envelope

The envelope shapes the volume of the note, so a single write plays a plucked or struck sound.

```c
void psg_pluck(unsigned char channel, unsigned int hz, unsigned int ms)
{
    unsigned long period = PSG_CLOCK / (16UL * hz);
    unsigned long env    = (PSG_CLOCK / 1000UL) * ms / 256UL;   /* one decay of `ms` */

    if (env > 65535UL) env = 65535UL;
    if (env < 1)       env = 1;

    psg_write(channel * 2,     (unsigned char)(period & 0xFF));
    psg_write(channel * 2 + 1, (unsigned char)(period >> 8));
    psg_write(0x0B, (unsigned char)(env & 0xFF));
    psg_write(0x0C, (unsigned char)(env >> 8));
    psg_write(0x08 + channel, 0x10);    /* follow the envelope   */
    psg_write(0x0D, 0x09);              /* decay once; restarts it */
}
```

Set the mixer as in [11.3](#113-playing-a-tone) before the first note.

### 11.5 Noise: an explosion

```c
void psg_explosion(void)
{
    psg_write(0x06, 31);                /* lowest noise pitch       */
    psg_write(0x07, 0x07);              /* noise on A, B, C; no tone */
    psg_write(0x08, 0x10);
    psg_write(0x09, 0x10);
    psg_write(0x0A, 0x10);
    psg_write(0x0B, 0x00);
    psg_write(0x0C, 0x40);              /* period $4000: about 0.9 s at 4.77 MHz */
    psg_write(0x0D, 0x00);              /* decay once */
}
```

### 11.6 Reading the joysticks

```c
#define JOY_UP     0x01
#define JOY_DOWN   0x02
#define JOY_LEFT   0x04
#define JOY_RIGHT  0x08
#define JOY_FIRE_A 0x10
#define JOY_FIRE_B 0x20

/* Returns the pressed buttons as 1 bits. stick is 0 or 1. */
unsigned char joy_read(unsigned char stick)
{
    return (unsigned char)(~psg_read(0x0E + stick) & 0x3F);
}

/* Example
   unsigned char j = joy_read(0);
   if (j & JOY_LEFT)   x--;
   if (j & JOY_FIRE_A) fire();
*/
```

### 11.7 A simple melody

The PSG has no timer of its own, so the host times each note. `delay()` is the Turbo C / Open
Watcom millisecond delay; use your system's equivalent.

```c
#include <dos.h>                /* delay() */

static const unsigned int tune[][2] = {     /* { Hz, ms }, Hz 0 = rest */
    { 262, 250 }, { 294, 250 }, { 330, 250 }, { 349, 250 },
    { 392, 500 }, {   0, 100 }, { 392, 500 }, {   0,   0 }
};

void play_tune(void)
{
    unsigned i;

    psg_init();
    for (i = 0; tune[i][1] != 0; i++) {
        if (tune[i][0])
            psg_tone(1, tune[i][0], 12);
        else
            psg_off(1);
        delay(tune[i][1]);
    }
    psg_off(1);
}
```

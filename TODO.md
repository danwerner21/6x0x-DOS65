# DOS/65 OS, Firmware and Utilities — TODO

From a source review of the OS (`dos65_os`), the utilities (`dos65_utilities`) and the five firmware folders, done in December 2026. The review read the code only; nothing was assembled or run on hardware. Re-check that a problem is still there before fixing it.

Each item stands alone. None of the fixes assumes that any other item has been done, or done a particular way. When two items touch the same code, both say so.

**Priorities**

- **P1**: loses data or stops the system booting.
- **P2**: a real bug, but rarer or less harmful.
- **P3**: speed.
- **P4**: missing features.
- **P5**: maintainability.

**Space constraints that apply to any OS change**

- The CCM is 2,042 bytes. COPY, FORMAT, SEDIT and S19 assume it is at most 2,048 bytes (`CCMLNG`), so it can grow by only 6 bytes before those utilities can overwrite it. Item P2-9 covers this.
- On the Duodyne 65816, the OS must end before `$F200`, and only about 14 bytes are free. Item P2-8 covers the 100-byte pad in the PEM.

Check both limits before adding code to the CCM or PEM.

---

## P1 — Data loss and boot failures

### P1-1. 6x0x: unimplemented FARCALLs jump to `$0000`
- **Platform:** 6x0x
- **Background:**
  - The shared SIM cold boot calls FARCALL #23 (video init) and #36 (multi-I/O init) on every platform ([simrbc.asm](dos65_os/simrbc.asm) `boot:`). The printer path uses #34.
  - In [6x0x_firmware/bios_dispatch.asm](6x0x_firmware/bios_dispatch.asm), functions 14–39 and 53–59 are `.WORD 0000`, so these calls do `JMP ($0000)` and run zero page.
  - These calls were added with "add lpt support" (2025-12-28) and "video support" (2026-02-01). DOS/65 on 6x0x has probably not booted since. Ctrl-P and PEM function 5 (printer) will crash too.
  - The other four platforms fill unused slots with `drv_noop`.
- **Fixes:**
  - Point every unused slot at an `RTS` stub that returns a "not supported" value, such as `A=$FF` (`drv_noop` returns A unchanged).
  - Optionally, have the SIM skip optional inits per platform with `.IFDEF`s.

### P1-2. Duodyne: drives A:, B: and C: share one allocation map
- **Platforms:** Duodyne 65816 (`DUODYNE`) and Duodyne 6502 (`DUODYNE02`)
- **Background:**
  - In [simrbc.asm](dos65_os/simrbc.asm), `dcba`, `dcbb` and `dcbc` all point at `almpc`. Logging in one drive rebuilds the map the others are using, so a later write can take blocks that belong to existing files on another drive.
  - `dftdskcfg` also gives A: and D: the same IDE slice (`$30,$02`), so one slice has two drive letters with two separate maps. Writing through both corrupts that slice.
  - The comments on those entries ("MD RAM", "MD ROM") were copied from Nhyodyne.
- **Fixes:**
  - Give each DCB its own map (`almpa`…`almph`).
  - Give D: its own slice (or leave it unassigned).
  - Correct the comments.

### P1-3. Nhyodyne and Duodyne 6502: writes can go to the IDE slave
- **Platforms:** Nhyodyne, Duodyne 6502
- **Background:**
  - After a cache miss, `IDE_READ_SECTOR` does `LDA sekdsk` / `STA currentDrive` ([nhyodyne doside.asm](nhyodyne_firmware/doside.asm) ~line 343; the same in [duodyne02 doside.asm](duodyne02_firmware/doside.asm)).
  - `IDE_SETUP_LBA` then uses bit 0 of `currentDrive` to choose master or slave. The SIM sets `currentDrive` to the device unit before each call, but the next call can arrive with the drive index stored there instead.
  - The SIM always reads a sector before writing it. When that read misses the cache, the write goes to the slave if the drive index is odd.
    - **Nhyodyne:** the miss always happens for F: and H:.
    - **Duodyne 6502:** it can happen for B:, D:, F: and H:.
  - With no slave the write fails with BAD SECTOR; with a slave, the slave's data is silently corrupted.
- **Fixes:**
  - Never store the drive index in `currentDrive`.
  - Keep a separate cache-key byte (as the Duodyne 65816 copy does with `CacUnit`), and set it to the unit or to the drive index, not to `currentDrive`.
  - Have `IDE_SETUP_LBA` take the unit from `DSKUNIT`, or from the SIM's device byte.

### P1-4. Driver read caches serve another device's data
- **Platforms:** 6502PC and 6x0x (a related latent problem on Duodyne 65816)
- **Background:**
  - All drivers share `hstbuf` at `$0400`. Several keep a one-sector "already in the buffer" cache keyed only on cylinder/head/sector.
  - **6502PC:** the IDE cache ([bios_ide.asm](6502PC_firmware/bios_ide.asm) `IDE_READ_SECTOR`) is never invalidated by the CH375 USB driver ([bios_ch375.asm](6502PC_firmware/bios_ch375.asm)). Reading A:, then C:, then A: again in the same host sector returns C:'s data. COPY of a large file from A: to C: will typically corrupt records where its buffer refills.
  - **6x0x:** the SD cache check ([bios_ppp_hd.asm](6x0x_firmware/bios_ppp_hd.asm) `PPP_READ_SECTOR`) has no device or unit in its key. The IDE driver updates the same keys, and A: (SD) and B: (IDE) have identical geometry, so an SD read can return B:'s sector.
  - **Duodyne 65816:** `CMP CacUnit` has no branch after it ([duodyne doside.asm](duodyne_firmware/doside.asm) ~line 277), so the unit is ignored. That's harmless while only IDE unit 0 is used.
- **Fixes:** either of these.
  - **Minimal:** add the device type and unit to every driver's cache key, and invalidate every other driver's cache whenever one driver loads `hstbuf`. A shared "owner" byte set by each driver after a read works for this.
  - **Better:** remove the caches from the drivers and keep one cache in the SIM, keyed on drive + track + sector (see P3-1, which can be done on its own).

### P1-5. PEM does not range-check block numbers (lockups and corruption on bad disks)
- **Platform:** all
- **Background:**
  - At login, every directory entry whose first byte isn't `$E5` is passed to `mapdir`, which calls `setblk`/`blkmsk` ([pemrbc.asm](dos65_os/pemrbc.asm)). Nothing checks that a block number is within `maxblk`.
  - A bad block number (anything up to 65535) sets or clears one bit up to 8 KB past the start of the allocation map. Depending on the build, that lands on:

    | Build | Map for A: starts at | Area reachable | What lives there |
    |---|---|---|---|
    | 6x0x | `$D10C` | to `$F10B` | I/O at `$E000-$EFFF`, including the MMU registers at `$EA00-$EA30` |
    | 6502PC | `$CFF1` | to `$EFF0` | I/O at `$EF00`, including the MMU at `$EFE0-$EFE2` |
    | Nhyodyne | `$E90C` | wraps to `$0000-$090B` | zero page, the stack, the `$0200` pager, the `$0300` I/O |

  - Other drives' maps sit just after A:'s, so a bad directory on one drive can lead to files being overwritten on another.
  - This is the likely cause of the long-standing "a corrupted drive locks up the system" problem.
  - The same unchecked numbers flow into `getblk` for reads and writes; see P1-6.
- **Fixes:**
  - In `blkmsk` (or at the top of `mapdir`, `setblk` and `clrblk`), compare the block number with `maxblk`. If it's out of range, skip it, and preferably mark the drive read-only with `setron` and print an error.
  - This is a handful of bytes, but PEM space is tight on Duodyne 65816.

### P1-6. A bad block number in an FCB reads or writes far outside the slice
- **Platform:** all
- **Background:**
  - `getblk` takes block numbers from the FCB (copied from the directory) without checking them.
  - `calrcn` and `sttrsc` then compute a track past the end of the slice. Reads return another slice's data. Rewriting an existing block (writing to a file opened from the start) writes into another slice.
  - `sttrsc` also loops once per track, so block ~60000 takes about 30,000 iterations per record. That is seconds per record, which looks like a hang.
- **Fix:** in `getblk`, if the block number is greater than `maxblk`, return an error (as `xread`/`xwrite` already do for unwritten data) instead of calculating a sector.

### P1-7. XMR corrupts XMODEM-1K transfers and can create duplicate files
- **Platform:** all
- **Background:**
  - In [xmr.c](dos65_utilities/xmr.c), a 1,024-byte block sets the DMA address once (`xbuff+3`) and then writes eight records from that same address. Every 1K block is saved as its first 128 bytes repeated eight times.
  - The file is created with PEM function 22 without deleting an existing one first, which leaves two directory entries with the same name.
  - The results of the create and write calls are never checked.
- **Fixes:**
  - Advance the DMA address by 128 before each of the eight writes (use a loop).
  - Call function 19 (delete) before function 22.
  - Check the return values and abort with a message if the disk or directory is full.

### P1-8. WRITEOS uses the pre-2023 memory map
- **Platform:** all (it ships in `bin/common`)
- **Background:**
  - [writeos.asm](dos65_utilities/writeos.asm) uses the memory map from before April–June 2023: `sektrk=$050C`, `debcyll=$0510`, and a buffer at `$0200`. The current map has these at `$060C`, `$0610` and `hstbuf=$0400`.
  - It sets sector numbers the drivers never read and fills a buffer they never write from, so the drivers write stale `hstbuf` contents to whatever sector was last addressed.
  - On Nhyodyne it also overwrites the pager code at `$0200`.
- **Fixes:**
  - Remove it from `bin/common` now.
  - Before using it again: include `dos65_os/dosdefn.asm` instead of hard-coded addresses, use `hstbuf`, and ask for confirmation before writing.

### P1-9. No protection when a floppy is changed
- **Platforms:** 6x0x, Nhyodyne, Duodyne 6502 (floppy users)
- **Background:**
  - Directory checksums are disabled: `chksop` starts with an `rts`, and its calls are commented out ([pemrbc.asm](dos65_os/pemrbc.asm)). No driver detects a media change.
  - Swapping a disk at the prompt without a warm boot (Ctrl-C) means the next write uses the old disk's allocation map.
- **Fixes:** choose one or more.
  - Re-enable `chksop` for removable drives only. Each drive needs its own checksum area: today there is one shared 128-byte `ckmp`, and `chkflg` is set inconsistently.
  - Use the floppy controller's disk-change line, where the hardware has one.
  - At minimum, document "press Ctrl-C after changing disks".

---

## P2 — Other bugs

### P2-1. SIM write ignores errors from its pre-read
- **Platform:** all
- **Background:** `write` in [simrbc.asm](dos65_os/simrbc.asm) reads the 512-byte sector, merges 128 bytes, then writes. It never checks the read result, so a failed read writes garbage over the other three records in that sector.
- **Fix:** after the pre-read, `BNE` to an error return with A≠0, so the PEM reports BAD SECTOR without writing.

### P2-2. Warm boot loses the current drive
- **Platform:** all
- **Background:**
  - `wboot` ends with `LDA #DEFDRV` / `JMP ccm`. The CCM then resets the disk system and selects A:.
  - Programs that exit with `RTS` keep the drive. Programs that exit through `$0100` don't, and that includes everything built with the C `crt0.s` (`JMP BOOT`).
  - `dfldsk` still holds the right drive, because the CCM isn't reloaded.
  - Simply selecting `dfldsk` on entry is unsafe. `trns` sets `dfldsk` before the select is known to have worked, so a bad or unreadable drive would produce an endless error → warm boot → error loop.
- **Fix:**
  - Keep a separate "last good drive" byte, written at `mrecmd` right after `intdsk` (when the drive is known to be working).
  - On CCM entry: read it, set it to 0, then select the saved value.
  - If that select fails, the next warm boot falls back to A:.
  - This costs about 12 bytes of CCM space.

### P2-3. Warm boot always re-reads A:, and loops if A: is unreadable
- **Platform:** all
- **Background:**
  - PEM function 13 (`xintds`) runs straight into `mapdrv` with drive A:, so every warm boot reads A:'s whole directory.
  - If A: can't be read, BAD SECTOR → any key → warm boot → the same error. Return ("ignore") carries on mapping a garbage directory instead.
  - There is no path back to a prompt to switch drives.
- **Fixes:**
  - Make function 13 clear the logged-in drives and set the current drive to A: without logging it in. The CCM's own select then logs in whichever drive it picks.
  - Alternatively, if logging in A: fails during a warm boot, leave A: logged out and still show a prompt.

### P2-4. Directory entries from other systems are mapped as files
- **Platform:** all (slices shared with RomWBW CP/M)
- **Background:**
  - Login skips only `$E5` entries. CP/M 3 and ZSDOS date-stamp entries (`$21`) and disk labels (`$20`) are treated as files, and their date bytes are used as block numbers, which hits P1-5.
  - Files in CP/M user areas 1–15 are mapped (good) but invisible to DOS/65.
- **Fix:** at login (`fillpe`), skip entries whose first byte is greater than `$1F`.

### P2-5. A record count over 128 reads past the end of the FCB
- **Platform:** all
- **Background:**
  - `opnfle` copies the record count from the directory as-is.
  - If it's over 128, `xread` reads past record 127, and `getblk` indexes up to byte 39 of a 33-byte FCB. Its block numbers then come from whatever follows the FCB (the default buffer when the default FCB is used).
  - `xwrite` is protected by its `nxtrec < 128` check.
- **Fix:** in `opnfle`, cap byte 15 at 128. Alternatively, `xread` can treat `nxtrec >= 128` as "extend or EOF" whatever the record count says.

### P2-6. CCM re-runs leftover arguments after a warm boot
- **Platform:** all
- **Background:**
  - `ccm:` checks `cnslng` (`BNE mrecmd`) so that a command can be pre-loaded, but nothing clears it.
  - After `PROG A B C` exits through `$0100`, the CCM continues parsing from `cnbfpt` and tries to run `C`.
- **Fix:** clear `cnslng` once a command has been dispatched (for example at `godoit`), or in the warm-boot path. Keep the ability to pre-load a command at cold boot if you want it.

### P2-7. CCM `LOAD` can overwrite the OS
- **Platform:** all
- **Background:** loading transients stops at `ccmvc`, the start of the CCM, but `load` ([ccm215.asm](dos65_os/ccm215.asm)) has no limit, so `LOAD` of a large file, or to a high address, overwrites the CCM and PEM.
- **Fix:** use the same `ccmvc` comparison as `trns` after each `adjdb`, and report LOAD ERROR.

### P2-8. Duodyne 65816: unexplained overwrite at `$1D:DFD6`, hidden by a pad
- **Platform:** Duodyne 65816
- **Background:**
  - [duodyne_firmware/ERRORS.TXT](duodyne_firmware/ERRORS.TXT) records writes to `$1D:DFD6-DFDF` and `$DFF3-DFFA`.
  - `.RES 100` under `.IFDEF DUODYNE` in [pemrbc.asm](dos65_os/pemrbc.asm) sits exactly over those addresses (`$DFCC-$E02F`). It moves code out of the way instead of fixing the cause.
  - It also uses most of the free OS space; the OS must end before `$F200`.
- **Fix:**
  - Find what writes there. Suspects: a driver using absolute addressing while the data bank register is `$1D`, the ROM, or the loader.
  - Fill the pad with a known pattern and catch the write, then remove the pad.

### P2-9. Utilities assume the CCM is at most 2,048 bytes
- **Platform:** all
- **Background:**
  - COPY, FORMAT, SEDIT and S19 work out their buffer end as `PEM - CCMLNG` (2048) so they can return to the CCM with `RTS`.
  - The 6502 builds' CCM is 2,042 bytes, so any growth over 6 bytes lets those utilities overwrite it.
  - The Duodyne 65816 CCM is already 2,053 bytes, so COPY's buffer can reach the first bytes of the OS image (`$D000-$D004`) there.
- **Fixes:**
  - Publish the CCM start address: either a new PEM function, or a fixed vector such as the existing `ccmvc`, at a documented address.
  - Have the utilities use it instead of `CCMLNG`.
  - Alternatively, have them treat memory from their buffer up to the PEM as unsafe, and always exit through a warm boot.

### P2-10. Drive letters above H: silently become A:–H:
- **Platform:** all
- **Background:**
  - `autodr` uses `AND #%00000111` ([pemrbc.asm](dos65_os/pemrbc.asm)), so an FCB naming drive 9+ (I: and up) quietly selects A: or later.
  - The CCM's parser accepts any character before a colon (`AND #$0F`), so `P:` means "current drive" and `Q:` means A:.
- **Fixes:**
  - In `autodr`, reject drive codes greater than 8, using the same error as `drserr`.
  - In `prslin`, accept only A–H (or A–P if more drives are ever supported) and report an error otherwise.

### P2-11. Unconfigured drives report BAD SECTOR, and the ROM disk isn't read-only
- **Platform:** all
- **Background:**
  - `seldsk` always returns a DCB, even for `dftdskcfg` entries of `$90` (not configured). The read then fails, giving BAD SECTOR instead of INVALID DRIVE.
  - On Nhyodyne, the ROM disk B: refuses writes with `A=$FF` (BAD SECTOR) but isn't marked read-only.
- **Fixes:**
  - In `seldsk`, return `A=Y=0` when the device type is `$90` (the PEM already treats that as invalid).
  - For read-only devices, call `setron` at login, or return a "read-only" flag the PEM can act on.

### P2-12. Duodyne 65816 IDE cache ignores the unit
- **Platform:** Duodyne 65816
- **Background:** `LDA sekdsk` / `CMP CacUnit` has no branch after it ([duodyne doside.asm](duodyne_firmware/doside.asm)), so a cached sector is used for any drive with the same CHS. That's harmless while every drive is unit 0 on different slices, and wrong once a slave is used.
- **Fix:** add `BNE IDE_READ_SECTOR_DIRTY`, and key on the unit rather than `sekdsk`.

### P2-13. 6502PC ESP ROM build unbalances the stack
- **Platform:** 6502PC (ESP build)
- **Background:** `IOF_OUTCH` does `PHA` then `JMP ESPVIDEOOUT` ([6502PCbios.asm](6502PC_firmware/6502PCbios.asm)). That routine pushes and pops its own copy, so the extra byte makes its `RTS` return to the wrong place, and monitor output crashes. It isn't the image currently put into `rom.hex`.
- **Fix:** remove the `PHA` and the dead `PLA`, or use `JSR ESPVIDEOOUT` / `RTS`.

### P2-14. CH375 poll timeout returns the wrong registers
- **Platform:** 6502PC
- **Background:** on timeout, `CH_POLL` ([bios_ch375.asm](6502PC_firmware/bios_ch375.asm)) pulls the saved registers in the wrong order. X gets the caller's Y, and A returns the caller's X instead of a status. Callers usually still see a failure, but only by luck.
- **Fix:** restore Y and then X in the right order (`PLA`/`TAY`, then `PLA`/`TAX`), and return a fixed timeout code such as `A=$FF`.

### P2-15. XMR and XMS report false errors and have short timeouts
- **Platform:** all
- **Background:**
  - The byte count `len` is a signed 16-bit `int`, so any transfer of 32 KB or more is reported as a failure, because `main` treats a negative result as an error.
  - `DLY_1S` (2,000,000 in XMR, 10,000,000 in XMS) is truncated to 16 bits when passed as `unsigned int`, and `DLY_1S << 1` truncates to an even smaller number, so the "2 second" waits are shorter than the "1 second" ones.
  - XMR's packet-number complement check is commented out.
  - `_inbyte` returns `unsigned char`, so `< 0` timeout checks never fire.
  - XMS never checks that the file opened.
- **Fixes:**
  - Use `unsigned long` (or a block count) for `len`, and a separate status variable.
  - Make the timeouts nested 16-bit loops tuned for each platform.
  - Restore the packet complement check.
  - Make `_inbyte` return `int`, with -1 for a timeout.
  - Check the result of function 15 (open).

### P2-16. ASSIGN floppy types and help text are wrong
- **Platform:** all
- **Background:**
  - In [assign.c](dos65_utilities/assign.c), the 720K, 1.44 MB and 5.25" DCB arrays are identical (all 720K), but `/525` prints "(360K)".
  - The help shows `IDE0:` while the parser only accepts `PPIDE0:`, and it mentions a `D:=D:` form that isn't implemented.
  - Device type `$00` prints as "SD", but it is the memory disk on Nhyodyne.
  - USB doesn't print its unit number.
- **Fixes:**
  - Add real 360K and 1.44 MB DCBs, which must match what the floppy driver can do.
  - Make the help match the parser.
  - Name device types per platform.

### P2-17. Platform-specific utilities ship in `bin/common`
- **Platform:** all
- **Background:**
  - FORMAT drives the 6x0x DIOv3 floppy controller at its I/O addresses, yet its header says "for Nhyodyne". It is copied to `bin/common` and onto both Duodyne disk images.
  - S19 jumps to `$FFF3`, which only the 6x0x and 6502PC ROMs provide.
  - WRITEOS is covered by P1-8.
- **Fix:** copy these only to the platforms they support, or have them check the platform at startup and refuse to run.

### P2-18. Duodyne Z80 loaders ignore their CPU-unit argument
- **Platform:** Duodyne 65816 and 6502
- **Background:**
  - The 65816 loader stores the parsed CPU unit and then uses a hard-coded port `$15`.
  - The 6502 loader has `LD C,(CPUunit)`, which isn't a valid Z80 instruction (the assembler warns and uses an immediate), immediately followed by `LD C,$9F`.
  - Both copy a fixed `$3F00` bytes, which will silently truncate an image larger than about 16 KB.
- **Fixes:**
  - Use the parsed unit: `LD A,(CPUunit)` / `LD C,A`.
  - Fix the comments.
  - Derive the copy length from the image size, or check it at build time.

### P2-19. Interrupt and dispatcher robustness
- **Platform:** all
- **Background:**
  - The ROM IRQ handlers do `CLI` then `RTI`. The `CLI` does nothing useful and invites re-entry if IRQs are ever enabled.
  - The Duodyne 6502 ROM vectors IRQ and NMI straight into the monitor's BRK handler.
  - The Duodyne 65816 ROM never sets `IBRKVECTOR` (unless Supermon does).
  - No FARCALL dispatcher checks the function number against its table size; a number above 68 jumps through whatever follows the table.
  - The Duodyne 65816 dispatcher returns with a hard-coded `JML $1DF204`.
- **Fixes:**
  - IRQ handlers: plain `RTI`.
  - Separate IRQ, NMI and BRK handling on Duodyne 6502.
  - Add `CMP #MAXFUNC` / `BCS` (return an error) to each dispatcher.
  - Use a symbol for the Duodyne return address.

---

## P3 — Speed

### P3-1. SIM has no host-sector cache
- **Platform:** all
- **Background:**
  - Every 128-byte record read is a full 512-byte device read, so four reads per host sector.
  - Every record write is a read followed by a write, so 8× the device I/O of a buffered design.
  - `dosdefn.asm` already has `Cdeb*` cache variables, so this seems to have been planned. The existing per-driver caches rarely hit (see P1-3 and P1-4).
  - The PEM already passes a write type (0 = normal, 1 = directory, 2 = unallocated).
- **Fix:**
  - Use CP/M 2.2-style deblocking in the SIM: one host buffer, a key of (drive, track, host sector), and a dirty flag.
  - Write back on a miss and when the drive changes. Write through immediately for directory writes (type 1).
  - Skip the pre-read for unallocated writes (type 2).
  - Flush in `wboot` and before any warm boot.
  - Expect about 4× fewer reads and 4–8× less write I/O.

### P3-2. PEM computes the track one track at a time
- **Platform:** all
- **Background:** `sttrsc` ([pemrbc.asm](dos65_os/pemrbc.asm)) adds sectors-per-track once per track until it passes the record number. Near the end of an 8 MB slice that is about 1,000 iterations (about 60K cycles) per record.
- **Fixes:**
  - Do a 24÷16-bit binary long division (24 iterations, any geometry).
  - Alternatively, add a fast path that shifts when `sectrk` is a power of two. Every current DCB uses 64.

### P3-3. Every warm boot re-reads A:'s whole directory
- **Platform:** all
- **Background:** function 13 logs in A: again (512 entries, 128 records, 128 device reads without a cache). This happens every time a program exits through `$0100`.
- **Fix:** for fixed disks, keep allocation maps across warm boots and rebuild them only on Ctrl-C or a disk error. Alternatively, have function 13 not log in A: at all (see P2-3).

### P3-4. DSKY updates on every disk record
- **Platforms:** 6x0x, Nhyodyne, Duodyne 6502
- **Background:** `CONVERT_SECTOR_LBA` and `SETUP_FD_CHS` in the SIM make two FARCALLs (`DSKY_BIN2SEG` and `DSKY_SHOW`) per record, each with a bank switch, even when no DSKY is present.
- **Fix:** skip them when `DSKYMODE` (or `DSKY_PRESENT`) is 0. Optionally update the display only once per host sector.

### P3-5. Duodyne swaps 80 zero-page bytes twice per file call
- **Platforms:** Duodyne 65816 and 6502
- **Background:** `numvar = $50` in the Duodyne `dosdefn.asm` copies, because `sektrk`, `seksec`, `sekdsk` and `currentDrive` were moved into zero page (`$44-$49`). The PEM's `switch` then swaps 80 bytes on entry and again on exit.
- **Fix:** move those variables out of zero page (as the other platforms do at `$06xx`) and put `numvar` back to 8, or swap only the bytes the PEM really uses.

### P3-6. Small inner-loop wins
- **Platform:** all
- **Background and fixes:**
  - `COPY_DOS_SECTOR` does `TYA`/`CMP #$80` for every byte; use `BPL` after `INY`, or unroll.
  - Console output costs two to three bank-switched FARCALLs per character: `kbdsts` → `consts`, then `conwrt`, plus the `DFT_CONSOLE` re-dispatch. Consider polling for Ctrl-S only every N characters, or a direct console vector.

---

## P4 — Missing features

### P4-1. Line editing doesn't work well on modern terminals
- **Platform:** all
- **Background:**
  - `bufinp` treats only `$08` as delete; `$7F`, which many terminal emulators send, is stored as a character.
  - Ctrl-X, Ctrl-R and backspacing over a tab use `sysdef` codes in ADM-3A style (forward-space `$0C`, clear-to-end-of-line `$01`), which misbehave on ANSI and VT100 terminals.
  - There is no Ctrl-U, Ctrl-E or command recall.
- **Fixes:**
  - Accept `$7F` as delete.
  - Do Ctrl-X as backspace-space-backspace for each character, as CP/M 2.2 does. That needs no cursor-motion codes.
  - Optionally add Ctrl-U, and recall of the previous line (CP/M 3's Ctrl-W).

### P4-2. Real-time clock isn't connected to the PEM
- **Platform:** all
- **Background:** SIM `rdtime` returns `X=128` (invalid), so PEM functions 31 and 32 never report the time, even though every board has an RTC driver (FARCALL 50–52).
- **Fix:** read the RTC through FARCALL #51 in `rdtime` and pack it into the 3-byte format the PEM expects. Optionally use it for file date stamps later.

### P4-3. Serial input has no buffer
- **Platform:** all (worst on 6502PC, which has a polled 6551 with no FIFO)
- **Background:** characters typed while the system is busy are lost; there is no interrupt-driven receive and no ring buffer. `wboot` also does `SEI` on every warm boot.
- **Fix:** add an IRQ-driven receive ring buffer in each serial driver, with status and read calls served from the buffer. Enable IRQs in `wboot` once the handlers are sound (see P2-19). Hardware flow control (RTS) would add more safety.

### P4-4. CCM: batch files (SUBMIT)
- **Platform:** all
- **Background:** there's no `$$$.SUB` processing and nothing runs automatically at cold boot. The CCM already has a "command pre-loaded" path (`cnslng`).
- **Fix:**
  - Have the CCM's main loop read the last record of `$$$.SUB` (CP/M style), shorten the file, and feed the line in as if typed. That's about 80–100 bytes of CCM.
  - Add a `SUBMIT` program run from disk that writes the file.
  - Optionally check for a startup batch file at cold boot.

### P4-5. CCM: search drive for commands
- **Platform:** all
- **Background:** commands are looked for only on the current or named drive.
- **Fix:** if the open fails and no drive was named, retry on A: (or a configurable byte). About 20–30 bytes.

### P4-6. CCM: smaller usability gaps
- **Platform:** all
- **Background and fixes:**
  - **DIR:** shows no sizes or free space, doesn't sort or page, doesn't hide system files, and strips the read-only bit from the display. A better DIR is best done as a program run from disk.
  - **TYPE:** doesn't pause after each screenful. Add a line counter using `sysdef+5`, or write a program run from disk.
  - **ERA:** says nothing when no file matches. Check the result of the first search and print NOT FOUND.
  - **Program tail:** if the line starts with spaces, the command is included in the arguments passed to the program (`tstbuf` starts at 0). Skip leading spaces first.
  - **Case:** the whole line is converted to upper case, so programs can't receive lower-case arguments. Optionally keep a raw copy.
  - **Program type:** only the default type (`.COM`/`.CO6`) runs.
  - **No built-in or program for:** changing the console (the `CONSOLE` byte), returning to the monitor or CP/M, help, or version.
  - **One command per line:** there's no separator.

### P4-7. Read-only file attribute isn't enforced
- **Platform:** all
- **Background:** DIR masks bit 7 of the name bytes as a "read only bit", but the PEM never checks it on write, delete or rename, and nothing sets it.
- **Fixes:**
  - Check bit 7 of the first type byte in `xwrite`, `xdltfl` and `xrenme`.
  - Add a way to set it (a program run from disk, or a PEM function).

### P4-8. Limits
- **Platform:** all
- **Background:** 8 drives of up to about 8 MB each (2,048 × 4 KB blocks), with 256-byte allocation maps.
- **Fix:** supporting more drives or larger slices needs bigger maps, extra `AND #7` changes, and DCB changes. Only worth doing if needed.

### P4-9. Boot menu and inconsistent monitors
- **Platform:** all
- **Background:**
  - Starting DOS/65 is different on every board:
    - **6x0x:** `B uu dd`, with the device code in hex.
    - **6502PC:** `B`, which boots only the IDE boot area, with no choice of unit or slice.
    - **Nhyodyne:** started with `DOS65` from CP/M; its monitor has `B uu dd`.
    - **Duodyne 6502:** started with `DUODOS65`; `B`, `W` and `Z` are in the monitor's command table but give an error.
    - **Duodyne 65816:** Supermon 816 has no boot command.
  - No board can boot a slice other than 0, list the attached devices, or boot automatically.
  - Changing the console means poking `CONSOLE` (`>003A 04`), at a different address on Duodyne 6502 and 65816.
  - A failed boot can jump into a bad image and hang.
  - ROM space varies widely:
    - **6x0x:** some free; its DS1302 RAM already stores the console (`$21`) and DSKY mode (`$22`).
    - **6502PC:** its `$F000-$FFFF` image has about 450 bytes free.
    - **Nhyodyne:** its ROM build isn't finished.
    - **Duodyne 6502 and 65816:** free ROM space hasn't been measured.
- **Fixes:**
  - **One command set, same letters on every board:**
    - `B [unit[.slice]]` boots;
    - `U` lists units, with slice labels if present;
    - `N` shows and sets saved settings (console, default unit and slice, auto-boot and delay), only where there is NVRAM;
    - `W unit[.slice]` writes the OS image in memory to a boot area, after `(Y/N)?`;
    - `Z unit[.slice]` clears a directory, after `(Y/N)?`;
    - `?` prints one screen of help.

    `U`, `N` and `?` are unused in Supermon's command table (`ABCDFGHJLMRTW.>;` plus `$+&%`). A command a board can't support prints `NOT ON THIS BOARD`.
  - **Auto-boot.** If enabled, print `BOOT IDE0.0 IN 3 - ANY KEY FOR MONITOR`, and boot unless a key is pressed.
  - **Safe boot.** Check a signature and length in the boot image before jumping. On failure, print one line (`IDE0.0: NO SYSTEM`) and return to the monitor.
  - **Pass the boot unit and slice to DOS/65** so that A: is the boot device.
  - **Per board:**
    - **6x0x:** everything in ROM. Save settings in DS1302 RAM after the existing bytes, for example `$23`-`$25`.
    - **6502PC:** keep `B unit[.slice]`, auto-boot and the failure messages in ROM. Put `U`, `N`, `W` and `Z` in a second stage loaded from the boot area, or leave them to DOS/65 programs. The ROM must still boot by number if the second stage is missing.
    - **Nhyodyne and Duodyne:**
      - Give the Z80 loaders the same choices as arguments: `DOS65 [unit[.slice]]`, `DOS65 /U`, `DOS65 /?`.
      - Make the loaders honour the CPU-unit argument; see P2-18.
      - Implement the reserved `B`, `W` and `Z` on the Duodyne 6502.
      - Add `B` and `U` to the Duodyne 65816 as a small front-end, rather than editing Supermon 816.
  - **Optional (6x0x, 6502PC):** the monitor's input loop also watches the other console, and pressing Space twice there moves the console to it. About 30 bytes.
  - **Without fixes to device numbering** (see P4-10), `U` and `B` can use each board's own device codes, shown by name. Re-base them on unit numbers later if that work is done.

### P4-10. No device classes or unit numbers
- **Platform:** all
- **Background:**
  - Each device kind has its own FARCALL numbers: IDE `#60`-`#62`, SD/MD/CH375 `#63`-`#65`, floppy `#66`-`#68`, and separate ones for each console type.
  - The SIM's drive table `dskcfg` puts the device kind in the top nibble (`$00` MD, `$10` SD/USB, `$20` floppy, `$30` IDE, `$90` none) and branches on it.
  - Each drive letter has a fixed DCB, so a letter only works with the device kind it was built for. For example, the Nhyodyne's RAM and ROM disks are fixed on A: and B: by DCBs with 128 and 192 blocks.
  - The consequences:
    - Adding a device kind means changing the SIM, the dispatcher and ASSIGN on each board.
    - ASSIGN needs per-board builds and hex codes.
    - Nothing can list the attached devices.
    - The console is selected by storing a FARCALL number at an address that differs by board.
- **Fixes:**
  - **Unit table.** In each board's driver code, build a unit table at start-up. Each driver adds one entry per unit it finds: class (disk, character, video, sound, RTC, DSKY), kind, driver unit number, flags (present, removable, read-only, bootable), size and a short name (`IDE0`, `SD0`, `FD0`, `MD0`, `SER0`, `VID0`). Number units within each class in a fixed order per board.
  - **Class FARCALLs:**
    - **System:** count units in a class; get a unit's entry.
    - **Disk:** read, write, and status/media check, by unit and 32-bit sector number.
    - **Character:** in, out, status, and configure.

    Each looks up the unit and jumps to its driver.
  - **Disk parameters by unit.** Choose the DCB from the unit's kind and size when a drive is selected, not from the drive letter. `dskcfg` becomes (disk unit, slice) pairs.
  - **Console by unit.** Make the console a character unit number, settable through a PEM or FARCALL call, so programs don't poke `CONSOLE`.
  - **Compatibility.** Keep the existing per-device FARCALL numbers as aliases until the OS, ASSIGN and the applications have moved over.
  - **Cost.** About 150-250 bytes of driver-bank code and about 10 bytes per unit. The SIM should shrink. No program space is lost.
  - **Not included:** units added after boot, and loading drivers at run time.

### P4-11. ROM and RAM disks on every board that can have them
- **Platform:** all except Nhyodyne, which has them; Nhyodyne for the read-only and drive-letter points
- **Background:**
  - Only the Nhyodyne has memory disks (`dosmd.asm`: 256 KB RAM, 384 KB ROM), and only on A: and B:, because their DCBs are tied to those letters.
  - Writing to the ROM disk returns `$FF`, so the user sees a disk error rather than "read-only" (see P2-11).
  - Without a ROM disk, a board with blank storage can only be brought up by sending S19 files over serial with character delays.
- **Fixes:**
  - **Drivers per board:**
    - **Duodyne 6502:** port the Nhyodyne memory disk driver; it uses the same kind of bank latch.
    - **Duodyne 65816:** add a RAM disk in spare RAM banks with long addressing.
    - **6502PC:** add a RAM disk in spare physical 4 KB pages, mapped through the MMU as the driver and video pages already are. A ROM disk isn't practical with its `$F000-$FFFF` ROM.
    - **6x0x:** add a RAM disk if RAM beyond 64 KB is fitted, and a ROM disk if a larger EPROM is used; the MMU already maps ROM pages.
    - Confirm the RAM and ROM fitted on each board before choosing sizes.
  - **RAM disk:** format it on first use by checking for a signature in the first directory sector. Keep its contents across resets.
  - **ROM disk:** report it as read-only. Build its contents from `bin/` in the Makefile so they're never stale. Suggested set: ASSIGN, COPY, SYSGEN or WRITEOS, FORMAT, XMR, and whichever of CHKDSK, HELP and SUBMIT exist.
  - **Drive letters:** use the same default letters on every board, for example RAM on G: and ROM on H:. That needs DCBs for those sizes on those letters, or DCBs chosen by unit (see P4-10).
  - **Show them at boot:** list the memory disks on the cold-boot drive summary, for example `G: RAM 256K`.

### P4-12. Smaller utilities
- **Platform:** all, except where noted
- **Background:** useful small tools that don't exist yet. Each is a program run from disk, with no resident cost.
- **Fixes:**
  - **TALK:** connect the console to another serial device (second port, ESP32, modem) until Ctrl-Z. It loses characters at speed without a receive buffer (see P4-3).
  - **CPUSPD:** report the measured CPU clock, timed against the RTC seconds where available. Set the speed only on boards whose hardware supports it.
  - **TIMER:** show the RTC ticking (a quick clock check), or act as a stopwatch.
  - **FDU:** floppy diagnostic on boards with a floppy controller (6x0x DIOv3, Nhyodyne, Duodyne 6502). Choose the drive type, format, verify, and read-test every sector. FORMAT stays the simple everyday command.
  - **SLABEL:** show or set a label for each slice. Store it where RomWBW stores slice labels, so shared disks show the same names under both. ASSIGN and a boot menu can then show labels.
  - Each should support `/?`, use the same message style as the other utilities, and be built per board only where it touches hardware directly.

### P4-13. No rule for sharing the IRQ between drivers
- **Platform:** all
- **Priority note:** low. On the 65xx, one IRQ line and a short polling chain are cheap. Today only serial input (P4-3) would use interrupts.
- **Background:** each ROM has a single IRQ handler. Nothing says how a second interrupt-driven driver would join, or what happens with an interrupt nobody claims. Existing handler bugs are in P2-19.
- **Fix:** document and implement a simple chain:
  - the IRQ handler calls each interrupt-capable driver's handler in turn;
  - each checks its own device, saves what it uses, and returns quickly;
  - an unclaimed interrupt is cleared at the source where possible and counted, never left to re-fire in a loop;
  - `BRK` and `NMI` go to the monitor.

---

## P5 — Maintainability

### P5-1. Copies of the same drivers have drifted
- **Background:**
  - There are four IDE drivers, three serial drivers, four RTC drivers, three `dosdefn.asm` copies (with different addresses), four macro files and three Supermon copies.
  - Fixes don't spread: the Duodyne 65816 `CacUnit` fix never reached Nhyodyne or Duodyne 6502.
- **Fix:** move the shared drivers into one folder and use `.IFDEF`s for platform differences. At minimum, keep a list of which copies must be changed together.

### P5-2. Dead and stale files
- **Background:**
  - [dos65_os/pem215.asm](dos65_os/pem215.asm) isn't built (the build uses `pemrbc.asm`) and contains a different directory-limit compare. The `pretty` target formats `pem215.asm` and not `pemrbc.asm`.
  - [6x0x_firmware/supermon.asm](6x0x_firmware/supermon.asm) is a stale copy; the build uses `../supermon/supermon.asm`, but `pretty` formats the stale one.
  - `dos65_utilities/sedit copy.asm` and the extensionless `sedit` are stray duplicates.
- **Fix:** delete them, or move them to an archive folder, and point the `pretty` targets at the files that are actually built.

### P5-3. No shared ABI definitions
- **Background:**
  - FARCALL numbers are bare constants (`LDA #61`) all over the OS, drivers and programs.
  - `DO_FARCALL` is at `$FFF0`, `$0200` or `$F200` depending on the board, and `CONSOLE` at `$3A`, `$060F` or `$1E:0712`.
  - The README says `CONSOLE` is at `$3A` on the Duodyne 65816, which is wrong.
  - Programs need a separate build for each board.
- **Fixes:**
  - Write one `dos65abi.inc` that names every FARCALL, vector and fixed address, with platform differences behind `.IFDEF`s.
  - Longer term, add a common jump vector at the same address on every board.
  - Correct the README.

### P5-4. Builds only work on case-insensitive filesystems
- **Background:** `.INCLUDE "DOSDEFN.ASM"` ([dos65_os/dos65.asm](dos65_os/dos65.asm), [duodyne_firmware/dos65.asm](duodyne_firmware/dos65.asm)), `"MACROS.ASM"`, `"SUPERMON.ASM"` ([duodyne02_firmware/rom.asm](duodyne02_firmware/rom.asm)), `"bios_pager.ASM"` ([6x0xbios.asm](6x0x_firmware/6x0xbios.asm)) and `../6X0X_FIRMWARE/BIOS_DEFINES.ASM` ([format.asm](dos65_utilities/format.asm)) don't match the real file names.
- **Fix:** make every include match the exact case of the file name on disk.

### P5-5. Build artifacts are committed, and the Makefiles repeat themselves
- **Background:**
  - About 157 `.lst`, `.s19` and `.hex` files are tracked, so every rebuild produces noisy diffs.
  - [dos65_utilities/Makefile](dos65_utilities/Makefile) is about 500 lines of near-identical per-utility blocks, with inconsistent `cpmrm` targets (`alloc.co6` versus `0:assign.co6`).
- **Fixes:**
  - Ignore `.lst` files and intermediate `.s19`/`.hex` files outside `bin/`.
  - Replace the repeated blocks with pattern rules and a per-platform list of targets.

### P5-6. Self-modifying code and fixed addresses in the OS
- **Background:**
  - The PEM patches its own instructions (`cptdcb`, `sndlpe`, `mvfrom`), so it can never run from ROM.
  - The Duodyne OS ends at a fixed `.RES $F200-OSVECTAG` with about 14 bytes to spare.
- **Fix:** none needed now. Keep it in mind if the OS ever moves to ROM, and check free space at build time with an `.ASSERT` on every platform.

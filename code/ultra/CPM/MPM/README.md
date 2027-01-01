# MP/M II V2.1 for the POLON 7880 (8080)

This directory builds banked MP/M II for the board. It is a port of the Kobalt182 MP/M build, with the same structure and tools. It produces:

| File         | What it is                                                     |
|--------------|----------------------------------------------------------------|
| `MPM.SYS`    | The generated system image. `../mkrom.py` puts it into the EPROM |
| `build/mpmboot.bin` | The loader that starts MP/M from the EPROM              |
| `MPMLDR.COM` | DRI MPMLDR with the POLON 7880 LDRBIOS: starts `MPM.SYS` from the card, under CP/M 2.2 |
| `SYSTEM.DAT` | The system data page, for reference or for a later GENSYS run  |
| `mpm.img`    | An 8 MB disk for both systems: `../filesystem`, MP/M, the DRI utilities, and the programs and games of the CP/M image (Adventure, MBASIC/TBASIC/SURVEY, Zork I, `TIME.COM`) |
| `mpm-test.img` | `mpm.img` plus the hardware test programs (`MMUTEST.COM`) |

## Usage

```bash
make            # downloads dist/ on first use, builds MPMLDR.COM + MPM.SYS
make image      # mpm.img
make -C ..      # ../eprom.bin (boot loader, CP/M, MP/M) and all disk images
make test-image # mpm-test.img: mpm.img plus the hardware tests
make -j3 test   # boots ../eprom.bin with mpm.img in the 8080 simulator and checks the result
make map        # prints the MP/M memory map
make clean      # build results; distclean also removes dist/
```

Board settings, which are passed to both the XIOS and GENSYS:

| Variable  | Default | Meaning                                                  |
|-----------|---------|----------------------------------------------------------|
| `TICKSRC` | `rtc`   | `rtc`: M6242B STD.P on 8259 IR3, 64 ticks/s. `duart`: SCN2681 counter/timer on IR2 |
| `TICKS`   | `50`    | Ticks per second with `TICKSRC=duart`. Fixed at 64 with the RTC |
| `NCONS`   | `2`     | 1 = DUART channel A; 2 = channels A and B                |
| `BAUDB`   | `9600`  | Channel B baud rate: 1200, 2400, 4800, 9600 or 19200. Channel A keeps the CP/M BIOS setting |
| `NBANKS`  | `7`     | Number of 48K user banks                                 |
| `RSPS`    | `ABORT SCHED SPOOL MPMSTAT` | Resident system processes to include |

Example: `make NCONS=1 TICKSRC=duart` in the directory above, which passes the settings on; give them there, or the next build of `../eprom.bin` goes back to the defaults. A change to a setting triggers a full rebuild. All other GENSYS answers are in `gensys.cfg`.

Tools needed: `asl` and `p2bin` (Macro Assembler AS), `python3`, `curl`, `unzip`, and cpmtools (`mkfs.cpm`, `cpmcp`, `cpmchattr`, using the `polon-2k-8m-rom` diskdef in `../diskdefs`). `make image` also needs z88dk (`/opt/z88dk/bin/zcc`) to build `../time/TIME.COM`.

The programs taken from the CP/M image are set by `EXTRA_DIRS` (default `adventure/adv-B03 basic zork1`) and `EXTRA_FILES` (default `time/TIME.COM`), both relative to the CP/M directory; missing directories are skipped. `COMPAT` (default `ZORK1.COM:3`) sets MP/M's CP/M compatibility attributes: F3' lets Zork's RESTORE close its file despite an FCB checksum error.

## Booting

1. Program `../eprom.bin` (128 KB) at address 0 of the 27C4001.
2. Write `mpm.img` (or `mpm-test.img`) to the start of the first partition of the CF card, which must have at least 16384 sectors. The disks have no reserved tracks any more: the boot loader refuses a card in the old layout if its first partition has CP/M on it; reformat the other partitions yourself. `../diskdefs` still has the old layout as `polon-2k-8m`, to copy files off old cards.
3. After a reset the boot loader asks for the system: `1` starts MP/M, `2` CP/M. Without a key MP/M starts after 5 seconds.
4. The `0A>` prompt appears on DUART channel A. Console 1, on channel B, starts in user 1 (`1A>`).

To try a new `MPM.SYS` without programming the EPROM, copy it to A:, start CP/M and type `MPMLDR`.

If the XIOS prints `XIOS: no tick from the RTC (STD.P, IR3)` at startup, the RTC interrupt does not reach the 8259. MP/M still starts, but its clock stands still and anything that waits on time (for example the `SCHED` process) hangs. Rebuild with `TICKSRC=duart` to use the DUART timer instead.

The DRI `.PRL` and `.COM` utilities are in user 0 with the SYS attribute set, so you can run them from any user area.

## How it is built

* `dist/`: holds the DRI `mpm2dist.zip` from cpm.z80.de. The build takes RESBDOS, XDOS, BNKBDOS, BNKXDOS, TMP, the RSPs/BRSs and MPMLDR from it, unmodified. They are 8080 code; GENSYS is told `z80 = N`.
* `bnkxios_8080.asm`: the banked XIOS. It is assembled twice, at 0000h and at 0100h, and `tools/mkspr.py` diffs the two images into `BNKXIOS.SPR` (the GENMOD method).
* `mpmboot_8080.asm`: the EPROM loader (see Design).
* `ldrbios_8080.asm`: the LDRBIOS at 1700h. It is appended to the first 1600h bytes of DRI `MPMLDR.COM`.
* `tools/gensys.py`: a port of GENSYS.PLM that runs on the host. `--map` prints the layout.
* `cf_mpm.asm`: CF ATA PIO in LBA mode, 512-byte block I/O.

## Design

**Memory.** The MMU is the 74x273 latch at port E0h with the 74x157. Latch bits 3..0 are A19..A16 for 0000–BFFF, bits 7..4 for C000–FFFF. A19 = 0 selects the EPROM, A19 = 1 the 512K RAM, so RAM is segments 8..15. The common area stays at segment 8, and the latch value is `88h + bank`: bank 0 (the system bank) is segment 8, user bank *n* is segment 8 + *n*. The split at C000h is fixed by the hardware, so the common base is always C0h. The default map (`make map`):

```
SYSDAT FF00  TMPD FE00  stacks FC00  XIOSJMP FB00  RESBDOS EF00  XDOS CD00
RSPs C900-CCFF   BNKXIOS B800 (common part from C2A1)   BNKBDOS 9500
BNKXDOS 9300   TMP 8F00   BRSs 7400-8EFF   locks/console 7000
system bank 0: 7000-BFFF    user banks 1..7: 0000-BFFF
```

The top 16K of segments 9..15 (112K) is not used.

Common memory holds the XIOS entry points for console, memory, clock and XFER, plus the interrupt handler, the 8259 vector table, the DPHs/DPB, DIRBUF and the 512-byte disk block buffer. The disk code itself (CF, MBR, cache) runs in bank 0. XFER copies data to and from user banks with SWTUSER, a byte loop and SWTSYS.

**Interrupts and clock.** The 8259 runs in 8080 CALL mode, level triggered, with auto EOI, as the boot loader sets it up. MP/M's system data page now covers FFE0h, where the boot loader put the vectors, so SYSTEMINIT points the 8259 at a vector table in the XIOS common part and unmasks only the tick input.

* `TICKSRC=rtc`: the M6242B in interrupt mode with a 1/64 s period (CE = 02h). STD.P stays low until the handler clears the IRQ FLAG in CD; the handler keeps the HOLD bit as it finds it. If TEST, STOP or RESET is set in CF, SYSTEMINIT clears it, because the period signal needs a running clock.
* `TICKSRC=duart`: the SCN2681 counter/timer in timer mode, clocked by X1/16 (3.6864 MHz / 16), with the counter ready interrupt. ACR keeps baud rate set 2 (bit 7).

Each tick sets flag 1 while a process is delayed, every TICKS-th tick sets flag 2 (one second), and the handler then dispatches through PDISP. SYSTEMINIT checks that the source ticks before it starts MP/M.

**Consoles.** Console 0 is DUART channel A and console 1 is channel B. Both are polled: CONIN and CONOUT call XDOS poll (function 131) through POLLDEVICE. As in the CP/M BIOS, output waits for TxEMT. The IDLE entry is empty, so the dispatcher runs whenever the system is idle.

**Disks.** A: to D: are the four MBR partitions, with the same DPB as the CP/M BIOS: 4096 blocks of 2 KB and no reserved tracks. A partition under 16384 sectors gives a select error. Writes are deferred through a single 512-byte block cache, and SETDMA FFFFh flushes it, as the MP/M XIOS interface specifies. Directory checksums are enabled (CKS 8000h, a non-removable disk).

**EPROM loader.** EPROM segment 1 holds MP/M exactly as MPMLDR leaves it in memory, with C000–FFFF stored at 0000–3FFF (`../../common/definitions.asm` has the layout). The EPROM and the RAM below C000h share one address window, so the loader runs in common RAM, where the boot loader copies it, and copies the image page by page through a buffer to bank 0. A second stage in bank 0 then moves the common part up to C000–FFFF, checks the sum of the whole system and jumps to XDOS. The system must start at 4200h or above.

**MPMLDR.** On its first SELDSK, the LDRBIOS reads two different blocks through the CP/M BIOS, so that the BIOS writes back a deferred block before MPM.SYS overwrites it.

## Hardware test

`MMUTEST.COM` (from `hwtest/mmutest.asm`, on `mpm-test.img`; `TEST_TOOLS` lists what goes there) tests what MP/M uses and CP/M does not. Run it under CP/M 2.2:

* `MMUTEST`: for about 40 seconds it switches between RAM segments 9..15 (the user banks) as fast as it can, checking after every latch write that the right segment is mapped, while the RTC interrupts at 64 Hz through the 8259.
* `MMUTEST N`: the same without interrupts.
* `MMUTEST T`: with interrupts off, polls the RTC IRQ FLAG, clears it as the XIOS does, and prints 128 intervals between flags in 31.25 µs units (about 500 for 1/64 s).

It reports the number of wrong segments seen, with the first one in detail (which segment was expected and whose data was read instead), the RTC ticks and the elapsed time (with how many arrived without the RTC IRQ FLAG set, and how often the flag stayed set after clearing), and counters for the other 8259 vectors, the spurious IR7 vector and RST 7 at 0038h (the CPU reading FFh during an interrupt acknowledge). On a healthy board every counter except the ticks is 0.

`RAMTEST.COM` (from `hwtest/ramtest.asm`, also on `mpm-test.img`) writes every byte of 0000h–BFFFh in RAM segments 8–15 (segment 8 from 0100h) with an address and segment pattern, then its complement. It fills all segments before checking any, so a segment that shows through in another one is caught. It reports the number of bad bytes, the first one, the data bits that were ever wrong and a bit mask of the segments with errors. It takes about 40 seconds and must also run under CP/M 2.2.

`CFTEST.COM` (from `hwtest/cftest.asm`, also on `mpm-test.img`) only reads the card. It reads LBA 0–31 into a reference copy, then 48 more times in each of three ways: in bursts as the XIOS does with the RTC interrupting at 64 Hz, in bursts with interrupts off, and polled before every byte as the CP/M BIOS does with interrupts on. It reports bad sectors, bad bytes and the first bad byte for each. It must run under CP/M 2.2.

`PORTTEST.COM` (from `hwtest/porttest.asm`, also on `mpm-test.img`) is an ordinary program that programs nothing, so it also runs under MP/M, where the 64 Hz tick interrupts it all the time. It reads the 2681 MR2A (60h), the 8259 mask (59h), the CF status register (37h) and a RAM byte over and over, for about a minute each (`PORTTEST n`: n minutes), and counts the reads that differ from the first. It also shows one read of the 2681 registers that can be read without side effects, of the mirror at 70h/71h, and of 40h/41h, which should now read back their own port number (nothing drives them). Under CP/M it serves as the control.

On the board, a read from the CF card next to an interrupt sometimes returns 00h (CFTEST: a few bad bytes with interrupts on, none with them off). CP/M never enables interrupts, so it never sees this. The MP/M CF driver (`cf_mpm.asm`) therefore masks all 8259 inputs while it talks to the card and restores the mask afterwards. A tick that arrives meanwhile only waits, because the RTC and the DUART keep their request until it is acknowledged.

## Hardware findings

Found while bringing MP/M up on the board (December 2026). See `hardware/cpu_ultra` and `hardware/io_ultra`.

**CF data reads return a wrong byte when an interrupt comes (worked around in software).** CFTEST on the second board: with the RTC interrupting at 64 Hz, a few single bytes per 1536 sector reads come back as 00h, in burst and in polled mode alike; with interrupts off there are none. Each bad byte is alone in an otherwise correct sector, so the card's data pointer stays in step: the card counted the read, but the CPU sampled 00h. PORTTEST under MP/M found no wrong reads of the CF status register, the 2681 or the 8259 in about a minute each. The error happens when the read is the instruction during which the interrupt request arrives, the one right before the interrupt is acknowledged. That is what the simulator models (`--cf-glitch`). Masking the 8259 during CF access (`cf_mpm.asm`) removes it.

The first board shows the same fault far more often. Its CFTEST gave about 1050–1100 bad bytes per interrupt-on mode (18241 ticks), against 3–4 (6705 ticks) on the second board: roughly 12% of its interrupts corrupt a byte, against about 0.1%. The wrong value there is A0h, not 00h. It is not one of the bytes the 8259 sends during an acknowledge (CD, 8C, 05 for CFTEST's IR3 vector at 058Ch), so the 8259 is not driving the bus; most likely nothing is, and the bus keeps a level that differs from board to board. With the masking fix, MP/M works on that board too: three identical DIR listings, an 84 KB `PIP [V]` copy and PORTTEST all came out clean. Its earlier DIR crash was most likely this fault, made more frequent by its fast RTC.

Likely cause, not yet confirmed on a scope: crosstalk from INT onto IO_RD. The 8259 raises INT asynchronously to the CPU, whenever the RTC asks for a tick. INT and IO_RD are bus pins 32 and 34 (INTA, pin 33, is between them). They run side by side within 2 mm (closest about 1.3 mm) for about 41 mm on the CPU board and 53 mm on the IO board. INTA runs along IO_RD for about 100 mm and 70 mm, 0.9 mm apart. Both boards have a ground pour on one layer only. A short glitch on /IORD during a data-register read would let the card's output drop while the CPU samples. A status read comes from a register and is plausibly re-driven in time; a data read comes from the sector buffer.

To confirm: trigger a scope on INT rising and watch /IORD at the CF connector while CFTEST runs. The first board, where the fault is about 100 times more frequent, is the better one for this and for judging a fix. To fix: slow INT's edge (a series resistor of about 330 Ω–1 kΩ at the 8259 INT pin and about 100 pF to ground at the 8080; INT only drives the 8080's INT input), or route INT/INTA away from IO_RD with a ground guard. After a fix, CFTEST mode 1 must report 0; the 8259 masking can then stay as a safety measure.

**The 2681 was decoded for 40h–47h only (fixed in the IO board revision of December 2026).** On the first IO boards `IC4.B` (74139, enabled by CS_2 = 40h–5Fh) has A = A3 and B = A4. Its Y0 (`UART_CS`) is therefore 40h–47h, and 48h–4Fh select `TIMER_CS`, which is not connected. The 2681's registers 8–15 cannot be reached: channel B (MR/SR/CR/RHR at 48h–4Bh), the input port (4Dh), and the counter start/stop commands (4Eh/4Fh). On the board, reads of 48h–4Fh return the port number itself (an undriven bus). The revised IO board takes the 2681's CS from CS_3 (SV2 pin 60) instead, so all 16 registers are at 60h–6Fh, mirrored at 70h–7Fh. The software follows it (`SCC2681_*` in `common/definitions.asm`, and the simulator), so **current builds, the boot loader included, do not work on the first boards** unless they get the same rework: cut `UART_CS` at `IC4.B` Y0 and wire the 2681's CS (pin 35) to SV2 pin 60.

**The 8257's I/O strobes were crossed (fixed in the same revision).** On the first IO boards `/I/OR` (pin 1) goes to the bus IO_WR, and `/I/OW` (pin 2) goes to IO_RD. The library pin numbers match the 8257 data sheet. Until DMA is used this only matters for an `OUT` to 20h–2Fh, which would make the 8257 drive the data bus against the CPU. DMA transfers would run in the wrong direction.

**One board's RTC oscillator runs fast.** On the first board the whole M6242B runs too fast: TIME advanced 166 RTC seconds in 54.6 s of PC time (3.04 times), and the ticks per RTC second are about 64, as they should be, so the RTC's dividers work and its oscillator is at fault. The rate also changes between runs: about 2.4 times in December (150–160 ticks a second), 1.8 times during an MMUTEST run, 1.65 times in MMUTEST's T mode (tick intervals of about 304 units of 31.25 µs, steady to within a few percent). A crystal of the wrong frequency would give a steady rate, so the oscillator is probably not controlled by the crystal at all. Check X2 (32.768 kHz) and its 22 pF capacitors C20 and C23 on the IO board: solder joints, flux residue, the crystal's marking; or swap X2 with the second board's. The second board ticks at exactly 64 Hz. Under MP/M the fast RTC only makes the system clock and the tick rate wrong.

## Simulator

`tools/sim/` contains an 8080 core and a model of the board: the latch MMU (EPROM below A19, RAM above), the 8259, the M6242B period interrupt, the SCN2681 channels and counter/timer, and a CF card. The core refuses opcodes the 8080 does not have. `make test` resets the board with `../eprom.bin` and runs three times: it lets the boot menu time out, presses 1, and presses 2 and starts MP/M with MPMLDR. In MP/M it then runs PIP with verify (also of the 84 KB `ZORK1.DAT`, which is bigger than PIP's buffer), ERA, DUMP and TOD. With `NCONS=2` (the default) it also runs PIP on both consoles at once. It then checks the resulting files on the image and the tick rate. It models the board's CF fault: an `IN` from the card right before an interrupt is acknowledged reads 00h (`--cf-glitch N`: 1 in N times, default 1; 0 for an ideal board). To see the console output, add `--verbose`; `--rtc-stopped` starts with the RTC STOP bit set:

```bash
python3 tools/sim/mpmtest.py --verbose --boot wait mpm.img ../eprom.bin
```

## Known limitations

* On the board, MP/M runs with the RTC tick (`TICKSRC=rtc`, `NCONS=1`). Verified: MPMLDR, DIR, STAT, MPMSTAT, TOD, PIP with verify (including files bigger than PIP's buffer), MBASIC, Zork I with SAVE/RESTORE, TIME.
* `NCONS=2` and `TICKSRC=duart` need 2681 registers 8–15, which only the revised IO board decodes (see Hardware findings). They are tested in the simulator only so far.
* Console input is polled: characters typed while a program is busy with the disk can be lost once the 2681's FIFO is full.
* The PS/2 keyboard (8042) and the VGA card are not used. A console on them can be added once they exist.

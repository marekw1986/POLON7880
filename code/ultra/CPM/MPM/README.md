# MP/M II V2.1 for the POLON 7880 (8080)

This directory builds banked MP/M II for the board. It is a port of the Kobalt182 MP/M build, with the same structure and tools. It produces:

| File         | What it is                                                     |
|--------------|----------------------------------------------------------------|
| `MPMLDR.COM` | DRI MPMLDR with the POLON 7880 LDRBIOS. Run it under CP/M 2.2  |
| `MPM.SYS`    | The generated system image. MPMLDR loads it                    |
| `SYSTEM.DAT` | The system data page, for reference or for a later GENSYS run  |
| `mpm.img`    | An 8 MB CP/M partition: the CP/M boot tracks, `../filesystem`, MP/M, the DRI utilities, and the programs and games of the CP/M image (Adventure, MBASIC/TBASIC/SURVEY, Zork I, `TIME.COM`) |
| `mpm-test.img` | `mpm.img` plus the hardware test programs (`MMUTEST.COM`) |

## Usage

```bash
make            # downloads dist/ on first use, builds MPMLDR.COM + MPM.SYS
make image      # mpm.img (also rebuilds ../cpm22.bin)
make test-image # mpm-test.img: mpm.img plus the hardware tests
make test       # boots mpm.img in the 8080 simulator and checks the result
make map        # prints the MP/M memory map
make clean      # build results; distclean also removes dist/
```

Board settings, which are passed to both the XIOS and GENSYS:

| Variable  | Default | Meaning                                                  |
|-----------|---------|----------------------------------------------------------|
| `TICKSRC` | `rtc`   | `rtc`: M6242B STD.P on 8259 IR3, 64 ticks/s. `duart`: SCN2681 counter/timer on IR2 |
| `TICKS`   | `50`    | Ticks per second with `TICKSRC=duart`. Fixed at 64 with the RTC |
| `NCONS`   | `1`     | 1 = DUART channel A; 2 = channels A and B                |
| `BAUDB`   | `9600`  | Channel B baud rate: 1200, 2400, 4800, 9600 or 19200. Channel A keeps the CP/M BIOS setting |
| `NBANKS`  | `7`     | Number of 48K user banks                                 |
| `RSPS`    | `ABORT SCHED SPOOL MPMSTAT` | Resident system processes to include |

Example: `make NCONS=2 TICKSRC=duart image`. A change to a setting triggers a full rebuild. All other GENSYS answers are in `gensys.cfg`.

Tools needed: `asl` and `p2bin` (Macro Assembler AS), `python3`, `curl`, `unzip`, and cpmtools (`mkfs.cpm`, `cpmcp`, `cpmchattr`, using the `polon-2k-8m` diskdef in `../diskdefs`). `make image` also needs z88dk (`/opt/z88dk/bin/zcc`) to build `../time/TIME.COM`.

The programs taken from the CP/M image are set by `EXTRA_DIRS` (default `adventure/adv-B03 basic zork1`) and `EXTRA_FILES` (default `time/TIME.COM`), both relative to the CP/M directory; missing directories are skipped. `COMPAT` (default `ZORK1.COM:3`) sets MP/M's CP/M compatibility attributes: F3' lets Zork's RESTORE close its file despite an FCB checksum error.

## Booting

1. Write `mpm.img` (or `mpm-test.img`) to the first partition of the CF card. It is a complete replacement for the CP/M disk A:, boot tracks included. Alternatively, copy only `MPMLDR.COM` and `MPM.SYS` to your existing A:.
2. Boot CP/M as usual and type `MPMLDR`.
3. The `0A>` prompt appears on DUART channel A. Console 1, if you configured it, starts in user 1.

If the XIOS prints `XIOS: no tick from the RTC (STD.P, IR3)` at startup, the RTC interrupt does not reach the 8259. MP/M still starts, but its clock stands still and anything that waits on time (for example the `SCHED` process) hangs. Rebuild with `TICKSRC=duart` to use the DUART timer instead.

The DRI `.PRL` and `.COM` utilities are in user 0 with the SYS attribute set, so you can run them from any user area.

## How it is built

* `dist/`: holds the DRI `mpm2dist.zip` from cpm.z80.de. The build takes RESBDOS, XDOS, BNKBDOS, BNKXDOS, TMP, the RSPs/BRSs and MPMLDR from it, unmodified. They are 8080 code; GENSYS is told `z80 = N`.
* `bnkxios_8080.asm`: the banked XIOS. It is assembled twice, at 0000h and at 0100h, and `tools/mkspr.py` diffs the two images into `BNKXIOS.SPR` (the GENMOD method).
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

**Disks.** A: to D: are the four MBR partitions, with the same DPB as the CP/M BIOS. Writes are deferred through a single 512-byte block cache, and SETDMA FFFFh flushes it, as the MP/M XIOS interface specifies. Directory checksums are enabled (CKS 8000h, a non-removable disk).

**Loader.** On its first SELDSK, the LDRBIOS reads two different blocks through the CP/M BIOS, so that the BIOS writes back a deferred block before MPM.SYS overwrites it.

## Hardware test

`MMUTEST.COM` (from `hwtest/mmutest.asm`, on `mpm-test.img`; `TEST_TOOLS` lists what goes there) tests what MP/M uses and CP/M does not. Run it under CP/M 2.2:

* `MMUTEST`: for about 40 seconds it switches between RAM segments 9..15 (the user banks) as fast as it can, checking after every latch write that the right segment is mapped, while the RTC interrupts at 64 Hz through the 8259.
* `MMUTEST N`: the same without interrupts.
* `MMUTEST T`: with interrupts off, polls the RTC IRQ FLAG, clears it as the XIOS does, and prints 128 intervals between flags in 31.25 µs units (about 500 for 1/64 s).

It reports the number of wrong segments seen, with the first one in detail (which segment was expected and whose data was read instead), the RTC ticks and the elapsed time (with how many arrived without the RTC IRQ FLAG set, and how often the flag stayed set after clearing), and counters for the other 8259 vectors, the spurious IR7 vector and RST 7 at 0038h (the CPU reading FFh during an interrupt acknowledge). On a healthy board every counter except the ticks is 0.

`RAMTEST.COM` (from `hwtest/ramtest.asm`, also on `mpm-test.img`) writes every byte of 0000h–BFFFh in RAM segments 8–15 (segment 8 from 0100h) with an address and segment pattern, then its complement. It fills all segments before checking any, so a segment that shows through in another one is caught. It reports the number of bad bytes, the first one, the data bits that were ever wrong and a bit mask of the segments with errors. It takes about 40 seconds and must also run under CP/M 2.2.

`CFTEST.COM` (from `hwtest/cftest.asm`, also on `mpm-test.img`) only reads the card. It reads LBA 0–31 into a reference copy, then 48 more times in each of three ways: in bursts as the XIOS does with the RTC interrupting at 64 Hz, in bursts with interrupts off, and polled before every byte as the CP/M BIOS does with interrupts on. It reports bad sectors, bad bytes and the first bad byte for each. It must run under CP/M 2.2.

On the board, a read from the CF card next to an interrupt sometimes returns 00h (CFTEST: a few bad bytes with interrupts on, none with them off). CP/M never enables interrupts, so it never sees this. The MP/M CF driver (`cf_mpm.asm`) therefore masks all 8259 inputs while it talks to the card and restores the mask afterwards. A tick that arrives meanwhile only waits, because the RTC and the DUART keep their request until it is acknowledged.

## Simulator

`tools/sim/` contains an 8080 core and a model of the board: the latch MMU (EPROM below A19, RAM above), the 8259, the M6242B period interrupt, the SCN2681 channels and counter/timer, and a CF card. The core refuses opcodes the 8080 does not have. `make test` boots `../cpm22.bin` as the boot loader leaves the machine (latch 80h), runs MPMLDR, and then runs PIP with verify (also of the 84 KB `ZORK1.DAT`, which is bigger than PIP's buffer), ERA, DUMP and TOD. With `NCONS=2` it also runs PIP on both consoles at once. It then checks the resulting files on the image and the tick rate. It models the board's CF fault: an `IN` from the card right before an interrupt is acknowledged reads 00h (`--cf-glitch N`: 1 in N times, default 1; 0 for an ideal board). To see the console output, add `--verbose`; `--rtc-stopped` starts with the RTC STOP bit set:

```bash
python3 tools/sim/mpmtest.py --verbose mpm.img ../cpm22.bin
```

## Known limitations

* The build has only been run in the simulator, not on real hardware.
* The RTC interrupt path (STD.P → 7406 → IR3) has not been tested on the board yet. `TICKSRC=duart` is the fallback.
* DUART channel B is wired but has not been used yet, which is why `NCONS` defaults to 1.
* The PS/2 keyboard (8042) and the VGA card are not used. A console on them can be added once they exist.
* The DPB uses DSM = 4063, carried over from the CP/M BIOS, but the cpmtools diskdef implies 4091 blocks. This is the existing CP/M layout and was left unchanged.

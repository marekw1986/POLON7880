#!/usr/bin/env python3
"""mpmtest.py - boot MP/M II on a simulated POLON 7880 and check it works.

The simulator (i8080.py, polon.py) models what the CP/M BIOS, the XIOS
and the LDRBIOS use: the 8080, the latch MMU (EPROM below A19, RAM
above), the 8259 in 8080 CALL mode, the M6242B period interrupt, the
SCN2681 channels (polled) and counter/timer, and a CF card.  It is a
test aid, not a cycle-exact emulator: timing is approximate.

The test puts the disk image into partition 1 of a CF card image and
resets the board with the EPROM image (eprom.bin), so that the boot
loader runs.  At its menu it waits (--boot wait: MP/M starts by itself
after 5 s), or presses 1 (MP/M) or 2 (CP/M).  In CP/M it warm boots, copies
a file with PIP and starts MP/M with MPMLDR from the card.  In MP/M it then
runs a session that copies a file with PIP (deferred writes, user-bank
DMA), runs a CP/M .COM in a user bank and checks the files written to the
card image.

  mpmtest.py mpm.img eprom.bin [--boot wait|1|2] [--consoles N]
             [--ticksrc rtc|duart] [--ticks N] [--rtc-stopped] [--verbose]
"""

import argparse
import struct
import sys
import time
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from polon import Board, CPU_HZ   # noqa: E402
from i8080 import Trap            # noqa: E402

PART_LBA = 2048
PART_SECTORS = 16384          # 8 MB partition (polon-2k-8m-rom)
DIR_OFFSET = 0                # no reserved tracks


def make_cf(img):
    cf = bytearray((PART_LBA + PART_SECTORS + 64) * 512)
    mbr = bytearray(512)
    mbr[446 + 4] = 0x52
    mbr[446 + 8:446 + 12] = struct.pack('<I', PART_LBA)
    mbr[446 + 12:446 + 16] = struct.pack('<I', PART_SECTORS)
    mbr[510:512] = b'\x55\xaa'
    cf[0:512] = mbr
    cf[PART_LBA * 512:PART_LBA * 512 + len(img)] = img
    return cf


def read_file(part, name, user=0):
    """Read a file from a polon-2k-8m-rom CP/M file system image."""
    base, ext = name.upper().split('.')
    want = (base.ljust(8) + ext.ljust(3)).encode()
    extents = []
    for i in range(512):
        e = part[DIR_OFFSET + i * 32:DIR_OFFSET + i * 32 + 32]
        if e[0] == user and bytes(c & 0x7F for c in e[1:12]) == want:
            extents.append(((e[14] << 5) | e[12], e))
    if not extents:
        return None
    data = bytearray()
    for _, e in sorted(extents):
        rc = e[15]
        blocks = [e[16 + 2 * k] | (e[17 + 2 * k] << 8) for k in range(8)]
        recs = bytearray()
        for b in blocks:
            if b:
                off = DIR_OFFSET + b * 2048
                recs += part[off:off + 2048]
        data += recs[:rc * 128]
    return bytes(data)


class Session:
    def __init__(self, board, verbose):
        self.b = board
        self.seen = {'A': 0, 'B': 0}
        self.verbose = verbose
        self.instr = 0

    def wait(self, ch, text, limit=60_000_000):
        s = self.b.ser[ch]
        start = self.instr
        while self.instr - start < limit:
            self.b.run(20000)
            self.instr += 20000
            pos = s.out.find(text.encode(), self.seen[ch])
            if pos >= 0:
                self.seen[ch] = pos + len(text)
                return True
        raise AssertionError('console %s: timeout waiting for %r; output ends:\n%s'
                             % (ch, text, s.out[-600:].decode('latin1')))

    def send(self, ch, text):
        self.b.ser[ch].inq.extend(text.encode())

    def cmd(self, ch, prompt, line):
        self.wait(ch, prompt)
        self.send(ch, line + '\r')


def main(argv=None):
    ap = argparse.ArgumentParser()
    ap.add_argument('image')
    ap.add_argument('eprom')
    ap.add_argument('--boot', choices=('wait', '1', '2'), default='wait',
                    help='at the boot menu: wait, or press this key')
    ap.add_argument('--consoles', type=int, default=1)
    ap.add_argument('--ticksrc', choices=('rtc', 'duart'), default='rtc')
    ap.add_argument('--ticks', type=int, default=64)
    ap.add_argument('--rtc-stopped', action='store_true',
                    help='start with the RTC STOP bit set (the XIOS must clear it)')
    ap.add_argument('--cf-glitch', type=int, default=1, metavar='N',
                    help='as on the board, an IN from the CF card with an interrupt '
                         'due reads 00H, 1 in N times (0: an ideal board)')
    ap.add_argument('--verbose', action='store_true')
    a = ap.parse_args(argv)

    img = Path(a.image).read_bytes()
    cf = make_cf(img)
    b = Board(cf, echo=a.verbose, rtc_cf=0x06 if a.rtc_stopped else 0x04,
              eprom=Path(a.eprom).read_bytes())
    b.cf_glitch = a.cf_glitch
    part0 = cf[PART_LBA * 512:(PART_LBA + PART_SECTORS) * 512]
    big = read_file(part0, 'ZORK1.DAT') is not None
    t = Session(b, a.verbose)
    t0 = time.time()
    try:
        t.wait('A', 'Choose system:')
        t.wait('A', 'Starting MP/M in 5')
        t_menu = b.cpu.cycles
        if a.boot == '2':
            t.send('A', '2')
            t.wait('A', 'Loading CP/M')
            t.wait('A', 'CRC: 0x')
            t.cmd('A', 'A>', 'PIP CPM.SPR=BNKXIOS.SPR[V]')    # ends in a warm boot
            t.cmd('A', 'A>', 'MPMLDR')
        else:
            if a.boot == '1':
                t.send('A', 'x1')                             # x: no such choice
            t.wait('A', 'Loading MP/M')
            menu = (b.cpu.cycles - t_menu) / CPU_HZ
            if not (4.9 < menu < 5.2 if a.boot == 'wait' else menu < 0.5):
                raise AssertionError('MP/M started %.1f s after the menu' % menu)
        t.wait('A', 'POLON 7880 MP/M II XIOS')
        # SYSTEMINIT is done: from here on the tick source runs
        t_ticks0 = b.rtc.ticks if a.ticksrc == 'rtc' else b.duart.ticks
        t_cyc0 = b.cpu.cycles
        t_ints0 = b.ints
        t.wait('A', 'MP/M II V2')
        t.cmd('A', '0A>', 'PIP COPY.SPR=BNKXIOS.SPR[V]')
        t.cmd('A', '0A>', 'ERA DUMP.PRL')
        t.cmd('A', '0A>', 'DUMP SYSTEM.DAT')          # DUMP.COM: a CP/M program
        t.wait('A', '0010 ')
        if a.consoles > 1:
            t.cmd('B', '1A>', 'USER 0')
            t.cmd('B', '0A>', 'PIP B.SPR=XDOS.SPR')
            t.cmd('A', '0A>', 'PIP A.SPR=BNKBDOS.SPR')
            t.wait('B', '0A>')
        if big:                                     # bigger than PIP's buffer
            t.cmd('A', '0A>', 'PIP BIG.DAT=ZORK1.DAT[V]')
        t.cmd('A', '0A>', 'TOD')
        t.wait('A', '0A>')
    except (AssertionError, Trap) as e:
        print('\nFAIL: %s (PC %04XH, latch %02XH)' % (e, b.cpu.pc, b.latch))
        return 1
    part = cf[PART_LBA * 512:(PART_LBA + PART_SECTORS) * 512]
    checks = [('COPY.SPR', 'BNKXIOS.SPR')]
    if a.boot == '2':
        checks += [('CPM.SPR', 'BNKXIOS.SPR')]
    if big:
        checks += [('BIG.DAT', 'ZORK1.DAT')]
    if a.consoles > 1:
        checks += [('B.SPR', 'XDOS.SPR'), ('A.SPR', 'BNKBDOS.SPR')]
    ok = True
    for new, old in checks:
        x, y = read_file(part, new), read_file(part, old)
        if x is None or x != y:
            print('FAIL: %s is not a copy of %s' % (new, old))
            ok = False
    if read_file(part, 'DUMP.PRL') is not None:
        print('FAIL: DUMP.PRL was not erased')
        ok = False
    out = b.ser['A'].out.decode('latin1')
    boot = out[:out.index('Loading ')].replace('\r\n', '')
    if '\r' in boot or '\n' in boot:
        print('FAIL: a boot loader line does not end in CR LF')
        ok = False
    if 'ERROR' in out or 'Err' in out:
        print('FAIL: an error message on the console')
        ok = False
    if 'no tick' in out:
        print('FAIL: the XIOS saw no tick')
        ok = False
    src_ticks = b.rtc.ticks if a.ticksrc == 'rtc' else b.duart.ticks
    secs = b.cpu.cycles / CPU_HZ
    run_ticks = src_ticks - t_ticks0
    run_secs = (b.cpu.cycles - t_cyc0) / CPU_HZ
    rate = run_ticks / run_secs if run_secs else 0
    if abs(rate - a.ticks) > a.ticks * 0.05:
        print('FAIL: %d ticks in %.1f simulated s under MP/M (%.1f/s), expected %d/s'
              % (run_ticks, run_secs, rate, a.ticks))
        ok = False
    if b.ints - t_ints0 < run_ticks - 2:
        print('FAIL: only %d interrupts taken for %d ticks under MP/M'
              % (b.ints, run_ticks))
        ok = False
    if b.sys_bad:
        print('FAIL: %s' % b.sys_bad)
        ok = False
    print('%s: %d instructions, %.1f simulated s, %.1f ticks/s, %d interrupts, '
          '%d CF reads, %d CF writes, %d CF glitches, %.0f s'
          % ('PASS' if ok else 'FAIL', t.instr, secs, rate, b.ints,
             b.cf.reads, b.cf.writes, b.cf_glitches, time.time() - t0))
    return 0 if ok else 1


if __name__ == '__main__':
    sys.exit(main())

"""POLON 7880 board model for testing.

  - 8080 at 2.048 MHz (18.432 MHz crystal on the 8224, divided by 9)
  - MMU: 74x273 latch at port E0H + 74x157.  Latch bits 3..0 give A19..A16
    for 0000H..BFFFH, bits 7..4 for C000H..FFFFH.  A19 = 0 is the 512K
    EPROM (read only here), A19 = 1 the 512K RAM.
  - 8259 (ports 58H/59H): ICW1/ICW2/ICW4 and OCW1, 8080 CALL mode, level
    triggered.  Only auto EOI is modelled (the XIOS uses it).
  - M6242B RTC (ports 00H..0FH): CD/CE/CF, the STD.P period interrupt in
    interrupt mode on IR3 (through the 7406).
  - SCN2681 DUART (ports 60H..6FH, mirrored at 70H..7FH: CS_3 on the
    current IO board): channels A/B polled, the counter/timer
    in timer mode with the counter ready interrupt on IR2.
  - CF card (ports 30H..37H): ATA PIO, LBA, 8-bit data.
"""

import random
import sys
from i8080 import CPU, Trap   # noqa: F401  (Trap re-exported)

CPU_HZ = 2048000
DUART_X1 = 3686400


class Serial:
    def __init__(self, name):
        self.name = name
        self.out = bytearray()
        self.inq = bytearray()
        self.hold = 0          # instructions until the next input char

    def rx_ready(self):
        return bool(self.inq) and self.hold <= 0


class CF:
    def __init__(self, image):
        self.img = image
        self.regs = [0] * 8
        self.buf = None
        self.pos = 0
        self.mode = None
        self.reads = 0
        self.writes = 0
        self.err = 0
        self.wlba = 0
        # busy time, in status reads: (after a read command, after a
        # write's data); 0 = an ideal card that is never busy
        self.busy_rd = 0
        self.busy_wr = 0
        self.busy = 0
        self.rng = random.Random(1)

    def lba(self):
        r = self.regs
        return r[3] | (r[4] << 8) | (r[5] << 16) | ((r[6] & 0x0F) << 24)

    def inp(self, reg):
        if reg == 0:
            if self.mode == 'r' and self.buf is not None:
                v = self.buf[self.pos]
                self.pos += 1
                if self.pos >= 512:
                    self.mode = None
                return v
            return 0xFF
        if reg == 7:
            if self.busy:
                self.busy -= 1
                return 0x80
            st = 0x50
            if self.mode in ('r', 'w'):
                st |= 0x08
            if self.err:
                st |= 0x01
            return st
        if reg == 1:
            return 0x04 if self.err else 0
        return self.regs[reg]

    def out(self, reg, v):
        if reg == 0:
            if self.mode == 'w':
                self.buf[self.pos] = v
                self.pos += 1
                if self.pos >= 512:
                    off = self.wlba * 512
                    self.img[off:off + 512] = self.buf
                    self.writes += 1
                    self.mode = None
                    if self.busy_wr:
                        self.busy = self.rng.randrange(self.busy_wr + 1)
            return
        if reg == 7:
            self.err = 0
            if v == 0x20:
                l = self.lba()
                if (l + 1) * 512 > len(self.img) or (self.regs[6] & 0xE0) != 0xE0:
                    self.err = 1
                    return
                self.buf = bytearray(self.img[l * 512:(l + 1) * 512])
                self.pos = 0
                self.mode = 'r'
                self.reads += 1
                if self.busy_rd:
                    self.busy = self.rng.randrange(self.busy_rd + 1)
            elif v == 0xEC:                   # identify (boot loader)
                self.buf = bytearray(b' ' * 512)
                self.buf[54:54 + 12] = b'ISUMALET DC '   # byte-swapped
                self.pos = 0
                self.mode = 'r'
            elif v == 0x30:
                l = self.lba()
                if (l + 1) * 512 > len(self.img):
                    self.err = 1
                    return
                self.wlba = l
                self.buf = bytearray(512)
                self.pos = 0
                self.mode = 'w'
            return
        self.regs[reg] = v


class PIC8259:
    def __init__(self, board):
        self.board = board
        self.icw1 = None
        self.icw2 = 0
        self.icw4 = 0
        self.state = None
        self.imr = 0xFF

    def out(self, a0, v):
        if a0 == 0:
            if v & 0x10:                      # ICW1
                self.icw1 = v
                self.imr = 0
                self.state = 'icw2'
                if not v & 0x02:
                    self.board.bad('8259: cascade mode (ICW3) not modelled')
                if not v & 0x04:
                    self.board.bad('8259: call address interval 8 not modelled')
            return                            # OCW2 / OCW3: ignored
        if self.state == 'icw2':
            self.icw2 = v
            self.state = 'icw4' if self.icw1 & 0x01 else 'ready'
        elif self.state == 'icw4':
            self.icw4 = v
            self.state = 'ready'
            if not v & 0x02:
                self.board.bad('8259: no auto EOI (EOI is not modelled)')
            if v & 0x01:
                self.board.bad('8259: 8086 mode selected')
        else:
            self.imr = v                      # OCW1

    def inp(self, a0):
        return self.imr if a0 else 0

    def vector(self, lines):
        """CALL address for the highest priority unmasked request, or None."""
        if self.state != 'ready':
            return None
        req = lines & ~self.imr & 0xFF
        if not req:
            return None
        ir = (req & -req).bit_length() - 1
        return (self.icw2 << 8) | (self.icw1 & 0xE0) | (ir << 2)


class RTC6242:
    PERIODS = [CPU_HZ // 64, CPU_HZ, CPU_HZ * 60, CPU_HZ * 3600]

    def __init__(self, board, cf=0x04):
        self.board = board
        self.cd = 0
        self.ce = 0x01            # STD.P masked
        self.cf = cf
        self.irq = False
        self.acc = 0
        self.sec_acc = 0
        self.time = [6, 5, 4, 3, 2, 1, 2, 2, 2, 1, 6, 2, 2]   # 12:34:56 22.12.26
        self.ticks = 0

    def running(self):
        return not self.cf & 0x0B          # TEST, STOP, RESET

    def line(self):
        return self.irq and (self.ce & 0x02) and not (self.ce & 0x01)

    def clock(self, dt):
        if not self.running():
            return
        self.sec_acc += dt
        if self.sec_acc >= CPU_HZ:                 # seconds count (no carry
            self.sec_acc -= CPU_HZ                 # into the minutes)
            s = (self.time[1] * 10 + self.time[0] + 1) % 60
            self.time[0], self.time[1] = s % 10, s // 10
        self.acc += dt
        period = self.PERIODS[(self.ce >> 2) & 3]
        while self.acc >= period:
            self.acc -= period
            self.irq = True
            self.ticks += 1

    def inp(self, reg):
        if reg == 0x0D:
            return 0xF0 | self.cd | (0x04 if self.irq else 0)
        if reg == 0x0E:
            return 0xF0 | self.ce
        if reg == 0x0F:
            return 0xF0 | self.cf
        if reg < len(self.time):
            return 0xF0 | self.time[reg]
        return 0xFF

    def out(self, reg, v):
        v &= 0x0F
        if reg == 0x0D:
            if v & 0x08:
                self.board.bad('RTC: 30-second adjust written')
            if not v & 0x04:
                self.irq = False
            self.cd = v & 0x01
        elif reg == 0x0E:
            self.ce = v
            if not v & 0x02:
                self.board.bad('RTC: STD.P in pulse mode (not modelled)')
        elif reg == 0x0F:
            self.cf = v
        elif reg < len(self.time):
            self.time[reg] = v


class DUART2681:
    def __init__(self, board):
        self.board = board
        self.ser = {'A': Serial('A'), 'B': Serial('B')}
        self.acr = 0
        self.imr = 0
        self.ctur = 0
        self.ctlr = 0
        self.ct_running = False
        self.ct_ready = False
        self.acc = 0
        self.ticks = 0

    def isr(self):
        a, b = self.ser['A'], self.ser['B']
        return (0x01 | (0x02 if a.rx_ready() else 0) | (0x08 if self.ct_ready else 0)
                | 0x10 | (0x20 if b.rx_ready() else 0))

    def line(self):
        return bool(self.isr() & self.imr)

    def clock(self, dt):
        if not self.ct_running:
            return
        mode = (self.acr >> 4) & 7
        if mode not in (6, 7):
            return
        preload = (self.ctur << 8) | self.ctlr
        if preload < 2:
            return
        clk = DUART_X1 // 16 if mode == 7 else DUART_X1
        period = 2 * preload * CPU_HZ // clk
        self.acc += dt
        while self.acc >= period:
            self.acc -= period
            self.ct_ready = True
            self.ticks += 1

    def inp(self, reg, echo):
        if reg in (1, 9):                         # SRA / SRB
            s = self.ser['A' if reg == 1 else 'B']
            return 0x0C | (0x01 if s.rx_ready() else 0)
        if reg in (3, 0x0B):                      # RHRA / RHRB
            s = self.ser['A' if reg == 3 else 'B']
            if s.inq:
                v = s.inq.pop(0)
                s.hold = 3000
                return v
            return 0
        if reg == 5:
            return self.isr()
        if reg == 0x0E:                           # start counter
            self.ct_running = True
            self.acc = 0
            return 0xFF
        if reg == 0x0F:                           # stop counter
            self.ct_ready = False
            if ((self.acr >> 4) & 7) < 4:         # counter mode only: stop
                self.ct_running = False
            return 0xFF
        return 0xFF

    def out(self, reg, v, echo):
        if reg in (3, 0x0B):
            ch = 'A' if reg == 3 else 'B'
            self.ser[ch].out.append(v)
            if echo and ch == 'A' and v:
                sys.stdout.write(chr(v & 0x7F))
                sys.stdout.flush()
        elif reg == 4:
            self.acr = v
        elif reg == 5:
            self.imr = v
        elif reg == 6:
            self.ctur = v
        elif reg == 7:
            self.ctlr = v


class Board:
    def __init__(self, cfimage, echo=True, rtc_cf=0x04, eprom=b'', ramseed=0):
        # EPROM, then RAM with random contents as after power-up
        self.mem = (bytearray(eprom.ljust(0x80000, b'\xFF'))
                    + random.Random(ramseed).randbytes(0x80000))
        self.latch = 0x00
        self.off_lo = 0
        self.off_hi = 0
        self.set_latch(0x00)
        self.cf = CF(cfimage)
        # board fault model: an IN from the CF card right before an
        # interrupt is acknowledged reads 00H, once in cf_glitch times
        # (0 = off); hwtest/cftest.asm shows it on the real board
        self.cf_glitch = 0
        self.cf_in = False
        self.cf_glitches = 0
        self.glitch_rng = random.Random(2)
        self.pic = PIC8259(self)
        self.rtc = RTC6242(self, rtc_cf)
        self.duart = DUART2681(self)
        self.ser = self.duart.ser
        self.cpu = CPU(self)
        self.echo = echo
        self.sys_bad = []
        self.eprom_writes = 0
        self.ints = 0

    def bad(self, msg):
        if msg not in self.sys_bad:
            self.sys_bad.append(msg)

    @property
    def ticks(self):
        return self.rtc.ticks + self.duart.ticks

    # ---------------- MMU
    def set_latch(self, v):
        self.latch = v
        self.off_lo = (v & 0x0F) << 16
        self.off_hi = (v >> 4) << 16

    def rd(self, a):
        if a < 0xC000:
            return self.mem[self.off_lo | a]
        return self.mem[self.off_hi | a]

    def wr(self, a, v):
        p = (self.off_lo | a) if a < 0xC000 else (self.off_hi | a)
        if p < 0x80000:
            self.eprom_writes += 1
            self.bad('write to EPROM (latch %02XH, address %04XH)' % (self.latch, a))
            return
        self.mem[p] = v

    # ---------------- I/O
    def inp(self, port):
        if port < 0x10:
            return self.rtc.inp(port)
        if 0x30 <= port <= 0x37:
            self.cf_in = True                   # for the fault model in run()
            return self.cf.inp(port - 0x30)
        if 0x60 <= port <= 0x7F:
            return self.duart.inp(port & 0x0F, self.echo)
        if port in (0x58, 0x59):
            return self.pic.inp(port - 0x58)
        return 0xFF

    def out(self, port, v):
        if port < 0x10:
            self.rtc.out(port, v)
        elif 0x30 <= port <= 0x37:
            self.cf.out(port - 0x30, v)
        elif 0x60 <= port <= 0x7F:
            self.duart.out(port & 0x0F, v, self.echo)
        elif port in (0x58, 0x59):
            self.pic.out(port - 0x58, v)
        elif port == 0xE0:
            if (v >> 4) != 8:
                self.bad('MMU: common area moved (latch %02XH)' % v)
            self.set_latch(v)

    # ---------------- run
    def run(self, n):
        cpu = self.cpu
        rtc, duart, pic = self.rtc, self.duart, self.pic
        sers = list(self.ser.values())
        step = cpu.step
        for _ in range(n):
            c0 = cpu.cycles
            self.cf_in = False
            step()
            dt = cpu.cycles - c0
            for s in sers:
                if s.hold > 0:
                    s.hold -= 1
            rtc.clock(dt)
            duart.clock(dt)
            if cpu.ei_pending:
                cpu.ei_pending = False
                continue
            if cpu.inte:
                lines = (0x08 if rtc.line() else 0) | (0x04 if duart.line() else 0)
                if lines:
                    addr = pic.vector(lines)
                    if addr is not None:
                        if (self.cf_in and self.cf_glitch and cpu.r[7]
                                and self.glitch_rng.randrange(self.cf_glitch) == 0):
                            cpu.r[7] = 0
                            self.cf_glitches += 1
                        self.ints += 1
                        cpu.interrupt(addr)

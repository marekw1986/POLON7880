"""Intel 8080 CPU core for testing (documented instruction set).

The bus object provides rd(addr), wr(addr, val), inp(port) and
out(port, val).  Opcodes the 8080 does not document (the Z80 prefixes and
the duplicate NOP/JMP/CALL/RET encodings) raise Trap: the code under test
must be plain 8080 code.  Cycle counts are the 8080 state counts.
"""

CY, P, AC, Z, S = 0x01, 0x04, 0x10, 0x40, 0x80

SZP = [0] * 256
for _i in range(256):
    _f = (S if _i & 0x80 else 0) | (Z if _i == 0 else 0)
    if bin(_i).count('1') % 2 == 0:
        _f |= P
    SZP[_i] = _f


class Trap(Exception):
    pass


class CPU:
    # register indices as encoded in the opcodes
    B_, C_, D_, E_, H_, L_, M_, A_ = range(8)

    def __init__(self, bus):
        self.bus = bus
        self.r = [0] * 8          # B C D E H L (unused) A
        self.f = 0x02
        self.sp = 0
        self.pc = 0
        self.inte = False
        self.ei_pending = False
        self.halted = False
        self.cycles = 0
        self.ops = [self._bad] * 256
        self._build()

    # ---------------- helpers
    def hl(self):
        return (self.r[4] << 8) | self.r[5]

    def get(self, i):
        if i == 6:
            return self.bus.rd((self.r[4] << 8) | self.r[5])
        return self.r[i]

    def put(self, i, v):
        if i == 6:
            self.bus.wr((self.r[4] << 8) | self.r[5], v)
        else:
            self.r[i] = v

    def fetch(self):
        v = self.bus.rd(self.pc)
        self.pc = (self.pc + 1) & 0xFFFF
        return v

    def fetchw(self):
        rd = self.bus.rd
        pc = self.pc
        v = rd(pc) | (rd((pc + 1) & 0xFFFF) << 8)
        self.pc = (pc + 2) & 0xFFFF
        return v

    def push(self, v):
        sp = (self.sp - 1) & 0xFFFF
        self.bus.wr(sp, v >> 8)
        sp = (sp - 1) & 0xFFFF
        self.bus.wr(sp, v & 0xFF)
        self.sp = sp

    def pop(self):
        rd = self.bus.rd
        sp = self.sp
        v = rd(sp) | (rd((sp + 1) & 0xFFFF) << 8)
        self.sp = (sp + 2) & 0xFFFF
        return v

    def get_rp(self, p):          # BC DE HL SP
        r = self.r
        if p == 0:
            return (r[0] << 8) | r[1]
        if p == 1:
            return (r[2] << 8) | r[3]
        if p == 2:
            return (r[4] << 8) | r[5]
        return self.sp

    def set_rp(self, p, v):
        v &= 0xFFFF
        r = self.r
        if p == 0:
            r[0], r[1] = v >> 8, v & 0xFF
        elif p == 1:
            r[2], r[3] = v >> 8, v & 0xFF
        elif p == 2:
            r[4], r[5] = v >> 8, v & 0xFF
        else:
            self.sp = v

    def cond(self, c):
        f = self.f
        if c == 0: return not f & Z
        if c == 1: return bool(f & Z)
        if c == 2: return not f & CY
        if c == 3: return bool(f & CY)
        if c == 4: return not f & P
        if c == 5: return bool(f & P)
        if c == 6: return not f & S
        return bool(f & S)

    # ---------------- ALU
    def alu(self, op, v):
        a = self.r[7]
        if op == 0 or op == 1:                      # ADD, ADC
            c = (self.f & CY) if op == 1 else 0
            res = a + v + c
            f = SZP[res & 0xFF] | (CY if res > 0xFF else 0)
            if (a & 0x0F) + (v & 0x0F) + c > 0x0F:
                f |= AC
            self.r[7] = res & 0xFF
        elif op == 2 or op == 3 or op == 7:         # SUB, SBB, CMP
            b = (self.f & CY) if op == 3 else 0
            res = a + (~v & 0xFF) + (1 - b)
            f = SZP[res & 0xFF] | (0 if res > 0xFF else CY)
            if (a & 0x0F) + (~v & 0x0F) + (1 - b) > 0x0F:
                f |= AC
            if op != 7:
                self.r[7] = res & 0xFF
        elif op == 4:                               # ANA
            res = a & v
            f = SZP[res] | (AC if (a | v) & 0x08 else 0)
            self.r[7] = res
        elif op == 5:                               # XRA
            res = a ^ v
            f = SZP[res]
            self.r[7] = res
        else:                                       # ORA
            res = a | v
            f = SZP[res]
            self.r[7] = res
        self.f = f | 0x02

    # ---------------- instruction table
    def _bad(self):
        op = self.bus.rd((self.pc - 1) & 0xFFFF)
        raise Trap('non-8080 opcode %02XH at %04XH' % (op, (self.pc - 1) & 0xFFFF))

    def _build(self):
        ops = self.ops

        def op_nop():
            self.cycles += 4
        ops[0x00] = op_nop

        # MOV / HLT
        for d in range(8):
            for s in range(8):
                code = 0x40 | (d << 3) | s
                if code == 0x76:
                    continue
                if d == 6 or s == 6:
                    def f(d=d, s=s):
                        self.put(d, self.get(s))
                        self.cycles += 7
                else:
                    def f(d=d, s=s):
                        r = self.r
                        r[d] = r[s]
                        self.cycles += 5
                ops[code] = f

        def op_hlt():
            self.halted = True
            self.cycles += 7
        ops[0x76] = op_hlt

        # MVI, INR, DCR
        for d in range(8):
            def mvi(d=d):
                self.put(d, self.fetch())
                self.cycles += 10 if d == 6 else 7
            ops[0x06 | (d << 3)] = mvi

            def inr(d=d):
                v = (self.get(d) + 1) & 0xFF
                self.put(d, v)
                self.f = (self.f & CY) | SZP[v] | (AC if (v & 0x0F) == 0 else 0) | 0x02
                self.cycles += 10 if d == 6 else 5
            ops[0x04 | (d << 3)] = inr

            def dcr(d=d):
                v = (self.get(d) - 1) & 0xFF
                self.put(d, v)
                self.f = (self.f & CY) | SZP[v] | (0 if (v & 0x0F) == 0x0F else AC) | 0x02
                self.cycles += 10 if d == 6 else 5
            ops[0x05 | (d << 3)] = dcr

        # register pair group
        for p in range(4):
            def lxi(p=p):
                self.set_rp(p, self.fetchw())
                self.cycles += 10
            ops[0x01 | (p << 4)] = lxi

            def inx(p=p):
                self.set_rp(p, self.get_rp(p) + 1)
                self.cycles += 5
            ops[0x03 | (p << 4)] = inx

            def dcx(p=p):
                self.set_rp(p, self.get_rp(p) - 1)
                self.cycles += 5
            ops[0x0B | (p << 4)] = dcx

            def dad(p=p):
                res = self.hl() + self.get_rp(p)
                self.f = (self.f & ~CY & 0xFF) | (CY if res > 0xFFFF else 0)
                self.set_rp(2, res)
                self.cycles += 10
            ops[0x09 | (p << 4)] = dad

            def push(p=p):
                if p == 3:
                    self.push((self.r[7] << 8) | ((self.f & 0xD5) | 0x02))
                else:
                    self.push(self.get_rp(p))
                self.cycles += 11
            ops[0xC5 | (p << 4)] = push

            def pop(p=p):
                v = self.pop()
                if p == 3:
                    self.r[7] = v >> 8
                    self.f = (v & 0xD5) | 0x02
                else:
                    self.set_rp(p, v)
                self.cycles += 10
            ops[0xC1 | (p << 4)] = pop

        def stax_b():
            self.bus.wr(self.get_rp(0), self.r[7]); self.cycles += 7
        def stax_d():
            self.bus.wr(self.get_rp(1), self.r[7]); self.cycles += 7
        def ldax_b():
            self.r[7] = self.bus.rd(self.get_rp(0)); self.cycles += 7
        def ldax_d():
            self.r[7] = self.bus.rd(self.get_rp(1)); self.cycles += 7
        ops[0x02], ops[0x12], ops[0x0A], ops[0x1A] = stax_b, stax_d, ldax_b, ldax_d

        def shld():
            a = self.fetchw()
            self.bus.wr(a, self.r[5])
            self.bus.wr((a + 1) & 0xFFFF, self.r[4])
            self.cycles += 16
        def lhld():
            a = self.fetchw()
            self.r[5] = self.bus.rd(a)
            self.r[4] = self.bus.rd((a + 1) & 0xFFFF)
            self.cycles += 16
        def sta():
            self.bus.wr(self.fetchw(), self.r[7]); self.cycles += 13
        def lda():
            self.r[7] = self.bus.rd(self.fetchw()); self.cycles += 13
        ops[0x22], ops[0x2A], ops[0x32], ops[0x3A] = shld, lhld, sta, lda

        # rotates and specials
        def rlc():
            a = self.r[7]
            c = a >> 7
            self.r[7] = ((a << 1) | c) & 0xFF
            self.f = (self.f & ~CY & 0xFF) | c
            self.cycles += 4
        def rrc():
            a = self.r[7]
            c = a & 1
            self.r[7] = (a >> 1) | (c << 7)
            self.f = (self.f & ~CY & 0xFF) | c
            self.cycles += 4
        def ral():
            a = self.r[7]
            self.r[7] = ((a << 1) | (self.f & CY)) & 0xFF
            self.f = (self.f & ~CY & 0xFF) | (a >> 7)
            self.cycles += 4
        def rar():
            a = self.r[7]
            self.r[7] = (a >> 1) | ((self.f & CY) << 7)
            self.f = (self.f & ~CY & 0xFF) | (a & 1)
            self.cycles += 4
        def daa():
            a = self.r[7]
            cy = self.f & CY
            add = 0
            if (a & 0x0F) > 9 or self.f & AC:
                add = 0x06
            if a > 0x99 or cy:
                add |= 0x60
                cy = CY
            res = a + add
            ac = AC if (a & 0x0F) + (add & 0x0F) > 0x0F else 0
            self.r[7] = res & 0xFF
            self.f = SZP[res & 0xFF] | cy | ac | 0x02
            self.cycles += 4
        def cma():
            self.r[7] ^= 0xFF; self.cycles += 4
        def stc():
            self.f |= CY; self.cycles += 4
        def cmc():
            self.f ^= CY; self.cycles += 4
        ops[0x07], ops[0x0F], ops[0x17], ops[0x1F] = rlc, rrc, ral, rar
        ops[0x27], ops[0x2F], ops[0x37], ops[0x3F] = daa, cma, stc, cmc

        # ALU register / immediate
        for o in range(8):
            for s in range(8):
                def f(o=o, s=s):
                    self.alu(o, self.get(s))
                    self.cycles += 7 if s == 6 else 4
                ops[0x80 | (o << 3) | s] = f

            def fi(o=o):
                self.alu(o, self.fetch())
                self.cycles += 7
            ops[0xC6 | (o << 3)] = fi

        # jumps, calls, returns
        for c in range(8):
            def rcc(c=c):
                if self.cond(c):
                    self.pc = self.pop()
                    self.cycles += 11
                else:
                    self.cycles += 5
            ops[0xC0 | (c << 3)] = rcc

            def jcc(c=c):
                a = self.fetchw()
                if self.cond(c):
                    self.pc = a
                self.cycles += 10
            ops[0xC2 | (c << 3)] = jcc

            def ccc(c=c):
                a = self.fetchw()
                if self.cond(c):
                    self.push(self.pc)
                    self.pc = a
                    self.cycles += 17
                else:
                    self.cycles += 11
            ops[0xC4 | (c << 3)] = ccc

            def rst(c=c):
                self.push(self.pc)
                self.pc = c * 8
                self.cycles += 11
            ops[0xC7 | (c << 3)] = rst

        def jmp():
            self.pc = self.fetchw(); self.cycles += 10
        def call():
            a = self.fetchw()
            self.push(self.pc)
            self.pc = a
            self.cycles += 17
        def ret():
            self.pc = self.pop(); self.cycles += 10
        ops[0xC3], ops[0xCD], ops[0xC9] = jmp, call, ret

        def out():
            self.bus.out(self.fetch(), self.r[7]); self.cycles += 10
        def inp():
            self.r[7] = self.bus.inp(self.fetch()) & 0xFF; self.cycles += 10
        ops[0xD3], ops[0xDB] = out, inp

        def xthl():
            v = self.pop()
            self.push(self.hl())
            self.set_rp(2, v)
            self.cycles += 18
        def pchl():
            self.pc = self.hl(); self.cycles += 5
        def xchg():
            r = self.r
            r[2], r[3], r[4], r[5] = r[4], r[5], r[2], r[3]
            self.cycles += 4
        def sphl():
            self.sp = self.hl(); self.cycles += 5
        def di():
            self.inte = False; self.ei_pending = False; self.cycles += 4
        def ei():
            self.inte = True; self.ei_pending = True; self.cycles += 4
        ops[0xE3], ops[0xE9], ops[0xEB], ops[0xF9] = xthl, pchl, xchg, sphl
        ops[0xF3], ops[0xFB] = di, ei

    # ---------------- execution
    def step(self):
        if self.halted:
            self.cycles += 4
            return
        op = self.bus.rd(self.pc)
        self.pc = (self.pc + 1) & 0xFFFF
        self.ops[op]()

    def interrupt(self, addr):
        """Accept an interrupt that supplies CALL addr (8259 in 8080 mode)."""
        self.halted = False
        self.inte = False
        self.push(self.pc)
        self.pc = addr
        self.cycles += 17

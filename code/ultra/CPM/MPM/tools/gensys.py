#!/usr/bin/env python3
"""gensys.py - host-side MP/M II system generator.

Builds MPM.SYS (and SYSTEM.DAT) from the MP/M II SPR/RSP/BRS modules,
the way Digital Research's GENSYS.COM (MPMLDR/GENSYS.PLM + LDRLWR.ASM,
V2.0 source, V2.1 binary) does it, but non-interactively: the answers
GENSYS would ask for come from a configuration file.

The procedure follows GENSYS.PLM step by step:

  * the system data page, TMPD.DAT, USERSYS.STK and the XIOS jump table
    page are allocated from the top page down;
  * RESBDOS, XDOS, the RSPs, the XIOS, BNKBDOS, BNKXDOS, TMP and the BRSs
    are each placed directly below the previous one, relocated by their
    base page and written to MPM.SYS "top down" (highest 128-byte record
    first), exactly as LDRLWR's Fx$Wr does;
  * the inter-module links are patched in (RESBDOS -> XDOS, XDOS/RESBDOS
    -> the XIOS COMMONBASE vector, SYSDAT address, RSP/BRS lists, ...);
  * LCKLSTS.DAT and CONSOLE.DAT are reserved below the last module and the
    memory segment table is filled in.

Usage:
  gensys.py -c gensys.cfg -d <dir with SPR/RSP/BRS> -o MPM.SYS
            [--system-dat SYSTEM.DAT] [--loader MPMLDR.COM]
            [--set key=value ...] [--map]

See gensys.cfg for the configuration keys.
"""

import argparse
import sys
from pathlib import Path

# ---------------------------------------------------------------------------
# GENSYS.PLM default system data page (V2.0 source).  Only the bytes that
# GENSYS does not overwrite from its answers actually matter.
# ---------------------------------------------------------------------------


def default_system_data():
    d = bytearray(256)
    d[0] = 0xFF   # mem top
    d[1] = 4      # consoles
    d[2] = 6      # breakpoint RST
    d[3] = 0xFF   # user stacks
    d[4] = 0xFF   # bank switched
    d[5] = 0xFF   # Z80
    d[6] = 0xFF   # banked BDOS
    d[15] = 4     # max mem seg
    for i in range(8):
        d[16 + 4 * i:20 + 4 * i] = bytes((0, 0xC0, 0, i))
    d[122] = 60   # ticks/sec
    d[123] = 1    # system drive (A:)
    d[124] = 0xC0  # common base
    d[144:181] = b'COPYRIGHT (C) 1981, DIGITAL RESEARCH '
    d[181:187] = b'654321'
    d[187] = 16   # max locked records/process
    d[188] = 16   # max open files/process
    d[193] = 32   # total locked records
    d[194] = 32   # total open files
    d[195] = 0xFF  # dayfile
    d[196] = 1    # temp drive
    d[197] = 1    # printers
    return d


COPYRIGHT = b'COPYRIGHT (C) 1981, DIGITAL RESEARCH '


class GensysError(Exception):
    pass


def w16(buf, off, val):
    buf[off] = val & 0xFF
    buf[off + 1] = (val >> 8) & 0xFF


def r16(buf, off):
    return buf[off] | (buf[off + 1] << 8)


# ---------------------------------------------------------------------------
# Configuration
# ---------------------------------------------------------------------------

BOOL_KEYS = {'user_stacks', 'z80', 'bank_switched', 'dayfile',
             'compat_attributes', 'use_system_dat'}
HEX_KEYS = {'mem_top', 'brkpt_rst', 'common_base'}
DEC_KEYS = {'consoles', 'printers', 'ticks', 'max_locked', 'total_locked',
            'max_open', 'total_open', 'user_segments'}
DRIVE_KEYS = {'system_drive', 'temp_drive'}
LIST_KEYS = {'rsps'}
ALL_KEYS = BOOL_KEYS | HEX_KEYS | DEC_KEYS | DRIVE_KEYS | LIST_KEYS | {'segment'}


def parse_bool(v):
    v = v.strip().upper()
    if v in ('Y', 'YES', 'TRUE', '1', 'ON'):
        return True
    if v in ('N', 'NO', 'FALSE', '0', 'OFF'):
        return False
    raise GensysError('bad boolean value %r' % v)


def parse_num(v, base):
    v = v.strip()
    if v.startswith('#'):
        return int(v[1:], 10)
    if v.lower().startswith('0x'):
        return int(v[2:], 16)
    if base == 16 and v.upper().endswith('H'):
        v = v[:-1]
    return int(v, base)


def parse_config(lines, cfg=None):
    if cfg is None:
        cfg = {'segment': []}
    for lineno, raw in enumerate(lines, 1):
        # full-line comments start with '#' or ';'; ';' also starts an
        # inline comment ('#' is the decimal prefix in values)
        line = raw.split(';', 1)[0].strip()
        if not line or line.startswith('#'):
            continue
        if '=' not in line:
            raise GensysError('line %d: expected key = value' % lineno)
        key, val = (s.strip() for s in line.split('=', 1))
        key = key.lower()
        if key not in ALL_KEYS:
            raise GensysError('line %d: unknown key %r' % (lineno, key))
        if key == 'segment':
            if val.lower() == 'auto':
                cfg['segment'] = 'auto'
            else:
                parts = [parse_num(p, 16) for p in val.split(',')]
                if len(parts) != 4:
                    raise GensysError('line %d: segment = base,size,attrib,bank' % lineno)
                if cfg['segment'] == 'auto':
                    cfg['segment'] = []
                cfg['segment'].append(parts)
        elif key in BOOL_KEYS:
            cfg[key] = parse_bool(val)
        elif key in HEX_KEYS:
            cfg[key] = parse_num(val, 16)
        elif key in DEC_KEYS:
            cfg[key] = parse_num(val, 10)
        elif key in DRIVE_KEYS:
            v = val.strip().rstrip(':').upper()
            if len(v) != 1 or not 'A' <= v <= 'P':
                raise GensysError('line %d: bad drive %r' % (lineno, val))
            cfg[key] = ord(v) - ord('A') + 1
        elif key in LIST_KEYS:
            cfg[key] = [n.upper() for n in val.replace(',', ' ').split()]
    return cfg


# ---------------------------------------------------------------------------
# SPR / RSP / BRS modules
# ---------------------------------------------------------------------------

class Module:
    def __init__(self, path):
        self.path = Path(path)
        data = self.path.read_bytes()
        if len(data) < 256:
            raise GensysError('%s: too short for a page relocatable file' % path)
        self.psize = r16(data, 1)
        self.dsize = r16(data, 4)
        self.nrec = (self.psize + 127) // 128
        need = 256 + self.psize + (self.psize + 7) // 8
        if len(data) < need:
            raise GensysError('%s: truncated (need %d bytes, have %d)'
                              % (path, need, len(data)))
        # GENSYS reads whole 128-byte records into its buffer; the part of
        # the last record beyond psize (start of the bit map) is written out
        # unrelocated, so keep it to produce the same file as GENSYS.
        img = bytearray(data[256:256 + self.nrec * 128])
        img.extend(bytes(self.nrec * 128 - len(img)))
        self.image = img
        self.bitmap = data[256 + self.psize:256 + self.psize + (self.psize + 7) // 8]
        self.base = None

    @property
    def pages(self):
        return (self.psize + self.dsize + 255) >> 8

    def relocate(self, page):
        self.base = page
        for i in range(self.psize):
            if self.bitmap[i >> 3] & (0x80 >> (i & 7)):
                self.image[i] = (self.image[i] + page) & 0xFF

    def records_topdown(self):
        """Records as LDRLWR Fx$Wr writes them: data (buffer) area first,
        then the code, an even number of records, highest record first."""
        out = []
        nbuf = ((self.dsize + 255) >> 8) * 2 if self.dsize else 0
        out.extend(bytes(128) for _ in range(nbuf))
        recs = [bytes(self.image[i * 128:(i + 1) * 128]) for i in range(self.nrec)]
        if self.nrec & 1:
            recs.append(bytes(128))
        out.extend(reversed(recs))
        return out


# ---------------------------------------------------------------------------
# The generator
# ---------------------------------------------------------------------------

class Gensys:
    def __init__(self, cfg, moddir, copyright43=None, system_dat=None, log=print):
        self.cfg = cfg
        self.dir = Path(moddir)
        self.log = log
        self.records = []
        self.map = []
        sd = None
        if cfg.get('use_system_dat', False) and system_dat and Path(system_dat).exists():
            sd = bytearray(Path(system_dat).read_bytes()[:256])
            if len(sd) != 256:
                raise GensysError('%s: not a 256-byte SYSTEM.DAT' % system_dat)
        self.sd = sd if sd is not None else default_system_data()
        if copyright43 is not None:
            self.copyright43 = copyright43
        else:
            self.copyright43 = COPYRIGHT + b'654321'

    # ---- helpers ----------------------------------------------------------
    def find(self, name, ext):
        for cand in (name + '.' + ext, (name + '.' + ext).lower()):
            p = self.dir / cand
            if p.exists():
                return p
        for p in self.dir.iterdir():
            if p.name.upper() == (name + '.' + ext).upper():
                return p
        raise GensysError('%s.%s not found in %s' % (name, ext, self.dir))

    def entry(self, name, base_page, npages):
        self.map.append((name, base_page, npages))

    def load(self, name, ext):
        m = Module(self.find(name, ext))
        prev_top = self.cur_base
        self.cur_base = self.cur_base - m.pages
        if self.cur_base < 0:
            raise GensysError('%s.%s does not fit below %02X00H' % (name, ext, prev_top))
        m.relocate(self.cur_base)
        self.entry('%-8s%s' % (name, ext), self.cur_base, prev_top - self.cur_base)
        return m

    def write(self, m):
        recs = m.records_topdown()
        if len(recs) != m.pages * 2:
            self.log('warning: %s: %d records written for %d pages; GENSYS '
                     'would misplace the modules below it' % (m.path.name, len(recs), m.pages))
        self.records.extend(recs)

    # ---- configuration -> system data page (setup$system$dat) -------------
    def setup_system_dat(self):
        sd, c = self.sd, self.cfg
        sd[144:187] = self.copyright43
        if 'mem_top' in c: sd[0] = c['mem_top']
        if 'consoles' in c: sd[1] = c['consoles']
        if 'printers' in c: sd[197] = c['printers']
        if 'brkpt_rst' in c: sd[2] = c['brkpt_rst']
        if 'user_stacks' in c: sd[3] = 0xFF if c['user_stacks'] else 0
        if 'z80' in c: sd[5] = 0xFF if c['z80'] else 0
        if 'ticks' in c: sd[122] = c['ticks']
        if 'system_drive' in c: sd[123] = c['system_drive']
        if 'temp_drive' in c: sd[196] = c['temp_drive']
        if 'max_locked' in c: sd[187] = c['max_locked']
        if 'total_locked' in c: sd[193] = c['total_locked']
        if 'max_open' in c: sd[188] = c['max_open']
        if 'total_open' in c: sd[194] = c['total_open']
        if 'bank_switched' in c: sd[4] = 0xFF if c['bank_switched'] else 0
        if 'dayfile' in c: sd[195] = 0xFF if c['dayfile'] else 0
        if 'compat_attributes' in c: sd[96] = 0xFF if c['compat_attributes'] else 0

        if sd[1] > 16:
            raise GensysError('at most 16 consoles')
        if sd[187] > sd[193] or sd[188] > sd[194]:
            raise GensysError('per-process lock/open limits exceed the system totals')

        total_list_items = sd[193] + sd[194]
        w16(sd, 189, total_list_items)

        # number of user memory segments (GENSYS keeps nmb$mem$seg-1 while asking)
        nmb_user = sd[15] - 1
        if 'user_segments' in c:
            nmb_user = c['user_segments']
        if not 1 <= nmb_user <= 7:
            raise GensysError('number of user memory segments must be 1..7')
        self.nmb_user = nmb_user
        sd[15] = nmb_user

        if sd[4]:
            if 'common_base' in c:
                sd[124] = c['common_base']
        else:
            sd[124] = 0
        sd[6] = 0xFF  # banked BDOS is always used

        mem_top = sd[0]
        nmb_cns = sd[1]
        if mem_top != 0xFF:
            self.entry('RESERVED', mem_top + 1, 0xFF - mem_top)
        self.entry('SYSTEM  DAT', mem_top, 1)
        i = mem_top
        if nmb_cns:
            i -= 1
            if nmb_cns > 4:
                i -= 1
            sd[243] = i
            self.entry('TMPD    DAT', i, (nmb_cns + 3) >> 2)
        if sd[3]:
            for j in range(nmb_user):
                w16(sd, 80 + 2 * j, i * 256 - j * 64)
            i -= 1
            if nmb_user > 4:
                i -= 1
            self.entry('USERSYS STK', i, (nmb_user + 3) >> 2)
        sd[7] = i - 1
        self.entry('XIOSJMP TBL', i - 1, 1)
        self.cur_base = i - 1
        self.sysdatadr = mem_top * 256

    # ---- main (the body of GENSYS.PLM's start: label) ---------------------
    def run(self):
        sd = self.sd
        self.setup_system_dat()
        mem_top = sd[0]
        bank_switched = sd[4] != 0
        common_base = sd[124]
        nmb_cns = sd[1]

        # write$preamble: zeroed records for the pages above cur$base
        self.records = [bytes(128) for _ in range((mem_top - self.cur_base + 1) * 2)]

        # RESBDOS
        m = self.load('RESBDOS', 'SPR')
        sd[8] = self.cur_base
        self.write(m)
        resbdos009 = bytes(m.image[9:12])
        resbdos012 = bytes(m.image[12:18])

        # XDOS
        m = self.load('XDOS', 'SPR')
        sd[11] = self.cur_base
        m.image[9:12] = resbdos009
        w16(m.image, 12, self.sysdatadr)
        self.write(m)
        xdos003 = bytes(m.image[3:9])
        cmn_xdos_record = len(self.records) - 1

        # resident system processes
        sd[125] = 0
        sd[248] = 0
        w16(sd, 254, 0)
        w16(sd, 250, 0)
        sd[12] = 0
        sd[249] = 0
        brsps = []
        for name in self.cfg.get('rsps', []):
            m = self.load(name, 'RSP')
            sd[12] = self.cur_base
            if self.cur_base < common_base:
                raise GensysError('RSP %s extends below the common base' % name)
            w16(m.image, 0, r16(sd, 254))       # link to previous RSP
            w16(sd, 254, self.cur_base * 256)  # rspl = this RSP
            self.write(m)
            sd[125] += 1
            if m.image[2 + 15] == 0:            # rsp.memseg = 0: banked RSP
                pdname = bytes(m.image[2 + 6:2 + 14])
                nm = bytes((ch & 0x7F) - (0x20 if 0x61 <= (ch & 0x7F) <= 0x7A else 0)
                           for ch in pdname)
                brsps.append({'record': len(self.records) - 1,
                              'base': self.cur_base * 256,
                              'name': nm.decode('ascii').strip()})
                sd[248] += 1
        sd[12] = self.cur_base

        # XIOS
        m = self.load('BNKXIOS' if bank_switched else 'RESXIOS', 'SPR')
        sd[13] = self.cur_base
        act_xios_common_base = r16(m.image, 1)
        if act_xios_common_base < common_base * 256:
            raise GensysError('XIOS common base %04XH is below the actual common '
                              'base %02X00H (the XIOS common part is too big, or '
                              'too much is configured above the common base)'
                              % (act_xios_common_base, common_base))
        off = act_xios_common_base - self.cur_base * 256
        m.image[off + 3:off + 9] = resbdos012     # SWTUSER, SWTSYS
        m.image[off + 9:off + 15] = xdos003       # PDISP, XDOS
        w16(m.image, off + 15, self.sysdatadr)   # SYSDAT
        bnkxios000 = bytes(m.image[0:256]) + bytes(max(0, 256 - len(m.image)))
        self.write(m)
        self.xios_common_base = act_xios_common_base

        # BNKBDOS
        m = self.load('BNKBDOS', 'SPR')
        sd[14] = self.cur_base
        self.write(m)

        # BNKXDOS
        m = self.load('BNKXDOS', 'SPR')
        sd[242] = self.cur_base
        w16(m.image, 0, self.sysdatadr)
        w16(m.image, 2, 0)                      # cmn$buffer$adr (never set)
        self.write(m)
        cmn_xdos_jmp_tbl = bytes(m.image[4:44])

        # TMP
        if nmb_cns:
            m = self.load('TMP', 'SPR')
            sd[247] = self.cur_base
            w16(m.image, 0, self.sysdatadr)
            self.write(m)

        # banked parts of the RSPs
        for b in brsps:
            m = self.load(b['name'], 'BRS')
            sd[249] = self.cur_base
            b['stkptr'] = r16(m.image, 2)
            w16(m.image, 0, b['base'])
            w16(m.image, 2, r16(sd, 250))
            w16(sd, 250, self.cur_base * 256)
            self.write(m)
        for b in brsps:
            rec = bytearray(self.records[b['record']])
            w16(rec, 6, b['stkptr'])               # rsp.stkptr
            self.records[b['record']] = bytes(rec)

        # setup$mem$seg$tbl
        top = self.cur_base
        self.cur_base -= (r16(sd, 189) * 10 + 255) >> 8
        self.entry('LCKLSTS DAT', self.cur_base, top - self.cur_base)
        w16(sd, 191, self.cur_base * 256)
        if nmb_cns:
            top = self.cur_base
            self.cur_base -= nmb_cns
            self.entry('CONSOLE DAT', self.cur_base, top - self.cur_base)
            sd[244] = self.cur_base
        if self.cur_base < 0:
            raise GensysError('the system does not fit in memory')
        sys_base = self.cur_base
        sd[16:20] = bytes((sys_base, 0x100 - sys_base, 0x80, 0))
        nmb_seg = self.nmb_user + 1
        sd[15] = nmb_seg

        segs = self.cfg.get('segment', [])
        if segs == 'auto' or not segs:
            if bank_switched:
                segs = [[0, common_base, 0, n] for n in range(1, self.nmb_user + 1)]
            else:
                raise GensysError('segments must be given for a non-banked system')
        if len(segs) != self.nmb_user:
            raise GensysError('%d user memory segments configured, %d given'
                              % (self.nmb_user, len(segs)))
        # memory bit map: one bit per page and bank, as in GENSYS
        used = set()
        if bank_switched:
            for bank in range(1, 8):
                for p in range(common_base, 0x100):
                    used.add((bank, p))
        for p in range(sys_base, 0x100):
            used.add((0, p))
        for idx, (base, size, attrib, bank) in enumerate(segs):
            if not bank_switched:
                bank = 0
            if size == 0:
                raise GensysError('segment %d: zero length' % (idx + 1))
            if base + size > 0x100:
                raise GensysError('segment %d: extends past FFFFH' % (idx + 1))
            if not attrib & 0x80:
                clash = [p for p in range(base, base + size) if (bank, p) in used]
                if clash:
                    raise GensysError('segment %d (%02X,%02X,%02X,%02X): memory '
                                      'conflict at page %02XH'
                                      % (idx + 1, base, size, attrib, bank, clash[0]))
            for p in range(base, base + size):
                used.add((bank, p))
            sd[20 + 4 * idx:24 + 4 * idx] = bytes((base, size, attrib, bank))

        # write$system$dat
        w16(sd, 120, len(self.records))
        self.records[0] = bytes(sd[0:128])
        self.records[1] = bytes(sd[128:256])
        r = 2 * (mem_top - sd[7])
        self.records[r] = bnkxios000[128:256]
        self.records[r + 1] = bnkxios000[0:128]
        rec = bytearray(self.records[cmn_xdos_record])
        rec[14:54] = cmn_xdos_jmp_tbl
        self.records[cmn_xdos_record] = bytes(rec)
        return b''.join(self.records), bytes(sd)

    def print_map(self, out=sys.stdout):
        sd = self.sd
        for name, base, npages in self.map:
            out.write(' %-12s %02X00H  %04XH\n' % (name, base & 0xFF, npages * 256))
        out.write(' -------------------------\n')
        for j in range(sd[15]):
            base, size, attrib, bank = sd[16 + 4 * j:20 + 4 * j]
            out.write(' %s %02X00H  %04XH  Bank %02X\n'
                      % ('MP/M II Sys' if j == 0 else 'Memseg  Usr', base,
                         size * 256, bank))
        out.write(' XIOS common base %04XH, %d records\n'
                  % (self.xios_common_base, r16(sd, 120)))


def loader_copyright(path):
    """The 43-byte 'COPYRIGHT ... DIGITAL RESEARCH ' + serial number that
    MPMLDR.COM checks against the system data page."""
    data = Path(path).read_bytes()
    i = data.find(COPYRIGHT)
    if i < 0:
        raise GensysError('%s: no Digital Research copyright/serial found' % path)
    return data[i:i + 43]


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    ap.add_argument('-c', '--config', required=True)
    ap.add_argument('-d', '--dir', default='.', help='directory with the SPR/RSP/BRS files')
    ap.add_argument('-o', '--output', default='MPM.SYS')
    ap.add_argument('--system-dat', help='SYSTEM.DAT to write (and to read '
                    'defaults from when use_system_dat = Y)')
    ap.add_argument('--loader', help='MPMLDR.COM whose serial number MPM.SYS must carry')
    ap.add_argument('--set', action='append', default=[], metavar='KEY=VALUE',
                    help='override a configuration entry')
    ap.add_argument('--map', action='store_true', help='print the memory map')
    a = ap.parse_args(argv)
    try:
        cfg = parse_config(Path(a.config).read_text().splitlines())
        cfg = parse_config(a.set, cfg)
        cr = loader_copyright(a.loader) if a.loader else None
        g = Gensys(cfg, a.dir, cr, a.system_dat, log=lambda s: print(s, file=sys.stderr))
        mpmsys, sysdat = g.run()
    except (GensysError, OSError) as e:
        print('gensys: %s' % e, file=sys.stderr)
        return 1
    Path(a.output).write_bytes(mpmsys)
    if a.system_dat:
        Path(a.system_dat).write_bytes(sysdat)
    if a.map:
        g.print_map()
    return 0


if __name__ == '__main__':
    sys.exit(main())

#!/usr/bin/env python3
"""mkspr.py - make an MP/M II page relocatable file (SPR/RSP/BRS/PRL).

The module is assembled twice by an ordinary absolute assembler: once at
origin 0000H and once at origin 0100H (the GENMOD method DRI used for
MAC-built modules).  Bytes that differ by exactly one are the high bytes
of addresses and get their bit set in the relocation bit map.

  mkspr.py image0000.bin image0100.bin out.spr [--bss N]

File layout written (as LINK-80 [OS] makes it):
  record 0 : header - byte 1-2 code size, byte 4-5 uninitialised data size
  record 1 : zero
  code     : psize bytes, assembled for origin 0000H
  bit map  : (psize+7)/8 bytes, MSB = lowest address, padded to 128 bytes
"""

import argparse
import sys
from pathlib import Path


def main(argv=None):
    ap = argparse.ArgumentParser()
    ap.add_argument('img0')
    ap.add_argument('img1')
    ap.add_argument('out')
    ap.add_argument('--bss', type=lambda s: int(s, 0), default=0,
                    help='size of uninitialised data above the code (dsize)')
    ap.add_argument('--max', type=lambda s: int(s, 0), default=None,
                    help='fail if the code is larger than this')
    a = ap.parse_args(argv)

    b0 = Path(a.img0).read_bytes()
    b1 = Path(a.img1).read_bytes()
    if len(b0) != len(b1):
        print('mkspr: images differ in length (%d / %d)' % (len(b0), len(b1)),
              file=sys.stderr)
        return 1
    psize = len(b0)
    if a.max is not None and psize > a.max:
        print('mkspr: %s is %04XH bytes, more than %04XH' % (a.img0, psize, a.max),
              file=sys.stderr)
        return 1
    bitmap = bytearray((psize + 7) // 8)
    bad = []
    for i, (x, y) in enumerate(zip(b0, b1)):
        if x == y:
            continue
        if (x + 1) & 0xFF == y:
            bitmap[i >> 3] |= 0x80 >> (i & 7)
        else:
            bad.append(i)
    if bad:
        print('mkspr: not page relocatable at offset(s) %s (%02X/%02X): use only '
              'whole addresses or HIGH() of them' %
              (', '.join('%04XH' % i for i in bad[:8]), b0[bad[0]], b1[bad[0]]),
              file=sys.stderr)
        return 1
    hdr = bytearray(256)
    hdr[1] = psize & 0xFF
    hdr[2] = psize >> 8
    hdr[4] = a.bss & 0xFF
    hdr[5] = a.bss >> 8
    out = bytes(hdr) + b0 + bytes(bitmap)
    out += bytes(-len(out) % 128)
    Path(a.out).write_bytes(out)
    return 0


if __name__ == '__main__':
    sys.exit(main())

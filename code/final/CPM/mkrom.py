#!/usr/bin/env python3
"""Build the EPROM image: boot loader at 0, CP/M system image at ROM_IMAGE.

  mkrom.py BOOTLOADER(.bin or Intel .hex) cpm22.bin OUT.bin

ROM_IMAGE and ROM_IMAGE_SIZE come from ../common/definitions.asm, the same
file the boot loader and the BIOS are assembled with.
"""
import os
import re
import sys

from crc import crc16_arc

ROM_SIZE = 0x4000       # 27128
DEFS = os.path.join(os.path.dirname(os.path.abspath(__file__)),
                    '..', 'common', 'definitions.asm')


def equ(name):
    with open(DEFS) as f:
        m = re.search(r'^%s\s+EQU\s+([0-9A-F]+)H' % name, f.read(), re.M | re.I)
    if not m:
        sys.exit('%s not found in %s' % (name, DEFS))
    return int(m.group(1), 16)


def read_hex(path):
    data = bytearray()
    with open(path) as f:
        for line in f:
            line = line.strip()
            if not line:
                continue
            rec = bytes.fromhex(line[1:])
            if line[0] != ':' or sum(rec) & 0xFF or len(rec) != rec[0] + 5:
                sys.exit('%s: bad record %s' % (path, line))
            if rec[3] == 1:
                break
            if rec[3] != 0:
                sys.exit('%s: unsupported record type %d' % (path, rec[3]))
            addr = rec[1] << 8 | rec[2]
            end = addr + rec[0]
            if end > len(data):
                data.extend(b'\xff' * (end - len(data)))
            data[addr:end] = rec[4:-1]
    return bytes(data)


def main():
    if len(sys.argv) != 4:
        sys.exit(__doc__)
    boot_path, cpm_path, out_path = sys.argv[1:]
    base, limit = equ('ROM_IMAGE'), equ('ROM_IMAGE_SIZE')
    if boot_path.endswith('.hex'):
        boot = read_hex(boot_path)
    else:
        with open(boot_path, 'rb') as f:
            boot = f.read()
    with open(cpm_path, 'rb') as f:
        cpm = f.read()
    if len(boot) > base:
        sys.exit('boot loader: %d bytes, only %d fit below ROM_IMAGE' % (len(boot), base))
    if len(cpm) > limit:
        sys.exit('%s: %d bytes, ROM_IMAGE_SIZE is %d' % (cpm_path, len(cpm), limit))
    if base + limit > ROM_SIZE:
        sys.exit('ROM_IMAGE + ROM_IMAGE_SIZE is past the end of the EPROM')
    crc = crc16_arc(cpm[:-2])
    if crc != int.from_bytes(cpm[-2:], 'little'):
        sys.exit('%s: bad CRC' % cpm_path)
    rom = bytearray(b'\xff' * ROM_SIZE)
    rom[:len(boot)] = boot
    rom[base:base + len(cpm)] = cpm
    with open(out_path, 'wb') as f:
        f.write(rom)
    print('%s: boot loader %d bytes, CP/M %d bytes at 0x%04X (CRC 0x%04X)'
          % (out_path, len(boot), len(cpm), base, crc))


if __name__ == '__main__':
    main()

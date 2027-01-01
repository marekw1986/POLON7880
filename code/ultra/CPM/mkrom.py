#!/usr/bin/env python3
"""Build the EPROM image: boot loader, CP/M, MP/M loader and MP/M.

  mkrom.py bootloader.hex cpm22.bin mpmboot.bin MPM.SYS OUT.bin

The layout (ROM_...) comes from ../common/definitions.asm, the same file the
boot loader, the BIOS and the MP/M loader are assembled with.
"""
import os
import re
import sys

from crc import crc16_arc

SEGMENT = 0x10000        # the MMU maps the EPROM in 64K segments
ROM_SIZE = 2 * SEGMENT   # of the 512K in the 27C4001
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


def expand_mpm(path):
    """MPM.SYS as MPMLDR puts it in memory: (64K memory, first page)."""
    with open(path, 'rb') as f:
        data = f.read()
    nrec = int.from_bytes(data[120:122], 'little')
    if len(data) != nrec * 128 or data[0] != 0xFF:
        sys.exit('%s: not an MPM.SYS for memory up to FFFFH' % path)
    mem = bytearray(0x10000)
    mem[0xFF00:] = data[:256]               # system data page
    a = 0xFF00
    for off in range(256, len(data), 128):  # the rest, from the top down
        a -= 128
        mem[a:a + 128] = data[off:off + 128]
    low = data[16]                          # first page of memory segment 0
    if a < low << 8:
        sys.exit('%s: larger than its memory segment 0' % path)
    return mem, low


def read(path):
    with open(path, 'rb') as f:
        return f.read()


def main():
    if len(sys.argv) != 6:
        sys.exit(__doc__)
    boot_path, cpm_path, mpmboot_path, mpm_path, out_path = sys.argv[1:]
    rom = bytearray(b'\xff' * ROM_SIZE)
    end = 0

    def put(name, data, base, limit):
        nonlocal end
        if base < end:
            sys.exit('%s: overlaps what is below 0x%04X' % (name, base))
        if len(data) > limit:
            sys.exit('%s: %d bytes, only %d fit' % (name, len(data), limit))
        rom[base:base + len(data)] = data
        end = base + limit

    # segment 0
    boot, cpm, mpmboot = read_hex(boot_path), read(cpm_path), read(mpmboot_path)
    crc = crc16_arc(cpm[:-2])
    if crc != int.from_bytes(cpm[-2:], 'little'):
        sys.exit('%s: bad CRC' % cpm_path)
    put(boot_path, boot, 0, equ('ROM_IMAGE'))
    put(cpm_path, cpm, equ('ROM_IMAGE'), equ('ROM_IMAGE_SIZE'))
    put(mpmboot_path, mpmboot, equ('ROM_MPMBOOT'), equ('ROM_MPMBOOT_SIZE'))
    if end > 0xC000:
        sys.exit('segment 0: the boot loader only sees 0000H-BFFFH')

    # segment 1
    mem, low = expand_mpm(mpm_path)
    hdr = equ('ROM_MPM_HDR')
    if low << 8 < equ('ROM_MPM_LOW'):
        sys.exit('%s: starts at %02X00H, below ROM_MPM_LOW' % (mpm_path, low))
    rom[SEGMENT:SEGMENT + 0x4000] = mem[0xC000:]
    rom[SEGMENT + (low << 8):SEGMENT + 0xC000] = mem[low << 8:0xC000]
    total = sum(mem[low << 8:]) & 0xFFFF
    rom[SEGMENT + hdr:SEGMENT + hdr + 6] = b'MPM' + bytes((low,)) + total.to_bytes(2, 'little')

    with open(out_path, 'wb') as f:
        f.write(rom)
    print('%s: boot loader %d bytes, CP/M %d bytes (CRC 0x%04X), MP/M loader %d '
          'bytes, MP/M %04XH-FFFFH (sum 0x%04X)'
          % (out_path, len(boot), len(cpm), crc, len(mpmboot), low << 8, total))


if __name__ == '__main__':
    main()

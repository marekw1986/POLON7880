#!/usr/bin/env python3
"""CRC-16/ARC of the CP/M system image (matches CRC16_ARC_F in utils.asm).

  crc.py --patch cpm22.bin       store the CRC of all but the last two bytes
                                 in those two bytes (SYS_CRC, low byte first);
                                 they must still hold the placeholder FFFF
  crc.py --check cpm22.bin       verify an already patched image
  crc.py FILE OFFSET LENGTH      print the CRC of LENGTH bytes at OFFSET
"""
import sys

PLACEHOLDER = b'\xff\xff'


def crc16_arc(data: bytes) -> int:
    crc = 0x0000
    for byte in data:
        crc ^= byte
        for _ in range(8):
            if crc & 1:
                crc = (crc >> 1) ^ 0xA001
            else:
                crc >>= 1
    return crc


def patch(path):
    with open(path, 'rb') as f:
        img = bytearray(f.read())
    if len(img) < 3 or img[-2:] != PLACEHOLDER:
        sys.exit('%s: last two bytes are %s, not the SYS_CRC placeholder FFFF: '
                 'is SYS_CRC still the last initialized data in the BIOS, '
                 'and is the file freshly built?' % (path, img[-2:].hex().upper()))
    crc = crc16_arc(img[:-2])
    img[-2:] = crc.to_bytes(2, 'little')
    with open(path, 'wb') as f:
        f.write(img)
    print('%s: SYS_CRC = 0x%04X over %d bytes' % (path, crc, len(img) - 2))


def check(path):
    with open(path, 'rb') as f:
        img = f.read()
    crc = crc16_arc(img[:-2])
    stored = int.from_bytes(img[-2:], 'little')
    if crc != stored:
        sys.exit('%s: CRC 0x%04X, SYS_CRC 0x%04X: mismatch' % (path, crc, stored))
    print('%s: CRC 0x%04X OK' % (path, crc))


if __name__ == '__main__':
    if len(sys.argv) == 3 and sys.argv[1] in ('--patch', '--check'):
        (patch if sys.argv[1] == '--patch' else check)(sys.argv[2])
        sys.exit(0)
    if len(sys.argv) != 4:
        sys.exit(__doc__)
    path = sys.argv[1]
    start_offset = int(sys.argv[2], 0)   # file offset of CCP
    length = int(sys.argv[3], 0)

    with open(path, "rb") as f:
        f.seek(start_offset)
        data = f.read(length)

    if len(data) != length:
        print(f"WARNING: only read {len(data)} of {length} requested bytes "
              f"(file too short — check offset/length)", file=sys.stderr)

    crc = crc16_arc(data)
    print(f"offset=0x{start_offset:X} length=0x{length:X} ({length}) bytes, "
          f"CRC-16/ARC = 0x{crc:04X}")

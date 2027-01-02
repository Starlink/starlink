"""Say whether a screenshot of a retinaprobe area kept every device pixel.

Usage: png_check.py SCREENSHOT.png X Y W H SCALE

X Y W H is the area in points, relative to the top left corner of the
screenshot, and SCALE is the number of device pixels per point in the
screenshot.  The checkerboard of 1 device pixel squares fills the top left
quarter of the area.  The script prints ``sharp`` if more than 90% of
horizontally adjacent device pixels there differ, ``blurred`` if fewer than
10% do, and ``unclear`` otherwise.  A picture doubled pixel for pixel gives
about 50%.

Only the standard library is used: PNG files with 8-bit RGB or RGBA pixels,
not interlaced, are read with zlib.
"""

from __future__ import annotations

import struct
import sys
import zlib

SIGNATURE = b"\x89PNG\r\n\x1a\n"
INSET = 2
DIFFER = 64


def read_png(path: str) -> tuple[int, int, list[bytes]]:
    """Return the width, height and rows of RGB(A) bytes of a PNG file."""
    with open(path, "rb") as f:
        data = f.read()
    if not data.startswith(SIGNATURE):
        raise ValueError(f"{path} is not a PNG file")
    pos = len(SIGNATURE)
    idat = bytearray()
    width = height = channels = 0
    while pos < len(data):
        (length,) = struct.unpack(">I", data[pos : pos + 4])
        kind = data[pos + 4 : pos + 8]
        body = data[pos + 8 : pos + 8 + length]
        pos += 12 + length
        if kind == b"IHDR":
            width, height, depth, color, _, _, interlace = struct.unpack(
                ">IIBBBBB", body
            )
            if depth != 8 or color not in (2, 6) or interlace != 0:
                raise ValueError(
                    f"{path}: only 8-bit RGB or RGBA without interlacing is read"
                )
            channels = 3 if color == 2 else 4
        elif kind == b"IDAT":
            idat += body
        elif kind == b"IEND":
            break
    raw = zlib.decompress(bytes(idat))
    return width, height, unfilter(raw, width, height, channels)


def unfilter(raw: bytes, width: int, height: int, bpp: int) -> list[bytes]:
    """Undo the PNG row filters."""
    stride = width * bpp
    rows: list[bytes] = []
    prev = bytearray(stride)
    pos = 0
    for _ in range(height):
        kind = raw[pos]
        line = bytearray(raw[pos + 1 : pos + 1 + stride])
        pos += 1 + stride
        for i in range(stride):
            left = line[i - bpp] if i >= bpp else 0
            up = prev[i]
            corner = prev[i - bpp] if i >= bpp else 0
            if kind == 1:
                line[i] = (line[i] + left) & 0xFF
            elif kind == 2:
                line[i] = (line[i] + up) & 0xFF
            elif kind == 3:
                line[i] = (line[i] + (left + up) // 2) & 0xFF
            elif kind == 4:
                line[i] = (line[i] + paeth(left, up, corner)) & 0xFF
            elif kind != 0:
                raise ValueError(f"unknown PNG filter {kind}")
        rows.append(bytes(line))
        prev = line
    return rows


def paeth(a: int, b: int, c: int) -> int:
    """The Paeth predictor of the PNG specification."""
    p = a + b - c
    pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
    if pa <= pb and pa <= pc:
        return a
    return b if pb <= pc else c


def fraction_differing(
    rows: list[bytes], channels: int, x0: int, y0: int, x1: int, y1: int
) -> float:
    """The fraction of horizontally adjacent pixels in [x0, x1) x [y0, y1) that differ."""
    differ = total = 0
    for y in range(y0, y1):
        row = rows[y]
        grey = [sum(row[x * channels : x * channels + 3]) // 3 for x in range(x0, x1)]
        for a, b in zip(grey, grey[1:]):
            total += 1
            if abs(a - b) > DIFFER:
                differ += 1
    if total == 0:
        raise ValueError("the checkerboard region is empty")
    return differ / total


def verdict(fraction: float) -> str:
    """``sharp``, ``blurred`` or ``unclear`` for a fraction of differing pairs."""
    if fraction > 0.9:
        return "sharp"
    if fraction < 0.1:
        return "blurred"
    return "unclear"


def main(argv: list[str]) -> int:
    if len(argv) != 7:
        print(__doc__.strip().splitlines()[2], file=sys.stderr)
        return 2
    path = argv[1]
    x, y, w, h, scale = (float(a) for a in argv[2:])
    width, height, rows = read_png(path)
    channels = len(rows[0]) // width
    x0 = round(x * scale) + INSET
    y0 = round(y * scale) + INSET
    x1 = min(round((x + w / 2) * scale) - INSET, width)
    y1 = min(round((y + h / 2) * scale) - INSET, height)
    fraction = fraction_differing(rows, channels, x0, y0, x1, y1)
    print(verdict(fraction))
    print(f"fraction {fraction:.3f}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))

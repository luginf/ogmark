#!/usr/bin/env python3
"""Draws ogmark's icon, a page marked "og", as Haiku's vector icon (HVIF).

The first icon, not in use. Writes Icon-flat.rdef and icon-flat.hvif here; with --svg FILE, a
picture of the same shapes too, to look at it on any system.
"""

import sys
from pathlib import Path

CLOSED, NO_CURVES = 1 << 1, 1 << 3
K = 0.5523  # a quarter of a circle, as a Bezier curve

INK, PAPER, FOLD, MARK = "1F2A44", "FFFDF7", "C9D3E3", "F27B13"


def corners(*points, closed=True):
    return {"closed": closed, "curved": False, "points": list(points)}


def circle(x, y, r):
    h = K * r
    return {
        "closed": True,
        "curved": True,
        "points": [  # each point, its handle before and its handle after
            ((x + r, y), (x + r, y - h), (x + r, y + h)),
            ((x, y + r), (x + h, y + r), (x - h, y + r)),
            ((x - r, y), (x - r, y + h), (x - r, y - h)),
            ((x, y - r), (x - h, y - r), (x + h, y - r)),
        ],
    }


PATHS = [
    corners((9, 3), (43, 3), (57, 17), (57, 61), (9, 61)),  # the page
    corners((43, 3), (43, 17), (57, 17)),  # its folded corner
    circle(23, 34, 8),  # o
    circle(41, 34, 8),  # g's bowl
    {  # g's tail
        "closed": False,
        "curved": True,
        "points": [
            ((49, 26), (49, 26), (49, 26)),
            ((49, 45), (49, 45), (49, 51)),
            ((41, 53), (46, 53), (38, 53)),
            ((34, 50), (36, 52), (34, 50)),
        ],
    },
]

# Colour, paths, and the width of the line if it is one.
SHAPES = [
    (PAPER, [0], None),
    (INK, [0], 3),
    (FOLD, [1], None),
    (INK, [1], 3),
    (INK, [2, 3, 4], 9),
    (MARK, [2, 3, 4], 5),
]


def coordinate(value):
    if value == int(value) and -32 <= value <= 95:
        return bytes([int(value) + 32])
    packed = round((value + 128) * 102)
    return bytes([(packed >> 8) | 128, packed & 255])


def hvif():
    colours = list(dict.fromkeys(colour for colour, _, _ in SHAPES))
    data = bytearray(b"ncif")
    data.append(len(colours))
    for colour in colours:
        data += bytes([3]) + bytes.fromhex(colour)  # opaque
    data.append(len(PATHS))
    for path in PATHS:
        flags = (CLOSED if path["closed"] else 0) | (
            0 if path["curved"] else NO_CURVES
        )
        data += bytes([flags, len(path["points"])])
        for point in path["points"]:
            for x, y in point if path["curved"] else [point]:
                data += coordinate(x) + coordinate(y)
    data.append(len(SHAPES))
    for colour, paths, width in SHAPES:
        data += bytes([10, colours.index(colour), len(paths), *paths])
        if width is None:
            data.append(0)
        else:  # a stroke, with round joins and ends
            data += bytes([1 << 4, 1, 23, width + 128, 0x22, 4])
    return bytes(data)


def rdef(data):
    digits = data.hex().upper()
    lines = "\n".join(
        f'\t$"{digits[at : at + 64]}"' for at in range(0, len(digits), 64)
    )
    return (
        "// Written by icon_flat.py, which draws it: change it there.\n\n"
        f"resource vector_icon array {{\n{lines}\n}};\n"
    )


def outline(path):
    points = path["points"]
    if not path["curved"]:
        data = "M" + " L".join(f"{x} {y}" for x, y in points)
    else:
        data = "M{} {}".format(*points[0][0])
        pairs = list(zip(points, points[1:]))
        if path["closed"]:
            pairs.append((points[-1], points[0]))
        for (_, _, out), (to, into, _) in pairs:
            data += " C{} {} {} {} {} {}".format(*out, *into, *to)
    return data + (" Z" if path["closed"] else "")


def svg():
    parts = [
        '<svg xmlns="http://www.w3.org/2000/svg" width="256" height="256" '
        'viewBox="0 0 64 64">'
    ]
    for colour, paths, width in SHAPES:
        paint = (
            f'fill="#{colour}"'
            if width is None
            else f'fill="none" stroke="#{colour}" stroke-width="{width}" '
            'stroke-linejoin="round" stroke-linecap="round"'
        )
        parts += [f'<path d="{outline(PATHS[i])}" {paint}/>' for i in paths]
    return "\n".join(parts + ["</svg>\n"])


if __name__ == "__main__":
    # Kept beside the icon in use: to take it back, copy these two over
    # package/Icon.rdef and package/pictures/icon.hvif.
    variants = Path(__file__).resolve().parent
    drawn = hvif()
    (variants / "Icon-flat.rdef").write_text(rdef(drawn))
    (variants / "icon-flat.hvif").write_bytes(drawn)
    if sys.argv[1:2] == ["--svg"]:
        Path(sys.argv[2]).write_text(svg())

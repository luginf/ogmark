#!/usr/bin/env python3
"""Draws ogmark's icon, a thick book marked "og" seen from above, as Haiku's
vector icon (HVIF).

Writes package/Icon.rdef and package/pictures/icon.hvif; with --svg FILE, a
picture of the same shapes too, to look at it on any system. The first icon,
a flat page, is kept in pictures/variants.
"""

import struct
import sys
from pathlib import Path

CLOSED, NO_CURVES = 1 << 1, 1 << 3
K = 0.5523  # a quarter of a circle, as a Bezier curve

# Styles: a colour, "RRGGBB" or "RRGGBBAA", or a gradient from one point to
# another, as (point, colour, point, colour).
INK = "1A1A1A"
SHADOW = "00000055"
WHITE = "FFFFFF"
COVER = ((14, 8), "FFC455", (46, 40), "EE6A00")
EDGE_LEFT = "D45A00"
EDGE_RIGHT = "9E3F00"
PAGES_LEFT = ((2, 30), "FFFDF4", (42, 52), "E6DCBE")
PAGES_RIGHT = ((42, 46), "CFC3A0", (61, 26), "A89B78")

# The book: its cover's corners, from the back one, and how thick it is.
BACK, RIGHT, FRONT, LEFT = (21, 3), (61, 18), (42, 42), (2, 27)
THICK, BOARD = 13, 3


def under(point, by):
    return (point[0], point[1] + by)


def corners(*points, closed=True):
    return {"closed": closed, "curved": False, "points": list(points)}


def on_cover(x, y):
    """A point of the cover, 40 wide from its back left and 30 deep."""
    u, v = x / 40, y / 30
    return tuple(
        round(o + u * (r - o) + v * (l - o), 2)
        for o, r, l in zip(BACK, RIGHT, LEFT)
    )


def lettered(x, y):
    """Where the letters drawn are put: smaller, in the middle of the cover."""
    return (20 + 0.83 * (x - 19.5), 15 + 0.83 * (y - 16.5))


def curve(closed, *points):
    """Each point of the cover, its handle before and its handle after."""
    return {
        "closed": closed,
        "curved": True,
        "points": [tuple(on_cover(*lettered(*xy)) for xy in p) for p in points],
    }


def circle(x, y, r):
    h = K * r
    return curve(
        True,
        ((x + r, y), (x + r, y - h), (x + r, y + h)),
        ((x, y + r), (x + h, y + r), (x - h, y + r)),
        ((x - r, y), (x - r, y + h), (x - r, y - h)),
        ((x, y - r), (x - h, y - r), (x + h, y - r)),
    )


def side(a, b, top, bottom):
    """The band of a side of the book, between two depths under its cover."""
    return corners(under(a, top), under(b, top), under(b, bottom), under(a, bottom))


PATHS = {
    "shadow": corners(
        under(LEFT, THICK), under(FRONT, THICK), under(RIGHT, THICK),
        (64, 40), (47, 63), (12, 49),
    ),
    "cover": corners(BACK, RIGHT, FRONT, LEFT),
    "top left": side(LEFT, FRONT, 0, BOARD),
    "top right": side(FRONT, RIGHT, 0, BOARD),
    "pages left": side(LEFT, FRONT, BOARD, THICK - BOARD),
    "pages right": side(FRONT, RIGHT, BOARD, THICK - BOARD),
    "bottom left": side(LEFT, FRONT, THICK - BOARD, THICK),
    "bottom right": side(FRONT, RIGHT, THICK - BOARD, THICK),
    "leaf": corners(
        under(LEFT, 6.5), under(FRONT, 6.5), under(RIGHT, 6.5), closed=False
    ),
    "edges": corners(LEFT, FRONT, RIGHT, closed=False),
    "corner": corners(FRONT, under(FRONT, THICK), closed=False),
    "outline": corners(
        BACK, RIGHT, under(RIGHT, THICK), under(FRONT, THICK),
        under(LEFT, THICK), LEFT,
    ),
    "o": circle(12, 13, 6.5),
    "g": circle(27, 13, 6.5),
    "tail": curve(
        False,
        ((33.5, 6.5), (33.5, 6.5), (33.5, 6.5)),
        ((33.5, 20), (33.5, 20), (33.5, 25)),
        ((26, 26.5), (31, 26.5), (23, 26.5)),
        ((20, 24), (22, 26), (20, 24)),
    ),
}

LETTERS = ["o", "g", "tail"]
# Style, paths, and the width of the line if it is one.
SHAPES = [
    (SHADOW, ["shadow"], None),
    (COVER, ["cover"], None),
    (PAGES_LEFT, ["pages left"], None),
    (PAGES_RIGHT, ["pages right"], None),
    (EDGE_LEFT, ["top left", "bottom left"], None),
    (EDGE_RIGHT, ["top right", "bottom right"], None),
    (PAGES_RIGHT, ["leaf"], 1),
    (INK, ["edges"], 2),
    (INK, ["corner"], 2),
    (INK, ["outline"], 3),
    (INK, LETTERS, 7),
    (WHITE, LETTERS, 3),
]


def coordinate(value):
    if value == int(value) and -32 <= value <= 95:
        return bytes([int(value) + 32])
    packed = round((value + 128) * 102)
    return bytes([(packed >> 8) | 128, packed & 255])


def float24(value):
    """A sign, 6 bits of exponent and 17 of mantissa."""
    bits = struct.unpack(">I", struct.pack(">f", value))[0]
    exponent = ((bits >> 23) & 0xFF) - 127
    if not -32 <= exponent < 32:
        return bytes(3)
    short = (bits >> 31) << 23 | (exponent + 32) << 17 | (bits & 0x7FFFFF) >> 6
    return short.to_bytes(3, "big")


def style(paint):
    if isinstance(paint, str):
        colour = bytes.fromhex(paint)
        return bytes([3 if len(colour) == 3 else 1]) + colour
    (x, y), first, (to_x, to_y), second = paint
    # A linear gradient runs along x from -64 to 64: it is turned, sized and
    # moved to run from one point to the other.
    across, down = (to_x - x) / 128, (to_y - y) / 128
    matrix = (across, down, -down, across, (x + to_x) / 2, (y + to_y) / 2)
    data = bytearray([2, 0, 1 << 1 | 1 << 2, 2])  # linear, placed, opaque
    for value in matrix:
        data += float24(value)
    data += bytes([0]) + bytes.fromhex(first)
    data += bytes([255]) + bytes.fromhex(second)
    return bytes(data)


def hvif():
    styles = list(dict.fromkeys(paint for paint, _, _ in SHAPES))
    names = list(PATHS)
    data = bytearray(b"ncif")
    data.append(len(styles))
    for paint in styles:
        data += style(paint)
    data.append(len(PATHS))
    for path in PATHS.values():
        flags = (CLOSED if path["closed"] else 0) | (
            0 if path["curved"] else NO_CURVES
        )
        data += bytes([flags, len(path["points"])])
        for point in path["points"]:
            for x, y in point if path["curved"] else [point]:
                data += coordinate(x) + coordinate(y)
    # A line is drawn a path at a time: several in one shape are all drawn.
    data.append(len(SHAPES))
    for paint, paths, width in SHAPES:
        data += bytes([10, styles.index(paint), len(paths)])
        data += bytes(names.index(name) for name in paths)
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
        "// Written by package/icon.py, which draws it: change it there.\n\n"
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
    defined, drawn = [], []
    for at, (paint, paths, width) in enumerate(SHAPES):
        if isinstance(paint, str):
            colour, opacity = f"#{paint[:6]}", int(paint[6:] or "FF", 16) / 255
        else:
            (x, y), first, (to_x, to_y), second = paint
            defined.append(
                f'<linearGradient id="g{at}" gradientUnits="userSpaceOnUse" '
                f'x1="{x}" y1="{y}" x2="{to_x}" y2="{to_y}">'
                f'<stop offset="0" stop-color="#{first}"/>'
                f'<stop offset="1" stop-color="#{second}"/></linearGradient>'
            )
            colour, opacity = f"url(#g{at})", 1
        brush = (
            f'fill="{colour}" fill-opacity="{opacity:.2f}"'
            if width is None
            else f'fill="none" stroke="{colour}" stroke-width="{width}" '
            'stroke-linejoin="round" stroke-linecap="round"'
        )
        drawn += [f'<path d="{outline(PATHS[n])}" {brush}/>' for n in paths]
    return "\n".join(
        [
            '<svg xmlns="http://www.w3.org/2000/svg" width="256" height="256" '
            'viewBox="0 0 64 64">',
            "<defs>",
            *defined,
            "</defs>",
            *drawn,
            "</svg>\n",
        ]
    )


if __name__ == "__main__":
    package = Path(__file__).resolve().parent
    drawn = hvif()
    (package / "Icon.rdef").write_text(rdef(drawn))
    (package / "pictures" / "icon.hvif").write_bytes(drawn)
    if sys.argv[1:2] == ["--svg"]:
        Path(sys.argv[2]).write_text(svg())

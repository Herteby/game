"""Make public/terrain/gravelBeach.png from beach.png: the sand turns into grey
gravel with pebbles, and the water becomes transparent. Gravel beach is drawn on
top of the beach layer, so with the same shoreline the beach's (animated) water
shows through around it.

    nix shell --impure --expr 'with import <nixpkgs> {}; python3.withPackages (p: [p.pillow])' -c python3 tools/gravel.py
"""

import random
from pathlib import Path

from PIL import Image

TERRAIN = Path(__file__).resolve().parent.parent / "public" / "terrain"

# beach sand colors, lightest to darkest, and the gravel color for each
SAND_TO_GRAVEL = {
    (251, 225, 175): (178, 175, 168),
    (248, 214, 163): (163, 160, 153),
    (246, 201, 152): (150, 147, 141),
    (229, 183, 135): (128, 125, 121),
    (204, 155, 103): (100, 97, 95),
    (183, 149, 67): (88, 85, 82),
}

# pebbles scattered over the inner gravel: a light top and a dark bottom pixel
PEBBLE_LIGHT = (196, 193, 186)
PEBBLE_DARK = (112, 109, 106)
INNER = {(163, 160, 153), (150, 147, 141), (178, 175, 168)}


def main():
    beach = Image.open(TERRAIN / "beach.png").convert("RGBA")
    out = Image.new("RGBA", beach.size, (0, 0, 0, 0))
    w, h = beach.size
    for y in range(h):
        for x in range(w):
            r, g, b, a = beach.getpixel((x, y))
            gravel = SAND_TO_GRAVEL.get((r, g, b))
            if gravel and a > 0:
                out.putpixel((x, y), gravel + (a,))

    rng = random.Random(7)
    for y in range(h - 1):
        for x in range(w):
            # only where both pixels are inner gravel of the same tile, so tiles stay seamless
            if y % 16 == 15 or rng.random() > 0.06:
                continue
            top, bottom = out.getpixel((x, y)), out.getpixel((x, y + 1))
            if top[:3] in INNER and bottom[:3] in INNER and top[3] and bottom[3]:
                out.putpixel((x, y), PEBBLE_LIGHT + (255,))
                out.putpixel((x, y + 1), PEBBLE_DARK + (255,))

    out.save(TERRAIN / "gravelBeach.png")


if __name__ == "__main__":
    main()

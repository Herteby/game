"""Generate 4-frame animations: rippling water and lava, and wind in the grass and trees.

Terrain: reads public/terrain/{name}.png (3x7 autotiles of 16px) and writes
public/terrain/{name}Animated.png with the 4 frames side by side (192x112).
Only water / grass-tuft pixels change; edges and transparency stay put, so the
autotiles still line up. Each tile is processed on its own and never pulls
pixels across its border, so tiles stay seamless in every frame.

Trees: reads public/objects/{trees,conifers}.png and writes {name}Animated.png
with the 4 frames stacked vertically. The canopy leans with the wind, more
towards the top, while the trunk and shadow stay put.

    nix shell --impure --expr 'with import <nixpkgs> {}; python3.withPackages (p: [p.pillow])' -c python3 tools/animate.py [tileset ...]
"""

import random
import sys
from pathlib import Path

from PIL import Image

TILE = 16
FRAMES = 4
PUBLIC = Path(__file__).resolve().parent.parent / "public"
TERRAIN = PUBLIC / "terrain"

# Horizontal ripple offset per frame; alternate 2px bands move in opposite directions
SWAY = [0, 1, 0, -1]

# Grass tufts lean with the wind and spring back, all in the same direction
GUST = [0, 1, 1, 0]

# How far (px) the top of a tree canopy leans in each frame
TREE_LEAN = [0, 1, 2, 1]

# On top of that, each clump of leaves rustles on its own, out of step with its neighbors
RUSTLE = [0, 1, 0, -1]
CLUMP = 7  # rough size (px) of a clump of leaves

SETS = {
    # base water colors (stay), highlight colors (animate)
    "waterDeep": {
        "mode": "sway",
        "base": [(15, 60, 108), (21, 108, 153)],
        "highlight": [(13, 77, 125)],
    },
    "pond": {
        "mode": "sway",
        "base": [(73, 121, 132), (70, 116, 132)],
        "highlight": [(0, 152, 178), (0, 207, 223)],
    },
    "beach": {
        "mode": "lap",
        "base": [(21, 108, 153)],
        "highlight": [(0, 152, 178), (0, 207, 223)],
    },
    # lava: everything from the crust's inner edge up glows brighter and fades back
    "magma": {
        "mode": "glow",
        "base": [(228, 60, 60), (255, 84, 66)],
        "highlight": [(255, 123, 58), (255, 167, 73)],
    },
    # base grass color (stays), lighter blade tufts (lean in the wind)
    "grass": {
        "mode": "gust",
        "base": [(47, 129, 54)],
        "highlight": [(100, 164, 44), (73, 146, 49), (83, 155, 44), (70, 146, 49), (73, 146, 40)],
    },
    "grassDark": {
        "mode": "gust",
        "base": [(0, 67, 55)],
        "highlight": [(47, 129, 54), (0, 107, 70)],
    },
    "grassDry": {
        "mode": "gust",
        "base": [(145, 78, 47)],
        "highlight": [(184, 135, 81), (155, 103, 58)],
    },
}

TREES = {
    # sprite size, and how far above the bottom of the sprite the canopy starts to lean
    "trees": {"size": (96, 128), "rigid": 36},
    "conifers": {"size": (96, 160), "rigid": 40},
}


def rgb(p):
    return p[:3] if p[3] > 0 else None


def gust_tile(tile, base, highlight, frame):
    return sway_tile(tile, base, highlight, frame, lambda y: GUST[frame])


def sway_tile(tile, base, highlight, frame, offset=None):
    px = tile.load()
    out = tile.copy()
    opx = out.load()
    water = set(base) | set(highlight)
    for y in range(TILE):
        dx = offset(y) if offset else SWAY[frame] * (1 if (y // 2) % 2 == 0 else -1)
        if dx == 0:
            continue
        row = [px[x, y] for x in range(TILE)]
        for x in range(TILE):
            here = rgb(row[x])
            if here not in water:
                continue
            src = row[min(max(x - dx, 0), TILE - 1)]
            if rgb(src) in highlight:
                opx[x, y] = src
            elif here in highlight:
                # vacated: fill with the closest base water pixel on this row
                for d in range(1, TILE):
                    cands = [row[i] for i in (x - d, x + d) if 0 <= i < TILE and rgb(row[i]) in base]
                    if cands:
                        opx[x, y] = cands[0]
                        break
    return out


# Lava colors from dark to bright; glowing moves a pixel up this ramp
LAVA_RAMP = [(228, 60, 60), (255, 84, 66), (255, 123, 58), (255, 167, 73), (255, 210, 120)]

# How far up the ramp the [base, highlight] pixels go in each frame: a slow pulse
GLOW = [(0, 0), (0, 1), (1, 1), (0, 1)]


def glow_tile(tile, base, highlight, frame):
    px = tile.load()
    out = tile.copy()
    opx = out.load()
    for y in range(TILE):
        for x in range(TILE):
            c = rgb(px[x, y])
            if c in LAVA_RAMP:
                step = GLOW[frame][1 if c in highlight else 0]
                i = min(LAVA_RAMP.index(c) + step, len(LAVA_RAMP) - 1)
                opx[x, y] = (*LAVA_RAMP[i], 255)
    return out


def neighbors(x, y, diag=False):
    steps = [(1, 0), (-1, 0), (0, 1), (0, -1)]
    if diag:
        steps += [(1, 1), (1, -1), (-1, 1), (-1, -1)]
    for sx, sy in steps:
        if 0 <= x + sx < TILE and 0 <= y + sy < TILE:
            yield x + sx, y + sy


def lap_tile(tile, base, highlight, frame):
    """Foam swells out one pixel, settles, then pulls back to the shoreline."""
    px = tile.load()
    out = tile.copy()
    opx = out.load()
    water = set(base) | set(highlight)

    def is_land(x, y):
        c = rgb(px[x, y])
        return c is not None and c not in water

    if frame == 1:
        for y in range(TILE):
            for x in range(TILE):
                if rgb(px[x, y]) in base and any(rgb(px[a, b]) in highlight for a, b in neighbors(x, y)):
                    opx[x, y] = (*highlight[0], 255)
    elif frame == 3:
        for y in range(TILE):
            for x in range(TILE):
                if rgb(px[x, y]) in highlight and not any(is_land(a, b) for a, b in neighbors(x, y, diag=True)):
                    opx[x, y] = (*base[0], 255)
    return out


def clumps(w, h, rng):
    """Split the sprite into irregular clumps (Voronoi cells around jittered grid
    points), each with its own rustle phase. Returns the phase for every pixel."""
    seeds = []
    for gy in range(-1, h // CLUMP + 2):
        for gx in range(-1, w // CLUMP + 2):
            seeds.append((
                (gx + rng.random()) * CLUMP,
                (gy + rng.random()) * CLUMP,
                rng.randrange(FRAMES),
            ))
    phase = [[0] * w for _ in range(h)]
    for y in range(h):
        for x in range(w):
            near = min(seeds, key=lambda s: (s[0] - x) ** 2 + (s[1] - y) ** 2)
            phase[y][x] = near[2]
    return phase


def lean_sprite(sprite, rigid, frame, phase):
    """Shift each pixel sideways: the whole canopy leans, from 0 at `rigid` px above
    the bottom up to TREE_LEAN at the top, and each clump of leaves rustles too."""
    w, h = sprite.size
    src = sprite.load()
    out = Image.new("RGBA", (w, h), (0, 0, 0, 0))
    opx = out.load()
    for y in range(h):
        above = h - 1 - y
        t = max(0.0, (above - rigid) / (h - rigid))
        lean = TREE_LEAN[frame] * t
        for x in range(w):
            rustle = RUSTLE[(frame + phase[y][x]) % FRAMES] if t > 0.1 else 0
            sx = x - round(lean + rustle)
            if 0 <= sx < w:
                opx[x, y] = src[sx, y]
    return out


def sway_flowers(sprite, frame):
    """Each flower (a connected group of pixels) sways its top half with the grass
    (GUST) while its base stays put."""
    w, h = sprite.size
    src = sprite.load()
    out = Image.new("RGBA", (w, h), (0, 0, 0, 0))
    opx = out.load()
    seen = set()
    moving = []
    for y0 in range(h):
        for x0 in range(w):
            if (x0, y0) in seen or src[x0, y0][3] == 0:
                continue
            group, todo = [], [(x0, y0)]
            seen.add((x0, y0))
            while todo:
                x, y = todo.pop()
                group.append((x, y))
                for nx, ny in [(x + dx, y + dy) for dx in (-1, 0, 1) for dy in (-1, 0, 1)]:
                    if 0 <= nx < w and 0 <= ny < h and (nx, ny) not in seen and src[nx, ny][3] > 0:
                        seen.add((nx, ny))
                        todo.append((nx, ny))
            top = min(y for _, y in group)
            bottom = max(y for _, y in group)
            for x, y in group:
                if bottom - y >= (bottom - top) * 0.45:
                    moving.append((x, y))
                else:
                    opx[x, y] = src[x, y]
    shift = GUST[frame]
    for x, y in moving:
        if 0 <= x + shift < w:
            opx[x + shift, y] = src[x, y]
    return out


def flowers():
    src = Image.open(PUBLIC / "objects" / "flowers.png").convert("RGBA")
    w, h = src.size
    sheet = Image.new("RGBA", (w, h * FRAMES), (0, 0, 0, 0))
    for y in range(0, h, 32):
        for x in range(0, w, 32):
            sprite = src.crop((x, y, x + 32, y + 32))
            for frame in range(FRAMES):
                sheet.paste(sway_flowers(sprite, frame), (x, frame * h + y))
    sheet.save(PUBLIC / "objects" / "flowersAnimated.png")
    print("wrote flowers")


def trees():
    for name, cfg in TREES.items():
        src = Image.open(PUBLIC / "objects" / f"{name}.png").convert("RGBA")
        w, h = src.size
        sw, sh = cfg["size"]
        sheet = Image.new("RGBA", (w, h * FRAMES), (0, 0, 0, 0))
        rng = random.Random(name)
        for y in range(0, h, sh):
            for x in range(0, w, sw):
                sprite = src.crop((x, y, x + sw, y + sh))
                phase = clumps(sw, sh, rng)
                for frame in range(FRAMES):
                    sheet.paste(lean_sprite(sprite, cfg["rigid"], frame, phase), (x, frame * h + y))
        sheet.save(PUBLIC / "objects" / f"{name}Animated.png")
        print("wrote", name)


def main():
    # optional names on the command line limit it to those tilesets (and skip the
    # trees); "flowers" does just the flowers
    only = sys.argv[1:]
    if not only:
        trees()
    if not only or "flowers" in only:
        flowers()
    for name, cfg in SETS.items():
        if only and name not in only:
            continue
        src = Image.open(TERRAIN / f"{name}.png").convert("RGBA")
        w, h = src.size
        sheet = Image.new("RGBA", (w * FRAMES, h), (0, 0, 0, 0))
        base, highlight = cfg["base"], cfg["highlight"]
        fn = {"sway": sway_tile, "glow": glow_tile, "lap": lap_tile, "gust": gust_tile}[cfg["mode"]]
        for frame in range(FRAMES):
            for ty in range(0, h, TILE):
                for tx in range(0, w, TILE):
                    tile = src.crop((tx, ty, tx + TILE, ty + TILE))
                    sheet.paste(fn(tile, base, highlight, frame), (frame * w + tx, ty))
        sheet.save(TERRAIN / f"{name}Animated.png")
        print("wrote", name)


if __name__ == "__main__":
    main()

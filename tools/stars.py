"""Makes public/stars.png: a tileable black starfield shown where chunks haven't loaded.

Run: nix shell --impure --expr 'with import <nixpkgs> {}; python3.withPackages (p: [p.pillow])' -c python3 tools/stars.py
"""
import random
from PIL import Image

SIZE = 256
random.seed(3)
img = Image.new("RGB", (SIZE, SIZE), (0, 0, 0))
px = img.load()


def put(x, y, v):
    x, y = x % SIZE, y % SIZE
    old = px[x, y][0]
    if v > old:
        px[x, y] = (v, v, min(255, v + 10))


# faint and medium single pixel stars
for _ in range(140):
    put(random.randrange(SIZE), random.randrange(SIZE), random.choice([70, 100, 140, 190]))

# a few bright ones with a small cross
for _ in range(10):
    x, y = random.randrange(SIZE), random.randrange(SIZE)
    put(x, y, 255)
    for dx, dy in [(1, 0), (-1, 0), (0, 1), (0, -1)]:
        put(x + dx, y + dy, 120)

img.save("public/stars.png")

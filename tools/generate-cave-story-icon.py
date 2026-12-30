#!/usr/bin/env python3
"""Generate the Cave Story desktop icon.

Output (in gui/):
  cave-story.png    64x64 RGBA icon: Quote's standing frame from the original
                    freeware MyChar.pbm (frame 0,0), scaled 4x nearest-neighbor
                    with the black background keyed to transparent.

Re-run from the repository root: python3 tools/generate-cave-story-icon.py
"""

import os

from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
GUI = os.path.join(HERE, "..", "gui")

# Palette from Cave Story's freeware data/data/MyChar.pbm; index 0 is the
# transparent colour key.
PALETTE = [
    (0, 0, 0),          # 0 transparent
    (230, 239, 218),    # 1 cream
    (140, 165, 189),    # 2 blue-grey
    (0, 16, 0),         # 3 dark outline
    (255, 70, 41),      # 4 red
    (156, 255, 31),     # 5 lime
    (107, 202, 103),    # 6 green
    (8, 37, 119),       # 7 dark blue
    (0, 0, 0),          # 8
    (78, 144, 111),     # 9
    (49, 90, 90),       # 10
    (255, 78, 74),      # 11
    (107, 255, 0),      # 12
    (0, 0, 0),          # 13
    (0, 0, 0),          # 14
    (0, 0, 0),          # 15
]

# Quote facing right, MyChar.pbm frame 0,0 (16x16, one hex digit per pixel).
FRAME = [
    "0000000000000000",
    "0000111111140000",
    "0444444444444000",
    "0004222233334050",
    "0002721111723060",
    "0062711111713600",
    "0061711111713600",
    "0003111111113000",
    "0000333233330000",
    "0000002310000000",
    "0000003331000000",
    "0000003331000000",
    "0000014411000000",
    "0000004440000000",
    "0000000444000000",
    "0000033333000000",
]

SCALE = 4


def main():
    sprite = Image.new("RGBA", (16, 16), (0, 0, 0, 0))
    px = sprite.load()
    for y, row in enumerate(FRAME):
        for x, digit in enumerate(row):
            index = int(digit, 16)
            if index != 0:
                px[x, y] = PALETTE[index] + (255,)
    icon = sprite.resize((16 * SCALE, 16 * SCALE), Image.NEAREST)
    path = os.path.join(GUI, "cave-story.png")
    icon.save(path, optimize=True)
    print("wrote", path, icon.size)


if __name__ == "__main__":
    main()

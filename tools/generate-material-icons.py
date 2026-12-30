#!/usr/bin/env python3
"""Reskin the bundled Mezzano window icons to the evergreen/brass/cream theme.

The existing gui/*.png icons are 64x64 mini windows. This script recolours
their grey titlebars and bodies in place, and fills the transparent titlebar
of the newer festive icons with the new chrome. It is idempotent.

Run from the Mezzano source root:
  python3 tools/generate-material-icons.py
"""

import os
from PIL import Image, ImageDraw

HERE = os.path.dirname(os.path.abspath(__file__))
GUI = os.path.join(HERE, "..", "gui")

TOP = (58, 115, 88)      # #3A7358 active-frame-top
BOTTOM = (36, 72, 58)    # #24483A active-frame
SURFACE = (35, 42, 50)   # #232A32
CREAM = (251, 244, 226)  # #FBF4E2
BRASS = (217, 182, 92)   # #D9B65C
HOLLY = (200, 50, 60)    # #C8323C
OUTLINE = (15, 23, 20)   # #0F1714

OLD_STYLE = ["chat", "terminal", "editor", "filer", "peek",
             "mandelbrot", "telnet", "cpu-monitor"]
NEW_STYLE = ["snowfall", "festive-greeting"]


def lerp(a, b, t):
    return a + (b - a) * t


def clamp(v, lo=0, hi=255):
    return int(round(max(lo, min(hi, v))))


def grayish(r, g, b, tolerance=10):
    return max(r, g, b) - min(r, g, b) <= tolerance


def holly_for(lum, alpha):
    """Map a red-dot pixel (given brightness) to the holly red ramp."""
    t = max(0.0, min(1.0, (lum - 70.0) / 170.0))
    r = lerp(HOLLY[0], 255, t * 0.75)
    g = lerp(HOLLY[1], 225, t * 0.75)
    b = lerp(HOLLY[2], 225, t * 0.75)
    return (int(r), int(g), int(b), alpha)


def recolor_old(img):
    px = img.load()
    w, h = img.size
    for y in range(h):
        for x in range(w):
            r, g, b, a = px[x, y]
            if a == 0:
                continue
            lum = (r + g + b) / 3.0
            if x <= 2 or x >= 61 or y <= 2:
                # Outer light rim.
                if grayish(r, g, b) and lum >= 220:
                    px[x, y] = CREAM + (a,)
                elif grayish(r, g, b) and 55 <= lum <= 70:
                    px[x, y] = OUTLINE + (a,)
                continue
            if 1 <= y <= 12 and grayish(r, g, b):
                t = (y - 1) / 11.0
                base = (int(lerp(TOP[0], BOTTOM[0], t)),
                        int(lerp(TOP[1], BOTTOM[1], t)),
                        int(lerp(TOP[2], BOTTOM[2], t)))
                if lum >= 220:
                    # Top highlight / bevel rim.
                    f = 0.55 + 0.35 * ((lum - 220) / 35.0)
                    col = (int(lerp(base[0], 235, f)),
                           int(lerp(base[1], 244, f)),
                           int(lerp(base[2], 235, f)))
                else:
                    # Preserve the gentle vertical bevel shading.
                    f = (lum / 128.0)
                    f = 0.78 + 0.34 * f
                    col = (clamp(base[0] * f), clamp(base[1] * f), clamp(base[2] * f))
                px[x, y] = col + (a,)
            elif y == 13 and grayish(r, g, b) and 50 <= lum <= 80:
                # Brass hairline under the titlebar.
                px[x, y] = BRASS + (a,)
            elif y >= 14 and grayish(r, g, b) and 55 <= lum <= 70:
                # Dark grey body -> theme surface.
                px[x, y] = SURFACE + (a,)
            elif grayish(r, g, b) and lum >= 225:
                # Bright glyphs / rims -> warm cream.
                px[x, y] = CREAM + (a,)
    return img


def base_window():
    im = Image.new("RGBA", (64, 64), (0, 0, 0, 0))
    d = ImageDraw.Draw(im)
    # Rounded evergreen window body.
    d.rounded_rectangle([4, 4, 59, 59], radius=7, fill=SURFACE + (255,))
    # Titlebar gradient rows 4..17.
    for y in range(4, 18):
        t = (y - 4) / 13.0
        c = (int(lerp(TOP[0], BOTTOM[0], t)),
             int(lerp(TOP[1], BOTTOM[1], t)),
             int(lerp(TOP[2], BOTTOM[2], t)), 255)
        d.line([(4, y), (59, y)], fill=c)
    d.rounded_rectangle([4, 4, 59, 59], radius=7, outline=BRASS + (230,), width=1)
    return im


def recolor_new(img):
    base = base_window()
    comp = Image.alpha_composite(base, Image.alpha_composite(base, img))
    px = comp.load()
    for y in range(64):
        for x in range(64):
            r, g, b, a = px[x, y]
            if a == 0:
                continue
            lum = (r + g + b) / 3.0
            if grayish(r, g, b) and lum >= 220:
                px[x, y] = CREAM + (a,)
    return comp


def main():
    for name in OLD_STYLE:
        path = os.path.join(GUI, name + ".png")
        img = Image.open(path).convert("RGBA")
        recolor_old(img).save(path, optimize=True)
        print("recoloured", path)
    for name in NEW_STYLE:
        path = os.path.join(GUI, name + ".png")
        img = Image.open(path).convert("RGBA")
        recolor_new(img).save(path, optimize=True)
        print("rebuilt", path)


if __name__ == "__main__":
    main()

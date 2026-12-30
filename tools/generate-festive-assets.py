#!/usr/bin/env python3
"""Generate the festive theme assets for Mezzano.

Outputs (all in gui/):
  festive-wallpaper.png   1024x768 winter night desktop background
  snowfall.png            64x64 desktop icon (snowfall screensaver)
  festive-greeting.png    64x64 desktop icon (holiday readme)

Re-run from the repository root: python3 tools/generate-festive-assets.py
"""

import math
import os

import numpy as np
from PIL import Image, ImageDraw, ImageFilter

HERE = os.path.dirname(os.path.abspath(__file__))
GUI = os.path.join(HERE, "..", "gui")


def lerp(a, b, t):
    return a + (b - a) * t


def smoothstep(e0, e1, x):
    t = np.clip((x - e0) / (e1 - e0), 0.0, 1.0)
    return t * t * (3.0 - 2.0 * t)


# ---------------------------------------------------------------------------
# Wallpaper
# ---------------------------------------------------------------------------

def make_wallpaper():
    # Render at 2x then downsample for clean edges on the vector shapes.
    W, H = 1024 * 2, 768 * 2
    ys = np.arange(H, dtype=np.float32)[:, None] / H
    xs = np.arange(W, dtype=np.float32)[None, :] / W

    stops = [
        (0.00, (5, 9, 20)),
        (0.40, (12, 24, 46)),
        (0.58, (24, 46, 76)),
        (0.66, (40, 68, 102)),
        (0.72, (46, 76, 110)),
        (1.00, (14, 26, 44)),
    ]
    sky = np.zeros((H, W, 3), dtype=np.float32)
    for (t0, c0), (t1, c1) in zip(stops, stops[1:]):
        mask = (ys >= t0) & (ys < t1)
        u = np.clip((ys - t0) / (t1 - t0), 0.0, 1.0)
        for ch in range(3):
            sky[..., ch] = np.where(mask, lerp(c0[ch], c1[ch], u), sky[..., ch])

    # Moon and soft halo, upper right.
    mx, my = 0.79 * W, 0.17 * H
    d = np.sqrt((xs * W - mx) ** 2 + ((ys * H) - my) ** 2)
    halo = np.exp(-(d / (0.115 * W)) ** 1.3) * 34.0
    core = np.exp(-(d / (0.034 * W)) ** 2.6) * 95.0
    sky += (halo + core)[..., None] * np.array([0.62, 0.74, 0.95], dtype=np.float32)
    disc = smoothstep(0.026 * W, 0.023 * W, d)
    sky += disc[..., None] * (np.array([238, 242, 250], dtype=np.float32) - sky)

    # Stars.
    rng = np.random.default_rng(20251225)
    for _ in range(260):
        sx = int(rng.uniform(0, W))
        sy = int(rng.uniform(0, H * 0.58))
        fade = 1.0 - (sy / (H * 0.62))
        if rng.random() < 0.12:
            r = 2
            b = rng.uniform(0.5, 0.95) * fade
        else:
            r = 1
            b = rng.uniform(0.25, 0.8) * fade
        colour = np.array([205, 220, 255], dtype=np.float32) * b
        y0, y1 = max(0, sy - r), min(H, sy + r + 1)
        x0, x1 = max(0, sx - r), min(W, sx + r + 1)
        sky[y0:y1, x0:x1] = np.maximum(sky[y0:y1, x0:x1], colour)

    img = Image.fromarray(np.clip(sky, 0, 255).astype(np.uint8), "RGB")

    # Hills and mountains as filled silhouettes with a snow rim.
    def draw_ridge(base, amp, freq, phase, top_col, bottom_col, depth, rim_strength=1.0):
        nonlocal img
        arr = np.asarray(img, dtype=np.float32).copy()
        x = np.arange(W, dtype=np.float32)
        ridge = (base * H
                 + amp * H * np.sin(x / W * freq * 2 * math.pi + phase)
                 + (amp * 0.35) * H * np.sin(x / W * freq * 5.1 * 2 * math.pi + phase * 2.3))
        y = np.arange(H, dtype=np.float32)[:, None]
        below = y >= ridge[None, :]
        t = np.clip((y - ridge[None, :]) / (depth * H), 0.0, 1.0)
        top = np.array(top_col, dtype=np.float32)
        bottom = np.array(bottom_col, dtype=np.float32)
        col = top[None, None, :] * (1 - t[..., None]) + bottom[None, None, :] * t[..., None]
        # Moonlit snow rim along the ridge line.
        rim = np.exp(-np.clip(y - ridge[None, :], 0, None) / (0.006 * H)) * rim_strength
        col = col + rim[..., None] * np.array([46, 62, 86], dtype=np.float32) * (0.4 + 0.6 * xs[..., None])
        arr = np.where(below[..., None], col, arr)
        img = Image.fromarray(np.clip(arr, 0, 255).astype(np.uint8), "RGB")

    draw_ridge(0.615, 0.028, 1.3, 0.4, (58, 88, 122), (26, 48, 78), 0.16, 0.8)
    draw_ridge(0.675, 0.034, 0.9, 2.1, (44, 74, 106), (18, 36, 60), 0.20, 1.0)
    draw_ridge(0.780, 0.040, 0.65, 4.2, (30, 56, 84), (10, 20, 36), 0.26, 1.1)

    # Pines and cabin, drawn supersampled.
    overlay = Image.new("RGBA", (W, H), (0, 0, 0, 0))
    d = ImageDraw.Draw(overlay)

    def pine(x, base_y, height, colour=(10, 22, 28), snow=(116, 146, 176), tiers=4, alpha=255):
        x, base_y, height = x * W, base_y * H, height * H
        trunk_w = max(2, int(height * 0.045))
        d.rectangle([x - trunk_w, base_y - height * 0.10, x + trunk_w, base_y],
                    fill=(8, 14, 18, alpha))
        for i in range(tiers):
            frac = i / max(1, tiers - 1)
            tier_top = base_y - height * (1.0 - 0.18 * i)
            tier_bottom = base_y - height * max(0.03, 0.58 - 0.18 * i)
            half_w = height * (0.14 + 0.08 * i)
            d.polygon([(x, tier_top), (x - half_w, tier_bottom), (x + half_w, tier_bottom)],
                      fill=colour + (alpha,))
            # Snow cap on the upper part of each tier.
            cap_top = tier_top
            cap_bottom = lerp(tier_top, tier_bottom, 0.42)
            cap_half = lerp(0.0, half_w, 0.42)
            d.polygon([(x, cap_top), (x - cap_half, cap_bottom), (x + cap_half, cap_bottom)],
                      fill=snow + (int(alpha * 0.85),))

    # Distant pines on the middle hill.
    for px, by, h in [(0.56, 0.700, 0.045), (0.585, 0.702, 0.038), (0.60, 0.704, 0.050),
                      (0.71, 0.700, 0.040), (0.73, 0.703, 0.052)]:
        pine(px, by, h, colour=(20, 42, 52), snow=(74, 104, 132), tiers=3)

    # Cabin on the right middle hill, with a warm window.
    cx, cy = 0.655 * W, 0.712 * H
    cw, ch = 0.040 * W, 0.036 * H
    d.rectangle([cx - cw / 2, cy - ch, cx + cw / 2, cy], fill=(16, 22, 30, 255))
    d.polygon([(cx - cw * 0.62, cy - ch), (cx, cy - ch * 1.62), (cx + cw * 0.62, cy - ch)],
              fill=(118, 140, 166, 255))
    d.polygon([(cx - cw * 0.52, cy - ch - 1), (cx, cy - ch * 1.50), (cx + cw * 0.52, cy - ch - 1)],
              fill=(92, 116, 142, 255))
    wx, wy = cx + cw * 0.06, cy - ch * 0.62
    d.rectangle([wx - cw * 0.12, wy - ch * 0.20, wx + cw * 0.12, wy + ch * 0.20],
                fill=(255, 204, 122, 255))

    # Foreground pines, right cluster and a couple at the left edge.
    for px, by, h, col in [
        (0.90, 0.90, 0.28, (8, 18, 24)),
        (0.96, 0.94, 0.34, (7, 16, 22)),
        (0.84, 0.86, 0.18, (11, 24, 30)),
        (0.79, 0.83, 0.13, (14, 28, 34)),
        (0.055, 0.99, 0.26, (8, 18, 24)),
        (0.12, 0.96, 0.17, (10, 22, 28)),
        (0.015, 0.92, 0.16, (9, 20, 26)),
    ]:
        pine(px, by, h, colour=col, snow=(104, 132, 162))

    # Warm glow around the cabin window (additive, before compositing pines).
    glow = np.zeros((H, W), dtype=np.float32)
    gx, gy = wx, wy
    dd = np.sqrt((xs * W - gx) ** 2 + ((ys * H) - gy) ** 2)
    glow += np.exp(-(dd / (0.045 * W)) ** 1.4) * 62.0
    glow_arr = np.zeros((H, W, 3), dtype=np.float32)
    glow_arr[..., 0] = glow * 1.0
    glow_arr[..., 1] = glow * 0.66
    glow_arr[..., 2] = glow * 0.28
    glow_img = Image.fromarray(np.clip(glow_arr, 0, 255).astype(np.uint8), "RGB")

    img = Image.fromarray(
        np.clip(np.asarray(img, dtype=np.float32) + np.asarray(glow_img, dtype=np.float32), 0, 255).astype(np.uint8),
        "RGB")
    img = Image.alpha_composite(img.convert("RGBA"), overlay).convert("RGB")

    # Falling snow, soft round flakes.
    flake_layer = Image.new("L", (W, H), 0)
    fd = ImageDraw.Draw(flake_layer)
    for _ in range(190):
        fx = int(rng.uniform(0, W))
        fy = int(rng.uniform(0, H))
        r = rng.choice([1, 1, 1, 2, 2, 3])
        b = int(rng.uniform(70, 190))
        fd.ellipse([fx - r, fy - r, fx + r, fy + r], fill=b)
    flake_layer = flake_layer.filter(ImageFilter.GaussianBlur(radius=1.1))
    flake_rgb = Image.merge("RGB", (flake_layer, flake_layer, flake_layer))
    img = Image.fromarray(
        np.clip(np.asarray(img, dtype=np.float32) + np.asarray(flake_rgb, dtype=np.float32) * 0.85, 0, 255).astype(np.uint8),
        "RGB")

    # Subtle vignette.
    vignette = 1.0 - 0.20 * smoothstep(0.55, 1.15, np.sqrt(((xs - 0.5) * 1.25) ** 2 + ((ys - 0.5) * 1.25) ** 2))
    arr = np.asarray(img, dtype=np.float32) * vignette[..., None]
    img = Image.fromarray(np.clip(arr, 0, 255).astype(np.uint8), "RGB")

    img = img.resize((1024, 768), Image.LANCZOS)
    out = os.path.join(GUI, "festive-wallpaper.png")
    img.save(out, optimize=True)
    print("wrote", out, img.size)


# ---------------------------------------------------------------------------
# Icons
# ---------------------------------------------------------------------------

def window_base(body_top, body_bottom):
    """Return a 4x supersampled RGBA icon with the standard Mezzano window chrome."""
    S = 4
    W = 64 * S
    im = Image.new("RGBA", (W, W), (0, 0, 0, 0))
    d = ImageDraw.Draw(im)
    r = 7 * S
    # Soft outer border/shadow.
    d.rounded_rectangle([4 * S - S, 4 * S - S, 60 * S + S, 60 * S + S], radius=r + S,
                        fill=(0, 0, 0, 70))
    # Window body.
    d.rounded_rectangle([4 * S, 4 * S, 60 * S, 60 * S], radius=r, fill=body_bottom)
    # Title bar (clipped by the rounded window shape).
    chrome = Image.new("RGBA", (W, W), (0, 0, 0, 0))
    cd = ImageDraw.Draw(chrome)
    for y in range(4 * S, 17 * S):
        t = (y - 4 * S) / (13 * S)
        c = (int(lerp(238, 186, t)), int(lerp(240, 190, t)), int(lerp(242, 196, t)), 255)
        cd.line([(4 * S, y), (60 * S, y)], fill=c)
    mask = Image.new("L", (W, W), 0)
    ImageDraw.Draw(mask).rounded_rectangle([4 * S, 4 * S, 60 * S, 60 * S], radius=r, fill=255)
    im.paste(chrome, (0, 0), mask)
    # Body gradient.
    body = Image.new("RGBA", (W, W), (0, 0, 0, 0))
    bd = ImageDraw.Draw(body)
    for y in range(17 * S, 60 * S):
        t = (y - 17 * S) / (43 * S)
        c = (int(lerp(body_top[0], body_bottom[0], t)),
             int(lerp(body_top[1], body_bottom[1], t)),
             int(lerp(body_top[2], body_bottom[2], t)), 255)
        bd.line([(4 * S, y), (60 * S, y)], fill=c)
    im.paste(body, (0, 0), mask)
    # Thin rim.
    d.rounded_rectangle([4 * S, 4 * S, 60 * S, 60 * S], radius=r, outline=(150, 156, 166, 255), width=S)
    # Close button.
    cx, cy, cr = 12 * S, 10 * S, 4 * S
    d.ellipse([cx - cr, cy - cr, cx + cr, cy + cr], fill=(214, 54, 62, 255))
    d.ellipse([cx - cr * 0.55, cy - cr * 0.7, cx + cr * 0.15, cy - cr * 0.05], fill=(250, 190, 194, 255))
    return im, d, S


def snowflake_points(cx, cy, radius, arms=6, angle0=0.0):
    lines = []
    for i in range(arms):
        a = angle0 + i * (math.pi * 2 / arms)
        x2 = cx + math.cos(a) * radius
        y2 = cy + math.sin(a) * radius
        lines.append(((cx, cy), (x2, y2), 1.0))
        # Side branches.
        for frac, blen in [(0.52, 0.30), (0.78, 0.20)]:
            bx = cx + math.cos(a) * radius * frac
            by = cy + math.sin(a) * radius * frac
            for side in (-1, 1):
                ba = a + side * math.pi / 3.2
                lines.append(((bx, by),
                              (bx + math.cos(ba) * radius * blen,
                               by + math.sin(ba) * radius * blen), 0.8))
    return lines


def make_snowfall_icon():
    im, d, S = window_base((18, 32, 58), (8, 14, 28))
    # Frosted inner glow.
    cx, cy = 32 * S, 39 * S
    for r, c in [(16 * S, (26, 44, 72)), (11 * S, (38, 60, 92)), (6 * S, (54, 82, 118))]:
        d.ellipse([cx - r, cy - r, cx + r, cy + r], fill=c + (255,))
    for (p0, p1, wscale) in snowflake_points(cx, cy, 16 * S, 6, math.pi / 6):
        d.line([p0, p1], fill=(244, 249, 255, 255), width=max(1, int(2.0 * S * wscale)))
    d.ellipse([cx - 2.6 * S, cy - 2.6 * S, cx + 2.6 * S, cy + 2.6 * S], fill=(255, 255, 255, 255))
    # A few drifting flakes.
    for fx, fy, fr in [(15, 28, 1.6), (49, 32, 1.4), (44, 52, 1.8), (19, 50, 1.2), (54, 45, 1.0)]:
        d.ellipse([(fx - fr) * S, (fy - fr) * S, (fx + fr) * S, (fy + fr) * S],
                  fill=(214, 232, 250, 255))
    im = im.resize((64, 64), Image.LANCZOS)
    out = os.path.join(GUI, "snowfall.png")
    im.save(out, optimize=True)
    print("wrote", out)


def make_greeting_icon():
    im, d, S = window_base((28, 56, 44), (12, 26, 22))
    cx, cy = 32 * S, 39 * S
    # Wreath ring: many small overlapping needle blobs.
    rng = np.random.default_rng(1225)
    for i in range(220):
        a = rng.uniform(0, 2 * math.pi)
        rr = rng.uniform(8.2, 13.2) * S
        px = cx + math.cos(a) * rr
        py = cy + math.sin(a) * rr
        g = int(rng.uniform(80, 135))
        rad = rng.uniform(1.0, 1.8) * S
        d.ellipse([px - rad, py - rad, px + rad, py + rad],
                  fill=(int(g * 0.36), g, int(g * 0.52), 255))
    # Red berries.
    for i in range(10):
        a = i * 2 * math.pi / 10 + 0.25
        rr = 10.7 * S
        px, py = cx + math.cos(a) * rr, cy + math.sin(a) * rr
        br = 1.5 * S
        d.ellipse([px - br, py - br, px + br, py + br], fill=(206, 44, 48, 255))
        d.ellipse([px - br * 0.45, py - br * 0.6, px + br * 0.05, py - br * 0.1],
                  fill=(255, 190, 190, 255))
    # Bow at the bottom.
    bx, by = cx, cy + 12.5 * S
    d.polygon([(bx, by), (bx - 6.5 * S, by - 3.6 * S), (bx - 5.2 * S, by + 1.6 * S)],
              fill=(192, 34, 42, 255))
    d.polygon([(bx, by), (bx + 6.5 * S, by - 3.6 * S), (bx + 5.2 * S, by + 1.6 * S)],
              fill=(192, 34, 42, 255))
    d.ellipse([bx - 1.9 * S, by - 1.9 * S, bx + 1.9 * S, by + 1.9 * S], fill=(224, 58, 64, 255))
    im = im.resize((64, 64), Image.LANCZOS)
    out = os.path.join(GUI, "festive-greeting.png")
    im.save(out, optimize=True)
    print("wrote", out)


if __name__ == "__main__":
    os.makedirs(GUI, exist_ok=True)
    make_wallpaper()
    make_snowfall_icon()
    make_greeting_icon()

"""The walls behind the scenes, without anyone nor light: background.py <scene> <file.png>"""

import math, random, sys
import numpy as np
from PIL import Image, ImageDraw
import body

random.seed(7)
W, H = 640, 200
h = lambda s: tuple(int(s[i : i + 2], 16) for i in (0, 2, 4))
im = Image.new("RGB", (W, H), h("b9cfcb"))
d = ImageDraw.Draw(im)
R = lambda x0, y0, x1, y1, c: d.rectangle((x0, y0, x1, y1), fill=h(c))
# ceiling
R(0, 0, W, 15, "3d5256")
R(0, 14, W, 15, "22343a")
for x in range(0, W, 80):
    d.line((x, 0, x, 13), fill=h("32464a"))
    R(x + 14, 3, x + 65, 10, "2f4043")
    R(x + 16, 4, x + 63, 9, "20292a")
    R(x + 16, 8, x + 63, 9, "182021")
# wall: tiles, lighter under the lamps
for y in range(16, 146):
    for x in range(W):
        a = abs((x % 80) - 40) / 40
        k = 1 - (y - 16) / 200 - (a * 0.13 * (1 - (y - 16) / 130))
        b = h("a9b3a4")
        im.putpixel((x, y), tuple(int(c * max(0.6, k)) for c in b))
px = im.load()


def mul(x, y, k):
    if 0 <= y < H:
        px[x % W, y] = tuple(min(255, int(c * k)) for c in px[x % W, y])


for y in range(16, 146):
    for x in range(W):
        r = (y - 16) // 10
        if (y - 16) % 10 == 9 or (x + (r % 2) * 10) % 20 == 0:
            mul(x, y, 0.93)
        elif (y - 16) % 10 == 0:
            mul(x, y, 1.04)
for _ in range(60):
    x, y = random.randrange(W), random.randrange(20, 140)
    r = (y - 16) // 10
    x0 = (x - (r % 2) * 10) // 20 * 20 + (r % 2) * 10 + 1
    k = random.choice((0.955, 0.97, 1.03))
    for yy in range(16 + r * 10, 25 + r * 10):
        for xx in range(x0, x0 + 19):
            mul(xx, yy, k)
# stripes
R(0, 104, W, 112, "1c5a4c")
R(0, 104, W, 104, "2f7564")
R(0, 112, W, 112, "0d5548")
R(0, 115, W, 116, "1c5a4c")
# skirting
R(0, 140, W, 146, "2c4248")
R(0, 140, W, 140, "4c676c")
R(0, 146, W, 147, "152227")
# floor
for y in range(148, H):
    t = (y - 148) / 52
    for x in range(W):
        a = abs((x % 80) - 40) / 40
        b = h("6d7a74")
        s = 0.62 + 0.34 * t + (1 - a) * 0.16 * (1 - t)
        px[x, y] = tuple(int(c * s) for c in b)
for i, y in enumerate((150, 155, 162, 172, 186)):
    for x in range(W):
        mul(x, y, 0.8)
        mul(x, y + 1, 1.08)
for k in range(0, W, 40):
    for y in range(148, H):
        mul(int(k - (y - 148) * 0.55), y, 0.84)


def door(x, n):
    R(x, 46, x + 47, 140, "16262b")
    R(x + 2, 48, x + 45, 140, "5f7f84")
    R(x + 3, 49, x + 44, 49, "9ab8b8")
    R(x + 3, 49, x + 3, 139, "86a5a6")
    R(x + 44, 50, x + 45, 140, "42595e")
    R(x + 12, 58, x + 35, 82, "16262b")
    R(x + 13, 59, x + 34, 81, "0c1a20")
    for i in range(6):
        d.line((x + 15 + i * 3, 79, x + 21 + i * 3, 61), fill=h("17303a"))
    R(x + 38, 95, x + 41, 105, "16262b")
    R(x + 39, 96, x + 40, 104, "d6e5e2")
    R(x + 3, 122, x + 44, 136, "4a6469")
    R(x + 3, 122, x + 44, 122, "7b9a9b")
    R(x + 52, 84, x + 59, 96, "16262b")
    R(x + 53, 85, x + 58, 95, "33474c")
    R(x + 54, 86, x + 57, 89, "d0242a" if n else "31d07c")


def window(x, w):
    R(x, 42, x + w, 98, "16262b")
    R(x + 2, 44, x + w - 2, 96, "0b1b20")
    for i in range((w - 10) // 26):
        c = x + 10 + i * 26
        R(c, 52, c + 15, 93, "0f2a2b")
        for y in range(54, 92):
            for xx in range(c + 1, c + 15):
                im.putpixel(
                    (xx, y),
                    tuple(
                        int(v * (0.55 + 0.45 * (1 - abs(xx - c - 7) / 8)))
                        for v in h("2f9a6c" if i % 3 != 1 else "1b4a43")
                    ),
                )
        R(c - 1, 50, c + 16, 53, "3a5257")
        R(c - 1, 92, c + 16, 95, "3a5257")
        d.line((c + 3, 56, c + 3, 88), fill=h("8ff0c0" if i % 3 != 1 else "3f7f72"))
        if i % 3 != 1:
            d.ellipse((c + 5, 60, c + 10, 66), fill=h("123c2c"))
            R(c + 5, 67, c + 10, 80, "123c2c")
            R(c + 3, 69, c + 3, 77, "123c2c")
            R(c + 12, 69, c + 12, 77, "123c2c")
            R(c + 5, 81, c + 6, 88, "123c2c")
            R(c + 9, 81, c + 10, 88, "123c2c")
        else:
            for a, b in ((c + 4, 60), (c + 8, 66), (c + 5, 71), (c + 11, 74), (c + 7, 80)):
                d.line((a, b, a + 3, b + 3), fill=h("bfeee0"))
    for i in range(3):
        (
            d.line(
                (x + w - 30 + i * 5, 95, x + w - 8 + i * 5 if w > 40 else x + w, 45),
                fill=h("17323a"),
            )
            if i < 1
            else None
        )
    d.rectangle((x + 1, 43, x + w - 1, 97), outline=h("7f9fa0"))
    R(x - 2, 98, x + w + 2, 100, "8fabaa")
    R(x - 2, 101, x + w + 2, 101, "2c4248")


def ext(x):
    R(x + 2, 112, x + 9, 130, "5d0d12")
    R(x + 3, 113, x + 8, 129, "cf2a28")
    R(x + 4, 114, x + 4, 127, "ff8a78")
    R(x + 4, 108, x + 7, 112, "1b2024")
    d.line((x + 8, 109, x + 11, 120), fill=h("1b2024"))
    R(x + 3, 119, x + 8, 122, "f4fbf8")


def vent(x, y):
    R(x, y, x + 31, y + 17, "2c4248")
    for i in range(5):
        R(x + 2, y + 2 + i * 3, x + 29, y + 3 + i * 3, "8fabaa")


def hand(x, y, s=1):
    c = h("8c1418")
    d.ellipse((x, y, x + 7, y + 8), fill=c)
    for i, (a, b) in enumerate(((-2, -5), (1, -8), (4, -8), (7, -6))):
        d.line((x + 1 + i * 2, y + 2, x + a + 1, y + b + 1), fill=c, width=2)
    d.line((x, y + 6, x - 4, y + 3), fill=c, width=2)
    for k, l in ((1, 22), (3, 34), (5, 15)):
        d.line((x + k, y + 8, x + k - 3 * s, y + 8 + l), fill=h("9c1c1e"))


def low_window(x, y, w, hh):
    keep = im.copy()
    window(x, w)
    p = im.crop((x - 2, 42, x + w + 3, 102)).copy()
    im.paste(keep)
    im.paste(p.crop((0, 0, w + 5, hh - 14)), (x - 2, y))
    im.paste(p.crop((0, 46, w + 5, 60)), (x - 2, y + hh - 14))


def noise(cell, seed):
    r = random.Random(seed)
    g = {}
    f = lambda i, j: g.setdefault((i % (W // cell), j), r.random())
    sm = lambda t: t * t * (3 - 2 * t)

    def n(x, y):
        i, j = x // cell, y // cell
        u, w = sm(x / cell - i), sm(y / cell - j)
        a = f(i, j) * (1 - u) + f(i + 1, j) * u
        b = f(i, j + 1) * (1 - u) + f(i + 1, j + 1) * u
        return a * (1 - w) + b * w

    return n


def tint(x, y, c, k):
    if 0 <= y < H:
        px[x % W, y] = tuple(int(a * (1 - k) + b * k) for a, b in zip(px[x % W, y], c))


def filth():
    n1, n2, n3 = noise(20, 1), noise(8, 2), noise(40, 3)
    R0 = random.Random(11)
    for x in range(W):
        for y in range(16, H):
            v = 0.5 * n1(x, y) + 0.2 * n2(x, y) + 0.3 * n3(x, y)
            low = max(0, (y - 90) / 56) if y < 146 else 0.55
            top = max(0, (34 - y) / 18)
            k = (v + 0.35 * low + 0.3 * top - 0.62) * 2.4
            if k > 0:
                tint(x, y, h("2a2c1c"), min(0.8, round(k * 5) / 5 * 0.8))
    for _ in range(46):  # what runs down the wall
        x = R0.randrange(W)
        y0 = R0.choice((16, 16, 16, 101, 113))
        L = R0.randrange(12, 70)
        c = h(R0.choice(("2a2412", "1d2417", "3a2a14")))
        for y in range(y0, min(146, y0 + L)):
            for d_ in range(R0.choice((1, 2, 2, 3))):
                tint(x + d_, y, c, 0.5 * (1 - (y - y0) / L) + 0.1)
    for _ in range(22):  # tiles that fell
        r = R0.randrange(1, 12)
        x0 = R0.randrange(W // 20) * 20 + (r % 2) * 10
        for y in range(16 + r * 10, 25 + r * 10):
            for x in range(x0, x0 + 19):
                if R0.random() < 0.97:
                    tint(x, y, h("23241d") if y > 17 + r * 10 else h("0d100e"), 0.85)
    for _ in range(9):  # cracks
        x, y = R0.randrange(W), R0.randrange(20, 110)
        for _ in range(R0.randrange(14, 34)):
            tint(x, y, h("0d100e"), 0.8)
            x += R0.choice((-1, 0, 1, 1))
            y += R0.choice((0, 1, 1))


def blood(x, y, c="6a0f12", k=0.9):
    tint(int(x), int(y), h(c), k)


def drip(x, y, L):
    for i in range(L):
        blood(x, y + i, "5a0c10", 0.95 if i < L - 3 else 0.8)
    blood(x, y + L, "7d1216")


def splat(x, y, n, s):
    r = random.Random(x * 7 + y)
    for _ in range(n):
        a = r.random() * 6.28
        d_ = abs(r.gauss(0, s))
        q = max(0, 2.4 - d_ / s * 1.4)
        for i in range(-3, 4):
            for j in range(-3, 4):
                if i * i + j * j <= q * q:
                    blood(
                        x + math.cos(a) * d_ + i,
                        y + math.sin(a) * d_ * 0.8 + j,
                        r.choice(("5a0c10", "6a0f12", "4a090c")),
                    )
    for _ in range(n // 9):
        drip(x + int(r.gauss(0, s * 0.7)), y + r.randrange(2, int(s) + 3), r.randrange(8, 44))


def drag(x0, x1, y):
    r = random.Random(x0)
    for x in range(x0, x1):
        t = (x - x0) / (x1 - x0)
        c = y + 3 * math.sin(x * 0.05)
        for j in range(-5, 6):
            if r.random() < 0.92 - abs(j) * 0.09 - 0.25 * (math.sin(x * 0.21 + j) > 0.6):
                blood(
                    x, c + j, "4a090c" if (j + x // 9) % 3 else "64100f", 0.85 * (1 - 0.5 * t)
                )


def palms(x, y):
    c = h("6a0f12")
    for k in range(3):
        a, b = x + k * 17, y + k * 9 + (k == 1) * -6
        for i in range(-3, 4):
            for j in range(-3, 5):
                if i * i + j * j * 0.8 <= 11:
                    blood(a + i, b + j)
        for i, (u, w) in enumerate(((-4, -8), (-1, -10), (2, -9), (5, -6))):
            for t in range(9):
                blood(a - 2 + i * 1.5 + (u + 2 - i * 1.5) * t / 8, b - 2 + (w + 2) * t / 8)
        for l, L in ((-2, 18 + k * 9), (1, 30), (3, 12)):
            drip(a + l, b + 3, L)


def cable(x, L, b):
    for i in range(L):
        q = x + int(b * math.sin(i / L * 2.6))
        px[q % W, 14 + i] = h("07090a")
        px[(q + 1) % W, 14 + i] = h("1a2224")


def ajar(x):
    R(x, 46, x + 47, 140, "0a0d0e")
    R(x + 3, 49, x + 44, 140, "020303")
    for i in range(12):
        R(x + 33 + i, 49 + i // 2, x + 33 + i, 140 + i // 3, "3e5052" if i else "5c6f70")
    for i, y in enumerate((88, 90, 93, 95)):
        R(x + 29, y, x + 35, y, "8b967c")
        R(x + 34, y, x + 36, y, "4f5a47")  # someone's fingers


_, which, target = sys.argv


def body_(im, x, y, sc=1.12):
    M_, p = body.corpse()
    a = body.render(M_, 96, 70, sc, (30, 58), -0.55, p)
    i = Image.fromarray(a)
    im.paste(i, (x, y), i)
    return im


def tall(im):
    """for phones, which show a bit more of the floor"""
    t = Image.new("RGB", (98, 211))
    t.paste(im.crop((0, 0, 98, 200)), (0, 0))
    t.paste(im.crop((0, 189, 98, 200)), (0, 200))
    return t


wide = lambda im: im.crop((0, 0, 320, 200))
filth()
if which == "title-wide":
    low_window(12, 64, 118, 42)
    ajar(262)
    palms(146, 82)
    splat(160, 100, 60, 12)
    splat(236, 122, 40, 8)
    drag(20, 300, 178)
    cable(196, 40, 6)
    cable(203, 27, -5)
    cable(244, 22, 4)
    im = body_(wide(im), 128, 104)
elif which == "title-tall":
    ajar(48)
    drag(0, 90, 184)
    splat(20, 120, 40, 9)
    im = tall(im)
elif which == "escaped-wide":
    door(8, 1)
    window(64, 92)
    splat(200, 90, 60, 14)
    drag(56, 300, 172)
    palms(210, 60)
    door(262, 1)
    cable(172, 38, 6)
    cable(180, 24, -4)
    im = wide(im)
elif which == "escaped-tall":
    door(8, 1)
    splat(78, 80, 40, 9)
    drag(50, 98, 172)
    cable(74, 26, 4)
    im = tall(im)
elif which == "caught-wide":
    door(64, 1)
    window(134, 92)
    splat(88, 128, 40, 9)
    palms(20, 78)
    drag(70, 300, 176)
    ajar(262)
    cable(122, 24, 5)
    cable(240, 40, 6)
    im = wide(im)
elif which == "caught-tall":
    door(25, 1)
    splat(49, 128, 40, 9)
    drag(20, 98, 178)
    cable(16, 30, 4)
    im = tall(im)
else:
    sys.exit("no such scene: " + which)
im.save(target)

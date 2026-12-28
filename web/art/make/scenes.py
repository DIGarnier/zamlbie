"""The moving scenes behind the menu and after a game, and a still of each one.

    python3 scenes.py [<directory> [<scene>...]]

It takes half a minute, and needs numpy and Pillow. People are modelled in body.py as rounded
shapes, seen from the side; the walls are painted by background.py. Here is where they go in
each frame, and how little light there is.
"""

import math, os, subprocess, sys, tempfile
from concurrent.futures import ProcessPoolExecutor
import numpy as np
from PIL import Image
import body
import favicon

here = os.path.dirname(os.path.abspath(__file__))
frame_ms = 75


# Everyone, in each of their poses. Runners have 8, that make two steps.
def sprite(key):
    who, i = key
    if who in ("zombie 1", "zombie 2", "zombie 5"):
        model, low, paint = body.zrun(i, seed=int(who[-1]))
        return body.render(model, 128, 112, 1.22, (46, 109 - low * 1.22), -0.42, paint)
    if who == "human":
        model, low, paint = body.hrun(i)
        return body.render(model, 128, 112, 1.1, (46, 109 - low * 1.1), -0.42, paint)
    if who == "cornered":
        model, low, paint = body.hcower(i)
        return body.render(model, 90, 112, 1.34, (45, 109 - low * 1.34), -math.pi / 2, paint)
    if who == "far":
        model, _, paint = body.zstand()
        return body.render(model, 80, 112, 1.25, (40, 65), -math.pi / 2, paint)
    if who == "nearer":
        model, _, paint = body.zstand(reach=0.0, tilt=10, roll=20)
        return body.render(model, 150, 170, 2.7, (75, 150), -math.pi / 2, paint)
    if who == "back":
        sway = math.sin(2 * math.pi * i / 8)
        model, _, paint = body.zstand(reach=0.6, tilt=10 + 3 * sway, roll=16 + 7 * sway)
        return body.render(model, 130, 170, 2.1, (65, 96), math.pi / 2 + 0.35, paint)
    # Right in front of the glass.
    model, _, paint = body.zstand(
        tilt=6 + 3 * i, roll=(12, 22, 17, -9)[i], gape=(0.8, 1.15, 1.5, 1.75)[i]
    )
    w, h, scale, origin = {
        "face": (200, 190, 5.4, (100, 252)),
        "small face": (98, 100, 3.1, (49, 140)),
    }[who]
    return body.render(
        model, w, h, scale, origin, -math.pi / 2, paint, light=(0.1, -0.95, 0.32)
    )


runners = ("zombie 1", "zombie 2", "zombie 5", "human", "cornered", "back")
poses = [(who, i) for who in runners for i in range(8)]
poses += [("far", 0), ("nearer", 0)]
poses += [(who, i) for who in ("face", "small face") for i in range(4)]
sprites, walls = {}, {}


def pose(who, f):
    return (sprites[(who, f % 8)], None)


BAY = np.array([[0, 8, 2, 10], [12, 4, 14, 6], [3, 11, 1, 9], [15, 7, 13, 5]]) / 16 - 0.47


def step(L, n=12, k=0.6):
    h, w = L.shape[:2]
    b = np.tile(BAY, (h // 4 + 1, w // 4 + 1))[:h, :w, None]
    return np.clip(np.floor(L * n + b * k + 0.5) / n, 0, None)


def col(a):
    return np.array(a, float)


def light(
    bg,
    who=(),
    lamps=(),
    glows=(),
    amb=(0.066, 0.086, 0.088),
    floor=146,
    red=None,
    title=None,
    front=(),
):
    """who: (sprite, x, y, how much light it takes, flip); front: the same, before everything, lit by the lamp only"""
    im = np.array(bg.convert("RGB")) / 255.0
    h, w = im.shape[:2]
    Y, X = np.mgrid[0:h, 0:w].astype(float)
    L = np.ones((h, w, 3)) * col(amb) * (1 - 0.5 * np.clip((20 - Y) / 20, 0, 1))[..., None]
    haze = np.zeros((h, w, 3))
    neon = None
    if title is not None:
        t, tx, ty, on = title
        t = np.array(t) / 255.0
        th, tw = t.shape[:2]
        gr = (t[..., 3] > 0.5) & (t[..., 1] > t[..., 0])
        rd = (t[..., 3] > 0.5) & ~gr
        s = im[ty : ty + th, tx : tx + tw]
        s[rd] = t[rd][:, :3]
        neon = np.zeros((h, w), bool)
        neon[ty : ty + th, tx : tx + tw] = gr
        rp = np.zeros((h, w), bool)
        rp[ty : ty + th, tx : tx + tw] = rd
        k = np.exp(-((np.arange(-24, 25) / 9.0) ** 2))
        k /= k.sum()
        q = neon.astype(float)
        q = np.apply_along_axis(np.convolve, 1, q, k, "same")
        q = np.apply_along_axis(np.convolve, 0, q, k, "same")
        L += q[..., None] * col((0.42, 0.80, 0.50)) * 0.85 * on
        L[rp] += col((0.62, 0.42, 0.4))
    M = np.zeros((h, w), bool)
    K = np.ones((h, w))
    eyes = []
    torch = []

    def put(e):
        (a, t), x, y, k, fl = e
        a = a[:, ::-1] if fl else a
        H_, W_ = a.shape[:2]
        x, y = int(x), int(y)
        x0, x1, y0, y1 = max(0, x), min(w, x + W_), max(0, y), min(h, y + H_)
        if t:
            torch.append((x + (W_ - 1 - t[0] if fl else t[0]), y + t[1], -1 if fl else 1))
        if x1 <= x0:
            return
        s = a[y0 - y : y1 - y, x0 - x : x1 - x]
        m = s[..., 3] > 0
        g = im[y0:y1, x0:x1]
        g[m] = s[m][:, :3] / 255.0
        M[y0:y1, x0:x1] |= m
        K[y0:y1, x0:x1][m] = k
        e = m & (s[..., 0] == 255) & (s[..., 1] == 42) & (s[..., 2] == 24)
        eyes[:] = [
            (u, v)
            for u, v in eyes
            if not (y0 <= u < y1 and x0 <= v < x1 and m[u - y0, v - x0])
        ] + [(y0 + u, x0 + v) for u, v in zip(*np.nonzero(e))]

    for e in who:
        x, y = e[1], e[2]
        c = x + (e[0][0].shape[1] - 46 if e[4] else 46)
        if e[0][0].shape[0] == 112 and y + 109 < h:
            a = int(y + 108)
            g = im[a : a + 4]
            g[:, max(0, int(c - 26)) : max(0, int(min(w, c + 34)))] *= 0.4
        put(e)
    for lx, k in lamps:
        if k <= 0:
            continue
        d = Y - 12
        sp = 24 + d * 0.40
        wall = np.exp(-(((X - lx) / sp) ** 2)) * np.exp(-np.clip(d, 0, None) / 115) * (d > 0)
        pool = np.exp(-(((X - lx) / 60) ** 2) - ((Y - 174) / 26) ** 2) * 0.75
        v = np.where(
            (Y < floor) | M, np.maximum(wall, M * np.exp(-(((X - lx) / 64) ** 2)) * 0.62), pool
        )
        L += v[..., None] * col((0.90, 0.95, 0.72)) * k
        haze += (
            (
                np.exp(-(((X - lx) / (22 + d * 0.34)) ** 4))
                * np.exp(-np.clip(d, 0, None) / 80)
                * (d > 0)
            )[..., None]
            * col((0.5, 0.56, 0.42))
            * 0.09
            * k
        )
        r = (abs(X - lx) < 24) & (Y >= 4) & (Y <= 9)
        im[r] = (0.95, 1, 0.88)
        L[r] = max(0.2, k) * 1.05
    for gx, gy, r, c, k in glows:
        L += np.exp(-(((X - gx) ** 2 + (Y - gy) ** 2) / r**2))[..., None] * col(c) * k
    for tx, ty, dr in torch:
        dx = (X - tx) * dr
        dy = Y - ty - dx * 0.06
        an = dy / np.maximum(dx, 1)
        fo = (dx > 1) * np.exp(-dx / 115)
        c = np.exp(-((an / 0.30) ** 4)) * fo * np.clip(dx / 10, 0, 1)
        co = np.exp(-((an / 0.15) ** 4)) * fo
        L += ((c * 0.75 + co * 0.45) * ~M)[..., None] * col((1.0, 0.9, 0.64))
        haze += (c * np.exp(-dx / 55))[..., None] * col((0.5, 0.44, 0.28)) * 0.40
        L += (
            np.exp(-(((X - tx) ** 2 + (Y - ty) ** 2) / 24**2))[..., None]
            * col((0.8, 0.68, 0.44))
            * 0.7
        )
    if red is not None:
        L = L * col((1, 0.5, 0.5)) + red(X, Y)[..., None] * col((1.0, 0.10, 0.08))
    L = np.where(M[..., None], (L * 1.05 + col(amb) * 1.5) * K[..., None], L)
    out = im * step(L) + step(haze, 14, 0.9)
    if neon is not None:
        m = neon & ~M
        e = m & ~np.roll(m, -1, 0)
        out[m] = col((0.66, 0.86, 0.60)) * (0.13 + 0.80 * on)
        out[e] *= 0.6
    for e in front:  # right before the glass: it hides what gives light too
        (a, _), x, y, k, fl = e
        H_, W_ = a.shape[:2]
        x, y = int(x), int(y)
        x0, x1, y0, y1 = max(0, x), min(w, x + W_), max(0, y), min(h, y + H_)
        s = a[y0 - y : y1 - y, x0 - x : x1 - x]
        m = s[..., 3] > 0
        yy = np.linspace(1, 0, y1 - y0)[:, None]
        l = np.repeat((k * (0.30 + 0.85 * yy**1.2))[:, :, None], x1 - x0, 1) * col(
            (0.92, 0.96, 0.76)
        )
        v = s[..., :3] / 255.0 * step(l, 14, 0.5)
        q = (s[..., 0] == 255) & (s[..., 1] == 42) & (s[..., 2] == 24) & m
        g = out[y0:y1, x0:x1]
        g[m] = v[m]
        eyes = [
            (u, v_)
            for u, v_ in eyes
            if not (y0 <= u < y1 and x0 <= v_ < x1 and m[u - y0, v_ - x0])
        ] + [(y0 + u, x0 + v_) for u, v_ in zip(*np.nonzero(q))]
    G = np.zeros((h, w))
    for y, x in eyes[:260]:
        G[max(0, y - 7) : y + 8, max(0, x - 9) : x + 10] += np.exp(
            -((Y - y) ** 2 + (X - x) ** 2) / 12
        )[max(0, y - 7) : y + 8, max(0, x - 9) : x + 10]
    out[..., 0] += 0.34 * (1 - np.exp(-G * 0.35))
    for y, x in eyes:
        out[y, x] = (1, 0.20, 0.09)
    return Image.fromarray((np.clip(out, 0, 1) * 255).astype(np.uint8))


def hum(f):  # a tired lamp; it never flashes fast
    q = f % 44
    return (
        0.35 if q in (11, 12, 13) else 0.15 if 27 <= q <= 31 else 0.8 if q in (20, 21) else 1
    )


sign = Image.open(os.path.join(here, "sign.png"))
small_sign = sign.resize((83, 27), 0)
tank = (0.10, 0.42, 0.24)


def title_wide(f):
    """a horde after someone; then the lamp dies, and something comes closer each time"""
    x, y = -150 + f * 8, 77
    lamp, neon, who, front = hum(f) * 0.62, 1, [], []
    if x < 760:
        for n, behind, dy, lit, ph in (
            ("zombie 5", 300, -5, 0.45, 3),
            ("zombie 2", 236, -7, 0.45, 6),
            ("zombie 1", 196, -4, 0.55, 1),
            ("zombie 5", 150, -3, 0.8, 4),
        ):
            who.append((pose(n, f + ph), x - behind, y + dy, lit, 0))
        who += [(pose("zombie 1", f), x - 88, y, 1.1, 0), (pose("human", f + 3), x, y, 1.5, 0)]
    q = f - 86
    if q >= 0:
        lamp, neon = 0, 0.10
        if 9 <= q < 17:
            lamp, neon, who = 0.62, 1, [(pose("far", 0), 62, 72, 1.0, 0)]
        if 23 <= q < 31:
            lamp, neon, who = 0.60, 1, [(pose("nearer", 0), 24, 34, 1.05, 0)]
        if 37 <= q < 49:
            lamp, neon = 0.5, 0.55
            shake, lit = (q % 2, 0.80) if q < 46 else (0, 0.5)
            front = [(pose("face", min(3, (q - 37) // 3)), shake, 26, lit, 0)]
        if 49 <= q < 53:
            front = [(pose("face", 3), 0, 26, 0.10, 0)]
    glows = [
        (70, 88, 50, tank, 0.42 + 0.1 * lamp),
        (250, 52, 58, (0.10, 0.40, 0.24), 0.42),
    ]
    sign_at = (sign, 8, 14, neon)
    return light(walls["title-wide"], who, [(96, lamp)], glows, title=sign_at, front=front)


def title_tall(f):
    x, y = -60 + f * 6, 95
    lamp, neon, who, front = hum(f) * 0.42, 1, [], []
    if x < 560:
        for n, behind, dy, lit, ph in (
            ("zombie 5", 250, -5, 0.5, 3),
            ("zombie 2", 190, -6, 0.5, 6),
            ("zombie 1", 140, -3, 0.8, 1),
        ):
            who.append((pose(n, f + ph), x - behind, y + dy, lit, 0))
        who += [(pose("zombie 1", f), x - 78, y, 1.1, 0), (pose("human", f + 3), x, y, 1.5, 0)]
    q = f - 80
    if q >= 0:
        lamp, neon = 0, 0.10
        if 9 <= q < 17:
            lamp, neon, who = 0.42, 1, [(pose("far", 0), 9, 92, 1.2, 0)]
        if 23 <= q < 34:
            lamp, neon = 0.35, 0.6
            lit = 0.95 if q < 31 else 0.6
            front = [(pose("small face", min(3, (q - 23) // 3)), q % 2, 112, lit, 0)]
        if 34 <= q < 38:
            front = [(pose("small face", 3), 0, 112, 0.12, 0)]
    glows = [(49, 60, 56, tank, 0.42)]
    sign_at = (small_sign, 7, 15, neon)
    return light(walls["title-tall"], who, [(52, lamp)], glows, title=sign_at, front=front)


def escaped(f, shape):
    """daylight through the open door, and the alarm turning"""
    turn = f / 24 * 2 * math.pi
    alarm = lambda X, Y: (
        0.16
        + 0.62
        * np.exp(-(((X - 170 - 120 * math.cos(turn)) / 58) ** 2))
        * max(0, math.sin(turn) * 0.5 + 0.5)
    ) * np.where(Y < 16, 0.35, 1)
    who = [
        (pose("zombie 2", f + 5), 96, 71, 0.75, 1),
        (pose("zombie 5", f + 2), 150, 72, 0.7, 1),
        (pose("zombie 1", f), 60, 77, 1.15, 1),
        (pose("human", f + 3), -12, 77, 1.1, 1),
    ]
    if shape == "-tall":
        who = [
            (pose("zombie 1", f), 32, 78, 1.15, 1),
            (pose("human", f + 3), -26, 80, 1.1, 1),
        ]
    wall = walls["escaped" + shape]
    im = light(wall, who, (), (), amb=(0.04, 0.03, 0.035), red=alarm)
    a = np.array(im) / 255.0
    h, w = a.shape[:2]
    Y, X = np.mgrid[0:h, 0:w].astype(float)
    someone = np.zeros((h, w), bool)
    for (s, _), x, y, _, _ in who:
        s = s[:, ::-1, 3] > 0
        x0, x1, y1 = max(0, x), min(w, x + s.shape[1]), min(h, y + s.shape[0])
        someone[y:y1, x0:x1] |= s[: y1 - y, x0 - x : x1 - x]
    middle, half = 31 + (Y - 146) * 0.35, 20 + (Y - 146) * 0.95
    beam = (Y >= 146) & (abs(X - middle) < half)
    beam = (beam * (1 - 0.45 * (Y - 146) / 54))[..., None]
    a = np.where(
        someone[..., None],
        a + (beam > 0) * col((0.10, 0.09, 0.05)),
        a + beam * np.array(wall) / 255.0 * col((1.1, 1.06, 0.84)),
    )
    rim = someone & ~np.roll(someone, 1, 1) & (X < 120) & (X > 20)
    a[rim] += col((0.55, 0.50, 0.36)) * np.clip(1 - (X[rim] - 20) / 110, 0, 1)[:, None]
    halo = np.exp(-(((X - 32) / 30) ** 2 + ((Y - 95) / 56) ** 2)) * (Y < 146)
    halo = halo * ~((abs(X - 32) <= 21) & (Y > 46)) * ~someone
    a += halo[..., None] * col((0.40, 0.36, 0.24))
    door = (X >= 11) & (X < 53) & (Y >= 49) & (Y < 141) & ~someone
    a[door] = col((0.94, 0.92, 0.80))
    a[door & (X < 15)] = 1
    return Image.fromarray((np.clip(a, 0, 1) * 255).astype(np.uint8))


def caught(f, shape):
    """a door that stays shut, and nowhere left to go"""
    turn = f / 24 * 2 * math.pi
    lamp = 0.72 if f % 24 not in (9, 10, 15) else 0.42
    reach = 3 * math.sin(turn)
    if shape == "-wide":
        x = 88
        who = [
            (pose("zombie 1", f + 4), x + 74, 68, 0.9, 1),
            (pose("zombie 2", f + 5), x + 30, 64, 1.0, 1),
            (pose("zombie 5", f + 1), x - 166, 64, 1.0, 0),
            (pose("cornered", f), x - 45, 69, 1.5, 0),
            (pose("zombie 1", f), int(x - 127 + reach), 74, 1.9, 0),
            (pose("zombie 5", f + 3), int(x + 1 - reach), 72, 1.9, 1),
        ]
        backs = [(f, x - 160 + reach / 2, 70, 0.16), (f + 4, x + 42 - reach / 2, 76, 0.13)]
    else:
        x = 49
        who = [
            (pose("zombie 5", f + 1), int(x - 120 + reach / 2), 60, 1.2, 0),
            (pose("cornered", f), x - 45, 76, 1.5, 0),
            (pose("zombie 5", f + 3), int(x - 9 - reach), 70, 1.9, 1),
            (pose("zombie 1", f), int(x - 122 + reach), 86, 1.9, 0),
        ]
        backs = [(f + 4, x + 4 - reach / 2, 98, 0.13)]
    front = [(pose("back", i), int(at), y, lit, 0) for i, at, y, lit in backs]
    glows = [(x + 31, 87, 30, (0.75, 0.06, 0.05), 0.8)]
    return light(
        walls["caught" + shape], who, [(x, lamp)], glows, amb=(0.05, 0.05, 0.055), front=front
    )


# With how many frames they have, and which one says most when nothing moves.
scenes = {
    "title-wide": (title_wide, 150, 36),
    "title-tall": (title_tall, 126, 17),
    "escaped-wide": (lambda f: escaped(f, "-wide"), 24, 6),
    "escaped-tall": (lambda f: escaped(f, "-tall"), 24, 6),
    "caught-wide": (lambda f: caught(f, "-wide"), 24, 0),
    "caught-tall": (lambda f: caught(f, "-tall"), 24, 0),
}


# The face of the zombie that comes close at the end of the title. Phones cut the edges off.
def save_icons(directory):
    scene = title_wide(130)
    for size in (180, 192, 512):
        dot = size // 90
        side = -(-size // dot)
        left, top = 102 - side // 2, 102 - side // 2
        face = scene.crop((left, top, left + side, top + side))
        icon = face.resize((dot * side,) * 2, Image.NEAREST).crop((0, 0, size, size))
        icon.save(os.path.join(directory, f"icon-{size}.png"), optimize=True)


def paint_wall(name):
    with tempfile.TemporaryDirectory() as there:
        path = os.path.join(there, "wall.png")
        subprocess.run(
            [sys.executable, os.path.join(here, "background.py"), name, path], check=True
        )
        return Image.open(path).convert("RGB")


def set_up(*all_that_is_drawn):
    globals()["sprites"], globals()["walls"] = all_that_is_drawn


def draw(job):
    name, f = job
    return scenes[name][0](f)


def save(name, frames, directory):
    still = os.path.join(directory, name + ".png")
    # It starts to move from the still picture, which is there first.
    first = scenes[name][2]
    frames = frames[first:] + frames[:first]
    frames[0].save(still, optimize=True)
    moving = os.path.join(directory, name + ".webp")
    # With less, blood on dark walls becomes blurry. No frame but the first is a whole picture,
    # as nobody jumps to the middle.
    more = dict(duration=frame_ms, loop=0, quality=93, method=6, kmin=0, kmax=0)
    frames[0].save(moving, save_all=True, append_images=frames[1:], **more)
    print(name, os.path.getsize(still) // 1024, "KB,", os.path.getsize(moving) // 1024, "KB")


if __name__ == "__main__":
    directory = sys.argv[1] if len(sys.argv) > 1 else os.path.dirname(here)
    chosen = sys.argv[2:] or list(scenes)
    with ProcessPoolExecutor() as pool:
        of_walls = pool.map(paint_wall, chosen)
        drawn = dict(zip(poses, pool.map(sprite, poses)))
        for picture in drawn.values():
            picture[0] = 0
        painted = dict(zip(chosen, of_walls))
    with ProcessPoolExecutor(initializer=set_up, initargs=(drawn, painted)) as pool:
        saving = []
        for name in chosen:
            frames = pool.map(draw, [(name, f) for f in range(scenes[name][1])], chunksize=4)
            saving.append((name, frames))
        jobs = [pool.submit(save, name, list(frames), directory) for name, frames in saving]
        if "title-wide" in chosen:
            jobs.append(pool.submit(save_icons, directory))
            jobs.append(pool.submit(favicon.save, directory))
        for done in jobs:
            done.result()

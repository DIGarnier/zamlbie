import math, numpy as np, random
from PIL import Image

hxc = lambda s: np.array([int(s[i : i + 2], 16) for i in (0, 2, 4)], float)
# five tones each, from the dark to the light
RAMP = {
    k: np.array([hxc(c) for c in v.split()])
    for k, v in dict(
        skin="17160f 34352a 5d5f4b 8a8b70 b4b295",
        raw="1c0506 3f0b0d 6b1515 8f2420 b5483a",
        coat="14181a 333b3b 5d6763 868f86 aeb3a4",
        blood="120203 2c0608 4c0a0d 701114 98201d",
        rag="07090c 12161b 20272e 303a42 455058",
        hair="050505 0d0c0b 171513 25211d 373029",
        teeth="2a2416 5b5136 948660 bfb086 ddd2ab",
        nail="0a0908 15130f 25211a 3a342a 554c3d",
        mouth="060101 0b0202 140304 1f0506 2c0809",
        eye="ff2a18 ff2a18 ff2a18 ff2a18 ff2a18",
        face="24130d 57341f 95694c c4967a e2bb9c",
        yel="1b1005 4d300c 8a5e18 bb8829 ddb04e",
        band="4a5250 7e8a86 aab6b0 cfd8d2 eef3ec",
        jean="070b12 121c2b 1f3048 304868 47648a",
        boot="070606 14100e 261e19 3a2f27 52443a",
        hum="0c0705 22130c 3a2115 55321f 73472d",
        torch="05070a 0f141a 1c242c 2e3943 46535f",
        lens="fffbe0 fffbe0 fffbe0 fffbe0 fffbe0",
        white="4a4c48 8d908a bfc1b8 dcdcd0 f0efe2",
    ).items()
}
MAT = list(RAMP)
MI = {m: i for i, m in enumerate(MAT)}


class Model:
    def __init__(s):
        s.p = []

    def cap(s, a, b, ra, rb, mat, k=0, fn=None):
        s.p.append(("c", np.array(a, float), np.array(b, float), ra, rb, MI[mat], k, fn))

    def ell(s, c, r, mat, R=None, k=0, sub=False, fn=None):
        s.p.append(
            ("s" if sub else "e", np.array(c, float), np.array(r, float), R, 0, MI[mat], k, fn)
        )

    def field(s, Q):
        D = np.full(Q.shape[:-1], 1e3)
        M = np.zeros(Q.shape[:-1], int)
        for t, a, b, r, q, m, k, fn in s.p:
            if t == "c":
                ba = b - a
                pa = Q - a
                h = np.clip((pa @ ba) / max(ba @ ba, 1e-6), 0, 1)
                d = np.linalg.norm(pa - h[..., None] * ba, axis=-1) - (r + (q - r) * h)
            else:
                v = (Q - a) if r is None else (Q - a) @ r
                n = np.linalg.norm(v / b, axis=-1)
                d = (n - 1) * min(b) * np.where(n > 1, 1.0, 1.0)
            if fn is not None:
                d = d + fn(Q)
            if t == "s":
                w = -d > D
                D = np.maximum(D, -d)
                M = np.where(w & (D < 1.2), m, M) if m != MI["skin"] else M
            else:
                w = d < D
                if k:
                    h = np.clip(0.5 + 0.5 * (D - d) / k, 0, 1)
                    D2 = D * (1 - h) + d * h - k * h * (1 - h)
                else:
                    D2 = np.minimum(D, d)
                M = np.where(w, m, M)
                D = D2
        return D, M


def yaw(a):
    c, s = math.cos(a), math.sin(a)
    return np.array([[c, 0, s], [0, 1, 0], [-s, 0, c]])  # model -> view


def render(
    mod,
    w,
    h,
    sc,
    org,
    ya=0,
    paint=None,
    light=(0.25, -0.86, 0.45),
    outline=True,
    amb=0.10,
    steps=46,
    far=34,
):
    """org: where the model's origin lands. x to the right, y down, z to the viewer."""
    A = yaw(ya)
    Y, X = np.mgrid[0:h, 0:w].astype(float)
    o = np.stack([(X + 0.5 - org[0]) / sc, (Y + 0.5 - org[1]) / sc, np.full_like(X, far)], -1)
    t = np.zeros((h, w))
    al = np.ones((h, w), bool)
    hit = np.zeros((h, w), bool)
    ray = np.array([0, 0, -1.0])
    for _ in range(steps):
        idx = al.nonzero()
        if not len(idx[0]):
            break
        q = (o[idx] + t[idx][:, None] * ray) @ A
        d, _m = mod.field(q)
        t[idx] += np.maximum(d * 0.85, 0.02)
        hh = d < 0.06
        ii = (idx[0][hh], idx[1][hh])
        hit[ii] = True
        al[ii] = False
        g = t[idx] > 2 * far
        al[(idx[0][g], idx[1][g])] = False
    # those that still graze a surface are a hit too
    idx = hit.nonzero()
    q = o[idx] + t[idx][:, None] * ray
    qm = q @ A
    d0, m = mod.field(qm)
    e = 0.12
    n = np.stack(
        [
            mod.field(qm + np.eye(3)[i] * e)[0] - mod.field(qm - np.eye(3)[i] * e)[0]
            for i in range(3)
        ],
        -1,
    )
    n /= np.linalg.norm(n, axis=-1, keepdims=True) + 1e-9
    nv = n @ A.T
    l = np.array(light)
    l = l / np.linalg.norm(l)
    lam = np.clip(nv @ l, 0, 1)
    ao = (
        np.clip(mod.field(qm + n * 2.2)[0] / 2.2, 0, 1) * 0.55
        + np.clip(mod.field(qm + n * 0.8)[0] / 0.8, 0, 1) * 0.45
    )
    v = (amb + lam * 0.95 + 0.16 * np.clip(nv[:, 2], 0, 1)) * (0.25 + 0.75 * ao)
    if paint is not None:
        m, v = paint(qm, m, v, n)
    lev = np.clip(np.floor(v * 5), 0, 4).astype(int)
    tab = np.stack([RAMP[k] for k in MAT])
    col = tab[m, lev]
    out = np.zeros((h, w, 4), np.uint8)
    out[idx] = np.concatenate([col, np.full((len(col), 1), 255.0)], 1).astype(np.uint8)
    if outline:
        z = np.full((h, w), 1e3)
        z[idx] = t[idx]
        H = hit
        near = np.zeros((h, w), bool)
        edge = np.zeros((h, w), bool)
        for dy, dx in ((0, 1), (0, -1), (1, 0), (-1, 0)):
            s = np.roll(H, (dy, dx), (0, 1))
            near |= s & ~H
            zz = np.roll(z, (dy, dx), (0, 1))
            edge |= H & s & (zz < z - 3.2)
        out[near] = (6, 7, 7, 255)
        out[edge, :3] = (out[edge, :3] * 0.35).astype(np.uint8)
    return out


V = lambda a, l: np.array([math.sin(math.radians(a)) * l, math.cos(math.radians(a)) * l, 0.0])


def noise3(q, s, seed=0):
    q = q * s
    i = np.floor(q).astype(int)
    f = q - i
    f = f * f * (3 - 2 * f)
    r = 0
    H = lambda a, b, c: (
        (np.sin(a * 127.1 + b * 311.7 + c * 74.7 + seed * 13.3) * 43758.5453) % 1
    )
    for a in (0, 1):
        for b in (0, 1):
            for c in (0, 1):
                r = r + H(i[..., 0] + a, i[..., 1] + b, i[..., 2] + c) * np.where(
                    a, f[..., 0], 1 - f[..., 0]
                ) * np.where(b, f[..., 1], 1 - f[..., 1]) * np.where(
                    c, f[..., 2], 1 - f[..., 2]
                )
    return r


def frame(f, roll=0):  # head's own axes: forward tilted by f degrees down, rolled to a side
    a = math.radians(f)
    F = np.array([math.cos(a), math.sin(a), 0])
    U = np.array([math.sin(a), -math.cos(a), 0])
    S = np.array([0, 0, 1.0])
    r = math.radians(roll)
    U2 = U * math.cos(r) + S * math.sin(r)
    S2 = S * math.cos(r) - U * math.sin(r)
    return F, U2, S2


def zhead(M, c, tilt=0, roll=0, gape=1.0, hair=True, seed=1, turn=0, eyes=True):
    F, U, S = frame(tilt, roll)
    T = yaw(-turn)
    F, U, S = T @ F, T @ U, T @ S
    P = lambda f, u, s: c + F * f + U * u + S * s
    R = np.stack([F, U, S], 1)
    g = gape
    M.ell(P(-0.8, 1.6, 0), (7.0, 7.0, 5.9), "skin", R)
    M.ell(P(2.0, -2.2, 0), (4.7, 5.0, 4.3), "skin", R, k=1.6)
    for s in (-1, 1):
        M.cap(P(5.3, 1.9, s * 1.2), P(4.0, 1.6, s * 4.2), 0.95, 0.8, "skin", k=0.9)
        M.cap(P(4.6, -2.6, s * 2.6), P(0.8, -1.8, s * 5.0), 0.85, 0.7, "skin", k=0.8)
    for s in (-1, 1):
        M.ell(P(6.2, -0.35, s * 2.35), (2.7, 1.75, 1.7), "mouth", R, sub=True)
        M.ell(P(3.2, -5.2, s * 5.4), (3.2, 2.4, 2.0), "skin", R, k=0, sub=True)
    M.ell(P(7.1, -3.4, 0), (1.7, 1.35, 0.85), "mouth", R, sub=True)
    J = lambda f, u, s: P(f * 1.0 - (g * 1.6), u - g * 3.4, s)
    M.ell(P(1.9, -7.2 - g * 1.2, 0), (3.1, 2.2 + g * 2.2, 2.9), "mouth", R)
    M.cap(P(-0.8, -4.2, 4.3), J(1.2, -7.6, 3.7), 1.25, 1.2, "skin", k=0.6)
    M.cap(P(-0.8, -4.2, -4.3), J(1.2, -7.6, -3.7), 1.25, 1.2, "skin", k=0.6)
    M.cap(J(1.2, -7.6, 3.7), J(5.4, -8.7, 1.1), 1.2, 1.2, "skin", k=0.6)
    M.cap(J(1.2, -7.6, -3.7), J(5.4, -8.7, -1.1), 1.2, 1.2, "skin", k=0.6)
    M.cap(J(5.4, -8.7, 1.1), J(5.4, -8.7, -1.1), 1.25, 1.25, "skin", k=0.6)
    r = random.Random(seed)
    for i in range(-4, 5):  # teeth, some are missing
        a = i / 4.6 * 1.25
        f, s = 2.0 + 3.9 * math.cos(a), 3.5 * math.sin(a)
        if i != 3:
            M.cap(P(f, -5.6, s), P(f + 0.15, -7.2 - r.random() * 0.9, s), 0.52, 0.30, "teeth")
        if i not in (-2, 2):
            M.cap(
                J(f - 0.2, -7.8, s * 0.86),
                J(f - 0.1, -6.5 + r.random() * 0.7, s * 0.86),
                0.50,
                0.28,
                "teeth",
            )
    for s, b in ((1, 3.9), (-1, 3.8), (1, 3.0)):
        M.cap(
            P(1.6 if b > 3.5 else 3.1, -5, s * b),
            J(2.0 if b > 3.5 else 3.2, -7.4, s * b),
            0.33,
            0.30,
            "raw",
        )  # what still holds the jaw
    if eyes:
        for s in (-1, 1):
            M.ell(P(5.0, -0.35, s * 2.3), (0.55, 0.55, 0.62), "eye")
    if hair:
        for i in range(26):
            a = r.uniform(-2.7, 2.7)
            u = r.uniform(4.2, 7.6)
            q = max(0, 1 - ((u - 1.6) / 7) ** 2) ** 0.5
            f, s = -0.8 + 7.1 * q * math.cos(a), 5.95 * q * math.sin(a)
            L = r.uniform(4, 13)
            p0 = P(f, u, s)
            p1 = (
                p0
                + np.array([0, 1, 0]) * L * 0.45
                + (F * math.cos(a) + S * math.sin(a)) * (1.9 + 1.5 * (u > 6))
            )
            p2 = p1 + np.array([-0.9 + r.uniform(-0.8, 0.8), L * 0.62, r.uniform(-0.8, 0.8)])
            M.cap(p0, p1, 0.42, 0.36, "hair")
            M.cap(p1, p2, 0.36, 0.14, "hair")


def hand(M, w, d, down, spread, seed, mat="skin", curl=1.0, L=1.0):
    d = np.array(d, float)
    d /= np.linalg.norm(d)
    dn = np.array(down, float)
    dn -= d * (dn @ d)
    dn /= np.linalg.norm(dn)
    sd = np.cross(d, dn)
    r = random.Random(seed)
    pm = w + d * 2.6 * L
    M.cap(w, pm, 1.15, 1.5, mat, k=0.5)
    for i, s in enumerate((-1.6, -0.55, 0.55, 1.6)):
        b = pm + sd * s * 0.9
        a = math.radians((r.uniform(-8, 26)) * curl)
        m = b + (d * math.cos(a) + dn * math.sin(a) + sd * s * 0.18 * spread) * 3.6 * L
        a += math.radians(r.uniform(20, 52) * curl)
        e = m + (d * math.cos(a) + dn * math.sin(a) + sd * s * 0.10 * spread) * 3.0 * L
        a += math.radians(22 * curl)
        n = e + (d * math.cos(a) + dn * math.sin(a)) * 1.7 * L
        M.cap(b, m, 0.74, 0.60, mat)
        M.cap(m, e, 0.62, 0.46, mat)
        M.cap(e, n, 0.42, 0.10, "nail")
    b = w + d * 1.0 + sd * 1.3
    m = b + (d * 0.5 + dn * 0.7 + sd * 0.7) * 2.8 * L
    M.cap(b, m, 0.75, 0.55, mat)
    M.cap(m, m + (d * 0.8 + dn * 0.6) * 2.4 * L, 0.5, 0.12, "nail")


def lg(M, hip, ph, amp, off, knee, tl, sl, mats, z, bare, boot):
    th = off + amp * math.sin(ph)
    kn = 14 + knee * max(0, math.cos(ph + 0.35))
    h = hip + np.array([0, 0, z])
    k = h + V(th, tl)
    sh = th - kn
    f = k + V(sh, sl)
    fa = sh + 80 - (0 if math.sin(ph) > -0.2 else 36)
    toe = f + V(fa, 6.4)
    M.cap(h, k, 3.5, 2.5, mats[0])
    if bare:
        M.cap(k, k + V(sh, sl * 0.45), 2.4, 2.3, mats[0])
        M.cap(k + V(sh, sl * 0.4), f, 1.45, 1.25, mats[1])
    else:
        M.cap(k, f, 2.6, 2.0, mats[0])
    M.cap(f, toe, 1.7 if bare else 2.2, 1.1 if bare else 1.7, boot)
    return max(f[1] + (1.7 if bare else 2.2), toe[1] + (1.1 if bare else 1.7))


def zpaint(seed, chest, ax, fr):
    """rot, and blood that came down from the mouth"""

    def p(q, m, v, n):
        r = q - chest
        t = r @ ax
        f = r @ fr
        n1 = noise3(q, 0.34, seed)
        n2 = noise3(q, 0.9, seed + 3)
        m = m.copy()
        v = v * (0.86 + 0.30 * n2)
        c = m == MI["coat"]
        arm = f > 7.5
        b = (
            c
            & (~arm | (n1 > 0.62))
            & ((f * 0.16 - np.abs(r[:, 2]) * 0.05 + n1 * 1.15 + 0.02 * t > 0.98) | (n2 > 0.86))
        )
        m[b] = MI["blood"]
        v[b] *= 1.05
        s = m == MI["skin"]
        w = s & (n1 > 0.80)
        m[w] = MI["raw"]
        v = np.where(s & (n2 < 0.25), v * 0.62, v)
        return m, v

    return p


def zrun(i, N=8, seed=1, sway=0):
    ph = 2 * math.pi * i / N
    r = random.Random(seed * 50 + i)
    jit = lambda a: r.uniform(-a, a)
    M0 = Model()
    hip = np.zeros(3)
    lo = max(
        lg(M0, hip, ph, 34, 14, 48, 17.5, 17, ("rag", "skin"), 2.6, True, "skin"),
        lg(M0, hip, ph + math.pi, 27, 8, 66, 17.5, 17, ("rag", "skin"), -2.6, False, "boot"),
    )
    M = Model()
    lg(M, hip, ph, 34, 14, 48, 17.5, 17, ("rag", "skin"), 2.6, True, "skin")
    lg(M, hip, ph + math.pi, 27, 8, 66, 17.5, 17, ("rag", "skin"), -2.6, False, "boot")
    lean = 30 + 4 * math.sin(ph) + jit(1.5)
    up = lambda a, l: np.array(
        [math.sin(math.radians(a)) * l, -math.cos(math.radians(a)) * l, 0]
    )
    w = up(lean - 14, 10)
    ch = w + up(lean + 4, 10.5)
    nk = ch + up(lean + 30, 6.5)
    ax = (ch - w) / np.linalg.norm(ch - w)
    fr = np.array([-ax[1], ax[0], 0])
    rib = lambda q: 0.42 * np.sin((q @ ax) * 2.5) * ((q - ch) @ fr > 0)
    M.cap(hip, w, 3.7, 2.9, "skin", k=1)
    M.cap(w, ch, 3.5, 4.5, "skin", k=1, fn=rib)
    M.cap(ch, nk, 2.5, 1.7, "skin", k=1.4)
    # the coat, open in front
    cut = (
        lambda q: np.clip(((q - ch) @ fr) - 1.2 - 1.6 * np.abs(q[..., 2]) * 0.55, 0, None)
        * 1.4
    )
    M.cap(hip + np.array([-0.6, 1, 0]), w, 5.0, 4.3, "coat", fn=cut)
    M.cap(w, ch + up(lean, 1.6), 4.4, 5.4, "coat", fn=cut)
    M.cap(
        ch + up(lean, 1.5) + np.array([0, 0, -4.6]),
        ch + up(lean, 1.5) + np.array([0, 0, 4.6]),
        2.7,
        2.7,
        "coat",
        k=1.2,
    )
    for k in range(7):  # its tails
        a = (k / 6 - 0.5) * 2.7
        b = hip + np.array([-3.9 * math.cos(a) - 0.2, 0, 4.4 * math.sin(a)])
        L = 8 + (k * 37 % 7)
        q = b + np.array([-4.2 - 2.6 * math.sin(ph + k * 0.7), L * 0.62, 0.6 * math.sin(a)])
        M.cap(b, q, 1.7, 1.25, "coat", k=0.5)
        M.cap(
            q,
            q + np.array([-2.6 - 2.4 * math.sin(ph + k * 0.7 + 0.8), L * 0.5, 0]),
            1.25,
            0.3,
            "coat",
            k=0.4,
        )
    tilt = lean - 30 + jit(7) + 6 * math.sin(ph)
    hd = nk + up(lean + 22, 6.8) + np.array([2.0, -3.4, 0])
    zhead(
        M, hd, tilt, (-16 if seed % 2 else 14) + jit(7), 0.95 + jit(0.2), seed=seed, turn=0.55
    )
    for z, p, dy in ((5.6, ph, -3), (-5.6, ph + 2.2, -15)):  # both arms up, reaching
        sh = ch + up(lean, 0.2) + np.array([0, 0, z])
        a = 80 + 7 * math.sin(p) - dy * 0.6 + jit(3)
        e = sh + V(a, 12.5) + np.array([0, 0, -z * 0.12])
        fa = a + 12 + 7 * math.cos(p) + jit(4)
        wr = e + V(fa, 12) + np.array([0, 0, -z * 0.22])
        M.cap(sh, e, 2.6, 2.0, "coat", k=0.6)
        mid = e + (wr - e) * 0.42
        M.cap(e, mid, 2.05, 2.3, "coat", k=0.4)
        for k in range(4):
            M.cap(
                mid,
                mid
                + (wr - e) * 0.16
                + np.array([0, 1.6 * math.sin(k * 1.6), 1.6 * math.cos(k * 1.6)]),
                0.9,
                0.2,
                "coat",
            )
        M.cap(mid - (wr - e) * 0.1, wr, 1.35, 1.0, "skin")
        hand(M, wr, V(fa + 4, 1), (0.15, 1, 0), 1.3, seed * 9 + i // 2, curl=0.8, L=1.1)
    return M, lo, zpaint(seed, ch, ax, fr)


def zstand(seed=3, reach=0.0, gape=1.1, tilt=8, roll=17):
    """still, in front of you"""
    M = Model()
    hip = np.zeros(3)
    for z, b in ((2.9, True), (-2.9, False)):
        k = hip + np.array([1.4, 17.5, z * 1.15])
        f = k + np.array([-1.5, 17, z * 0.2])
        M.cap(hip + np.array([0, 0, z]), k, 3.4, 2.4, "rag")
        M.cap(k, f, 2.3 if not b else 1.5, 1.9 if not b else 1.3, "rag" if not b else "skin")
        if b:
            M.cap(k, k + (f - k) * 0.35, 2.4, 2.4, "rag")
        M.cap(f, f + np.array([5.5, 1, z * 0.5]), 2.1, 1.4, "boot" if not b else "skin")
    lean = 9
    up = lambda a, l: np.array(
        [math.sin(math.radians(a)) * l, -math.cos(math.radians(a)) * l, 0]
    )
    w = up(2, 10)
    ch = w + up(12, 10.5)
    nk = ch + up(32, 6)
    ax = (ch - w) / np.linalg.norm(ch - w)
    fr = np.array([-ax[1], ax[0], 0])
    rib = lambda q: 0.45 * np.sin((q @ ax) * 2.5) * ((q - ch) @ fr > 0)
    M.ell(ch * 0.55 + w * 0.45, (4.0, 8.6, 5.4), "skin", fn=rib)
    M.cap(hip, w, 3.8, 3.0, "skin", k=1.5)
    M.cap(ch, nk, 2.4, 1.7, "skin", k=1.4)
    cut = (
        lambda q: np.clip(((q - ch) @ fr) - 0.4, 0, None)
        * np.clip(3.1 + 0.10 * (q[..., 1] + 18) - np.abs(q[..., 2] + 0.5), 0, 1.2)
        * 3
    )
    M.cap(hip + np.array([0, 3, 1.6]), ch + np.array([0, 0, 1.7]), 5.0, 4.9, "coat", fn=cut)
    M.cap(hip + np.array([0, 3, -1.6]), ch + np.array([0, 0, -1.7]), 5.0, 4.9, "coat", fn=cut)
    M.cap(
        ch + up(0, 1.6) + np.array([0, 0, -6.0]),
        ch + up(0, 1.6) + np.array([0, 0, 6.0]),
        2.5,
        2.5,
        "coat",
        k=1.5,
    )
    for k in range(9):
        a = k / 8 * 2 * math.pi * 0.82 + 0.55
        b = hip + np.array([4.2 * math.cos(a), 3, 6.0 * math.sin(a)])
        L = 8 + (k * 37 % 8)
        M.cap(
            b, b + np.array([0.7 * math.cos(a), L, 0.9 * math.sin(a)]), 1.7, 0.5, "coat", k=0.6
        )
    hd = nk + up(44, 5.4) + np.array([0.8, -3, 0])
    zhead(M, hd, tilt, roll, gape, seed=seed)
    for s in (-1, 1):
        sh = ch + up(0, 1.4) + np.array([0, 0, s * 6.6])
        a = np.array([0.10 + reach * 1.0, 1 - reach * 0.8, 0.13 * s * (1 - reach)])
        a /= np.linalg.norm(a)
        b = np.array([0.30 + reach * 1.4, 1 - reach * 0.95, 0.02 * s])
        b /= np.linalg.norm(b)
        if s < 0 and reach:
            a = np.array([0.7, 0.65, -0.1])
            b = np.array([1.0, -0.05, 0.1])
            b /= np.linalg.norm(b)
        e = sh + a * 14
        wr = e + b * 14
        M.cap(sh, e, 2.5, 1.9, "coat", k=0.6)
        M.cap(e, e + b * 5, 1.95, 2.2, "coat", k=0.4)
        M.cap(e + b * 4, wr, 1.3, 1.0, "skin")
        hand(
            M,
            wr,
            b,
            (1, 0.2, 0) if not reach else (0.1, 1, 0),
            1.2,
            seed + s,
            curl=0.7,
            L=1.25,
        )
    return M, 36.3, zpaint(seed, ch, ax, fr)


def human_body(M, lean, tilt):
    """the jacket and the head; returns where the shoulders are, and how to paint it all"""
    up = lambda a, l: np.array(
        [math.sin(math.radians(a)) * l, -math.cos(math.radians(a)) * l, 0]
    )
    hip = np.zeros(3)
    w = up(lean, 9)
    ch = w + up(lean, 9)
    nk = ch + up(lean + 4, 5)
    hd = nk + up(lean - 6, 6.6) + np.array([1.4, 0, 0])
    ax = up(lean, 1)
    M.cap(up(lean, -1), w, 5.2, 4.9, "yel", k=1)
    M.cap(w, ch, 4.9, 5.0, "yel", k=1)
    M.cap(ch + np.array([0, 0, -3.6]), ch + np.array([0, 0, 3.6]), 3.1, 3.1, "yel", k=1.5)
    M.cap(ch, nk + up(lean, 1), 3.0, 2.0, "face")
    M.cap(
        ch + up(lean, 3) + np.array([-2.6, 0, -2]),
        ch + up(lean, 3) + np.array([-2.6, 0, 2]),
        2.0,
        2.0,
        "yel",
        k=0.8,
    )  # the hood
    F, U, S = frame(tilt)
    P = lambda f, u, s: hd + F * f + U * u + S * s
    R = np.stack([F, U, S], 1)
    M.ell(P(0.6, -0.6, 0), (5.2, 6.2, 4.7), "face", R)
    M.cap(P(1.6, -4.6, 0), P(3.2, -5.0, 0), 2.6, 1.9, "face", k=1.2)
    M.cap(P(5.3, 0.2, 0), P(6.5, -1.9, 0), 0.6, 0.9, "face", k=0.7)
    for s in (-1, 1):
        M.ell(P(5.0, 0.7, s * 2.1), (1.3, 1.15, 1.15), "mouth", R, sub=True)
        M.ell(P(4.55, 0.7, s * 2.1), (0.8, 1.0, 1.0), "white", R)
        M.ell(P(5.2, 0.7, s * 2.0), (0.45, 0.5, 0.45), "mouth", R)
        M.cap(P(5.5, 2.7, s * 0.9), P(4.4, 2.2, s * 3.3), 0.45, 0.35, "hum")
        M.ell(P(-0.4, -1.2, s * 4.6), (1.2, 1.6, 0.7), "face", R)
    M.ell(P(5.0, -4.6, 0), (1.7, 1.5, 1.25), "mouth", R, sub=True)
    M.ell(P(3.9, -4.6, 0), (1.2, 1.4, 1.3), "mouth", R)
    M.ell(
        P(-0.9, 1.9, 0),
        (5.6, 5.4, 5.2),
        "hum",
        R,
        fn=lambda q: np.clip((q - P(3.4, 1.8, 0)) @ (F * 0.8 - U * 0.75), 0, None) * 1.2
        + 0.35 * np.sin(q @ F * 2.1 + q @ S * 1.3) * 0.6,
    )
    for k in range(9):
        a = (k - 4) * 0.32
        b = P(3.6 * math.cos(a), 5.6, 4.4 * math.sin(a))
        M.cap(
            b,
            b
            + F * (2.1 if abs(k - 4) < 3 else 1)
            - U * (1.6 + k % 3 * 0.5)
            + S * 0.4 * (k - 4),
            0.95,
            0.3,
            "hum",
        )

    def paint(q, m, v, n):
        m = m.copy()
        t = (q - hip) @ ax
        y = m == MI["yel"]
        d = np.linalg.norm(np.cross(q - w, ax), axis=-1) < 5.6
        b = y & d & (((t > 4) & (t < 6.0)) | ((t > 9.5) & (t < 11.5)))
        m[b] = MI["band"]
        return m, v * (0.9 + 0.2 * noise3(q, 0.8))

    return ch + up(lean, 0.8), paint


def hrun(i, N=8):
    ph = 2 * math.pi * i / N
    J = ("jean", "jean")
    M = Model()
    leg = lambda ph, z: lg(M, np.zeros(3), ph, 46, 12, 82, 15, 14.5, J, z, False, "boot")
    lo = max(leg(ph, 2.6), leg(ph + math.pi, -2.6))
    shoulders, paint = human_body(M, 19, -4 + 4 * math.sin(2 * ph))
    for z, p in ((5.2, ph), (-5.2, ph + math.pi)):
        sh = shoulders + np.array([0, 0, z])
        a = -2 - 52 * math.sin(p)
        e = sh + V(a, 10)
        wr = e + V(a + 86, 9) + np.array([0, 0, -z * 0.2])
        M.cap(sh, e, 2.6, 2.2, "yel", k=0.8)
        M.cap(e, wr, 2.2, 1.8, "yel", k=0.3)
        M.cap(wr, wr + V(a + 95, 2.4), 1.6, 1.5, "face")
    return M, lo, paint


def hcower(i, N=8):
    """with their back to the wall"""
    ph = 2 * math.pi * i / N
    M = Model()
    lo = 0
    for z, bend in ((3.0, 44), (-3.2, 58)):
        k = V(bend, 15) + np.array([0, 0, z * 1.5])
        f = k + V(-bend * 0.62, 14.5) + np.array([0, 0, z * 0.5])
        toe = f + np.array([6, 0.8, z * 0.4])
        M.cap(np.array([0, 0, z]), k, 3.5, 2.5, "jean")
        M.cap(k, f, 2.6, 2.0, "jean")
        M.cap(f, toe, 2.2, 1.7, "boot")
        lo = max(lo, f[1] + 2.2, toe[1] + 1.7)
    shoulders, paint = human_body(M, -5, 6 + 2 * math.sin(ph))
    for z, high in ((5.2, 0), (-5.2, 2.6)):
        shake = 0.5 * math.sin(3 * ph + z)
        sh = shoulders + np.array([0, 0, z])
        e = sh + np.array([7.0, 4.6 - high, z * 0.95])
        wr = e + np.array([3.6, -8.6 + shake, -z * 0.12 + shake])
        M.cap(sh, e, 2.6, 2.2, "yel", k=0.8)
        M.cap(e, wr, 2.2, 1.7, "yel", k=0.3)
        hand(M, wr, (0.25, -1, 0), (1, 0.2, 0), 1.6, 4, mat="face", curl=0.35, L=0.72)
    return M, lo, paint


def corpse():
    M = Model()
    up = lambda a, l: np.array(
        [math.sin(math.radians(a)) * l, -math.cos(math.radians(a)) * l, 0]
    )
    hip = np.zeros(3)
    for z, a, b in ((3, 84, 92), (-3, 62, 128)):
        k = hip + V(a, 16) + np.array([0, 0, z * 1.6])
        f = k + V(b if b < 100 else 40, 15) + np.array([0, 0, z])
        M.cap(hip + np.array([0, 0, z]), k, 3.4, 2.5, "rag")
        M.cap(k, f, 2.5, 1.9, "rag")
        M.cap(f, f + np.array([1.6, -4.4, z * 0.6]), 2.0, 1.5, "boot")
    ch = up(-6, 20)
    M.cap(hip, ch, 5.2, 5.4, "coat", k=1)
    M.cap(ch + np.array([0, 0, -5]), ch + np.array([0, 0, 5]), 2.7, 2.7, "coat", k=1.4)
    hd = ch + np.array([4.5, -6.5, 1.5])
    M.cap(ch, hd, 2.0, 1.8, "skin")
    zhead(M, hd, 48, 24, 1.25, True, 7, 0.2, False)
    for z in (6, -6):
        e = ch + np.array([3, 12, z * 1.3])
        w = e + np.array([7, 9.5, z * 0.4])
        M.cap(ch + np.array([0, 0, z]), e, 2.5, 2.1, "coat")
        M.cap(e, w, 2.0, 1.6, "coat")
        hand(M, w, (1, 0.25, 0), (0, 1, 0), 1, 5, curl=0.6)
    ax = np.array([0, -1.0, 0])
    return M, zpaint(5, ch, ax, np.array([1.0, 0, 0]))

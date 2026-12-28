"""Turns glyphs.txt into the two weights of the lettering of the page, and puts them in index.html.

Only needed after a change to glyphs.txt: pip install fonttools brotli; python3 make.py

Each line has a character, then its rows from the top: seven above the line, and the rest
below. In bold, each dot is two dots wide, but for those that have their own line. There are
only capitals, which also stand for the others. A dot is a tenth of the font size: only multiples of 10px are sharp."""

import base64, io, os, re
from fontTools.fontBuilder import FontBuilder
from fontTools.pens.ttGlyphPen import TTGlyphPen

HERE = os.path.dirname(os.path.abspath(__file__))
PAGE = os.path.join(HERE, "..", "index.html")
DOT = 100


def dots_of(rows):
    return {(x, 6 - y) for y, row in enumerate(rows) for x, dot in enumerate(row) if dot == "#"}


def outline(dots):
    """The edges of a set of dots, going around it, without those between two dots."""
    edges = {}
    for x, y in dots:
        for side, a, b in [
            ((x, y + 1), (x, y + 1), (x + 1, y + 1)),
            ((x + 1, y), (x + 1, y + 1), (x + 1, y)),
            ((x, y - 1), (x + 1, y), (x, y)),
            ((x - 1, y), (x, y), (x, y + 1)),
        ]:
            if side not in dots:
                edges.setdefault(a, []).append(b)
    while edges:
        start = at = next(iter(edges))
        path = []
        while True:
            path.append(at)
            ways = edges[at]
            # Where two dots only touch by a corner, stay around the same one.
            if len(ways) > 1 and len(path) > 1:
                dx, dy = at[0] - path[-2][0], at[1] - path[-2][1]
                right = (at[0] + dy, at[1] - dx)
                way = ways.pop(ways.index(right))
            else:
                way = ways.pop()
            if not ways:
                del edges[at]
            at = way
            if at == start:
                break
        yield path


def font(glyphs, heavy, bold):
    names, widths, drawn, cmap = [".notdef", "space"], {}, {}, {32: "space", 160: "space"}
    empty = TTGlyphPen(None).glyph()
    for name in names:
        drawn[name], widths[name] = empty, (4 * DOT, 0)
    for char, rows in glyphs:
        name = "u%04X" % ord(char)
        dots = dots_of(rows)
        if bold:
            dots = heavy.get(char) or dots | {(x + 1, y) for x, y in dots}
        pen = TTGlyphPen(None)
        for path in outline(dots):
            pen.moveTo((path[0][0] * DOT, path[0][1] * DOT))
            for x, y in path[1:]:
                pen.lineTo((x * DOT, y * DOT))
            pen.closePath()
        names.append(name)
        drawn[name] = pen.glyph()
        widths[name] = ((1 + max((x for x, _ in dots), default=0) + 1) * DOT, 0)
        for other in {char, char.lower()} | ({"’"} if char == "'" else set()):
            cmap[ord(other)] = name
    build = FontBuilder(10 * DOT, isTTF=True)
    build.setupGlyphOrder(names)
    build.setupCharacterMap(cmap)
    build.setupGlyf(drawn)
    build.setupHorizontalMetrics(widths)
    build.setupHorizontalHeader(ascent=8 * DOT, descent=-2 * DOT)
    build.setupNameTable({"familyName": "Tape", "styleName": "Bold" if bold else "Regular"})
    build.setupOS2(sTypoAscender=8 * DOT, sTypoDescender=-2 * DOT, usWinAscent=8 * DOT, usWinDescent=2 * DOT)
    build.setupPost()
    build.font["head"].created = build.font["head"].modified = 3_786_825_600
    build.font.recalcTimestamp = False
    build.font.flavor = "woff2"
    file = io.BytesIO()
    build.save(file)
    return base64.b64encode(file.getvalue()).decode()


glyphs, heavy = [], {}
for line in open(os.path.join(HERE, "glyphs.txt"), encoding="utf-8"):
    is_heavy = line.startswith("bold ")
    char, *rows = line.split()[is_heavy:]
    assert len({len(row) for row in rows}) == 1 and len(rows) >= 7, char
    if is_heavy:
        heavy[char] = dots_of(rows)
    else:
        glyphs.append((char, rows))
page = open(PAGE, encoding="utf-8").read()
for weight, bold in [(400, False), (700, True)]:
    rule = '@font-face { font-family: Tape; font-weight: %d; src: url("data:font/woff2;base64,' % weight
    page, count = re.subn(
        re.escape(rule) + "[^\"]*", lambda _: rule + font(glyphs, heavy, bold), page
    )
    assert count == 1, "no place for weight %d in index.html" % weight
open(PAGE, "w", encoding="utf-8").write(page)

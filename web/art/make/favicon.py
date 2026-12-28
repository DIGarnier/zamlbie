"""The zombie of the other icons, drawn again for the tabs of browsers: there, it is 16 pixels wide."""

import os

from PIL import Image

INKS = {
    "k": (20, 24, 22),  # outline
    "S": (190, 198, 160),  # skin
    "s": (150, 160, 124),
    "d": (92, 102, 78),
    "h": (52, 42, 34),  # hair
    "R": (110, 8, 8),  # eyes
    "r": (255, 48, 28),
    "t": (222, 216, 180),  # teeth
    "m": (18, 10, 10),
    "b": (176, 16, 20),  # blood
}

FACE = [
    "....kkkkkkkk....",
    "..kkSSSSSSSSkk..",
    ".khSSSSSSSdSShk.",
    ".hhSShSSSSSSShhk",
    "khhSShSSSShSSShk",
    "khhsShsSSShsSShk",
    "khhRRRRssRRRRshk",
    "khhRrrRssRrrRshk",
    "khhRrrRssRrrRshk",
    "khhsRRsddsRRsshk",
    "khhhsssddsssskhk",
    ".khhdsssssssdkhk",
    ".khktmtmtmtmtk..",
    ".hk.ktmtmtmtk...",
    ".h..kbkkbkkbk...",
    ".....b..b.......",
]


def save(directory):
    face = Image.new("RGBA", (16, 16))
    for y, row in enumerate(FACE):
        for x, ink in enumerate(row):
            if ink != ".":
                face.putpixel((x, y), INKS[ink] + (255,))
    for size in (16, 32, 48):
        icon = face.resize((size, size), Image.NEAREST)
        icon.save(os.path.join(directory, f"favicon-{size}.png"), optimize=True)


if __name__ == "__main__":
    save(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

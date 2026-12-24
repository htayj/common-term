"""Write the small fonts the colour glyph tests draw with: COMMAND DIRECTORY.

CommonTermColour.ttf holds plain squares of known colours in COLR version 0 layers,
with ligatures for a few emoji sequences. CommonTermGradient.ttf has COLR version 1.
"""
import os
import sys

from fontTools.colorLib.builder import buildCOLR
from fontTools.feaLib.builder import addOpenTypeFeaturesFromString
from fontTools.fontBuilder import FontBuilder
from fontTools.pens.ttGlyphPen import TTGlyphPen

EM = 1000


def box(left, bottom, right, top):
    pen = TTGlyphPen(None)
    pen.moveTo((left, bottom))
    pen.lineTo((left, top))
    pen.lineTo((right, top))
    pen.lineTo((right, bottom))
    pen.closePath()
    return pen.glyph()


# Each colour glyph fills its square em with a colour, or its two halves with two.
COLOURS = [(1, 0, 0, 1), (0, 1, 0, 1), (0, 0, 1, 1), (1, 1, 0, 1), (1, 0, 1, 1), (0, 1, 1, 1)]
RED, GREEN, BLUE, YELLOW, MAGENTA, CYAN = range(6)
LAYERS = {
    "grin": [("full", RED)],
    "heart": [("full", MAGENTA)],
    "sun": [("full", YELLOW)],
    "thumb": [("full", YELLOW)],
    "tone": [("full", CYAN)],
    "man": [("full", BLUE)],
    "woman": [("full", GREEN)],
    "keycap_one": [("full", CYAN)],
    "ri_d": [("full", RED)],
    "ri_e": [("full", GREEN)],
    "thumb_tone": [("left", YELLOW), ("right", CYAN)],
    "couple": [("left", BLUE), ("right", GREEN)],
    "flag_de": [("left", RED), ("right", YELLOW)],
}
CMAP = {
    0x20: "space", 0x31: "one", 0x66: "f", 0x69: "i", 0x200D: "joiner", 0x20E3: "enclosing",
    0x1F600: "grin", 0x2764: "heart", 0x2600: "sun", 0x1F44D: "thumb", 0x1F3FD: "tone",
    0x1F468: "man", 0x1F469: "woman", 0x1F1E9: "ri_d", 0x1F1EA: "ri_e",
}
FEATURES = """
languagesystem DFLT dflt;
feature ccmp {
  sub thumb tone by thumb_tone;
  sub man joiner woman by couple;
  sub ri_d ri_e by flag_de;
  sub one enclosing by keycap_one;
} ccmp;
feature liga { sub f i by f_i; } liga;
"""


def build(path, name, version):
    glyphs = {
        ".notdef": box(100, 0, 500, 700), "space": TTGlyphPen(None).glyph(),
        "joiner": TTGlyphPen(None).glyph(), "enclosing": TTGlyphPen(None).glyph(),
        "one": box(200, 0, 400, 700), "f": box(100, 0, 300, 700), "i": box(200, 0, 300, 500),
        "f_i": box(100, 0, 1000, 700),
        "full": box(0, -200, EM, 800), "left": box(0, -200, EM // 2, 800),
        "right": box(EM // 2, -200, EM, 800),
    }
    glyphs.update({glyph: box(0, -200, EM, 800) for glyph in LAYERS})
    narrow = {"space", "one", "f", "i", ".notdef"}
    builder = FontBuilder(EM, isTTF=True)
    builder.setupGlyphOrder(list(glyphs))
    builder.setupCharacterMap(CMAP)
    builder.setupGlyf(glyphs)
    builder.setupHorizontalMetrics({
        glyph: (600 if glyph in narrow else 0 if glyph in ("joiner", "enclosing")
                else 1200 if glyph == "f_i" else EM,
                getattr(shape, "xMin", 0))
        for glyph, shape in builder.font["glyf"].glyphs.items()})
    builder.setupHorizontalHeader(ascent=800, descent=-200)
    builder.setupNameTable({"familyName": name, "styleName": "Regular"})
    builder.setupOS2(sTypoAscender=800, sTypoDescender=-200, usWinAscent=800, usWinDescent=200)
    builder.setupPost()
    addOpenTypeFeaturesFromString(builder.font, FEATURES)
    if version == 0:
        builder.setupCOLR(LAYERS)
    else:
        builder.font["COLR"] = buildCOLR(
            {glyph: {"Format": 10, "Glyph": "full",
                     "Paint": {"Format": 2, "PaletteIndex": layers[0][1], "Alpha": 1.0}}
             for glyph, layers in LAYERS.items()}, version=1)
    builder.setupCPAL([COLOURS])
    builder.save(path)


directory = sys.argv[1]
os.makedirs(directory, exist_ok=True)
build(os.path.join(directory, "CommonTermColour.ttf"), "Common Term Colour", 0)
build(os.path.join(directory, "CommonTermGradient.ttf"), "Common Term Gradient", 1)

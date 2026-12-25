"""
NarrativeLab logo: builds the module icon, the jamovi ribbon icon and the
light/dark README logos as SVG, in the suite's visual system. The mark is a
speech bubble holding a bar chart: text, measured.

ES: Logo de NarrativeLab: genera el icono del módulo, el icono de la cinta de
jamovi y los logos claro y oscuro del README con el sistema visual de la suite.
El símbolo es un globo de texto con barras: el texto, medido.

Run: python3 docs/logo/build_logo.py
"""
from pathlib import Path

OUT = Path(__file__).resolve().parent
ICONS = OUT.parent.parent / "jamovi" / "icons"
BLUE, AMBER, GREY = "#6B9DE8", "#E6AC40", "#9F9F9F"
FONT = "Segoe UI, Helvetica Neue, Arial, sans-serif"
THEMES = {
    "light": dict(fill="#FFFFFF", text="#1F2A44", accent="#4A86E0", tagline="#5B6B85"),
    "dark": dict(fill="#1E2533", text="#E8EDF5", accent="#7FA9EC", tagline="#A9B4C7"),
}
TAGLINE = "Quantitative text analysis for jamovi"
BOX = (33.5, 39.5, 222.5, 220.5)  # area covered by the mark / área que ocupa el símbolo


def line(d, w, col=GREY, fill="none"):
    return (f'<path d="{d}" fill="{fill}" stroke="{col}" stroke-width="{w:g}" '
            'stroke-linecap="round" stroke-linejoin="round"/>')


def bars(xs, hs, cols, base, width, w, fill):
    return [f'<rect x="{x - width / 2:g}" y="{base - h}" width="{width}" height="{h}" fill="{fill}" '
            f'stroke="{c}" stroke-width="{w:g}"/>' for x, h, c in zip(xs, hs, cols)]


# 256 x 256 frame; k thickens strokes for the ribbon. / k engruesa los trazos en la cinta.
def mark(f, k=1):
    return [line("M62 46H194A22 22 0 0 1 216 68V156A22 22 0 0 1 194 178H122L82 214V178H62"
                 "A22 22 0 0 1 40 156V68A22 22 0 0 1 62 46Z", 13 * k, BLUE, f)] + bars(
        (84, 128, 172), (32, 74, 52), (BLUE, AMBER, BLUE), 149, 20, 10 * k, f)


def head(w, h):
    return ('<?xml version="1.0" encoding="UTF-8"?>\n'
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {w} {h}" width="{w}" height="{h}" '
            'role="img" aria-label="NarrativeLab">\n  <title>NarrativeLab</title>\n')


def placed(fill, cx, cy, maxw, maxh, k=1):
    x0, y0, x1, y1 = BOX
    s = min(maxw / (x1 - x0), maxh / (y1 - y0))
    return (f'<g transform="translate({cx - s * (x0 + x1) / 2:.2f} {cy - s * (y0 + y1) / 2:.2f}) '
            f'scale({s:.4f})">' + "".join(mark(fill, k)) + "</g>")


def icon():
    return (head(256, 256) + '  <rect x="6" y="6" width="244" height="244" rx="52" fill="#F4F7FB" '
            'stroke="#D5DEEA" stroke-width="2"/>\n  '
            + placed("#FFFFFF", 128, 128, 172, 172) + "\n</svg>\n")


def ribbon():
    return ('<svg version="1.1" viewBox="0 0 74 44" xmlns="http://www.w3.org/2000/svg">\n'
            + placed("#FFFFFF", 37, 22, 44, 38, 1.15) + "\n</svg>\n")


def logo(theme):
    t = THEMES[theme]  # mismas medidas que ThurstoneLab: los dos nombres tienen 12 letras
    return (head(878, 230) + '  <g transform="translate(-32 0)">\n  '
            + placed(t["fill"], 136, 113, 142, 136)
            + f'\n  <text x="250" y="128" font-family="{FONT}" font-size="94" font-weight="700" textLength="620" '
            f'lengthAdjust="spacing" fill="{t["text"]}" letter-spacing="-1"><tspan fill="{t["accent"]}">'
            f'Narrative</tspan>Lab</text>\n  <text x="254" y="172" font-family="{FONT}" font-size="27" '
            f'fill="{t["tagline"]}" textLength="614" lengthAdjust="spacing">{TAGLINE}</text>\n  </g>\n</svg>\n')


if __name__ == "__main__":
    ICONS.mkdir(parents=True, exist_ok=True)
    for path, svg in ((OUT / "narrativelab-icon.svg", icon()), (OUT / "narrativelab-logo.svg", logo("light")),
                      (OUT / "narrativelab-logo-dark.svg", logo("dark")), (ICONS / "narrativelab.svg", ribbon())):
        path.write_text(svg, encoding="utf-8")

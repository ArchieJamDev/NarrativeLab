"""
NarrativeLab logo: builds the module icon, the jamovi ribbon icon and the
light/dark README logos as SVG, in the suite's visual system. The mark is
five lines of left-aligned text split into words, the first two in colour.

ES: Logo de NarrativeLab: genera el icono del módulo, el icono de la cinta de
jamovi y los logos claro y oscuro del README con el sistema visual de la suite.
El símbolo son cinco líneas de texto alineadas a la izquierda y divididas en
palabras, las dos primeras en color.

Run: python3 docs/logo/build_logo.py
"""
from pathlib import Path

OUT = Path(__file__).resolve().parent
ICONS = OUT.parent.parent / "jamovi" / "icons"
BLUE, AMBER, GREY = "#6B9DE8", "#E6AC40", "#9F9F9F"
FONT = "Segoe UI, Helvetica Neue, Arial, sans-serif"
THEMES = {
    "light": dict(text="#1F2A44", accent="#4A86E0", tagline="#5B6B85"),
    "dark": dict(text="#E8EDF5", accent="#7FA9EC", tagline="#A9B4C7"),
}
TAGLINE = "Quantitative text analysis for jamovi"
BOX = (40, 38, 216, 218)  # area covered by the mark / área que ocupa el símbolo


# Words of each line as (start, end) from the left margin. / Palabras de cada línea desde el margen.
ROWS = (
    (BLUE, (0, 72), (90, 176)),
    (AMBER, (0, 104), (122, 156)),
    (GREY, (0, 46), (64, 172)),
    (GREY, (0, 88), (106, 176)),
    (GREY, (0, 40), (58, 112)),
)


# 256 x 256 frame. / Marco de 256 x 256.
def mark():
    return [f'<rect x="{40 + x0}" y="{38 + 40 * i}" width="{x1 - x0}" height="20" rx="10" fill="{col}"/>'
            for i, (col, *words) in enumerate(ROWS) for x0, x1 in words]


def head(w, h):
    return ('<?xml version="1.0" encoding="UTF-8"?>\n'
            f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {w} {h}" width="{w}" height="{h}" '
            'role="img" aria-label="NarrativeLab">\n  <title>NarrativeLab</title>\n')


def placed(cx, cy, maxw, maxh):
    x0, y0, x1, y1 = BOX
    s = min(maxw / (x1 - x0), maxh / (y1 - y0))
    return (f'<g transform="translate({cx - s * (x0 + x1) / 2:.2f} {cy - s * (y0 + y1) / 2:.2f}) '
            f'scale({s:.4f})">' + "".join(mark()) + "</g>")


def icon():
    return (head(256, 256) + '  <rect x="6" y="6" width="244" height="244" rx="52" fill="#F4F7FB" '
            'stroke="#D5DEEA" stroke-width="2"/>\n  '
            + placed(128, 128, 164, 164) + "\n</svg>\n")


def ribbon():
    return ('<svg version="1.1" viewBox="0 0 74 44" xmlns="http://www.w3.org/2000/svg">\n'
            + placed(37, 22, 44, 38) + "\n</svg>\n")


def logo(theme):
    t = THEMES[theme]  # texto con las medidas de ThurstoneLab: los dos nombres tienen 12 letras
    # The mark spans the text block: top of the capital N (Segoe UI) to the tagline's baseline.
    # ES: El símbolo ocupa la altura del texto: del tope de la N a la línea base del eslogan.
    top, bottom = 62, 172
    return (head(850, 230) + '  <g transform="translate(-60 0)">\n  '
            + placed(157, (top + bottom) / 2, 142, bottom - top)
            + f'\n  <text x="250" y="128" font-family="{FONT}" font-size="94" font-weight="700" textLength="620" '
            f'lengthAdjust="spacing" fill="{t["text"]}" letter-spacing="-1"><tspan fill="{t["accent"]}">'
            f'Narrative</tspan>Lab</text>\n  <text x="254" y="172" font-family="{FONT}" font-size="27" '
            f'fill="{t["tagline"]}" textLength="614" lengthAdjust="spacing">{TAGLINE}</text>\n  </g>\n</svg>\n')


if __name__ == "__main__":
    ICONS.mkdir(parents=True, exist_ok=True)
    for path, svg in ((OUT / "narrativelab-icon.svg", icon()), (OUT / "narrativelab-logo.svg", logo("light")),
                      (OUT / "narrativelab-logo-dark.svg", logo("dark")), (ICONS / "narrativelab.svg", ribbon())):
        path.write_text(svg, encoding="utf-8")

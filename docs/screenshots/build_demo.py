"""
NarrativeLab demo: builds docs/narrativelab-demo.gif, the animation of the
README, from one screenshot of each analysis (DEMO, below), in that order. To
update it, replace a screenshot under the same name, or change DEMO, and run
this script again. All of them must have the same shape.

ES: Demostración de NarrativeLab: genera docs/narrativelab-demo.gif, la
animación del README, con una captura de cada análisis (DEMO, más abajo), en
ese orden. Para actualizarla, sustituya una captura con el mismo nombre, o
cambie DEMO, y ejecute de nuevo este script. Todas deben tener la misma
proporción.

Run: python3 docs/screenshots/build_demo.py   (needs Pillow / necesita Pillow)
"""
from pathlib import Path

from PIL import Image

HERE = Path(__file__).resolve().parent
OUT = HERE.parent / "narrativelab-demo.gif"
WIDTH = 1000      # pixels, as in the other modules / como en los demás módulos
SECONDS = 3       # time of each screenshot / tiempo de cada captura
# One screenshot of each analysis / una captura de cada análisis
DEMO = ["01-method-guide", "02-frequent-words", "04-word-network",
        "05-group-differences", "08-class-tree", "10-topic-words",
        "12-construct-words", "15-emotions-within-texts",
        "16-evolution-by-phases"]


def frame(path, size):
    with Image.open(path) as shot:
        shot = shot.convert("RGB")
    if abs(shot.width / shot.height - size[0] / size[1]) > 0.01:
        raise SystemExit(f"{path.name}: {shot.width}x{shot.height} does not have "
                         "the shape of the first screenshot / no tiene la "
                         "proporción de la primera captura")
    shot = shot.resize(size, Image.LANCZOS)
    # Without dithering the flat areas stay clean and the file is smaller
    # ES: Sin tramado las zonas planas quedan limpias y el archivo pesa menos
    return shot.quantize(palette=palette(shot), dither=Image.Dither.NONE)


def palette(shot):
    """Up to 256 exact colours, the most used first, leaving out those too close
    to one already taken. Pillow's own palettes average the colours, and the
    small coloured points of the plots turn grey.

    ES: Hasta 256 colores exactos, primero los más usados, sin los que se
    parecen demasiado a uno ya elegido. Las paletas de Pillow promedian los
    colores, y los puntos pequeños de color de los gráficos quedan grises.
    """
    counts = sorted(shot.getcolors(shot.width * shot.height), reverse=True)
    for gap in range(6, 256, 2):
        taken = []
        for _, (r, g, b) in counts:
            if all((r - x) ** 2 + (g - y) ** 2 + (b - z) ** 2 >= gap ** 2
                   for x, y, z in taken):
                taken.append((r, g, b))
                if len(taken) > 256:
                    break
        if len(taken) <= 256:
            break
    colours = Image.new("P", (1, 1))
    colours.putpalette([value for colour in taken for value in colour])
    return colours


def main():
    paths = [HERE / f"{name}.png" for name in DEMO]
    with Image.open(paths[0]) as first:
        size = (WIDTH, round(WIDTH * first.height / first.width))
    frames = [frame(path, size) for path in paths]
    frames[0].save(OUT, save_all=True, append_images=frames[1:],
                   duration=SECONDS * 1000, loop=0)
    print(f"{OUT.name}: {len(frames)} x {size[0]}x{size[1]}, "
          f"{OUT.stat().st_size / 1024:.0f} KB")


if __name__ == "__main__":
    main()

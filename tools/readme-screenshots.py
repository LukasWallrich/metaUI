# Shrink README and guide screenshots to at most 1600 px wide and reduce them to 192 colours. Args: input dir, output dir.
import sys, pathlib
from PIL import Image
src, dst = map(pathlib.Path, sys.argv[1:3])
for f in sorted(src.glob("*.png")):
    im = Image.open(f).convert("RGB")
    if im.width > 1600:
        im = im.resize((1600, round(im.height * 1600 / im.width)), Image.LANCZOS)
    im.quantize(colors=192, method=Image.Quantize.MEDIANCUT, dither=Image.Dither.NONE).save(dst / f.name, optimize=True)
    print(dst / f.name)

#!/usr/bin/env python3
"""Export the Fig. 2B food-web panels (one per slide) from the figure-maker deck as cropped PNGs.

Usage: python3 export_fig2B_panels.py DECK.pptx WORKDIR HI_SLIDE ATOLL_SLIDE [SUFFIX]
  e.g. python3 export_fig2B_panels.py "Ch 4 Figure maker 2026_11_modelsign.pptx" /path/scratch 5 7 _modelsign
   or: python3 export_fig2B_panels.py DECK.pptx WORKDIR HI:ATOLL:SUFFIX [HI:ATOLL:SUFFIX ...]
       (several panel pairs from one render; added 2026-12-04)

Renders the deck with headless LibreOffice (own profile in WORKDIR, so an open LibreOffice is not
disturbed), rasterises the two slides at 200 dpi, and crops each to its ink with the same margins as
the hand-exported 96 dpi panels of 2026-11-12 (high island foodweb.png 1044x1243, atoll foodweb.png
1025x1227). MEASURED 2026-11-18: ink aspect of those files and of this render agree to 0.0005.
Writes "high island foodweb<SUFFIX>.png" and "atoll foodweb<SUFFIX>.png" beside this script;
refuses to overwrite.
"""
import os
import shutil
import subprocess
import sys

import numpy as np
from PIL import Image

deck, work = sys.argv[1], sys.argv[2]
if ":" in sys.argv[3]:
    jobs = [(int(h), int(a), sfx) for h, a, sfx in (t.split(":", 2) for t in sys.argv[3:])]
else:
    jobs = [(int(sys.argv[3]), int(sys.argv[4]), sys.argv[5] if len(sys.argv) > 5 else "")]
here = os.path.dirname(os.path.abspath(__file__))
DPI = 200
# margins (left, top, right, bottom) in px of the 96 dpi originals. MEASURED 2026-11-18.
MARGIN_96 = {"high island foodweb": (4, 8, 2, 2), "atoll foodweb": (3, 5, 3, 0)}

os.makedirs(work, exist_ok=True)
tmp_deck = os.path.join(work, "deck.pptx")
shutil.copyfile(deck, tmp_deck)
subprocess.run(["soffice", "--headless", f"-env:UserInstallation=file://{work}/lo_profile",
                "--convert-to", "pdf", "--outdir", work, tmp_deck], check=True, timeout=540,
               stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
pdf = os.path.join(work, "deck.pdf")
assert os.path.getsize(pdf) > 0

for name, n, suffix in [(nm, n, sfx) for hi_n, at_n, sfx in jobs
                        for nm, n in (("high island foodweb", hi_n), ("atoll foodweb", at_n))]:
    out = os.path.join(here, f"{name}{suffix}.png")
    if os.path.exists(out):
        raise SystemExit(f"refusing to overwrite {out}")
    stem = os.path.join(work, f"panel_{n}")
    subprocess.run(["pdftoppm", "-f", str(n), "-l", str(n), "-r", str(DPI), "-singlefile", "-png", pdf, stem], check=True)
    im = Image.open(stem + ".png").convert("RGB")
    a = np.asarray(im).astype(int)
    ys, xs = np.where(a.sum(2) < 700)
    assert len(xs), "blank slide"
    k = DPI / 96.0
    ml, mt, mr, mb = (round(m * k) for m in MARGIN_96[name])
    box = (max(xs.min() - ml, 0), max(ys.min() - mt, 0), min(xs.max() + 1 + mr, im.width), min(ys.max() + 1 + mb, im.height))
    crop = im.crop(box)
    crop.save(out, dpi=(DPI, DPI))
    print(f"OK: slide {n} -> {out} {crop.size}, aspect {crop.width / crop.height:.4f}")

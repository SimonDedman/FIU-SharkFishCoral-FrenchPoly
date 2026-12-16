#!/usr/bin/env python3
"""Move a Fig. 3B sign symbol (+ or -) to the centre of its arrow when it sits far along the arrow's axis.

Simon, 2026-12-11: "Figure 3Bii hard coral to herbivores: the negative sign is high in the arrow instead of in
the middle." The signs keep the positions of the hand-drawn source slide (Ch 4 Figure maker 2026_10_LOGSfix);
MEASURED 2026-12-11 on the PuOr slides: that sign sat +0.20 of the arrow's length from its centre, towards the
head; every other sign is within 0.16 (the 0.16 one is on the short BU piscivores -> reef sharks arrow at the
crossing, left as drawn).

Usage: python3 centre_fig2B_signs.py DECK.pptx MIN_OFFSET SLIDE [SLIDE ...] [--apply]
  e.g. python3 centre_fig2B_signs.py "Ch 4 Figure maker 2026_12_pdcutoffs.pptx" 0.18 5 7 --apply
Dry run by default. With --apply, writes the deck in place (temp file + os.replace); every other zip member
is copied byte for byte. Back the deck up first.
"""
import math
import os
import re
import sys
import zipfile

from lxml import etree

import recolour_fig2B_arrows_by_model_sign as R

NS = R.NS
P = "{%s}" % NS["p"]
args = [a for a in sys.argv[1:] if a != "--apply"]
APPLY = "--apply" in sys.argv
deck, min_off, slides = args[0], float(args[1]), [int(s) for s in args[2:]]

z = zipfile.ZipFile(deck)
pres = z.read("ppt/presentation.xml").decode()
prels = z.read("ppt/_rels/presentation.xml.rels").decode()
rt = dict(re.findall(r'Id="(rId\d+)"[^>]*Target="([^"]+)"', prels))
rt.update({i: t for t, i in re.findall(r'Target="([^"]+)"[^>]*Id="(rId\d+)"', prels)})
order = re.findall(r'<p:sldId [^>]*r:id="(rId\d+)"', pres)

changed = {}
for n in slides:
    part = "ppt/" + rt[order[n - 1]]
    root = etree.fromstring(z.read(part))
    arrows, signs = [], []
    for sp in root.iter(P + "sp"):
        pg = sp.find("p:spPr/a:prstGeom", NS)
        if pg is None:
            continue
        if sp.getparent().tag != P + "spTree":
            continue  # group children use group coordinates; none of the arrows or signs are grouped
        g = R.geom(sp)
        if pg.get("prst") == "rightArrow":
            arrows.append(g)
        elif pg.get("prst") == "plus" or (pg.get("prst") == "rect" and g["cy"] < 100000):
            signs.append(("+" if pg.get("prst") == "plus" else "-", sp, g))
    moved = 0
    for s, sp, g in signs:
        a = min(arrows, key=lambda a: R.seg_dist(g["x"], g["y"], a))
        th = math.radians(a["rot"])
        along = (g["x"] - a["x"]) * math.cos(th) + (g["y"] - a["y"]) * math.sin(th)
        frac = along / a["cx"]
        if abs(frac) < min_off:
            continue
        off = sp.find("p:spPr/a:xfrm/a:off", NS)
        nx, ny = round(int(off.get("x")) - along * math.cos(th)), round(int(off.get("y")) - along * math.sin(th))
        print(f"slide {n}: {s} sign at ({g['x'] / 1e5:.0f}, {g['y'] / 1e5:.0f}) was {frac:+.2f} of its arrow's "
              f"length from the centre (arrow rot {a['rot']:.0f}); moved by ({(nx - int(off.get('x'))) / 1e5:+.1f}, "
              f"{(ny - int(off.get('y'))) / 1e5:+.1f}) x 1e5 EMU")
        off.set("x", str(nx))
        off.set("y", str(ny))
        moved += 1
    if moved:
        changed[part] = etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)
    print(f"slide {n}: {moved} sign(s) to move")

if not changed:
    sys.exit("NOTHING-TO-DO: no sign beyond the offset")
if not APPLY:
    sys.exit("DRY RUN: rerun with --apply to write")
tmp = deck + ".tmp"
with zipfile.ZipFile(tmp, "w") as zout:
    for info in z.infolist():
        zout.writestr(info, changed.get(info.filename, z.read(info.filename)), compress_type=info.compress_type)
with zipfile.ZipFile(tmp) as zc:
    assert zc.testzip() is None and len(zc.namelist()) == len(z.namelist())
os.replace(tmp, deck)
print(f"OK: wrote {deck} ({len(changed)} slide part(s) changed)")

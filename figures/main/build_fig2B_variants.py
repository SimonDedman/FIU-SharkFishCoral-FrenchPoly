#!/usr/bin/env python3
"""Build Fig. 2B variants: sicklefin icon swap, posterior-share cut-offs, and a fixed model-line style.

Usage: python3 build_fig2B_variants.py SRC.pptx DST.pptx

Simon, 2026-12-04. From the two food-web slides of SRC (positions 4 = high islands, 5 = atolls) it
inserts, directly after each, one copy per variant in VARIANTS. Originals and every other part of the
package are copied through unchanged. Refuses to overwrite DST.

Every copy: the top shark picture (the sicklefin lemon shark node, which re-used the reef shark image)
is replaced by figures/icons/Sillouette_SL.png (already mirrored to face right, so the picture's flipH
is removed). The new picture has the old picture's ink width and ink centre.

Arrows are matched to their relationship by the nodes nearest their two ends (NODES, slide EMU / 1e5,
MEASURED from the slide XML 2026-12-04), and to the model by direction (down the page = top-down
model). Each arrow is checked against brms_slopes_by_geomorphology.csv: sign symbol = sign of the
estimate, thick = |estimate| >= 0.5, thin = 0.3 to 0.5. Any mismatch stops the build.

Variants (share = % of posterior on the slope's side of zero, prob_direction in the CSV):
  SLicon             the existing purple figure, icon swap only
  purple_pd90        purple style, arrows with share >= 0.9 only
  modelsign_pd90     model-and-sign colours (as in the manuscript), share >= 0.9 only
  modelsign_pd80     model-and-sign colours, share >= 0.8; width = certainty: thick >= 0.9, thin 0.8-<0.9
  modelline_pd90     grey lines, direction = model, solid = positive, dashed = negative, share >= 0.9;
                     heads drawn as triangles the size of the original block-arrow heads, and the two
                     arrows of a tail-to-tail pair trimmed so they meet with a gap instead of overlapping
"""
import csv
import math
import os
import re
import sys
import zipfile

from lxml import etree
from PIL import Image
import numpy as np

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import recolour_fig2B_arrows_by_model_sign as R  # noqa: E402

ROOT = os.path.dirname(os.path.dirname(HERE))
CSV = os.path.join(ROOT, "Results/SEM/variants/revised2_islandRE/brms_slopes_by_geomorphology.csv")
ICON = os.path.join(ROOT, "figures/icons/Sillouette_SL.png")
NS, A, P = R.NS, "{%s}" % R.NS["a"], "{%s}" % R.NS["p"]
RID = "{%s}" % R.NS["r"]
IMG_REL = "http://schemas.openxmlformats.org/officeDocument/2006/relationships/image"

# Node anchors, slide EMU / 1e5. MEASURED 2026-12-04 from picture and group centres in slides 4 and 5
# (the two slides differ by under 3 units); planktivores from the arrow heads that reach that fish.
NODES = {
    "sicklefin_lemon_sharks": (71, 11), "reef_sharks": (51, 37), "piscivores": (89, 37),
    "planktivores": (40, 70), "herbivores": (72, 71), "invertivores": (101, 71),
    "hard_coral": (39, 104), "crustose_coraline_algae": (73, 107), "other_algae": (103, 104),
}
LEVEL = {"sicklefin_lemon_sharks": 0, "reef_sharks": 1, "piscivores": 1, "planktivores": 2,
         "herbivores": 2, "invertivores": 2, "hard_coral": 3, "crustose_coraline_algae": 3, "other_algae": 3}
SLIDES = {4: "HighIslands", 5: "Atolls"}
VARIANTS = ["SLicon", "purple_pd90", "modelsign_pd90", "modelsign_pd80", "modelline_pd90"]
THICK, THIN = 960120, 640080   # MEASURED: the deck's two arrow heights (cy), 2026-11-18


def load_slopes():
    out = {}
    with open(CSV) as f:
        for r in csv.DictReader(f):
            out[(r["scenario"], r["geomorphology"], r["response"], r["predictor"])] = (
                float(r["estimate"]), float(r["prob_direction"]))
    return out


def nearest(pt):
    return min(NODES, key=lambda k: math.hypot(pt[0] / 1e5 - NODES[k][0], pt[1] / 1e5 - NODES[k][1]))


def swap_icon(root, rels, label):
    """Replace the top image18 picture with the sicklefin icon. Returns the new rels text."""
    rmap = dict(re.findall(r'Id="(rId\d+)"[^>]*?Target="([^"]+)"', rels))
    rmap.update({i: t for t, i in re.findall(r'Target="([^"]+)"[^>]*?Id="(rId\d+)"', rels)})
    cands = []
    for pic in root.iter(P + "pic"):
        blip = pic.find(".//a:blip", NS)
        if rmap.get(blip.get(RID + "embed")) == "../media/image18.png":
            off = pic.find("p:spPr/a:xfrm/a:off", NS)
            cands.append((int(off.get("y")), pic))
    if len(cands) != 2:
        raise SystemExit(f"{label}: expected 2 reef-shark pictures, found {len(cands)}")
    pic = min(cands, key=lambda c: c[0])[1]
    xf = pic.find("p:spPr/a:xfrm", NS)
    off, ext = xf.find("a:off", NS), xf.find("a:ext", NS)
    x0, y0, cx, cy = (int(v) for v in (off.get("x"), off.get("y"), ext.get("cx"), ext.get("cy")))
    # ink box of image18 in its own pixels. MEASURED 2026-12-04: alpha bbox (317, 229, 3499, 1324) of 3685 x 1771
    W, H, bx0, by0, bx1, by1 = 3685, 1771, 317, 229, 3499, 1324
    flip = xf.get("flipH") == "1"
    fx0, fx1 = (W - bx1, W - bx0) if flip else (bx0, bx1)
    ink_cx = x0 + cx * (fx0 + fx1) / 2 / W
    ink_cy = y0 + cy * (by0 + by1) / 2 / H
    ink_w = cx * (bx1 - bx0) / W
    iw, ih = Image.open(ICON).size          # icon is cropped to its ink
    new_cx, new_cy = ink_w, ink_w * ih / iw
    off.set("x", str(round(ink_cx - new_cx / 2)))
    off.set("y", str(round(ink_cy - new_cy / 2)))
    ext.set("cx", str(round(new_cx)))
    ext.set("cy", str(round(new_cy)))
    if flip:
        del xf.attrib["flipH"]
    blip = pic.find(".//a:blip", NS)
    for el in list(blip):                   # drop the hdphoto brightness layer: the icon is already black
        blip.remove(el)
    nums = [int(i[3:]) for i in rmap]
    new_rid = f"rId{max(nums) + 1}"
    blip.set(RID + "embed", new_rid)
    rels = rels.replace("</Relationships>",
                        f'<Relationship Id="{new_rid}" Type="{IMG_REL}" Target="../media/sicklefin_SL_2026-12-04.png"/></Relationships>')
    print(f"{label}: icon swapped ({round(new_cx)} x {round(new_cy)} EMU, centre {round(ink_cx)}, {round(ink_cy)})")
    return rels


def parse_arrows(root, label, slopes, geo):
    """Arrows with their matched sign symbol, relationship, model, estimate and share. Checks every arrow."""
    arrows, signs = [], []
    for sp in root.iter(P + "sp"):
        pg = sp.find("p:spPr/a:prstGeom", NS)
        if pg is None:
            continue
        g = R.geom(sp)
        if pg.get("prst") == "rightArrow":
            arrows.append((sp, g))
        elif pg.get("prst") == "plus":
            signs.append(("+", sp, g))
        elif pg.get("prst") == "rect" and g["cy"] < 100000:
            signs.append(("-", sp, g))
    cost = sorted((R.seg_dist(s[2]["x"], s[2]["y"], a[1]), i, j)
                  for i, a in enumerate(arrows) for j, s in enumerate(signs))
    a_of, s_used = {}, set()
    for d, i, j in cost:
        if i not in a_of and j not in s_used:
            a_of[i] = j
            s_used.add(j)
    out = []
    for i, (sp, g) in enumerate(arrows):
        tail, head = R.ends(g)
        nh = nearest(head)
        # tails of tail-to-tail pairs stop mid-span, so the tail node is the node behind the tail
        # lying closest to the arrow's axis (on another level from the head node)
        th = math.radians(g["rot"])
        ux, uy = math.cos(th), math.sin(th)

        def axis_cost(k):
            dx, dy = NODES[k][0] - tail[0] / 1e5, NODES[k][1] - tail[1] / 1e5
            along = dx * ux + dy * uy
            # perpendicular offset plus a quarter of the distance back: the first node met behind the tail
            return abs(dx * uy - dy * ux) + 0.25 * abs(along) if along < 0 else float("inf")
        nt = min((k for k in NODES if LEVEL[k] != LEVEL[nh]), key=axis_cost)
        if nt == nh or LEVEL[nt] == LEVEL[nh]:
            raise SystemExit(f"{label}: arrow {i} ends at {nt} and {nh}")
        model = "TD" if head[1] > tail[1] else "BU"
        pred, prey = (nt, nh) if model == "TD" else (nh, nt)
        resp, predictor = (prey, pred) if model == "TD" else (pred, prey)
        est, pd = slopes[(model, geo, resp, predictor)]
        sign = signs[a_of[i]][0]
        width = "thick" if g["cy"] > 800000 else "thin"
        ok_sign = (est > 0) == (sign == "+")
        ok_w = (abs(est) >= 0.5) == (width == "thick") and abs(est) >= 0.3
        if not (ok_sign and ok_w):
            raise SystemExit(f"{label}: {model} {predictor}->{resp} est {est:.2f} drawn {sign} {width}")
        out.append(dict(sp=sp, g=g, sign_sp=signs[a_of[i]][1], sign=sign, model=model,
                        pred=pred, prey=prey, est=est, pd=pd, width=width))
    return out


def set_height(sp, new_cy):
    xf = sp.find("p:spPr/a:xfrm", NS)
    off, ext = xf.find("a:off", NS), xf.find("a:ext", NS)
    old = int(ext.get("cy"))
    off.set("y", str(round(int(off.get("y")) + (old - new_cy) / 2)))
    ext.set("cy", str(new_cy))


def model_lines_v2(parsed, label):
    """Grey line per arrow, triangle head the size of the block-arrow head, paired tails trimmed."""
    R.DASH, R.GAP = 2.0, 0.8   # INFERRED by eye 2026-12-04: 1.0/0.6 drew square dashes on the thick lines
    groups = R.pair_groups(parsed, label)
    tail_of = {}
    for grp in groups:
        if len(grp) == 2:
            a, b = (parsed[k] for k in grp)
            ta, tb = R.ends(a["g"])[0], R.ends(b["g"])[0]
            mid = ((ta[0] + tb[0]) / 2, (ta[1] + tb[1]) / 2)
            for m in (a, b):
                th = math.radians(m["g"]["rot"])
                gap = 0.06 * m["g"]["cy"]          # INFERRED: half the gap between the two lines, by eye (0.25 read as a dash)
                tail_of[id(m)] = (mid[0] + gap * math.cos(th), mid[1] + gap * math.sin(th))
    print(f"\n{label}: {len(parsed)} arrows as lines ({sum(len(g) == 2 for g in groups)} trimmed pairs)")
    for m in parsed:
        g, sp = m["g"], m["sp"]
        th = math.radians(g["rot"])
        tail, tip = R.ends(g)
        tail = tail_of.get(id(m), tail)
        head_len, head_w = 0.5 * g["cy"], g["cy"]   # rightArrow defaults: adj2 = 50% of cy; head width = cy
        base = (tip[0] - head_len * math.cos(th), tip[1] - head_len * math.sin(th))
        over = 0.05 * g["cy"]                       # line runs slightly under the triangle: no hairline gap
        end = (base[0] + over * math.cos(th), base[1] + over * math.sin(th))
        length = math.hypot(end[0] - tail[0], end[1] - tail[1])
        cx, cy = (tail[0] + end[0]) / 2, (tail[1] + end[1]) / 2
        R.to_line(sp, cx, cy, length, g["rot"], m["sign"] == "-", head=False)
        # triangle: prst "triangle" points up (-y); rotate by rot + 90 to point along the arrow
        tri = etree.fromstring(etree.tostring(sp))
        nv = tri.find("p:nvSpPr/p:cNvPr", NS)
        nv.set("id", str(int(nv.get("id")) + 5000))
        nv.set("name", nv.get("name") + " head")
        spPr = tri.find("p:spPr", NS)
        xf = spPr.find("a:xfrm", NS)
        tcx = (base[0] + tip[0]) / 2
        tcy = (base[1] + tip[1]) / 2
        xf.find("a:off", NS).set("x", str(round(tcx - head_w / 2)))
        xf.find("a:off", NS).set("y", str(round(tcy - head_len / 2)))
        xf.find("a:ext", NS).set("cx", str(round(head_w)))
        xf.find("a:ext", NS).set("cy", str(round(head_len)))
        xf.set("rot", str(round(((g["rot"] + 90) % 360) * 60000)))
        spPr.find("a:prstGeom", NS).set("prst", "triangle")
        for el in list(spPr):
            if el.tag == A + "ln":
                spPr.remove(el)
        fill = etree.Element(A + "solidFill")
        etree.SubElement(fill, A + "srgbClr", val=R.GREY)
        spPr.find("a:prstGeom", NS).addnext(fill)
        ln = etree.Element(A + "ln")
        etree.SubElement(ln, A + "noFill")
        fill.addnext(ln)
        sp.addnext(tri)
        m["sign_sp"].getparent().remove(m["sign_sp"])
        print(f"  {m['name']} {m['model']} {m['sign']} {'dashed' if m['sign'] == '-' else 'solid'} "
              f"line {round(length)} EMU, head {round(head_w)} x {round(head_len)} EMU")


# Diverging colour ramps for slope (Simon, 2026-12-04: "colours relating to slope ... colourblind-friendly
# gradient"). ColorBrewer PiYG, PuOr and PRGn (all marked colourblind-safe by ColorBrewer), via matplotlib.
# |slope| 0.3 to 1.0 maps to the outer 64% of each half, so the palest drawn arrow (|slope| 0.3) still shows
# on white. INFERRED: the 0.18 inset and the clip at |slope| 1 were chosen by eye, 2026-12-04.
# Which end is positive: PiYG green, PuOr purple, PRGn green (the colormap's high end).
GRADIENTS = ("PiYG", "PuOr", "PRGn")


def slope_colour(est, cmap_name):
    from matplotlib import colormaps
    t = min(max((abs(est) - 0.3) / 0.7, 0.0), 1.0)
    pos = 0.5 + (0.18 + 0.32 * t) * (1 if est > 0 else -1)
    r, g, b, _ = colormaps[cmap_name](pos)
    return "".join(f"{round(c * 255):02X}" for c in (r, g, b)), 0.2126 * r + 0.7152 * g + 0.0722 * b


def gradient_fill(m, cmap_name):
    hexcol, lum = slope_colour(m["est"], cmap_name)
    m["sp"].find("p:spPr/a:solidFill/a:srgbClr", NS).set("val", hexcol)
    # sign symbols are left as drawn: white with a black outline reads on light and dark fills
    m["colour"] = hexcol


def build_variant(xml, rels, variant, label, slopes, geo, swap=True):
    root = etree.fromstring(xml)
    if swap:                                # False when the source slide already carries the SL icon
        rels = swap_icon(root, rels, label)
    parsed = parse_arrows(root, label, slopes, geo)
    cut = 0.8 if "pd80" in variant else 0.9 if "pd90" in variant else None
    for m in parsed:
        m["name"] = m["sp"].find("p:nvSpPr/p:cNvPr", NS).get("name")
    pairs = [grp for grp in R.pair_groups(parsed, label) if len(grp) == 2]
    kept = []
    for m in parsed:
        if cut is not None and m["pd"] < cut:
            m["sp"].getparent().remove(m["sp"])
            m["sign_sp"].getparent().remove(m["sign_sp"])
            print(f"  dropped {m['model']} {m['pred']}-{m['prey']} est {m['est']:+.2f} share {m['pd']:.2f}")
        else:
            kept.append(m)
    # a tail-to-tail pair that lost one arrow: the survivor would start mid-span, so stretch it back
    # to the dropped arrow's head (the far node), keeping its own head where it was
    for i, j in pairs:
        a, b = parsed[i], parsed[j]
        if (a in kept) == (b in kept):
            continue
        keep, gone = (a, b) if a in kept else (b, a)
        tail, tip = R.ends(gone["g"])[1], R.ends(keep["g"])[1]
        length = math.hypot(tip[0] - tail[0], tip[1] - tail[1])
        xf = keep["sp"].find("p:spPr/a:xfrm", NS)
        cy = int(xf.find("a:ext", NS).get("cy"))
        xf.find("a:ext", NS).set("cx", str(round(length)))
        xf.find("a:off", NS).set("x", str(round((tail[0] + tip[0]) / 2 - length / 2)))
        xf.find("a:off", NS).set("y", str(round((tail[1] + tip[1]) / 2 - cy / 2)))
        print(f"  stretched {keep['model']} {keep['pred']}-{keep['prey']} over the dropped {gone['model']} arrow's span")
    if "pd80" in variant:                   # width = certainty: thick >= 0.9, thin 0.8 to < 0.9
        for m in kept:
            set_height(m["sp"], THICK if m["pd"] >= 0.9 else THIN)
    if variant.startswith("gradient_"):
        for m in kept:
            gradient_fill(m, variant.split("_")[1])
        xml2 = etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)
    elif variant.startswith("modelsign") or variant.startswith("modelline"):
        R.model_lines = model_lines_v2      # R.recolour looks the style function up at call time
        style = "modelsign" if variant.startswith("modelsign") else "modelline"
        xml2 = R.recolour(etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True), label, style)
    else:
        xml2 = etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)
    print(f"{label}: {len(kept)} of {len(parsed)} arrows kept"
          + "".join(f"\n  kept {m['model']} {m['pred']}-{m['prey']} est {m['est']:+.2f} share {m['pd']:.2f}" for m in kept))
    global LAST_KEPT                        # read by annotate_fig2B_caveats.py (arrow shapes of the last build)
    LAST_KEPT = kept
    return xml2, rels


def main():
    src, dst = sys.argv[1], sys.argv[2]
    if os.path.exists(dst):
        raise SystemExit(f"refusing to overwrite {dst}")
    slopes = load_slopes()
    zin = zipfile.ZipFile(src)
    names = zin.namelist()
    pres = zin.read("ppt/presentation.xml").decode("utf-8")
    prels = zin.read("ppt/_rels/presentation.xml.rels").decode("utf-8")
    ctypes = zin.read("[Content_Types].xml").decode("utf-8")
    rel_target = dict(re.findall(r'<Relationship Id="(rId\d+)"[^>]*?Target="([^"]+)"', prels))
    rel_target.update({i: t for t, i in re.findall(r'<Relationship[^>]*?Target="([^"]+)"[^>]*?Id="(rId\d+)"', prels)})
    sld = re.findall(r'<p:sldId id="(\d+)" r:id="(rId\d+)"/>', pres)
    assert len(sld) == pres.count("<p:sldId "), "unparsed sldId entries"
    next_id = max(int(i) for i, _ in sld) + 1
    next_rid = max(int(r[3:]) for r in rel_target) + 1
    next_num = max(int(m.group(1)) for n in names if (m := re.fullmatch(r"ppt/slides/slide(\d+)\.xml", n))) + 1
    new_parts = {"ppt/media/sicklefin_SL_2026-12-04.png": open(ICON, "rb").read()}
    assert "ppt/media/sicklefin_SL_2026-12-04.png" not in names
    new_order, legend = [], []
    for pos, (sid, rid) in enumerate(sld, start=1):
        new_order.append(f'<p:sldId id="{sid}" r:id="{rid}"/>')
        if pos not in SLIDES:
            continue
        base = os.path.basename(rel_target[rid])
        for v in VARIANTS:
            label = f"{SLIDES[pos]} {v}"
            print(f"\n=== {label}")
            rels = zin.read(f"ppt/slides/_rels/{base}.rels").decode("utf-8")
            rels = re.sub(r'<Relationship [^>]*?Type="%s"[^>]*?/>' % re.escape(R.NOTES_REL), "", rels)
            xml, rels = build_variant(zin.read(f"ppt/slides/{base}"), rels, v, label, slopes, SLIDES[pos])
            nb = f"slide{next_num}.xml"
            new_parts[f"ppt/slides/{nb}"] = xml
            new_parts[f"ppt/slides/_rels/{nb}.rels"] = rels.encode("utf-8")
            ctypes = ctypes.replace("</Types>", f'<Override PartName="/ppt/slides/{nb}" ContentType="{R.SLIDE_CT}"/></Types>')
            prels = prels.replace("</Relationships>", f'<Relationship Id="rId{next_rid}" Type="{R.SLIDE_REL}" Target="slides/{nb}"/></Relationships>')
            new_order.append(f'<p:sldId id="{next_id}" r:id="rId{next_rid}"/>')
            legend.append((label, len(new_order)))
            next_id, next_rid, next_num = next_id + 1, next_rid + 1, next_num + 1
    pres = re.sub(r"<p:sldIdLst>.*?</p:sldIdLst>", "<p:sldIdLst>" + "".join(new_order) + "</p:sldIdLst>", pres, flags=re.S)
    replaced = {"ppt/presentation.xml": pres.encode("utf-8"), "ppt/_rels/presentation.xml.rels": prels.encode("utf-8"),
                "[Content_Types].xml": ctypes.encode("utf-8")}
    tmp = dst + ".tmp"
    with zipfile.ZipFile(tmp, "w") as zout:
        for info in zin.infolist():
            data = replaced.get(info.filename)
            zout.writestr(info.filename, zin.read(info.filename) if data is None else data, compress_type=info.compress_type)
        for name, data in new_parts.items():
            zout.writestr(name, data, compress_type=zipfile.ZIP_DEFLATED)
        zout.fp.flush()
        os.fsync(zout.fp.fileno())
    with zipfile.ZipFile(tmp) as zchk:
        assert zchk.testzip() is None
        assert len(zchk.namelist()) == len(names) + len(new_parts)
    os.replace(tmp, dst)
    print("\nslide positions:")
    for label, p in legend:
        print(f"  {p}: {label}")
    print(f"OK: wrote {dst} ({len(sld)} -> {len(new_order)} slides)")


if __name__ == "__main__":
    main()

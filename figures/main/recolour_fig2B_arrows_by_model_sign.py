#!/usr/bin/env python3
"""Duplicate the Fig. 2B food-web slides and recolour the duplicates' arrows by (model, sign).

Usage:  python3 recolour_fig2B_arrows_by_model_sign.py SRC.pptx DST.pptx [--slides=4,5] [--style=signhead|signline|modelline]

For each named slide (1-based position in SRC) a copy is inserted directly after it,
so slides 4,5 become 4,4',5,5'. Only the copies (4', 5') are edited; the originals and
every other part of the package are copied through byte for byte.

On each copy every block arrow (prstGeom rightArrow) is refilled:
  model = arrow direction. Predators sit at the top of the slide, so an arrow pointing
          down the page (predator -> prey) is top-down and one pointing up is bottom-up.
  sign  = the small white symbol sitting on the arrow: "plus" shape = positive,
          thin "rect" = negative. Symbols are matched to arrows one to one by distance
          from the symbol centre to the arrow's long axis.
Arrow width (thick = strong, thin = medium) and outlines are left alone.

--style=signhead (Simon, 2026-12-03: "remove colour and sign labels and instead have arrowhead
direction relate to sign") draws ONE grey arrow per pair of groups instead: positive points up the
page to the predator (the pattern prey support would give), negative points down to the prey (the
pattern depletion would give). The sign symbols are deleted, and where the deck drew a pair as two
end-to-end arrows (one per model) they are merged into one arrow over the whole span. Width as before.

--style=signline (Simon, 2026-12-03 15:10: "Show me the line style alternatives") draws ONE grey line
per pair with no arrowhead: solid = positive, dashed = negative. Pairs merged as in signhead.
--style=modelline keeps every arrow and its direction (down the page = top-down model, up = bottom-up
model), in grey, with the sign symbols deleted: solid = positive, dashed = negative.
In both, line width is the old arrow's body width.

Refuses to overwrite DST. Prints the arrow table so it can be checked against
Results/SEM/variants/revised2_islandRE/brms_slopes_by_geomorphology.csv.
"""
import itertools
import math
import os
import re
import sys
import zipfile

from lxml import etree

# Base colours. MEASURED: R/14_fig2A_coefficients.R L76 scale_colour_manual, 2026-11-18.
BASE = {"TD": "F8766D", "BU": "1B9E77"}
# Simon 2026-11-18: lighter shade for positive, darker for negative.
# INFERRED: mix fractions chosen by eye (40% towards white / 40% towards black).
TINT = 0.40
SHADE = 0.40

NS = {
    "a": "http://schemas.openxmlformats.org/drawingml/2006/main",
    "p": "http://schemas.openxmlformats.org/presentationml/2006/main",
    "r": "http://schemas.openxmlformats.org/officeDocument/2006/relationships",
}
SLIDE_CT = "application/vnd.openxmlformats-officedocument.presentationml.slide+xml"
SLIDE_REL = "http://schemas.openxmlformats.org/officeDocument/2006/relationships/slide"
NOTES_REL = "http://schemas.openxmlformats.org/officeDocument/2006/relationships/notesSlide"


def mix(hex6, target, frac):
    rgb = [int(hex6[i:i + 2], 16) for i in (0, 2, 4)]
    return "".join(f"{round(c + (target - c) * frac):02X}" for c in rgb)


COLOUR = {
    ("TD", "+"): mix(BASE["TD"], 255, TINT),
    ("TD", "-"): mix(BASE["TD"], 0, SHADE),
    ("BU", "+"): mix(BASE["BU"], 255, TINT),
    ("BU", "-"): mix(BASE["BU"], 0, SHADE),
}


def geom(sp):
    xf = sp.find("p:spPr/a:xfrm", NS)
    off, ext = xf.find("a:off", NS), xf.find("a:ext", NS)
    cx, cy = int(ext.get("cx")), int(ext.get("cy"))
    return dict(
        x=int(off.get("x")) + cx / 2, y=int(off.get("y")) + cy / 2,
        cx=cx, cy=cy, rot=int(xf.get("rot", "0")) / 60000.0,
        flip=(xf.get("flipH") == "1", xf.get("flipV") == "1"),
    )


def seg_dist(px, py, g):
    """Distance from a point to the arrow's long axis (a segment through its centre)."""
    th = math.radians(g["rot"])
    dx, dy = math.cos(th) * g["cx"] / 2, math.sin(th) * g["cx"] / 2
    ax, ay, bx, by = g["x"] - dx, g["y"] - dy, g["x"] + dx, g["y"] + dy
    t = ((px - ax) * (bx - ax) + (py - ay) * (by - ay)) / ((bx - ax) ** 2 + (by - ay) ** 2)
    t = max(0.0, min(1.0, t))
    return math.hypot(px - (ax + t * (bx - ax)), py - (ay + t * (by - ay)))


def recolour(xml_bytes, label, style="modelsign"):
    root = etree.fromstring(xml_bytes)
    arrows, signs = [], []
    for sp in root.iter("{%s}sp" % NS["p"]):
        pg = sp.find("p:spPr/a:prstGeom", NS)
        if pg is None:
            continue
        nv = sp.find("p:nvSpPr/p:cNvPr", NS)
        g = geom(sp)
        if pg.get("prst") == "rightArrow":
            if any(g["flip"]):
                raise SystemExit(f"{label}: flipped arrow {nv.get('name')}: direction rule needs extending")
            arrows.append((sp, nv, g))
        elif pg.get("prst") == "plus":
            signs.append(("+", nv, g, sp))
        elif pg.get("prst") == "rect" and sp.find("p:txBody", NS) is None or (
                pg.get("prst") == "rect" and g["cy"] < 100000):
            if g["cy"] < 100000:          # the thin minus bars; ignores text boxes
                signs.append(("-", nv, g, sp))
    if len(arrows) != len(signs):
        raise SystemExit(f"{label}: {len(arrows)} arrows but {len(signs)} sign symbols")
    # one-to-one assignment minimising total distance (n <= 12: greedy then verified unique)
    cost = [[seg_dist(s[2]["x"], s[2]["y"], a[2]) for s in signs] for a in arrows]
    pairs = sorted(((cost[i][j], i, j) for i in range(len(arrows)) for j in range(len(signs))))
    a_of, s_of = {}, {}
    for c, i, j in pairs:
        if i not in a_of and j not in s_of:
            a_of[i], s_of[j] = j, i
    rows, parsed = [], []
    for i, (sp, nv, g) in enumerate(arrows):
        j = a_of[i]
        d = cost[i][j]
        runner = min(c for k, c in enumerate(cost[i]) if k != j) if len(signs) > 1 else float("inf")
        if d > g["cy"]:   # symbol must sit on the arrow body
            raise SystemExit(f"{label}: nearest free symbol to {nv.get('name')} is {d:.0f} EMU off its axis")
        s = math.sin(math.radians(g["rot"]))
        if abs(s) < 0.2:
            raise SystemExit(f"{label}: {nv.get('name')} is near-horizontal; cannot assign a model")
        model = "TD" if s > 0 else "BU"
        sign = signs[j][0]
        parsed.append(dict(sp=sp, name=nv.get("name"), g=g, model=model, sign=sign, sign_sp=signs[j][3]))
        if style != "modelsign":
            continue
        fill = sp.find("p:spPr/a:solidFill/a:srgbClr", NS)
        old = fill.get("val")
        fill.set("val", COLOUR[(model, sign)])
        rows.append((nv.get("id"), nv.get("name"), round(g["rot"], 1), round(g["x"]), round(g["y"]),
                     "thick" if g["cy"] > 800000 else "thin", old, model, sign,
                     COLOUR[(model, sign)], signs[j][1].get("name"), round(d), round(runner)))
    if style != "modelsign":
        {"signhead": sign_arrowheads, "signline": sign_lines, "modelline": model_lines}[style](parsed, label)
        return etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)
    print(f"\n{label}: {len(rows)} arrows")
    print("id | name | rot | centre x,y | width | old fill | model | sign | new fill | symbol | dist | next-nearest")
    for r in sorted(rows, key=lambda r: r[4]):
        print(" | ".join(str(v) for v in r))
    return etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)


GREY = "7F7F7F"  # INFERRED: neutral mid-grey chosen by eye against the black silhouettes, 2026-12-03


def ends(g):
    th = math.radians(g["rot"])
    dx, dy = math.cos(th) * g["cx"] / 2, math.sin(th) * g["cx"] / 2
    return (g["x"] - dx, g["y"] - dy), (g["x"] + dx, g["y"] + dy)


def pair_groups(parsed, label):
    """Index tuples: (i, j) for a pair the deck draws as two collinear arrows tail to tail, else (i,)."""
    used, groups = set(), []
    for i, j in itertools.combinations(range(len(parsed)), 2):
        a, b = parsed[i], parsed[j]
        anti = abs((a["g"]["rot"] - b["g"]["rot"]) % 360 - 180) < 12
        th = math.radians(a["g"]["rot"])
        ddx, ddy = b["g"]["x"] - a["g"]["x"], b["g"]["y"] - a["g"]["y"]
        perp = abs(ddx * math.sin(th) - ddy * math.cos(th))
        gap = abs(ddx * math.cos(th) + ddy * math.sin(th)) - (a["g"]["cx"] + b["g"]["cx"]) / 2
        if anti and perp < 0.5 * max(a["g"]["cy"], b["g"]["cy"]) and gap < 300000:
            if i in used or j in used:
                raise SystemExit(f"{label}: arrow in two pairs")
            if a["sign"] != b["sign"]:
                raise SystemExit(f"{label}: paired arrows {a['name']} and {b['name']} differ in sign")
            used.update((i, j))
            groups.append((i, j))
    groups += [(i,) for i in range(len(parsed)) if i not in used]
    return groups


def span(members, g):
    """Centre and length of the stretch covering all members along g's axis."""
    pts = [p for m in members for p in ends(m["g"])]
    th = math.radians(g["rot"])
    t = [(px - g["x"]) * math.cos(th) + (py - g["y"]) * math.sin(th) for px, py in pts]
    mid, length = (max(t) + min(t)) / 2, max(t) - min(t)
    return g["x"] + mid * math.cos(th), g["y"] + mid * math.sin(th), length


# INFERRED: dash and gap as multiples of line width, chosen by eye in the LibreOffice render, 2026-12-03
DASH, GAP = 1.0, 0.6


def to_line(sp, x, y, length, rot, dashed, head):
    """Turn a block arrow into a straight grey line of the arrow's body width, centred on (x, y)."""
    A = "{%s}" % NS["a"]
    spPr = sp.find("p:spPr", NS)
    xf, pg = spPr.find("a:xfrm", NS), spPr.find("a:prstGeom", NS)
    cy = int(xf.find("a:ext", NS).get("cy"))
    adj1 = [gd.get("fmla") for gd in pg.iter(A + "gd") if gd.get("name") == "adj1"]
    width = round(cy * (int(adj1[0].split()[1]) if adj1 else 50000) / 100000)   # rightArrow body = cy * adj1
    xf.find("a:off", NS).set("x", str(round(x - length / 2)))
    xf.find("a:off", NS).set("y", str(round(y)))
    xf.find("a:ext", NS).set("cx", str(round(length)))
    xf.find("a:ext", NS).set("cy", "0")
    xf.set("rot", str(round((rot % 360) * 60000)))
    for el in list(spPr):
        if el.tag in (A + "solidFill", A + "noFill", A + "gradFill", A + "ln"):
            spPr.remove(el)
    pg.set("prst", "line")
    for el in list(pg):
        pg.remove(el)
    etree.SubElement(pg, A + "avLst")
    ln = etree.Element(A + "ln", w=str(width), cap="flat")
    etree.SubElement(etree.SubElement(ln, A + "solidFill"), A + "srgbClr", val=GREY)
    if dashed:
        etree.SubElement(etree.SubElement(ln, A + "custDash"), A + "ds",
                         d=str(round(DASH * 100000)), sp=str(round(GAP * 100000)))
    etree.SubElement(ln, A + "miter", lim="800000")
    if head:
        etree.SubElement(ln, A + "tailEnd", type="triangle", w="sm", len="sm")
    pg.addnext(ln)
    return width


def sign_lines(parsed, label):
    """One grey line per pair, no arrowhead: solid if positive, dashed if negative."""
    groups = pair_groups(parsed, label)
    print(f"\n{label}: {len(parsed)} arrows -> {len(groups)} lines ({sum(len(g) == 2 for g in groups)} merged pairs)")
    print("kept arrow | sign | line | width | models drawn | length EMU | line width EMU")
    for grp in groups:
        members = [parsed[k] for k in grp]
        keep = max(members, key=lambda m: m["g"]["cy"])
        g = keep["g"]
        x, y, length = span(members, g)
        w = to_line(keep["sp"], x, y, length, g["rot"], keep["sign"] == "-", head=False)
        for m in members:
            m["sign_sp"].getparent().remove(m["sign_sp"])
            if m is not keep:
                m["sp"].getparent().remove(m["sp"])
        print(" | ".join(str(v) for v in (
            keep["name"], keep["sign"], "dashed" if keep["sign"] == "-" else "solid",
            "thick" if g["cy"] > 800000 else "thin", "+".join(sorted(m["model"] for m in members)), round(length), w)))


def model_lines(parsed, label):
    """Every arrow kept with its model direction, grey: solid if positive, dashed if negative."""
    print(f"\n{label}: {len(parsed)} arrows kept")
    print("arrow | model | points | sign | line | width | length EMU | line width EMU")
    for m in parsed:
        g = m["g"]
        w = to_line(m["sp"], g["x"], g["y"], g["cx"], g["rot"], m["sign"] == "-", head=True)
        m["sign_sp"].getparent().remove(m["sign_sp"])
        print(" | ".join(str(v) for v in (
            m["name"], m["model"], "down" if m["model"] == "TD" else "up", m["sign"],
            "dashed" if m["sign"] == "-" else "solid", "thick" if g["cy"] > 800000 else "thin", g["cx"], w)))


def sign_arrowheads(parsed, label):
    """One grey arrow per pair; head towards the predator (up) if positive, the prey (down) if negative."""
    groups = pair_groups(parsed, label)
    print(f"\n{label}: {len(parsed)} arrows -> {len(groups)} links ({sum(len(g) == 2 for g in groups)} merged pairs)")
    print("kept arrow | sign | head towards | width | models drawn | flipped | merged with")
    for grp in groups:
        members = [parsed[k] for k in grp]
        keep = max(members, key=lambda m: m["g"]["cy"])
        sign = keep["sign"]
        want = "BU" if sign == "+" else "TD"      # BU orientation = head up the page, at the predator
        g = keep["g"]
        rot = g["rot"] if keep["model"] == want else (g["rot"] + 180) % 360
        xf = keep["sp"].find("p:spPr/a:xfrm", NS)
        off, ext = xf.find("a:off", NS), xf.find("a:ext", NS)
        if len(members) == 2:                     # span both arrows along the kept arrow's axis
            cx_c, cy_c, length = span(members, g)
            ext.set("cx", str(round(length)))
            off.set("x", str(round(cx_c - length / 2)))
            off.set("y", str(round(cy_c - g["cy"] / 2)))
            other = [m for m in members if m is not keep][0]
            other["sp"].getparent().remove(other["sp"])
        xf.set("rot", str(round(rot * 60000)))
        keep["sp"].find("p:spPr/a:solidFill/a:srgbClr", NS).set("val", GREY)
        for m in members:
            m["sign_sp"].getparent().remove(m["sign_sp"])
        print(" | ".join(str(v) for v in (
            keep["name"], sign, "predator (up)" if sign == "+" else "prey (down)",
            "thick" if g["cy"] > 800000 else "thin", "+".join(sorted(m["model"] for m in members)),
            keep["model"] != want, members[1]["name"] if len(members) == 2 and members[0] is keep
            else (members[0]["name"] if len(members) == 2 else ""))))


def main():
    args = [a for a in sys.argv[1:] if not a.startswith("--")]
    src, dst = args[0], args[1]
    positions, style = [4, 5], "modelsign"
    for a in sys.argv[1:]:
        if a.startswith("--style="):
            style = a.split("=")[1]
            if style not in ("modelsign", "signhead", "signline", "modelline"):
                raise SystemExit(f"unknown style {style}")
            continue
        if a.startswith("--slides"):
            positions = [int(v) for v in a.split("=")[1].split(",")]
    if os.path.exists(dst):
        raise SystemExit(f"refusing to overwrite {dst}")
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

    new_parts, new_order, legend = {}, [], []
    for pos, (sid, rid) in enumerate(sld, start=1):
        new_order.append(f'<p:sldId id="{sid}" r:id="{rid}"/>')
        if pos not in positions:
            continue
        part = "ppt/" + rel_target[rid]                      # e.g. ppt/slides/slide4.xml
        base = os.path.basename(part)
        new_base = f"slide{next_num}.xml"
        xml = recolour(zin.read(part), f"slide position {pos} ({base}) -> copy {new_base}", style)
        rels = zin.read(f"ppt/slides/_rels/{base}.rels").decode("utf-8")
        # a notes slide belongs to exactly one slide: the copy gets none
        rels, n_notes = re.subn(r'<Relationship [^>]*?Type="%s"[^>]*?/>' % re.escape(NOTES_REL), "", rels)
        new_parts[f"ppt/slides/{new_base}"] = xml
        new_parts[f"ppt/slides/_rels/{new_base}.rels"] = rels.encode("utf-8")
        ctypes = ctypes.replace("</Types>", f'<Override PartName="/ppt/slides/{new_base}" ContentType="{SLIDE_CT}"/></Types>')
        prels = prels.replace("</Relationships>", f'<Relationship Id="rId{next_rid}" Type="{SLIDE_REL}" Target="slides/{new_base}"/></Relationships>')
        new_order.append(f'<p:sldId id="{next_id}" r:id="rId{next_rid}"/>')
        legend.append((pos, base, new_base, n_notes))
        next_id, next_rid, next_num = next_id + 1, next_rid + 1, next_num + 1
    if len(legend) != len(positions):
        raise SystemExit("a requested slide position does not exist")
    pres = re.sub(r"<p:sldIdLst>.*?</p:sldIdLst>", "<p:sldIdLst>" + "".join(new_order) + "</p:sldIdLst>", pres, flags=re.S)
    replaced = {"ppt/presentation.xml": pres.encode("utf-8"),
                "ppt/_rels/presentation.xml.rels": prels.encode("utf-8"),
                "[Content_Types].xml": ctypes.encode("utf-8")}

    tmp = dst + ".tmp"
    with zipfile.ZipFile(tmp, "w") as zout:
        for info in zin.infolist():
            data = replaced.get(info.filename, None)
            if data is None:
                data = zin.read(info.filename)
            # pass the NAME, not the source ZipInfo (writestr mutates its header_offset)
            zout.writestr(info.filename, data, compress_type=info.compress_type)
        for name, data in new_parts.items():
            zout.writestr(name, data, compress_type=zipfile.ZIP_DEFLATED)
        zout.fp.flush()
        os.fsync(zout.fp.fileno())
    with zipfile.ZipFile(tmp) as zchk:
        assert zchk.testzip() is None
        assert len(zchk.namelist()) == len(names) + len(new_parts)
    os.replace(tmp, dst)
    print("\ncolours:", {f"{m}{s}": "#" + c for (m, s), c in COLOUR.items()} if style == "modelsign" else "#" + GREY)
    for pos, base, new_base, n_notes in legend:
        print(f"OK: copy of slide position {pos} ({base}) written as {new_base}, placed directly after it"
              f"{' (notes link not copied)' if n_notes else ''}")
    print(f"OK: wrote {dst} ({len(sld)} -> {len(new_order)} slides)")


if __name__ == "__main__":
    main()

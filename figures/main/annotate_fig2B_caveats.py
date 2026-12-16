#!/usr/bin/env python3
"""Internal-review Fig. 2B panels: every drawn arrow gets a text label, joined to it by a line, listing its
reliability caveats. Bold = notable (could change how the link is read), regular = minor.

Usage: python3 annotate_fig2B_caveats.py DECK.pptx OUT.pptx [GRADIENT]   (GRADIENT: PiYG, PuOr or PRGn; default PuOr)

Simon, 2026-12-04: "Which caveats apply at each cut-off: please add those comments as text captions with lines
to the relationship arrows on another set of Fig2Bs, building on the latest version which will depend on the
gradient colour. This will just be for internal review. Bold for notable, standard font for minor."

The panels are rebuilt from the deck's SL-icon slides (4 high islands, 9 atolls) with the chosen gradient at the
0.8 cut-off, so rerun with the gradient Simon picks. Caveats come live from column AE ('Flags raised') of
Docs/Science/Fig2A_interpretation_2026-11-09.xlsx, row matched on geomorphology, model and relationship; a drawn
arrow with no workbook row stops the build. The two new slides go after the last gradient candidate. Refuses
to overwrite OUT.
"""
import os
import sys

import openpyxl
from lxml import etree

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import add_fig2B_gradients_and_notes as A  # noqa: E402
import build_fig2B_variants as B  # noqa: E402

WORKBOOK = os.path.join(HERE, "..", "..", "Docs", "Science", "Fig2A_interpretation_2026-11-09.xlsx")
GEO_WB = {"HighIslands": "High islands", "Atolls": "Atolls"}
MODEL_WB = {"TD": "Top-down", "BU": "Bottom-up"}
WB_NAME = {"sicklefin_lemon_sharks": "Sicklefin lemon sharks", "reef_sharks": "Reef sharks", "piscivores": "Piscivores",
           "planktivores": "Planktivores", "herbivores": "Herbivores", "invertivores": "Invertivores",
           "hard_coral": "Hard coral", "crustose_coraline_algae": "Crustose coralline algae", "other_algae": "Other algae"}
# Notable = could change how the link is read (Claude's triage of Simon's question 2B, 2026-12-03/04, which he
# has not overruled): the high-island herbivore -> other algae slope shrinks by >= 0.3 with another adjustment
# set, and the two atoll reef shark links become weak when expressed in within-atoll SD units.
NOTABLE = {("HighIslands", "TD", "herbivores", "other_algae"): ("depends on adjustment",),
           ("Atolls", "TD", "reef_sharks", "planktivores"): ("pattern changes in within-geomorphology SD units",),
           ("Atolls", "TD", "reef_sharks", "invertivores"): ("pattern changes in within-geomorphology SD units",)}
PLAIN = {"probability of direction under 0.9": "share under 90% (thin arrow)",
         "refit far from reported slope": "approximate refit far from the reported slope",
         "depends on adjustment": "depends on adjustment (size moves >= 0.3 with another predictor set)",
         "pattern changes in within-geomorphology SD units": "pattern changes in within-geomorphology SD units"}
X_LABEL, W_LABEL = 11900000, 3850000        # right margin: slide content ends at x 11.7M EMU (MEASURED, slides 14/17)
Y_TOP, Y_BOTTOM = 700000, 11900000
LINE_COL, FONT_PT = "404040", 1000


def load_flags():
    ws = openpyxl.load_workbook(WORKBOOK, read_only=True, data_only=True)["Fig2A paths"]
    rows = list(ws.iter_rows(values_only=True))
    h = rows[0]
    assert h[0].startswith("Relationship") and h[30] == "Flags raised" and h[12].startswith("Slope in within"), h
    out = {}
    for r in rows[1:]:
        if r[0]:
            out[(r[1], r[2], r[0])] = ([f.strip() for f in (r[30] or "").split(";") if f.strip()], r[12])
    return out


def caveats(m, geo, flags):
    key = (GEO_WB[geo], MODEL_WB[m["model"]], f"{WB_NAME[m['pred']]} → {WB_NAME[m['prey']]}")
    if key not in flags:
        raise SystemExit(f"no workbook row for {key}")
    raised, sd_slope = flags[key]
    notable = NOTABLE.get((geo, m["model"], m["pred"], m["prey"]), ())
    lines = []
    for f in raised:
        text = PLAIN.get(f, f)
        if f.startswith("pattern changes") and sd_slope is not None:
            text += f" (slope {float(sd_slope):+.2f} in those units)"
        lines.append((text, f in notable))
    lines.sort(key=lambda t: not t[1])     # notable first
    return lines or [("no flags", False)]


def run(text, bold=False, colour="000000"):
    return (f'<a:r><a:rPr lang="en-GB" sz="{FONT_PT}" b="{1 if bold else 0}" dirty="0"><a:solidFill><a:srgbClr val="{colour}"/>'
            f'</a:solidFill><a:latin typeface="Arial"/></a:rPr><a:t>{text}</a:t></a:r>')


def label_xml(sid, x, y, h, head, lines):
    paras = f"<a:p>{run(head, colour='404040')}</a:p>" + "".join(
        f"<a:p>{run(('• ' + t), bold=b, colour='000000' if t != 'no flags' else '7F7F7F')}</a:p>" for t, b in lines)
    return (f'<p:sp xmlns:p="{B.NS["p"]}" xmlns:a="{B.NS["a"]}"><p:nvSpPr><p:cNvPr id="{sid}" name="Caveat label {sid}"/>'
            f'<p:cNvSpPr txBox="1"/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="{x}" y="{y}"/><a:ext cx="{W_LABEL}" cy="{h}"/>'
            f'</a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom><a:solidFill><a:srgbClr val="FFFFFF"/></a:solidFill>'
            f'<a:ln w="6350"><a:solidFill><a:srgbClr val="{LINE_COL}"/></a:solidFill></a:ln></p:spPr>'
            f'<p:txBody><a:bodyPr wrap="square" lIns="45720" tIns="27432" rIns="45720" bIns="27432" anchor="ctr"><a:normAutofit/></a:bodyPr>'
            f'<a:lstStyle/>{paras}</p:txBody></p:sp>')


def line_xml(sid, x1, y1, x2, y2):
    flip = (' flipH="1"' if x2 < x1 else "") + (' flipV="1"' if y2 < y1 else "")
    return (f'<p:cxnSp xmlns:p="{B.NS["p"]}" xmlns:a="{B.NS["a"]}"><p:nvCxnSpPr><p:cNvPr id="{sid}" name="Caveat line {sid}"/>'
            f'<p:cNvCxnSpPr/><p:nvPr/></p:nvCxnSpPr><p:spPr><a:xfrm{flip}><a:off x="{min(x1, x2)}" y="{min(y1, y2)}"/>'
            f'<a:ext cx="{abs(x2 - x1)}" cy="{abs(y2 - y1)}"/></a:xfrm><a:prstGeom prst="line"><a:avLst/></a:prstGeom>'
            f'<a:ln w="9525"><a:solidFill><a:srgbClr val="{LINE_COL}"/></a:solidFill><a:tailEnd type="oval" w="sm" len="sm"/>'
            f'</a:ln></p:spPr></p:cxnSp>')


def annotate(xml, kept, geo, flags):
    root = etree.fromstring(xml)
    tree = root.find("p:cSld/p:spTree", B.NS)
    sid = max(int(e.get("id")) for e in root.iter(B.P + "cNvPr")) + 1
    items = sorted(kept, key=lambda m: B.R.geom(m["sp"])["y"])
    slot = (Y_BOTTOM - Y_TOP) // len(items)
    notes = []
    for k, m in enumerate(items):
        g = B.R.geom(m["sp"])
        lines = caveats(m, geo, flags)
        head = (f"{'TD' if m['model'] == 'TD' else 'BU'} model: {A.PRETTY[m['pred']]} → {A.PRETTY[m['prey']]}, "
                f"slope {m['est']:+.2f}, share {100 * m['pd']:.0f}%")
        h = min(slot - 60000, 230000 * (1 + len(lines)) + 80000)
        y = Y_TOP + k * slot + (slot - h) // 2
        tree.append(etree.fromstring(line_xml(sid, X_LABEL, y + h // 2, int(g["x"]), int(g["y"]))))
        tree.append(etree.fromstring(label_xml(sid + 1, X_LABEL, y, h, head, lines)))
        sid += 2
        notes.append(head + ": " + "; ".join(("NOTABLE " if b else "") + t for t, b in lines))
    return etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True), notes


def main():
    import re
    import zipfile
    src, dst = sys.argv[1], sys.argv[2]
    grad = sys.argv[3] if len(sys.argv) > 3 else "PuOr"
    assert grad in B.GRADIENTS, grad
    if os.path.exists(dst):
        raise SystemExit(f"refusing to overwrite {dst}")
    flags = load_flags()
    slopes = B.load_slopes()
    zin = zipfile.ZipFile(src)
    pres, prels, rt, sld = A.slide_parts(zin)
    for pos, (geo, var, n) in A.LAYOUT.items():
        if A.n_arrow_shapes(zin.read("ppt/" + rt[sld[pos - 1][1]])) != n:
            raise SystemExit(f"slide {pos} is not {var} ({geo}): deck layout changed")
    insert_after = A.INSERT_AFTER + len(A.NEW)  # after the gradient candidates
    ctypes = zin.read("[Content_Types].xml").decode("utf-8")
    next_id = max(int(i) for i, _ in sld) + 1
    next_rid = max(int(r[3:]) for r in rt) + 1
    next_num = max(int(m.group(1)) for n in zin.namelist() if (m := re.fullmatch(r"ppt/slides/slide(\d+)\.xml", n))) + 1
    new_parts, order, plan = {}, [], {}
    for pos, (sid_, rid) in enumerate(sld, start=1):
        order.append(f'<p:sldId id="{sid_}" r:id="{rid}"/>')
        if pos != insert_after:
            continue
        for geo in ("HighIslands", "Atolls"):
            base = os.path.basename(rt[sld[A.SOURCE[geo] - 1][1]])
            rels = zin.read(f"ppt/slides/_rels/{base}.rels").decode("utf-8")
            rels = re.sub(r'<Relationship [^>]*?Type="%s"[^>]*?/>' % re.escape(B.R.NOTES_REL), "", rels)
            var = f"gradient_{grad}_pd80"
            xml, rels = B.build_variant(zin.read(f"ppt/slides/{base}"), rels, var, f"{geo} {var} caveats", slopes, geo, swap=False)
            # build_variant serialised its own tree; re-parse and re-find the kept arrows by shape id
            ids = {m["sp"].find("p:nvSpPr/p:cNvPr", B.NS).get("id"): m for m in B.LAST_KEPT}
            root = etree.fromstring(xml)
            for sp in root.iter(B.P + "sp"):
                c = sp.find("p:nvSpPr/p:cNvPr", B.NS)
                if c is not None and c.get("id") in ids:
                    ids[c.get("id")]["sp"] = sp
            assert all(m["sp"].getroottree().getroot() is root for m in ids.values()), "arrow lookup failed"
            xml, notes = annotate(etree.tostring(root), list(ids.values()), geo, flags)
            nb = f"slide{next_num}.xml"
            new_parts[f"ppt/slides/{nb}"] = xml
            new_parts[f"ppt/slides/_rels/{nb}.rels"] = rels.encode("utf-8")
            ctypes = ctypes.replace("</Types>", f'<Override PartName="/ppt/slides/{nb}" ContentType="{B.R.SLIDE_CT}"/></Types>')
            prels = prels.replace("</Relationships>", f'<Relationship Id="rId{next_rid}" Type="{B.R.SLIDE_REL}" Target="slides/{nb}"/></Relationships>')
            order.append(f'<p:sldId id="{next_id}" r:id="rId{next_rid}"/>')
            plan[len(order)] = (geo, var, notes)
            next_id, next_rid, next_num = next_id + 1, next_rid + 1, next_num + 1
    pres = re.sub(r"<p:sldIdLst>.*?</p:sldIdLst>", "<p:sldIdLst>" + "".join(order) + "</p:sldIdLst>", pres, flags=re.S)
    replaced = {"ppt/presentation.xml": pres.encode(), "ppt/_rels/presentation.xml.rels": prels.encode(),
                "[Content_Types].xml": ctypes.encode()}
    tmp = dst + ".stage1.pptx"
    with zipfile.ZipFile(tmp, "w") as zout:
        for info in zin.infolist():
            data = replaced.get(info.filename)
            zout.writestr(info.filename, zin.read(info.filename) if data is None else data, compress_type=info.compress_type)
        for name, data in new_parts.items():
            zout.writestr(name, data, compress_type=zipfile.ZIP_DEFLATED)
    from pptx import Presentation
    prs = Presentation(tmp)
    for pos, (geo, var, notes) in plan.items():
        prs.slides[pos - 1].notes_slide.notes_text_frame.text = (
            f"INTERNAL REVIEW ONLY. Fig. 2B {A.GEO_NAME[geo]}: {var} with caveat labels. Created {A.TODAY} by "
            f"figures/main/annotate_fig2B_caveats.py; arrows rebuilt from this deck's slide {A.SOURCE[geo]}.\n"
            f"{A.STYLE[var]}\nLabels: bold = notable (could change how the link is read), regular = minor. Caveats "
            f"are column AE ('Flags raised') of Docs/Science/Fig2A_interpretation_2026-11-09.xlsx.\n"
            + "\n".join(notes))
    prs.save(dst)
    os.remove(tmp)
    print(f"OK: wrote {dst}; caveat slides at " + ", ".join(f"{p} ({g})" for p, (g, _, _) in plan.items()))


if __name__ == "__main__":
    main()

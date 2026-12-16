#!/usr/bin/env python3
"""Add slope-gradient Fig. 2B candidates to the trimmed cut-off deck, and slide notes to every variant slide.

Usage: python3 add_fig2B_gradients_and_notes.py DECK.pptx OUT.pptx

Simon, 2026-12-04: "add the creation conditions and creation date to the slide notes per slide, e.g. cutoff
threshold value. And relevant caption elements"; "What if we had sign labels AND arrows AND colours relating
to slope ... colourblind-friendly gradient? Propose ... and I'll review."

DECK is "Ch 4 Figure maker 2026_12_pdcutoffs.pptx" after Simon removed the two unmodified food-web slides
(LibreOffice re-save, 2026-12-04 13:47). Its layout is checked before anything is written (LAYOUT: slide
position -> geomorphology, variant, expected arrow-shape count). New slides: for each of high islands
(source slide 4) and atolls (source slide 9), one copy per ramp in build_fig2B_variants.GRADIENTS, cut-off 0.8,
placed after slide 13. Every variant slide then gets notes. Refuses to overwrite OUT.
"""
import csv
import os
import re
import sys
import zipfile

from lxml import etree

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import build_fig2B_variants as B  # noqa: E402
import recolour_fig2B_arrows_by_model_sign as R  # noqa: E402

TODAY = "2026-12-04"
LAYOUT = {4: ("HighIslands", "SLicon", 6), 5: ("HighIslands", "purple_pd90", 4), 6: ("HighIslands", "modelsign_pd90", 4),
          7: ("HighIslands", "modelsign_pd80", 5), 8: ("HighIslands", "modelline_pd90", 8),
          9: ("Atolls", "SLicon", 12), 10: ("Atolls", "purple_pd90", 8), 11: ("Atolls", "modelsign_pd90", 8),
          12: ("Atolls", "modelsign_pd80", 11), 13: ("Atolls", "modelline_pd90", 16)}
SOURCE = {"HighIslands": 4, "Atolls": 9}
INSERT_AFTER = 13
NEW = [(g, f"gradient_{c}_pd80") for g in ("HighIslands", "Atolls") for c in B.GRADIENTS]
GEO_NAME = {"HighIslands": "High islands", "Atolls": "Atolls"}
PRETTY = {"sicklefin_lemon_sharks": "sicklefin lemon sharks", "reef_sharks": "reef sharks", "piscivores": "piscivores",
          "planktivores": "planktivores", "herbivores": "herbivores", "invertivores": "invertivores",
          "hard_coral": "hard coral", "crustose_coraline_algae": "CCA", "other_algae": "other algae"}

COMMON = ("Slopes: Results/SEM/variants/revised2_islandRE/brms_slopes_by_geomorphology.csv (reported model: "
          "R/05b_SEM_piecewise_brms.R --variant=revised2 --island-re). Share = % of the posterior on the slope's "
          "side of zero (prob_direction). Candidate links: the 18 direction-tested slopes with |slope| >= 0.3. "
          "Arrow pointing down the page = top-down model (prey predicted from predators); up = bottom-up model "
          "(predators predicted from prey). The sicklefin lemon shark icon is figures/icons/Sillouette_SL.png "
          "(mirrored and cropped 2026-12-04; the old deck re-used the reef shark image).")
STYLE = {
    "SLicon": ("All 18 links (no share cut-off). Existing purple style: thick arrow |slope| >= 0.5, thin 0.3 to "
               "<0.5; dark and light purple repeat the width coding; white + = positive slope, white bar = negative."),
    "purple_pd90": ("Share >= 90% only. Existing purple style: thick |slope| >= 0.5, thin 0.3 to <0.5; dark and light "
                    "purple repeat the width coding; + positive, bar negative."),
    "modelsign_pd90": ("Share >= 90% only. Colour = model and sign (manuscript version of 2026-11-18): light red "
                       "#FBADA7 top-down positive, dark red #954741 top-down negative, light green #76C5AD bottom-up "
                       "positive, dark green #105F47 bottom-up negative. Thick |slope| >= 0.5, thin 0.3 to <0.5; "
                       "+ positive, bar negative."),
    "modelsign_pd80": ("Share >= 80%. Width = certainty: thick share >= 90%, thin 80 to <90% (slope size is no "
                       "longer shown by width). Colour = model and sign as in the manuscript: light red top-down "
                       "positive, dark red top-down negative, light green bottom-up positive, dark green bottom-up "
                       "negative; + positive, bar negative."),
    "modelline_pd90": ("Share >= 90% only. Grey lines; direction = model; solid = positive, dashed = negative; no "
                       "sign symbols; line width = body of the old arrow (thick |slope| >= 0.5, thin 0.3 to <0.5). "
                       "Heads are triangles the size of the old arrow heads; paired arrows meet with a small gap."),
}
for c, pos_end in zip(B.GRADIENTS, ("green", "purple", "green")):
    STYLE[f"gradient_{c}_pd80"] = (
        f"CANDIDATE for review. Share >= 80%. Width = certainty: thick share >= 90%, thin 80 to <90%. Colour = slope "
        f"on the ColorBrewer {c} diverging ramp (colourblind-safe): {pos_end} positive, the other hue negative, "
        f"darker = larger |slope| (|slope| 0.3 palest, 1.0 darkest; ramp inset so 0.3 still shows on white). "
        f"Sign symbols kept (+ positive, bar negative); direction = model.")
SCRIPT = {"gradient": "figures/main/add_fig2B_gradients_and_notes.py (style code in build_fig2B_variants.py)",
          "other": "figures/main/build_fig2B_variants.py"}


def slide_parts(z):
    pres = z.read("ppt/presentation.xml").decode("utf-8")
    prels = z.read("ppt/_rels/presentation.xml.rels").decode("utf-8")
    rt = dict(re.findall(r'<Relationship Id="(rId\d+)"[^>]*?Target="([^"]+)"', prels))
    rt.update({i: t for t, i in re.findall(r'<Relationship[^>]*?Target="([^"]+)"[^>]*?Id="(rId\d+)"', prels)})
    sld = re.findall(r'<p:sldId id="(\d+)" r:id="(rId\d+)"/>', pres)
    assert len(sld) == pres.count("<p:sldId "), "unparsed sldId entries"
    return pres, prels, rt, sld


def n_arrow_shapes(xml):
    root = etree.fromstring(xml)
    return sum(1 for sp in root.iter(B.P + "sp")
               if (sp.find("p:spPr/a:prstGeom", B.NS) is not None
                   and sp.find("p:spPr/a:prstGeom", B.NS).get("prst") in ("rightArrow", "line", "triangle")
                   and "Arrow" in sp.find("p:nvSpPr/p:cNvPr", B.NS).get("name")))


def links_text(drawn, variant):
    cut = 0.8 if "pd80" in variant else 0.9 if "pd90" in variant else 0.0
    rows = []
    for m in sorted(drawn, key=lambda m: -m["pd"]):
        keep = m["pd"] >= cut
        width = ""
        if keep and "pd80" in variant:
            width = ", thick" if m["pd"] >= 0.9 else ", thin"
        colour = f", fill #{B.slope_colour(m['est'], variant.split('_')[1])[0]}" if keep and variant.startswith("gradient_") else ""
        rows.append(f"{'drawn' if keep else 'DROPPED'}: {PRETTY[m['pred']]} - {PRETTY[m['prey']]}, "
                    f"{'top-down' if m['model'] == 'TD' else 'bottom-up'} model, slope {m['est']:+.2f}, "
                    f"share {100 * m['pd']:.0f}%{width}{colour}")
    return "\n".join(rows)


def main():
    src, dst = sys.argv[1], sys.argv[2]
    if os.path.exists(dst):
        raise SystemExit(f"refusing to overwrite {dst}")
    slopes = B.load_slopes()
    zin = zipfile.ZipFile(src)
    names = zin.namelist()
    pres, prels, rt, sld = slide_parts(zin)
    # layout check: Simon edits this deck between turns
    for pos, (geo, var, n) in LAYOUT.items():
        got = n_arrow_shapes(zin.read("ppt/" + rt[sld[pos - 1][1]]))
        if got != n:
            raise SystemExit(f"slide {pos}: expected {var} ({geo}) with {n} arrow shapes, found {got}")
    drawn = {}
    for geo, pos in SOURCE.items():
        root = etree.fromstring(zin.read("ppt/" + rt[sld[pos - 1][1]]))
        drawn[geo] = B.parse_arrows(root, f"{geo} source slide {pos}", slopes, geo)
        assert len(drawn[geo]) == (6 if geo == "HighIslands" else 12)
    ctypes = zin.read("[Content_Types].xml").decode("utf-8")
    next_id = max(int(i) for i, _ in sld) + 1
    next_rid = max(int(r[3:]) for r in rt) + 1
    next_num = max(int(m.group(1)) for n in names if (m := re.fullmatch(r"ppt/slides/slide(\d+)\.xml", n))) + 1
    new_parts, new_order, plan = {}, [], dict(LAYOUT)
    for pos, (sid, rid) in enumerate(sld, start=1):
        new_order.append(f'<p:sldId id="{sid}" r:id="{rid}"/>')
        if pos != INSERT_AFTER:
            continue
        for geo, var in NEW:
            base = os.path.basename(rt[sld[SOURCE[geo] - 1][1]])
            rels = zin.read(f"ppt/slides/_rels/{base}.rels").decode("utf-8")
            rels = re.sub(r'<Relationship [^>]*?Type="%s"[^>]*?/>' % re.escape(R.NOTES_REL), "", rels)
            print(f"\n=== {geo} {var}")
            xml, rels = B.build_variant(zin.read(f"ppt/slides/{base}"), rels, var, f"{geo} {var}", slopes, geo, swap=False)
            nb = f"slide{next_num}.xml"
            new_parts[f"ppt/slides/{nb}"] = xml
            new_parts[f"ppt/slides/_rels/{nb}.rels"] = rels.encode("utf-8")
            ctypes = ctypes.replace("</Types>", f'<Override PartName="/ppt/slides/{nb}" ContentType="{R.SLIDE_CT}"/></Types>')
            prels = prels.replace("</Relationships>", f'<Relationship Id="rId{next_rid}" Type="{R.SLIDE_REL}" Target="slides/{nb}"/></Relationships>')
            new_order.append(f'<p:sldId id="{next_id}" r:id="rId{next_rid}"/>')
            plan[len(new_order)] = (geo, var, None)
            next_id, next_rid, next_num = next_id + 1, next_rid + 1, next_num + 1
    pres = re.sub(r"<p:sldIdLst>.*?</p:sldIdLst>", "<p:sldIdLst>" + "".join(new_order) + "</p:sldIdLst>", pres, flags=re.S)
    replaced = {"ppt/presentation.xml": pres.encode("utf-8"), "ppt/_rels/presentation.xml.rels": prels.encode("utf-8"),
                "[Content_Types].xml": ctypes.encode("utf-8")}
    tmp = dst + ".stage1.pptx"
    with zipfile.ZipFile(tmp, "w") as zout:
        for info in zin.infolist():
            data = replaced.get(info.filename)
            zout.writestr(info.filename, zin.read(info.filename) if data is None else data, compress_type=info.compress_type)
        for name, data in new_parts.items():
            zout.writestr(name, data, compress_type=zipfile.ZIP_DEFLATED)

    # notes, written with python-pptx (it creates the notes slides and their relationships)
    from pptx import Presentation
    prs = Presentation(tmp)
    for pos, (geo, var, _) in sorted(plan.items()):
        slide = prs.slides[pos - 1]
        script = SCRIPT["gradient" if var.startswith("gradient_") else "other"]
        src_note = ("source: this deck's slide " + str(SOURCE[geo]) if var.startswith("gradient_")
                    else "source: Ch 4 Figure maker 2026_10_LOGSfix.pptx slide " + ("4" if geo == "HighIslands" else "5"))
        text = (f"Fig. 2B {GEO_NAME[geo]}: variant {var}. Created {TODAY} by {script}; {src_note}.\n"
                f"{STYLE[var]}\n{COMMON}\nLinks:\n{links_text(drawn[geo], var)}")
        tf = slide.notes_slide.notes_text_frame
        if tf.text.strip():
            raise SystemExit(f"slide {pos} already has notes: not overwriting")
        tf.text = text
        print(f"notes: slide {pos} {geo} {var}")
    prs.save(dst)
    os.remove(tmp)
    chk = Presentation(dst)
    assert len(chk.slides) == len(new_order)
    for pos in plan:
        assert chk.slides[pos - 1].notes_slide.notes_text_frame.text.startswith("Fig. 2B")
    print(f"OK: wrote {dst} ({len(sld)} -> {len(new_order)} slides; notes on {len(plan)})")
    for pos, (geo, var, _) in sorted(plan.items()):
        print(f"  {pos}: {geo} {var}")


if __name__ == "__main__":
    main()

"""Build the four R1 (version 2) Word files. Run from the repository root:
   uv run --no-project --with lxml python -X utf8 tools/revision_docx/build_r1.py [output folder]"""
import os, re, sys, copy
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from engine import *
import values, tables, content_main, content_si, newrefs
OUT = sys.argv[1] if len(sys.argv) > 1 else "docs"
VERSION = "R1_v2"   # never reuse the suffix of files that people have edited
NAME = "Savoca et al._W2W river plastics_"
FIGS = ["workflow", "limits", "buoy", "stability", "extrap", "lit", "effects", "cq", "umap", "clusters"]
TABS = ["ranges", "dates", "recon", "blanks", "lod", "blankeffect", "large", "largeblanks", "segur", "rescaled", "metrics", "dens", "stability", "hindcast", "blanksub", "effects", "cq", "periods", "fluxci", "budget", "poly", "types"]
V = values.build(); USED = set()

def fill(x):
    def val(m): USED.add(m.group(1)); v = V[m.group(1)]; assert isinstance(v, str) and "?" not in v, m.group(0); return v
    x = re.sub(r"<<(\w+)>>", val, x)
    x = re.sub(r"\{\{([TFtf]):(\w+)\}\}", lambda m: ("S" if m.group(1).isupper() else "") + str((TABS if m.group(1) in "Tt" else FIGS).index(m.group(2)) + 1), x)
    return x.replace("{{NF}}", str(len(FIGS))).replace("{{NT}}", str(len(TABS)))

def math_par(doc):
    """Interval likelihood, inline in a centered paragraph."""
    r = lambda t: f'<m:r><m:rPr><m:sty m:val="i"/></m:rPr><w:rPr><w:rFonts w:ascii="Cambria Math" w:hAnsi="Cambria Math"/></w:rPr><m:t>{t}</m:t></m:r>'
    n = lambda t: f'<m:r><m:rPr><m:sty m:val="p"/></m:rPr><w:rPr><w:rFonts w:ascii="Cambria Math" w:hAnsi="Cambria Math"/></w:rPr><m:t xml:space="preserve">{t}</m:t></m:r>'
    sub = lambda a, b: f"<m:sSub><m:e>{r(a)}</m:e><m:sub>{r(b)}</m:sub></m:sSub>"; sup = lambda a, b: f"<m:sSup><m:e>{r(a)}</m:e><m:sup>{r(b)}</m:sup></m:sSup>"
    integ = lambda lo, hi: f'<m:nary><m:naryPr><m:chr m:val="∫"/><m:limLoc m:val="subSup"/></m:naryPr><m:sub>{lo}</m:sub><m:sup>{hi}</m:sup><m:e>{sup("L", "a")}{r("dL")}</m:e></m:nary>'
    x = (f'<m:oMath xmlns:m="{M_NS}" xmlns:w="{W}">{n("ln ")}{r("ℒ")}{n("(")}{r("a")}{n(") = ")}<m:nary><m:naryPr><m:chr m:val="∑"/><m:limLoc m:val="undOvr"/><m:supHide m:val="1"/></m:naryPr><m:sub>{r("j")}</m:sub><m:sup/><m:e>{sub("w", "j")}{n(" ln ")}'
         f'<m:d><m:dPr><m:begChr m:val="["/><m:endChr m:val="]"/></m:dPr><m:e><m:f><m:num>{integ(sub("c", "j"), sub("d", "j"))}</m:num><m:den>{integ(r("ℓ"), r("u"))}</m:den></m:f></m:e></m:d></m:e></m:nary></m:oMath>')
    p = etree.Element(q("p")); pp = etree.SubElement(p, q("pPr")); etree.SubElement(pp, q("jc")).set(q("val"), "center"); i = doc.mark("ins"); i.append(etree.fromstring(x)); p.append(i); doc.ppr_mark(p, "ins"); return p

def cites(text): return [k.strip() for g in re.findall(r"\[@([^\]]+)\]", text) for k in g.split(",")]

def build(doc, c, font, bib_like, bib_range, title):
    doc.comment_text = {k: fill(v) for k, v in c.COMMENTS.items()}; new = {}
    for i, b in enumerate(doc.blocks[:doc.bib0]):
        if b.tag != q("p"): continue
        if i in c.E: assert i not in c.SUB; new[i] = c.E[i]
        elif i in c.SUB:
            m = doc.markup(b)
            for a, z in c.SUB[i]:
                assert m.count(a) == 1, f"paragraph {i}: {m.count(a)} matches for {a[:70]!r}"; m = m.replace(a, z)
            new[i] = m
        elif i in c.DEL: continue
        else:
            m = doc.markup(b)
            if "[@" in m: new[i] = m
    for i in list(c.E) + list(c.SUB):
        if i >= doc.bib0: new[i] = c.E.get(i) or None
    for i in [i for i in new if new[i] is None]:
        m = doc.markup(doc.blocks[i])
        for a, z in c.SUB[i]: assert m.count(a) == 1, (i, a[:60], m[:200]); m = m.replace(a, z)
        new[i] = m
    new = {i: fill(t) for i, t in new.items()}; after = {i: [tuple(fill(x) if isinstance(x, str) and bl[0] == "p" else x for x in bl) for bl in L] for i, L in c.AFTER.items()}
    order = []                                       # citation order in the new document
    for i in range(len(doc.blocks)):
        texts = ([new[i]] if i in new else []) + [bl[1] for bl in after.get(i, []) if bl[0] == "p"]
        for t in texts:
            for k in cites(t):
                if k not in order: order.append(k)
    missing = [k for k in order if k not in doc.cite_items]; doc.cite_items.update({k: newrefs.item(k) for k in missing}); num = {k: n + 1 for n, k in enumerate(order)}
    print(title, "references", len(order), "new:", missing, "| dropped:", sorted(set(map(str, range(1, bib_range[1] - bib_range[0] + 2))) - set(order), key=int))
    # Citation group order: ACS lists the numbers of a group in increasing order.
    base = [visible(b) for b in doc.blocks]
    for i, b in enumerate(doc.blocks):
        if bib_range[0] <= i <= bib_range[1]: continue
        if i in c.IMG: doc.replace_image(b, *c.IMG[i])
        elif i in new: doc.rewrite(b, new[i], num)
        elif i in c.DEL: doc.delete_block(b)
        if i in c.CELLS if hasattr(c, "CELLS") else False:
            rs = b.findall(q("tr"))
            for (r, k), t in c.CELLS[i].items(): doc.rewrite(rs[r].findall(q("tc"))[k].find(q("p")), t, num)
        at = b
        for bl in after.get(i, []):
            if bl[0] == "p": n = doc.new_par(bl[1], doc.blocks[bl[2]] if bl[2] not in new else doc_like[bl[2]], num)
            elif bl[0] == "tbl": rows, w, o = getattr(tables, bl[1])(V); n = doc.table([[fill(str(x)) for x in r] for r in rows], w, font, num, **o)
            elif bl[0] == "img": n = doc.image_par(*bl[1:])
            elif bl[0] == "math": n = math_par(doc)
            at.addnext(n); at = n
    bibliography(doc, order, num, bib_range)
    layout(doc.root)

def layout(root):
    """Formatting only: drop leftover highlighting; keep captions with their tables and figures."""
    for h in list(root.iter(q("highlight"))): h.getparent().remove(h)
    kids = [b for b in root.find(q("body")) if b.tag in (q("p"), q("tbl"))]
    live = lambda b: b.tag == q("tbl") or b.find("w:pPr/w:rPr/w:del", NS) is None
    kids = [b for b in kids if live(b)]
    for a, b in zip(kids, kids[1:]):
        if a.tag != q("p"): continue
        text = "".join(t.text or "" for t in a.iter(q("t"))).strip()
        if (b.tag == q("tbl") and re.match(r"Table S?\d+\.", text)) or (b.tag == q("p") and next(a.iter(q("drawing")), None) is not None and not text):
            pp = a.find(q("pPr"))
            if pp is None: pp = etree.Element(q("pPr")); a.insert(0, pp)
            if pp.find(q("keepNext")) is None: pp.insert(1 if pp.find(q("pStyle")) is not None else 0, etree.Element(q("keepNext")))

def bibliography(doc, order, num, br):
    old = {str(i - br[0] + 1): doc.blocks[i] for i in range(br[0], br[1] + 1)}; keys = list(old); like = old["2"]
    ref = lambda k: re.sub(r"^(\[\[A\d\]\])*\(\d+\)\[\[TAB\]\]", "", OLDBIB[k]) if k in OLDBIB else newrefs.text(k); at = None
    if order[0] != "1":      # the first paragraph also holds the start of the bibliography field, so its text is replaced in place
        doc.rewrite(old["1"], "[[A1]][[A2]][[A3]](1)[[TAB]]" + ref(order[0]), num); at = old["1"]; keys = keys[1:]; order = order[1:]
    sm = difflib.SequenceMatcher(None, keys, order, autojunk=False)
    for tag, i1, i2, j1, j2 in sm.get_opcodes():
        if tag == "equal":
            for k in keys[i1:i2]:
                b = old[k]
                if num[k] != int(k): m = doc.markup(b); doc.rewrite(b, re.sub(r"\(%s\)" % k, f"({num[k]})", m, count=1), num)
                at = b
            continue
        for k in keys[i1:i2]:
            assert k != "1", "the first reference anchors the bibliography field"; doc.delete_block(old[k]); at = old[k]
        for k in order[j1:j2]:
            t = f"({num[k]})[[TAB]]" + ref(k)
            n = doc.new_par(t, None, num, plain=doc_plain, ppr=like.find(q("pPr"))); at.addnext(n); at = n

JOBS = {"main": ("main text", "docs/" + NAME + "main text_near final_SC tracked.docx", 95, content_main, (95, 148)), "si": ("SI", "docs/" + NAME + "SI_near final_SC tracked.docx", 227, content_si, (227, 236))}
if __name__ == "__main__":
    main_items = Doc(JOBS["main"][1], 95).cite_items; newrefs.MAIN = main_items
    content_main.AFTER.setdefault(92, []).extend([("p", "", 88), ("p", "**Table 2. Estimated flux of 115-480 µm microplastics past the four river gauges during the first high-flow period of 2023-2024 under different assumptions.** Billion particles, with 95% confidence intervals for the total. Intervals do not include recovery or retention, and only the row with blanks subtracted includes blanks. Intervals for each river are in Table {{T:fluxci}}.", 91), ("tbl", "main2")])
    content_main.AFTER[91] = [("tbl", "main1")]; content_main.DEL.add(92)
    for k, (lab, path, b0, c, br) in JOBS.items():
        doc = Doc(path, b0); base_root = copy.deepcopy(doc.root); OLDBIB = {str(i - br[0] + 1): doc.markup(doc.blocks[i]) for i in range(br[0], br[1] + 1)}; doc_plain = doc.plain_rpr(doc.tokens(doc.blocks[br[0] + 1])); doc_like = {i: copy.deepcopy(b) for i, b in enumerate(doc.blocks)}
        doc.save(f"{OUT}/base_{k}.docx" if OUT != "docs" else os.environ.get("R1_BASE", OUT) + f"/base_{k}.docx", base_root, comments=False, prune=False, media=False)
        build(doc, c, None, None, br, lab)
        assert set(doc.comments) == set(c.COMMENTS), set(c.COMMENTS) ^ set(doc.comments)
        # checks: rejecting every change gives the base back, paragraph by paragraph
        rej = reject_all(copy.deepcopy(doc.root)); A = [visible(p) for p in base_root.iter(q("p"))]; Z = [visible(p) for p in rej.iter(q("p"))]
        assert A == Z, next((i, a, z) for i, (a, z) in enumerate(zip(A, Z)) if a != z) if len(A) == len(Z) else (len(A), len(Z), next((i, a, z) for i, (a, z) in enumerate(zip(A, Z)) if a != z))
        doc.save(f"{OUT}/{NAME}{lab}_{VERSION}_tracked.docx", doc.root)
        clean = strip_comments(accept_all(copy.deepcopy(doc.root))); doc.save(f"{OUT}/{NAME}{lab}_{VERSION}_clean.docx", clean, comments=False)
        txt = "\n".join(visible(p) for p in clean.iter(q("p"))); caps = re.findall(r"^(?:\[IMAGE\])?\s*(Figure|Table|Fig\.) S?(\d+)\.", txt, re.M)
        print("  comments", len(doc.comments), "| captions", {t: [int(n) for x, n in caps if x == t] for t in ("Fig.", "Figure", "Table")}); assert not re.search(r"<<|\{\{|\[\[|\[@", txt), re.search(r".{40}(<<|\{\{|\[\[|\[@).{40}", txt).group(0)

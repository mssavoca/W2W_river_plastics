"""Build the R2 Word files: tracked changes against the R1_v2 text that the editor assessed. Run from the repository root:
   uv run --no-project --with lxml python -X utf8 tools/revision_docx/build_r2.py <output folder>"""
import copy, os, re, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import engine; from engine import *
import newrefs, build_r1, values_r2, content_r2
engine.DATE = "2026-12-29T22:00:00Z"; Doc.rid_prefix = "rIdR2"
OUT = sys.argv[1]; NAME = "Savoca et al._W2W river plastics_"; VERSION = "R2"; SOURCE = "R1_v2"; CONTENT = content_r2; TABLES = values_r2      # build_r3.py changes these
V = values_r2.build(); USED = set()
newrefs.REFS["lee"] = dict(DOI="10.1016/j.cageo.2005.03.012", title="Statistical analysis of water-quality data containing multiple detection limits: S-language software for regression on order statistics", journal="Computers & Geosciences", abbr="Comput. Geosci.", vol="31", issue="10", page="1241-1248", year=2005, au=["Lee, Lopaka", "Helsel, Dennis"])

def fill(x):
    def val(m): USED.add(m.group(1)); return V[m.group(1)]
    return re.sub(r"<<(\w+)>>", val, x)

def old_comments(path):
    """(block, anchor text, comment text) for each comment in the source file."""
    f = load(path); root = accept_all(etree.fromstring(f["word/document.xml"])); out = []
    text = {c.get(q("id")): "".join(t.text or "" for t in c.iter(q("t"))) for c in etree.fromstring(f["word/comments.xml"])}
    for i, b in enumerate(root.find(q("body"))):
        live = {}; depth = 0
        for e in b.iter():
            if e.tag == q("commentRangeStart"): live[e.get(q("id"))] = [""]
            elif e.tag == q("commentRangeEnd"): live[e.get(q("id"))].append(True)
            elif e.tag == q("fldChar"): depth += {"begin": 1, "end": -1}.get(e.get(q("fldCharType")), 0)
            elif e.tag == q("t") and not depth:
                for v in live.values():
                    if len(v) == 1: v[0] += e.text or ""
        out += [(i, v[0].strip(" ,"), text[k]) for k, v in live.items()]
    return out

def once(m, a, z, where):
    assert m.count(a) == 1, f"{where}: {m.count(a)} matches for {a[:80]!r}"; return m.replace(a, z)

def new_row(doc, like, texts, num):
    """A tracked new row with the layout of an existing one."""
    tr = copy.deepcopy(like); tcs = tr.findall(q("tc")); assert len(tcs) == len(texts), (len(tcs), texts)
    for e in tr.iter():
        for k in [k for k in e.attrib if k.endswith("}paraId") or k.endswith("}textId")]: del e.attrib[k]
    for tc, x in zip(tcs, texts):
        ps = tc.findall(q("p")); plain = doc.plain_rpr(doc.tokens(ps[0])); pp = ps[0].find(q("pPr"))
        if not len(plain) and pp is not None and pp.find(q("rPr")) is not None: plain = doc.plain_rpr([]) if pp.find(q("rPr")) is None else copy.deepcopy(pp.find(q("rPr")))
        ps[0].addprevious(doc.new_par(x, None, num, plain=plain, ppr=pp)); [tc.remove(p) for p in ps]
    pr = tr.find(q("trPr"))
    if pr is None: pr = etree.Element(q("trPr")); y = tr.find(q("tblPrEx")); tr.insert(0 if y is None else 1, pr)
    pr.append(doc.mark("ins")); return tr

def build(kind, label, bib):
    c = getattr(CONTENT, kind); path = f"docs/{NAME}{label}_{SOURCE}_tracked.docx"; doc = Doc(path, bib[0]); doc.id = 50000; base = copy.deepcopy(doc.root)
    newrefs.MAIN = MAIN_ITEMS or doc.cite_items; doc.cite_items["lee"] = newrefs.item("lee"); new = {}
    old = {i: doc.markup(b) for i, b in enumerate(doc.blocks) if b.tag == q("p")}
    for i, t in c.E.items(): new[i] = t
    for i, pairs in c.SUB.items():
        for a, z in pairs: new[i] = once(new.get(i, old.get(i)), a, z, f"{label} {i}")
    anchors = {i: list(v) for i, v in c.ANCHOR.items()}; text = dict(c.COMMENTS); replaced = set()
    for n, (i, a, t) in enumerate(old_comments(path)):
        hit = [r for r in c.REPLACED if t.startswith(r)]
        if hit: replaced.add(hit[0]); continue
        text[f"old{n}"] = t; anchors.setdefault(i, []).append((a, f"old{n}"))
    assert replaced == c.REPLACED, c.REPLACED - replaced
    for i, L in anchors.items():
        for a, k in L: new[i] = once(new.get(i, old[i]), a, f"[[C:{k}]]{a}[[/C:{k}]]", f"{label} comment {i}")
    new = {i: fill(t) for i, t in new.items()}; doc.comment_text = {k: fill(t) for k, t in text.items()}
    after = {i: [(b[0], fill(b[1]), *b[2:]) for b in L] for i, L in c.AFTER.items()}
    # Reference numbers follow the order of first citation, including table cells.
    order = []; cites = lambda t: [k.strip() for g in re.findall(r"\[@([^\]]+)\]", t) for k in g.split(",")]
    for i, b in enumerate(doc.blocks[:bib[0]]):
        for t in ([new.get(i, old[i])] if b.tag == q("p") else [doc.markup(p) for p in b.iter(q("p"))]) + [x[1] for x in after.get(i, []) if x[0] == "p"]: order += [k for k in dict.fromkeys(cites(t)) if k not in order]
    num = {k: n + 1 for n, k in enumerate(order)}; assert set(order) >= set(doc.num2item and map(str, doc.num2item)), "a reference is no longer cited"
    like = {i: copy.deepcopy(b) for i, b in enumerate(doc.blocks)}; font_rpr = doc.plain_rpr(doc.tokens(doc.blocks[bib[0] + 1]))
    build_r1.OLDBIB = {str(i - bib[0] + 1): old[i] for i in range(bib[0], bib[1] + 1)}; build_r1.doc_plain = font_rpr
    moved = lambda t: any(num[k] != int(k) for k in cites(t) if k.isdigit())
    for i, b in enumerate(doc.blocks[:]):
        if bib[0] <= i <= bib[1]: continue
        if i in c.IMG: doc.replace_image(b, *c.IMG[i])
        elif i in c.DEL: doc.delete_block(b)
        elif b.tag == q("p"):
            if i in new or moved(old[i]): doc.rewrite(b, new.get(i, old[i]), num)
        elif b.tag == q("tbl"):
            trs = b.findall(q("tr")); rows0 = copy.deepcopy(trs); cells = dict(c.CELLS.get(i, {}))
            if kind == "si" and i == 201 and SOURCE == "R1_v2":
                r = [n for n, tr in enumerate(trs) if "".join(t.text or "" for t in tr.find(q("tc")).iter(q("t"))) == "7/29/2025"]; assert len(r) == 1; cells[r[0], 0] = "7/28/2025"
            for r, tr in enumerate(trs):
                for k, tc in enumerate(tr.findall(q("tc"))):
                    for p in tc.findall(q("p")):
                        m = doc.markup(p)
                        if (r, k) in cells: doc.rewrite(p, fill(cells[r, k]), num)
                        elif moved(m): doc.rewrite(p, m, num)
            for r in c.ROWS.get(i, ()):
                pr = trs[r].find(q("trPr"))
                if pr is None: pr = etree.Element(q("trPr")); x = trs[r].find(q("tblPrEx")); trs[r].insert(0 if x is None else 1, pr)
                pr.append(doc.mark("del")); [doc._del_par(p) for p in trs[r].iter(q("p"))]
            for r, like_row, texts in reversed(getattr(c, "NEWROWS", {}).get(i, ())): trs[r].addnext(new_row(doc, rows0[like_row], [fill(x) for x in texts], num))
        at = b
        for bl in after.get(i, []):
            if bl[0] == "p": n = doc.new_par(bl[1], like[bl[2]], num)
            else: rows, w, o = getattr(TABLES, bl[1])(V); n = doc.table([[fill(str(x)) for x in r] for r in rows], w, None, num, **o)
            at.addnext(n); at = n
    if any(num[k] != int(k) for k in order if k.isdigit()) or "lee" in order: build_r1.bibliography(doc, order, num, bib)
    build_r1.layout(doc.root); assert set(doc.comments) == set(text), set(text) ^ set(doc.comments)
    rej = reject_all(copy.deepcopy(doc.root)); A, Z = ([visible(p) for p in x.iter(q("p"))] for x in (base, rej)); assert A == Z, next((a, z) for a, z in zip(A, Z) if a != z) if len(A) == len(Z) else (len(A), len(Z))
    doc.save(f"{OUT}/base_{kind}.docx", base, comments=False, prune=False, media=False)
    doc.save(f"{OUT}/{NAME}{label}_{VERSION}_tracked.docx", doc.root)
    clean = strip_comments(accept_all(copy.deepcopy(doc.root))); doc.save(f"{OUT}/{NAME}{label}_{VERSION}_clean.docx", clean, comments=False)
    txt = "\n".join(visible(p) for p in clean.iter(q("p"))); bad = re.search(r".{40}(<<|\{\{|\[\[|\[@).{40}", txt); assert not bad, bad.group(0)
    empty = [t for t in clean.iter(q("tbl")) if not "".join(x.text or "" for x in t.iter(q("t"))).strip()]; assert not empty
    print(label, "| references", len(order), "| comments", len(doc.comments), "| tables", len(list(clean.iter(q("tbl")))), "| changes", len(list(doc.root.iter(q("ins")))) + len(list(doc.root.iter(q("del")))))
    return doc

MAIN_ITEMS = None
if __name__ == "__main__":
    MAIN_ITEMS = build("main", "main text", (109, 169)).cite_items; build("si", "SI", (250, 264))

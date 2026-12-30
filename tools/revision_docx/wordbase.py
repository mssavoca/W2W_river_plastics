"""Helpers for building the R1 Word files: accept earlier tracked changes, split citation fields into
their own runs, and list paragraphs. Works on unpacked document.xml with lxml."""
import copy, re, zipfile
from lxml import etree
W = "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
NS = {"w": W}
def q(t): return "{%s}%s" % (W, t)

def load(path):
    z = zipfile.ZipFile(path)
    return {n: z.read(n) for n in z.namelist() if not n.endswith("/")}

def accept_all(root):
    """Accept every tracked change. Emptied paragraphs, rows and tables are removed."""
    for t in ("rPrChange", "pPrChange", "tblPrChange", "trPrChange", "tcPrChange", "sectPrChange", "tblGridChange", "numberingChange"):
        for e in root.findall(".//" + q(t)): e.getparent().remove(e)
    for tr in list(root.iter(q("tr"))):
        p = tr.find(q("trPr"))
        if p is not None and p.find(q("del")) is not None: tr.getparent().remove(tr)
    for tbl in list(root.iter(q("tbl"))):
        if tbl.find(q("tr")) is None: tbl.getparent().remove(tbl)
    marked = [p for p in root.iter(q("p")) if p.find("w:pPr/w:rPr/w:del", NS) is not None]
    for tag in ("del", "moveFrom"):
        for e in list(root.iter(q(tag))):
            if e.getparent() is not None and e.getparent().tag not in (q("rPr"), q("trPr")): e.getparent().remove(e)
    for tag in ("ins", "moveTo"):
        for e in list(root.iter(q(tag))):
            par = e.getparent()
            if par.tag in (q("rPr"), q("trPr")): par.remove(e); continue
            i = par.index(e)
            for c in list(e): par.insert(i, c); i += 1
            par.remove(e)
    for t in ("moveFromRangeStart", "moveFromRangeEnd", "moveToRangeStart", "moveToRangeEnd"):
        for e in list(root.iter(q(t))): e.getparent().remove(e)
    for p in marked:                      # deleted paragraph mark: join content to the next paragraph
        content = [c for c in p if c.tag != q("pPr")]
        nxt = p.getnext()
        if any(c.tag in (q("r"), q("hyperlink")) for c in content) and nxt is not None and nxt.tag == q("p"):
            at = 1 if nxt.find(q("pPr")) is not None else 0
            for c in content: nxt.insert(at, c); at += 1
        p.getparent().remove(p)
    return root

def strip_comments(root):
    for t in ("commentRangeStart", "commentRangeEnd"):
        for e in list(root.iter(q(t))): e.getparent().remove(e)
    for e in list(root.iter(q("commentReference"))):
        r = e.getparent(); r.remove(e)
        if not [c for c in r if c.tag != q("rPr")]: r.getparent().remove(r)
    return root

def split_runs(root):
    """One content element per run, so a citation field never shares a run with body text."""
    for r in list(root.iter(q("r"))):
        kids = [c for c in r if c.tag != q("rPr")]
        if len(kids) < 2: continue
        rpr = r.find(q("rPr")); par = r.getparent(); at = par.index(r)
        for k in kids:
            n = etree.Element(q("r"))
            if rpr is not None: n.append(copy.deepcopy(rpr))
            n.append(k); par.insert(at, n); at += 1
        par.remove(r)
    for e in list(root.iter(q("proofErr"))) + list(root.iter(q("lastRenderedPageBreak"))):
        p = e.getparent(); p.remove(e)
        if p.tag == q("r") and not [c for c in p if c.tag != q("rPr")]: p.getparent().remove(p)
    return root

def visible(p):
    """Text of a paragraph with citation fields shown as {n}."""
    out, depth, phase, buf = [], 0, "", ""
    for e in p.iter():
        if e.tag == q("fldChar"):
            t = e.get(q("fldCharType"))
            if t == "begin": depth += 1; phase = "code"; buf = ""
            elif t == "separate": phase = "res"
            else:
                depth -= 1
                if depth == 0: out.append("{" + buf + "}"); phase = ""
        elif e.tag == q("t"):
            if depth and phase == "res": buf += e.text or ""
            elif not depth: out.append(e.text or "")
        elif e.tag in (q("drawing"), q("pict"), q("object")): out.append("[IMAGE]")
        elif e.tag == q("br"): out.append("[BR]")
        elif e.tag == q("tab") and e.getparent().tag == q("r"): out.append("\t")
        elif e.tag.endswith("}oMath"): out.append("[MATH]")
    return "".join(out)

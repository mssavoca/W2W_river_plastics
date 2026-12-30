"""Turn a base document plus new paragraph text into a tracked-change document.

New text uses a small markup:
  *italic*  **bold**  ^{superscript}  _{subscript}  [@3,9,haverson] citation  [[A1]] nth object of the
  base paragraph (equation, image, symbol, link)  [[BR]] [[TAB]]  <<name>> value from an export
  {{T:key}} {{F:key}} table or figure number  [[C:key]]...[[/C:key]] text a Word comment is attached to
"""
import copy, difflib, json, re, struct
from wordbase import *

AUTHOR = "Scott Coffin"
DATE = "2026-12-29T12:00:00Z"
XML_SPACE = "{http://www.w3.org/XML/1998/namespace}space"
R_NS = "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
A_NS = "http://schemas.openxmlformats.org/drawingml/2006/main"
WP_NS = "http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing"
M_NS = "http://schemas.openxmlformats.org/officeDocument/2006/math"
RPR_ORDER = ["rStyle", "rFonts", "b", "bCs", "i", "iCs", "caps", "smallCaps", "strike", "dstrike", "outline", "shadow", "emboss",
             "imprint", "noProof", "snapToGrid", "vanish", "webHidden", "color", "spacing", "w", "kern", "position", "sz", "szCs",
             "highlight", "u", "effect", "bdr", "shd", "fitText", "vertAlign", "rtl", "cs", "em", "lang", "eastAsianLayout", "specVanish", "oMath"]
WORD = re.compile(r"\s+|[\w’'µ\-–]+(?:[.,]\d+)*|[^\w\s]")

def on(rpr, tag):
    e = rpr.find(q(tag)) if rpr is not None else None
    return e is not None and e.get(q("val")) not in ("0", "false", "none")

def fmt_of(rpr):
    v = rpr.find(q("vertAlign")) if rpr is not None else None
    v = v.get(q("val")) if v is not None else ""
    return (on(rpr, "b"), on(rpr, "i"), {"superscript": "^", "subscript": "_"}.get(v, ""))

def sort_rpr(rpr):
    def k(e):
        n = etree.QName(e).localname
        return RPR_ORDER.index(n) if n in RPR_ORDER else 99
    kids = sorted(rpr, key=k)
    for c in list(rpr): rpr.remove(c)
    for c in kids: rpr.append(c)
    return rpr

def style_rpr(plain, fmt):
    """Plain run properties plus bold, italic, or vertical alignment."""
    r = copy.deepcopy(plain) if plain is not None else etree.Element(q("rPr"))
    for t in ("b", "bCs", "i", "iCs", "vertAlign", "highlight", "rStyle"):
        for e in r.findall(q(t)): r.remove(e)
    if fmt[0]: r.append(etree.Element(q("b"))); r.append(etree.Element(q("bCs")))
    if fmt[1]: r.append(etree.Element(q("i"))); r.append(etree.Element(q("iCs")))
    if fmt[2]: etree.SubElement(r, q("vertAlign")).set(q("val"), "superscript" if fmt[2] == "^" else "subscript")
    return sort_rpr(r)

def text_run(text, rpr, deleted=False):
    r = etree.Element(q("r"))
    if rpr is not None and len(rpr): r.append(copy.deepcopy(rpr))
    t = etree.SubElement(r, q("delText" if deleted else "t")); t.text = text; t.set(XML_SPACE, "preserve")
    return r

def rng(nums):
    nums = sorted(set(nums)); out = []; i = 0
    while i < len(nums):
        j = i
        while j + 1 < len(nums) and nums[j + 1] == nums[j] + 1: j += 1
        out.append(str(nums[i]) if j == i else (f"{nums[i]},{nums[j]}" if j == i + 1 else f"{nums[i]}–{nums[j]}")); i = j + 1
    return ",".join(out)

class Tok:
    __slots__ = ("kind", "key", "text", "fmt", "els", "rpr", "cites", "run")
    def __init__(s, kind, key, text="", fmt=None, els=None, rpr=None, cites=None, run=None):
        s.kind, s.key, s.text, s.fmt, s.els, s.rpr, s.cites, s.run = kind, key, text, fmt, els, rpr, cites, run

class Doc:
    rid_prefix = "rIdR1"      # a later revision needs its own prefix
    def __init__(s, path, bibliography_start):
        s.files = load(path)
        s.root = etree.fromstring(s.files["word/document.xml"])
        accept_all(s.root); strip_comments(s.root); split_runs(s.root)
        s.body = s.root.find(q("body")); s.blocks = list(s.body)
        s.id = 9000; s.cite_items = {}; s.comments = []; s.media = {}; s.comment_text = {}
        s.bib0 = bibliography_start
        s.rels = etree.fromstring(s.files["word/_rels/document.xml.rels"])
        s._read_citations()

    def nid(s): s.id += 1; return str(s.id)
    def mark(s, tag):
        e = etree.Element(q(tag)); e.set(q("id"), s.nid()); e.set(q("author"), AUTHOR); e.set(q("date"), DATE); return e

    # ---- citations -------------------------------------------------------------------------
    def _fields(s, p):
        depth = 0; cur = None
        for r in p.iter(q("r")):
            fc = r.find(q("fldChar")); t = fc.get(q("fldCharType")) if fc is not None else None
            if t == "begin":
                depth += 1
                if depth == 1: cur = [r]; continue
            if depth: cur.append(r)
            if t == "end":
                depth -= 1
                if depth == 0: yield cur; cur = None

    def _read_citations(s):
        """Map each number in the base bibliography to its Zotero item."""
        s.num2item = {}; pend = []
        for i, b in enumerate(s.blocks):
            if b.tag != q("p") or i >= s.bib0: continue
            for f in s._fields(b):
                code = "".join(e.text or "" for r in f for e in r.iter(q("instrText")))
                if "CSL_CITATION" not in code: continue
                js, _ = json.JSONDecoder().raw_decode(code[code.index("{"):])
                shown = "".join(e.text or "" for r in f for e in r.iter(q("t")))
                nums = []
                for part in shown.split(","):
                    a = re.split("[–-]", part.strip()); nums += list(range(int(a[0]), int(a[-1]) + 1))
                pend.append((nums, js["citationItems"]))
        for nums, items in sorted(pend, key=lambda x: len(x[0])):
            assert len(nums) == len(items), (nums, len(items))
            left = [x for x in items if x["itemData"]["title"] not in {s.num2item[n]["itemData"]["title"] for n in nums if n in s.num2item}]
            free = [n for n in nums if n not in s.num2item]
            assert len(left) == len(free), (nums, len(left), len(free))
            if len(free) == 1: s.num2item[free[0]] = left[0]
            elif free: s.num2item.update(s._match_bib(free, left))
        s.cite_items = {str(k): v for k, v in s.num2item.items()}

    def _match_bib(s, nums, items):
        norm = lambda x: re.sub("[^a-z0-9]", "", re.sub("<[^>]+>", "", x).lower())
        out = {}
        for n in nums:
            line = next((visible(b) for b in s.blocks[s.bib0:] if b.tag == q("p") and visible(b).startswith(f"({n})")), None)
            hit = [x for x in items if line and norm(x["itemData"]["title"])[:45] in norm(line)]
            if len(hit) != 1: raise ValueError(f"cannot match reference {n}: {[x['itemData']['title'][:50] for x in items]}")
            out[n] = hit[0]
        return out

    def cite_field(s, keys, shown, rpr):
        items = []
        for k in keys:
            it = copy.deepcopy(s.cite_items[k]); items.append(it)
        js = {"citationID": "r1" + "".join(re.sub(r"\W", "", k)[:6] for k in keys)[:12] + str(s.id),
              "properties": {"formattedCitation": "\\super " + shown.replace("–", "\\uc0\\u8211{}") + "\\nosupersub{}", "plainCitation": shown, "noteIndex": 0},
              "citationItems": items, "schema": "https://github.com/citation-style-language/schema/raw/master/csl-citation.json"}
        s.id += 1; out = []
        def run(child):
            r = etree.Element(q("r")); r.append(copy.deepcopy(rpr)); r.append(child); out.append(r)
        def fc(t): e = etree.Element(q("fldChar")); e.set(q("fldCharType"), t); return e
        run(fc("begin")); it = etree.Element(q("instrText")); it.set(XML_SPACE, "preserve")
        it.text = " ADDIN ZOTERO_ITEM CSL_CITATION " + json.dumps(js, ensure_ascii=False) + " "; run(it); run(fc("separate"))
        t = etree.Element(q("t")); t.text = shown; run(t); run(fc("end"))
        return out

    @staticmethod
    def _closed(kids):
        """True when the field that starts here also ends in this paragraph (the bibliography field does not)."""
        d = 0
        for k in kids:
            c = k.find(q("fldChar"))
            if c is not None: d += {"begin": 1, "end": -1}.get(c.get(q("fldCharType")), 0)
            if d == 0: return True
        return False

    # ---- tokens ------------------------------------------------------------------------------
    def tokens(s, p):
        toks = []; kids = [k for k in p if k.tag not in (q("pPr"), q("bookmarkStart"), q("bookmarkEnd"))]; i = 0
        while i < len(kids):
            k = kids[i]
            if k.tag == q("r"):
                fc = k.find(q("fldChar"))
                if fc is not None and fc.get(q("fldCharType")) == "begin" and s._closed(kids[i:]):
                    grp = [k]; d = 1
                    while d:
                        i += 1; grp.append(kids[i]); c = kids[i].find(q("fldChar"))
                        if c is not None: d += {"begin": 1, "end": -1}.get(c.get(q("fldCharType")), 0)
                    code = "".join(e.text or "" for r in grp for e in r.iter(q("instrText"))); shown = "".join(e.text or "" for r in grp for e in r.iter(q("t")))
                    if "CSL_CITATION" in code:
                        nums = []
                        for part in shown.split(","):
                            a = re.split("[–-]", part.strip()); nums += list(range(int(a[0]), int(a[-1]) + 1))
                        toks.append(Tok("cite", ("C", shown, tuple(map(str, nums))), shown, els=grp, cites=[str(n) for n in nums]))
                    else: toks.append(Tok("obj", ("O", id(grp[0])), els=grp))
                    i += 1; continue
                t = k.find(q("t")); rpr = k.find(q("rPr"))
                if t is not None:
                    f = fmt_of(rpr)
                    for w in WORD.findall(t.text or ""): toks.append(Tok("w", (w, f), w, f, rpr=rpr, run=k))
                elif k.find(q("br")) is not None: toks.append(Tok("br", ("BR", k.find(q("br")).get(q("type"))), els=[k]))
                elif k.find(q("tab")) is not None: toks.append(Tok("tab", ("TAB",), els=[k]))
                else: toks.append(Tok("obj", ("O", id(k)), els=[k]))
            else: toks.append(Tok("obj", ("O", id(k)), els=[k]))
            i += 1
        return toks

    def markup(s, p):
        out = []; n = 0; cur = (False, False, "")
        def close(c): return ("}" if c[2] else "") + ("*" if c[1] else "") + ("**" if c[0] else "")
        def opn(c): return ("**" if c[0] else "") + ("*" if c[1] else "") + (c[2] + "{" if c[2] else "")
        for t in s.tokens(p):
            f = t.fmt if t.kind == "w" else (False, False, "")
            if t.kind == "w" and t.text.isspace(): f = cur if not cur[2] else (cur[0], cur[1], "")
            if f != cur: out.append(close(cur) + opn(f)); cur = f
            if t.kind == "w": out.append(t.text)
            elif t.kind == "cite": out.append("[@" + ",".join(t.cites) + "]")
            elif t.kind == "br": out.append("[[BR]]")
            elif t.kind == "tab": out.append("[[TAB]]")
            else: n += 1; out.append(f"[[A{n}]]")
        return "".join(out) + close(cur)

    def parse(s, text, base_objs, plain, numbers):
        toks = []; b = i = False; v = ""; pos = 0
        pat = re.compile(r"\[@([^\]]+)\]|\[\[(/?C:\w+|A\d+|BR|TAB)\]\]|\*\*|\*|([\^_])\{|\}")
        def words(x):
            for w in WORD.findall(x): f = (b, i, v); toks.append(Tok("w", (w, f), w, f))
        for m in pat.finditer(text):
            words(text[pos:m.start()]); pos = m.end(); g = m.group(0)
            if m.group(1):
                keys = [k.strip() for k in m.group(1).split(",")]
                keys = sorted(set(keys), key=lambda k: numbers.get(k, 0)); shown = rng([numbers[k] for k in keys]) if numbers else "?"
                toks.append(Tok("cite", ("C", shown, tuple(keys)), shown, cites=keys))
            elif m.group(2):
                c = m.group(2)
                if c == "BR": toks.append(Tok("br", ("BR", None)))
                elif c == "TAB": toks.append(Tok("tab", ("TAB",)))
                elif c[0] == "A": o = base_objs[int(c[1:]) - 1]; toks.append(Tok("obj", o.key, els=o.els))
                else: toks.append(Tok("cm", ("CM", c), c))
            elif g == "**": b = not b
            elif g == "*": i = not i
            elif m.group(3): v = m.group(3)
            elif v: v = ""
            else: words("}")
        words(text[pos:]); assert not (b or i or v), "unclosed markup: " + text[:80]
        return toks

    def plain_rpr(s, toks):
        best = {}
        for t in toks:
            if t.kind == "w" and not t.fmt[2]:
                k = etree.tostring(style_rpr(t.rpr, (0, 0, ""))); best.setdefault(k, [0, t.rpr]); best[k][0] += len(t.text)
        return style_rpr(max(best.values(), key=lambda x: x[0])[1], (0, 0, "")) if best else etree.Element(q("rPr"))

    # ---- emission ----------------------------------------------------------------------------
    def emit(s, toks, mode, plain, used):
        """Runs for a list of tokens. mode: keep, ins or del."""
        out = []; buf = None
        def flush():
            nonlocal buf
            if buf: out.append(text_run(buf[0], buf[1], mode == "del")); buf = None
        for t in toks:
            if t.kind == "w":
                rpr = t.rpr if t.rpr is not None or mode != "ins" else style_rpr(plain, t.fmt); tag = id(t.run) if t.run is not None else t.fmt
                if buf and buf[2] == tag: buf[0] += t.text
                else: flush(); buf = [t.text, rpr, tag]
                continue
            flush()
            if t.kind == "cm": out.append(("cm", t.text)); continue
            if t.kind == "cite": els = t.els if t.els is not None else s.cite_field(t.cites, t.text, style_rpr(plain, (False, False, "^")))
            elif t.els is not None: els = t.els
            else:
                r = etree.Element(q("r")); r.append(copy.deepcopy(plain)); etree.SubElement(r, q("br" if t.kind == "br" else "tab")); els = [r]
            for e in els:
                e = copy.deepcopy(e)
                if mode == "del":
                    for x in e.iter(q("t")): x.tag = q("delText")
                    for x in e.iter(q("instrText")): x.tag = q("delInstrText")
                out.append(e)
        flush(); return out

    def wrap(s, els, tag):
        """Put runs into w:ins or w:del; comment markers and hyperlinks stay outside."""
        out = []; cur = None
        for e in els:
            if isinstance(e, tuple): out.append(e); cur = None
            elif e.tag == q("hyperlink"):
                runs = [r for r in e if r.tag == q("r")]; m = s.mark(tag); e.insert(e.index(runs[0]), m)
                for r in runs: m.append(r)
                out.append(e); cur = None
            elif e.tag.startswith("{%s}" % M_NS) and e.tag.endswith("oMathPara"):
                for om in e.findall("{%s}oMath" % M_NS):
                    for r in list(om.iter("{%s}r" % M_NS)):
                        m = s.mark(tag); par = r.getparent(); par.replace(r, m); m.append(r)
                out.append(e); cur = None
            else:
                if cur is None: cur = s.mark(tag); out.append(cur)
                cur.append(e)
        return out

    def rewrite(s, p, text, numbers):
        old = s.tokens(p); objs = [t for t in old if t.kind == "obj"]; plain = s.plain_rpr(old)
        s.fill(p, old, s.parse(text, objs, plain, numbers), plain)

    def fill(s, p, old, new, plain):
        a, b = [t.key for t in old], [t.key for t in new]
        ops = [list(o) for o in difflib.SequenceMatcher(None, a, b, autojunk=False).get_opcodes()]
        size = lambda ts: sum(len(t.text) if t.kind == "w" else 6 for t in ts)
        same = sum(size(old[o[1]:o[2]]) for o in ops if o[0] == "equal"); objs_kept = [t for t in new if t.kind == "obj"]
        if old and new and same < .42 * size(old) and not objs_kept: ops = [["replace", 0, len(old), 0, len(new)]]
        for n, o in enumerate(ops):          # do not leave islands of a word or two between changes
            if o[0] == "equal" and 0 < n < len(ops) - 1:
                seg = old[o[1]:o[2]]
                if all(t.kind == "w" for t in seg) and sum(not t.text.isspace() for t in seg) <= 3 and size(seg) < 18: o[0] = "replace"
        merged = []
        for o in ops:
            if merged and merged[-1][0] != "equal" and o[0] != "equal": merged[-1] = ["replace", merged[-1][1], o[2], merged[-1][3], o[4]]
            else: merged.append(o)
        out = []; used = set()
        for tag, i1, i2, j1, j2 in merged:
            if tag == "equal": out += s.emit(old[i1:i2], "keep", plain, used)
            else:
                if i2 > i1: out += s.wrap(s.emit(old[i1:i2], "del", plain, used), "del")
                if j2 > j1: out += s.wrap(s.emit(new[j1:j2], "ins", plain, used), "ins")
        for k in list(p):
            if k.tag not in (q("pPr"), q("bookmarkStart"), q("bookmarkEnd")): p.remove(k)
        for e in out:
            if isinstance(e, tuple): s.place_comment(p, e[1])
            else: p.append(e)

    # ---- comments ----------------------------------------------------------------------------
    def place_comment(s, p, code):
        key = code.split(":")[1]
        if code[0] == "C":
            assert key in s.comment_text, key
            s.comments.append(key); e = etree.SubElement(p, q("commentRangeStart")); e.set(q("id"), str(len(s.comments) - 1))
        else:
            n = str(s.comments.index(key)); etree.SubElement(p, q("commentRangeEnd")).set(q("id"), n)
            r = etree.SubElement(p, q("r")); etree.SubElement(r, q("commentReference")).set(q("id"), n)

    # ---- block operations --------------------------------------------------------------------
    def ppr_mark(s, p, tag):
        ppr = p.find(q("pPr"))
        if ppr is None: ppr = etree.Element(q("pPr")); p.insert(0, ppr)
        rpr = ppr.find(q("rPr"))
        if rpr is None:
            rpr = etree.Element(q("rPr")); at = len(ppr)
            for i, c in enumerate(ppr):
                if c.tag in (q("sectPr"), q("pPrChange")): at = i; break
            ppr.insert(at, rpr)
        rpr.insert(0, s.mark(tag))

    def delete_block(s, b):
        if b.tag == q("tbl"):
            for tr in b.findall(q("tr")):
                pr = tr.find(q("trPr"))
                if pr is None:
                    pr = etree.Element(q("trPr")); x = tr.find(q("tblPrEx")); tr.insert(0 if x is None else 1, pr)
                pr.append(s.mark("del"))
                for p in tr.iter(q("p")): s._del_par(p)
        else: s._del_par(b)

    def _del_par(s, p):
        old = s.tokens(p); els = s.wrap(s.emit(old, "del", None, set()), "del")
        for k in list(p):
            if k.tag not in (q("pPr"), q("bookmarkStart"), q("bookmarkEnd")): p.remove(k)
        for e in els: p.append(e)
        s.ppr_mark(p, "del")

    def new_par(s, text, like, numbers, plain=None, ppr=None, track=True):
        p = etree.Element(q("p")); src = ppr if ppr is not None else (like.find(q("pPr")) if like is not None else None)
        if src is not None:
            src = copy.deepcopy(src)
            for t in src.findall(q("sectPr")): src.remove(t)
            for x in src.findall("w:rPr/w:ins", NS) + src.findall("w:rPr/w:del", NS): x.getparent().remove(x)
            p.append(src)
        if plain is None: plain = s.plain_rpr(s.tokens(like)) if like is not None else etree.Element(q("rPr"))
        els = s.emit(s.parse(text, [], plain, numbers), "ins", plain, set())
        for e in (s.wrap(els, "ins")):
            if isinstance(e, tuple): s.place_comment(p, e[1])
            else: p.append(e)
        s.ppr_mark(p, "ins"); return p

    def image_run(s, path, width_in, alt):
        data = open(path, "rb").read(); w, h = struct.unpack(">II", data[16:24]); name = "r1_" + path.replace("\\", "/").split("/")[-1]
        rid = s.rid_prefix + str(len(s.media) + 1); s.media[name] = data
        rel = etree.SubElement(s.rels, "{http://schemas.openxmlformats.org/package/2006/relationships}Relationship")
        rel.set("Id", rid); rel.set("Type", R_NS + "/image"); rel.set("Target", "media/" + name)
        cx = int(width_in * 914400); cy = int(cx * h / w); n = s.nid(); esc = alt.replace("&", "&amp;").replace('"', "&quot;").replace("<", "&lt;")
        x = f'''<w:r xmlns:w="{W}" xmlns:wp="{WP_NS}" xmlns:a="{A_NS}" xmlns:r="{R_NS}" xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture"><w:drawing><wp:inline distT="0" distB="0" distL="0" distR="0"><wp:extent cx="{cx}" cy="{cy}"/><wp:docPr id="{n}" name="{name}" descr="{esc}"/><wp:cNvGraphicFramePr><a:graphicFrameLocks noChangeAspect="1"/></wp:cNvGraphicFramePr><a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture"><pic:pic><pic:nvPicPr><pic:cNvPr id="{n}" name="{name}"/><pic:cNvPicPr/></pic:nvPicPr><pic:blipFill><a:blip r:embed="{rid}"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill><pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="{cx}" cy="{cy}"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r>'''
        return etree.fromstring(x)

    def replace_image(s, p, path, width_in, alt):
        for r in [r for r in p.iter(q("r")) if r.find(q("drawing")) is not None]:
            par = r.getparent(); i = par.index(r); par.remove(r); d = s.mark("del"); d.append(r); n = s.mark("ins"); n.append(s.image_run(path, width_in, alt)); par.insert(i, d); par.insert(i + 1, n)

    def image_par(s, path, width_in, alt):
        p = etree.Element(q("p")); pp = etree.SubElement(p, q("pPr")); etree.SubElement(pp, q("keepNext")); etree.SubElement(pp, q("jc")).set(q("val"), "center")
        n = s.mark("ins"); n.append(s.image_run(path, width_in, alt)); p.append(n); s.ppr_mark(p, "ins"); return p

    def table(s, rows, widths, font, numbers, size=17, header=1, bold_rows=()):
        """New table: thin rules above and below the header and at the foot, repeated header row."""
        t = etree.Element(q("tbl")); pr = etree.SubElement(t, q("tblPr"))
        e = etree.SubElement(pr, q("tblW")); e.set(q("w"), str(sum(widths))); e.set(q("type"), "dxa")
        bd = etree.SubElement(pr, q("tblBorders"))
        for side in ("top", "bottom"):
            e = etree.SubElement(bd, q(side)); [e.set(q(k), v) for k, v in (("val", "single"), ("sz", "8"), ("space", "0"), ("color", "auto"))]
        etree.SubElement(pr, q("tblLayout")).set(q("type"), "fixed")
        mar = etree.SubElement(pr, q("tblCellMar"))
        for side in ("left", "right"): e = etree.SubElement(mar, q(side)); e.set(q("w"), "60"); e.set(q("type"), "dxa")
        g = etree.SubElement(t, q("tblGrid"))
        for w in widths: etree.SubElement(g, q("gridCol")).set(q("w"), str(w))
        for ri, row in enumerate(rows):
            tr = etree.SubElement(t, q("tr")); tp = etree.SubElement(tr, q("trPr")); etree.SubElement(tp, q("cantSplit"))
            if ri < header: etree.SubElement(tp, q("tblHeader"))
            tp.append(s.mark("ins"))
            cells = row if len(row) == len(widths) else [row[0]]; assert len(row) in (1, len(widths)), row
            for ci, val in enumerate(cells):
                tc = etree.SubElement(tr, q("tc")); cp = etree.SubElement(tc, q("tcPr"))
                e = etree.SubElement(cp, q("tcW")); e.set(q("w"), str(widths[ci] if len(cells) > 1 else sum(widths))); e.set(q("type"), "dxa")
                if len(cells) == 1: etree.SubElement(cp, q("gridSpan")).set(q("val"), str(len(widths)))
                if ri < header:
                    b = etree.SubElement(cp, q("tcBorders")); e = etree.SubElement(b, q("bottom")); [e.set(q(k), v) for k, v in (("val", "single"), ("sz", "4"), ("space", "0"), ("color", "auto"))]
                ppr = etree.Element(q("pPr"))
                if ri < len(rows) - 1 and len(rows) <= 22: etree.SubElement(ppr, q("keepNext"))
                sp = etree.SubElement(ppr, q("spacing")); [sp.set(q(k), v) for k, v in (("before", "20"), ("after", "20"), ("line", "240"), ("lineRule", "auto"))]
                rp = etree.Element(q("rPr")); 
                etree.SubElement(rp, q("sz")).set(q("val"), str(size)); etree.SubElement(rp, q("szCs")).set(q("val"), str(size))
                val = str(val); val = f"**{val}**" if (ri < header or len(cells) == 1 or ri in bold_rows) and val and "**" not in val else val
                tc.append(s.new_par(val, None, numbers, plain=rp, ppr=ppr))
        return t

    # ---- package -----------------------------------------------------------------------------
    def comments_xml(s):
        root = etree.Element(q("comments"), nsmap={"w": W})
        for i, k in enumerate(s.comments):
            c = etree.SubElement(root, q("comment")); c.set(q("id"), str(i)); c.set(q("author"), AUTHOR); c.set(q("date"), DATE); c.set(q("initials"), "SC")
            p = etree.SubElement(c, q("p")); r = etree.SubElement(p, q("r")); t = etree.SubElement(r, q("t")); t.text = s.comment_text[k]; t.set(XML_SPACE, "preserve")
        return etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True)

    def save(s, path, root, comments=True, prune=True, media=True):
        files = dict(s.files); rels = copy.deepcopy(s.rels); ct = etree.fromstring(files["[Content_Types].xml"]); CT = "{http://schemas.openxmlformats.org/package/2006/content-types}"
        for n in [n for n in files if re.match(r"word/(_rels/)?comments", n)]:
            del files[n]
        for r in list(rels):
            if "omments" in r.get("Target"): rels.remove(r)
        for o in list(ct):
            if "omments" in (o.get("PartName") or ""): ct.remove(o)
        if comments and s.comments:
            files["word/comments.xml"] = s.comments_xml()
            r = etree.SubElement(rels, "{http://schemas.openxmlformats.org/package/2006/relationships}Relationship"); r.set("Id", "rIdR1c"); r.set("Type", R_NS + "/comments"); r.set("Target", "comments.xml")
            o = etree.SubElement(ct, CT + "Override"); o.set("PartName", "/word/comments.xml"); o.set("ContentType", "application/vnd.openxmlformats-officedocument.wordprocessingml.comments+xml")
        if media: files.update({"word/media/" + k: v for k, v in s.media.items()})
        if not any(d.get("Extension", "").lower() == "png" for d in ct.findall(CT + "Default")):
            d = etree.Element(CT + "Default"); d.set("Extension", "png"); d.set("ContentType", "image/png"); ct.insert(0, d)
        xml = etree.tostring(root, xml_declaration=True, encoding="UTF-8", standalone=True); files["word/document.xml"] = xml
        if prune:                                   # drop pictures the document no longer shows
            used = set(re.findall(rb'r:(?:embed|link|id|pict)="([^"]+)"', xml))
            for r in list(rels):
                if r.get("Type").endswith("/image") and r.get("Id").encode() not in used:
                    rels.remove(r)
            keep = {"word/" + r.get("Target") for r in rels if r.get("Type").endswith("/image")}
            other = b"".join(v for k, v in files.items() if k.endswith(".rels") and k != "word/_rels/document.xml.rels")
            for n in [n for n in files if n.startswith("word/media/") and n not in keep and n.split("/")[-1].encode() not in other]: del files[n]
        files["word/_rels/document.xml.rels"] = etree.tostring(rels, xml_declaration=True, encoding="UTF-8", standalone=True)
        files["[Content_Types].xml"] = etree.tostring(ct, xml_declaration=True, encoding="UTF-8", standalone=True)
        with zipfile.ZipFile(path, "w", zipfile.ZIP_DEFLATED) as z:
            for n in ["[Content_Types].xml"] + [n for n in files if n != "[Content_Types].xml"]: z.writestr(n, files[n])

def reject_all(root):
    """Reject this script's changes; the result must equal the base."""
    for tr in list(root.iter(q("tr"))):
        p = tr.find(q("trPr"))
        if p is not None and p.find(q("ins")) is not None: tr.getparent().remove(tr)
    for tbl in list(root.iter(q("tbl"))):
        if tbl.find(q("tr")) is None: tbl.getparent().remove(tbl)
    gone = [p for p in root.iter(q("p")) if p.find("w:pPr/w:rPr/w:ins", NS) is not None]
    for e in list(root.iter(q("ins"))):
        if e.getparent() is not None and e.getparent().tag not in (q("rPr"), q("trPr")): e.getparent().remove(e)
    for e in list(root.iter(q("del"))):
        par = e.getparent()
        if par.tag in (q("rPr"), q("trPr")): par.remove(e); continue
        i = par.index(e)
        for c in list(e): par.insert(i, c); i += 1
        par.remove(e)
    for x in root.iter(q("delText")): x.tag = q("t")
    for x in root.iter(q("delInstrText")): x.tag = q("instrText")
    for p in gone:
        assert not visible(p).strip(), visible(p)[:80]
        p.getparent().remove(p)
    return strip_comments(root)

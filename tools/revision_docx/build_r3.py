"""Build the R3 Word files: tracked changes against the R2 text that the editor assessed. Run from the repository root:
   uv run --no-project --with lxml python -X utf8 tools/revision_docx/build_r3.py <output folder>"""
import build_r2 as b, content_r3, values_r3
b.engine.DATE = "2026-12-30T18:00:00Z"; b.Doc.rid_prefix = "rIdR3"
b.VERSION, b.SOURCE, b.CONTENT, b.TABLES = "R3", "R2", content_r3, values_r3
b.V = V = values_r3.build(); b.USED.clear()
si = content_r3.si
si.NEWROWS[192] = [(2, 1, values_r3.mda_row(V, s, n)) for s, n in (("particle_water_6", "Field, water blanks with particle records"), ("mixed_22", "All 22 field; laboratory summary counts for the 13 without particle records"), ("summary_22", "All 22 field, laboratory summary counts only"), ("summary_9", "The same nine field, laboratory summary counts only"))]
for r, n in enumerate(("polypropylene", "polystyrene", "polyethylene", "polyamides", "polyesters"), 7):
    for k, c in enumerate(("all", "no_preds", "last_stage"), 1): si.CELLS[252][r, k] = V["_sh"](c, n)
if __name__ == "__main__":
    b.MAIN_ITEMS = b.build("main", "main text", (109, 169)).cite_items; b.build("si", "SI", (257, 272))

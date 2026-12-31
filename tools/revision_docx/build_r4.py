"""Build the R4 Word files: tracked changes against the R3 text. Run from the repository root:
   uv run --no-project --with lxml python -X utf8 tools/revision_docx/build_r4.py <output folder>"""
import build_r2 as b, content_r4, values_r4
b.engine.DATE = "2026-12-31T22:00:00Z"; b.Doc.rid_prefix = "rIdR4"
b.VERSION, b.SOURCE, b.CONTENT, b.TABLES = "R4", "R3", content_r4, values_r4
b.V = values_r4.build(); b.USED.clear()
if __name__ == "__main__":
    b.MAIN_ITEMS = b.build("main", "main text", (110, 170)).cite_items; b.build("si", "SI", (262, 277))

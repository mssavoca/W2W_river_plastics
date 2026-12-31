# Word files for revision 1

`build_r1.py` builds the tracked and clean main text and SI (`docs/*_R1_v2_*.docx`; `VERSION` in the script sets the name) from the "SC tracked" copies, which it only reads.

```bash
# from the repository root; set R1_BASE so that the two base_*.docx check files stay out of docs/
R1_BASE=<scratch folder> uv run --no-project --with lxml python -X utf8 tools/revision_docx/build_r1.py
```

**A rebuild overwrites the files of the current `VERSION`. Once people have edited those files in Word, do not run it again;** pass another output folder instead.

| File | Contents |
|---|---|
| `content_main.py`, `content_si.py` | New text, by paragraph number in the source file. `<<name>>` is a value from an export; `{{T:key}}` and `{{F:key}}` are SI table and figure numbers |
| `values.py`, `tables.py` | Read every new number and table from `data_output/manuscript/` |
| `newrefs.py` | References added in this revision |
| `engine.py`, `wordbase.py` | Tracked changes, Zotero citation fields, tables, images, comments |

## Revision 2

`build_r2.py <output folder>` builds the R2 files from the R1_v2 tracked files, with text in `content_r2.py` and values in `values_r2.py`. The folder must exist. Copy the results to `docs/` only if nobody has edited the R2 files there. Run `R/flux_season.R`, `R/censored_concentration.R`, `R/open_items.R` and `tools/independent_check/check_r2.py` first; the build stops if any checked value disagrees.

The build fails if a replaced phrase is not found exactly once, a comment is not placed, or rejecting every change does not reproduce the source text.

## Revision 3

`build_r3.py <output folder>` builds the R3 files from the R2 tracked files, with text in `content_r3.py` and values in `values_r3.py`. It reuses `build_r2.py`. Run `R/revision3.R` and `tools/independent_check/check_r3.py` first. Existing tables are edited cell by cell, and `NEWROWS` adds rows, so that no deleted tables show as empty grids. Do not copy the results over R3 files that people have edited.

## Revision 4

`build_r4.py <output folder>` builds the R4 files from the R3 tracked files, with text in `content_r4.py` and values in `values_r4.py`. It makes only the edits that do not depend on the laboratory export; every particle number is still from the January export. Do not copy the results over R4 files that people have edited.

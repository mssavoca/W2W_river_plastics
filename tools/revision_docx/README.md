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

The build fails if a replaced phrase is not found exactly once, a comment is not placed, or rejecting every change does not reproduce the source text.

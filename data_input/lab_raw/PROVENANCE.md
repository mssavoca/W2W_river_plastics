# Raw lab data

Matt Savoca supplied these files through [W2W_MBNMS](https://github.com/mssavoca/W2W_MBNMS). They were copied on 2026-12-31 from the local checkout at commit `a473b4c059e80b8830be9c792d6e9165b53232ca` (2026-12-30). The five inputs entered that repository in Matt Savoca’s upload `3504369` on the same day. The Moore Institute produced the laboratory particle export. Matt supplied the optical workbooks and is listed as last editor on the beach, seawater and lab-blank workbooks. The river workbook has no embedded Office author metadata, and the original workbook preparers could not be verified.

| File | Contents | MD5 |
| --- | --- | --- |
| `full_particle_data_06182026.csv` | 18 June 2026 laboratory µFTIR export with per-particle measurements, spectra metadata and scan fractions | `9862bbdd83dd406ac25e711493e6da78` |
| `5,000-500 um river sample data_8.18.25.xlsx` | River optical-microscopy totals and detections for 500–5000 µm | `4fbcccd7c0eff5c1f777f4d09879a4fa` |
| `5,000-500 um beach sample data_10.24.25.xlsx` | Beach optical-microscopy totals and detections for 500–5000 µm | `03dec85a458770ed044f3fe18bc284f4` |
| `5,000-500 um seawater sample data_10.19.24.xlsx` | Seawater optical-microscopy totals and detections for 500–5000 µm | `42cdcbf4ad38a791ec4c4cc58a6fe73a` |
| `LabBlanks_10.30.25.xlsx` | Optical lab-blank summaries and detections | `4998ad9b3261008ad9a17fc834116de6` |

The following byte-for-byte copies are under `archive/W2W_MBNMS/` for reference. Matt Savoca supplied all three. Repository history attributes the reference code to Matt.

| File | Contents | MD5 |
| --- | --- | --- |
| `Util.R` | Data import, identification rules, cleaning and tabulation | `c07593e95291574231f7c6c72d038f0e` |
| `Extra code.R` | Exploratory analysis and plotting code | `10cb0ccfd5f1387e389f70d9ca03f9b2` |
| `Figs for Year 1 mtg.Rmd` | Figures and tables for the first-year project meeting | `caebf79366edd38d59937343d0ed2317` |

`sample_id_corrections.csv` records the literal rules from Savoca’s code. The phase at the end of `source` identifies when a rule runs. Two raw labels contain quoted CRLF line breaks from the original data. `known_issues.csv` records unresolved assignments and historical behavior.

## Verification against stored files

Verify mode reports the exact expected summary and optical differences below and fails for any other difference. The builder compares the full rebuilt objects against the stored references with only these changes applied in memory.

- **`Part_dets_final.rds`** reproduces exactly as an R object, including all 55,862 rows and 35 columns in order.
- **`Part_dets_summ_final.rds`** reproduces the December audit’s `data_output/manuscript/matt_update/Part_dets_summ_rebuilt.rds` exactly, including all 1,479 groups in order. The older summary in `data_input/` has four older blank IDs and lacks the locations for those four plus `PRB20250709 Airblank` (22 groups). After aligning the four aliases, counts match exactly. Five mean scan fractions differ at floating-point precision, affecting four extrapolated counts and three concentrations. The two affected samples are `SLR20240122SS` and `SRR20250403SS`.
- **`Opt_micro_all_cut.rds`** has the same 192 rows in order. For `LabBlank_072825` (used 28 July 2025, picked 29 July), the workbook summary gives 5 total particles (4 fibers, 1 fragment). Its detection sheet lists 15 (14 fibers, 1 fragment), matching the stored RDS counts. Both dates refer to the same blank in the workbook. Neither sheet lists a separate Hopkins blank used 29 July. All other fields and rows match exactly.
- **`Opt_micro_river_dets_cut.rds`** rebuilds 253 rows from sheet 2 by dropping `Site_ID` and `Original_ID`. There is no supplied RDS for an exact comparison. The first-draft scripts read optical lab-blank detections from sheet 2 of the local workbook. The archived combined optical-detection product `Opt_micro_dets_clean.rds` has no current caller or supplied RDS. The archived `Aliquot_multiplier.csv` read was unused in the build and that file was absent from the checkout.
- **`Part_dets_comb.rds` and `Part_dets_summ.rds`** are earlier products. Their source export was absent from the supplied checkout, so these files remain the historical inputs.

## LabGuru worksheet

The PI approved including the raw lab data and the worksheet in this repository on 2026-12-31. The workbook at `data_input/MBMS_LabGuruSampleWorksheet.xlsx` has MD5 `713750066b9f5594e0439f50bef71182`. Cell `MBMS_01!AN3` records that the Google Drive folder link was removed. The exported worksheet CSVs were regenerated from this file.

## Remaining references

- The provenance URL above and `archive/W2W_MBNMS/` identify the source. The dated correspondence in `docs/lab_questions/lab_data_questions.md` retains its original references. The rendered snapshot `docs/provenance/main_text.html` still reflects the earlier external paths.
- The beach, seawater and lab-blank workbooks retain Savoca’s original Mac folder in the workbook metadata. The supplied workbooks have no external Excel links, and the builder reads the sheets directly.
- Word comments refer to the original optical file in `docs/Savoca et al._W2W river plastics_main text_near final.docx` and its `_SC tracked.docx` copy. The same comments appear in local extracts under `.claude/finalize/`. The search found no direct reference in `docs/Reviews/email_to_Win_draft.md`.
- The risk analysis, example and scratch script still use the separately installed PSSDplusplus package and its bundled toxicity data. Their setup can install the package from ToMEx’s GitHub repository if it is missing. The RIVM benchmark uses local derived tables when the optional RIVM clone is absent. `RIVM_REPO_DIR` can point to a separate checkout. See `data_input/external/rivm/PROVENANCE.md`.

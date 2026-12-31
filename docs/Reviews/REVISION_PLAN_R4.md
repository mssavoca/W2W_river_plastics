# Revision 4 — decisions for Scott Coffin

## PI decisions, 2026-12-31

Switch the river manuscript to the June export after the Moore Institute confirms it is final. January remains the default until then. The June-derived 135–385 µm window, the CRR/SRR inclusions and the unresolved sample and filter labels still need decisions. Both June runs retain the 57-sample cohort and keep containers 22, 38, 50 and 120 as filed. The three water blanks identified in `known_issues.csv` are classified as field blanks in June, and all 22 measured field blanks enter the June field MDA. The PI also approved including the raw data and the link-removed LabGuru workbook in the repository.

**R4 Word files.** `docs/*_R4_*.docx` (tracked against R3) hold the edits that do not depend on the export: field blanks, digestion, density, filter labels, scans before separation, and the merged Carmel sample in Table S7. Every particle number is still from January, and a comment at the abstract says so. `data_output/manuscript/revision4_june/sentence_changes.csv` lists each sentence that changes with the June export. The co-authors have not seen R1–R3 or the decision letters.

## What changed

R1–R3 used the January export. Matt supplied his cleaning code and said he kept flagged spectra. Counting all lengths without spectral screening in the June 2026 export reproduces his 3,777 plastics. With the paper’s rules, June gives about half the January mean. The editor requires another review if the headline numbers or polymer composition change. Switching exports changes both. [Matt audit](../../data_output/manuscript/matt_update/FINDINGS.md) · [Count comparison](../../data_output/manuscript/matt_update/summary_size_tests.csv) · [R3 conditions](REVISION_PLAN_R3.md)

| Same manuscript rules | January (R3) | June |
|---|---:|---:|
| Size window used (µm, upper limit excluded) | 115–480 | 115–480 |
| Screened particles | 3,085 | 1,358 |
| Mean / median (particles/L) | 0.361 / 0.155 | 0.168 / 0.075 |
| Field-blank MDA (particles/L) and blanks used | 0.402 (9) | 0.159 (22) |
| First season, billion particles past gauges | 138.2–282.6 | 58.6–124.4 |
| Second season, constant concentration, billion particles past gauges | 56.9 | 32.9 |
| PP / PS / PE / polyamides, scaled for subsampling | 37.5 / 20.4 / 16.4 / 14.6% | 38.3 / 11.9 / 14.0 / 27.3% |
| Pooled differential slope, weighted lattice fit (95% interval) | −2.41 (−2.80 to −2.15) | −2.47 (−3.02 to −2.07) |

The flux range varies concentration assumptions alone, with contamination, MDA and recovery outside its scope. The second season covers 188.2 billion L in both cases. [Headlines](../../data_output/manuscript/new_export/headline.csv) · [Flux](../../data_output/manuscript/new_export/seasonal_flux.csv) · [Polymer shares](../../data_output/manuscript/new_export/polymer_shares.csv) · [Slopes](../../data_output/manuscript/new_export/slopes_lattice.csv)

**Intake depths.** Excluding containers 22, 38 and 50, the worksheet gives 8–15 cm at the surface and 47–100 cm below it. Testing the label corrections leaves the June mean at 0.168 particles/L when rounded. [Depth labels](../../data_output/manuscript/labguru/depth_labels.csv) · [Sensitivity](../../data_output/manuscript/new_export/label_sensitivity.csv)

## Editor’s conditions

| # | Condition | Status and who is still needed |
|---|---|---|
| 1 | Spectra, polyamide share and label | Open. Hazel needs a new blinded sheet. Win to agree on the screen and polymer label. |
| 2 | Scans and filter labels | Worksheet resolves recorded MBMS_11 and MBMS_16 labels and logs separation stages. Hazel to confirm which scans to combine. |
| 3 | Missing field blanks | June supplies the particle records. Matt identified river-site blanks and the improperly collected Carmel blank. Hazel to confirm the blank set. |
| 4 | DOI archive | Open. Moore Institute supplies spectra and release terms. Scott deposits. |
| 5 | Flux range and second season | Recomputed for both June windows. Carry the scope into the R4 text. |
| 6 | Method record | Worksheet gives KOH, filtration, separation, intake labels and some spike details. Hazel to confirm SOP departures, recovery and batch controls. Matt to confirm field depths and dates. |
| 7 | Excluded samples and collection times | Worksheet logs both March samples. June supports the Salinas zero and files Carmel 120 as subsurface. Matt and Hazel to confirm inclusion, labels and field times. |
| 8 | Interests, roles and funding | Open. All authors. |
| 9 | Polymer-share basis | Recomputed with subsampling weights for both June windows. |
| 10 | Empty table shells | Resolved in R3. Scott to preserve the tables when editing. |
| 11 | Table S10 and other slopes | Resolved in R3 by dropping the reference. |
| 12 | Table 2 totals | Recomputed river values and totals for both windows. The sentence table includes every row. |
| 13 | Title | Open. All authors. |

[Worksheet findings](../../data_output/manuscript/labguru/FINDINGS.md) · [June audit](../../data_output/manuscript/new_export/FINDINGS.md)

## Run the river analysis

From the repository root, set the export and window in the shell that launches the scripts. The unset export selects January with derived limits. After confirmation, setting only `W2W_PARTICLE_EXPORT=june` selects June with the existing 115–480 µm window. Set `W2W_SIZE_WINDOW=derived` to run the provisional June 135–385 µm window.

```powershell
$env:W2W_PARTICLE_EXPORT = 'june'
$env:W2W_SIZE_WINDOW = 'fixed_115_480'  # or 'derived'
```

Start with `river_concentrations.R` and `river_sources.R`. Run `flux_scenarios.R` after the concentration tables and then `blank_correction.R` and `flux_season.R`. Run `censored_concentration.R` after blank correction, `revision3.R` after seasonal flux, and `effect_sizes.R` after river sources. `qaqc_revision.R`, `open_items.R`, `manuscript_psd.R`, `psd_lattice.R`, `psd_extrapolation.R`, `size_detection_limit.R` and the historical `storm_flux.R` can run independently. Launch each with `Rscript R/<script>.R`. June writes to the same relative analysis folders inside `revision4_june/window_115_480/` or `revision4_june/window_derived/` under the manuscript data and figure roots.

## Completed migration work

- **A and B.** Both June windows ran through the river scripts. The fixed-window run agrees with the earlier audit on all requested point estimates. In the temporary January regression, 122 tracked CSVs match byte for byte or within 1e-9 against the working references, including the three optical tables updated below. Another historical CSV, the verification subsample, reproduced all 271 CSV lines in memory. The original blinded sheet and key, the library identity reference and the superseded standalone literature summary are frozen references. The January independent checks reproduced the existing comparisons, including the two interval flags in R1 from resampling individual samples versus dates. The risk pipeline has a separate scope.
- **C.** The active optical analyses merge the two May 6 Carmel rows. The Pajaro February 9 to February 8 correction remains in force. The original workbooks and the dated Matt export audit retain the source rows and the historical baseline.
- **D.** The Pandoc-based review CSV contains 243 groups from the two R3 clean drafts, including the abstract, synopsis, conclusions and both main tables. Flags identify changes in interpretation or method wording. The January optical entries show the numbers printed in R3, with the correction documented below. [Sentence changes](../../data_output/manuscript/revision4_june/sentence_changes.csv)
- **E.** The three river test batches passed 94 tests in 18 files with 739 successful assertions and no failures, skips or test warnings. They cover the January baseline, the June switch, both windows, output isolation, the large-particle merge and scoring the historical verification design without writing templates.
- **F.** Fixed the LabGuru extractor’s console encoding and regenerated the worksheet CSVs. The workbook MD5 is `713750066b9f5594e0439f50bef71182`. See the release inspection below. [Import provenance](../../data_input/lab_raw/PROVENANCE.md)

### June manuscript values

| Metric | 115–480 µm | 135–385 µm |
|---|---:|---:|
| Samples / screened particles in window | 57 / 1,358 | 57 / 959 |
| Mean / median (particles/L) | 0.16842 / 0.075 | 0.11657 / 0.050 |
| First-season range (billion particles past the gauges) | 58.61–124.40 | 41.45–87.87 |
| Second season, constant concentration (billion particles past the gauges) | 32.91 | 22.59 |
| Field MDA (particles/L) / samples below | 0.15906 / 42 of 57 | 0.11439 / 40 of 57 |
| PP / PS / PE / PA (subsampling-weighted %) | 38.34 / 11.92 / 13.97 / 27.28 | 38.56 / 13.00 / 12.77 / 27.49 |
| Pooled differential slope (95% CI) | −2.472 (−3.023 to −2.067) | −2.398 (−3.077 to −1.989) |

The first-season range varies concentration assumptions alone. Contamination, the MDA and recovery have their own sensitivity analyses. The second-season estimates use 188.23 billion L of discharge in both windows. The mean concentration is above the field MDA for both June windows.

### Optical exports changed

| Export | Change |
|---|---|
| `data_output/manuscript/table1.csv` | In both bases and duplicate conventions, Carmel surface has 17 → 20 particles and a 75th percentile of 0.0175 → 0.025 particles/L. Carmel subsurface has 7 → 6 samples, 36 → 33 particles and a 75th percentile of 0.0325 → 0.03875 particles/L. |
| `data_output/manuscript/table1_duplicates.csv` | Adds the Carmel surface merge to both bases. The two source rows contribute 2 and 3 particles to one sample under both grouping conventions. |
| `data_output/manuscript/revision1/qaqc_large_particles.csv` | The two Carmel records become one surface record with 5 particles and 0.025 particles/L. The frequencies of 2, 3 and 5 particles change 9 → 8, 6 → 5 and 8 → 9. River n 56 → 55, mean 4.2143 → 4.2909, SD 4.3930 → 4.4208, positive samples 51 → 50. Total 236 and median 3 are unchanged. |
| `figures/manuscript/main/Fig2_concentration_flow_data.csv` and `Fig2_concentration_flow.png` | The Carmel 500–5000 µm point for 6 May 2024 moves from 0.0125 to 0.025 particles/L and represents one sample instead of two. Arrow endpoints change from 0.020375/0.015125 to 0.032875/0.027625 particles/L. |
| `figures/manuscript/si/FigS_raw_concentration_flow_data.csv` and `FigS_raw_concentration_flow.png` | The same change in the large-particle panel. |

For the QA/QC CSV, river-to-field/lab/pooled blank mean-count ratios are 1.073/1.360/1.337 (previously 1.054/1.336/1.313). The mean after subtraction is 0.291/1.136/1.081 particles per sample (previously 0.214/1.059/1.005), or 0.00145/0.00568/0.00541 particles/L (previously 0.00107/0.00530/0.00502). Flooring corrected sample counts at zero gives means of 1.582/1.997/1.970 (previously 1.536/1.928/1.903). Sample-level Wilcoxon W/p pairs change from 95/0.622, 1843.5/0.210 and 1938.5/0.271 to 94.5/0.648, 1830/0.174 and 1924.5/0.227. River-date W/p pairs change from 56/0.851, 1052/0.107 and 1108/0.136 to 57/0.893, 1067.5/0.080 and 1124.5/0.103.

### Release inspection

The LabGuru workbook and its CSVs contain no Google Drive or Docs URL. The worktree inspection covered modified and untracked files, including Office package XML and relationships. No matching phone numbers, credential tokens, or absolute user paths in code or Markdown were found. The remaining matches are listed by location to avoid copying contact details or local folder names into this plan.

| Location | Finding |
|---|---|
| `README.md`, License | Public data-access contact email |
| `data_input/lab_raw/5,000-500 um beach sample data_10.24.25.xlsx`, `xl/comments1.xml`, C4 | Email in a source workbook comment |
| `data_input/lab_raw/5,000-500 um river sample data_8.18.25.xlsx`, `xl/comments1.xml`, B1, C41 and E41, and `xl/comments2.xml`, B105 | Email references in source workbook comments |
| Beach and seawater optical workbooks and `LabBlanks_10.30.25.xlsx` in `data_input/lab_raw/`, `xl/workbook.xml` | Original absolute Mac user folder stored in workbook metadata |

## Still open

The lab confirms the final export and the scan, blank, sample, recovery and method records. Scott and Win decide the final size window, QC and sample/label changes. The verification design waits for that confirmation. Archive permissions and spectra, DOI deposit, disclosures, title, editor notification, tracked Word edits and the separate risk-report/provenance refresh remain open. No Word files, verification sheets or keys were written by this migration.

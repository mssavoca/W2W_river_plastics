# AGENTS.md — rules for working in this repository

Read this before changing code, figures or manuscript text. README.md describes the science and how to run the pipeline; this file records decisions and conventions that are easy to break.

## Repository map

| What | Where |
|---|---|
| Analysis report (single source of every PSD, rescaling and risk number) | `R/probabilistic_risk_characterization.qmd` (8,000 lines; heavy chunks cached) |
| Dutch (RIVM) benchmark, child of the report | `R/rivm_benchmark.qmd`, logic in `R/rivm_utils.R` |
| Core functions (fits, correction factors, alignment) | `R/mp_risk_utils.R` |
| Manuscript figures shared by report and provenance docs | `R/manuscript_figures.R` |
| Provenance helpers | `R/provenance_utils.R` |
| Manuscript provenance (Savoca et al.) | `docs/provenance/main_text.qmd`, `docs/provenance/SI.qmd` |
| Manuscript figure files to paste into Word | `figures/manuscript/main/`, `figures/manuscript/si/` (+ `MANIFEST.csv`) |
| Numbers exported for the manuscript | `data_output/psd_rescaling_params.json` (report Appendix M), `data_output/rivm_benchmark_*_v1.csv`, `data_output/manuscript_slopes_by_metric_v1.csv`, `data_output/slope_literature_comparison_v1.csv` |
| Word drafts (edited by people, not by code) | `docs/Savoca et al._*.docx` |
| Co-author scripts (Figs 1–5, ANOVA, polymer stats, flux, large particles) | `*_MSS.R` in the repo root (not part of the pipeline) |
| Standalone raw lab data, builder, worksheet extractor and audit | `data_input/lab_raw/` (source), `R/build_particle_files.R`, `tools/labguru/`, `R/matt_update_audit.R` |
| Risk-paper draft (separate manuscript) | `docs/Manuscript.qmd` |
| Tests | `tests/testthat/` |

## River manuscript (Savoca et al.): current decisions (PI, 2026-12-28)

These override anything older in this file for the river manuscript. The risk report still uses its 100–500 µm window.

- **Code:** `R/river_data.R` (shared ingestion, size limits, concentrations; every river script must use it), `R/manuscript_psd.R`, `R/river_concentrations.R`, `R/storm_flux.R`, `R/size_detection_limit.R`, `R/river_sources.R` (particle types among rivers; about 1 minute). Run each with `Rscript` from the repository root (under 30 s each). Exports go to `data_output/manuscript/`, figures to `figures/manuscript/{main,si}/`.
- **Size limits:** the Segur et al. (2026) procedure, 5 µm bins, applied once to the **pooled** river particles gives 115–480 µm. The same limits apply to every river, depth and shape. Particles outside them are dropped before any main-text concentration, polymer share, flux or slope is calculated. Fibers are fitted over 200–480 µm and are descriptive only.
- **Slopes:** truncated power-law MLE (`tpl_mle()`). No C-PSD or two-segment slope is reported.
- **Rescaling to 1–5000 µm:** river-specific slopes, reported as mean and median, plus the range across lower limits of 100–200 µm. The pooled slope is an SI comparison only.
- **Uncertainty:** resample sampling **dates**, never particles. Particles from one date are not independent; the particle-level SE is about a third of the date-level SE.
- **Laboratory 50–500 µm summary:** SI only.
- **Sample IDs:** `fix_sample_id()` recodes `SRR20230303SD` to `SRR20250303SD` (year typo), so 57 samples have particle records.
- **Storm flux** is the sum of four different storm periods, one per river. Never call it a single storm, and do not call the San Lorenzo or Pajaro intermittent.
- **Blanks:** lab-fortified (LFB) samples are spike recoveries, not blanks. Blanks are not subtracted in the headline; the effect is a sensitivity analysis.
- **Word files:** the "SC tracked" copies in `docs/` were built once by script at the PI's request, from the exports above. Further edits are made in Word.

### Revision 1 (decision letter of 2026-12-29; awaiting PI confirmation)

Where these differ from the list above, they apply to the R1 text. Current files: `docs/*_R1_v2_*.docx`. Plan and open items: `docs/Reviews/REVISION_PLAN.md`; changes made for the PI's comments: `docs/Reviews/REVISION_PLAN_SC_COMMENTS.md`.

- **Code:** `R/flux_scenarios.R`, `R/psd_lattice.R`, `R/qaqc_revision.R`, `R/effect_sizes.R`, `R/blank_correction.R`, `R/psd_extrapolation.R` (about 1 minute each or less; run from the repository root). Exports: `data_output/manuscript/revision1/`. `tools/independent_check/` recomputes the main numbers in Python with separate code.
- **1–5000 µm values are an illustration only,** given as a range. Never quote one as a result in the abstract, synopsis or conclusions.
- **Slopes:** interval likelihood on the 25 µm measurement lattice, weighted by the subsampling factor. Rescaling uses slopes partially pooled among rivers.
- **Flux** covers the first high-flow period of 2023–2024 in each river, defined from discharge alone (90th percentile of daily flow). Always give the size range, the constant-concentration assumption, the share of November–May discharge and "past the gauges" with it. Do not write "to the ocean" or "storm-driven".
- **Flux intervals:** log-normal date means with a variance shared by the rivers. The percentile bootstrap covers only 59–63%.
- **Detection limit:** the SWB-MP1-rev1 MDA (mean + 3 + 3.29 SD √(1 + 1/n)) from field blanks, not mean + 3 SD. `qaqc_lod.csv` holds the old limits and is not used. The MDA describes the data; it does not exclude samples.
- **Blanks:** main results are uncorrected (the method does not permit blank correction). Give the field-blank-subtracted value beside the mean concentration and the flux.
- **Extrapolation:** 50–5000 µm is the widest range to estimate; tests on other data support about 50 µm within roughly threefold.
- **Not in the paper without Win Cowger's agreement:** the spectral match cut-off sensitivity (`qaqc_threshold.csv`) and the polyamide library check (`library_identity.csv`).
- **Tracked changes and comments** in the Word files are authored "Scott Coffin".
- **Not used for results:** the laboratory 50–500 µm summary (except the subsampling factor) and the 500–5000 µm counts.
- **Null results** need an effect size, its interval and the smallest detectable difference. Do not write that rivers are "the same".
- **Polymer class** "poly(acrylamide/amid)s" is written "polyamides"; the library spectra are nylon and related polymers.
- **Word files:** `tools/revision_docx/` built the R1 files as new documents; the originals are unchanged. Do not rebuild over R1 files that people have edited.

### Revision 2 (decision on R1, 2026-12-29; awaiting PI confirmation)

Where these differ from Revision 1, they apply. Current files: `docs/*_R2_*.docx`. Status and open items: `docs/Reviews/REVISION_PLAN_R2.md`.

- **Code:** `R/flux_season.R`, `R/censored_concentration.R`, `R/open_items.R`, `R/verification_score.R` (about 1 minute each or less). Exports: `data_output/manuscript/revision2/`. Independent check: `tools/independent_check/check_r2.py`.
- **Flux** covers 1 November 2023 to 31 May 2024 in every river. Give the range over the seven concentration assumptions (140–280 billion) before any single value. Do not use the first high-flow period (39 billion).
- **The rating curve** is a sensitivity case, not an independent estimate.
- **MDA:** wherever the mean concentration is a headline, say that it is below the MDA and that 43 of 57 samples are too.
- **Scans before density separation** are included until the Moore Institute answers; Table S24 gives results without them.
- **Spectra check:** do not show `verification_key.csv` to the analyst before the sheet is filled in.
- **Not in the paper without Win Cowger's agreement** (added to the Revision 1 list): polyamides before and after density separation.

### Revision 3 (decision on R2, 2026-12-30; awaiting PI confirmation)

Where these differ from Revision 2, they apply. Current files: `docs/*_R3_*.docx`. Status and open items: `docs/Reviews/REVISION_PLAN_R3.md`.

- **Code:** `R/revision3.R` (seconds). Exports: `data_output/manuscript/revision3/`. Independent check: `tools/independent_check/check_r3.py`.
- **Flux range (140–280 billion):** always say that it covers assumptions about concentration only, not contamination, the MDA or recovery. Give the second season (57 billion, 188 billion L) with it in the main text.
- **MDA:** say that it rests on nine of at least 22 field blanks. The mean is below 0.40 L⁻¹ but above the 0.28 L⁻¹ that results when summary counts for the other 13 are added.
- **Laboratory summary counts** may be used to test the MDA and the filter labels, never for a main result.
- **Filter labels:** MBMS_11 and MBMS_16 are each assigned to two samples. Keep the labels as recorded until the Moore Institute answers; Table S25 has the alternatives. Do not write that a reading is confirmed.
- **Polymer shares** of all particles are scaled for subsampling (38, 20, 16, 15%). Per-sample means are used only for comparisons with blanks.
- **Tracked tables:** edit tables in place. A table deleted as a tracked change looks like an empty grid.
- **Not in the paper without Win Cowger's agreement** (added to the list): polyamides on the two filters scanned at both stages (`separation_pairs.csv`).

### Revision 4 (PI, 2026-12-31)

- Current Word files: `docs/*_R4_*.docx`. Their particle numbers are still from January; `data_output/manuscript/revision4_june/sentence_changes.csv` lists what changes with June.
- Leave January as the default until the Moore Institute confirms the June export is final. Then set `W2W_PARTICLE_EXPORT=june` for river-manuscript runs. `W2W_SIZE_WINDOW=fixed_115_480` preserves the R3 window (the June default). Use `derived` to evaluate the provisional 135–385 µm window. Both write under `data_output/manuscript/revision4_june/` and `figures/manuscript/revision4_june/` in separate window folders.
- Keep the 57-sample cohort and the filed labels for containers 22, 38, 50 and 120. Wait for confirmation on the final window, sample inclusion, labels and spectra verification. Use all 22 measured field blanks in the June analyses.
- The PI approved including the raw data and the LabGuru worksheet in the repository after removal of the folder hyperlink. Release and hygiene findings are in `docs/Reviews/REVISION_PLAN_R4.md`.

## Manuscript provenance workflow (mandatory)

1. Change the pipeline, then render it: `quarto render R/probabilistic_risk_characterization.qmd` (add `-P budget:quick` while iterating; publication numbers need the default production budget).
2. Render the provenance documents: `quarto render docs/provenance/main_text.qmd` and `quarto render docs/provenance/SI.qmd`.
3. Each provenance document lists its input files with md5 hashes, writes every pipeline-produced figure to `figures/manuscript/{main,si}/`, and compares every number it can recompute with the current Word text. Rows marked **UPDATE** or **REMOVE** are the sentences to change in the docx; paste figures from `figures/manuscript/`.
4. When the docx text is edited, update the `draft =` snapshots in the provenance `.qmd` so the comparison stays meaningful.

Rules:
- **Never hand-type a number into manuscript text, a caption or a figure.** Compute it from a pipeline export. If a number is not exported, add it to the export (report Appendix M or the benchmark CSVs), not to the provenance document.
- **One function per figure.** A manuscript figure is drawn by one function (in `R/manuscript_figures.R` or `R/rivm_utils.R`) called by both the report and the provenance document. Do not copy plotting code.
- **Every figure ships with its data** (`*_data.csv` beside the PNG, or a named CSV in `data_output/`).
- **Do not edit the Word drafts with scripts.** The drafts are edited by people in Word (they change daily). `tools/rivm_docx/` is an archived one-time tracked-change script for the 2026-10 drafts; it matches old sentences and cannot be rerun on current drafts.
- Items produced outside the pipeline (Figs 1–5, ANOVA, polymer statistics, flux, 500–5000 µm counts) are listed in the provenance documents with their producing script. Move them into code that writes to `data_output/` before treating them as reproducible.

## Scientific decisions (do not reverse without the PI)

- **Slope convention: report only the differential slope a** (dN/dL ∝ L^a). The cumulative value a′ = a + 1 (`a_cpsd`, `a_cum`) is an internal C-PSD quantity: never plot it, label an axis with it, or quote it in manuscript text. Mixing them caused real confusion (fragment slope given as −1.999 and −3.00 in one paragraph; an SI figure offset by +1 from the main text). JSON fields `a_cum*` exist only for back-compatibility.
- **Headline slope estimator:** doubly truncated power-law maximum likelihood on individual particle lengths in a fixed window set from detection (`tpl_mle()`, `as_headline_fit()`): 100–500 µm for all shapes and fragments, 200–500 µm for fibers. C-PSD (Segur et al. 2026) is a comparison/sensitivity only.
- **Two-segment (piecewise) PSD is never headline, default or used for extrapolation.** There is no literature precedent or physical justification for extrapolating a breakpoint fitted inside 100–500 µm down to 1 µm. The two-segment fit may be shown only as an in-window model-form diagnostic (breakpoint, segment slopes, ΔAIC). The report's Section 13.3 exploratory CF/RQ comparison is labelled `TWO_SEGMENT_LABEL` and must not be quoted as a result or a bound; no two-segment CF or concentration is exported to `psd_rescaling_params.json` (`two_segment_diagnostic` holds the diagnostic only).
- **Exposure-hazard alignment** (see README): every RQ pairs an exposure with a hazard derived from the same slopes and particle parameters; river-specific hazards by default.
- **Fiber fit window is 200–500 µm** (`fiber_length_window`, decided 2026-10-21). With 25 µm pixels, short fibers are under-detected and under-classified (aspect ratio ≥ 3 needs ≥ 3 pixels of length per pixel of width), so fiber abundance is flat over 100–200 µm and a 100 µm floor gives a detection artifact (a ≈ −0.95 vs −1.99 on 200–500 µm; `fiber_window_sensitivity()`). Fiber-only fits (length, area, volume; all matrices) use `length_window_for("fiber")`. All-shapes and fragment fits keep 100–500 µm, and the all-shapes area/volume windows are anchored to that window (`area_window_from_length()` with a per-shape list; `volume_lod_bounds(..., all_length_window =)`), so headline exposure and hazard do not depend on the fiber floor. Fiber slopes are not used for rescaling or alignment.
- **µFTIR objective:** 4× objective, 25 µm pixel; reliable detection from 100 µm; do not apply the Wang et al. (2026) ×33 factor on top of the power-law correction (double counting).

## Naming and labelling conventions

- **Size ranges, not codes.** `W1` (1–5000 µm) and `W2` (50–500 µm) survive only as internal data keys (the `window` column and keys such as `dutch_Meuse_published_W2`). Never show them to a reader: write "rescaled to 50–500 µm" / "extrapolated to 1–5000 µm". Use `rivm_windows()$window_label` for labels.
- **µFTIR, not FTIR.** All FTIR data in the comparisons (this study; Mintenig et al. 2020, 2025) are FPA µFTIR imaging. RIVM's input files say "FTIR"; the raw value is kept for joins, and `rivm_technique_label()`, `rivm_display_group()` and `rivm_display_facet()` relabel for display.
- Uncertainty bars are 95% intervals (±1.96 SE) unless a source reports only an SD, which is then labelled "±1 SD". Say which in the caption.
- Power-law fits are shown on the differential (bin-normalised dN/dL) scale, where they are straight lines; dotted verticals mark the fit window; points outside the window are faded. Cumulative-count plots of a truncated fit are curved and confuse readers.

## Technical lessons

- **Caching (two keys).** The report caches its slow chunks with knitr. Fit chunks use `fit_cache_key` (data hashes, QC rule, estimator, windows, fitting code); a PSSDplusplus update does not refit. Hazard, exposure and risk chunks use `risk_cache_key()`, evaluated when the chunk runs: it fingerprints the fitted slopes in memory at that point (fiber-only fits excluded, since nothing downstream uses them), the input data, the global exposure settings, the installed PSSDplusplus files (so a local rebuild without a version bump still invalidates) and every function in `R/mp_risk_utils.R` (comments ignored). A chunk that fits internally and runs hazards uses both. **Every new cached chunk must use one of these keys** (`cache.extra = list(n_boot, risk_cache_key())` or `cache.extra = fit_cache_key`); add any new global setting it reads to `risk_cache_key()`. The uncached RQ chunks (`draw_rq_aligned()`, `mc2d_risk()`) rerun on every render, which takes minutes. Never delete `R/probabilistic_risk_characterization_cache/` casually (about 1.5 GB; a cold production render takes hours).
- `rivm_benchmark.qmd` can render standalone; it lazy-loads fits from the report's cache (`rivm_bootstrap_pipeline_objects()`).
- Parse-check edits without rendering: `knitr::purl()` the qmd and `parse()` the result.
- `R/rivm_utils.R` and the report use CRLF on Windows; Python edits that round-trip through text mode convert to LF (git normalises it, but keep it in mind for diffs).
- `StatsForPaper_MSS.R` "Stats for Fig. 6" hard-codes a legacy C-PSD slope (−2.92) and is superseded by the pipeline; do not use its numbers.
- The Part_dets summary contains a duplicated sample id (`SRR20240205SS_2` → `SRR20240205SS`); recode before summing per sample (57 samples, 3,777 particles).
- **One concentration basis.** The data owner's per-sample summary counts match QC-passed particle records only above about 100 µm in length (all records 1.9× the summary; ≥ 100 µm about 1.0×), so the summary is effectively a ≥ 100 µm concentration, not a 50–500 µm one. Every extrapolated concentration of ours (headline and Dutch benchmark) rescales the QC-passed concentration in the 100–500 µm window (`monitoring$C_measured_pL`) from that window. Never rescale the summary concentration from 50 µm (it understates 1–5000 µm values by about 2.6×). Geometry-identical particle records are distinct particles (pixel quantization), not duplicates.

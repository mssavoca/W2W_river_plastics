# W2W River Plastics — Probabilistic Microplastics Risk Characterization

End-to-end, fully probabilistic environmental risk assessment (ERA) workflow for microplastics in freshwater surface water and beach sediment. Developed as part of the California Watershed to Whales (W2W) project at [OEHHA](https://oehha.ca.gov/).

---

## Overview

This repository implements a five-step probabilistic workflow:

1. **Power-law slope estimation** — estimate each matrix's particle-size slope by maximum likelihood on the individual particle lengths, using a power law truncated to a fixed 100–500 µm window (`tpl_mle()`, `as_headline_fit()`). The window runs from the reliable µFTIR detection limit to the 500 µm size-fraction boundary, above which three rivers have too few large particles. The cumulative-PSD (C-PSD) fit of Segur et al. (2026), with its two-step LOD algorithm (Python, called via `reticulate`), is kept for literature/MPsizeBase comparison and as a full exposure-and-risk sensitivity. Report Section 13.7 explains the choice with a literature review, per-river estimator table, simulation and figures (`setup`: `slope_estimator`, `headline_length_window`).
2. **Concentration rescaling** — use the fitted power-law slope (α) to rescale monitoring concentrations from a sampled size range to a target range, propagating slope uncertainty via Monte Carlo ([Coffin et al. 2022](https://doi.org/10.1016/j.scitotenv.2022.155859)).
3. **Environmental Exposure Distribution (EED)** — nonparametric bootstrap of corrected site-level concentrations.
4. **Hazard threshold distribution** — probabilistic species sensitivity distributions (pSSD++) via the [PSSDplusplus R package](https://github.com/ScottCoffin/ToMEx2.0_EcoToxRisk/tree/main/package) using the [ToMEx 2.0 toxicity database](https://github.com/ScottCoffin/ToMEx2.0_EcoToxRisk).
5. **Risk characterization** — 1D and 2D Monte Carlo pairing of exposure and hazard, expressed as Risk Quotient (RQ = Exposure/Hazard) and exceedance probability P(RQ > 1).

All reusable computational functions are documented with roxygen2-style headers for eventual integration into PSSDplusplus.

---

## Mandatory rule: exposure-hazard alignment

**Hazard thresholds must ALWAYS be aligned with the identical power-law slopes and environment-specific particle parameters as the concentrations they are compared with.** This applies to every risk quotient in this repository: headline results, per-river results and every sensitivity analysis.

- **One particle population per comparison.** The length-slope draws that rescale an exposure concentration are the same draws that set `alpha.<env>` / `alpha.<env>.sd` in that hazard's pSSD++ parameter matrix. The surface-area (`a.sa`) and volume/mass (`a.v`, `a.m`) slopes and the width:length ratio (`R.ave`, `H_W_ratio`) come from the same particles. The particle-size window (`x1M_set`/`x2D_set`) matches the exposure target window.
- **River water uses river-specific slopes by default** (`slope_application = "river"`). Each river therefore has its own aligned hazard (`haz_by_river`, Section 7.5), and each river's exposure is divided only by its own river's HCx. Rivers are weighted equally in the pooled headline RQ.
- **Pooled-slope exposures use only the pooled-slope hazard** (`haz_pooled`). Sensitivities that change the slope or its uncertainty (structural-SD grid, depth strata) re-derive the hazard with the changed slopes.
- **Enforced in code.** `aligned_freshwater_hazard()` builds the hazard from the exposure's own fits and tags it with a `psd_key`. `draw_rq_aligned()` refuses to pair an exposure and a hazard with different keys. `mc2d_risk()` refuses group-specific CFs without group-aligned hazards (`haz_by_group`).
- **Documented exceptions** (labelled as such where they occur):
  - The lognormal/MLE exposure comparator, and the exploratory two-segment comparison (Section 13.3; never used for headline values or extrapolation, see AGENTS.md), are paired with the single-slope hazard, because PSSDplusplus cannot represent a two-segment or lognormal PSD.
  - The `spec1b-legacy-*` runs deliberately reproduce historical convention errors for before/after comparison.

Any new analysis that pairs an exposure with a hazard must follow this rule, or be listed here as an exception with its justification.

## Canonical monitoring data

`data_input/Part_dets_summ_final.rds` is the data owner's final QC'd per-sample summary. It reproduces manuscript Table 1 exactly (57 river samples, 3,777 particles), and the pipeline asserts this. `monitoring` is collapsed to one row per sample (the sum over polymer classes). Before rescaling, `lod_scope_monitoring_concentrations()` uses the QC-passing particle-level data to calculate each sample's fraction inside the applicable C-PSD fit window, applies that fraction to the reported concentration, and sets the correction-factor denominator to the same window. The canonical river manifest preserves the reported 50–500 µm data and is written to `data_output/sample_manifest_river_v1.csv`. The earlier `Part_dets_summ.rds` is kept only to list the samples excluded from the canonical set. Render budget: `quarto render R/probabilistic_risk_characterization.qmd -P budget:quick` for fast iteration (n_boot = 100); the default `production` budget uses n_boot = 1000.

## Raw lab data

The repository is standalone for the W2W lab data. The raw µFTIR export and optical workbooks are in [data_input/lab_raw](data_input/lab_raw/PROVENANCE.md), with checksums, sample ID rules and known issues. The current pipeline and R3 manuscript use the older `data_input/Part_dets_comb.rds` export.

From the repository root, `Rscript R/build_particle_files.R` compares the June rebuild with the stored files, reports the exact expected differences documented in `data_input/lab_raw/PROVENANCE.md`, and fails for any other difference. With `--write`, the builder puts the rebuilt files in `data_output/manuscript/matt_update/`. Run `Rscript R/matt_update_audit.R` to reproduce the comparison with the older export. The LabGuru worksheet extractor is in `tools/labguru/`.

## Manuscript provenance

Every number, table and figure in the Savoca et al. main text and SI is traced by `docs/provenance/main_text.qmd` and `docs/provenance/SI.qmd`. After rendering the analysis report, render these two documents: they regenerate the pipeline figures into `figures/manuscript/{main,si}/` (with the data behind each figure and a `MANIFEST.csv`) and flag every sentence in the Word drafts whose number no longer matches the pipeline. Conventions and standing decisions (differential slopes only, no two-segment extrapolation, size ranges instead of W1/W2, µFTIR labels) are in `AGENTS.md`.

---

## Repository Structure

```
W2W_river_plastics/
├── R/
│   ├── probabilistic_risk_characterization.Rmd   # Main analysis document (renders to HTML)
│   ├── probabilistic_risk_characterization_example.Rmd  # Minimal template for new datasets
│   ├── mp_risk_utils.R         # Reusable functions: C-PSD fitting, correction factor, EED, RQ
│   ├── cpsd_plotting.R         # Plotting functions: plot_cpsd_multi(), MP_PALETTE
│   ├── segur_psd_adapter.py    # Python wrapper for Segur 2026 LOD detection algorithm
│   ├── Util.R                  # Legacy project utilities (river flow, large MP data)
│   ├── FirstDraftFigs.R        # Exploratory figures (drafts)
│   ├── FirstDraftTables.R      # Exploratory tables (drafts)
│   └── SuppInfoDraft.R         # Supplementary information drafts
├── data_input/
│   ├── Part_dets_comb.rds      # Individual particle measurements (µFTIR, river water + sediment)
│   ├── Part_dets_summ.rds      # Site-level summary concentrations (particles/L)
│   └── Opt_micro_all_cut.rds   # Large MP (optical) monitoring data
├── data_output/
│   ├── Part_dets_cleaned.csv   # Cleaned particle data exported by Rmd
│   └── Part_dets_comb_summary.csv
├── figures/                    # Saved plot outputs (PNG, 300 dpi)
├── assets/                     # Reference PDFs and supporting literature
└── README.md
```

---

## Prerequisites

### R packages

```r
install.packages(c(
  "tidyverse", "truncnorm", "fitdistrplus", "ggpubr",
  "sensitivity", "rmarkdown", "reticulate", "knitr"
))

# PSSDplusplus (GitHub). Version 0.3.6 or later is required: 0.3.5 fixed the size bounds and 0.3.6 the
# missing-mouth-size default (ToMEx2.0_EcoToxRisk#6). Earlier versions ignore the
# x1D_set/x2D_set size bounds in MC_sim_align_parallel() (ToMEx2.0_EcoToxRisk#5), which the
# floor sensitivity, the M2 decomposition and the upper-size sensitivity depend on.
# If install_github() fails to download the tarball, sparse-clone the repo and run
# R CMD INSTALL on its package/ folder.
devtools::install_github(
  "ScottCoffin/ToMEx2.0_EcoToxRisk",
  subdir = "package",
  upgrade = "never",
  build_vignettes = FALSE
)
```

### Python

Python 3.8+ with `numpy` and `scipy` is required for the Segur 2026 C-PSD algorithm:

```bash
pip install numpy scipy
```

The R package `reticulate` will use whichever Python is on your PATH (`Sys.which("python")`).

---

## Running the Analysis

Open R in the **project root** directory (or use RStudio with the project file), then:

```r
rmarkdown::render("R/probabilistic_risk_characterization.Rmd", output_dir = "R")
```

The Rmd sets `knitr::opts_knit$set(root.dir = normalizePath(".."))` so all data paths resolve from the project root regardless of where R is launched.

Monte Carlo parameters are controlled by two variables at the top of the setup chunk:

```r
n_boot <- 100    # bootstrap replicates (increase to ≥ 1000 for publication)
n_mc   <- 20000  # alpha draws for correction factor propagation
```

---

## Adapting to a New Dataset

The minimal template is `R/probabilistic_risk_characterization_example.Rmd`. To apply this workflow to a new dataset:

### 1. Prepare input data

Two RDS files are required:

**`Part_dets_comb.rds`** — individual particle table, one row per particle:

| Column | Type | Description |
|---|---|---|
| `max_length_um` | numeric | Longest particle dimension (µm) |
| `min_length_um` | numeric | Shortest measured dimension (µm) |
| `aspect_ratio` | numeric | L/W; ≥ 3 → fiber, < 3 → fragment |
| `area_um2` | numeric | Projected area (µm²) |
| `material_class` | character | "plastic", "mineral", "organic matter", etc. |
| `sample_type` | character | "river water", "beach sand", etc. |
| `sample_location` | character | Site/location name |
| `bad_spectra` | logical | TRUE = POOR spectrum (max_cor_val <= 0.66); QC keeps FALSE via `spectra_qc_pass()` |
| `Client_ID_MSSupdate` | character | Sample ID containing 8-digit date (YYYYMMDD) |

**`Part_dets_summ.rds`** — site-level concentration table, one row per sample:

| Column | Type | Description |
|---|---|---|
| `extrap_conc_PPL` | numeric | Measured MP concentration (particles/L) |
| `sample_type` | character | "river water", "beach sand", etc. |
| `material_simple` | character | "plastic", "non-plastic" |
| `sample_or_blank` | character | "sample" or "blank" |
| `Client_ID_MSSupdate` | character | Sample ID (same format as above) |

### 2. Adjust size range parameters

In the `rescaling-cf` chunk, update the size range to match your dataset:

```r
L_meas_min <- 50   # Lower detection limit of your instrument (µm)
L_meas_max <- 500  # Upper size range of measured particles (µm)
L_tar_min  <- 1    # Target lower bound for risk assessment (µm)
L_tar_max  <- 5000 # Target upper bound for risk assessment (µm)
```

### 3. Update the monitoring concentration column

In section 5.1, change `C_measured_ppL = extrap_conc_PPL` to match your concentration column name.

### 4. Customize PSSDplusplus parameters

In section 7, update `param_values` to use your fitted α and SE:

```r
param_values <- PSSDplusplus::param_default_values |>
  dplyr::mutate(
    freshwater.alpha.mean = cpsd_fit_all$a_cpsd,
    freshwater.alpha.sd   = cpsd_fit_all$se_a_cpsd
  )
```

---

## Key Functions (in `R/mp_risk_utils.R`)

All functions carry roxygen2-style documentation for future integration into PSSDplusplus.

| Function | Purpose |
|---|---|
| `fit_cpsd_segur_r(x_um, bin_um, fit_range_um)` | Bin particles, call Python LOD algorithm, return C-PSD power-law fit |
| `tpl_mle(x, lo, hi)` | Maximum-likelihood slope of a power law truncated to [lo, hi), with SE from the observed information |
| `as_headline_fit(fit, x, window)` | Replace a C-PSD fit's slope and window with the fixed-window MLE (C-PSD values kept in `$cpsd`) |
| `fit_curve_logN(fit, L)` | Fitted N(≥L) curve and 95% band for plotting either estimator |
| `volume_particle(shape, length_um, width_um, height_um)` | Vectorized particle volume (fragment = ellipsoid, fiber = cylinder) |
| `bootstrap_aspect_ratio(aspect_ratio_vec, n_boot)` | Bootstrap median 1/AR for width estimation |
| `alpha_dist(mu, sd, n, lower, upper)` | Truncated normal draws of power-law slope |
| `correction_factor(a, L_meas_min, L_meas_max, L_tar_min, L_tar_max)` | Power-law rescaling correction factor |
| `bootstrap_eed(x, n_boot, probs)` | Nonparametric EED percentiles with bootstrap uncertainty |
| `ecdf_bands(x, grid, n_boot, probs)` | Bootstrap ECDF confidence bands |
| `draw_rq_mc1d(haz_df, exposure_draws, n_risk)` | 1D Monte Carlo risk quotient |
| `summarize_rq(risk_draws)` | P(RQ > 1), RQ_p50, RQ_p95, RQ_p99 per ERM × HCx |
| `mc2d_risk(monitoring_df, combined_cf, haz_df, ...)` | 2D Monte Carlo (outer = uncertainty, inner = variability) |
| `param_bounds(param_values, k)` | Extract ±k·SD bounds from PSSDplusplus param_values |

---

## Key Outputs

The rendered HTML report includes:

- Log-log C-PSD plots for all shape classes (fragment, fiber, all) for both length, surface area, and volume
- Location-stratified power-law slope comparison table
- Correction factor distribution (median, 90% CI)
- EED bootstrap distributions (q50, q95)
- 1D and 2D Monte Carlo RQ distributions by ERM × HCx
- Morris sensitivity analysis ranking parameter influence on RQ
- Key findings summary table (Section 12)
- Dynamic inline R text throughout — all reported numbers update automatically when data changes

Saved figures (PNG, 300 dpi) are written to `figures/`.

---

## References

- Segur A, et al. (2026). Using the power law size distribution to extrapolate and compare microplastic number and mass concentrations across studies. *Microplastics and Nanoplastics*. [doi:10.1186/s43591-026-00205-5](https://doi.org/10.1186/s43591-026-00205-5)
- Coffin S, et al. (2022). Risk-based management framework for microplastics in aquatic ecosystems. *Science of the Total Environment*. [doi:10.1016/j.scitotenv.2022.155859](https://doi.org/10.1016/j.scitotenv.2022.155859)
- Kooi M, Koelmans AA (2019). Simplifying microplastic via continuous probability distributions for size, shape, and density. *Environmental Science & Technology Letters*. [doi:10.1021/acs.estlett.9b00379](https://doi.org/10.1021/acs.estlett.9b00379)
- Zhao B, et al. (2026). Physically-based mesh selectivity correction model for standardized microplastic abundance estimates in aquatic environment. *Water Research* 299: 125833. [doi:10.1016/j.watres.2026.125833](https://doi.org/10.1016/j.watres.2026.125833)
- Wang S, et al. (2026). Implications of method- and instrument-based size detection limits in µFTIR-based microplastic analysis. *Talanta* 296: 128417. [doi:10.1016/j.talanta.2025.128417](https://doi.org/10.1016/j.talanta.2025.128417)
- Chen H, et al. (2026). An accurate size-probability distribution method for converting microplastic counts to mass. *Environmental Science & Technology* 60: 1263–1274. [doi:10.1021/acs.est.5c12243](https://doi.org/10.1021/acs.est.5c12243)

---

## License

Code: MIT. Data: California OEHHA — contact scott.l.coffin@gmail.com for access inquiries.

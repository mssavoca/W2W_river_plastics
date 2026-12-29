# Shared river-water data for the Savoca et al. manuscript: one ingestion rule,
# one set of size limits, one concentration calculation. Every manuscript script
# must use these functions so that slopes, concentrations and rescaling always
# refer to the same particles.

suppressPackageStartupMessages({library(dplyr); library(stringr)})
if (!exists("tpl_mle")) source("R/mp_risk_utils.R")

RIVERS <- c("San Lorenzo", "Pajaro", "Salinas", "Carmel")
SEGUR_BIN_UM <- 5          # bin width for the size-limit algorithm (pipeline setting)
FIBER_FLOOR_UM <- 200      # short fibers are under-classified with 25 um pixels (AGENTS.md)
SAMPLE_VOLUME_L <- 200

# SRR20230303SD is a year typo in the particle records: sampling began in December
# 2023, the scan (MBMS_07A_110) is in the batch of February-March 2025 samples, and
# the laboratory summary lists the same sample as SRR20250303SD.
fix_sample_id <- function(x) {
  dplyr::recode(x, "CR020250611S" = "CR020250611SS", "SRR20240205SS_2" = "SRR20240205SS",
                "SRR20230303SD" = "SRR20250303SD")
}

add_sample_info <- function(d) {
  d |> mutate(
    date = as.Date(str_extract(id, "\\d{8}"), "%Y%m%d"),
    season = if_else(date < as.Date("2024-08-01"), "Season 1", "Season 2"),
    river = factor(river, RIVERS),
    depth = if_else(depth == "depth", "subsurface", as.character(depth)))
}

# One row per sample: the laboratory's 50-500 um summary (raw data; SI only) and
# the aliquot factor that scales counted particles to the whole sample.
read_river_samples <- function(path = "data_input/Part_dets_summ_final.rds") {
  readRDS(path) |>
    mutate(id = fix_sample_id(Client_ID_MSSupdate)) |>
    filter(sample_type == "river water", sample_or_blank == "sample",
           material_simple == "plastic", !str_detect(id, "Blank")) |>
    group_by(id, river = sample_location, depth = sample_depth_general) |>
    summarise(count_raw = sum(count), extrap_raw = sum(extrap_count),
              conc_raw_L = sum(extrap_conc_PPL), .groups = "drop") |>
    mutate(aliquot_factor = extrap_raw / count_raw) |>
    add_sample_info()
}

# One row per QC-passed plastic particle in those samples (all lengths).
read_river_particles <- function(samples = read_river_samples(),
                                 path = "data_input/Part_dets_comb.rds") {
  p <- readRDS(path) |> filter(!material_class %in% c("mineral", "organic matter"))
  p <- p[spectra_qc_pass(p), ]
  assert_spectra_qc(p)
  p |>
    mutate(id = fix_sample_id(sub("_[0-9]+$", "", Client_ID_MSSupdate))) |>
    filter(sample_type == "river water", id %in% samples$id) |>
    mutate(length_um = max_length_um, width_um = min_length_um,
           shape = if_else(aspect_ratio >= 3, "fiber", "fragment"),
           pre_ds = str_detect(sample_id, "PreDS")) |>      # scanned before density separation
    select(id, length_um, width_um, area_um2, aspect_ratio, shape, polymer = material_class, pre_ds) |>
    left_join(select(samples, id, river, depth, date, season, aliquot_factor), by = "id")
}

# Lower and upper size limits (um): Segur et al. (2026) algorithm on the pooled
# river-water particles. Applied unchanged to every river, shape and depth.
size_limits <- function(particles, bin_um = SEGUR_BIN_UM) {
  # Bins at or above 5000 um cannot enter the window, as in the published algorithm.
  f <- fit_cpsd_segur_r(particles$length_um, bin_um = bin_um, fit_range_um = c(NA_real_, 5000))
  c(lo = f$lower_lod_um, hi = f$upper_lod_um)
}

in_limits <- function(length_um, lim) length_um >= lim[["lo"]] & length_um < lim[["hi"]]

# Concentration (particles per L) per sample from particles inside the limits.
# Samples with records but none inside the limits get zero; samples with no
# particle records at all are dropped, because their concentration is unknown.
sample_concentrations <- function(particles, samples, lim) {
  n <- particles |> group_by(id) |> summarise(n_window = sum(in_limits(length_um, lim)), .groups = "drop")
  samples |> inner_join(n, by = "id") |>
    mutate(conc_L = n_window * aliquot_factor / SAMPLE_VOLUME_L)
}

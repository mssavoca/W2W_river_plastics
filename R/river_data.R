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
RIVER_FIXED_WINDOW <- c(lo = 115, hi = 480)
RIVER_PARTICLE_FILES <- c(january = "data_input/Part_dets_comb.rds",
                          june = "data_input/Part_dets_final.rds")

# Set W2W_PARTICLE_EXPORT to june only after the lab confirms the file is final.
# W2W_SIZE_WINDOW selects derived or fixed_115_480. June defaults to the
# existing manuscript window pending a decision on the new detection limits.
river_setting <- function(name, default, choices) {
  value <- Sys.getenv(name, unset = default)
  if (!value %in% choices) stop(sprintf("%s must be %s.", name, paste(choices, collapse = " or ")), call. = FALSE)
  value
}

river_particle_export <- function() {
  river_setting("W2W_PARTICLE_EXPORT", "january", names(RIVER_PARTICLE_FILES))
}

river_size_window <- function() {
  default <- if (river_particle_export() == "june") "fixed_115_480" else "derived"
  river_setting("W2W_SIZE_WINDOW", default, c("derived", "fixed_115_480"))
}

river_particle_path <- function() RIVER_PARTICLE_FILES[[river_particle_export()]]

river_output_path <- function(..., kind = c("data", "figures")) {
  kind <- match.arg(kind)
  folder <- if (kind == "data") "data_output" else "figures"
  path <- file.path(folder, "manuscript")
  if (river_particle_export() == "june") {
    window <- if (river_size_window() == "derived") "window_derived" else "window_115_480"
    path <- file.path(path, "revision4_june", window)
  } else {
    # Temporary parent for regression runs. June always uses its own tree.
    scratch <- getOption("w2w.january_output_root")
    if (!is.null(scratch)) path <- file.path(scratch, path)
  }
  file.path(path, ...)
}

river_figure_path <- function(...) river_output_path(..., kind = "figures")

# Functions with explicit output arguments must also respect the June boundary.
river_check_output <- function(path, kind = "data") {
  if (river_particle_export() == "june") {
    root <- as.character(fs::path_abs(river_output_path(kind = kind)))
    target <- as.character(fs::path_abs(path))
    if (!all(target == root | startsWith(target, paste0(root, "/")))) {
      stop("June outputs must be inside ", root, call. = FALSE)
    }
  }
  invisible(path)
}

june_water_blank_ids <- c("SLR20240122_WaterBlank", "SRR20240205_WaterBlank",
                          "PRU20241204_WaterBlank")

# Only the approved rules recorded in lab_raw/{sample_id_corrections,known_issues}.csv.
# Keep client IDs verbatim for audit tables. fix_sample_id() and split-suffix
# normalization handle the year typo and split samples when grouping river data.
read_river_records <- function(path = river_particle_path(), export = river_particle_export()) {
  rows <- readRDS(path)
  if (export == "june") {
    rows <- rows |> mutate(
      Client_ID_MSSupdate = recode(Client_ID_MSSupdate,
        "CR20240904_AirBlank" = "CRR20240904_AirBlank", "SR20240904_AirBlank" = "SRR20240904_AirBlank",
        "SR20240904_WaterBlank" = "SRR20240904_WaterBlank", "SL20240903_AirBlank" = "SLR20240903_AirBlank"),
      sample_type = if_else(Client_ID_MSSupdate %in% june_water_blank_ids, "field blank", sample_type),
      sample_or_blank = if_else(Client_ID_MSSupdate %in% june_water_blank_ids, "blank", sample_or_blank))
  }
  rows
}

river_analysis_limits <- function(particles) {
  if (river_size_window() == "fixed_115_480") RIVER_FIXED_WINDOW else size_limits(particles)
}

river_r3_settings <- function() river_particle_export() == "january" && river_size_window() == "derived"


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
  read_river_records(path) |>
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
                                 path = river_particle_path()) {
  p <- read_river_records(path) |> filter(!material_class %in% c("mineral", "organic matter"))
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

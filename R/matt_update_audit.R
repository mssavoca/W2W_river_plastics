# Run from the repository root with Rscript R/matt_update_audit.R.
# This audit reads local inputs and writes only its own output directory.
out <- "data_output/manuscript/matt_update"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
save_csv <- function(x, name) readr::write_csv(x, file.path(out, paste0(name, ".csv")), na = "")
compact <- function(x) paste(sort(unique(x), na.last = TRUE), collapse = " | ")
lim <- c(lo = 115, hi = 480)
old_path <- "data_input/Part_dets_comb.rds"
new_path <- "data_input/Part_dets_final.rds"
summary_final_path <- "data_input/Part_dets_summ_final.rds"
summary_path <- "data_input/Part_dets_summ.rds"

if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  stopifnot(nzchar(Sys.setlocale("LC_CTYPE", ".UTF-8")))
}
# Keep sorted IDs and bins in the original audit order across system locales.
stopifnot(identical(Sys.setlocale("LC_COLLATE", "C"), "C"))
source("R/build_particle_files.R", encoding = "UTF-8")
suppressPackageStartupMessages(source("R/revision3.R", encoding = "UTF-8"))
suppressPackageStartupMessages(library(dplyr))
river_id <- function(x) fix_sample_id(sub("_[0-9]+$", "", x))
stage <- function(x) coalesce(str_extract(x, "PreDS|Pst[0-9]*DS"), "unmarked")
blank_id <- function(x) recode(x,
  "CR20240904_AirBlank" = "CRR20240904_AirBlank",
  "SR20240904_AirBlank" = "SRR20240904_AirBlank",
  "SR20240904_WaterBlank" = "SRR20240904_WaterBlank",
  "SL20240903_AirBlank" = "SLR20240903_AirBlank")
matt_blanks <- blank_id(c("CRR20240124_WaterBlank", "CRR20240904_AirBlank", "SR20240904_AirBlank",
  "SRR20240205_WaterBlank", "SRR20250403_blank", "SLR20240122SS_AirBlank",
  "SLR20240122_WaterBlank", "SLR20240903_AirBlank"))
excluded_blank <- "CRR20231207_WaterBlank"
blank_list <- readr::read_csv("data_output/manuscript/revision3/blank_list.csv", show_col_types = FALSE) |>
  mutate(id = blank_id(Client_ID_MSSupdate))
old <- readRDS(old_path)
old_summary <- readRDS(summary_final_path)
legacy_summary <- readRDS(summary_path)
old_samples <- read_river_samples()
gauges <- read_flux_gauges("data_input/usgs")
hours <- lapply(gauges, function(g) g$hourly[[1L]])
volume <- flux_volume(hours)
historical <- readr::read_csv("data_output/manuscript/revision2/flux_season.csv", show_col_types = FALSE) |>
  filter(family == "concentration", river == "Total")

blank_counts <- function(data) {
  open_items_raw(data, lim) |>
    mutate(id = blank_id(Client_ID_MSSupdate)) |>
    filter(sample_type == "field blank" | id %in% c(blank_list$id, matt_blanks, excluded_blank)) |>
    summarise(rows = n(), scan = compact(sample_id), recorded_types = compact(sample_type),
      plastic_all = sum(plastic), plastic_window = sum(plastic & in_window),
      confident_all = sum(plastic & acc_analy_conf %in% "confident"),
      confident_window = sum(plastic & in_window & acc_analy_conf %in% "confident"),
      qc_all = sum(plastic & qc), qc_window = sum(plastic & qc & in_window), .by = id)
}

particle_modes <- c("pipeline_QC", "keep_flagged_confident_only", "Matt_no_spectral_screen")
mode_select <- function(data, mode) {
  if (mode == particle_modes[1]) return(spectra_qc_pass(data))
  if (mode == particle_modes[2]) return(data$acc_analy_conf %in% "confident")
  rep(TRUE, nrow(data))
}
audit_particles <- function(data, samples, mode) {
  data |>
    filter(sample_type == "river water", !material_class %in% c("mineral", "organic matter"),
           mode_select(pick(everything()), mode)) |>
    mutate(id = river_id(Client_ID_MSSupdate), length_um = max_length_um,
           pre_ds = str_detect(sample_id, "PreDS")) |>
    inner_join(select(samples, id, aliquot_factor), by = "id", relationship = "many-to-one")
}
flux_points <- function(conc, post) {
  split_wet <- function(data) {
    keep <- filter(data, season == "Season 1", between(date, FLUX_START[1], FLUX_END[1]))
    split(keep, factor(keep$river, names(gauges)))
  }
  cn <- split_wet(conc)
  pds <- split_wet(post)
  center <- function(x) flux_centers(x) * volume
  periods <- flux_periods(gauges, conc)
  dates <- flux_cq_data(conc, gauges, periods)
  predict_curve <- function(supply) {
    dat <- if (supply) filter(dates, season == "Season 1") else dates
    predictor <- if (supply) "cumulative_q" else "log_q"
    fit <- flux_curve(dat, predictor, 1L)
    # Apply the pipeline's nonpositive-slope boundary to the point fit only.
    # This audit does not use the bootstrap coefficients or intervals.
    if (supply && fit$beta["x", 1] > 0) {
      model <- model.frame(fit$fit)
      observed <- model.response(model)
      means <- tapply(observed, model$river, mean)
      fit$beta[, 1] <- c(means[names(gauges)], 0)
      fit$smear[1] <- mean(10^(observed - means[as.character(model$river)]))
    }
    vapply(names(hours), function(river) {
      h <- hours[[river]]
      x <- if (supply) h$cumulative_q else
        flux_log_q(pmin(h$flow_m3s / FLUX_AREA_MI2[[river]], max(fit$q_by_river[[river]])), dat$q_offset[1])
      sum(flux_curve_event(fit, river, x, h)$hourly)
    }, numeric(1))
  }
  interp <- flux_season_interpolated(cn, hours,
    matrix(flux_centers(cn), 1, dimnames = list(NULL, names(gauges))))$particles
  values <- rbind(center(cn), center(flux_without_carmel_dec7(cn)), center(pds),
    center(flux_without_carmel_dec7(pds)), interp, predict_curve(FALSE), predict_curve(TRUE))
  tibble(scenario = c("Constant concentration", "Without Carmel samples of 7 Dec 2023",
    "Without scans before density separation", "Both exclusions", "Interpolated between sample dates",
    "Capped rating curve", "Supply-limited curve"), as_tibble(values), Total = rowSums(values))
}

blank_options <- function(b, mode, conc) {
  count_col <- setNames(c("qc_window", "confident_window", "plastic_window"), particle_modes)[[mode]]
  sets <- list(revision3_nine_ids = intersect(blank_list$id[!is.na(blank_list$particle_count)], b$id),
    all_field_blanks = setdiff(b$id, excluded_blank),
    Matt_river_list = intersect(b$id, matt_blanks),
    water_only = setdiff(b$id[grepl("water", b$id, ignore.case = TRUE)], excluded_blank),
    water_Matt_list = intersect(b$id[grepl("water", b$id, ignore.case = TRUE)], matt_blanks))
  bind_rows(lapply(names(sets), function(set) {
    z <- filter(b, id %in% sets[[set]])
    x <- z[[count_col]]
    mda <- if (length(x) >= 2L) blank_mda(x) else NA_real_
    tibble(set, n = length(x), ids = paste(z$id, collapse = " | "), counts = paste(x, collapse = " | "),
      mean_count = mean(x), sd_count = sd(x), mda_particles = mda,
      mda_L = mda / SAMPLE_VOLUME_L, below = sum(conc$conc_L < mda / SAMPLE_VOLUME_L))
  }))
}

headline <- function(data, samples, blank_data, mode) {
  parts <- audit_particles(data, samples, mode)
  conc <- sample_concentrations(parts, samples, lim)
  post <- sample_concentrations(filter(parts, !pre_ds), samples, lim)
  flux <- flux_points(conc, post)
  mda <- blank_options(blank_data, mode, conc)
  main_limit <- filter(mda, set == "all_field_blanks")
  shares <- parts |>
    filter(in_limits(length_um, lim)) |>
    summarise(records = n(), scaled_particles = sum(aliquot_factor), .by = material_class) |>
    mutate(percent = 100 * scaled_particles / sum(scaled_particles)) |> arrange(desc(percent))
  second <- filter(conc, season == "Season 2", between(date, FLUX_START[2], FLUX_END[2]))
  second <- split(second, factor(second$river, levels = names(gauges)))
  second_volume <- flux_volume(lapply(gauges, function(g) g$hourly[[2L]]))
  headline <- tibble(n_samples = nrow(conc), particles = sum(conc$n_window),
    mean_L = mean(conc$conc_L), median_L = median(conc$conc_L),
    n_field_blanks = main_limit$n, mda_L = main_limit$mda_L, n_below = main_limit$below,
    flux_min_billion = min(flux$Total) / 1e9, flux_max_billion = max(flux$Total) / 1e9,
    constant_billion = flux$Total[1] / 1e9,
    second_volume_billion_L = sum(second_volume) / 1e9,
    second_constant_billion = sum(flux_centers(second) * second_volume) / 1e9)
  list(headline = headline, flux = flux, mda = mda, concentrations = conc, shares = shares)
}

set.seed(194713L)
old_blanks <- blank_counts(old)
baseline <- headline(old, old_samples, old_blanks, particle_modes[1])
base <- baseline$headline
publication_checks <- tibble(check = c("window lower", "window upper", "river samples", "particles",
  "mean per L", "median per L", "blanks", "MDA per L", "below MDA", "flux minimum billion",
  "flux maximum billion", historical$scenario),
  expected = c(115, 480, 57, 3085, .36, .16, 9, .40, 43, 140, 280, historical$particles),
  observed = c(unname(size_limits(read_river_particles())),
    base$n_samples, base$particles, round(base$mean_L, 2), round(base$median_L, 2),
    base$n_field_blanks, round(base$mda_L, 2), base$n_below,
    round(base$flux_min_billion, -1), round(base$flux_max_billion, -1),
    baseline$flux$Total[match(historical$scenario, baseline$flux$scenario)])) |>
  mutate(pass = abs(expected - observed) <= 1e-8 * pmax(1, abs(expected)))
save_csv(publication_checks, "publication_checks")
stopifnot(nrow(historical) == 7L, all(publication_checks$pass))

# Rebuild with the local lab code and compare with the delivered files.
raw <- read_lab_particles()
new <- readRDS(new_path)
corrections <- read_lab_id_corrections()
replayed <- clean_lab_particles(raw, corrections)
rebuilt <- summarise_lab_particles(new, corrections)
saveRDS(rebuilt, file.path(out, "Part_dets_summ_rebuilt.rds"))

# Keep old eligibility and aliquot factors for the requested substitution. Also show
# the downstream effect of using Matt's rebuilt summary as a separate sensitivity.
rebuilt_samples <- read_river_samples(file.path(out, "Part_dets_summ_rebuilt.rds")) |>
  filter(!id %in% matt_blanks, !id %in% blank_list$id)
stopifnot(!anyDuplicated(rebuilt_samples$id), all(is.finite(rebuilt_samples$aliquot_factor)))
new_blanks <- blank_counts(new)
runs <- list()
for (mode in particle_modes) {
  runs[[paste("old", mode, sep = "__")]] <- if (mode == particle_modes[1]) baseline else
    headline(old, old_samples, old_blanks, mode)
  runs[[paste("new_old_summary", mode, sep = "__")]] <- headline(new, old_samples, new_blanks, mode)
  runs[[paste("new_rebuilt_summary", mode, sep = "__")]] <- headline(new, rebuilt_samples, new_blanks, mode)
}
for (name in names(baseline)) {
  result <- bind_rows(lapply(runs, function(x) x[[name]]), .id = "run") |>
    tidyr::separate_wider_delim(run, delim = "__", names = c("input", "spectral_rule"))
  save_csv(result, name)
}

# Inventory all provided field-blank IDs, including measured zeros and missing records.
blank_inventory <- tibble(id = union(c(blank_list$id, matt_blanks, excluded_blank),
  union(old_blanks$id, new_blanks$id))) |>
  left_join(select(blank_list, id, previous_summary_count = summary_count,
    previous_particle_count = particle_count), by = "id") |>
  left_join(rename_with(old_blanks, ~paste0("old_", .x), -id), by = "id") |>
  left_join(rename_with(new_blanks, ~paste0("new_", .x), -id), by = "id") |>
  mutate(Matt_list = id %in% matt_blanks,
    water = grepl("water", id, ignore.case = TRUE),
    previously_summary_only = !is.na(previous_summary_count) & is.na(previous_particle_count),
    newly_measured = previously_summary_only & !is.na(new_rows),
    excluded_by_Matt = id == excluded_blank) |> arrange(id)
save_csv(blank_inventory, "field_blanks")

# Explicitly track sample metadata, QC flags, sizes, and material changes.
datasets <- list(old = old, new = new, raw = raw, replayed = replayed)
save_csv(bind_rows(lapply(datasets, function(d) {
  tibble(rows = nrow(d), columns = ncol(d), scans = n_distinct(d$sample_id),
    clients = n_distinct(d$client_id, na.rm = TRUE), client_missing = sum(is.na(d$client_id)),
    cleaned_ids = if ("Client_ID_MSSupdate" %in% names(d)) n_distinct(d$Client_ID_MSSupdate, na.rm = TRUE) else NA_integer_,
    min_length_um = min(d$max_length_um, na.rm = TRUE), median_length_um = median(d$max_length_um, na.rm = TRUE),
    max_length_um = max(d$max_length_um, na.rm = TRUE),
    missing_lengths = sum(is.na(d$max_length_um)), duplicate_scan_particle_ids = sum(duplicated(d[c("sample_id","particle_id")])),
    duplicate_full_rows = sum(duplicated(d)))
}), .id = "input"), "particle_files")
save_csv(bind_rows(lapply(datasets, function(d) {
  tibble(column = names(d), type = vapply(d, function(x) class(x)[1], character(1)),
    n_missing = vapply(d, function(x) sum(is.na(x)), integer(1)))
}), .id = "input"), "particle_columns")
scan_inventory <- bind_rows(lapply(datasets, function(d) {
  if (!"Client_ID_MSSupdate" %in% names(d)) {
    d <- mutate(d, Client_ID_MSSupdate = client_id, sample_type = NA_character_, sample_prop = sample_percent)
  }
  open_items_raw(d, lim) |>
    summarise(rows = n(), qc_plastic = sum(plastic & qc),
      qc_plastic_window = sum(plastic & qc & in_window), bad_true = sum(bad_spectra %in% TRUE),
      bad_false = sum(bad_spectra %in% FALSE), bad_missing = sum(is.na(bad_spectra)),
      sample_props = compact(sample_prop), length_min = min(max_length_um, na.rm = TRUE),
      length_median = median(max_length_um, na.rm = TRUE), length_max = max(max_length_um, na.rm = TRUE),
      plastic = sum(plastic),
      .by = c(Client_ID_MSSupdate, sample_type, sample_id))
}), .id = "input") |>
  mutate(stage = stage(sample_id), filter = str_extract(toupper(sample_id), "^MBMS_?[0-9]+[A-Z]?")) |>
  arrange(Client_ID_MSSupdate, sample_id, input)
save_csv(scan_inventory, "scan_inventory")
stopifnot(all(scan_inventory$qc_plastic_window <= scan_inventory$qc_plastic),
          all(scan_inventory$qc_plastic <= scan_inventory$plastic))
save_csv(filter(scan_inventory, filter %in% c("MBMS_11", "MBMS_16")), "split_filter_labels")
save_csv(scan_inventory |> summarise(rows = sum(rows), scans = n_distinct(sample_id),
  client_ids = n_distinct(Client_ID_MSSupdate, na.rm = TRUE), plastic = sum(plastic),
  qc_plastic = sum(qc_plastic), qc_plastic_window = sum(qc_plastic_window),
  bad_true = sum(bad_true), bad_false = sum(bad_false), bad_missing = sum(bad_missing),
  .by = c(input, sample_type)), "particle_counts_by_sample_type")
save_csv(bind_rows(lapply(datasets, function(d) count(d, material_class, bad_spectra, acc_analy_conf,
  under_115_um = max_length_um < 115, name = "rows")), .id = "input"), "material_and_QC")
save_csv(scan_inventory |> filter(input %in% c("old", "new")) |>
  mutate(scan = toupper(sample_id)) |>
  summarise(scans = compact(sample_id), sample_ids = compact(Client_ID_MSSupdate),
    types = compact(sample_type), props = compact(sample_props), rows = sum(rows), .by = c(input, scan)) |>
  tidyr::pivot_wider(names_from = input, values_from = c(scans, sample_ids, types, props, rows)) |>
  mutate(scan_presence = case_when(is.na(rows_old) ~ "new label only", is.na(rows_new) ~ "old label only",
    TRUE ~ "both files")) |> arrange(scan), "old_new_scan_comparison")

# Match raw to delivered via unique scan/particle identifiers. Match old to delivered
# by unique exact coordinates within case-normalized scans. Export nearby mutually
# nearest centroids as candidates, since resegmentation can split or merge particles.
row_ids <- function(d) mutate(d, source_row = row_number(), scan = toupper(sample_id))
find_pairs <- function(a, b, keys) {
  unique_keys <- function(d) d |> filter(if_all(all_of(keys), ~!is.na(.x))) |>
    filter(n() == 1L, .by = all_of(keys)) |> select(all_of(keys), source_row)
  inner_join(unique_keys(a), unique_keys(b), by = keys, suffix = c("_from", "_to"),
    relationship = "one-to-one") |> select(source_row_from, source_row_to)
}
coords <- c("centroid_x", "centroid_y", "first_x", "first_y")
x <- row_ids(old)
y <- row_ids(new)
raw_pairs <- find_pairs(row_ids(raw), y, c("sample_id", "particle_id"))
replay_pairs <- find_pairs(row_ids(replayed), y, c("sample_id", "particle_id"))
stopifnot(nrow(raw_pairs) == nrow(new), nrow(replay_pairs) == nrow(new))
exact <- find_pairs(x, y, c("scan", coords))
nearby <- function(x, y, matched) {
  left <- split(x[-matched$source_row_from, ], x$scan[-matched$source_row_from])
  right <- split(y[-matched$source_row_to, ], y$scan[-matched$source_row_to])
  bind_rows(lapply(intersect(names(left), names(right)), function(scan) {
    a <- left[[scan]] |> filter(if_all(c(centroid_x, centroid_y), is.finite))
    b <- right[[scan]] |> filter(if_all(c(centroid_x, centroid_y), is.finite))
    if (!nrow(a) || !nrow(b)) return(NULL)
    distance_squared <- outer(a$centroid_x, b$centroid_x, "-")^2 +
      outer(a$centroid_y, b$centroid_y, "-")^2
    to <- max.col(-distance_squared, ties.method = "first")
    from <- max.col(-t(distance_squared), ties.method = "first")
    i <- seq_len(nrow(a))
    d <- distance_squared[cbind(i, to)]
    unique_min <- rowSums(distance_squared == d) == 1L
    reverse_min <- distance_squared[cbind(from, seq_len(nrow(b)))]
    reverse_unique_min <- colSums(sweep(distance_squared, 2, reverse_min, "==")) == 1L
    keep <- from[to] == i & d <= 25^2 & unique_min & reverse_unique_min[to]
    tibble(source_row_from = a$source_row[keep], source_row_to = b$source_row[to[keep]],
           centroid_distance_um = sqrt(d[keep]))
  }))
}
near <- nearby(x, y, exact)
pairs <- bind_rows(mutate(exact, match_basis = "exact four coordinates", centroid_distance_um = 0),
  mutate(near, match_basis = "unique mutual nearest centroid within 25 um; candidate"))
save_csv(count(bind_rows(
  mutate(find_pairs(x, y, c("scan", "particle_id")), basis = "unique case-folded scan + particle_id"),
  mutate(pairs, basis = match_basis)), basis), "old_new_match_counts")

equal_values <- function(a, b) {
  same <- if (is.numeric(a) && is.numeric(b)) {
    a == b | abs(a - b) <= 1e-12 * pmax(1, abs(a), abs(b))
  } else as.character(a) == as.character(b)
  (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & same)
}
match_changes <- function(a, b, matches, tag) {
  fields <- intersect(names(a), names(b))
  first <- a[matches$source_row_from, ]
  second <- b[matches$source_row_to, ]
  from_id <- if ("Client_ID_MSSupdate" %in% names(first)) first$Client_ID_MSSupdate else as.character(first$client_id)
  to_id <- second$Client_ID_MSSupdate
  a_rows <- mutate(a, source_row = row_number()) |> filter(!source_row %in% matches$source_row_from)
  b_rows <- mutate(b, source_row = row_number()) |> filter(!source_row %in% matches$source_row_to)
  ids <- mutate(matches, from_id, to_id, scan_from = first$sample_id, scan_to = second$sample_id,
    particle_from = first$particle_id, particle_to = second$particle_id)
  details <- lapply(fields, function(column) {
    from <- first[[column]]
    to <- second[[column]]
    delta <- which(!equal_values(from, to))
    mutate(ids[delta, ], field = rep(column, length(delta)),
      from = as.character(from[delta]), to = as.character(to[delta]))
  })
  changed_values <- bind_rows(details) |>
    select(to_id, source_row_to, field, from, to) |>
    arrange(to_id, source_row_to, field)
  save_csv(changed_values, paste0(tag, "_changed_values"))
  save_csv(arrange(ids, to_id, scan_to, source_row_to), paste0(tag, "_pairs"))
  order_rows <- function(d) arrange(d, across(any_of(c("Client_ID_MSSupdate", "client_id", "sample_id"))), source_row)
  save_csv(order_rows(a_rows), paste0(tag, "_unpaired_from"))
  if (nrow(b_rows)) save_csv(order_rows(b_rows), paste0(tag, "_unpaired_to"))
  tibble(comparison = tag, field = fields, changed = lengths(lapply(details, function(d) d$field)),
    paired = nrow(matches), unpaired_from = nrow(a_rows), unpaired_to = nrow(b_rows))
}
raw_normalized <- rename(raw, sample_prop = sample_percent)
stopifnot(all(vapply(names(raw_normalized), function(column)
  identical(raw_normalized[[column]][raw_pairs$source_row_from], new[[column]][raw_pairs$source_row_to]),
  logical(1))), !anyDuplicated(replayed[c("sample_id", "particle_id")]))
save_csv(bind_rows(
  match_changes(raw_normalized, new, raw_pairs, "raw_new"),
  match_changes(replayed, new, replay_pairs, "replay_new"),
  match_changes(old, new, pairs, "old_new")), "particle_value_change_totals")

# Count by sample and by summary grouping, including genuine zero-plastic scans.
summaries <- list(legacy = legacy_summary, stored_final = old_summary, rebuilt = rebuilt)
summary_totals <- bind_rows(lapply(summaries, function(d) {
  d |> summarise(rows = n(), particles = sum(count), plastic = sum(count[material_simple %in% "plastic"]),
    scaled_plastic = sum(extrap_count[material_simple %in% "plastic"]),
    types = compact(sample_type), proportions = compact(sample_prop), .by = Client_ID_MSSupdate)
}), .id = "summary")
save_csv(summary_totals |> tidyr::pivot_wider(names_from = summary,
  values_from = c(rows, particles, plastic, scaled_plastic, types, proportions)) |>
  arrange(Client_ID_MSSupdate), "summary_by_sample")
save_csv(bind_rows(summaries, .id = "summary"),
         "summary_by_sample_and_material")
summary_keys <- c("Client_ID_MSSupdate", "material_class", "material_simple", "sample_or_blank", "sample_type")
old_compare <- mutate(old_summary, Client_ID_MSSupdate = blank_id(Client_ID_MSSupdate),
  old_id = old_summary$Client_ID_MSSupdate)
group_diff <- full_join(old_compare, rebuilt, by = summary_keys,
  suffix = c("_stored", "_rebuilt"), relationship = "one-to-one")
value_names <- setdiff(names(rebuilt), summary_keys)
for (field in value_names) {
  group_diff[[paste0("different_", field)]] <-
    !equal_values(group_diff[[paste0(field, "_stored")]], group_diff[[paste0(field, "_rebuilt")]])
}
save_csv(group_diff |> mutate(different_id = Client_ID_MSSupdate != old_id) |>
  filter(if_any(starts_with("different_"), identity) | is.na(count_stored) | is.na(count_rebuilt)),
  "stored_final_summary_differences")

scope <- c("CRR20231207SD", "SRR20231207SD", "CRR20250313SS", "CRR20250313SD", "SRR20250314SD")
count_groups <- function(data) {
  open_items_raw(data, lim) |> filter(sample_type == "river water") |>
    mutate(id = river_id(Client_ID_MSSupdate), stage = stage(sample_id))
}
save_csv(bind_rows(lapply(list(old = old, new = new), function(d) {
  count_groups(d) |> filter(id %in% scope) |>
    summarise(all_rows = n(), all_plastics = sum(plastic), qc_plastics = sum(plastic & qc),
      plastics_window = sum(plastic & in_window), qc_plastics_window = sum(plastic & qc & in_window),
      qc_plastics_ge100 = sum(plastic & qc & max_length_um >= 100, na.rm = TRUE),
      flag_true_plastics = sum(plastic & bad_spectra %in% TRUE), .by = c(id, sample_id, stage))
}), .id = "input"), "summary_target_scans")

# Test the earlier size-cutoff observation on the same 57 published sample IDs.
summary_targets <- bind_rows(lapply(summaries, function(d) {
  d |> filter(sample_type == "river water", sample_or_blank == "sample") |>
    mutate(id = river_id(Client_ID_MSSupdate)) |> filter(id %in% baseline$concentrations$id) |>
    summarise(lab_n = sum(count[material_simple %in% "plastic"]), .by = id)
}), .id = "summary")
count_windows <- function(data, mode) {
  p <- count_groups(data) |> filter(plastic, id %in% baseline$concentrations$id,
    mode_select(pick(everything()), mode))
  count_from <- function(label, ok) filter(p, ok) |> count(id, name = "n") |> mutate(window = label)
  bind_rows(count_from("all", rep(TRUE, nrow(p))),
    count_from("50_to_500_inclusive", between(p$max_length_um, 50, 500)),
    count_from("115_to_under_480", p$in_window),
    bind_rows(lapply(seq(50, 200, by = 5), function(lo)
      count_from(paste0("at_least_", lo), p$max_length_um >= lo))))
}
count_tests <- bind_rows(lapply(particle_modes, function(mode) {
  bind_rows(lapply(list(old = old, new = new), count_windows, mode = mode), .id = "input") |>
    mutate(spectral_rule = mode)
})) |>
  tidyr::complete(input, spectral_rule, window, id = baseline$concentrations$id, fill = list(n = 0L)) |>
  inner_join(summary_targets, by = "id", relationship = "many-to-many")
save_csv(count_tests, "summary_size_tests_by_sample")
save_csv(count_tests |>
  summarise(n_samples = n(), sum_records = sum(n), sum_summary = sum(lab_n),
    record_to_summary_ratio = sum(n) / sum(lab_n), exact_samples = sum(n == lab_n),
    absolute_error = sum(abs(n - lab_n)), .by = c(input, spectral_rule, window, summary)),
  "summary_size_tests")
save_csv(bind_rows(lapply(list(old = old, new = new), function(d) {
  count_groups(d) |> filter(id %in% union(baseline$concentrations$id, rebuilt_samples$id)) |>
    summarise(scans = n_distinct(sample_id), props = compact(sample_prop),
      particle_mean_prop = mean(sample_prop, na.rm = TRUE),
      count_scaled_per_row = sum(1 / sample_prop), count_scaled_mean_prop = n() / particle_mean_prop,
      .by = id)
}), .id = "input") |>
  left_join(select(old_samples, id, old_factor = aliquot_factor), by = "id") |>
  left_join(select(rebuilt_samples, id, rebuilt_factor = aliquot_factor), by = "id"), "sample_proportions")

poly_bins <- function(data, samples, mode) {
  pa <- "poly(acrylamide/amid)s"
  audit_particles(data, samples, mode) |>
    mutate(bin = case_when(is.na(length_um) ~ "missing", length_um < 50 ~ "<50", length_um < 75 ~ "50-<75",
      length_um < 100 ~ "75-<100", length_um < 115 ~ "100-<115", length_um < 200 ~ "115-<200",
      length_um < 480 ~ "200-<480", TRUE ~ ">=480"),
      is_polyamide = material_class %in% pa) |>
    tidyr::uncount(2, .id = "row_type") |>
    mutate(bin = if_else(row_type == 2L, "all sizes", bin)) |>
    summarise(particles = n(), polyamides = sum(is_polyamide),
      share_pct = 100 * mean(is_polyamide),
      scaled_share_pct = 100 * sum(aliquot_factor[is_polyamide]) / sum(aliquot_factor),
      median_match = median(max_cor_val, na.rm = TRUE),
      median_polyamide_match = median(max_cor_val[is_polyamide], na.rm = TRUE),
      median_other_match = median(max_cor_val[!is_polyamide], na.rm = TRUE), .by = bin)
}
save_csv(bind_rows(lapply(particle_modes, function(mode) {
  bind_rows(lapply(list(old = old, new = new), poly_bins, samples = old_samples, mode = mode), .id = "input") |>
    mutate(spectral_rule = mode)
})) |> tidyr::complete(input, spectral_rule, bin = c("<50", "50-<75", "75-<100", "100-<115",
  "115-<200", "200-<480", ">=480", "all sizes"), fill = list(particles = 0L, polyamides = 0L)),
  "polyamide_by_length")

# Site IDs repeat. The site and sample together identify optical summary rows.
wb <- read_lab_optical_sheet("river water")
wb$Volume_Pumped_L <- as.numeric(na_if(wb$Volume_Pumped_L, "NA"))
details <- read_lab_optical_sheet("river water", sheet = 2L)
local_optical <- readRDS("data_input/Opt_micro_all_cut.rds")
opt_cols <- c("Site_ID", "Sample_ID", "Volume_Pumped_L", "Total_Count", "Total_Fibers", "Total_Fragments",
  "Total_Films", "Total_Nurdles", "Total_Foams")
opt_local <- filter(local_optical, sample_type == "river water" |
  (Site_ID %in% wb$Site_ID & Sample_ID %in% wb$Sample_ID))
opt_key <- function(data) mutate(data, key_id = recode(Sample_ID, "SRR20240221LS_2" = "SRR20240221LS"))
diff_opt <- full_join(select(mutate(wb, excel_row = row_number() + 1L), all_of(opt_cols), excel_row,
  Sample_or_Blank, Date_Sampled, Depth_Meters) |> opt_key(),
  select(opt_local, all_of(opt_cols), sample_type) |> opt_key(),
  by = c("Site_ID", "key_id"), suffix = c("_xlsx", "_rds"), relationship = "one-to-one") |>
  left_join(count(details |> opt_key(), Site_ID, key_id, name = "xlsx_detection_rows"),
    by = c("Site_ID", "key_id"), relationship = "one-to-one") |>
  mutate(xlsx_detection_rows = if_else(!is.na(excel_row), coalesce(xlsx_detection_rows, 0L), NA_integer_))
opt_values <- setdiff(opt_cols, "Site_ID")
for (field in opt_values) {
  diff_opt[[paste0("different_", field)]] <-
    !equal_values(diff_opt[[paste0(field, "_xlsx")]], diff_opt[[paste0(field, "_rds")]])
}
save_csv(diff_opt, "large_workbook_comparison")
optical_detail_check <- wb |>
  mutate(excel_row = row_number() + 1L) |> rename(Original_ID = Orginal_ID) |>
  summarise(excel_rows = compact(excel_row), workbook_ids = compact(Sample_ID),
    workbook_count = sum(Total_Count), .by = Original_ID) |>
  full_join(summarise(details, detection_ids = compact(Sample_ID), detection_rows = n(), .by = Original_ID),
    by = "Original_ID", relationship = "one-to-one") |>
  mutate(detection_rows = coalesce(detection_rows, 0L),
    counts_agree = workbook_count == detection_rows) |> arrange(Original_ID)
save_csv(optical_detail_check, "large_workbook_detail_check")
opt <- read_large_river_samples()
updated_id <- function(id) recode(id, "CRR20240506LS_2" = "CRR20240506LS",
  "SRR20240221LS_2" = "SRR20240221LS")
large_now <- river_large_variants(opt)
large_fixed <- river_large_variants(opt |>
  mutate(id = updated_id(id), depth = if_else(endsWith(id, "S"), "surface", "subsurface")) |>
  add_sample_info())
save_csv(bind_rows(current = large_now$all, corrected = large_fixed$all, .id = "reading"), "large_samples")
save_csv(bind_rows(current = large_now$all, corrected = large_fixed$all, .id = "reading") |>
  summarise(n = n(), total = sum(observed_particles), mean = mean(observed_particles),
    median = median(observed_particles), q25 = unname(quantile(observed_particles, .25)),
    q75 = unname(quantile(observed_particles, .75)), max = max(observed_particles), .by = reading),
  "large_si_table")
save_csv(bind_rows(current = large_now$duplicates, corrected = large_fixed$duplicates, .id = "reading"),
  "large_duplicate_groups")
save_csv(bind_rows(current = river_table1(baseline$concentrations, large_now),
  corrected = river_table1(baseline$concentrations, large_fixed), .id = "reading"), "large_table_comparison")
cat("Audit complete. Published baseline checks passed. Outputs:", out, "\n")

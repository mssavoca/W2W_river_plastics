# Run from the repository root with Rscript R/open_items.R.
# Windows can start in the C locale when LC_ALL is set to C.UTF-8.
if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  withr::with_locale(c(LC_CTYPE = ".UTF-8"),
                     source("R/blank_correction.R", local = TRUE, encoding = "UTF-8"))
} else {
  source("R/blank_correction.R", local = TRUE, encoding = "UTF-8")
}

OPEN_ITEMS_ADDED <- c("CRR20250313SS", "SRR20250314SD")
OPEN_ITEMS_MDA <- 80.3
OPEN_ITEMS_POLYMERS <- setNames(
  c("polypropylene", "polyethylene", "polystyrene", "polyamides", "polyesters"),
  names(RIVER_PLOT_POLYMERS))

open_items_raw <- function(raw, lim) {
  raw |>
    mutate(plastic = !material_class %in% c("mineral", "organic matter"),
           qc = spectra_qc_pass(pick(everything())),
           in_window = !is.na(max_length_um) & in_limits(max_length_um, lim))
}

open_items_scans <- function(river) {
  scans <- river |>
    summarise(client_ids = paste(sort(unique(Client_ID_MSSupdate)), collapse = " | "),
              n_raw = n(), n_plastic = sum(plastic), n_qc_plastic = sum(plastic & qc),
              n_window = sum(plastic & qc & in_window), .by = c(id, sample_id)) |>
    mutate(stage = coalesce(str_extract(sample_id, "PreDS|Pst[0-9]*DS"), "unlabelled"),
           stage_order = case_when(stage == "unlabelled" ~ -1,
                                   stage == "PreDS" ~ 0,
                                   stage == "PstDS" ~ Inf,
                                   TRUE ~ as.numeric(str_extract(stage, "[0-9]+"))),
           run_stem = sub("_[0-9]+$", "", sample_id))
  scans |>
    mutate(n_stages = n_distinct(stage), final_stage = stage[which.max(stage_order)],
           keep_final = stage == final_stage, .by = id) |>
    mutate(run_key = if_else(run_stem %in% sample_id, run_stem, sample_id), .by = id) |>
    mutate(repeated = any(sample_id == run_key) & any(sample_id != run_key),
           .by = c(id, run_key)) |>
    mutate(keep_unsuffixed = keep_final & (!repeated | sample_id == run_key),
           keep_suffixed = keep_final & (!repeated | sample_id != run_key),
           any_repeated = any(repeated), .by = id) |>
    left_join(summarise(river, n_client_ids = n_distinct(Client_ID_MSSupdate), .by = id),
              by = "id") |>
    arrange(id, stage_order, run_key, sample_id) |>
    select(-stage_order)
}

open_items_effect <- function(parts, samples, spec, gauges, n_boot, mda = OPEN_ITEMS_MDA) {
  counts <- summarise(parts, whole_sample_particles = sum(weight), .by = id)
  samples <- left_join(samples, counts, by = "id") |>
    mutate(whole_sample_particles = coalesce(whole_sample_particles, 0),
           conc_L = whole_sample_particles / SAMPLE_VOLUME_L)
  boot <- psd_date_bootstrap(samples, n_boot)
  draws <- do.call(rbind, boot$sampled)
  ci <- t(apply(draws, 2L, function(x) c(mean(x, na.rm = TRUE), median(x, na.rm = TRUE))))
  mean_ci <- lattice_q(ci[, 1])
  median_ci <- lattice_q(ci[, 2])
  shares <- 100 * table(factor(parts$material_class, levels = names(OPEN_ITEMS_POLYMERS))) /
    nrow(parts)
  cells <- lattice_cells(parts$max_length_um, spec)
  stopifnot(!anyNA(cells))
  slope <- lattice_fit(lattice_counts(cells, 1L, parts$weight, length(spec$x), 1L), spec)
  flux <- samples |> filter(season == "Season 1") |>
    summarise(season1_mean_L = mean(conc_L), .by = river) |>
    left_join(gauges, by = "river") |>
    mutate(particles = season1_mean_L * volume_L)
  stopifnot(nrow(flux) == length(RIVERS), all(is.finite(flux$particles)))
  tibble(
    metric = c("observed_particles", "n_samples", "n_river_dates", "mean_L", "median_L",
               "Carmel_mean_L", "Carmel_2023-12-07_mean_L", "n_below_field_MDA",
               unname(OPEN_ITEMS_POLYMERS), "pooled_length_slope",
               paste0("season_flux_", flux$river), "season_flux_total"),
    estimate = unname(c(nrow(parts), nrow(samples), nrow(boot$dates), mean(samples$conc_L),
                        median(samples$conc_L), mean(samples$conc_L[samples$river == "Carmel"]),
                        mean(samples$conc_L[samples$river == "Carmel" &
                                              samples$date == as.Date("2023-12-07")]),
                        sum(samples$whole_sample_particles < mda), as.numeric(shares),
                        slope, flux$particles, sum(flux$particles))),
    low95 = case_when(metric == "mean_L" ~ mean_ci[1], metric == "median_L" ~ median_ci[1]),
    high95 = case_when(metric == "mean_L" ~ mean_ci[2], metric == "median_L" ~ median_ci[2]),
    unit = c(rep("count", 3), rep("particles/L", 4), "samples",
             rep("percent of observed particles", length(OPEN_ITEMS_POLYMERS)),
             "differential exponent", rep("particles past the gauges", nrow(flux) + 1L)))
}

open_items_blank_date <- function(id) {
  numeric_date <- gsub("/", "", str_extract(id, "\\d{6}/?\\d{2}"))
  written <- str_match(toupper(id), "(\\d{1,2})([A-Z]{3})(\\d{2})(?!\\d)")
  month <- match(written[, 3], toupper(month.abb))
  numeric_date[!is.na(month)] <- sprintf("20%s%02d%02d", written[!is.na(month), 4],
                                        month[!is.na(month)], as.integer(written[!is.na(month), 2]))
  as.Date(numeric_date, "%Y%m%d")
}

open_items_blank_tables <- function(raw, summary, bases) {
  lab <- summary |> filter(sample_type %in% RIVER_BLANK_TYPES, sample_or_blank == "blank") |>
    mutate(id = river_blank_id(Client_ID_MSSupdate))
  particle <- raw |> filter(sample_type %in% RIVER_BLANK_TYPES) |>
    mutate(scan_id = river_blank_id(sample_id), client_id = river_blank_id(Client_ID_MSSupdate),
           id = if_else(scan_id %in% lab$id, scan_id, coalesce(client_id, scan_id)))
  records <- particle |>
    summarise(raw_particle_rows = n(), nonplastic_all_sizes = sum(!plastic),
              plastic_all_sizes = sum(plastic), plastic_not_confident = sum(plastic &
                !acc_analy_conf %in% "confident"),
              plastic_bad_spectra = sum(plastic & !bad_spectra %in% FALSE),
              plastic_failing_qc = sum(plastic & !qc), plastic_window = sum(plastic & in_window),
              qc_plastic_all_sizes = sum(plastic & qc),
              qc_plastic_50_to_500_um = sum(plastic & qc & !is.na(max_length_um) &
                                             max_length_um >= 50 & max_length_um <= 500),
              particles_115_to_480_um = sum(plastic & qc & in_window),
              particle_sample_prop = paste(sort(unique(sample_prop)), collapse = " | "),
              .by = c(sample_type, id))
  polymers <- lapply(names(OPEN_ITEMS_POLYMERS), function(polymer) {
    particle |> summarise(n = sum(qc & in_window & material_class %in% polymer),
                          .by = c(sample_type, id)) |> pull(n)
  })
  records[unname(OPEN_ITEMS_POLYMERS)] <- polymers
  records$other_polymer <- records$particles_115_to_480_um - rowSums(as.data.frame(polymers))
  summary_counts <- lab |>
    summarise(summary_plastic = sum(count[material_simple %in% "plastic"]),
              summary_sample_prop = paste(sort(unique(sample_prop)), collapse = " | "),
              .by = c(sample_type, id))
  summary_n <- full_join(records, summary_counts, by = c("sample_type", "id")) |>
    mutate(
      sample_type = if_else(grepl("LFB", id), "lab-fortified spike recovery", sample_type),
      medium = case_when(grepl("air", id, ignore.case = TRUE) ~ "air",
                         grepl("water", id, ignore.case = TRUE) ~ "water",
                         grepl("PrcdrlBlnk|_PB_", id) ~ "procedural", TRUE ~ "unknown"),
      stage = coalesce(str_extract(id, "PstKOH|PstDS"), "none"),
      date = open_items_blank_date(id),
      matches_sampling_date = !is.na(date) & date %in% bases$main$samples$date,
      has_particle_records = !is.na(raw_particle_rows),
      has_lab_summary = !is.na(summary_plastic),
      summary_only_with_plastic = !has_particle_records & has_lab_summary & summary_plastic > 0,
      window_minus_summary = particles_115_to_480_um - summary_plastic,
      sample_prop = coalesce(particle_sample_prop, summary_sample_prop)) |>
    relocate(id, sample_type, medium, stage, date, matches_sampling_date, sample_prop,
             has_particle_records, has_lab_summary, summary_only_with_plastic) |>
    arrange(sample_type, id)

  field <- filter(summary_n, sample_type == "field blank", medium %in% c("air", "water"))
  media_stats <- bind_rows(lapply(c("particles_115_to_480_um", "summary_plastic"), function(basis) {
    field |> summarise(n_in_inventory = n(), n = sum(!is.na(.data[[basis]])),
                       median = median(.data[[basis]], na.rm = TRUE),
                       min = min(.data[[basis]], na.rm = TRUE), max = max(.data[[basis]], na.rm = TRUE),
                       .by = medium) |> mutate(basis = basis, .before = 1)
  }))

  labs <- filter(summary_n, sample_type == "lab blank")
  pair <- grepl("PrcdrlBlnk_7Feb24", labs$id) & labs$stage %in% c("PstKOH", "PstDS")
  stopifnot(sum(pair) == 2L, all(labs$has_particle_records[pair]))
  counts <- labs$particles_115_to_480_um
  variants <- list(separate_scans = counts, one_blank_sum_both_scans = c(counts[!pair], sum(counts[pair])),
                   one_blank_final_stage_only = counts[!pair | labs$stage == "PstDS"])
  mda <- bind_rows(lapply(variants, function(x) {
    measured <- x[!is.na(x)]
    tibble(n_inventory = length(x), n_measured = length(measured),
           mda_whole_particles = blank_mda(measured))
  }), .id = "counting_rule")
  mda$merged_blank_count <- c(NA_real_, sum(counts[pair]), counts[pair & labs$stage == "PstDS"])

  classes <- full_join(
    summarise(particle, raw_rows = n(), qc_all_sizes = sum(qc),
              qc_115_to_480_um = sum(qc & in_window),
              .by = c(sample_type, id, material_simple, material_class)),
    summarise(lab, summary_count = sum(count),
              .by = c(sample_type, id, material_simple, material_class)),
    by = c("sample_type", "id", "material_simple", "material_class")) |>
    arrange(sample_type, id, material_simple, material_class)
  list(blanks = summary_n, blank_media = media_stats, blank_mda = mda, blank_classes = classes)
}

run_open_items <- function(out = river_output_path("revision2"), n_boot = 10000L, cache = "data_input/usgs") {
  river_check_output(out)
  bases <- read_river_concentration_bases()
  samples <- bases$main$samples |> select(id, river, depth, date, season, aliquot_factor)
  raw <- open_items_raw(read_river_records(), bases$lim)
  river <- raw |> filter(sample_type == "river water") |>
    mutate(id = fix_sample_id(sub("_[0-9]+$", "", Client_ID_MSSupdate)))
  scans <- open_items_scans(filter(river, id %in% samples$id))
  added <- river |> filter(id %in% OPEN_ITEMS_ADDED) |>
    distinct(id, river = sample_location, depth = sample_depth_general) |>
    add_sample_info() |> mutate(aliquot_factor = 1)
  main <- river |> filter(id %in% samples$id, plastic, qc, in_window) |>
    left_join(select(samples, id, weight = aliquot_factor), by = "id") |>
    left_join(select(scans, id, sample_id, stage, keep_final, keep_unsuffixed, keep_suffixed),
              by = c("id", "sample_id"), relationship = "many-to-one")
  additions <- river |> filter(id %in% added$id, plastic, qc, in_window) |> mutate(weight = 1)
  if (river_r3_settings()) stopifnot(nrow(added) == 2L, nrow(main) == 3085L)
  stopifnot(nrow(samples) == 57L, n_distinct(scans$id) == 57L,
            identical(main$max_length_um, bases$main$shapes$length_um),
            identical(main$id, bases$main$shapes$id),
            all(is.finite(main$sample_prop) & main$sample_prop > 0 & main$sample_prop <= 1))
  spec <- lattice_spec("atom_interval", bases$lim,
                       lattice_support(lattice_measurement(bases$particles$length_um)$length_um))
  gauges <- bind_rows(lapply(read_flux_gauges(cache), function(gauge) {
    h <- gauge$hourly[[1L]]
    tibble(volume_L = sum(h$volume_L), n_hours = nrow(h), n_hours_daily_filled = sum(h$filled))
  }), .id = "river")
  stopifnot(all(is.finite(gauges$volume_L)))
  variants <- list(a = main, b = filter(main, stage != "PreDS"), c = filter(main, keep_final),
                   d = filter(main, keep_unsuffixed), d_alt = filter(main, keep_suffixed),
                   e = bind_rows(main, additions), f = mutate(main, weight = 1 / sample_prop))
  notes <- c(
    a = "All scans, laboratory-summary aliquot factors",
    b = "Exclude PreDS, laboratory-summary aliquot factors",
    c = "Final stage per sample, laboratory-summary aliquot factors",
    d = "Final stage, prefer unsuffixed runs in matched repeats",
    d_alt = "Final stage, prefer suffixed runs in matched repeats",
    e = "Add CRR20250313SS and SRR20250314SD, assuming aliquot factor 1 for both",
    f = "Weight each particle by 1/sample_prop from the particle file")
  if (!river_r3_settings()) {
    notes[["e"]] <- paste("Add available records for", paste(added$id, collapse = " and "),
                         "with aliquot factor 1")
  }
  mda <- if (river_r3_settings()) OPEN_ITEMS_MDA else {
    field <- filter(bases$blank_inventory, used, in_main_basis, type == "field blank")
    blank_mda(field$plastic_count_main)
  }
  effects <- bind_rows(lapply(names(variants), function(case) {
    roster <- if (case == "e") bind_rows(samples, added) else samples
    open_items_effect(variants[[case]], roster, spec, gauges, n_boot, mda) |>
      mutate(case = .env$case, assumption = notes[[.env$case]], .before = 1)
  }))
  base <- filter(effects, case == "a")
  if (river_r3_settings()) stopifnot(round(base$estimate[base$metric == "mean_L"], 3) == .361,
            round(base$estimate[base$metric == "median_L"], 2) == .16,
            base$estimate[base$metric == "n_river_dates"] == 30L)
  effects <- effects |>
    left_join(transmute(base, metric, base = estimate, base_low95 = low95, base_high95 = high95),
              by = "metric") |>
    mutate(change_from_base = estimate - base, change_low95_from_base = low95 - base_low95,
           change_high95_from_base = high95 - base_high95,
           method = case_when(
             grepl("^season_flux", metric) ~ paste(sprintf("%g to <%g um; 2023-11-01 through 2024-05-31;", bases$lim[["lo"]], bases$lim[["hi"]]),
               "100% of November-May discharge at constant Season 1 sample mean concentration;",
               "missing hourly flow filled with daily mean; past the gauges"),
             metric == "n_below_field_MDA" ~ sprintf("Whole-sample extrapolated count below %.1f particles", mda),
             metric %in% c("mean_L", "median_L") ~ paste(n_boot, "bootstrap draws of dates within rivers"),
             metric == "pooled_length_slope" ~ "Weighted atom-interval likelihood on the fixed R1 lattice",
             TRUE ~ NA_character_))
  blanks <- open_items_blank_tables(raw, read_river_records("data_input/Part_dets_summ_final.rds"), bases)
  if (!identical(bases$lim, RIVER_FIXED_WINDOW)) {
    blanks$blanks <- rename(blanks$blanks, particles_in_window = particles_115_to_480_um)
    blanks$blank_media$basis[blanks$blank_media$basis == "particles_115_to_480_um"] <- "particles_in_window"
    blanks$blank_classes <- rename(blanks$blank_classes, qc_in_window = qc_115_to_480_um)
  }
  tables <- c(list(effects = effects, scans = scans, gauges = gauges), blanks)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  for (name in names(tables)) {
    readr::write_csv(tables[[name]], file.path(out, paste0("open_items_", name, ".csv")), na = "")
  }
  message(sprintf("Open items: %d cases, %d scan rows across %d samples, %d blank inventory rows.",
                  length(variants), nrow(scans), n_distinct(scans$id), nrow(blanks$blanks)))
  invisible(tables)
}

if (sys.nframe() == 0L) run_open_items()

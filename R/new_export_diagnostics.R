# Run from the repository root with Rscript R/new_export_diagnostics.R.
# Optional: set NEW_EXPORT_FTIR_METADATA to a local Open Specy ftir_meta.rds.
if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
  invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
}
source("R/flux_season.R", encoding = "UTF-8")
source("R/effect_sizes.R", encoding = "UTF-8")
source("R/river_sources.R", encoding = "UTF-8")

EXPORT_FILES <- c(January = "data_input/Part_dets_comb.rds",
                  June = "data_input/Part_dets_final.rds")
FIXED_WINDOW <- c(lo = 115, hi = 480)
NONPLASTICS <- c("mineral", "organic matter")
POLYAMIDE <- "poly(acrylamide/amid)s"
OUT <- "data_output/manuscript/new_export"

flag_records <- function(raw) {
  raw |>
    mutate(id = fix_sample_id(sub("_[0-9]+$", "", Client_ID_MSSupdate)),
           scan_key = toupper(sample_id),
           plastic = !is.na(material_class) & !material_class %in% NONPLASTICS,
           qc = acc_analy_conf %in% "confident" & bad_spectra %in% FALSE,
           window = is.finite(max_length_um) &
             max_length_um >= FIXED_WINDOW[1] & max_length_um < FIXED_WINDOW[2],
           eligible = plastic & qc & window,
           pre_ds = grepl("PreDS", sample_id))
}

count_samples <- function(parts, samples) {
  counts <- table(factor(parts$id, levels = samples$id))
  mutate(samples, n_window = as.integer(counts), conc_L = n_window * aliquot_factor / 200)
}

# Recompute all seven point estimates from sample counts and cached gauge data.
# The gauge reader and predictor construction are shared with the manuscript.
seasonal_transport <- function(conc, post, gauges, periods) {
  rivers <- names(gauges)
  dates <- flux_cq_data(conc, gauges, periods)
  integrate_curve <- function(data, predictor, hours, declining) {
    data <- filter(data, is.finite(log_conc), is.finite(.data[[predictor]]))
    data$x <- data[[predictor]]
    fit <- lm(log_conc ~ 0 + river + x, data)
    slope <- unname(coef(fit)["x"])
    intercept <- setNames(unname(coef(fit)[paste0("river", rivers)]), rivers)
    if (declining && slope > 0) {
      slope <- 0
      intercept <- tapply(data$log_conc, data$river, mean)
    }
    smear <- mean(10^(data$log_conc - intercept[as.character(data$river)] - slope * data$x))
    vapply(rivers, function(river) {
      h <- hours[[river]]
      cap <- max(data$q[data$river == river])
      x <- if (declining) h$cumulative_q else
        log10(pmin(h$flow_m3s / FLUX_AREA_MI2[[river]], cap) + dates$q_offset[1])
      sum(h$volume_L * smear * 10^(intercept[[river]] + slope * x))
    }, numeric(1))
  }
  bind_rows(lapply(seq_along(FLUX_START), function(s) {
    hours <- lapply(gauges, function(g) g$hourly[[s]])
    volume <- vapply(hours, function(h) sum(h$volume_L), numeric(1))
    constant <- function(data, omit_carmel = FALSE) {
      data <- filter(data, date >= FLUX_START[s], date <= FLUX_END[s])
      if (omit_carmel) data <- filter(data, river != "Carmel" | date != as.Date("2023-12-07"))
      volume * tapply(data$conc_L, factor(data$river, rivers), mean)
    }
    season <- paste("Season", s)
    observed <- filter(dates, .data$season == .env$season)
    interpolated <- vapply(rivers, function(river) {
      h <- hours[[river]]
      d <- arrange(filter(observed, .data$river == .env$river), date)
      noon <- as.POSIXct(paste(d$date, "12:00:00"), tz = STORM_TZ)
      sum(h$volume_L * approx(as.numeric(noon), d$conc_L,
                              as.numeric(h$hour + 1800), rule = 2)$y)
    }, numeric(1))
    scenarios <- list(
      "Constant concentration" = constant(conc),
      "Without Carmel samples of 7 Dec 2023" = constant(conc, TRUE),
      "Without scans before density separation" = constant(post),
      "Both exclusions" = constant(post, TRUE),
      "Interpolated between sample dates" = interpolated,
      "Capped rating curve" = integrate_curve(dates, "log_q", hours, FALSE),
      "Supply-limited curve" = integrate_curve(observed, "cumulative_q", hours, TRUE)
    )
    note <- if (s == 1) "R3 concentration assumptions" else "Extended from Season 1"
    bind_rows(lapply(names(scenarios), function(scenario) {
      particles <- as.numeric(scenarios[[scenario]])
      tibble(season, scenario, note, river = c(rivers, "Total"),
             volume_L = c(volume, sum(volume)), particles = c(particles, sum(particles)))
    }))
  }))
}

check_inputs <- function() {
  raw <- lapply(EXPORT_FILES, function(path) flag_records(readRDS(path)))
  summary <- readRDS("data_input/Part_dets_summ_final.rds")
  samples <- read_river_samples()
  ids <- unique(filter(raw$January, sample_type == "river water", plastic, qc)$id)
  samples <- filter(samples, id %in% ids)
  stopifnot(nrow(samples) == 57L, !anyDuplicated(samples$id),
            all(is.finite(samples$aliquot_factor)))
  river <- lapply(raw, function(x) filter(x, sample_type == "river water", id %in% samples$id))
  stopifnot(all(vapply(river, function(x) setequal(x$id, samples$id), logical(1))))
  conc <- lapply(river, function(x) count_samples(filter(x, eligible), samples))
  # After dropping early scans, preserve the manuscript's denominator rule.
  post <- lapply(river, function(x) {
    x <- filter(x, !pre_ds, plastic, qc)
    count_samples(filter(x, eligible), filter(samples, id %in% x$id))
  })
  gauges <- read_flux_gauges("data_input/usgs")
  periods <- flux_periods(gauges, conc$January)
  flux <- bind_rows(Map(seasonal_transport, conc, post, MoreArgs = list(gauges = gauges, periods = periods)),
                    .id = "export")
  headline <- bind_rows(lapply(names(raw), function(export) {
    field <- raw[[export]] |> filter(sample_type == "field blank") |>
      summarise(count = sum(eligible), .by = Client_ID_MSSupdate)
    mda <- with(field, (mean(count) + 3 + 3.29 * sd(count) * sqrt(1 + 1 / nrow(field))) / 200)
    f <- filter(flux, .data$export == .env$export, season == "Season 1", river == "Total")
    d <- conc[[export]]
    tibble(export, samples = nrow(d), particles = sum(d$n_window), mean_L = mean(d$conc_L),
           median_L = median(d$conc_L), flux_min_billions = min(f$particles) / 1e9,
           flux_max_billions = max(f$particles) / 1e9, field_blanks = nrow(field), mda_L = mda,
           n_below_mda = sum(d$conc_L < mda))
  }))
  list(raw = raw, summary = summary, samples = samples, river = river, conc = conc, post = post,
       gauges = gauges, periods = periods, flux = flux, headline = headline)
}

collapse_ids <- function(x) paste(sort(unique(x)), collapse = " | ")

blank_diagnostics <- function(inputs) {
  blank_id <- function(x) recode(x, CR20240904_AirBlank = "CRR20240904_AirBlank",
    SR20240904_AirBlank = "SRR20240904_AirBlank", SR20240904_WaterBlank = "SRR20240904_WaterBlank",
    SL20240903_AirBlank = "SLR20240903_AirBlank")
  lab <- inputs$summary |>
    filter(sample_type == "field blank" | (sample_or_blank == "sample" &
                                             grepl("WaterBlank", Client_ID_MSSupdate))) |>
    summarise(summary_count = sum(count[!material_class %in% NONPLASTICS]),
              .by = Client_ID_MSSupdate) |> rename(id = Client_ID_MSSupdate) |>
    mutate(id = blank_id(id), water = grepl("water", id, ignore.case = TRUE))
  stopifnot(nrow(lab) == 22L, sum(lab$water) == 7L)
  field <- lapply(inputs$raw, function(d) {
    d |> mutate(id = blank_id(Client_ID_MSSupdate)) |>
      filter(id %in% lab$id) |>
      summarise(records = n(), particle_count = sum(eligible), recorded_types = collapse_ids(sample_type),
                .by = id) |> right_join(lab, by = "id") |>
      mutate(count_used = coalesce(particle_count, summary_count))
  })
  procedural <- lapply(inputs$raw, function(d) {
    d |> filter(sample_type == "lab blank", !grepl("LFB", sample_id, ignore.case = TRUE)) |>
      mutate(id = river_blank_id(sample_id)) |>
      summarise(records = n(), particle_count = sum(eligible), .by = id)
  })
  original_measured <- filter(field$January, !is.na(particle_count))$id
  results <- bind_rows(lapply(names(field), function(export) {
    f <- field[[export]]
    p <- procedural[[export]]
    feb <- grepl("PrcdrlBlnk_7Feb24", p$id, ignore.case = TRUE)
    pre <- grepl("PstKOH", p$id)
    conc <- inputs$conc[[export]]$conc_L
    row <- function(set, counts, from_summary = 0L) {
      mda <- blank_mda(counts) / SAMPLE_VOLUME_L
      blank_L <- mean(counts) / SAMPLE_VOLUME_L
      tibble(export, set, n_blanks = length(counts), from_summary, mean_blank_L = blank_L,
             mean_uncorrected_L = mean(conc), mean_blank_subtracted_L = mean(conc) - blank_L,
             mda_L = mda, n_below = sum(conc < mda), share_below = mean(conc < mda),
             mean_vs_mda = if_else(mean(conc) < mda, "below", "above"),
             substitution_zero_mean_L = mean(if_else(conc < mda, 0, conc)),
             substitution_mda_mean_L = mean(if_else(conc < mda, mda, conc)))
    }
    bind_rows(row("Field, all 22", f$count_used, sum(is.na(f$particle_count))),
              row("Field, water only", f$count_used[f$water], sum(is.na(f$particle_count[f$water]))),
              row("Field, measured water only", na.omit(f$particle_count[f$water])),
              row("Field, measured blanks", na.omit(f$particle_count)),
              row("Field, recorded type only",
                  f$particle_count[grepl("field blank", f$recorded_types) & !is.na(f$recorded_types)]),
              row("Field, same nine IDs as January", f$particle_count[f$id %in% original_measured]),
              row("Lab procedural, separate stages", p$particle_count),
              row("Lab procedural, final stage only on 7 Feb", p$particle_count[!(feb & pre)]),
              row("Lab procedural, 7 Feb stages combined",
                  c(p$particle_count[!feb], sum(p$particle_count[feb]))))
  }))
  list(blank_results = results, field_blanks = bind_rows(field, .id = "export"),
       lab_procedural_blanks = bind_rows(procedural, .id = "export"))
}

scan_inventory <- function(raw, river) {
  summarize_scans <- function(d) {
    d |> summarise(records = n(), nonplastic = sum(material_class %in% NONPLASTICS),
                    minerals = sum(material_class == "mineral", na.rm = TRUE),
                    organic = sum(material_class == "organic matter", na.rm = TRUE),
                    plastic_any = sum(plastic), plastic_qc_window = sum(eligible),
                    scan_labels = collapse_ids(sample_id), client_ids = collapse_ids(id), .by = scan_key)
  }
  scopes <- list("All exports" = raw, "57 river samples" = river)
  bind_rows(lapply(names(scopes), function(scope) {
    counts <- lapply(scopes[[scope]], summarize_scans)
    full_join(counts$January, counts$June, by = "scan_key", suffix = c("_jan", "_jun")) |>
      mutate(scope, presence = case_when(is.na(records_jan) ~ "June only",
                                         is.na(records_jun) ~ "January only", TRUE ~ "Shared"),
             across(where(is.numeric), ~coalesce(.x, 0L)), .before = 1)
  }))
}

# Build candidate pairs in neighboring 25-um grid cells. Match one-to-one,
# maximizing the number of pairs first, then agreement in position and length.
# Polymer labels, reported particle IDs and QC do not enter the assignment.
geometry_pairs <- function(old, new, tolerance = 25, length_tolerance = 25) {
  coords <- function(d) {
    d |> transmute(row = row_number(), scan_key = toupper(sample_id), x = centroid_x, y = centroid_y,
                   length_um = max_length_um, gx = floor(x / 25), gy = floor(y / 25)) |>
      filter(is.finite(x), is.finite(y), is.finite(length_um))
  }
  a <- coords(old)
  b <- coords(new)
  offsets <- expand.grid(dx = -1:1, dy = -1:1)
  expanded <- bind_rows(lapply(seq_len(nrow(offsets)), function(i) {
    mutate(a, gx = gx + offsets$dx[i], gy = gy + offsets$dy[i])
  }))
  edges <- inner_join(expanded, b, by = c("scan_key", "gx", "gy"),
                      suffix = c("_jan", "_jun"), relationship = "many-to-many") |>
    mutate(distance = sqrt((x_jan - x_jun)^2 + (y_jan - y_jun)^2),
           length_delta = abs(length_um_jan - length_um_jun)) |>
    filter(distance <= tolerance, length_delta <= length_tolerance)
  edges <- edges |>
    mutate(candidates = n(), .by = row_jan) |>
    mutate(reverse_candidates = n(), .by = row_jun)
  if (nrow(edges) == 0L) return(edges)
  left <- sort(unique(edges$row_jan))
  right <- sort(unique(edges$row_jun))
  n_left <- length(left)
  graph <- igraph::make_bipartite_graph(
    types = c(rep(FALSE, n_left), rep(TRUE, length(right))),
    edges = as.vector(rbind(match(edges$row_jan, left), n_left + match(edges$row_jun, right))))
  quality_cost <- edges$distance / max(tolerance, 1) + edges$length_delta / max(length_tolerance, 1)
  assignment <- igraph::max_bipartite_match(graph, weights = 2 * n_left + 1 - quality_cost)$matching
  chosen <- tibble(row_jan = left, row_jun = right[assignment[seq_len(n_left)] - n_left])
  semi_join(edges, chosen, by = c("row_jan", "row_jun"), na_matches = "never")
}

scan_diagnostics <- function(inputs) {
  inventory <- scan_inventory(inputs$raw, inputs$river)
  totals <- inventory |>
    summarise(scans = n(), across(matches("^(records|nonplastic|minerals|organic|plastic).*_(jan|jun)$"), sum),
              .by = c(scope, presence))
  cohort <- filter(inventory, scope == "57 river samples")
  a <- inputs$river$January
  b <- inputs$river$June
  # Pair shared scans separately to keep the weighted matching graphs small.
  a_scans <- split(a, a$scan_key)
  b_scans <- split(b, b$scan_key)
  loss <- bind_rows(lapply(c("Within one pixel and 25 um in length", "Exact centroid and length",
                            "Within one pixel, no length restriction"), function(rule) {
    eps <- if (rule == "Exact centroid and length") 0.000001 else 25
    length_tol <- if (rule == "Within one pixel, no length restriction") Inf else eps
    shared <- bind_rows(lapply(intersect(names(a_scans), names(b_scans)), function(scan) {
      old <- a_scans[[scan]]
      new <- b_scans[[scan]]
      pairs <- geometry_pairs(old, new, eps, length_tol)
      x <- old[pairs$row_jan, ]
      y <- new[pairs$row_jun, ]
      tibble(
        unmatched_on_shared_scans_jan = sum(old$eligible) - sum(x$eligible),
        unmatched_on_shared_scans_jun = sum(new$eligible) - sum(y$eligible),
        plastic_to_nonplastic_jan = sum(x$eligible & !y$plastic),
        nonplastic_to_plastic_jun = sum(y$eligible & !x$plastic),
        plastic_to_mineral = sum(x$eligible & y$material_class %in% "mineral"),
        plastic_to_organic = sum(x$eligible & y$material_class %in% "organic matter"),
        mineral_to_plastic = sum(y$eligible & x$material_class %in% "mineral"),
        organic_to_plastic = sum(y$eligible & x$material_class %in% "organic matter"),
        plastic_changed_qc_jan = sum(x$eligible & y$plastic & !y$qc),
        plastic_changed_qc_jun = sum(y$eligible & x$plastic & !x$qc),
        plastic_changed_window_jan = sum(x$eligible & y$plastic & y$qc & !y$window),
        plastic_changed_window_jun = sum(y$eligible & x$plastic & x$qc & !x$window),
        eligible_both = sum(x$eligible & y$eligible),
        eligible_both_same_class = sum((x$eligible & y$eligible) & x$material_class == y$material_class),
        geometry_pairs = nrow(pairs),
        pairs_same_material_class = sum(x$material_class == y$material_class, na.rm = TRUE),
        pairs_with_one_candidate_each = sum(pairs$candidates == 1 & pairs$reverse_candidates == 1))
    })) |> summarise(across(everything(), sum))
    bind_cols(tibble(rule,
                     unshared_scan_jan = sum(cohort$plastic_qc_window_jan[cohort$presence == "January only"]),
                     unshared_scan_jun = sum(cohort$plastic_qc_window_jun[cohort$presence == "June only"])), shared)
  }))
  for (suffix in c("_jan", "_jun")) {
    total <- rowSums(select(loss, ends_with(suffix))) + loss$eligible_both
    expected <- sum(cohort[[paste0("plastic_qc_window", suffix)]])
    stopifnot(all(total == expected))
  }
  composition <- function(scopes, key) {
    bind_rows(lapply(names(scopes), function(scope) {
      counts <- lapply(scopes[[scope]], function(d) {
        d |> summarise(records = n(), plastic_qc_window = sum(eligible), .by = all_of(key))
      })
      full_join(counts$January, counts$June, by = key, suffix = c("_jan", "_jun")) |>
        mutate(scope, presence = case_when(is.na(records_jan) ~ "June only",
          is.na(records_jun) ~ "January only", TRUE ~ "Shared"),
          across(where(is.numeric), ~coalesce(.x, 0L)), .before = 1)
    }))
  }
  scopes <- list("All exports" = inputs$raw, "57 river samples" = inputs$river)
  shared_balance <- filter(cohort, presence == "Shared") |>
    mutate(record_delta = records_jun - records_jan,
           count_delta_at_january_eligible_fraction = record_delta * plastic_qc_window_jan / records_jan,
           count_delta_from_eligible_fraction = plastic_qc_window_jun - plastic_qc_window_jan -
             count_delta_at_january_eligible_fraction) |>
    select(scan_key, record_delta, count_delta_at_january_eligible_fraction, count_delta_from_eligible_fraction)
  list(scan_inventory = inventory, scan_totals = totals, particle_loss = loss,
       scan_record_rate_balance = shared_balance,
       material_classes = composition(scopes, "material_class"),
       library_names = composition(scopes, "max_cor_name"))
}

verification_diagnostics <- function(raw) {
  dir <- "data_output/manuscript/revision2"
  sheet <- read.csv(file.path(dir, "verification_sheet.csv"))
  key <- read.csv(file.path(dir, "verification_key.csv"))
  stopifnot(nrow(sheet) == 270L, !anyDuplicated(key[c("sample_id", "particle_id", "river_sample_id")]))
  sheet <- left_join(sheet, select(key, sample_id, particle_id, river_sample_id, material_class),
                     by = c("sample_id", "particle_id", "river_sample_id"), relationship = "one-to-one")
  stopifnot(!anyNA(sheet$material_class))
  old <- rename(sheet, max_length_um = length_um)
  new <- filter(raw, scan_key %in% toupper(old$sample_id))
  bind_rows(lapply(c(12.5, 25, 50), function(length_tol) {
    pairs <- geometry_pairs(old, new, 25, length_tol)
    matched_rows <- new[pairs$row_jun, ]
    same <- matched_rows$material_class == old$material_class[pairs$row_jan]
    tibble(position_tolerance_um = 25, length_tolerance_um = length_tol,
           sheet_particles = nrow(sheet), no_centroid = sum(!is.finite(old$centroid_x) |
                                                              !is.finite(old$centroid_y)),
           exact_scan_position_length = sum(pairs$distance == 0 & pairs$length_delta < .01),
           matched = nrow(pairs), one_candidate_each = sum(pairs$candidates == 1 & pairs$reverse_candidates == 1),
           still_plastic = sum(matched_rows$plastic),
           plastic_same_class = sum(matched_rows$plastic & same, na.rm = TRUE),
           same_class_qc_window = sum(matched_rows$eligible & same, na.rm = TRUE))
  }))
}

threshold_diagnostics <- function(river, samples) {
  bind_rows(lapply(c(.66, .70, .75, .80), function(cutoff) {
    retained <- filter(river, eligible, max_cor_val > cutoff)
    conc <- count_samples(retained, samples)
    shares <- summarise(retained, share = mean(material_class == POLYAMIDE), .by = id)
    tibble(correlation_strictly_greater_than = cutoff, particles = nrow(retained),
           mean_L = mean(conc$conc_L), median_L = median(conc$conc_L),
           n_samples_with_composition = nrow(shares), mean_sample_polyamide_share = mean(shares$share))
  }))
}

separation_diagnostics <- function(river) {
  counts <- river |>
    mutate(stage = str_extract(sample_id, "PreDS|Pst[0-9]*DS"),
           container = str_extract(sample_id, "^MBMS_[0-9]+")) |>
    filter(!is.na(stage), !is.na(container)) |>
    summarise(scans = n_distinct(sample_id), records = n(), particles = sum(eligible),
              polyamides = sum(eligible & material_class == POLYAMIDE), .by = c(id, container, stage)) |>
    mutate(phase = if_else(stage == "PreDS", "PreDS", "PostDS"))
  paired <- function(key, label) {
    counts |> filter(n_distinct(phase) == 2L, .by = all_of(key)) |>
      summarise(sample_ids = collapse_ids(id), containers = collapse_ids(container),
                scans = sum(scans), particles = sum(particles), polyamides = sum(polyamides),
                .by = all_of(c(key, "phase"))) |>
      mutate(group = label, group_id = .data[[key]],
             polyamide_percent = if_else(particles > 0, 100 * polyamides / particles, NA_real_)) |>
      select(group, group_id, sample_ids, containers, phase, scans, particles, polyamides, polyamide_percent)
  }
  list(separation_inventory = counts,
       separation_pairs = bind_rows(paired("id", "Sample"), paired("container", "Container")))
}

library_diagnostics <- function(d, metadata) {
  name_group <- function(x) {
    nylon <- grepl("nylon|poly[ _-]*amid", x, ignore.case = TRUE)
    acrylamide <- grepl("acrylamide", x, ignore.case = TRUE)
    case_when(is.na(x) ~ "Missing", nylon & acrylamide ~ "Both",
              nylon ~ "Nylon or polyamide only", acrylamide ~ "Acrylamide only", TRUE ~ "Neither")
  }
  d |> filter(eligible, material_class == POLYAMIDE) |>
    mutate(literal_name_group = name_group(max_cor_name),
           identifier_format = case_when(is.na(max_cor_name) ~ "Missing",
                                         grepl("^[[:xdigit:]]{32}$", max_cor_name) ~ "32 hex characters",
                                         TRUE ~ "Other")) |>
    count(literal_name_group, identifier_format, max_cor_name, name = "particles") |>
    left_join(metadata, by = "max_cor_name", relationship = "many-to-one") |>
    mutate(metadata_name_group = name_group(spectrum_identity))
}

lattice_diagnostics <- function(raw, river) {
  bind_rows(lapply(list("All exports" = raw, "57 rivers, all detected lengths" = river,
                        "57 rivers, QC plastics in window" = filter(river, eligible)), function(d) {
    x <- d$max_length_um[is.finite(d$max_length_um) & d$max_length_um > 0]
    tab <- lattice_measurement(x)
    tibble(records = length(x), axial_multiples = sum(abs(x / 25 - round(x / 25)) < .00001),
           matches_pixel_geometry = sum(tab$n[tab$matches_center_diameter_plus_pixel]),
           unique_lengths = nrow(tab), off_lattice_lengths = sum(!tab$matches_center_diameter_plus_pixel))
  }), .id = "scope")
}

slope_diagnostics <- function(parts, samples, conc) {
  detected <- size_limits(parts)
  keep <- filter(parts, in_limits(length_um, detected))
  redetected <- count_samples(keep, samples)
  limits <- tibble(lower_um = detected[1], upper_exclusive_um = detected[2],
                   particles = nrow(keep), mean_L = mean(redetected$conc_L))
  groups <- c(setNames(list(parts), PSD_POOLED), split(parts, parts$river))
  fit <- psd_fit_groups(groups, "length_um", list(all = FIXED_WINDOW), shapes = "all")
  bootstrap <- psd_date_bootstrap(conc)
  totals <- psd_date_totals(parts, "length_um", FIXED_WINDOW, bootstrap)
  draws <- psd_slope_draws(totals, FIXED_WINDOW, bootstrap)
  continuous <- bind_cols(fit, psd_cluster_intervals(draws$slopes, draws$n_dates))
  support <- lattice_support(lattice_measurement(parts$length_um)$length_um)
  study <- lattice_study_window(parts, samples, support, FIXED_WINDOW, "atom_interval")
  interval <- bind_rows(lapply(names(study$fits), function(river) {
    shrink <- if (river == PSD_POOLED) NA_real_ else study$pool$slopes[river, ]
    lattice_slope_table(study$fits[[river]], study$spec, FIXED_WINDOW, river, "all", "weighted",
                        shrink, study$pool$tau2[1])
  }))
  list(size_limits = limits, slopes_continuous = continuous, slopes_lattice = interval,
       slope_heterogeneity = lattice_heterogeneity(parts, study))
}

population_diagnostics <- function(parts, conc) {
  fits <- effect_concentration_models(conc)
  set.seed(SOURCE_SEED)
  d <- source_particles(parts, FIXED_WINDOW)
  x <- source_date_counts(d)
  y <- source_features(d, x)
  clusters <- source_clustering(x)
  type_tests <- bind_rows(clusters$tests,
    source_permanova(hellinger(x$counts), x$meta, "polymer and shape"),
    source_permanova(y, x$meta, "polymer, shape and size"),
    source_forest(y, droplevels(x$meta$river)), source_power(x)) |>
    mutate(n_dates = nrow(x$counts), n_particles = sum(x$counts))
  list(concentration_effects = effect_ratio_table(fits$estimates),
       concentration_power = effect_power_table(fits),
       concentration_equivalence = effect_equivalence_table(fits$estimates),
       particle_type_tests = type_tests,
       particle_type_models = source_mixed_models(d),
       polymer_shares = d |> summarise(records = n(), scaled = sum(aliquot_factor), .by = polymer) |>
         mutate(raw_share = records / sum(records), scaled_share = scaled / sum(scaled)) |>
         arrange(desc(scaled_share)))
}

extra_samples <- function(inputs) {
  requested <- c("CRR20250313SS", "SRR20250314SD")
  extra <- tibble(id = requested) |>
    left_join(select(read_river_samples(), id, aliquot_factor), by = "id")
  bind_rows(lapply(names(inputs$raw), function(export) {
    raw <- filter(inputs$raw[[export]], sample_type == "river water")
    base <- inputs$conc[[export]]
    hit <- raw |> filter(id %in% requested) |>
      summarise(records = n(), scans = collapse_ids(sample_id), particles = sum(eligible),
                scan_factor = if (n_distinct(sample_prop) == 1L) 1 / first(sample_prop) else NA_real_,
                .by = id)
    details <- extra |> left_join(hit, by = "id") |>
      mutate(factor_used = coalesce(aliquot_factor, scan_factor), records = coalesce(records, 0L),
             included = records > 0 & is.finite(factor_used),
             conc_L = particles * factor_used / SAMPLE_VOLUME_L,
             mean_without_L = mean(base$conc_L),
             mean_with_this_sample_L = if_else(included, (sum(base$conc_L) + conc_L) /
                                                (nrow(base) + 1L), NA_real_))
    all <- filter(details, included)
    mutate(details, export, n_with_all_available = nrow(base) + nrow(all),
           mean_with_all_available_L = mean(c(base$conc_L, all$conc_L)), .before = 1)
  }))
}

transport_treatments <- function(inputs, blank_results) {
  bind_rows(lapply(names(inputs$conc), function(export) {
    d <- inputs$conc[[export]]
    post <- inputs$post[[export]]
    f <- filter(blank_results, .data$export == .env$export)
    blank_set <- if (export == "January") "Field, measured blanks" else "Field, all 22"
    field <- filter(f, set == blank_set)
    seasons <- paste("Season", seq_along(FLUX_START))
    date_means <- flux_cq_data(d, inputs$gauges, inputs$periods)
    fit <- lm(log_conc ~ 0 + river + log_q, data = date_means)
    flow <- tibble::as_tibble_row(setNames(unname(coef(summary(fit))["log_q", ]),
                                           c("log_flow_slope", "se", "t", "p")))
    rows <- bind_rows(lapply(seq_along(seasons), function(i) {
      hours <- lapply(inputs$gauges, function(g) g$hourly[[i]])
      volume <- flux_volume(hours)
      season_name <- seasons[i]
      s <- filter(d, season == season_name)
      constant <- function(values) sum(tapply(values, factor(s$river, names(volume)), mean) * volume)
      uncorrected <- constant(s$conc_L)
      post_with_zeros <- coalesce(post$conc_L[match(s$id, post$id)], 0)
      early <- filter(inputs$flux, .data$export == .env$export, season == season_name, river == "Total",
                      scenario == "Without scans before density separation")$particles
      tibble(season = season_name, volume_L = sum(volume),
             samples_all_scans = nrow(s), samples_without_pre_ds = sum(post$season == season_name),
             mean_all_scans_L = mean(s$conc_L), mean_without_pre_ds_L = mean(post$conc_L[post$season == season_name]),
             constant_particles = uncorrected, constant_without_pre_ds_particles = early,
             constant_without_pre_ds_missing_as_zero_particles = constant(post_with_zeros),
             blank_subtracted_particles = uncorrected - field$mean_blank_L * sum(volume),
             below_mda_zero_particles = constant(if_else(s$conc_L < field$mda_L, 0, s$conc_L)),
             below_mda_at_limit_particles = constant(if_else(s$conc_L < field$mda_L, field$mda_L, s$conc_L)),
             recovery_70pct_particles = uncorrected / .70, recovery_60pct_particles = uncorrected / .60)
    }))
    bind_cols(mutate(rows, export, .before = 1), flow[rep(1, nrow(rows)), ])
  }))
}

run_diagnostics <- function() {
  inputs <- check_inputs()
  blank <- blank_diagnostics(inputs)
  measured <- filter(blank$blank_results, set == "Field, measured blanks")
  stopifnot(identical(measured$n_blanks, c(9L, 22L)),
            identical(round(measured$mda_L, 3), c(.402, .159)),
            identical(inputs$headline$particles, c(3085L, 1358L)))
  # Cross-check the independently integrated January totals against the R3 exports.
  reference <- read.csv("data_output/manuscript/revision2/flux_season_summary.csv")
  baseline <- filter(inputs$flux, export == "January", season == "Season 1", river == "Total")
  stopifnot(isTRUE(all.equal(baseline$particles, reference$particles[match(baseline$scenario, reference$scenario)],
                            tolerance = 1e-9)))
  headline <- inputs$headline |> select(-field_blanks, -mda_L, -n_below_mda) |>
    left_join(select(measured, export, field_blanks = n_blanks, mda_L, n_below_mda = n_below), by = "export")
  print(headline, width = Inf)
  scan <- scan_diagnostics(inputs)
  verification <- verification_diagnostics(inputs$raw$June)
  metadata_path <- Sys.getenv("NEW_EXPORT_FTIR_METADATA")
  metadata <- tibble(max_cor_name = character(), spectrum_identity = character(),
                     library_material_class = character())
  if (nzchar(metadata_path)) {
    metadata <- as_tibble(readRDS(metadata_path)) |>
      distinct(max_cor_name = sample_name, spectrum_identity, library_material_class = material_class)
  }
  by_export <- lapply(names(inputs$raw), function(export) {
    raw <- inputs$raw[[export]]
    river <- inputs$river[[export]]
    samples <- inputs$samples
    parts <- read_river_particles(samples, EXPORT_FILES[[export]])
    stopifnot(nrow(parts) == sum(river$plastic & river$qc))
    c(list(correlation_cutoffs = threshold_diagnostics(river, samples),
           lattice_measurements = lattice_diagnostics(raw, river),
           polyamide_library_names = library_diagnostics(river, metadata)),
      separation_diagnostics(river),
      slope_diagnostics(parts, samples, inputs$conc[[export]]),
      population_diagnostics(parts, inputs$conc[[export]]))
  })
  names(by_export) <- names(inputs$raw)
  pieces <- lapply(names(by_export$January), function(table) {
    bind_rows(lapply(by_export, `[[`, table), .id = "export")
  })
  names(pieces) <- names(by_export$January)
  separation <- bind_rows(lapply(names(inputs$conc), function(export) {
    d <- inputs$conc[[export]]
    post <- inputs$post[[export]]
    tibble(export, samples_all_scans = nrow(d), samples_without_pre_ds = nrow(post),
           missing_after_excluding_pre_ds = collapse_ids(setdiff(d$id, post$id)),
           mean_all_scans_L = mean(d$conc_L), mean_without_pre_ds_L = mean(post$conc_L),
           mean_without_pre_ds_missing_as_zero_L = sum(post$conc_L) / nrow(d))
  }))
  tables <- c(list(headline = headline, seasonal_flux = inputs$flux, sample_concentrations = bind_rows(inputs$conc, .id = "export"),
                   extra_samples = extra_samples(inputs), separation_means = separation,
                   transport_treatments = transport_treatments(inputs, blank$blank_results),
                   verification_aggregate = verification), blank, scan, pieces)
  dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
  for (name in names(tables)) {
    readr::write_csv(tables[[name]], file.path(OUT, paste0(name, ".csv")), na = "")
  }
  invisible(tables)
}

if (sys.nframe() == 0L) {
  elapsed <- system.time(tables <- run_diagnostics())[["elapsed"]]
  cat(sprintf("Wrote %d diagnostic CSVs in %.1f seconds.\n", length(tables), elapsed))
}

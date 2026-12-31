# River microplastic concentrations and composition for manuscript Figures 2–4.
source("R/river_data.R")

RIVER_BLANK_TYPES <- c("field blank", "lab blank")
RIVER_RAW_WINDOW <- c(lo = 50, hi = 500)
RIVER_LARGE_WINDOW <- c(lo = 500, hi = 5000)
RIVER_PLOT_POLYMERS <- c(
  "poly(propylene)" = "polypropylene",
  "poly(ethylene)" = "polyethylene",
  "polystyrenes (polyphenylethylenes, -methylstyrene)" = "polystyrene",
  "poly(acrylamide/amid)s" = "polyamide",
  "poly(esters/ethers/diglycidylethers/terephthalates)s" = "polyester / PET"
)

river_window_label <- function(lim, right_open = FALSE) {
  if (right_open) return(sprintf("%g to <%g \u00b5m", lim[["lo"]], lim[["hi"]]))
  sprintf("%g\u2013%g \u00b5m", lim[["lo"]], lim[["hi"]])
}

read_large_river_samples <- function(path = "data_input/Opt_micro_all_cut.rds") {
  readRDS(path) |>
    filter(sample_type == "river water",
           !(Sample_ID == "CRR20240124LS" & Total_Fibers == 0 &
               Total_Fragments == 0 & Total_Films == 0 & Total_Nurdles == 0)) |>
    transmute(
      original_id = Sample_ID,
      id = sub("PRR20240209", "PRR20240208", Sample_ID),
      id = recode(id, "SRR20240205LD_2" = "SRR20240205LD",
                  "CRR20240506LS_2" = "CRR20240506LS"),
      river = sample_location,
      depth = if_else(endsWith(id, "S"), "surface", "subsurface"),
      observed_particles = Total_Count
    ) |>
    add_sample_info()
}

river_large_variants <- function(rows) {
  # The named variant also includes the May 6 Carmel split confirmed by Matt Savoca.
  # The CSV retains its historical column names for downstream readers.
  named_ids <- c("SLR20240122LS", "SRR20240205LD", "CRR20240506LS")
  sum_samples <- function(x) {
    x |>
      group_by(id, river, depth, date) |>
      summarise(observed_particles = sum(observed_particles), .groups = "drop")
  }
  add_concentration <- function(x) mutate(x, conc_L = observed_particles / SAMPLE_VOLUME_L)
  all <- add_concentration(sum_samples(rows))
  named <- bind_rows(sum_samples(filter(rows, id %in% named_ids)),
                     select(filter(rows, !id %in% named_ids), -original_id)) |>
    add_concentration()
  duplicates <- rows |>
    group_by(river, depth, id) |>
    filter(n() > 1L) |>
    summarise(original_ids = paste(original_id, collapse = " | "),
              row_counts = paste(observed_particles, collapse = " | "),
              source_rows = n(), observed_particles = sum(observed_particles),
              .groups = "drop") |>
    mutate(n_all_merged = 1L, n_two_named_merged = if_else(id %in% named_ids, 1L, source_rows),
           changes_variant = n_all_merged != n_two_named_merged)
  list(all = all, named = named, duplicates = duplicates)
}

river_table1 <- function(samples, large) {
  small <- samples |>
    group_by(river, depth) |>
    summarise(n_small = n(), small_median_L = median(conc_L),
              small_p25_L = quantile(conc_L, .25), small_p75_L = quantile(conc_L, .75),
              .groups = "drop")
  large_summary <- function(dat, suffix = "") {
    dat |>
      group_by(river, depth) |>
      summarise(n_large = n(), large_observed_particles = sum(observed_particles),
                large_median_L = median(conc_L), large_p25_L = quantile(conc_L, .25),
                large_p75_L = quantile(conc_L, .75), .groups = "drop") |>
      rename_with(\(x) paste0(x, suffix), -c(river, depth))
  }
  small |>
    full_join(large_summary(large$all), by = c("river", "depth")) |>
    full_join(large_summary(large$named, "_two_named_merged"), by = c("river", "depth")) |>
    mutate(small_to_large_median_ratio = if_else(large_median_L > 0,
                                                small_median_L / large_median_L, NA_real_)) |>
    arrange(river, match(depth, c("surface", "subsurface")))
}

river_particle_counts <- function(particles) {
  count(particles, sample_type, id, polymer, name = "observed_particles") |>
    left_join(distinct(particles, sample_type, id, aliquot_factor),
              by = c("sample_type", "id"), relationship = "many-to-one") |>
    mutate(extrapolated_particles = observed_particles * aliquot_factor) |>
    select(-aliquot_factor)
}

river_blank_id <- function(id) {
  sub("_(lft|rt|[12]of2)$", "", id, ignore.case = TRUE)
}

river_campaign_blank <- function(id) {
  grepl("^(CRR|SLR|SRR|PRR)", id)
}

river_blank_inventory <- function(main, raw, main_counts, raw_counts) {
  totals <- function(blanks, counts) {
    counts |>
      group_by(sample_type, id) |>
      summarise(plastic_count = sum(observed_particles), .groups = "drop") |>
      right_join(blanks, by = c("sample_type", "id")) |>
      mutate(plastic_count = coalesce(plastic_count, 0), present = TRUE)
  }
  full_join(totals(main, main_counts), totals(raw, raw_counts),
            by = c("sample_type", "id"), suffix = c("_main", "_raw")) |>
    transmute(id, type = if_else(str_detect(id, "LFB"), "lab-fortified blank", sample_type),
              in_main_basis = coalesce(present_main, FALSE), in_raw_basis = coalesce(present_raw, FALSE),
              used = type %in% RIVER_BLANK_TYPES,
              reason = case_when(!used ~ "Lab-fortified spike-recovery blank",
                                 !in_main_basis ~ "No particle records",
                                 !in_raw_basis ~ "Absent from laboratory summary",
                                 TRUE ~ "Present in both bases"),
              plastic_count_main, plastic_count_raw,
              is_river_campaign = type == "field blank" & river_campaign_blank(id)) |>
    arrange(type, id)
}

read_river_concentration_bases <- function(
    summary_path = "data_input/Part_dets_summ_final.rds",
    particle_path = river_particle_path()) {
  samples <- read_river_samples(summary_path)
  particles <- read_river_particles(samples, particle_path)
  lim <- river_analysis_limits(particles)

  raw <- read_river_records(summary_path) |>
    mutate(id = fix_sample_id(Client_ID_MSSupdate), polymer = material_class) |>
    filter((sample_type == "river water" & sample_or_blank == "sample" &
              !str_detect(id, "Blank") & id %in% samples$id) |
             (sample_type %in% RIVER_BLANK_TYPES & sample_or_blank == "blank")) |>
    mutate(id = if_else(sample_type %in% RIVER_BLANK_TYPES, river_blank_id(id), id))
  raw_blanks <- raw |> filter(sample_type %in% RIVER_BLANK_TYPES) |> distinct(sample_type, id)
  raw_counts <- raw |>
    filter(material_simple == "plastic") |>
    group_by(sample_type, id, polymer) |>
    summarise(observed_particles = sum(count), extrapolated_particles = sum(extrap_count),
              .groups = "drop")

  # Match normalized scan IDs to the summary when possible, then use the named blank.
  blank_records <- read_river_records(particle_path) |>
    filter(sample_type %in% RIVER_BLANK_TYPES) |>
    mutate(scan_id = river_blank_id(sample_id),
           client_blank_id = river_blank_id(Client_ID_MSSupdate)) |>
    group_by(sample_type, scan_id) |>
    mutate(id = coalesce(first(client_blank_id[grepl("LFB", client_blank_id)]),
                         if_else(scan_id %in% raw_blanks$id, scan_id, NA_character_),
                         first(client_blank_id, na_rm = TRUE), scan_id),
           polymer = material_class, aliquot_factor = 1) |>
    ungroup()
  main_blanks <- distinct(blank_records, sample_type, id)
  qc_blanks <- blank_records |>
    filter(!material_class %in% c("mineral", "organic matter"))
  qc_blanks <- qc_blanks[spectra_qc_pass(qc_blanks), ]
  assert_spectra_qc(qc_blanks)
  main_particles <- filter(particles, in_limits(length_um, lim))
  main_counts <- bind_rows(
    mutate(main_particles, sample_type = "river water"),
    filter(qc_blanks, in_limits(max_length_um, lim))
  ) |> river_particle_counts()
  blank_inventory <- river_blank_inventory(main_blanks, raw_blanks, main_counts, raw_counts)
  used_ids <- blank_inventory$id[blank_inventory$used]

  list(
    lim = lim, particles = particles, blank_inventory = blank_inventory,
    main = list(
      samples = sample_concentrations(particles, samples, lim) |>
        mutate(observed_particles = n_window,
               extrapolated_particles = n_window * aliquot_factor, volume_L = SAMPLE_VOLUME_L),
      blanks = filter(main_blanks, id %in% used_ids),
      counts = filter(main_counts, sample_type == "river water" | id %in% used_ids),
      shapes = main_particles,
      shape_source = "QC-passed records inside the detection limits",
      window = lim, right_open = TRUE
    ),
    raw = list(
      samples = samples |>
        mutate(observed_particles = count_raw, extrapolated_particles = extrap_raw,
               conc_L = conc_raw_L, volume_L = SAMPLE_VOLUME_L),
      blanks = filter(raw_blanks, id %in% used_ids),
      counts = filter(raw_counts, sample_type == "river water" | id %in% used_ids),
      # The raw summary is aggregated by polymer and does not contain shape.
      shapes = filter(particles, in_limits(length_um, RIVER_RAW_WINDOW)),
      shape_source = "QC-passed records in the nominal raw window (shape proxy)",
      window = RIVER_RAW_WINDOW, right_open = FALSE
    )
  )
}

river_sample_bootstrap <- function(values, B) {
  weights <- rmultinom(B, nrow(values), rep(1, nrow(values))) / nrow(values)
  crossprod(values, weights)
}

river_bootstrap_intervals <- function(draws) {
  t(apply(draws, 1L, quantile, probs = c(.025, .975), names = FALSE))
}

river_summary_groups <- function(samples, summarize_group, by_season = FALSE) {
  groups <- list(overall = list(Overall = samples), river = split(samples, samples$river, drop = TRUE))
  if (by_season) groups$season <- split(samples, samples$season, drop = TRUE)
  bind_rows(lapply(groups, \(x) bind_rows(lapply(x, summarize_group), .id = "group")),
            .id = "grouping")
}

river_concentration_summary <- function(samples, B = 10000L, seed = 123L) {
  withr::with_seed(seed, river_summary_groups(samples, function(x) {
    ci <- river_bootstrap_intervals(river_sample_bootstrap(as.matrix(x$conc_L), B))
    quartiles <- quantile(x$conc_L, c(.25, .75), names = FALSE)
    tibble(n_samples = nrow(x), observed_particles = sum(x$observed_particles),
           extrapolated_particles = sum(x$extrapolated_particles), volume_L = sum(x$volume_L),
           mean_L = mean(x$conc_L), mean_ci_low_L = ci[1, 1], mean_ci_high_L = ci[1, 2],
           median_L = median(x$conc_L), p25_L = quartiles[1], p75_L = quartiles[2],
           iqr_L = diff(quartiles), percent_above_1_L = 100 * mean(x$conc_L > 1))
  }, by_season = TRUE))
}

river_concentration_anova <- function(samples) {
  if (any(!is.finite(samples$conc_L) | samples$conc_L < 0)) {
    stop("ANOVA requires finite, nonnegative concentrations.")
  }
  model <- lm(log10(conc_L) ~ river + season + depth,
              data = filter(samples, conc_L > 0) |>
                mutate(river = factor(river, levels = RIVERS),
                       season = factor(season, levels = c("Season 1", "Season 2")),
                       depth = factor(depth, levels = c("subsurface", "surface"))),
              contrasts = list(river = contr.treatment(RIVERS),
                               season = contr.treatment(c("Season 1", "Season 2")),
                               depth = contr.treatment(c("subsurface", "surface"))),
              na.action = na.fail)
  cf <- summary(model)$coefficients
  ci <- confint(model)
  coefficients <- tibble(term = rownames(cf), estimate = cf[, 1], std_error = cf[, 2],
                         t = cf[, 3], p = cf[, 4], ci_low = ci[, 1], ci_high = ci[, 2],
                         reference_river = "San Lorenzo", reference_season = "Season 1",
                         reference_depth = "subsurface")
  list(anova = river_anova_table(model, samples), anova_coefficients = coefficients)
}

river_anova_table <- function(model, samples) {
  zeros <- samples$id[samples$conc_L == 0]
  status <- if (length(zeros)) "Fit on positive concentrations only" else "Complete"
  s <- summary(model)
  f_stat <- s$fstatistic
  a <- car::Anova(model, type = "II")
  terms <- setdiff(rownames(a), "Residuals")
  bind_rows(
    tibble(term = "overall", df = f_stat[[2L]], f = f_stat[[1L]],
           p = pf(f_stat[[1L]], f_stat[[2L]], f_stat[[3L]], lower.tail = FALSE), r2 = s$r.squared),
    tibble(term = terms, df = a[terms, "Df"], f = a[terms, "F value"],
           p = a[terms, "Pr(>F)"], r2 = NA_real_)
  ) |>
    mutate(df_residual = df.residual(model), n_samples = nrow(samples), n_model = nobs(model),
           n_zero = length(zeros), zero_ids = paste(zeros, collapse = " | "), status = status)
}

river_date_averaged_anova <- function(samples) {
  dates <- samples |>
    group_by(river, date, season) |>
    summarise(conc_L = mean(conc_L), .groups = "drop") |>
    mutate(id = paste(river, date))
  model <- lm(log10(conc_L) ~ river + season, data = dates, subset = conc_L > 0,
              na.action = na.fail)
  river_anova_table(model, dates)
}

river_polymer_matrices <- function(basis) {
  # The inventory includes zero-count blanks and river samples. Zero rows are
  # retained for count and subtraction summaries, but have no composition.
  inventory <- bind_rows(transmute(basis$samples, sample_type = "river water", id),
                         basis$blanks)
  polymers <- sort(unique(basis$counts$polymer))
  lapply(setNames(c("river water", RIVER_BLANK_TYPES), c("river water", RIVER_BLANK_TYPES)),
         function(type) {
           ids <- inventory$id[inventory$sample_type == type]
           counts <- filter(basis$counts, sample_type == type)
           counts_matrix <- matrix(0, length(ids), length(polymers), dimnames = list(ids, polymers))
           idx <- cbind(match(counts$id, ids), match(counts$polymer, polymers))
           counts_matrix[idx] <- counts$observed_particles
           counts_matrix
         })
}

river_polymer_proportions <- function(counts) {
  nonempty <- rowSums(counts) > 0
  counts[nonempty, , drop = FALSE] / rowSums(counts)[nonempty]
}

river_polymer_bootstrap <- function(matrices, B = 10000L, seed = 123L) {
  proportions <- lapply(matrices, river_polymer_proportions)
  draws <- withr::with_seed(seed, lapply(proportions, river_sample_bootstrap, B = B))
  composition <- bind_rows(lapply(names(matrices), function(type) {
    x <- matrices[[type]]
    props <- proportions[[type]]
    pooled <- colSums(x)
    ci <- 100 * river_bootstrap_intervals(draws[[type]])
    tibble(sample_type = type, polymer = names(pooled), pooled_count = as.numeric(pooled),
           pooled_percent = 100 * unname(pooled) / sum(pooled),
           mean_percent = 100 * unname(colMeans(props)),
           ci_low_percent = ci[, 1], ci_high_percent = ci[, 2],
           n_samples = nrow(x), n_composition = nrow(props), n_zero = nrow(x) - nrow(props)) |>
      arrange(desc(mean_percent), polymer)
  }))
  differences <- bind_rows(lapply(RIVER_BLANK_TYPES, function(type) {
    d <- draws[["river water"]] - draws[[type]]
    ci <- 100 * river_bootstrap_intervals(d)
    # Cap the two-sided tail probability when both inclusive tails contain ties.
    p <- pmin(1, pmax(1 / B, 2 * pmin(rowMeans(d <= 0), rowMeans(d >= 0))))
    diff <- colMeans(proportions[["river water"]]) - colMeans(proportions[[type]])
    tibble(comparison = paste("river water vs", type), polymer = names(diff),
           difference_pp = 100 * diff, ci_low_pp = ci[, 1], ci_high_pp = ci[, 2],
           p_boot = p, p_bh = p.adjust(p, method = "BH")) |>
      arrange(p_bh, polymer)
  }))
  list(polymer_composition = composition, polymer_differences = differences)
}

river_polymer_permanova <- function(proportions, group, permutations = 9999L,
                                    seed = 123L, dispersion = TRUE) {
  group <- factor(group)
  distance <- vegan::vegdist(proportions, method = "bray")
  withr::with_seed(seed, {
    a <- vegan::adonis2(distance ~ group, permutations = permutations)
    out <- tibble(test = "PERMANOVA (Bray-Curtis)", n_samples = length(group),
                  df = a$Df[1], df_residual = a$Df[2], statistic = a$F[1],
                  r2 = a$R2[1], p = a[["Pr(>F)"]][1], permutations = permutations)
    if (!dispersion) return(out)
    model <- vegan::betadisper(distance, group)
    d <- vegan::permutest(model, permutations = permutations)$tab
    bind_rows(out, tibble(test = "betadisper (permutation, spatial median)",
                          n_samples = length(group), df = d$Df[1], df_residual = d$Df[2],
                          statistic = d$F[1], r2 = NA_real_, p = d[["Pr(>F)"]][1],
                          permutations = permutations))
  })
}

river_blank_sensitivity <- function(samples, matrices) {
  field <- matrices[["field blank"]]
  campaign <- field[river_campaign_blank(rownames(field)), , drop = FALSE]
  river <- matrices[["river water"]][samples$id, , drop = FALSE]
  total <- samples$observed_particles
  aliquot_factor <- samples$aliquot_factor
  by_polymer <- function(blanks) {
    rowSums(pmax(sweep(river, 2, colMeans(blanks), "-"), 0)) * aliquot_factor
  }
  mean_blank <- mean(rowSums(field))
  blank_summary <- bind_rows(lapply(RIVER_BLANK_TYPES, function(type) {
    totals <- rowSums(matrices[[type]])
    tibble(group = type, n_samples = length(totals), median_count = median(totals),
           mean_count = mean(totals), max_count = max(totals),
           p95_count = quantile(totals, .95), n_zero = sum(totals == 0))
  })) |> mutate(grouping = "blank_type", .before = 1)
  summarize_correction <- function(corrected, blanks, method, scenario) {
    totals <- rowSums(blanks)
    blank_median <- median(totals)
    blank_p95 <- unname(quantile(totals, .95))
    samples$corrected_L <- corrected / samples$volume_L
    river_summary_groups(samples, function(x) {
      before <- mean(x$conc_L)
      after <- mean(x$corrected_L)
      tibble(n_samples = nrow(x), uncorrected_mean_L = before, corrected_mean_L = after,
             percent_change = 100 * (after / before - 1), n_field_blanks = length(totals),
             field_blank_median_count = blank_median, field_blank_p95_count = blank_p95,
             n_below_field_median = sum(x$observed_particles < blank_median),
             n_below_field_p95 = sum(x$observed_particles < blank_p95),
             method = method, scenario = scenario)
    })
  }
  bind_rows(
    blank_summary,
    summarize_correction(by_polymer(field), field, "By polymer at aliquot scale", "All field blanks"),
    summarize_correction(pmax(total - mean_blank, 0) * aliquot_factor, field,
                         "Total count at aliquot scale", "All field blanks"),
    summarize_correction(pmax(total * aliquot_factor - mean_blank, 0), field,
                         "Total count at whole-sample scale", "All field blanks"),
    summarize_correction(by_polymer(campaign), campaign,
                         "By polymer at aliquot scale", "River campaign field blanks")
  )
}

river_source_evidence <- function(basis, matrix, permutations = 9999L) {
  shapes <- basis$shapes |>
    group_by(id, river) |>
    summarise(n_particles = n(), n_fibers = sum(shape == "fiber"), .groups = "drop") |>
    mutate(fiber_share = n_fibers / n_particles)
  k <- kruskal.test(fiber_share ~ river, data = shapes)
  fiber <- shapes |>
    group_by(river) |>
    summarise(n_samples = n(), observed_particles = sum(n_particles),
              feature_count = sum(n_fibers), pooled_percent = 100 * sum(n_fibers) / sum(n_particles),
              mean_sample_percent = 100 * mean(fiber_share), .groups = "drop") |>
    mutate(feature = "fiber", analysis = "fiber share", source = basis$shape_source,
           test = "Kruskal-Wallis by river", test_n_samples = nrow(shapes),
           statistic = unname(k$statistic), df = unname(k$parameter), p = k$p.value)

  props <- river_polymer_proportions(matrix)
  sample_rivers <- setNames(basis$samples$river, basis$samples$id)[rownames(props)]
  a <- river_polymer_permanova(props, sample_rivers, permutations, dispersion = FALSE)
  polymers <- bind_rows(lapply(levels(sample_rivers), function(river) {
    x <- matrix[rownames(props)[sample_rivers == river], , drop = FALSE]
    totals <- colSums(x)
    tibble(river = factor(river, RIVERS), n_samples = nrow(x), feature = colnames(x),
           observed_particles = sum(totals), feature_count = as.numeric(totals),
           pooled_percent = 100 * totals / sum(totals),
           mean_sample_percent = 100 * colMeans(river_polymer_proportions(x))) |>
      filter(feature_count > 0) |>
      arrange(desc(feature_count), feature) |>
      slice_head(n = 5)
  })) |>
    mutate(analysis = "top polymers", source = "basis-specific observed polymer counts",
           test = paste(a$test, "by river"), test_n_samples = a$n_samples,
           statistic = a$statistic, df = a$df, df_residual = a$df_residual,
           r2 = a$r2, p = a$p, permutations = a$permutations)
  bind_rows(fiber, polymers) |>
    mutate(exploratory = TRUE) |>
    relocate(analysis, river, feature)
}

river_basis_comparison <- function(inputs, matrices) {
  samples <- inputs$raw$samples |>
    select(id, river, depth, season, raw_summary_count = observed_particles) |>
    left_join(count(inputs$particles, id, name = "qc_all_lengths_count"), by = "id") |>
    left_join(select(inputs$main$samples, id, inside_limits_count = observed_particles), by = "id") |>
    mutate(has_particle_records = !is.na(qc_all_lengths_count),
           qc_all_lengths_count = coalesce(qc_all_lengths_count, 0L))
  all_counts <- inputs$particles |> count(id, polymer, name = "qc_all_lengths_polymer_count")
  all_counts <- bind_rows(mutate(all_counts, scope = "sample"),
                         all_counts |> group_by(polymer) |>
                           summarise(qc_all_lengths_polymer_count = sum(qc_all_lengths_polymer_count),
                                     .groups = "drop") |>
                           mutate(scope = "overall"))
  bind_rows(lapply(names(matrices), function(basis) {
    x <- matrices[[basis]][["river water"]]
    props <- as.data.frame(as.table(x), stringsAsFactors = FALSE)
    names(props) <- c("id", "polymer", "polymer_count")
    props <- bind_rows(mutate(props, scope = "sample"),
                       tibble(polymer = colnames(x), polymer_count = colSums(x), scope = "overall")) |>
      full_join(all_counts, by = c("scope", "id", "polymer")) |>
      group_by(scope, id) |>
      mutate(
        has_basis_sample = scope == "overall" | id %in% rownames(x),
        polymer_count = if_else(has_basis_sample, coalesce(polymer_count, 0), NA_real_),
        polymer_percent = if (sum(polymer_count, na.rm = TRUE) > 0) {
          100 * polymer_count / sum(polymer_count)
        } else NA_real_,
        qc_all_lengths_polymer_count = coalesce(qc_all_lengths_polymer_count, 0L),
        qc_all_lengths_polymer_percent = if (sum(qc_all_lengths_polymer_count) > 0) {
          100 * qc_all_lengths_polymer_count / sum(qc_all_lengths_polymer_count)
        } else NA_real_
      ) |>
      ungroup() |>
      select(-has_basis_sample) |>
      left_join(select(samples, id, river, depth, season), by = "id")
    bind_rows(mutate(samples, scope = "sample_counts"), props) |>
      mutate(basis = basis, .before = 1)
  }))
}

read_river_daily_flow <- function(path = "data_input/usgs") {
  files <- list.files(path, "^dv_.*\\.csv$", full.names = TRUE)
  if (!length(files)) stop("No USGS daily-flow CSVs found in ", path)
  readr::read_csv(
    files, col_types = "ccDdc", show_col_types = FALSE
  ) |>
    mutate(river = factor(river, RIVERS), flow_m3_s = flow_cfs * 0.028316846592) |>
    arrange(river, date)
}

river_concentration_flow_data <- function(samples, large, daily_flow, small_label) {
  large_label <- river_window_label(RIVER_LARGE_WINDOW)
  # Both panels average the measurements from samples collected on each date.
  bind_rows(mutate(samples, panel = small_label), mutate(large, panel = large_label)) |>
    group_by(panel, river, date) |>
    summarise(conc_L = mean(conc_L), n_samples = n(), .groups = "drop") |>
    mutate(aggregation = "mean across samples per date") |>
    group_by(panel, river) |>
    mutate(max_conc_L = max(conc_L), arrow_start = conc_L + .15 * max_conc_L,
           arrow_end = conc_L + .05 * max_conc_L) |>
    ungroup() |>
    full_join(
      tidyr::crossing(daily_flow, panel = c(small_label, large_label)),
      by = c("panel", "river", "date")
    ) |>
    group_by(panel, river) |>
    mutate(flow_scale = max(max_conc_L, na.rm = TRUE) / max(flow_m3_s, na.rm = TRUE),
           flow_scale = if_else(is.finite(flow_scale) & flow_scale > 0, flow_scale, 1),
           flow_plot_L = flow_m3_s * flow_scale) |>
    select(-max_conc_L) |>
    ungroup() |>
    arrange(panel, river, date)
}

plot_river_concentration_flow <- function(dat, small_label) {
  draw_panel <- function(panel, river, axis_label, subtitle = NULL, tag = NULL, bottom = FALSE) {
    x <- filter(dat, .data$panel == .env$panel, .data$river == .env$river)
    sampled <- filter(x, !is.na(conc_L))
    scale_factor <- unique(x$flow_scale)
    ggplot2::ggplot(x, ggplot2::aes(x = date)) +
      ggplot2::geom_line(ggplot2::aes(y = flow_plot_L), color = "steelblue2",
                         linewidth = .6, na.rm = TRUE) +
      ggplot2::geom_col(ggplot2::aes(y = conc_L), data = sampled, fill = "maroon", alpha = .7) +
      ggplot2::geom_segment(
        ggplot2::aes(xend = date, y = arrow_start, yend = arrow_end), data = sampled,
        arrow = grid::arrow(length = grid::unit(.2, "cm"), type = "closed"),
        color = "gray40", linewidth = .6
      ) +
      ggplot2::scale_y_continuous(
        sec.axis = ggplot2::sec_axis(~ . / scale_factor, name = "Flow (m\u00b3/s)")
      ) +
      ggplot2::scale_x_date(limits = range(dat$date), date_breaks = "4 months",
                            date_labels = "%b %Y") +
      ggplot2::labs(x = if (bottom) "Date" else NULL, y = axis_label, title = river,
                    subtitle = subtitle, tag = tag) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 11),
        plot.subtitle = ggplot2::element_text(size = 9),
        axis.text.x = if (bottom) ggplot2::element_text(angle = 45, hjust = 1) else ggplot2::element_blank(),
        axis.title.y.right = ggplot2::element_text(color = "steelblue3", size = 9),
        axis.title.y.left = ggplot2::element_text(color = "maroon", size = 9),
        axis.text.y.right = ggplot2::element_text(color = "steelblue3"),
        axis.text.y.left = ggplot2::element_text(color = "maroon")
      )
  }
  labels <- c(sprintf("Microplastics per L\n(%s)", small_label),
              sprintf("Putative MPs per L\n(%s)", river_window_label(RIVER_LARGE_WINDOW)))
  plots <- lapply(seq_along(RIVERS), function(i) {
    lapply(seq_along(labels), function(j) {
      draw_panel(c(small_label, river_window_label(RIVER_LARGE_WINDOW))[j], RIVERS[i], labels[j],
                 subtitle = if (i == 1L) "Mean across samples per date", tag = if (i == 1L) LETTERS[j],
                 bottom = i == length(RIVERS))
    })
  })
  patchwork::wrap_plots(unlist(plots, recursive = FALSE), ncol = 2)
}

plot_river_concentration_boxplots <- function(samples, label) {
  draw_panel <- function(group, width, angle) {
    p <- ggplot2::ggplot(samples, ggplot2::aes(x = .data[[group]], y = conc_L)) +
      ggplot2::geom_boxplot(fill = "maroon", color = "black", outlier.shape = NA,
                            linewidth = .6, alpha = .5) +
      ggplot2::geom_point(color = "maroon", alpha = .7, size = 2,
                         position = ggplot2::position_jitter(width = width, height = 0, seed = 123L)) +
      ggplot2::labs(x = NULL, y = sprintf("Microplastics per L (%s)", label)) +
      ggplot2::theme_bw(base_size = 12) +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = angle, hjust = if (angle) 1 else .5))
    if (all(samples$conc_L > 0)) p <- p + ggplot2::scale_y_log10()
    p
  }
  patchwork::wrap_plots(draw_panel("river", .2, 45), draw_panel("season", .15, 0)) +
    patchwork::plot_annotation(tag_levels = "A")
}

river_polymer_figure_data <- function(basis) {
  plot_classes <- c(unname(RIVER_PLOT_POLYMERS), "other")
  counts <- basis$counts |>
    mutate(polymer_plot = factor(recode(polymer, !!!RIVER_PLOT_POLYMERS, .default = "other"),
                                 levels = plot_classes))
  river <- filter(counts, sample_type == "river water") |>
    left_join(select(basis$samples, id, river, depth, volume_L), by = "id")
  river_bar <- river |>
    group_by(river, polymer_plot) |>
    summarise(extrapolated_particles = sum(extrapolated_particles), .groups = "drop_last") |>
    mutate(proportion = extrapolated_particles / sum(extrapolated_particles)) |>
    ungroup()
  blank_bar <- counts |>
    filter(sample_type %in% RIVER_BLANK_TYPES) |>
    group_by(sample_type, polymer_plot) |>
    summarise(extrapolated_particles = sum(extrapolated_particles), .groups = "drop_last") |>
    mutate(proportion = extrapolated_particles / sum(extrapolated_particles)) |>
    ungroup()
  # Combine the plotted polymer classes within each sample before taking depth
  # summaries. Even samples with no counts in a plotted class contribute zeros.
  depth <- river |>
    group_by(id, polymer_plot) |>
    summarise(conc_L = sum(extrapolated_particles) / first(volume_L), .groups = "drop") |>
    tidyr::complete(id = basis$samples$id, polymer_plot, fill = list(conc_L = 0)) |>
    left_join(select(basis$samples, id, depth), by = "id") |>
    group_by(depth, polymer_plot) |>
    summarise(n_samples = n(), median_L = median(conc_L), mad_L = mad(conc_L), .groups = "drop") |>
    mutate(depth = factor(depth, c("subsurface", "surface")))
  bind_rows(list(river = river_bar, blank = blank_bar, depth = depth), .id = "panel")
}

plot_river_polymers <- function(data, label) {
  colours <- setNames(c("gray40", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "grey80"),
                      c(unname(RIVER_PLOT_POLYMERS), "other"))
  draw_bar <- function(panel_name, group, x_label) {
    ggplot2::ggplot(filter(data, panel == panel_name),
                   ggplot2::aes(x = .data[[group]], y = proportion, fill = polymer_plot)) +
      ggplot2::geom_col(width = .7, color = "black", linewidth = .2) +
      ggplot2::scale_fill_manual(name = "Polymer type", values = colours) +
      ggplot2::scale_y_continuous(labels = scales::label_percent()) +
      ggplot2::labs(x = x_label, y = sprintf("Particle share (%s)", label)) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(),
                     panel.grid.minor = ggplot2::element_blank(),
                     axis.text.x = ggplot2::element_text(angle = 35, hjust = 1))
  }
  depth <- ggplot2::ggplot(filter(data, panel == "depth"),
                          ggplot2::aes(x = polymer_plot, y = median_L, fill = polymer_plot)) +
    ggplot2::geom_col(width = .65, alpha = .85) +
    ggplot2::geom_segment(ggplot2::aes(xend = polymer_plot, yend = median_L + mad_L),
                          linewidth = .6) +
    ggplot2::facet_wrap(~ depth, ncol = 2) +
    ggplot2::scale_fill_manual(values = colours) +
    ggplot2::labs(x = NULL, y = sprintf("Microplastics per L (%s)", label)) +
    ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                   legend.position = "none")
  top <- patchwork::wrap_plots(draw_bar("river", "river", "River"),
                              draw_bar("blank", "sample_type", "Blank type"),
                              widths = c(1.4, 1), guides = "collect")
  patchwork::wrap_plots(top, depth, ncol = 1) + patchwork::plot_annotation(tag_levels = "A")
}

save_river_concentration_figure <- function(plot, data, path, width, height) {
  ggplot2::ggsave(path, plot, width = width, height = height, units = "in", dpi = 300,
                 device = ragg::agg_png, bg = "white")
  readr::write_csv(data, sub("\\.png$", "_data.csv", path))
}

river_analyze_concentrations <- function(basis, large, matrices, B = 10000L, permutations = 9999L) {
  proportions <- lapply(matrices, river_polymer_proportions)
  groups <- rep(names(proportions), vapply(proportions, nrow, integer(1)))
  c(list(table1 = river_table1(basis$samples, large), table1_duplicates = large$duplicates,
         concentration_summary = river_concentration_summary(basis$samples, B)),
    river_concentration_anova(basis$samples),
    river_polymer_bootstrap(matrices, B),
    list(anova_date_averaged = river_date_averaged_anova(basis$samples),
         permanova = river_polymer_permanova(do.call(rbind, proportions), groups, permutations) |>
           mutate(grouping = "sample type", n_zero_excluded = sum(vapply(matrices, nrow, integer(1))) -
                    length(groups)),
         blank_sensitivity = river_blank_sensitivity(basis$samples, matrices),
         source_evidence = river_source_evidence(basis, matrices[["river water"]], permutations)))
}

run_river_concentrations <- function(out_data = river_output_path(),
                                     out_figures = river_figure_path()) {
  river_check_output(out_data)
  river_check_output(out_figures, "figures")
  inputs <- read_river_concentration_bases()
  large <- river_large_variants(read_large_river_samples())
  flow <- read_river_daily_flow()
  basis_names <- c("main", "raw")
  bases <- inputs[basis_names]
  matrices <- lapply(bases, river_polymer_matrices)
  analyses <- Map(river_analyze_concentrations, bases, list(large), matrices)
  tables <- lapply(names(analyses$main), function(name) {
    bind_rows(lapply(analyses, "[[", name), .id = "basis")
  })
  names(tables) <- names(analyses$main)
  tables$basis_comparison <- river_basis_comparison(inputs, matrices)
  tables$blank_inventory <- inputs$blank_inventory
  tables$sample_concentrations <- bind_rows(main = inputs$main$samples, raw = inputs$raw$samples, .id = "basis") |>
    select(basis, id, river, depth, date, season, volume_L, aliquot_factor,
           observed_particles, extrapolated_particles, conc_L)
  dir.create(out_data, recursive = TRUE, showWarnings = FALSE)
  for (name in names(tables)) {
    readr::write_csv(tables[[name]], file.path(out_data, paste0(name, ".csv")))
  }

  for (name in basis_names) {
    basis <- bases[[name]]
    label <- river_window_label(basis$window, basis$right_open)
    samples <- mutate(basis$samples, basis = name)
    flow_data <- mutate(river_concentration_flow_data(samples, large$all, flow, label), basis = name)
    polymer_data <- mutate(river_polymer_figure_data(basis), basis = name)
    folder <- file.path(out_figures, if (name == "main") "main" else "si")
    prefix <- if (name == "main") c("Fig2_", "Fig3_", "Fig4_") else rep("FigS_raw_", 3)
    paths <- file.path(folder, paste0(prefix, c("concentration_flow", "by_river_season", "polymers"), ".png"))
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    save_river_concentration_figure(plot_river_concentration_flow(flow_data, label), flow_data,
                                     paths[1], 10, 8)
    save_river_concentration_figure(plot_river_concentration_boxplots(samples, label), samples,
                                     paths[2], 8, 4.5)
    save_river_concentration_figure(plot_river_polymers(polymer_data, label), polymer_data,
                                     paths[3], 10, 8)
  }
  invisible(tables)
}

if (sys.nframe() == 0L) {
  run_river_concentrations()
}


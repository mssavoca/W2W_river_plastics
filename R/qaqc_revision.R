# QA/QC re-analysis for the river manuscript revision.
source("R/river_concentrations.R")

QAQC_SEED <- 20261229L
QAQC_SUMMARY <- "data_input/Part_dets_summ_final.rds"
QAQC_OPTICAL <- "data_input/Opt_micro_all_cut.rds"
QAQC_OUTPUT <- "data_output/manuscript/revision1"
QAQC_MAIN_POLYMERS <- setNames(c("PP", "PE", "PS", "polyamide", "polyester"),
                              names(RIVER_PLOT_POLYMERS))

qaqc_reconcile <- function(raw, samples, particles, lim) {
  raw <- mutate(raw, original_id = sub("_[0-9]+$", "", Client_ID_MSSupdate),
                id = fix_sample_id(original_id))
  river <- filter(raw, sample_type == "river water")
  plastic <- filter(river, !material_class %in% c("mineral", "organic matter"))
  eligible <- filter(plastic, id %in% samples$id, !str_detect(id, regex("blank", TRUE)))
  confident <- filter(eligible, acc_analy_conf == "confident")
  qc <- filter(confident, max_cor_val > 0.66, bad_spectra %in% FALSE)
  window <- filter(qc, in_limits(max_length_um, lim))
  conc <- sample_concentrations(particles, samples, lim)
  stopifnot(
    identical(qc$max_length_um, particles$length_um),
    identical(qc$id, particles$id),
    identical(qc$material_class, particles$polymer),
    nrow(conc) == 57L
  )

  steps <- list(all_raw = raw, river_water = river, plastic = plastic,
                sample_set = eligible, confident = confident, spectra_qc = qc,
                length_window = window, subsampling_corrected = window)
  rules <- c("All raw particle records", "sample_type == river water",
             "material_class excludes mineral and organic matter",
             "Normalized ID belongs to the 57 river water samples; excludes blank IDs",
             "acc_analy_conf == confident", "max_cor_val > 0.66 and bad_spectra == FALSE",
             sprintf("%g <= max_length_um < %g", lim[["lo"]], lim[["hi"]]),
             "Weight retained rows by the sample's summary extrap_count / count")
  n_rows <- vapply(steps, nrow, integer(1), USE.NAMES = FALSE)
  total_corrected <- sum(conc$n_window * conc$aliquot_factor)
  waterfall <- tibble(block = "waterfall", step = names(steps), n_rows,
                      n_removed = c(0L, -diff(n_rows)), rule = rules,
                      particle_total = c(head(n_rows, -1), total_corrected))

  legacy <- filter(plastic, original_id %in% samples$id)
  legacy_pass <- filter(legacy, spectra_qc_pass(legacy))
  legacy_low <- filter(legacy, acc_analy_conf == "confident", max_cor_val <= 0.66)
  legacy_possible <- filter(legacy, acc_analy_conf == "possible")
  restored <- filter(eligible, original_id == "SRR20230303SD", id == "SRR20250303SD")
  restored_pass <- filter(restored, spectra_qc_pass(restored))
  legacy_rows <- tibble(
    block = "pre-typo-fix",
    step = c("legacy_plastic", "legacy_qc_pass", "legacy_confident_low_correlation",
             "legacy_possible", "restored_plastic", "restored_qc_pass"),
    n_rows = vapply(list(legacy, legacy_pass, legacy_low, legacy_possible,
                          restored, restored_pass), nrow, integer(1)),
    expected_rows = if (river_r3_settings()) c(8840, 7148, 1195, 497, 63, 54) else NA_real_,
    rule = c("Membership using the original year in the particle IDs",
             "Confident and correlation > 0.66",
             "Confident and correlation <= 0.66 (the draft's about 1,200)",
             "Analyst rating possible", "Plastic rows restored by correcting the sample year",
             "QC-passed rows restored by correcting the sample year")
  ) |> mutate(matches_expected = n_rows == expected_rows)
  if (river_r3_settings()) {
    stopifnot(nrow(legacy) == nrow(legacy_pass) + nrow(legacy_low) + nrow(legacy_possible),
              nrow(qc) == nrow(legacy_pass) + nrow(restored_pass))
  }
  excluded_ids <- plastic |> filter(!id %in% eligible$id) |>
    count(id, name = "n_rows") |>
    mutate(block = "excluded river plastic IDs", rule = "Outside the eligible river sample set")

  length_labels <- c(sprintf("<%g um", lim[["lo"]]),
                     sprintf("[%g,%g) um", lim[["lo"]], lim[["hi"]]),
                     sprintf("[%g,500] um", lim[["hi"]]), ">500 um")
  lengths <- cut(particles$length_um, breaks = c(-Inf, lim, 500, Inf), right = FALSE,
                 labels = length_labels)
  lengths[particles$length_um == 500] <- length_labels[3]
  bin_counts <- tibble(season = particles$season, length_class = lengths) |>
    count(season, length_class, name = "n_rows", .drop = FALSE) |>
    mutate(block = "QC by length and season", rule = "QC-passed river particles")
  season_totals <- bin_counts |> summarise(n_rows = sum(n_rows), .by = season) |>
    mutate(block = "QC by season", rule = "Sum across length classes")
  length_totals <- bin_counts |> summarise(n_rows = sum(n_rows), .by = length_class) |>
    mutate(block = "QC by length", rule = "Sum across seasons")

  by_sample <- select(conc, id, river, depth, date, season, count_raw, extrap_raw, aliquot_factor)
  for (step in names(steps)) {
    counts <- count(steps[[step]], id)
    by_sample[[step]] <- coalesce(counts$n[match(by_sample$id, counts$id)], 0L)
  }
  by_sample <- by_sample |>
    mutate(subsampling_corrected = length_window * aliquot_factor,
           window_concentration_L = subsampling_corrected / SAMPLE_VOLUME_L) |>
    rename(lab_summary_count = count_raw, lab_summary_extrapolated_count = extrap_raw)
  list(table = bind_rows(waterfall, legacy_rows, excluded_ids, season_totals, length_totals, bin_counts),
       by_sample = by_sample, qc = qc, window = window, eligible = eligible,
       concentrations = conc)
}

qaqc_subsampling <- function(qc, window, conc) {
  factors <- qc |> group_by(id) |>
    summarise(particle_sample_props = paste(sort(unique(sample_prop)), collapse = " | "),
              n_distinct_props = n_distinct(sample_prop),
              n_valid_props = sum(is.finite(sample_prop) & sample_prop > 0 & sample_prop <= 1),
              n_QC_particles = n(),
              particle_factor_min = min(1 / sample_prop),
              particle_factor_max = max(1 / sample_prop), .groups = "drop")
  counts <- window |> group_by(id) |>
    summarise(particle_file_count = sum(1 / sample_prop), .groups = "drop")
  out <- conc |>
    select(id, river, depth, date, season, count_raw, extrap_raw, n_window, aliquot_factor, conc_L) |>
    left_join(factors, by = "id") |>
    left_join(counts, by = "id") |>
    mutate(
      particle_file_count = if_else(n_window == 0, 0, particle_file_count),
      particle_file_factor_effective = if_else(n_window > 0, particle_file_count / n_window, NA_real_),
      factor_disagrees = abs(particle_factor_min - aliquot_factor) > 1e-8 |
        abs(particle_factor_max - aliquot_factor) > 1e-8,
      particle_file_conc_L = particle_file_count / SAMPLE_VOLUME_L,
      change_conc_L = particle_file_conc_L - conc_L,
      rule = "Mixed fractions are weighted per particle by 1/sample_prop")
  stopifnot(all(out$n_valid_props == out$n_QC_particles))
  overall <- out |>
    summarise(n_window = sum(n_window), particle_file_count = sum(particle_file_count),
              conc_L = mean(conc_L), particle_file_conc_L = mean(particle_file_conc_L),
              change_conc_L = particle_file_conc_L - conc_L,
              change_percent = 100 * change_conc_L / conc_L,
              n_factor_disagrees = sum(factor_disagrees))
  bind_rows(mutate(out, block = "sample"), mutate(overall, block = "overall")) |>
    rename(summary_factor = aliquot_factor, summary_factor_conc_L = conc_L)
}

qaqc_dropped_samples <- function(raw, summary, optical, conc, lim) {
  small <- raw |>
    filter(sample_type == "river water", sample_or_blank == "sample") |>
    mutate(id = fix_sample_id(sub("_[0-9]+$", "", Client_ID_MSSupdate)),
           river = sample_location) |>
    filter(!is.na(id), !grepl("blank", id, ignore.case = TRUE)) |>
    mutate(plastic = !material_class %in% c("mineral", "organic matter"),
           qc_plastic = plastic & spectra_qc_pass(pick(everything())),
           qc_window = qc_plastic & in_limits(max_length_um, lim))
  particle_counts <- small |>
    summarise(
      n_small_rows = n(), n_plastic_rows = sum(plastic),
      n_qc_all_lengths = sum(qc_plastic), n_qc_window = sum(qc_window),
      scan_ids = paste(sort(unique(sample_id), method = "radix"), collapse = " | "),
      n_sample_props = n_distinct(sample_prop),
      sample_props_observed = paste(sort(unique(sample_prop)), collapse = " | "),
      uniform_sample_prop = if (n_sample_props == 1L) first(sample_prop) else NA_real_,
      valid_sample_props = all(is.finite(sample_prop) & sample_prop > 0 & sample_prop <= 1),
      particle_file_count_corrected = sum(1 / sample_prop[qc_window]), .by = c(id, river)
    ) |> rename(sample_prop = uniform_sample_prop) |> mutate(aliquot_factor = 1 / sample_prop)
  summary_counts <- summary |>
    filter(sample_type == "river water", sample_or_blank == "sample") |>
    mutate(id = fix_sample_id(Client_ID_MSSupdate), river = sample_location) |>
    filter(!is.na(id), !grepl("blank", id, ignore.case = TRUE)) |>
    summarise(n_summary_rows = n(), n_summary_plastic_rows = sum(material_simple == "plastic"),
              .by = c(id, river))
  optical_ids <- optical |>
    filter(sample_type == "river water") |>
    transmute(optical_id = Sample_ID, river = sample_location,
              # Preserve the optical pipeline's Pajaro date correction. Compare
              # the parent IDs across fractions regardless of run suffix.
              id = sub("PRR20240209", "PRR20240208", optical_id),
              id = fix_sample_id(sub("L([SD])$", "S\\1", sub("_[0-9]+$", "", id)))) |>
    summarise(optical_ids = paste(sort(unique(optical_id)), collapse = " | "), .by = c(id, river))
  inventory <- full_join(particle_counts, summary_counts, by = c("id", "river")) |>
    full_join(optical_ids, by = c("id", "river")) |>
    mutate(
      in_main_57 = id %in% conc$id,
      has_small_fraction = !is.na(n_small_rows),
      has_optical_record = !is.na(optical_ids),
      across(c(n_summary_rows, n_summary_plastic_rows), ~ coalesce(.x, 0L)),
      included_in_sensitivity = !in_main_57 & has_small_fraction,
      reason = case_when(in_main_57 ~ NA_character_,
                         !has_small_fraction ~ "No small-fraction particle records",
                         n_summary_rows == 0 ~ "No laboratory summary rows",
                         n_summary_plastic_rows == 0 ~ "No plastic rows in the laboratory summary",
                         TRUE ~ "Outside the main cohort"),
      added_conc_L = if_else(included_in_sensitivity,
                             particle_file_count_corrected / SAMPLE_VOLUME_L, NA_real_)
    ) |> arrange(id)
  stopifnot(!anyDuplicated(inventory$id),
            all(inventory$valid_sample_props[inventory$included_in_sensitivity]))
  additions <- inventory |> filter(included_in_sensitivity) |>
    transmute(id, river, conc_L = added_conc_L, added = TRUE)
  expanded <- bind_rows(transmute(conc, id, river = as.character(river), conc_L, added = FALSE),
                        additions)
  expanded_stats <- function(x) {
    x |> summarise(n_samples = n(), n_added = sum(added), mean_concentration_L = mean(conc_L),
                   median_concentration_L = median(conc_L), .by = group)
  }
  coverage <- inventory |>
    summarise(n_collected_ids = n(), n_optical_ids = sum(has_optical_record),
              n_with_small_fraction = sum(has_small_fraction),
              n_without_small_fraction = sum(!has_small_fraction),
              n_with_zero_qc_all_lengths = sum(n_qc_all_lengths == 0, na.rm = TRUE),
              n_with_zero_qc_window = sum(n_qc_window == 0, na.rm = TRUE))
  bind_rows(mutate(coverage, block = "coverage summary"),
            mutate(inventory, block = "sample inventory"),
            mutate(bind_rows(expanded_stats(mutate(expanded, group = "Overall")),
                             expanded_stats(mutate(expanded, group = river))),
                   block = "concentration with additional samples"))
}

qaqc_blank_stats <- function(counts) {
  mean_count <- mean(counts)
  sd_count <- sd(counts)
  tibble(n_blanks = length(counts), n_positive = sum(counts > 0),
         mean_count, sd_count, median_count = median(counts), max_count = max(counts),
         lod_count = mean_count + 3 * sd_count, loq_count = mean_count + 10 * sd_count,
         p95_count = unname(quantile(counts, .95)),
         lod_L_200 = lod_count / SAMPLE_VOLUME_L, loq_L_200 = loq_count / SAMPLE_VOLUME_L,
         p95_L_200 = p95_count / SAMPLE_VOLUME_L)
}

qaqc_blank_analysis <- function(bases) {
  inventory <- bases$blank_inventory |> filter(used) |>
    rename(blank_type = type, n_window = plastic_count_main)
  # The existing main basis includes measured zeros. Summary-only blanks lack
  # a measured count in this window and cannot supply a zero for this analysis.
  measured <- filter(inventory, in_main_basis)
  stopifnot(all(!is.na(measured$n_window)))
  group_blanks <- c(split(measured, measured$blank_type), list(pooled = measured))
  extreme <- measured |> filter(n_window == max(n_window), .by = blank_type)
  stats <- bind_rows(lapply(names(group_blanks), function(type) {
    records <- group_blanks[[type]]
    removed <- records |> semi_join(extreme, by = c("id", "blank_type"))
    trimmed <- records |> anti_join(removed, by = c("id", "blank_type"))
    bind_rows(
      mutate(qaqc_blank_stats(records$n_window), scenario = "all measured", n_excluded = 0L),
      mutate(qaqc_blank_stats(trimmed$n_window),
             scenario = "remove maximum within each blank type (all ties)",
             n_excluded = nrow(removed), excluded_ids = paste(removed$id, collapse = " | "))
    ) |> mutate(blank_type = type)
  })) |> mutate(block = "blank statistics",
                convention = "LOD = mean + 3 SD; LOQ = mean + 10 SD; robust LOD = empirical p95 (type 7)")
  blanks <- bind_rows(mutate(inventory, block = "blank inventory"), stats)

  cutoffs <- stats |> select(blank_type, scenario, lod_count, loq_count, p95_count) |>
    tidyr::pivot_longer(c(lod_count, loq_count, p95_count), names_to = "limit",
                        values_to = "threshold_count") |>
    mutate(limit = recode(limit, lod_count = "LOD", loq_count = "LOQ", p95_count = "p95 LOD"))
  flags <- tidyr::crossing(cutoffs, basis = c("raw aliquot", "subsampling corrected"),
                          select(bases$main$samples, id, river, date, depth, season, n_window,
                                 aliquot_factor, conc_L, extrapolated_particles)) |>
    mutate(compared_count = if_else(basis == "raw aliquot", n_window, extrapolated_particles),
           below_limit = compared_count < threshold_count,
           threshold_L_200 = threshold_count / SAMPLE_VOLUME_L,
           sample_threshold_L = if_else(basis == "raw aliquot",
                                        threshold_L_200 * aliquot_factor, threshold_L_200),
           basis_note = if_else(basis == "raw aliquot",
                                "Conservative screen: compare the raw aliquot to the whole blank",
                                "Whole-sample comparison: compare the corrected count to the whole blank"))
  summarise_flags <- function(x) {
    x |> summarise(n_samples = n(), n_below = sum(below_limit),
                   share_below = mean(below_limit), n_at_or_above = sum(!below_limit),
                   mean_observed_L = mean(conc_L),
                   mean_replace_zero_L = mean(if_else(below_limit, 0, conc_L)),
                   mean_replace_half_limit_L = mean(if_else(below_limit, sample_threshold_L / 2, conc_L)),
                   mean_replace_limit_L = mean(if_else(below_limit, sample_threshold_L, conc_L)),
                   mean_detected_L = if (any(!below_limit)) mean(conc_L[!below_limit]) else NA_real_,
                   .by = c(blank_type, scenario, limit, threshold_count, threshold_L_200, basis,
                           basis_note, group))
  }
  lod <- bind_rows(summarise_flags(mutate(flags, group = "Overall")),
                   summarise_flags(mutate(flags, group = as.character(river))))
  matrices <- river_polymer_matrices(bases$main)[RIVER_BLANK_TYPES]
  matrices$pooled <- do.call(rbind, matrices)
  polymers <- bind_rows(lapply(names(matrices), function(type) {
    counts <- matrices[[type]]
    props <- river_polymer_proportions(counts)
    tibble(blank_type = type, polymer = colnames(counts), count = unname(colSums(counts)),
           n_blanks = nrow(counts), n_blanks_in_mean_percent = nrow(props),
           n_blanks_with_polymer = unname(colSums(counts > 0)),
           mean_percent = unname(100 * colMeans(props)),
           pooled_percent = 100 * count / sum(count))
  }))
  list(blanks = blanks, lod = lod, flagged_samples = flags, blank_polymers = polymers)
}

qaqc_spikes <- function(raw, summary) {
  particle_records <- raw |>
    filter(sample_type == "lab spike & recovery" |
             grepl("LFB|lab-fortified", sample_id, ignore.case = TRUE) |
             grepl("LFB|lab-fortified", Client_ID_MSSupdate, ignore.case = TRUE)) |>
    mutate(size_class = paste(sub(" .*", "", size_class, useBytes = TRUE), "um"),
           qc_plastic = spectra_qc_pass(pick(everything())) &
             !material_class %in% c("mineral", "organic matter")) |>
    summarise(n_source_rows = n(), n_particles_reported = sum(count),
              n_qc_plastic = sum(qc_plastic), .by = c(sample_type, sample_id, Client_ID_MSSupdate,
                                                     size_class, material_simple, material_class)) |>
    mutate(source = "Particle export")
  summary_records <- summary |>
    filter(grepl("LFB|lab-fortified", Client_ID_MSSupdate, ignore.case = TRUE) |
             sample_type == "lab spike & recovery") |>
    summarise(n_source_rows = n(), n_particles_reported = sum(count),
              n_particles_extrapolated = sum(extrap_count),
              .by = c(sample_type, Client_ID_MSSupdate, material_simple, material_class)) |>
    mutate(source = "Laboratory summary", size_class = "Not recorded in summary")
  bind_rows(particle_records, summary_records) |>
    mutate(nominal_spike_count = NA_integer_, recovery_fraction = NA_real_,
           note = "Nominal spike amounts are unavailable in the repository")
}

qaqc_large_particles <- function(particles, optical) {
  river <- river_large_variants(read_large_river_samples(QAQC_OPTICAL))$all |>
    mutate(sample_type = "river water")
  blanks <- optical |>
    filter(sample_type %in% RIVER_BLANK_TYPES) |>
    transmute(id = Sample_ID, sample_type, river = sample_location, observed_particles = Total_Count,
              fibers = Total_Fibers, fragments = Total_Fragments, films = Total_Films,
              nurdles = Total_Nurdles, foams = Total_Foams)
  stopifnot(all(blanks$observed_particles == rowSums(select(blanks, fibers:foams))))
  blank_groups <- c(split(blanks, blanks$sample_type), list("pooled blanks" = blanks))
  records <- bind_rows(river, blanks) |> mutate(block = "individual counts")
  distributions <- bind_rows(records, mutate(blanks, sample_type = "pooled blanks")) |>
    count(sample_type, observed_particles, name = "frequency") |> mutate(block = "distribution")
  summary <- bind_rows(records, mutate(blanks, sample_type = "pooled blanks")) |>
    summarise(n_units = n(), total_particles = sum(observed_particles),
              mean_count = mean(observed_particles), sd_count = sd(observed_particles),
              median_count = median(observed_particles), min_count = min(observed_particles),
              p25_count = unname(quantile(observed_particles, .25)),
              p75_count = unname(quantile(observed_particles, .75)),
              max_count = max(observed_particles), n_positive = sum(observed_particles > 0),
              .by = sample_type) |>
    mutate(block = "group summary",
           comparison_total = case_when(sample_type == "river water" ~ 236,
                                        sample_type == "lab blank" ~ 173),
           comparison_difference = total_particles - comparison_total,
           note = "Counts are visually identified objects; blank volumes are unavailable")
  river_date_means <- river |> summarise(date_mean = mean(observed_particles), .by = c(river, date))
  comparison <- bind_rows(lapply(names(blank_groups), function(type) {
    counts <- blank_groups[[type]]$observed_particles
    test <- function(x) wilcox.test(x, counts, exact = FALSE)
    sample_test <- test(river$observed_particles)
    date_test <- test(river_date_means$date_mean)
    blank_mean <- mean(counts)
    corrected <- mean(river$observed_particles - blank_mean)
    tibble(block = "river versus blanks", sample_type = type,
           n_river_samples = nrow(river), n_river_dates = nrow(river_date_means),
           n_blanks = length(counts), mean_count_ratio = mean(river$observed_particles) / blank_mean,
           mean_count_after_subtraction = corrected, mean_L_after_subtraction = corrected / SAMPLE_VOLUME_L,
           mean_count_after_subtraction_floored = mean(pmax(river$observed_particles - blank_mean, 0)),
           wilcoxon_sample_W = unname(sample_test$statistic), wilcoxon_sample_p = sample_test$p.value,
           wilcoxon_river_date_W = unname(date_test$statistic), wilcoxon_river_date_p = date_test$p.value,
           note = "Two-sided Wilcoxon rank sum, with ties; date sensitivity averages depths by river-date")
  }))
  ftir <- filter(particles, length_um > 500)
  bind_rows(records, distributions, summary, comparison,
            tibble(block = "separate uFTIR records", sample_type = "river water",
                   total_particles = nrow(ftir), n_units = n_distinct(ftir$id),
                   n_over_500_through_5000_um = sum(ftir$length_um <= 5000),
                   n_over_5000_um = sum(ftir$length_um > 5000),
                   note = "QC-passed uFTIR plastic >500 um; no one-to-one linkage to hand-picked objects"))
}

qaqc_large_blanks <- function(optical) {
  # Total-particles column supplied from the SI, in its original order.
  si_counts <- c(0, 3, 1, 0, 0, 4, 2, 2, 0, 1, 2, 0, 1, 0, 3, 3, 2, 3, 3, 5,
                 6, 5, 5, 3, 3, 2, 2, 3, 2, 3, 2, 3, 1, 0, 2, 1, 2, 1, 9, 6,
                 5, 2, 1, 4, 1, 9, 2, 5, 9, 2, 6, 2, 1, 5, 10, 8, 2, 3)
  blanks <- optical |> filter(sample_type == "lab blank")
  stopifnot(nrow(blanks) == length(si_counts), !anyDuplicated(blanks$Sample_ID))
  counts <- union(blanks$Total_Count, si_counts)
  frequencies <- tibble(
    count_value = sort(counts),
    frequency_in_data = vapply(count_value, function(x) sum(blanks$Total_Count == x), integer(1)),
    frequency_in_SI = vapply(count_value, function(x) sum(si_counts == x), integer(1))
  ) |> mutate(frequency_difference = frequency_in_data - frequency_in_SI)
  blanks |>
    transmute(data_row = row_number(), sample_id = Sample_ID,
              date = as.Date(sub("^LabBlank_", "", Sample_ID), "%m%d%y"),
              total_particles_data = Total_Count, total_particles_SI_same_row = si_counts,
              difference_same_row = total_particles_data - total_particles_SI_same_row,
              fibers = Total_Fibers, fragments = Total_Fragments, films = Total_Films,
              nurdles = Total_Nurdles, foams = Total_Foams) |>
    left_join(frequencies, by = c("total_particles_data" = "count_value"))
}

# Mean composition uses samples containing at least one retained particle.
# A polymer absent from a nonempty sample contributes a zero to its mean share.
qaqc_sample_shares <- function(particles, polymers) {
  counts <- count(particles, id, polymer, name = "n_polymer") |>
    mutate(n_total = sum(n_polymer), .by = id)
  tidyr::expand_grid(id = unique(counts$id), polymer = polymers) |>
    left_join(distinct(counts, id, n_total), by = "id") |>
    left_join(select(counts, -n_total), by = c("id", "polymer")) |>
    mutate(n_polymer = coalesce(n_polymer, 0L), share = n_polymer / n_total)
}

qaqc_protocol <- function(conc, window, polymers) {
  samples <- conc |>
    mutate(protocol = factor(if_else(aliquot_factor > 1 + 1e-8, "subsampled", "whole"),
                             levels = c("whole", "subsampled")))
  size <- window |> summarise(value = mean(length_um > 200), .by = id)
  metrics <- bind_rows(
    transmute(samples, id, metric = "log10 concentration (particles/L)",
              value = if_else(conc_L > 0, log10(conc_L), NA_real_)),
    mutate(size, metric = "share of particles >200 um"),
    qaqc_sample_shares(window, polymers) |>
      transmute(id, metric = "polymer share", polymer, value = share)
  ) |> left_join(select(samples, id, river, date, season, protocol), by = "id")
  dates <- metrics |>
    filter(is.finite(value)) |>
    summarise(value = mean(value), depth_samples = n(),
              .by = c(river, date, season, protocol, metric, polymer))
  stopifnot(n_distinct(dates$protocol) == 2)
  fits <- dates |> group_by(metric, polymer) |> group_modify(function(d, key) {
    # A date with both protocols contributes two depth means. Cluster on
    # calendar date to account for those observations and shared dates across rivers.
    n_clusters <- n_distinct(d$date)
    estimate <- function(formula, adjustment) {
      fit <- lm(formula, data = d)
      term <- "protocolsubsampled"
      effect <- unname(coef(fit)[term])
      std_error <- sqrt(sandwich::vcovCL(fit, cluster = d$date, type = "HC1")[term, term])
      df <- n_clusters - 1L
      testable <- is.finite(std_error) && std_error > 0
      margin <- qt(.975, df) * std_error
      tibble(adjustment, estimate_subsampled_minus_whole = effect, cluster_se = std_error,
             ci_low = effect - margin, ci_high = effect + margin,
             p_value = if (testable) 2 * pt(-abs(effect / std_error), df) else NA_real_,
             n_calendar_dates = n_clusters, n_date_protocol_rows = nrow(d),
             n_whole_date_rows = sum(d$protocol == "whole"),
             n_subsampled_date_rows = sum(d$protocol == "subsampled"),
             mean_whole = mean(d$value[d$protocol == "whole"]),
             mean_subsampled = mean(d$value[d$protocol == "subsampled"]))
    }
    bind_rows(estimate(value ~ protocol + river, "River"),
              estimate(value ~ protocol + river + season, "River and season"))
  }) |> ungroup() |>
    mutate(p_BH_within_polymer_tests = if_else(metric == "polymer share",
                                              p.adjust(if_else(metric == "polymer share", p_value, NA_real_),
                                                       method = "BH"), NA_real_),
           .by = adjustment)
  protocol_coverage <- samples |>
    summarise(n_samples = n(), n_river_dates = n_distinct(date), .by = c(river, season, protocol))
  bind_rows(mutate(fits, block = "date-level regression",
                   note = "Observational protocol contrast; protocol is confounded with season"),
            mutate(dates, block = "river-date protocol means"),
            mutate(protocol_coverage, block = "protocol coverage"))
}

qaqc_density_positions <- function(before, after) {
  # Coordinates are scan-local. Same side and similar geometry are a
  # diagnostic for re-imaging in place, with no registration between filters.
  delta_x <- outer(after$centroid_x, before$centroid_x, "-")
  delta_y <- outer(after$centroid_y, before$centroid_y, "-")
  distance_sq <- delta_x^2 + delta_y^2
  same_side <- outer(after$side, before$side, "==")
  same_class <- outer(after$material_class, before$material_class, "==")
  similar_length <- abs(outer(after$max_length_um, before$max_length_um, "-")) <= 25
  exact_centroid <- same_side & distance_sq < 1e-12
  plausible_geometry <- same_side & same_class & similar_length & distance_sq <= 25^2
  exact_position_geometry <- exact_centroid & same_class &
    abs(outer(after$max_length_um, before$max_length_um, "-")) < 1e-8
  tibble(n_after_position_records = nrow(after),
         n_after_exact_centroid = sum(rowSums(exact_centroid, na.rm = TRUE) > 0),
         n_after_exact_centroid_class_length = sum(rowSums(exact_position_geometry, na.rm = TRUE) > 0),
         n_after_within_25_um_same_class_similar_length =
           sum(rowSums(plausible_geometry, na.rm = TRUE) > 0))
}

qaqc_density_separation <- function(eligible, lim) {
  four_samples <- c("CRR20231207SD", "CRR20231207SS", "PRR20231218SS", "SRR20231207SS")
  scans <- eligible |>
    filter(id %in% four_samples) |>
    mutate(stage = case_when(grepl("PreDS", sample_id) ~ "before",
                             grepl("Pst[0-9]*DS", sample_id) ~ "after",
                             TRUE ~ "unlabelled"),
           side = str_extract(sample_id, "lft|rt"),
           separation_run = str_extract(sample_id, "PreDS|Pst[0-9]*DS"),
           aliquot_of_run = str_extract(sample_id, "[0-9]+of[0-9]+"),
           qc = spectra_qc_pass(pick(everything())),
           in_window = qc & in_limits(max_length_um, lim)) |>
    assign_polymer_density(default_density_g_cm3 = NA_real_)
  stopifnot(!any(scans$stage == "unlabelled"))
  runs <- scans |>
    summarise(n_plastic_records = n(), n_qc = sum(qc), n_window = sum(in_window),
              median_window_length_um = median(max_length_um[in_window]),
              min_x = min(centroid_x), max_x = max(centroid_x),
              min_y = min(centroid_y), max_y = max(centroid_y),
              .by = c(id, stage, Client_ID_MSSupdate, client_id, sample_id, sample_prop,
                      separation_run, aliquot_of_run, side))
  in_window <- filter(scans, in_window)
  density <- in_window |>
    summarise(n_window = n(), n_dense = sum(density_g_cm3 > 1.025, na.rm = TRUE),
              n_light = sum(density_g_cm3 <= 1.025, na.rm = TRUE),
              n_density_unassigned = sum(is.na(density_g_cm3)),
              dense_share = n_dense / (n_dense + n_light),
              dense_share_with_unknown_as_dense = (n_dense + n_density_unassigned) / n_window,
              length_p25_um = unname(quantile(max_length_um, .25)),
              length_median_um = median(max_length_um),
              length_p75_um = unname(quantile(max_length_um, .75)),
              share_above_200_um = mean(max_length_um > 200), .by = c(id, stage))
  polymer_densities <- distinct(in_window, polymer = material_class, density_g_cm3)
  mix <- in_window |>
    count(id, stage, polymer = material_class, name = "n_polymer") |>
    tidyr::complete(tidyr::nesting(id, stage), polymer, fill = list(n_polymer = 0L)) |>
    left_join(polymer_densities, by = "polymer", relationship = "many-to-one") |>
    mutate(polymer_share = n_polymer / sum(n_polymer), .by = c(id, stage))
  pairs <- density |>
    select(id, stage, n_window, n_dense, n_light, dense_share, dense_share_with_unknown_as_dense) |>
    tidyr::pivot_wider(names_from = stage, values_from = -c(id, stage)) |>
    mutate(date = as.Date(str_extract(id, "[0-9]{8}"), "%Y%m%d"),
           after_minus_before_dense_share = dense_share_after - dense_share_before,
           after_minus_before_with_unknown_as_dense =
             dense_share_with_unknown_as_dense_after - dense_share_with_unknown_as_dense_before,
           post_pre_count_ratio = n_window_after / n_window_before,
           post_pre_dense_count_ratio = n_dense_after / n_dense_before,
           post_pre_light_count_ratio = n_light_after / n_light_before,
           dense_to_light_ratio_of_post_pre_ratios = post_pre_dense_count_ratio / post_pre_light_count_ratio)
  difference <- pairs$after_minus_before_dense_share
  ci <- mean(difference) + c(-1, 1) * qt(.975, length(difference) - 1) *
    sd(difference) / sqrt(length(difference))
  paired_summary <- pairs |>
    summarise(n_pairs = n(), dense_share_before = mean(dense_share_before),
              dense_share_after = mean(dense_share_after),
              n_pairs_with_lower_dense_share_after = sum(after_minus_before_dense_share < 0),
              after_minus_before_dense_share = mean(after_minus_before_dense_share),
              after_minus_before_with_unknown_as_dense = mean(after_minus_before_with_unknown_as_dense),
              ci95_low = ci[1], ci95_high = ci[2],
              median_dense_to_light_post_pre_ratio = median(dense_to_light_ratio_of_post_pre_ratios),
              post_pre_dense_count_ratio = sum(n_dense_after) / sum(n_dense_before),
              post_pre_light_count_ratio = sum(n_light_after) / sum(n_light_before),
              dense_to_light_ratio_of_post_pre_ratios =
                post_pre_dense_count_ratio / post_pre_light_count_ratio,
              note = paste("Paired t interval over four samples on two calendar dates.",
                           "Count ratios measure observed scan yield. Recovery is unidentified."))
  date_summary <- pairs |>
    summarise(n_pairs = n(), after_minus_before_dense_share = mean(after_minus_before_dense_share),
              .by = date) |>
    mutate(note = "Depths and rivers on the same calendar date contribute a single mean contrast")
  compare_stages <- function(scans, scope) {
    scans |> group_by(id) |> group_modify(function(d, key) {
      qaqc_density_positions(filter(d, stage == "before"), filter(d, stage == "after"))
    }) |> ungroup() |>
      mutate(position_scope = scope,
             note = "Scan-local centroids; determining particle identity requires registered maps")
  }
  scope <- sprintf("QC-passed %g-%g um", lim[["lo"]], lim[["hi"]])
  positions <- bind_rows(compare_stages(in_window, scope),
                         compare_stages(scans, "All candidate plastic rows"))
  # A suffixed scan with the same base run name is separately auditable.
  suffixed <- scans |> filter(grepl("_(lft|rt)_[0-9]+$", sample_id), in_window) |>
    mutate(base_run = sub("_[0-9]+$", "", sample_id))
  repeat_positions <- suffixed |> group_by(id, sample_id, base_run) |> group_modify(function(d, key) {
    qaqc_density_positions(filter(scans, in_window, sample_id == key$base_run), d)
  }) |>
    ungroup() |>
    mutate(position_scope = scope,
           note = "Base and suffixed run comparison; stage is post-separation in both")
  bind_rows(mutate(runs, block = "run inventory"),
            mutate(density, block = "stage summaries"),
            mutate(mix, block = "stage polymer composition"),
            mutate(pairs, block = "paired samples"),
            mutate(paired_summary, block = "paired summary"),
            mutate(date_summary, block = "paired differences by date"),
            mutate(positions, block = "before-after position diagnostic"),
            mutate(repeat_positions, block = "suffixed-run position diagnostic"),
            tibble(block = "interpretation",
                   note = paste("Run names and polymer changes are consistent with different deposits or",
                                "fractions of the same parent sample. Filter lineage and scan registration",
                                "are unavailable. Independence, particle overlap, and recovery cannot be established.")))
}

qaqc_concentration_rows <- function(window, conc) {
  conc |> select(id, river, date, aliquot_factor) |>
    left_join(count(window, id, name = "n_window"), by = "id") |>
    mutate(n_window = coalesce(n_window, 0L), corrected_count = n_window * aliquot_factor,
           concentration_L = corrected_count / SAMPLE_VOLUME_L)
}

qaqc_headline <- function(label, window, conc, polymers, include_locations = FALSE) {
  counts <- qaqc_concentration_rows(window, conc)
  shares <- qaqc_sample_shares(window, polymers)
  out <- function(samples, group) {
    stats <- samples |> summarise(n_samples = n(), n_window = sum(n_window),
                                  n_samples_with_zero = sum(n_window == 0),
                                  corrected_count = sum(corrected_count),
                                  mean_concentration_L = mean(concentration_L),
                                  median_concentration_L = median(concentration_L))
    composition <- shares |> filter(id %in% samples$id) |>
      summarise(n_samples_with_composition = n(), n_polymer = sum(n_polymer),
                mean_sample_share = mean(share), .by = polymer)
    bind_rows(mutate(stats, block = "concentration"),
              mutate(composition, block = "polymer composition")) |>
      mutate(group = group, scenario = label)
  }
  all <- out(counts, "Overall")
  if (!include_locations) return(all)
  bind_rows(all,
            bind_rows(lapply(split(counts, counts$river), function(d) out(d, as.character(d$river[1])))),
            out(filter(counts, river == "Carmel", date == as.Date("2023-12-07")), "Carmel 2023-12-07"))
}

qaqc_joint_sensitivity <- function(post_window, conc, blank_table) {
  blank_mean <- blank_table |>
    filter(block == "blank statistics", scenario == "all measured", blank_type == "field blank") |>
    pull(mean_count)
  stopifnot(length(blank_mean) == 1L, is.finite(blank_mean))
  values <- qaqc_concentration_rows(post_window, conc) |>
    mutate(adjusted_count = pmax(corrected_count - blank_mean, 0))
  groups <- bind_rows(mutate(values, group = "Overall"),
                      mutate(filter(values, river == "Carmel"), group = "Carmel"),
                      mutate(filter(values, river == "Carmel", date == as.Date("2023-12-07")),
                             group = "Carmel 2023-12-07"))
  groups |>
    summarise(n_samples = n(), n_samples_with_zero = sum(adjusted_count == 0),
              n_window = sum(n_window), corrected_count = sum(adjusted_count),
              mean_concentration_L = mean(adjusted_count) / SAMPLE_VOLUME_L,
              median_concentration_L = median(adjusted_count) / SAMPLE_VOLUME_L, .by = group) |>
    mutate(block = "concentration", scenario = "Exclude PreDS scans and subtract mean field blank",
           field_blank_mean_count = blank_mean,
           rule = "Subtract the whole field-blank mean from whole-sample counts and floor at zero")
}

qaqc_correlation_by_polymer <- function(window) {
  window |>
    summarise(n_particles = n(), median_max_cor_val = median(max_cor_val),
              n_le_0_70 = sum(max_cor_val <= .70), n_le_0_75 = sum(max_cor_val <= .75),
              share_le_0_70 = n_le_0_70 / n_particles, share_le_0_75 = n_le_0_75 / n_particles,
              .by = material_class) |>
    mutate(polymer = coalesce(unname(RIVER_PLOT_POLYMERS[material_class]), material_class),
           .before = material_class) |>
    arrange(desc(n_particles), polymer)
}

qaqc_verification <- function(window, cap = 15L, seed = QAQC_SEED) {
  candidates <- window |>
    transmute(sample_id, river_sample_id = id, particle_id, centroid_x, centroid_y,
              material_class, max_cor_val, length_um = max_length_um,
              polymer_group = coalesce(unname(QAQC_MAIN_POLYMERS[material_class]), "other"),
              length_class = cut(length_um, c(115, 150, 212, 480), right = FALSE,
                                 labels = c("[115,150)", "[150,212)", "[212,480)"))) |>
    arrange(polymer_group, length_class, sample_id, particle_id)
  stopifnot(all(!is.na(candidates$length_class)),
            !anyDuplicated(candidates[c("sample_id", "particle_id")]))
  strata <- group_by(candidates, polymer_group, length_class)
  drawn <- withr::with_seed(seed, group_modify(strata, function(d, key) {
    slice_sample(d, n = min(cap, nrow(d)))
  }))
  list(
    subsample = drawn |> ungroup() |>
      relocate(sample_id, river_sample_id, particle_id) |>
      mutate(verified_class = "", verified_ok = "", analyst = ""),
    strata = count(candidates, polymer_group, length_class, name = "n_available") |>
      mutate(n_drawn = pmin(n_available, cap))
  )
}

qaqc_verification_design <- function(strata, assumed_confirmation = .90) {
  z <- qnorm(.975)
  strata |>
    summarise(n_available = sum(n_available), n_drawn = sum(n_drawn), n_strata = n(),
              .by = polymer_group) |>
    mutate(assumed_confirmation,
           wilson_95_half_width = z * sqrt(assumed_confirmation * (1 - assumed_confirmation) / n_drawn +
                                           z^2 / (4 * n_drawn^2)) / (1 + z^2 / n_drawn),
           note = "Nominal binomial precision at 90% confirmation; not a design-weighted population interval")
}

qaqc_library_agreement <- function(path, window) {
  library <- read.csv(path, na.strings = c("NA", ""), stringsAsFactors = FALSE) |> as_tibble()
  expected <- list(
    "ethylene-vinyl acetate" = "polyethylene-vinyl acetate",
    "poly(acrylamide/amid)s" = "polyamides",
    "poly(esters/ethers/diglycidylethers/terephthalates)s" =
      c("polyesters", "polyethers", "polydiglycidyl ethers"),
    "poly(ethylene)" = "polyethylene",
    "poly(propylene)" = "polypropylene",
    "poly(tetrafluoroethylene)" = "polytetrafluoroethylene",
    "polyacrylates (propenoates)" = "polyacrylates",
    "polyhaloolefins (vinylhalides)" = "polyhaloolefins",
    "polystyrenes (polyphenylethylenes, -methylstyrene)" = "polystyrenes",
    "polyurethanes (isocyanates)" = "polyurethanes",
    "cellulose derivatives (ether cellulose)" = "cellulose derivatives"
  )
  lab_counts <- count(window, material_class_lab = polymer, name = "actual_particles") |>
    full_join(count(library, material_class_lab, wt = particles, name = "library_particles"),
              by = "material_class_lab")
  stopifnot(all(!is.na(lab_counts$actual_particles)),
            all(lab_counts$actual_particles == lab_counts$library_particles))
  scored <- library |> group_by(material_class_lab) |>
    mutate(agreement = case_when(
      is.na(library_material_class) ~ "unmapped",
      library_material_class %in% (expected[[cur_group()$material_class_lab]] %||% cur_group()$material_class_lab) ~ "agree",
      TRUE ~ "different"),
      polyacrylamide = grepl("polyacrylamide|poly\\(acrylamide", library_material_class, ignore.case = TRUE) |
        grepl("polyacrylamide|poly\\(acrylamide", library_spectrum_identity, ignore.case = TRUE)) |>
    ungroup()
  summary <- scored |>
    summarise(n_total = sum(particles), n_agree = sum(particles[agreement == "agree"]),
              n_different = sum(particles[agreement == "different"]),
              n_unmapped = sum(particles[agreement == "unmapped"]),
              n_polyacrylamide = sum(particles[polyacrylamide]), .by = material_class_lab) |>
    mutate(n_mapped = n_total - n_unmapped, agreement_all = n_agree / n_total,
           agreement_mapped = if_else(n_mapped > 0, n_agree / n_mapped, NA_real_))
  crosswalk <- scored |>
    count(material_class_lab, library_material_class, agreement, wt = particles, name = "n_total")
  overall <- summary |>
    summarise(across(c(n_total, n_agree, n_different, n_unmapped, n_mapped, n_polyacrylamide), sum),
              agreement_all = n_agree / n_total, agreement_mapped = n_agree / n_mapped)
  bind_rows(mutate(overall, block = "overall"),
            mutate(summary, block = "by laboratory class"),
            mutate(crosswalk, block = "laboratory-by-library crosswalk"))
}

run_qaqc_revision <- function(output_dir = river_output_path("revision1")) {
  river_check_output(output_dir)
  raw <- read_river_records()
  summary <- read_river_records(QAQC_SUMMARY)
  optical <- readRDS(QAQC_OPTICAL)
  inputs <- read_river_concentration_bases(QAQC_SUMMARY)
  samples <- inputs$raw$samples
  particles <- inputs$particles
  lim <- inputs$lim
  recon <- qaqc_reconcile(raw, samples, particles, lim)
  window <- inputs$main$shapes
  conc <- recon$concentrations
  polymers <- sort(unique(window$polymer))
  threshold <- bind_rows(lapply(c(.66, .70, .75, .80), function(cutoff) {
    retained <- window[recon$window$max_cor_val > cutoff, ]
    qaqc_headline("spectral QC threshold", retained, conc, polymers) |>
      mutate(correlation_strictly_greater_than = cutoff)
  }))
  blank_analysis <- qaqc_blank_analysis(inputs)
  post_window <- filter(window, !pre_ds)
  exclude_preds <- bind_rows(
    qaqc_headline("All scans", window, conc, polymers, include_locations = TRUE),
    qaqc_headline("Exclude PreDS scans", post_window, conc, polymers, include_locations = TRUE),
    qaqc_joint_sensitivity(post_window, conc, blank_analysis$blanks)
  )
  tables <- c(list(reconciliation = recon$table,
                   reconciliation_by_sample = recon$by_sample,
                   dropped_samples = qaqc_dropped_samples(raw, summary, optical, conc, lim),
                   subsampling = qaqc_subsampling(recon$qc, recon$window, conc)),
              blank_analysis,
              list(spikes = qaqc_spikes(raw, summary),
                   large_particles = qaqc_large_particles(particles, optical),
                   large_blanks = qaqc_large_blanks(optical),
                   protocol = qaqc_protocol(conc, window, polymers),
                   density_separation = qaqc_density_separation(recon$eligible, lim),
                   exclude_preds = exclude_preds,
                   threshold = threshold,
                   correlation_by_polymer = qaqc_correlation_by_polymer(recon$window)))
  if (river_r3_settings()) {
    # Summarize the historical design in memory. Leave the blinded files alone.
    verification <- qaqc_verification(recon$window)
    tables$verification_design <- qaqc_verification_design(verification$strata)
    tables$library_agreement <- qaqc_library_agreement(file.path(QAQC_OUTPUT, "library_identity.csv"), window)
  }
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  for (name in names(tables)) {
    write.csv(tables[[name]], file.path(output_dir, paste0("qaqc_", name, ".csv")),
              row.names = FALSE, na = "")
  }
  invisible(tables)
}

if (sys.nframe() == 0L) run_qaqc_revision()

# Contamination in blanks: the detection limit defined by SWB-MP1-rev1, and the
# effect of subtracting field blanks on every main result.
# Run from the repository root with Rscript R/blank_correction.R (about 10 s).
#
# SWB-MP1-rev1 (Sections 9.2.1.2 and 9.3.1.3) defines a minimum detectable amount
# from replicate blanks and does not permit blank correction. The uncorrected
# values therefore stay the primary results and the corrected values go beside them.
suppressPackageStartupMessages(source("R/psd_lattice.R", local = TRUE, encoding = "UTF-8"))
source("R/river_concentrations.R", local = TRUE, encoding = "UTF-8")
source("R/flux_scenarios.R", local = TRUE, encoding = "UTF-8")

BLANK_BOOT <- 10000L
BLANK_SEED <- 40927L

# SWB-MP1-rev1, Section 9.2.1.2: particles per blank.
blank_mda <- function(counts) {
  mean(counts) + 3 + 3.29 * sd(counts) * sqrt(1 + 1 / length(counts))
}

blank_mda_table <- function(blanks, conc) {
  types <- list("field blank" = "field blank", "lab blank" = "lab blank",
                pooled = c("field blank", "lab blank"))
  row <- function(name, x, scenario, excluded) {
    mda <- blank_mda(x)
    whole <- conc$n_window * conc$aliquot_factor
    below <- whole < mda
    replaced <- function(v) mean(if_else(below, v, whole)) / SAMPLE_VOLUME_L
    tibble(blank_type = name, scenario, n_blanks = length(x), n_positive = sum(x > 0),
           mean_count = mean(x), sd_count = sd(x), median_count = median(x), max_count = max(x),
           mda_count = mda, mda_L = mda / SAMPLE_VOLUME_L, n_samples = nrow(conc),
           n_below = sum(below), n_at_or_above = sum(!below),
           mean_replace_zero_L = replaced(0), mean_replace_mda_L = replaced(mda), n_excluded = excluded)
  }
  bind_rows(lapply(names(types), function(name) {
    x <- blanks$n_window[blanks$blank_type %in% types[[name]]]
    keep <- x < max(x)
    bind_rows(row(name, x, "all measured", 0L),
              row(name, x[keep], "without the highest count (all ties)", sum(!keep)))
  }))
}

# Whole-sample counts minus the mean count in blanks. Nothing is floored at zero,
# because flooring would bias the mean upward. Dates and blanks are both resampled.
blank_corrected_concentration <- function(conc, counts, n_boot = BLANK_BOOT) {
  boot <- psd_date_bootstrap(conc, n_boot)
  set.seed(BLANK_SEED)
  b <- colMeans(matrix(sample(counts, length(counts) * n_boot, replace = TRUE), nrow = length(counts))) /
    SAMPLE_VOLUME_L
  background <- mean(counts) / SAMPLE_VOLUME_L
  groups <- c(list(Overall = names(boot$sampled)), as.list(setNames(names(boot$sampled), names(boot$sampled))))
  bind_rows(lapply(names(groups), function(g) {
    x <- if (g == "Overall") conc$conc_L else conc$conc_L[conc$river == g]
    draw <- colMeans(do.call(rbind, boot$sampled[groups[[g]]]), na.rm = TRUE)
    before <- lattice_q(draw)
    after <- lattice_q(draw - b)
    tibble(group = g, n_samples = length(x), mean_L = mean(x), mean_low95_L = before[1], mean_high95_L = before[2],
           background_L = background, corrected_mean_L = mean(x) - background,
           corrected_low95_L = after[1], corrected_high95_L = after[2],
           median_L = median(x), corrected_median_L = median(x) - background,
           blank_percent = 100 * background / mean(x),
           n_at_or_below_background = sum(x <= background))
  }))
}

# Subtracting one constant leaves ranks unchanged, so rank tests on date means
# apply equally before and after blank subtraction.
blank_rank_tests <- function(conc) {
  dates <- conc |> summarise(conc_L = mean(conc_L), .by = c(river, season, date))
  paired <- conc |> select(river, date, depth, conc_L) |>
    tidyr::pivot_wider(names_from = depth, values_from = conc_L) |> tidyr::drop_na()
  k <- kruskal.test(conc_L ~ river, dates)
  s <- wilcox.test(conc_L ~ season, dates, exact = FALSE)
  d <- wilcox.test(paired$surface, paired$subsurface, paired = TRUE, exact = FALSE)
  tibble(comparison = c("rivers", "seasons", "depths"),
         test = c("Kruskal-Wallis", "Wilcoxon rank-sum", "Wilcoxon signed-rank"),
         n = c(nrow(dates), nrow(dates), nrow(paired)), p = c(k$p.value, s$p.value, d$p.value))
}

# Net length distribution: the summed river counts in each interval minus the
# mean blank count in that interval times the number of samples.
blank_corrected_slope <- function(parts, samples, blank_particles, n_blanks, lim, n_boot = LATTICE_BOOT) {
  measured <- lattice_measurement(parts$length_um)
  support <- lattice_support(measured$length_um)
  study <- lattice_study_window(parts, samples, support, lim, "atom_interval", n_boot = n_boot, partial_pool = FALSE)
  spec <- study$spec
  cell <- lattice_cells(blank_particles$length_um, spec)
  by_blank <- lattice_counts(cell, blank_particles$blank, rep(1, nrow(blank_particles)), length(spec$x), n_blanks)
  dates <- lattice_date_counts(parts, spec, study$bootstrap, "weighted")$count
  rivers <- study$bootstrap$river_rows
  river_draw <- Reduce(`+`, Map(function(i, w) dates[, i, drop = FALSE] %*% cbind(1, w), rivers, study$bootstrap$weights))
  # Some dates have one sample, so the number of samples differs among draws.
  key <- function(d) paste(d$river, d$date)
  per_date <- as.numeric(table(factor(key(samples), key(study$bootstrap$dates))))
  stopifnot(sum(per_date) == nrow(samples))
  n_samples <- drop(Reduce(`+`, Map(function(i, w) per_date[i] %*% cbind(1, w), rivers, study$bootstrap$weights)))
  set.seed(BLANK_SEED)
  pick <- cbind(1, matrix(rmultinom(n_boot, n_blanks, rep(1, n_blanks)), nrow = n_blanks))
  # Net counts can be negative in some intervals. The score equation still has a
  # solution, but this is a sensitivity result and not a likelihood fit.
  net <- river_draw - sweep(by_blank %*% pick / n_blanks, 2, n_samples, "*")
  a <- lattice_fit(net, spec, rep(1000, ncol(net)))
  ci <- lattice_q(a[-1])
  tibble(slope = study$fits[[PSD_POOLED]]$slope[1], corrected_slope = a[1], corrected_low95 = ci[1],
         corrected_high95 = ci[2], n_blank_particles = sum(by_blank), n_boot = sum(is.finite(a[-1])))
}

blank_corrected_polymers <- function(counts, n_samples, n_blanks) {
  river <- counts |> filter(sample_type == "river water") |>
    summarise(river = sum(extrapolated_particles), .by = polymer)
  blank <- counts |> filter(sample_type == "field blank") |>
    summarise(blank = sum(observed_particles) / n_blanks * n_samples, .by = polymer)
  full_join(river, blank, by = "polymer") |>
    mutate(across(c(river, blank), \(x) coalesce(x, 0)), net = river - blank,
           percent = 100 * river / sum(river), corrected_percent = 100 * net / sum(net)) |>
    arrange(desc(river))
}

blank_corrected_flux <- function(conc, counts, scenarios, n_draw = 20000L) {
  background <- mean(counts) / SAMPLE_VOLUME_L
  out <- scenarios |> transmute(scenario, percentile, river, volume_L, particles,
                                corrected_particles = particles - background * volume_L)
  main <- filter(scenarios, scenario == "a: season 1 constant", percentile == "90", river != "Total")
  season <- filter(conc, season == "Season 1")
  samples <- split(season, factor(season$river, main$river))
  stats <- flux_pooled_stats(flux_date_means(samples))
  set.seed(BLANK_SEED)
  draws <- flux_lognormal(stats, stats, n_draw)
  b <- colMeans(matrix(sample(counts, length(counts) * n_draw, replace = TRUE), nrow = length(counts))) / SAMPLE_VOLUME_L
  net <- sweep(draws - b, 2, main$volume_L, "*")
  net <- cbind(net, Total = rowSums(net))
  ci <- matrixStats::colQuantiles(net, probs = c(.025, .975))
  interval <- tibble(scenario = "a: season 1 constant", percentile = "90", river = colnames(net),
                     corrected_low95 = ci[, 1], corrected_high95 = ci[, 2])
  left_join(out, interval, by = c("scenario", "percentile", "river"))
}

run_blank_correction <- function(out = river_output_path("revision1")) {
  river_check_output(out)
  bases <- read_river_concentration_bases()
  parts <- bases$particles
  conc <- bases$main$samples
  blanks <- bases$blank_inventory |> filter(used, in_main_basis) |>
    transmute(id, blank_type = type, n_window = plastic_count_main)
  field <- blanks$n_window[blanks$blank_type == "field blank"]

  # Lengths of the same field-blank particles that enter the counts above.
  rec <- read_river_records() |>
    filter(sample_type == "field blank", !material_class %in% c("mineral", "organic matter"))
  rec <- rec[spectra_qc_pass(rec), ] |> filter(in_limits(max_length_um, bases$lim))
  field_lengths <- tibble(length_um = rec$max_length_um,
                          blank = match(river_blank_id(rec$Client_ID_MSSupdate), unique(river_blank_id(rec$Client_ID_MSSupdate))))
  stopifnot(nrow(field_lengths) == sum(field), max(field_lengths$blank) <= length(field))

  scenarios <- read.csv(file.path(out, "flux_scenarios.csv")) |> mutate(percentile = as.character(percentile))
  tables <- list(
    blank_mda = blank_mda_table(blanks, conc),
    blank_corrected_concentration = blank_corrected_concentration(conc, field),
    blank_rank_tests = blank_rank_tests(conc),
    blank_corrected_slope = blank_corrected_slope(parts, read_river_samples(), field_lengths, length(field), bases$lim),
    blank_corrected_polymers = blank_corrected_polymers(bases$main$counts, nrow(conc), length(field)),
    blank_corrected_flux = blank_corrected_flux(conc, field, scenarios))
  for (n in names(tables)) readr::write_csv(tables[[n]], file.path(out, paste0(n, ".csv")))
  invisible(tables)
}

if (sys.nframe() == 0L) {
  t <- system.time(res <- run_blank_correction())[["elapsed"]]
  for (n in names(res)) { cat("\n==", n, "\n"); print(as.data.frame(res[[n]]), digits = 3) }
  cat(sprintf("Blank correction completed in %.1f seconds.\n", t))
}

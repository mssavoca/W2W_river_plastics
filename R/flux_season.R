# November–May transport past the gauges for the river manuscript.
source("R/blank_correction.R", local = TRUE, encoding = "UTF-8")

flux_season_volume <- function(hours, dates, reference) {
  stopifnot(all(vapply(hours, function(h) all(is.finite(h$volume_L)), logical(1))))
  volume <- flux_volume(hours)
  rivers <- names(volume)
  ref <- reference[match(rivers, reference$river), ]
  stopifnot(isTRUE(all.equal(unname(volume), ref$volume_L / ref$season_discharge_share,
                            tolerance = 1e-12)))
  above <- function(h, q) sum(h$volume_L[h$flow_m3s > q])
  rows <- bind_rows(lapply(rivers, function(river) {
    h <- hours[[river]]
    all_dates <- dates[dates$river == river, ]
    inside <- subset(all_dates, date %in% h$date)
    stopifnot(nrow(inside) > 0L, all(is.finite(all_dates$flow_m3s)))
    max_daily <- max(inside$flow_m3s)
    rating_cap <- max(all_dates$flow_m3s)
    data.frame(river, n_hours = nrow(h), hours_filled = sum(h$filled),
               n_sampling_dates = nrow(inside),
               sampling_dates = paste(sort(inside$date), collapse = " | "),
               n_river_dates = nrow(inside), volume_L = volume[[river]],
               highest_sampled_daily_m3s = max_daily, rating_curve_cap_m3s = rating_cap,
               volume_above_sampled_daily_L = above(h, max_daily),
               volume_above_rating_curve_cap_L = above(h, rating_cap),
               first_high_flow_volume_L = ref$volume_L[match(river, ref$river)])
  }))
  observed_dates <- sort(unique(dates$date[dates$date %in% hours[[1L]]$date]))
  stopifnot(length(unique(rows$n_hours)) == 1L)
  total <- summarise(rows, across(c(hours_filled, n_river_dates, volume_L,
                                    volume_above_sampled_daily_L, volume_above_rating_curve_cap_L,
                                    first_high_flow_volume_L), sum))
  bind_rows(rows, mutate(total, river = "Total", n_hours = rows$n_hours[1L],
                         n_sampling_dates = length(observed_dates),
                         sampling_dates = paste(observed_dates, collapse = " | "))) |>
    mutate(gauge_hours = n_hours * if_else(river == "Total", length(rivers), 1L),
           volume_share_above_sampled_daily = volume_above_sampled_daily_L / volume_L,
           volume_share_above_rating_curve_cap = volume_above_rating_curve_cap_L / volume_L,
           first_high_flow_share = first_high_flow_volume_L / volume_L)
}

flux_season_interp_weights <- function(hour, volume, knots) {
  stopifnot(length(hour) == length(volume), length(knots) > 0L, !is.unsorted(knots, strictly = TRUE))
  if (length(knots) == 1L) return(sum(volume))
  # Integrate each linear interpolation basis once, including the held endpoints.
  x <- as.numeric(knots)
  vapply(seq_along(x), function(i) {
    basis <- as.numeric(seq_along(x) == i)
    sum(approx(x, basis, xout = as.numeric(hour), rule = 2)$y * volume)
  }, numeric(1))
}

flux_season_interpolated <- function(samples, hours, base_draws) {
  dates <- lapply(samples, storm_date_clusters)
  particles <- Map(function(h, d) {
    noon <- as.POSIXct(paste(d$date, "12:00:00"), tz = STORM_TZ)
    weights <- flux_season_interp_weights(h$hour + 1800, h$volume_L, noon)
    sum(weights * d$sum_conc_L / d$n)
  }, hours, dates)
  particles <- unlist(particles)
  # Uncertainty in the river-wide scale uses the same draws as the constant scenario.
  draws <- sweep(base_draws, 2, particles / flux_centers(samples), "*")
  list(particles = particles, draws = draws)
}

flux_season_summary <- function(scenarios) {
  totals <- subset(scenarios, river == "Total", select = c(family, scenario, particles, low95, high95))
  limits <- summarise(totals, family_min_particles = min(particles),
                      family_max_particles = max(particles), .by = family)
  conc <- subset(limits, family == "concentration")
  left_join(totals, limits, by = "family") |>
    mutate(concentration_min_particles = conc$family_min_particles,
           concentration_max_particles = conc$family_max_particles)
}

plot_season_flux <- function(data) {
  library(ggplot2)
  daily <- subset(data, series == "daily flow")
  sample <- subset(data, series == "sample")
  totals <- subset(data, panel == "B")
  blue <- "steelblue4"
  maroon <- "maroon"
  scales_by_river <- lapply(names(FLUX_AREA_MI2), function(river) {
    k <- daily$flow_scale[match(river, daily$river)]
    breaks <- scales::breaks_extended(n = 3)
    scale_y_continuous(breaks = breaks, labels = scales::label_number(),
                       sec.axis = sec_axis(function(z) z / k, breaks = breaks,
                                           labels = scales::label_number(), name = "Daily flow (m\u00b3/s)"))
  })
  common <- theme_minimal(base_size = 8) +
    theme(panel.grid.minor = element_blank(), axis.text = element_text(size = 7),
          plot.title = element_text(face = "bold", size = 10))
  a <- ggplot() +
    geom_line(data = daily, aes(date, flow_m3s * flow_scale), colour = blue, linewidth = .32) +
    geom_point(data = sample, aes(date, conc_L), colour = maroon, size = 1.1, alpha = .85) +
    ggh4x::facet_wrap2(vars(river), ncol = 1, scales = "free_y") +
    ggh4x::facetted_pos_scales(y = scales_by_river) +
    scale_y_continuous(sec.axis = dup_axis(name = "Daily flow (m\u00b3/s)")) +
    scale_x_date(breaks = seq(FLUX_START[1], FLUX_END[1], by = "month"), date_labels = "%b",
                 limits = c(FLUX_START[1], FLUX_END[1]), expand = expansion(mult = .02)) +
    labs(title = "A   November 2023 to May 2024", x = NULL, y = "Microplastics (particles/L)") +
    common + theme(strip.text = element_text(face = "bold", size = 8),
                   panel.spacing.y = grid::unit(2, "mm"),
                   axis.text.y.left = element_text(colour = maroon),
                   axis.title.y.left = element_text(colour = maroon),
                   axis.text.y.right = element_text(colour = blue),
                   axis.title.y.right = element_text(colour = blue))
  headings <- totals[!duplicated(totals$heading), ]
  x_left <- min(totals$low95_billions) / 1.4
  b <- ggplot(totals, aes(y = plot_y)) +
    geom_segment(aes(x = low95_billions, xend = high95_billions, yend = plot_y, colour = family),
                 linewidth = .5) +
    geom_point(aes(x = particles_billions, colour = family), size = 1.8) +
    geom_text(aes(x = x_left, y = plot_y + .34, label = scenario), hjust = 0,
              size = 7.25, size.unit = "pt") +
    geom_text(data = headings, aes(x = x_left, y = plot_y + 1.02, label = heading), hjust = 0,
              size = 7.8, size.unit = "pt", fontface = "bold") +
    scale_colour_manual(values = c(concentration = "#1D6286", treatment = "#62666B"), guide = "none") +
    scale_x_log10(breaks = as.vector(outer(c(1, 3), 10^(0:4))), labels = scales::label_comma(),
                  limits = c(x_left, max(totals$high95_billions) * 1.15), expand = expansion(0)) +
    scale_y_continuous(breaks = NULL, limits = c(.55, max(totals$plot_y) + 1.5),
                       expand = expansion(0)) +
    labs(title = "B   Four-river total", x = "Transport past gauges (billion particles)", y = NULL,
         caption = sprintf("%s. Lines show 95%% intervals.",
                           river_window_label(c(lo = data$size_lo_um[1], hi = data$size_hi_um[1])))) +
    common + theme(panel.grid.major.y = element_blank(),
                   axis.ticks.x = element_line(colour = "grey70"),
                   axis.line.x = element_line(colour = "grey70"),
                   plot.caption = element_text(size = 7, hjust = 0))
  patchwork::wrap_plots(patchwork::wrap_elements(full = a), patchwork::wrap_elements(full = b),
                        widths = c(.51, .49))
}

run_flux_season <- function(n_draw = 20000L, n_sim = 3000L, seed = 194713L) {
  set.seed(seed)
  bases <- read_river_concentration_bases()
  conc <- bases$main$samples
  gauges <- read_flux_gauges("data_input/usgs")
  periods <- flux_periods(gauges, conc)
  dates <- flux_cq_data(conc, gauges, periods)
  ref <- if (river_r3_settings()) {
    # Preserve the precision of the stored R3 discharge reference.
    read.csv(river_output_path("revision1", "flux_periods.csv"))
  } else periods$table
  ref <- subset(ref, percentile == "90")
  rivers <- names(gauges)
  hours <- lapply(seq_along(FLUX_START), function(s) lapply(gauges, function(g) g$hourly[[s]]))
  volume_table <- bind_rows(lapply(seq_along(hours), function(s) {
    season_name <- paste("Season", s)
    mutate(flux_season_volume(hours[[s]], dates, subset(ref, season == season_name)),
           season = season_name, start_date = FLUX_START[s], end_date = FLUX_END[s],
           timezone = STORM_TZ, .before = 1)
  }))
  samples_for <- function(data, s) {
    keep <- subset(data, season == paste("Season", s) & date >= FLUX_START[s] & date <= FLUX_END[s])
    split(keep, factor(keep$river, rivers))
  }
  samples <- samples_for(conc, 1)
  stopifnot(sum(vapply(samples, nrow, integer(1))) == sum(conc$season == "Season 1"))
  volume <- flux_volume(hours[[1L]])
  stats <- flux_pooled_stats(flux_date_means(samples))
  base_draws <- flux_lognormal(stats, stats, n_draw)
  base_particles <- flux_centers(samples) * volume
  particle_draws <- sweep(base_draws, 2, volume, "*")
  sample_counts <- vapply(samples, nrow, integer(1))
  pack <- function(label, particles, draws, note, n_samples = sample_counts, n_dates = stats$n) {
    result <- flux_scenario(label, NA_character_, volume, particles, draws, note,
                            n_samples = n_samples, n_dates = n_dates)
    result$note[result$river == "Total"] <- note
    select(result, scenario, river, volume_L, particles, low95, high95, n_samples, n_dates, n_draws, note)
  }
  const_note <- "Arithmetic sample mean; interval from log-normal date means with shared river variance."
  constant <- pack("Constant concentration", base_particles, particle_draws, const_note)
  sample_info <- select(conc, id, river, depth, date, season, aliquot_factor)
  post_ds <- samples_for(sample_concentrations(subset(bases$particles, !pre_ds), sample_info, bases$lim), 1)
  filtered <- list("Without Carmel samples of 7 Dec 2023" = flux_without_carmel_dec7(samples),
                   "Without scans before density separation" = post_ds,
                   "Both exclusions" = flux_without_carmel_dec7(post_ds))
  filtered_rows <- lapply(names(filtered), function(label) {
    keep <- filtered[[label]]
    fit <- flux_pooled_stats(flux_date_means(keep))
    pack(label, flux_centers(keep) * volume, sweep(flux_lognormal(fit, fit, n_draw), 2, volume, "*"),
         paste(const_note, "Variance refitted after exclusions."), vapply(keep, nrow, integer(1)), fit$n)
  })
  interp <- flux_season_interpolated(samples, hours[[1L]], base_draws)
  interpolated <- pack("Interpolated between sample dates", interp$particles, interp$draws,
                       paste("Pacific noon date means; hourly midpoints; endpoint means held.",
                             "Each constant-scenario log-normal draw divided by the river's arithmetic mean",
                             "scales its entire interpolated profile; profile shape is fixed."))
  curve_scenario <- function(supply, dates) {
    d <- if (supply) subset(dates, season == "Season 1") else dates
    curve <- flux_curve(d, if (supply) "cumulative_q" else "log_q", n_draw, declining = supply)
    predicted <- lapply(rivers, function(river) {
      h <- hours[[1L]][[river]]
      x <- if (supply) h$cumulative_q else
        flux_log_q(pmin(h$flow_m3s / FLUX_AREA_MI2[[river]], max(curve$q_by_river[[river]])), d$q_offset[1L])
      flux_curve_event(curve, river, x, h)
    })
    draws <- do.call(cbind, lapply(predicted, `[[`, "draws"))
    colnames(draws) <- rivers
    note <- if (supply) "Season 1 fit with shared nonpositive slope and Duan smearing." else
      "Two-season fit with river intercepts and Duan smearing; capped at each river's highest sampled daily flow."
    pack(if (supply) "Supply-limited curve" else "Capped rating curve",
         vapply(predicted, function(x) sum(x$hourly), numeric(1)), draws, note,
         n_samples = rep(NA_integer_, length(rivers)), n_dates = table(d$river)[rivers])
  }
  curve_rows <- lapply(c(FALSE, TRUE), curve_scenario, dates = dates)
  concentration <- bind_rows(c(list(constant), filtered_rows, list(interpolated), curve_rows))

  # The scenarios that vary concentration over time, repeated without the scans made before density separation.
  early <- withr::with_preserve_seed({
    conc_post <- sample_concentrations(subset(bases$particles, !pre_ds), sample_info, bases$lim)
    dates_post <- flux_cq_data(conc_post, gauges, periods)
    interp_post <- flux_season_interpolated(post_ds, hours[[1L]], base_draws)
    bind_rows(filtered_rows[[2L]],
              pack("Interpolated between sample dates", interp_post$particles, interp_post$draws, "Point estimate only."),
              lapply(c(FALSE, TRUE), curve_scenario, dates = dates_post))
  }) |>
    mutate(scenario = replace(scenario, scenario == "Without scans before density separation", "Constant concentration")) |>
    select(scenario, river, particles_without_early_scans = particles) |>
    left_join(select(concentration, scenario, river, particles_all_scans = particles), by = c("scenario", "river"))
  stopifnot(!anyNA(early))

  field <- subset(bases$blank_inventory, used & in_main_basis & type == "field blank")$plastic_count_main
  stopifnot(length(field) == if (river_particle_export() == "june") 22L else 9L)
  # The existing blank helper selects its interval inputs by the original scenario key.
  blank_input <- mutate(constant, scenario = "a: season 1 constant", percentile = "90")
  blank <- withr::with_preserve_seed(blank_corrected_flux(conc, field, blank_input, n_draw))
  blank <- mutate(constant, scenario = "Mean field blank subtracted", particles = blank$corrected_particles,
                  low95 = blank$corrected_low95, high95 = blank$corrected_high95,
                  note = "Shared resampled field-blank mean subtracted from the log-normal draws without flooring.")
  mda <- blank_mda(field)
  below <- lapply(samples, function(s) s$n_window * s$aliquot_factor < mda)
  mda_rows <- withr::with_preserve_seed(lapply(c(0, mda), function(replacement) {
    set.seed(seed + 1L)
    replaced <- Map(function(s, flag) mutate(s, conc_L = replace(conc_L, flag, replacement / SAMPLE_VOLUME_L)),
                    samples, below)
    means <- vapply(replaced, function(s) storm_boot_mean(storm_date_clusters(s), n_draw), numeric(n_draw))
    out <- pack(if (replacement == 0) "Below detection limit set to zero" else "Below detection limit set to the limit",
                flux_centers(replaced) * volume, sweep(means, 2, volume, "*"),
                "Fixed field-blank minimum detectable amount applied to whole-sample counts; dates resampled in clusters.")
    n_below <- vapply(below, sum, integer(1))
    mutate(out, field_blank_mda_count = mda, n_below_mda = c(n_below, sum(n_below)))
  }))
  recovery_rows <- lapply(c(.6, .7), function(recovery) {
    pack(sprintf("%g%% recovery", 100 * recovery), base_particles / recovery, particle_draws / recovery,
         "Constant-concentration estimates and draws divided by fixed recovery, uniform over size.")
  })
  treatment <- bind_rows(c(list(blank), mda_rows, recovery_rows))

  season2 <- samples_for(conc, 2)
  v2 <- flux_volume(hours[[2L]])
  p2 <- flux_centers(season2) * v2
  n2 <- vapply(season2, nrow, integer(1))
  d2 <- lengths(flux_date_means(season2))
  comparison <- data.frame(scenario = "Constant concentration, November 2024 to May 2025", river = c(rivers, "Total"),
                           volume_L = c(v2, sum(v2)), particles = c(p2, sum(p2)), n_samples = c(n2, sum(n2)),
                           n_dates = c(d2, sum(d2)), n_draws = 0L,
                           note = "Descriptive only; arithmetic sample mean with three sampling dates per river.")
  area <- FLUX_AREA_MI2 * FLUX_KM2_PER_MI2
  area <- c(area, Total = sum(area))
  scenarios <- bind_rows(concentration = concentration, treatment = treatment, season = comparison, .id = "family") |>
    mutate(flow_weighted_conc_L = particles / volume_L, drainage_area_km2 = unname(area[river]),
           particles_per_km2 = particles / drainage_area_km2)
  for (rows in split(scenarios, scenarios$scenario)) {
    sums <- colSums(subset(rows, river != "Total", select = c(volume_L, particles)))
    stopifnot(isTRUE(all.equal(unname(sums), unlist(subset(rows, river == "Total",
                                                         select = names(sums)), use.names = FALSE))))
  }
  stopifnot(isTRUE(all.equal(constant$particles[constant$river != "Total"], unname(base_particles))),
            isTRUE(all.equal(subset(comparison, river != "Total")$particles, unname(flux_centers(season2) * v2))))

  # Recompute the original budget's blank bounds from the shared concentration basis.
  sensitivity <- river_blank_sensitivity(bases$main$samples, river_polymer_matrices(bases$main))
  blank_csv <- textConnection(readr::format_csv(mutate(sensitivity, basis = "main")))
  on.exit(close(blank_csv), add = TRUE)
  budget <- flux_uncertainty_budget(list(samples = samples, volume = volume, base_draws = base_draws),
                                    blank_csv, SAMPLE_VOLUME_L)
  coverage <- flux_coverage_sim(stats, volume, n_sim)
  panels <- bind_rows(lapply(rivers, function(river) {
    daily <- subset(gauges[[river]]$daily, date >= FLUX_START[1] & date <= FLUX_END[1])
    s <- samples[[river]]
    bind_rows(data.frame(panel = "A", series = "daily flow", river, date = daily$date, flow_m3s = daily$flow_m3s,
                         flow_scale = max(s$conc_L) / max(daily$flow_m3s)),
              data.frame(panel = "A", series = "sample", river, date = s$date, sample_id = s$id,
                         depth = s$depth, conc_L = s$conc_L))
  }))
  panel_b <- subset(scenarios, river == "Total" & family != "season") |>
    transmute(panel = "B", series = "total flux interval", river, family, scenario,
              heading = if_else(family == "concentration", "Assumption about concentration",
                                "Treatment of blanks, detection limit, or recovery"),
              plot_y = c(13.5:7.5, 5:1), particles_billions = particles / 1e9,
              low95_billions = low95 / 1e9, high95_billions = high95 / 1e9)
  fig_data <- bind_rows(panels, panel_b) |>
    mutate(river = factor(river, c(rivers, "Total")), size_lo_um = bases$lim[["lo"]],
           size_hi_um = bases$lim[["hi"]], upper_exclusive = TRUE)
  list(tables = list(flux_season = scenarios, flux_season_volume = volume_table, flux_season_budget = budget,
                     flux_season_coverage = coverage, flux_season_without_early_scans = early,
                     flux_season_summary = flux_season_summary(scenarios)),
       fig_data = fig_data)
}

if (sys.nframe() == 0L) {
  elapsed <- system.time({
    results <- run_flux_season()
    out <- river_output_path("revision2")
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    for (name in names(results$tables)) {
      readr::write_csv(results$tables[[name]], file.path(out, paste0(name, ".csv")), na = "")
    }
    stem <- river_figure_path("main", "Fig5_season_flux")
    dir.create(dirname(stem), recursive = TRUE, showWarnings = FALSE)
    readr::write_csv(results$fig_data, paste0(stem, "_data.csv"), na = "")
    ggplot2::ggsave(paste0(stem, ".png"), plot_season_flux(results$fig_data), device = ragg::agg_png,
                    width = 6.5, height = 5, dpi = 300, bg = "white")
  })[["elapsed"]]
  cat(sprintf("Seasonal flux completed in %.1f seconds. Wrote %d scenarios across %d river and total rows.\n",
              elapsed, nrow(results$tables$flux_season_summary), nrow(results$tables$flux_season)))
}

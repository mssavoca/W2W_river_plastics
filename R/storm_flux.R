source("R/river_data.R", local = TRUE)

# Manuscript Figure 5 and its RAW companion from the local USGS cache.

STORM_TZ <- "America/Los_Angeles"
STORM_CFS_TO_M3S <- 0.0283168
STORM_REFERENCE <- as.Date(c("2023-09-01", "2025-09-01"))
STORM_SEASON <- as.Date(c("2023-11-01", "2024-05-31"))
STORM_PLOT_DATES <- as.Date(c("2023-11-15", "2024-05-15"))

storm_windows <- function() {
  data.frame(
    river = c("San Lorenzo", "Pajaro", "Salinas", "Carmel"),
    gauge = c("11161000", "11159500", "11152500", "11143250"),
    start = as.Date(c("2023-12-24", "2024-01-16", "2024-01-30", "2024-01-26")),
    end = as.Date(c("2024-01-09", "2024-01-30", "2024-02-15", "2024-02-15"))
  )
}

read_storm_gauge <- function(window, cache) {
  read_series <- function(prefix, time_column) {
    filename <- paste0(prefix, "_", gsub(" ", "", window$river), ".csv")
    dat <- utils::read.csv(file.path(cache, filename),
                          colClasses = c(site_no = "character"))
    if (!nrow(dat) || anyNA(dat[c("site_no", "river", time_column)]) ||
        any(dat$site_no != window$gauge | dat$river != window$river) ||
        anyDuplicated(dat[[time_column]])) {
      stop("Check gauge, river and timestamps in ", filename)
    }
    dat$flow_m3s <- ifelse(is.finite(dat$flow_cfs) & dat$flow_cfs >= 0,
                          dat$flow_cfs * STORM_CFS_TO_M3S, NA_real_)
    dat
  }
  unit <- read_series("uv", "date_time")
  # Parse the numeric offset, then display the same instant in Pacific time.
  unit$time <- as.POSIXct(unit$date_time, format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC")
  if (anyNA(unit$time) || anyDuplicated(unit$time)) stop("Invalid unit-value timestamps")
  daily <- read_series("dv", "date")
  daily$date <- as.Date(daily$date)
  expected_dates <- seq(STORM_REFERENCE[1], STORM_REFERENCE[2], by = "day")
  if (length(daily$date) != length(expected_dates) ||
      anyNA(daily$date) || any(sort(daily$date) != expected_dates) || anyNA(daily$flow_m3s)) {
    stop("Daily reference record is incomplete for ", window$river)
  }
  list(unit = unit, daily = daily[order(daily$date), ])
}

storm_hourly <- function(unit, window) {
  start <- as.POSIXct(as.character(window$start), tz = STORM_TZ)
  end <- as.POSIXct(as.character(window$end + 1L), tz = STORM_TZ)
  hours <- seq(start, end - 3600, by = "hour")
  hour_index <- match(floor(as.numeric(unit$time) / 3600), as.numeric(hours) / 3600)
  values <- split(unit$flow_m3s, factor(hour_index, levels = seq_along(hours)))
  available <- vapply(values, function(x) sum(is.finite(x)), integer(1))
  flow <- vapply(values, mean, numeric(1), na.rm = TRUE, USE.NAMES = FALSE)
  flow[available == 0L] <- NA_real_
  if (all(is.na(flow))) stop("No available flow for ", window$river)
  data.frame(hour = hours, hour_end = hours + 3600, n_readings = available,
             flow_m3s = flow, volume_L = flow * 3600 * 1000,
             segment = cumsum(is.na(flow)))
}

storm_time_label <- function(time) format(time, "%Y-%m-%dT%H:%M:%S%z", tz = STORM_TZ)

storm_coverage <- function(hourly, summary, total_particles) {
  missing <- which(is.na(hourly$flow_m3s))
  # The bound is a sensitivity scenario using the immediate two neighbours.
  # It is undefined for edge gaps or adjacent missing hours.
  neighbour_max <- vapply(missing, function(i) {
    if (i == 1L || i == nrow(hourly)) return(NA_real_)
    max(hourly$flow_m3s[c(i - 1L, i + 1L)])
  }, numeric(1))
  bound <- sum(neighbour_max) * 3600 * 1000 * summary$mean_conc_L
  data.frame(
    expected_hours = nrow(hourly), available_hours = sum(hourly$n_readings > 0),
    missing_hours = length(missing), partial_hours = sum(hourly$n_readings %in% 1:3),
    coverage_pct = 100 * mean(hourly$n_readings > 0),
    missing_local_hours = paste(storm_time_label(hourly$hour[missing]), collapse = " | "),
    neighbour_max_m3s = if (length(missing)) max(neighbour_max) else NA_real_,
    missing_bound_particles = bound,
    missing_bound_pct_of_total = if (total_particles > 0) 100 * bound / total_particles else NA_real_
  )
}

storm_first_run <- function(above, min_length) {
  above[is.na(above)] <- FALSE
  runs <- rle(above)
  index <- which(runs$values & runs$lengths >= min_length)[1]
  start <- (cumsum(runs$lengths) - runs$lengths + 1L)[index]
  list(first = start, duration = runs$lengths[index])
}

storm_window_check <- function(hourly, daily, window) {
  p90 <- unname(stats::quantile(daily$flow_m3s, 0.90))
  season <- daily[daily$date >= STORM_SEASON[1] & daily$date <= STORM_SEASON[2], ]
  hourly_run <- storm_first_run(hourly$flow_m3s > p90, 13L)
  daily_run <- storm_first_run(season$flow_m3s > p90, 1L)
  first_hour <- hourly$hour[hourly_run$first]
  first_day <- season$date[daily_run$first]
  start <- hourly$hour[1]
  reaches_cache_end <- hourly_run$first + hourly_run$duration - 1L == nrow(hourly)
  hourly_note <- if (is.na(first_hour)) {
    "No run longer than 12 hours in the hourly cache."
  } else if (first_hour == start) {
    "Run begins at the cache boundary; the true onset may be earlier."
  } else {
    "First qualifying cached run begins after the hard-coded start."
  }
  if (isTRUE(reaches_cache_end)) {
    hourly_note <- paste(hourly_note, "The run continues through the last cached hour.")
  }
  daily_note <- if (is.na(first_day)) {
    "Daily flow never exceeds the threshold in the season."
  } else if (first_day < window$start) {
    "First seasonal daily exceedance predates the hard-coded start."
  } else if (first_day > window$end) {
    "First seasonal daily exceedance is after the hard-coded end."
  } else if (first_day > window$start) {
    "First seasonal daily exceedance is inside the window, after its start."
  } else {
    "First seasonal daily exceedance is on the hard-coded start date."
  }
  data.frame(
    window_start = window$start, window_end = window$end,
    reference_start = STORM_REFERENCE[1], reference_end = STORM_REFERENCE[2],
    reference_days = nrow(daily), daily_p90_m3s = p90,
    hourly_search = "Hard-coded window only; earlier hourly flow unavailable",
    first_hour_above_p90_13h = storm_time_label(first_hour),
    first_hourly_run_hours = hourly_run$duration,
    first_hour_from_start_hours = as.numeric(difftime(first_hour, start, units = "hours")),
    hourly_run_boundary_limited = if (is.na(first_hour)) NA else
      first_hour == start || reaches_cache_end,
    daily_search_start = STORM_SEASON[1], daily_search_end = STORM_SEASON[2],
    first_daily_above_p90 = first_day, first_daily_run_days = daily_run$duration,
    first_daily_from_start_days = as.integer(first_day - window$start),
    first_daily_inside_window = first_day >= window$start & first_day <= window$end,
    hours_above_p90 = sum(hourly$flow_m3s > p90, na.rm = TRUE),
    comment = paste(hourly_note, daily_note)
  )
}

storm_date_clusters <- function(samples) {
  dates <- split(samples$conc_L, samples$date)
  data.frame(date = as.Date(names(dates)), n = lengths(dates),
             sum_conc_L = vapply(dates, sum, numeric(1), USE.NAMES = FALSE))
}

storm_boot_mean <- function(clusters, n_boot) {
  # Column order matches replicate(sample.int(...)) in FirstDraftFigs_MSS.R.
  k <- nrow(clusters)
  draws <- sample.int(k, k * n_boot, replace = TRUE)
  colSums(matrix(clusters$sum_conc_L[draws], nrow = k)) /
    colSums(matrix(clusters$n[draws], nrow = k))
}

storm_interval <- function(x) unname(stats::quantile(x, c(0.025, 0.975)))

storm_river_summary <- function(samples, hourly, n_boot) {
  clusters <- storm_date_clusters(samples)
  if (nrow(clusters) < 2L) stop("At least two concentration dates are required per river")
  volume <- sum(hourly$volume_L, na.rm = TRUE)
  boot <- storm_boot_mean(clusters, n_boot)
  ci <- storm_interval(boot)
  mean_conc <- sum(clusters$sum_conc_L) / sum(clusters$n)
  list(clusters = clusters, boot_particles = boot * volume,
       summary = data.frame(mean_conc_L = mean_conc, n_samples = sum(clusters$n),
                            n_dates = nrow(clusters), volume_L = volume,
                            particles = mean_conc * volume,
                            low95_particles = ci[1] * volume, high95_particles = ci[2] * volume),
       conc_ci = ci)
}

storm_flux_total <- function(stats) {
  ci <- storm_interval(Reduce(`+`, lapply(stats, `[[`, "boot_particles")))
  rows <- do.call(rbind, lapply(stats, `[[`, "summary"))
  data.frame(mean_conc_L = sum(rows$particles) / sum(rows$volume_L),
             n_samples = sum(rows$n_samples), n_dates = sum(rows$n_dates),
             volume_L = sum(rows$volume_L), particles = sum(rows$particles),
             low95_particles = ci[1], high95_particles = ci[2])
}

storm_t_limits <- function(center, se, df) {
  half <- stats::qt(0.975, df) * se
  cbind(low = center - half, high = center + half)
}

storm_log_moments <- function(log_mean, log_var, n) {
  # Modified Cox interval for a lognormal arithmetic mean, using t(n - 1).
  list(center = log_mean + log_var / 2,
       se = sqrt(log_var / n + log_var^2 / (2 * (n - 1))))
}

storm_combined_se <- function(se, df) {
  variance <- se^2
  list(se = sqrt(sum(variance)),
       df = if (sum(variance) > 0) sum(variance)^2 / sum(variance^2 / df) else Inf)
}

storm_method <- c(percentile = "Date-cluster percentile bootstrap",
                  date_t = "Date-mean t",
                  lognormal = "Lognormal modified Cox t")

storm_ci_methods <- function(stats, flux) {
  volume <- vapply(stats, function(s) s$summary$volume_L, numeric(1))
  date_means <- lapply(stats, function(s) s$clusters$sum_conc_L / s$clusters$n)
  k <- lengths(date_means)
  positive <- vapply(date_means, function(x) all(x > 0), logical(1))
  centers <- vapply(date_means, mean, numeric(1)) * volume
  se <- vapply(date_means, stats::sd, numeric(1)) / sqrt(k) * volume
  combined <- storm_combined_se(se, k - 1)
  t_ci <- storm_t_limits(c(centers, sum(centers)), c(se, combined$se), c(k - 1, combined$df))

  log_means <- lapply(date_means, function(x) if (all(x > 0)) log(x) else rep(NA_real_, length(x)))
  log_stats <- storm_log_moments(vapply(log_means, mean, numeric(1)),
                                 vapply(log_means, stats::var, numeric(1)), k)
  log_centers <- log_stats$center + log(volume)
  log_total <- sum(exp(log_centers))
  # Delta method for log of the sum and Welch degrees of freedom across rivers.
  log_combined <- if (all(positive)) {
    storm_combined_se(log_stats$se * exp(log_centers) / log_total, k - 1)
  } else {
    list(se = NA_real_, df = NA_real_)
  }
  log_ci <- exp(storm_t_limits(c(log_centers, log(log_total)), c(log_stats$se, log_combined$se),
                               c(k - 1, log_combined$df)))
  dplyr::bind_rows(
    data.frame(river = flux$river, method = storm_method[["percentile"]],
               estimate_particles = flux$particles, low95_particles = flux$low95_particles,
               high95_particles = flux$high95_particles,
               comment = "Retain for co-author comparability. Treat the interval as descriptive given the undercoverage in the lognormal simulations."),
    data.frame(river = flux$river, method = storm_method[["date_t"]],
               estimate_particles = c(centers, sum(centers)),
               low95_particles = t_ci[, "low"], high95_particles = t_ci[, "high"],
               comment = "Equal weight per date, with Welch degrees of freedom for the total. Check sensitivity to date weighting and retain the untruncated limits."),
    data.frame(river = flux$river, method = storm_method[["lognormal"]],
               estimate_particles = c(exp(log_centers), log_total),
               low95_particles = log_ci[, "low"], high95_particles = log_ci[, "high"],
               comment = ifelse(c(positive, all(positive)),
                 "Use as a model-based sensitivity interval when positive date means plausibly follow a lognormal distribution; the total uses a Welch/delta approximation.",
                 "Unavailable with a zero date mean."))
  )
}

storm_bootstrap_patterns <- function(k) {
  # Enumerate count vectors once, with the multiplicity of ordered resamples.
  grid <- as.matrix(expand.grid(rep(list(0:k), k - 1L), KEEP.OUT.ATTRS = FALSE))
  last <- k - rowSums(grid)
  counts <- cbind(grid[last >= 0, , drop = FALSE], last[last >= 0])
  multiplicity <- round(exp(lfactorial(k) - rowSums(lfactorial(counts))))
  list(counts = counts, multiplicity = multiplicity)
}

storm_simulate_coverage <- function(stats, n_sim) {
  date_means <- lapply(stats, function(s) s$clusters$sum_conc_L / s$clusters$n)
  positive <- all(vapply(date_means, function(x) all(x > 0), logical(1)))
  # Pooled within-river variance of log date means. Remove river location effects.
  log_var <- if (positive) {
    sum(vapply(date_means, function(x) (length(x) - 1) * stats::var(log(x)),
               numeric(1))) / sum(lengths(date_means) - 1)
  } else NA_real_
  scenarios <- unique(lapply(stats, function(s) sort(s$clusters$n)))
  dplyr::bind_rows(lapply(scenarios, function(weights) {
    k <- length(weights)
    design <- data.frame(method = unname(storm_method), sim_n_dates = k,
                         sim_samples_per_date = paste(weights, collapse = "/"),
                         sim_log_date_variance = log_var)
    if (!positive) {
      return(dplyr::mutate(design, sim_n = 0L, sim_coverage = NA_real_, sim_mc_se = NA_real_,
                           comment = "Lognormal simulation unavailable with a zero date mean."))
    }
    log_x <- matrix(stats::rnorm(n_sim * k, -log_var / 2, sqrt(log_var)), ncol = k)
    x <- exp(log_x)
    patterns <- storm_bootstrap_patterns(k)
    resampled_n <- drop(patterns$counts %*% weights)
    boot <- tcrossprod(sweep(x, 2L, weights, `*`), patterns$counts / resampled_n)

    # Exact type-7 percentile limits over the k^k equally likely resamples.
    ranks <- 1 + (k^k - 1) * c(0.025, 0.975)
    percentile_hit <- apply(boot, 1L, function(row) {
      order <- order(row)
      count <- cumsum(patterns$multiplicity[order])
      at <- function(rank) row[order[findInterval(rank - 1, count) + 1L]]
      ci <- at(floor(ranks)) + (ranks %% 1) * (at(ceiling(ranks)) - at(floor(ranks)))
      ci[1] <= 1 && ci[2] >= 1
    })
    row_var <- function(m) rowSums((m - rowMeans(m))^2) / (k - 1)
    t_ci <- storm_t_limits(rowMeans(x), sqrt(row_var(x) / k), k - 1)
    log_stats <- storm_log_moments(rowMeans(log_x), row_var(log_x), k)
    log_ci <- storm_t_limits(log_stats$center, log_stats$se, k - 1)
    coverage <- c(mean(percentile_hit), mean(t_ci[, "low"] <= 1 & t_ci[, "high"] >= 1),
                  mean(log_ci[, "low"] <= 0 & log_ci[, "high"] >= 0))
    dplyr::mutate(design, sim_n = n_sim, sim_coverage = coverage,
                  sim_mc_se = sqrt(coverage * (1 - coverage) / n_sim),
                  comment = "Check coverage against 0.95. Use the modified Cox interval as a model-based sensitivity when lognormal date effects are plausible and retain the bootstrap interval for comparison.")
  }))
}

storm_sample_timing <- function(samples, daily, window, volume_L) {
  clusters <- storm_date_clusters(samples)
  inside <- clusters$date >= window$start & clusters$date <= window$end
  n_inside <- sum(clusters$n[inside])
  conc_inside <- if (n_inside > 0) sum(clusters$sum_conc_L[inside]) / n_inside else NA_real_
  season <- daily$date >= STORM_SEASON[1] & daily$date <= STORM_SEASON[2]
  storm <- daily$date >= window$start & daily$date <= window$end
  # Daily mean discharge represents 86,400 s as in Util_MSS.R.
  season_volume <- sum(daily$flow_m3s[season]) * 86400 * 1000
  storm_daily_volume <- sum(daily$flow_m3s[storm]) * 86400 * 1000
  data.frame(
    sample_date = clusters$date, n_samples_on_date = clusters$n,
    date_mean_conc_L = clusters$sum_conc_L / clusters$n, inside_window = inside,
    in_window_n_dates = sum(inside), in_window_n_samples = n_inside,
    in_window_mean_conc_L = conc_inside, in_window_flux_particles = conc_inside * volume_L,
    season_start = STORM_SEASON[1], season_end = STORM_SEASON[2],
    daily_season_volume_L = season_volume, daily_window_volume_L = storm_daily_volume,
    daily_season_volume_fraction = storm_daily_volume / season_volume
  )
}

storm_figure_data <- function(samples, gauges, hourly, stats, windows, basis, lim) {
  rivers <- windows$river
  panel_a <- dplyr::bind_rows(lapply(seq_along(rivers), function(i) {
    river <- rivers[i]
    observed <- samples[samples$river == river & samples$date >= STORM_PLOT_DATES[1] &
                          samples$date <= STORM_PLOT_DATES[2], ]
    daily <- gauges[[i]]$daily
    daily <- daily[daily$date >= STORM_PLOT_DATES[1] & daily$date <= STORM_PLOT_DATES[2], ]
    factor <- 0.75 * max(observed$conc_L) / max(daily$flow_m3s)
    if (!is.finite(factor) || factor <= 0) factor <- 1
    dplyr::bind_rows(
      data.frame(series = "daily_flow", date = daily$date, flow_m3s = daily$flow_m3s),
      data.frame(series = "sample", date = observed$date, id = observed$id,
                 depth = observed$depth, conc_L = observed$conc_L),
      data.frame(series = "window", window_start = windows$start[i], window_end = windows$end[i])
    ) |>
      dplyr::mutate(panel = "A", river = river, flow_scale = factor)
  }))

  panel_b <- dplyr::bind_rows(lapply(seq_along(rivers), function(i) {
    h <- hourly[[i]]
    s <- stats[[i]]
    volume <- rep(NA_real_, nrow(h))
    available <- !is.na(h$volume_L)
    volume[available] <- cumsum(h$volume_L[available])
    data.frame(panel = "B", series = "hourly_flux", river = rivers[i],
               hour = storm_time_label(h$hour), hour_end = storm_time_label(h$hour_end),
               flow_m3s = h$flow_m3s, n_readings = h$n_readings,
               segment = h$segment, volume_L = h$volume_L, cumulative_volume_L = volume,
               hourly_particles = h$volume_L * s$summary$mean_conc_L,
               cumulative_particles = volume * s$summary$mean_conc_L,
               cumulative_low95_particles = volume * s$conc_ci[1],
               cumulative_high95_particles = volume * s$conc_ci[2])
  }))
  max_flow <- max(panel_b$flow_m3s, na.rm = TRUE)
  scale <- max(panel_b$cumulative_particles, na.rm = TRUE) / 1e9 / max_flow
  if (!is.finite(scale) || scale <= 0) {
    scale <- max(panel_b$cumulative_high95_particles, na.rm = TRUE) / 1e9 / max_flow
  }
  if (!is.finite(scale) || scale <= 0) scale <- 1
  dplyr::bind_rows(panel_a, dplyr::mutate(panel_b, flow_scale = scale)) |>
    dplyr::mutate(basis = basis, size_lo_um = lim[["lo"]], size_hi_um = lim[["hi"]],
                  upper_exclusive = basis == "MAIN", .before = 1L)
}

storm_plot <- function(data, rivers) {
  size_label <- if (data$upper_exclusive[1]) {
    sprintf("%g to <%g \u00b5m", data$size_lo_um[1], data$size_hi_um[1])
  } else {
    sprintf("%g\u2013%g \u00b5m", data$size_lo_um[1], data$size_hi_um[1])
  }
  flow <- function(x) data[data$series == x, ]
  a_flow <- flow("daily_flow")
  a_samples <- flow("sample")
  a_windows <- flow("window")
  b <- data[data$panel == "B" & !is.na(data$flow_m3s), ]
  b$hour_end <- as.POSIXct(b$hour_end, format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC")
  b_scale <- b$flow_scale[1]
  flow_colour <- "steelblue4"
  mp_colour <- "maroon"
  flow_label <- "River flow (m\u00b3/s)"
  concentration_label <- paste0("Microplastics per L (", size_label, ")")
  axis_flow <- function(factor) {
    ggplot2::sec_axis(\(x) x / factor, name = flow_label, labels = scales::label_comma())
  }
  a_scales <- lapply(rivers, function(river) {
    factor <- a_flow$flow_scale[match(river, a_flow$river)]
    ggplot2::scale_y_continuous(name = concentration_label, sec.axis = axis_flow(factor))
  })
  theme <- ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(strip.text = ggplot2::element_text(face = "bold"),
                   axis.title.x = ggplot2::element_blank(),
                   axis.title.y.left = ggplot2::element_text(colour = mp_colour),
                   axis.text.y.left = ggplot2::element_text(colour = mp_colour),
                   axis.title.y.right = ggplot2::element_text(colour = flow_colour),
                   axis.text.y.right = ggplot2::element_text(colour = flow_colour),
                   panel.grid.minor = ggplot2::element_blank())
  a <- ggplot2::ggplot() +
    ggplot2::geom_rect(data = a_windows, ggplot2::aes(xmin = window_start, xmax = window_end + 1L),
                       ymin = -Inf, ymax = Inf, fill = "grey70", alpha = 0.35) +
    ggplot2::geom_line(data = a_flow, ggplot2::aes(date, flow_m3s * flow_scale),
                       colour = flow_colour, linewidth = 0.45) +
    ggplot2::geom_point(data = a_samples, ggplot2::aes(date, conc_L, shape = depth),
                        colour = mp_colour, size = 1.8) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::facet_wrap(~ factor(river, levels = rivers), scales = "free_y", ncol = 1) +
    ggplot2::scale_x_date(limits = STORM_PLOT_DATES, date_breaks = "1 month", date_labels = "%b %Y") +
    ggh4x::facetted_pos_scales(y = a_scales) + ggplot2::labs(shape = NULL) + theme +
    ggplot2::theme(legend.position = "bottom")
  b <- ggplot2::ggplot(b, ggplot2::aes(hour_end, group = interaction(river, segment))) +
    ggplot2::geom_line(ggplot2::aes(y = flow_m3s * flow_scale), colour = flow_colour, linewidth = 0.45) +
    ggplot2::geom_line(ggplot2::aes(y = cumulative_particles / 1e9), colour = mp_colour, linewidth = 0.55) +
    ggplot2::geom_line(ggplot2::aes(y = cumulative_low95_particles / 1e9), colour = mp_colour,
                       linewidth = 0.4, linetype = "dashed") +
    ggplot2::geom_line(ggplot2::aes(y = cumulative_high95_particles / 1e9), colour = mp_colour,
                       linewidth = 0.4, linetype = "dashed") +
    ggplot2::expand_limits(y = 0) +
    ggplot2::facet_wrap(~ factor(river, levels = rivers), scales = "free", ncol = 1) +
    ggplot2::scale_x_datetime(timezone = STORM_TZ, date_breaks = "5 days", date_labels = "%b %d") +
    ggplot2::scale_y_continuous(name = paste0("Cumulative transport (billion particles, ", size_label, ")"),
                                sec.axis = axis_flow(b_scale)) + theme
  patchwork::wrap_plots(a, b, nrow = 1, guides = "collect") +
    patchwork::plot_annotation(tag_levels = "A") & ggplot2::theme(legend.position = "bottom")
}

storm_basis_results <- function(samples, gauges, hourly, windows, basis, lim, n_boot, n_sim, seed) {
  if (anyNA(samples[c("id", "date", "river")]) || anyDuplicated(samples$id) ||
      any(!is.finite(samples$conc_L) | samples$conc_L < 0)) {
    stop("Check sample identifiers and concentrations for ", basis)
  }
  by_river <- lapply(windows$river, function(river) samples[samples$river == river, ])
  stats <- withr::with_seed(seed, Map(storm_river_summary, by_river, hourly, MoreArgs = list(n_boot = n_boot)))
  total <- storm_flux_total(stats)
  flux <- dplyr::bind_rows(lapply(stats, `[[`, "summary"), total) |>
    dplyr::mutate(river = c(windows$river, "Total"), bootstrap_replicates = n_boot, .before = 1L)
  methods <- dplyr::bind_rows(
    storm_ci_methods(stats, flux) |> dplyr::mutate(record = "interval", .before = 1L),
    withr::with_seed(seed + 1L, storm_simulate_coverage(stats, n_sim)) |>
      dplyr::mutate(record = "simulation", .before = 1L)
  )
  coverage <- dplyr::bind_rows(lapply(seq_along(hourly), function(i) {
    storm_coverage(hourly[[i]], stats[[i]]$summary, total$particles)
  })) |> dplyr::mutate(river = windows$river, .before = 1L)
  timing <- dplyr::bind_rows(lapply(seq_along(by_river), function(i) {
    storm_sample_timing(by_river[[i]], gauges[[i]]$daily, windows[i, ], stats[[i]]$summary$volume_L) |>
      dplyr::mutate(river = windows$river[i], .before = 1L)
  }))
  window_check <- dplyr::bind_rows(lapply(seq_along(hourly), function(i) {
    storm_window_check(hourly[[i]], gauges[[i]]$daily, windows[i, ])
  })) |> dplyr::mutate(river = windows$river, .before = 1L)
  tables <- list(flux = flux, flux_ci_methods = methods, flux_coverage = coverage,
                 storm_window_check = window_check, flux_concentration_timing = timing)
  list(tables = lapply(tables, function(x) dplyr::mutate(x, basis = basis, .before = 1L)),
       figure_data = storm_figure_data(samples, gauges, hourly, stats, windows, basis, lim))
}

storm_flux_results <- function(samples, particles, cache = "data_input/usgs",
                               n_boot = 10000L, n_sim = 10000L, seed = 123L) {
  windows <- storm_windows()
  limits <- river_analysis_limits(particles)
  concentrations <- list(
    MAIN = sample_concentrations(particles, samples, limits),
    RAW = dplyr::mutate(samples, conc_L = conc_raw_L)
  )
  gauges <- lapply(seq_len(nrow(windows)), function(i) read_storm_gauge(windows[i, ], cache))
  hourly <- lapply(seq_along(gauges), function(i) storm_hourly(gauges[[i]]$unit, windows[i, ]))
  results <- lapply(names(concentrations), function(basis) {
    lim <- if (basis == "MAIN") limits else c(lo = 50, hi = 500)
    season <- concentrations[[basis]][concentrations[[basis]]$season == "Season 1", ]
    storm_basis_results(season, gauges, hourly, windows, basis, lim, n_boot, n_sim, seed)
  })
  names(results) <- names(concentrations)
  list(tables = Map(dplyr::bind_rows, results$MAIN$tables, results$RAW$tables),
       figures = lapply(results, `[[`, "figure_data"), rivers = windows$river)
}

write_storm_flux <- function(results, out_data = river_output_path(), out_fig = river_figure_path()) {
  river_check_output(out_data)
  river_check_output(out_fig, "figures")
  dir.create(out_data, showWarnings = FALSE, recursive = TRUE)
  for (name in names(results$tables)) {
    readr::write_csv(results$tables[[name]], file.path(out_data, paste0(name, ".csv")), na = "")
  }
  files <- c(MAIN = "main/Fig5_storm_flux", RAW = "si/FigS_raw_flux")
  for (basis in names(files)) {
    stem <- file.path(out_fig, files[[basis]])
    dir.create(dirname(stem), showWarnings = FALSE, recursive = TRUE)
    data <- results$figures[[basis]]
    readr::write_csv(data, paste0(stem, "_data.csv"), na = "")
    ggplot2::ggsave(paste0(stem, ".png"), storm_plot(data, results$rivers),
                    device = ragg::agg_png, width = 12, height = 7, units = "in", dpi = 300, bg = "white")
  }
  invisible(results)
}

if (sys.nframe() == 0L) {
  samples <- read_river_samples()
  particles <- read_river_particles(samples)
  write_storm_flux(storm_flux_results(samples, particles))
}

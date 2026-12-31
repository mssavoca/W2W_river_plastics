# Run from the repository root with Rscript R/manuscript_psd.R.
suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})
source("R/river_data.R", local = TRUE)
source("R/size_detection_limit.R", local = TRUE)

PSD_POOLED <- "All rivers"
PSD_HEADLINE <- "All rivers, river-specific slopes"
PSD_SI_COMPARISON <- "All rivers, pooled slope"
PSD_SHAPES <- c("all", "fragment", "fiber")
PSD_DEPTHS <- c("surface", "subsurface")
PSD_TARGET <- c(1, 5000)
PSD_CI_Z <- qnorm(0.975)
PSD_BOOT_SEED <- 1L

psd_window <- function(lo, hi) sprintf("[%g, %g)", lo, hi)

psd_fit <- function(x, lim) {
  lo <- lim[[1]]
  hi <- lim[[2]]
  m <- tpl_mle(x, lo, hi)
  a <- m[["a_psd"]]
  se <- m[["se"]]
  tibble(n = length(x), n_window = as.integer(m[["n"]]), window = psd_window(lo, hi),
         window_lo = lo, window_hi = hi, slope = a, se = se,
         low95 = a - PSD_CI_Z * se, high95 = a + PSD_CI_Z * se)
}

psd_length_windows <- function(lim) {
  list(all = lim, fragment = lim, fiber = c(FIBER_FLOOR_UM, lim[["hi"]]))
}

psd_fit_groups <- function(groups, column, windows, shapes = PSD_SHAPES) {
  bind_rows(lapply(names(groups), function(river) {
    bind_rows(lapply(shapes, function(shape) {
      p <- groups[[river]]
      x <- if (shape == "all") p[[column]] else p[[column]][p$shape == shape]
      bind_cols(tibble(river, shape), psd_fit(x, windows[[shape]]))
    }))
  }))
}

psd_size_limits <- function(parts) {
  bind_rows(lapply(unique(c(SEGUR_BIN_UM, 5, 10, 25, 50)), function(bin) {
    lim <- if (bin == SEGUR_BIN_UM) river_analysis_limits(parts) else size_limits(parts, bin)
    failed <- !all(is.finite(lim)) || lim[["lo"]] < 50 || lim[["hi"]] > 1000 ||
      lim[["lo"]] >= lim[["hi"]]
    tibble(bin_um = bin, window_lo = lim[["lo"]], window_hi = lim[["hi"]],
           window = psd_window(window_lo, window_hi), used = bin == SEGUR_BIN_UM && !failed,
           failed = failed)
  }))
}

psd_cochran_q <- function(slope, se, method) {
  w <- 1 / se^2
  Q <- sum(w * (slope - weighted.mean(slope, w))^2)
  df <- length(slope) - 1L
  tibble(method, Q, df, p = pchisq(Q, df, lower.tail = FALSE),
         I2 = if (is.na(Q)) NA_real_ else if (Q == 0) 0 else max(0, 100 * (Q - df) / Q))
}

psd_heterogeneity <- function(slopes, date_totals, bootstrap, n_perm = 10000L) {
  d <- filter(slopes, river != PSD_POOLED, shape == "all")
  n <- date_totals$n
  log_sum <- date_totals$log_sum
  overall <- sum(log_sum) / sum(n)
  statistic <- function(index) {
    Reduce(`+`, lapply(bootstrap$river_rows, function(rows) {
      i <- index[rows, , drop = FALSE]
      n_r <- colSums(matrix(n[i], nrow(i)))
      centered <- colSums(matrix(log_sum[i] - n[i] * overall, nrow(i)))
      centered^2 / pmax(n_r, 1)
    }))
  }
  observed <- statistic(matrix(seq_along(n), ncol = 1))
  set.seed(PSD_BOOT_SEED)
  permuted <- statistic(replicate(n_perm, sample.int(length(n))))
  bind_rows(psd_cochran_q(d$slope, d$se, "particle-level SE"),
            psd_cochran_q(d$slope, d$se_cluster, "date-cluster SE"),
            tibble(method = "date permutation", statistic = observed,
                   p = (1 + sum(permuted >= observed)) / (n_perm + 1)))
}

psd_depth_slopes <- function(parts, lim, bootstrap) {
  fits <- bind_rows(lapply(PSD_DEPTHS, function(depth) {
    bind_cols(tibble(depth), psd_fit(parts$length_um[parts$depth == depth], lim))
  }))
  delta <- fits$slope[1] - fits$slope[2]
  se <- sqrt(sum(fits$se^2))
  # Two-sided normal test at alpha = 0.05, with the estimated SE held fixed.
  power <- function(effect_z) pnorm(effect_z - PSD_CI_Z) + pnorm(-effect_z - PSD_CI_Z)
  mde_z <- uniroot(function(effect_z) power(effect_z) - 0.8, c(0, 10))$root
  result <- bind_rows(fits, tibble(depth = "surface - subsurface",
                                  window = psd_window(lim[[1]], lim[[2]]),
                                  window_lo = lim[[1]], window_hi = lim[[2]],
                                  slope = delta, se = se,
                                  low95 = delta - PSD_CI_Z * se, high95 = delta + PSD_CI_Z * se,
                                  z = delta / se, p = 2 * pnorm(-abs(delta / se)), mde_80 = mde_z * se))
  boot <- lapply(PSD_DEPTHS, function(depth) {
    totals <- psd_date_totals(filter(parts, .data$depth == .env$depth), "length_um", lim, bootstrap)
    psd_slope_draws(totals, lim, bootstrap)
  })
  draws <- lapply(boot, function(b) b$slopes[PSD_POOLED, ])
  n_dates <- vapply(boot, function(b) b$n_dates[[PSD_POOLED]], integer(1))
  contrast <- draws[[1]] - draws[[2]]
  cluster <- psd_cluster_intervals(rbind(draws[[1]], draws[[2]], contrast),
                                   c(n_dates, min(n_dates)))
  # Center the paired bootstrap contrast at zero for a two-sided test.
  valid <- contrast[is.finite(contrast)]
  p_cluster <- if (min(n_dates) >= 3L && length(valid)) {
    (1 + sum(abs(valid - delta) >= abs(delta))) / (length(valid) + 1)
  } else NA_real_
  bind_cols(result, select(cluster, -n_dates), tibble(p_cluster = c(NA, NA, p_cluster),
                                                               mde_80_cluster = c(NA, NA, mde_z * cluster$se_cluster[3])))
}

psd_cf <- function(a, lim) {
  steep <- is.finite(a) & a < -1
  cf <- rep(NA_real_, length(a))
  cf[steep] <- correction_factor(a[steep], lim[[1]], lim[[2]], PSD_TARGET[1], PSD_TARGET[2],
                                  slope_convention = "differential")
  # Both windows are finite, including for shallow bootstrap fits.
  shallow <- is.finite(a) & !steep
  rate <- a[shallow] + 1
  target_span <- log(PSD_TARGET[2] / PSD_TARGET[1])
  span <- log(lim[[2]] / lim[[1]])
  cf[shallow] <- ifelse(rate == 0, target_span / span,
                         (PSD_TARGET[1] / lim[[1]])^rate * expm1(rate * target_span) / expm1(rate * span))
  cf
}

psd_date_bootstrap <- function(concentrations, n_boot = 10000L) {
  if (anyNA(concentrations$date)) stop("The date bootstrap requires a date for every sample.")
  dates <- arrange(distinct(concentrations, river, date), river, date)
  river_rows <- split(seq_len(nrow(dates)), dates$river, drop = TRUE)
  set.seed(PSD_BOOT_SEED)
  indices <- lapply(lengths(river_rows), function(n) sample.int(n, n * n_boot, replace = TRUE))
  weights <- Map(function(index, n) {
    offsets <- rep(n * (seq_len(n_boot) - 1L), each = n)
    matrix(tabulate(index + offsets, n * n_boot), nrow = n)
  }, indices, lengths(river_rows))
  sampled <- Map(function(d, index) {
    by_date <- split(d$conc_L, d$date)
    # Pad shorter dates so every replicate fits in one matrix column.
    width <- max(lengths(by_date))
    values <- vapply(by_date, `length<-`, numeric(width), value = width)
    matrix(matrix(values, nrow = width)[, index, drop = FALSE], ncol = n_boot)
  }, split(concentrations, concentrations$river, drop = TRUE), indices)
  list(dates = dates, river_rows = river_rows, weights = weights, sampled = sampled)
}

psd_date_totals <- function(parts, column, lim, bootstrap) {
  x <- parts[[column]]
  keep <- is.finite(x) & x >= lim[[1]] & x < lim[[2]]
  totals <- parts[keep, ] |>
    mutate(log_x = log(x[keep])) |>
    summarise(n = n(), log_sum = sum(log_x), .by = c(river, date, id)) |>
    summarise(n = sum(n), log_sum = sum(log_sum), .by = c(river, date))
  left_join(bootstrap$dates, totals, by = c("river", "date")) |>
    mutate(n = coalesce(n, 0L), log_sum = coalesce(log_sum, 0))
}

psd_fast_slope <- function(n, log_sum, lim) {
  # At the MLE, the model and sample mean log sizes agree. Use the bounds of tpl_mle().
  slopes <- (-10000:5000) / 1000
  rate <- slopes + 1
  span <- log(lim[[2]] / lim[[1]])
  mean_log <- log(lim[[1]]) + ifelse(rate == 0, span / 2, span / -expm1(-rate * span) - 1 / rate)
  approx(mean_log, slopes, xout = ifelse(n >= 10, log_sum / n, NA_real_), rule = 2)$y
}

psd_slope_draws <- function(totals, lim, bootstrap) {
  counts <- Map(function(rows, weights) {
    rbind(totals$n[rows], totals$log_sum[rows]) %*% weights
  }, bootstrap$river_rows, bootstrap$weights)
  counts <- c(setNames(list(Reduce(`+`, counts)), PSD_POOLED), counts)
  slopes <- lapply(counts, function(x) psd_fast_slope(x[1, ], x[2, ], lim))
  dates <- c(sum(totals$n > 0), vapply(bootstrap$river_rows, function(rows) {
    sum(totals$n[rows] > 0)
  }, integer(1)))
  list(slopes = do.call(rbind, slopes), n_dates = setNames(dates, names(counts)))
}

psd_cluster_intervals <- function(draws, n_dates) {
  bind_rows(lapply(seq_along(n_dates), function(i) {
    x <- draws[i, ]
    enough_dates <- n_dates[i] >= 3L
    ci <- if (enough_dates) psd_quantiles(x) else rep(NA_real_, 2)
    tibble(n_dates = unname(n_dates[i]), se_cluster = if (enough_dates) sd(x, na.rm = TRUE) else NA_real_,
           low95_cluster = ci[1], high95_cluster = ci[2])
  }))
}

psd_quantiles <- function(x) unname(quantile(x, c(0.025, 0.975), na.rm = TRUE))

psd_apply_river_cf <- function(concentrations, all_slopes, lim) {
  cf <- psd_cf(all_slopes$slope, lim)
  concentrations$conc_L * cf[match(concentrations$river, all_slopes$river)]
}

psd_rescaling_row <- function(river, role, fit, lim, measured, sampled, observed,
                              concentration_only, slope_only, combined) {
  intervals <- function(x) {
    c(psd_quantiles(colMeans(x, na.rm = TRUE)),
      psd_quantiles(matrixStats::colMedians(x, na.rm = TRUE)))
  }
  measured_ci <- psd_quantiles(colMeans(sampled, na.rm = TRUE))
  concentration_ci <- intervals(concentration_only)
  slope_ci <- intervals(slope_only[, colSums(is.na(slope_only)) == 0, drop = FALSE])
  combined_ci <- intervals(combined[, colSums(is.na(combined)) == colSums(is.na(sampled)), drop = FALSE])
  iqr <- unname(quantile(observed, c(0.25, 0.75)))
  tibble(river, basis_role = role, slope = if (is.null(fit)) NA_real_ else fit$slope,
         se = if (is.null(fit)) NA_real_ else fit$se, window = psd_window(lim[[1]], lim[[2]]),
         window_lo_um = lim[[1]], window_hi_um = lim[[2]], mean_conc_L = mean(measured),
         mean_conc_low95_L = measured_ci[1], mean_conc_high95_L = measured_ci[2],
         median_conc_L = median(measured),
         CF = if (is.null(fit)) NA_real_ else psd_cf(fit$slope, lim),
         mean_1_5000_L = mean(observed), slope_low95_L = slope_ci[1], slope_high95_L = slope_ci[2],
         concentration_low95_L = concentration_ci[1], concentration_high95_L = concentration_ci[2],
         combined_low95_L = combined_ci[1], combined_high95_L = combined_ci[2],
         median_1_5000_L = median(observed),
         median_slope_low95_L = slope_ci[3], median_slope_high95_L = slope_ci[4],
         median_concentration_low95_L = concentration_ci[3], median_concentration_high95_L = concentration_ci[4],
         median_combined_low95_L = combined_ci[3], median_combined_high95_L = combined_ci[4],
         q25_1_5000_L = iqr[1], q75_1_5000_L = iqr[2], bootstrap_replicates = ncol(sampled))
}

psd_rescaling_tables <- function(concentrations, all_slopes, lim, sampled, slope_draws) {
  river_groups <- split(concentrations, concentrations$river, drop = TRUE)
  groups <- c(setNames(list(concentrations), PSD_POOLED), river_groups)
  inputs <- bind_rows(lapply(names(groups), function(river) {
    d <- groups[[river]]
    tibble(river, window = psd_window(lim[[1]], lim[[2]]), n_samples = nrow(d),
           n_dates = n_distinct(d$date), n_river_dates = n_distinct(d$river, d$date),
           n_particles = sum(d$n_window), n_zero_samples = sum(d$n_window == 0),
           mean_conc_L = mean(d$conc_L), median_conc_L = median(d$conc_L),
           sd_conc_L = sd(d$conc_L), min_conc_L = min(d$conc_L), max_conc_L = max(d$conc_L))
  }))

  fits <- split(all_slopes, all_slopes$river)
  point_cf <- lapply(fits, function(fit) psd_cf(fit$slope, lim))
  draws <- lapply(rownames(slope_draws), function(river) psd_cf(slope_draws[river, ], lim))
  names(draws) <- rownames(slope_draws)
  observed <- lapply(river_groups, psd_apply_river_cf, all_slopes = all_slopes, lim = lim)
  fixed <- lapply(river_groups, function(d) d$conc_L)
  slope_only <- Map(outer, fixed, draws[names(fixed)])
  concentration_only <- Map(`*`, sampled, point_cf[names(sampled)])
  combined <- Map(function(x, cf) sweep(x, 2, cf, "*"), sampled, draws[names(sampled)])
  all_sampled <- do.call(rbind, sampled)
  all_measured <- concentrations$conc_L

  headline <- psd_rescaling_row(
    PSD_HEADLINE, "headline", NULL, lim, all_measured, all_sampled, unlist(observed),
    do.call(rbind, concentration_only), do.call(rbind, slope_only), do.call(rbind, combined))
  river_rows <- bind_rows(lapply(names(river_groups), function(river) {
    psd_rescaling_row(river, "river", fits[[river]], lim, fixed[[river]], sampled[[river]],
                      observed[[river]], concentration_only[[river]], slope_only[[river]], combined[[river]])
  }))
  # Each pooled-slope replicate uses one common slope for every sampled river.
  pooled <- fits[[PSD_POOLED]]
  pooled_draws <- draws[[PSD_POOLED]]
  comparison <- psd_rescaling_row(
    PSD_SI_COMPARISON, "SI comparison", pooled, lim, all_measured, all_sampled,
    all_measured * point_cf[[PSD_POOLED]], all_sampled * point_cf[[PSD_POOLED]],
    outer(all_measured, pooled_draws), sweep(all_sampled, 2, pooled_draws, "*"))

  list(rescaled_concentrations = bind_rows(headline, river_rows, comparison),
       rescaling_inputs = inputs)
}

psd_rescaling_range <- function(groups, samples, lim, limits_table) {
  floors <- sort(unique(c(seq(100, 200, by = 5), lim[["lo"]])))
  windows <- bind_rows(
    tibble(scenario = "Lower limit", window_lo = floors, window_hi = lim[["hi"]]),
    limits_table |>
      filter(!failed) |>
      transmute(scenario = "Segur bin width", bin_um, window_lo, window_hi)
  )
  parts <- groups[[PSD_POOLED]]
  result <- bind_rows(lapply(seq_len(nrow(windows)), function(i) {
    w <- c(lo = windows$window_lo[i], hi = windows$window_hi[i])
    fits <- psd_fit_groups(groups, "length_um", list(all = w), shapes = "all")
    pooled <- filter(fits, river == PSD_POOLED)
    s <- sample_concentrations(parts, samples, w)
    river_scaled <- psd_apply_river_cf(s, fits, w)
    pooled_cf <- psd_cf(pooled$slope, w)
    pooled_scaled <- s$conc_L * pooled_cf
    river_counts <- fits$n_window[match(RIVERS, fits$river)]
    counts <- setNames(as.list(river_counts), paste0("n_", tolower(gsub(" ", "_", RIVERS))))
    bind_cols(windows[i, ], select(pooled, window, n_window),
              as_tibble(counts),
              tibble(any_river_n_below_100 = any(river_counts < 100),
                     n_samples = nrow(s), mean_conc_L = mean(s$conc_L),
                     median_conc_L = median(s$conc_L),
                     mean_1_5000_L = mean(river_scaled), median_1_5000_L = median(river_scaled),
                     pooled_slope = pooled$slope, pooled_se = pooled$se, pooled_CF = pooled_cf,
                     pooled_mean_1_5000_L = mean(pooled_scaled),
                     pooled_median_1_5000_L = median(pooled_scaled)))
  }))
  estimates <- c("mean_1_5000_L", "median_1_5000_L", "pooled_mean_1_5000_L", "pooled_median_1_5000_L")
  bind_rows(result,
            summarise(result, scenario = "Minimum across windows", across(all_of(estimates), min)),
            summarise(result, scenario = "Maximum across windows", across(all_of(estimates), max)))
}

psd_leave_one_river <- function(concentrations, all_slopes, lim) {
  values <- psd_apply_river_cf(concentrations, all_slopes, lim)
  bind_rows(lapply(RIVERS, function(river) {
    omit <- concentrations$river == river
    tibble(river_omitted = river, n_samples = sum(!omit),
           mean_1_5000_L = mean(values[!omit]), median_1_5000_L = median(values[!omit]),
           share_of_headline_mean = sum(values[omit]) / sum(values))
  }))
}

psd_floor_share <- function(all_slopes, lim) {
  river_fits <- filter(all_slopes, river != PSD_POOLED)
  floors <- c(10, 50, lim[["lo"]])
  bind_rows(lapply(seq_len(nrow(river_fits)), function(i) {
    fit <- river_fits[i, ]
    fraction <- lod_integral(PSD_TARGET[1], floors, fit$slope) /
      lod_integral(PSD_TARGET[1], PSD_TARGET[2], fit$slope)
    tibble(river = fit$river, slope = fit$slope, cutoff_um = floors,
           share_below_cutoff = fraction)
  }))
}

psd_buoyancy <- function(parts) {
  by_sample <- parts |>
    mutate(buoyant = polymer %in% c("poly(propylene)", "poly(ethylene)"),
           depth = factor(depth, levels = rev(PSD_DEPTHS))) |>
    summarise(k = sum(buoyant), n = n(), .by = c(id, depth))
  by_depth <- by_sample |>
    summarise(k = sum(k), n = sum(n), n_samples = n(), .by = depth) |>
    arrange(desc(depth)) |>
    mutate(prop = k / n)
  fit <- glm(cbind(k, n - k) ~ depth, family = quasibinomial(), data = by_sample)
  co <- coef(summary(fit))["depthsurface", ]
  # Intervals allow for clustering of particles within samples.
  link <- predict(fit, newdata = by_depth, se.fit = TRUE)
  half <- qt(0.975, df.residual(fit)) * link$se.fit
  mutate(by_depth,
         p_prop_test_surface_greater = prop.test(k, n, alternative = "greater")$p.value,
         low95 = plogis(link$fit - half), high95 = plogis(link$fit + half),
         log_odds_surface = co[[1]], log_odds_se = co[[2]],
         quasibinomial_dispersion = summary(fit)$dispersion,
         p_quasibinomial_surface_greater = pt(co[[3]], df.residual(fit), lower.tail = FALSE),
         depth = as.character(depth))
}

psd_particle_metrics <- function(groups) {
  fmt <- function(x) {
    x <- quantile(x, c(0.5, 0.25, 0.75), na.rm = TRUE)
    x <- format(signif(x, 3), big.mark = ",", scientific = FALSE, trim = TRUE)
    sprintf("%s (%s-%s)", x[1], x[2], x[3])
  }
  bind_rows(lapply(names(groups), function(river) {
    bind_rows(lapply(PSD_SHAPES, function(shape) {
      p <- groups[[river]]
      if (shape != "all") p <- filter(p, .data$shape == .env$shape)
      summarise(p, river = .env$river, shape = .env$shape, n = n(),
                across(c(length_um, width_um, area_um2, volume_um3), fmt))
    }))
  }))
}

psd_metric_density <- function(x, fit, bin_edges) {
  x <- sort(x[is.finite(x) & x > 0])
  w <- c(fit$window_lo, fit$window_hi)
  grid <- bin_edges(w, range(x))
  grid <- sort(unique(c(grid[abs(log(grid / w[1])) > 1e-9 &
                              abs(log(grid / w[2])) > 1e-9], w)))
  lo <- head(grid, -1)
  hi <- tail(grid, -1)
  n <- lod_counts(x, grid)
  L <- exp(seq(log(w[1]), log(w[2]), length.out = 100))
  normalizer <- fit$n_window / lod_integral(w[1], w[2], fit$slope)
  bind_rows(
    tibble(series = "bins", x = sqrt(lo * hi), dN_dSize = n / (hi - lo),
           bin_lo = lo, bin_hi = hi, count = n, in_window = lo >= w[1] & hi <= w[2]),
    tibble(series = "curve", x = L, dN_dSize = normalizer * L^fit$slope, in_window = TRUE)
  )
}

psd_save_figure <- function(plot, data, path, width, height) {
  readr::write_csv(data, sub("\\.png$", "_data.csv", path))
  ggsave(path, plot, width = width, height = height, dpi = 300, bg = "white")
}

psd_figures <- function(groups, slopes, metric_specs, buoyancy, lim, out_fig, literature_path, length_draws) {
  # The figure labels and literature interval names are UTF-8.
  if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
    old_ctype <- Sys.setlocale("LC_CTYPE")
    on.exit(Sys.setlocale("LC_CTYPE", old_ctype))
    Sys.setlocale("LC_CTYPE", ".UTF-8")
  }
  source("R/manuscript_figures.R", local = TRUE, encoding = "UTF-8")
  main <- file.path(out_fig, "main")
  si <- file.path(out_fig, "si")
  for (dir in c(main, si)) dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  length_fig <- plot_length_psd_differential(
    mutate(groups[[PSD_POOLED]], sample_location = river),
    windows = metric_specs$length$windows, include_curves = TRUE,
    slope_ci = filter(slopes, metric == "length", river != PSD_POOLED) |>
      transmute(river, shape, a_low = low95_cluster, a_high = high95_cluster),
    slope_draws = length_draws)
  length_data <- bind_rows(
    bins = length_fig$bins, curve = length_fig$curves,
    fit = filter(slopes, metric == "length", river != PSD_POOLED) |>
      mutate(shape = unname(MS_SHAPE_LEVELS[shape])),
    .id = "series"
  )
  psd_save_figure(length_fig$plot, length_data, file.path(main, "Fig6_length_psd.png"), 9, 7)
  write_size_limit_figure(groups[[PSD_POOLED]]$length_um, lim, si)

  buoy <- mutate(buoyancy, depth = factor(depth, PSD_DEPTHS))
  psd_save_figure(plot_psd_buoyancy(buoy), buoy, file.path(si, "FigS_buoyant_by_depth.png"), 4, 4)

  metric_labs <- c(length = "Length (\u00b5m)", area = "Surface area (\u00b5m\u00b2)",
                   volume = "Volume (\u00b5m\u00b3)")
  metrics_data <- bind_rows(lapply(names(metric_specs), function(metric) {
    if (metric == "length") {
      return(transmute(filter(length_data, series != "fit"), series, river, shape, metric = "length",
                       x = coalesce(L_mid, L), dN_dSize = coalesce(dNdL, fit),
                       bin_lo = L_lo, bin_hi = L_hi, count = n, in_window))
    }
    spec <- metric_specs[[metric]]
    d <- filter(slopes, .data$metric == .env$metric, river != PSD_POOLED)
    bind_rows(lapply(seq_len(nrow(d)), function(i) {
      row <- d[i, ]
      p <- groups[[row$river]]
      x <- if (row$shape == "all") p[[spec$column]] else p[[spec$column]][p$shape == row$shape]
      psd_metric_density(x, row, ms_bin_edges) |>
        mutate(river = row$river, shape = unname(MS_SHAPE_LEVELS[row$shape]), metric = .env$metric)
    }))
  })) |>
    mutate(metric = factor(metric_labs[metric], metric_labs),
           shape = factor(shape, MS_SHAPE_LEVELS), river = factor(river, RIVERS))
  psd_save_figure(plot_psd_metric_fits(metrics_data, RIVERS), metrics_data,
                  file.path(si, "FigS_metrics_fits.png"), 9, 7)

  metric_slopes <- filter(slopes, shape == "all") |>
    mutate(metric = factor(metric_labs[metric], metric_labs),
           group = factor(river, c(PSD_POOLED, RIVERS)), a_psd = slope,
           low95 = coalesce(low95_cluster, low95), high95 = coalesce(high95_cluster, high95))
  metric_plot <- plot_slopes_by_metric(metric_slopes)
  metric_plot$layers[[1]]$mapping <- aes(ymin = .data$low95, ymax = .data$high95)
  psd_save_figure(metric_plot, metric_slopes,
                  file.path(si, "FigS_metrics_slopes.png"), 8, 3.8)

  cluster_label <- "95% date-cluster bootstrap CI"
  se_label <- "95% CI (\u00b11.96 SE)"
  ours <- filter(slopes, metric == "length", river == PSD_POOLED | shape == "all") |>
    transmute(source = "This study", row = if_else(shape == "all", river, unname(MS_SHAPE_LEVELS[shape])),
              a_psd = slope, lo = coalesce(low95_cluster, low95), hi = coalesce(high95_cluster, high95),
              interval = if_else(is.na(low95_cluster), se_label, cluster_label))
  lit <- readr::read_csv(literature_path, show_col_types = FALSE)
  comparison <- bind_rows(ours, lit)
  interval_styles <- setNames(c("solid", "solid", "dashed"),
                              c(cluster_label, se_label, "\u00b11 SD (as reported)"))
  literature_plot <- suppressMessages(plot_slope_literature(comparison) +
    scale_linetype_manual(NULL, values = interval_styles))
  psd_save_figure(literature_plot, comparison,
                  file.path(si, "FigS_literature.png"), 8, 6)
}

# How the 1-5000 um mean depends on two choices that the intervals do not cover:
# the smallest size extrapolated to, and weighting particles by the subsampling factor.
psd_rescaling_alternatives <- function(parts, concentrations, all_slopes, lim) {
  a <- all_slopes$slope[match(RIVERS, all_slopes$river)]
  weighted <- filter(parts, in_limits(length_um, lim)) |>
    summarise(slope = psd_fast_slope(sum(aliquot_factor), sum(aliquot_factor * log(length_um)), lim), .by = river)
  row <- function(scenario, slopes, target_lo) {
    cf <- vapply(slopes, function(s) lod_integral(target_lo, PSD_TARGET[2], s) /
                   lod_integral(lim[["lo"]], lim[["hi"]], s), numeric(1))
    x <- concentrations$conc_L * cf[match(concentrations$river, RIVERS)]
    tibble(scenario, target_lo_um = target_lo, mean_L = mean(x), median_L = median(x))
  }
  bind_rows(lapply(c(1, 10, 20, 50), function(lo) row("Smallest size", a, lo)),
            row("Particles weighted by subsampling factor", weighted$slope[match(RIVERS, weighted$river)], 1))
}

manuscript_psd <- function(out_data = river_output_path(), out_fig = river_figure_path(),
                           literature_path = "data_input/literature_slopes.csv") {
  river_check_output(out_data)
  river_check_output(out_fig, "figures")
  samples <- read_river_samples()
  parts <- read_river_particles(samples)
  limits_table <- psd_size_limits(parts)
  headline <- filter(limits_table, used)
  if (nrow(headline) != 1L) stop("The headline size-limit window failed.")
  lim <- c(lo = headline$window_lo, hi = headline$window_hi)

  ratios <- summarise(parts, ratio = median(1 / aspect_ratio, na.rm = TRUE), .by = shape)
  parts <- left_join(parts, ratios, by = "shape") |>
    mutate(volume_um3 = if_else(shape == "fragment", pi / 6 * length_um * width_um^2 * ratio,
                                pi * (width_um / 2)^2 * length_um))
  groups <- c(setNames(list(parts), PSD_POOLED), split(parts, parts$river))
  windows <- psd_length_windows(lim)
  bounds <- function(w) list(lower_lod_um = w[[1]], upper_lod_um = w[[2]])
  metrics <- list(
    length = list(column = "length_um", windows = windows),
    area = list(column = "area_um2", windows = area_window_from_length(parts, windows)),
    volume = list(column = "volume_um3", windows = volume_lod_bounds(
      bounds(windows$fragment), bounds(windows$fiber),
      ratios$ratio[ratios$shape == "fragment"], ratios$ratio[ratios$shape == "fiber"],
      all_length_window = windows$all))
  )
  concentrations <- sample_concentrations(parts, samples, lim)
  bootstrap <- psd_date_bootstrap(concentrations)
  shape_parts <- c(list(all = parts), split(parts, parts$shape))
  date_totals <- lapply(metrics, function(m) {
    Map(function(p, w) psd_date_totals(p, m$column, w, bootstrap),
        shape_parts[PSD_SHAPES], m$windows[PSD_SHAPES])
  })
  draws <- Map(function(totals, m) {
    Map(function(d, w) psd_slope_draws(d, w, bootstrap), totals, m$windows[PSD_SHAPES])
  }, date_totals, metrics)
  slopes <- bind_rows(Map(function(m, boot) {
    cluster <- bind_rows(lapply(boot, function(b) {
      bind_cols(tibble(river = rownames(b$slopes)), psd_cluster_intervals(b$slopes, b$n_dates))
    }), .id = "shape")
    left_join(psd_fit_groups(groups, m$column, m$windows), cluster, by = c("river", "shape"))
  }, metrics, draws), .id = "metric")
  length_slopes <- filter(slopes, metric == "length")
  all_slopes <- filter(length_slopes, shape == "all")
  rescaling <- psd_rescaling_tables(concentrations, all_slopes, lim,
                                    bootstrap$sampled, draws$length$all$slopes)
  in_window <- filter(parts, in_limits(length_um, lim))
  buoyancy <- psd_buoyancy(in_window)
  tables <- c(list(size_limits = limits_table, slopes = length_slopes,
                   slopes_by_depth = psd_depth_slopes(parts, lim, bootstrap),
                   slopes_area_volume = filter(slopes, metric != "length"),
                   heterogeneity = psd_heterogeneity(length_slopes, date_totals$length$all, bootstrap)),
              rescaling,
              list(rescaling_range = psd_rescaling_range(groups, samples, lim, limits_table),
                   rescaling_alternatives = psd_rescaling_alternatives(parts, concentrations, all_slopes, lim),
                   leave_one_river = psd_leave_one_river(concentrations, all_slopes, lim),
                   rescaling_floor_share = psd_floor_share(all_slopes, lim),
                   buoyancy = buoyancy,
                   polymer_densities = polymer_density_lookup() |>
                     tibble::add_row(polymer_group = "other (default)", density_g_cm3 = 1.10,
                             source_note = "Kooi et al. (2021), mean for surface waters") |>
                     transmute(polymer_group, density_g_cm3, source_note,
                               class_freshwater = if_else(density_g_cm3 < 1, "buoyant", "settling")),
                   particle_metrics = psd_particle_metrics(lapply(groups, filter, in_limits(length_um, lim)))))
  dir.create(out_data, showWarnings = FALSE, recursive = TRUE)
  for (name in names(tables)) readr::write_csv(tables[[name]], file.path(out_data, paste0(name, ".csv")))
  psd_figures(groups, slopes, metrics, buoyancy, lim, out_fig, literature_path,
              lapply(draws$length, `[[`, "slopes"))

  old_figs <- c("fig6_length_by_river_shape.png", "figS_single_vs_two_segment.png",
                "figS_buoyant_by_depth.png", "figS_metrics_fits.png", "figS_metrics_slopes.png",
                "figS_literature.png")
  unlink(c(file.path(out_data, "two_segment.csv"), file.path(out_fig, old_figs)))
  invisible(tables)
}

if (sys.nframe() == 0L) {
  elapsed <- system.time(manuscript_psd())[["elapsed"]]
  cat(sprintf("Manuscript PSD completed in %.2f seconds.\n", elapsed))
}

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
    lim <- size_limits(parts, bin)
    failed <- !all(is.finite(lim)) || lim[["lo"]] < 50 || lim[["hi"]] > 1000 ||
      lim[["lo"]] >= lim[["hi"]]
    tibble(bin_um = bin, window_lo = lim[["lo"]], window_hi = lim[["hi"]],
           window = psd_window(window_lo, window_hi), used = bin == SEGUR_BIN_UM && !failed,
           failed = failed)
  }))
}

psd_heterogeneity <- function(slopes) {
  d <- filter(slopes, river != PSD_POOLED, shape == "all")
  w <- 1 / d$se^2
  Q <- sum(w * (d$slope - weighted.mean(d$slope, w))^2)
  df <- nrow(d) - 1L
  tibble(Q, df, p = pchisq(Q, df, lower.tail = FALSE), I2 = if (Q == 0) 0 else max(0, 100 * (Q - df) / Q))
}

psd_depth_slopes <- function(parts, lim) {
  fits <- bind_rows(lapply(PSD_DEPTHS, function(depth) {
    bind_cols(tibble(depth), psd_fit(parts$length_um[parts$depth == depth], lim))
  }))
  delta <- fits$slope[1] - fits$slope[2]
  se <- sqrt(sum(fits$se^2))
  # Two-sided normal test at alpha = 0.05, with the estimated SE held fixed.
  power <- function(effect_z) pnorm(effect_z - PSD_CI_Z) + pnorm(-effect_z - PSD_CI_Z)
  mde_z <- uniroot(function(effect_z) power(effect_z) - 0.8, c(0, 10))$root
  bind_rows(fits, tibble(depth = "surface - subsurface",
                         window = psd_window(lim[[1]], lim[[2]]),
                         window_lo = lim[[1]], window_hi = lim[[2]],
                         slope = delta, se = se,
                         low95 = delta - PSD_CI_Z * se, high95 = delta + PSD_CI_Z * se,
                         z = delta / se, p = 2 * pnorm(-abs(delta / se)), mde_80 = mde_z * se))
}

psd_cf <- function(a, lim) {
  correction_factor(a, lim[[1]], lim[[2]], PSD_TARGET[1], PSD_TARGET[2],
                    slope_convention = "differential")
}

psd_date_bootstrap <- function(concentrations, n_boot) {
  if (anyNA(concentrations$date)) stop("The date bootstrap requires a date for every sample.")
  lapply(split(concentrations, concentrations$river, drop = TRUE), function(d) {
    clusters <- split(d$conc_L, d$date)
    n_dates <- length(clusters)
    width <- max(lengths(clusters))
    # Keep every sample of each selected date. Pad shorter dates with NA so
    # each replicate can occupy one matrix column, omitting padding in summaries.
    by_date <- vapply(clusters, function(values) {
      length(values) <- width
      values
    }, numeric(width))
    dim(by_date) <- c(width, n_dates)
    index <- sample.int(n_dates, n_dates * n_boot, replace = TRUE)
    matrix(by_date[, index, drop = FALSE], ncol = n_boot)
  })
}

psd_quantiles <- function(x) unname(quantile(x, c(0.025, 0.975)))

psd_apply_river_cf <- function(concentrations, all_slopes, lim) {
  cf <- psd_cf(all_slopes$slope, lim)
  concentrations$conc_L * cf[match(concentrations$river, all_slopes$river)]
}

psd_rescaling_row <- function(river, role, fit, lim, measured, sampled, observed, slope_only, combined) {
  measured_ci <- psd_quantiles(colMeans(sampled, na.rm = TRUE))
  slope_ci <- psd_quantiles(colMeans(slope_only))
  combined_ci <- psd_quantiles(colMeans(combined, na.rm = TRUE))
  median_ci <- psd_quantiles(matrixStats::colMedians(combined, na.rm = TRUE))
  iqr <- unname(quantile(observed, c(0.25, 0.75)))
  tibble(river, basis_role = role, slope = if (is.null(fit)) NA_real_ else fit$slope,
         se = if (is.null(fit)) NA_real_ else fit$se, window = psd_window(lim[[1]], lim[[2]]),
         window_lo_um = lim[[1]], window_hi_um = lim[[2]], mean_conc_L = mean(measured),
         mean_conc_low95_L = measured_ci[1], mean_conc_high95_L = measured_ci[2],
         median_conc_L = median(measured),
         CF = if (is.null(fit)) NA_real_ else psd_cf(fit$slope, lim),
         mean_1_5000_L = mean(observed), slope_low95_L = slope_ci[1], slope_high95_L = slope_ci[2],
         combined_low95_L = combined_ci[1], combined_high95_L = combined_ci[2],
         median_1_5000_L = median(observed),
         median_combined_low95_L = median_ci[1], median_combined_high95_L = median_ci[2],
         q25_1_5000_L = iqr[1], q75_1_5000_L = iqr[2], bootstrap_replicates = ncol(sampled))
}

psd_rescaling_tables <- function(concentrations, all_slopes, lim, n_boot = 10000L) {
  set.seed(1)
  sampled <- psd_date_bootstrap(concentrations, n_boot)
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
  draws <- lapply(fits, function(fit) psd_cf(rnorm(n_boot, fit$slope, fit$se), lim))
  observed <- lapply(river_groups, psd_apply_river_cf, all_slopes = all_slopes, lim = lim)
  fixed <- lapply(river_groups, function(d) d$conc_L)
  slope_only <- Map(outer, fixed, draws[names(fixed)])
  combined <- Map(function(x, cf) sweep(x, 2, cf, "*"), sampled, draws[names(sampled)])
  all_sampled <- do.call(rbind, sampled)
  all_measured <- concentrations$conc_L

  headline <- psd_rescaling_row(
    PSD_HEADLINE, "headline", NULL, lim, all_measured, all_sampled, unlist(observed),
    do.call(rbind, slope_only), do.call(rbind, combined))
  river_rows <- bind_rows(lapply(names(river_groups), function(river) {
    psd_rescaling_row(river, "river", fits[[river]], lim, fixed[[river]], sampled[[river]],
                      observed[[river]], slope_only[[river]], combined[[river]])
  }))
  # Each pooled-slope replicate uses one common slope for every sampled river.
  pooled <- fits[[PSD_POOLED]]
  pooled_draws <- draws[[PSD_POOLED]]
  comparison <- psd_rescaling_row(
    PSD_SI_COMPARISON, "SI comparison", pooled, lim, all_measured, all_sampled,
    all_measured * psd_cf(pooled$slope, lim),
    outer(all_measured, pooled_draws), sweep(all_sampled, 2, pooled_draws, "*"))

  list(rescaled_concentrations = bind_rows(headline, river_rows, comparison),
       rescaling_inputs = inputs)
}

psd_rescaling_range <- function(groups, samples, lim, limits_table) {
  floors <- sort(unique(c(100, lim[["lo"]], 125, 150, 175, 200)))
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
  mutate(by_depth,
         p_prop_test_surface_greater = prop.test(k, n, alternative = "greater")$p.value,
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

psd_figures <- function(groups, slopes, metric_specs, buoyancy, lim, out_fig, literature_path) {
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
    windows = metric_specs$length$windows, include_curves = TRUE)
  length_data <- bind_rows(
    bins = length_fig$bins, curve = length_fig$curves,
    fit = filter(slopes, metric == "length", river != PSD_POOLED) |>
      mutate(shape = unname(MS_SHAPE_LEVELS[shape])),
    .id = "series"
  )
  psd_save_figure(length_fig$plot, length_data, file.path(main, "Fig6_length_psd.png"), 9, 7)
  write_size_limit_figure(groups[[PSD_POOLED]]$length_um, lim, si)

  intervals <- t(mapply(function(k, n) binom.test(k, n)$conf.int, buoyancy$k, buoyancy$n))
  buoy <- mutate(buoyancy, low95 = intervals[, 1], high95 = intervals[, 2],
                 depth = factor(depth, PSD_DEPTHS))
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
           group = factor(river, c(PSD_POOLED, RIVERS)), a_psd = slope)
  psd_save_figure(plot_slopes_by_metric(metric_slopes), metric_slopes,
                  file.path(si, "FigS_metrics_slopes.png"), 8, 3.8)

  ours <- filter(slopes, metric == "length", river == PSD_POOLED | shape == "all") |>
    transmute(source = "This study", row = if_else(shape == "all", river, unname(MS_SHAPE_LEVELS[shape])),
              a_psd = slope, lo = low95, hi = high95, interval = "95% CI (\u00b11.96 SE)")
  lit <- readr::read_csv(literature_path, show_col_types = FALSE)
  comparison <- bind_rows(ours, lit)
  psd_save_figure(plot_slope_literature(comparison), comparison,
                  file.path(si, "FigS_literature.png"), 8, 6)
}

manuscript_psd <- function(out_data = "data_output/manuscript", out_fig = "figures/manuscript",
                           literature_path = "data_input/literature_slopes.csv") {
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
  slopes <- bind_rows(lapply(metrics, function(m) psd_fit_groups(groups, m$column, m$windows)),
                      .id = "metric")
  length_slopes <- filter(slopes, metric == "length")
  concentrations <- sample_concentrations(parts, samples, lim)
  all_slopes <- filter(length_slopes, shape == "all")
  rescaling <- psd_rescaling_tables(concentrations, all_slopes, lim)
  in_window <- filter(parts, in_limits(length_um, lim))
  buoyancy <- psd_buoyancy(in_window)
  tables <- c(list(size_limits = limits_table, slopes = length_slopes,
                   slopes_by_depth = psd_depth_slopes(parts, lim),
                   slopes_area_volume = filter(slopes, metric != "length"),
                   heterogeneity = psd_heterogeneity(length_slopes)),
              rescaling,
              list(rescaling_range = psd_rescaling_range(groups, samples, lim, limits_table),
                   leave_one_river = psd_leave_one_river(concentrations, all_slopes, lim),
                   rescaling_floor_share = psd_floor_share(all_slopes, lim),
                   buoyancy = buoyancy,
                   particle_metrics = psd_particle_metrics(lapply(groups, filter, in_limits(length_um, lim)))))
  dir.create(out_data, showWarnings = FALSE, recursive = TRUE)
  for (name in names(tables)) readr::write_csv(tables[[name]], file.path(out_data, paste0(name, ".csv")))
  psd_figures(groups, slopes, metrics, buoyancy, lim, out_fig, literature_path)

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

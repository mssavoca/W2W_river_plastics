# Run from the repository root with Rscript R/psd_lattice.R.
suppressPackageStartupMessages(library(ggplot2))
source("R/manuscript_psd.R", local = TRUE, encoding = "UTF-8")
source("R/manuscript_figures.R", local = TRUE, encoding = "UTF-8")

LATTICE_PIXEL_UM <- 25
LATTICE_ESTIMATORS <- c("atom_interval", "pixel_interval", "continuous")
LATTICE_BOOT <- 2500L
LATTICE_SIM_SEED <- 27182L
LATTICE_PERM_SEED <- 61807L

lattice_integral <- function(lo, hi, a) {
  rate <- a + 1
  span <- log(hi / lo)
  z <- rate * span
  factor <- z
  nonzero <- is.finite(z) & z != 0
  factor[nonzero] <- expm1(z[nonzero]) / z[nonzero]
  factor[is.finite(z) & z == 0] <- 1
  lo^rate * span * factor
}

lattice_cf <- function(a, window, target = PSD_TARGET) {
  lattice_integral(target[1], target[2], a) / lattice_integral(window[1], window[2], a)
}

lattice_edges <- function(atoms) {
  stopifnot(length(atoms) >= 2L, all(diff(atoms) > 0))
  gap <- diff(atoms)
  c(max(atoms[1] / 2, atoms[1] - gap[1] / 2),
    head(atoms, -1) + gap / 2,
    tail(atoms, 1) + tail(gap, 1) / 2)
}

lattice_support <- function(atoms, max_size = max(atoms)) {
  # Center the 25 um bins at integer pixel multiples. Each bin covers one
  # axial quantization step, and the axial atoms lie away from its boundaries.
  list(atoms = atoms, atom = lattice_edges(atoms),
       pixel = seq(LATTICE_PIXEL_UM / 2, max_size + LATTICE_PIXEL_UM, by = LATTICE_PIXEL_UM))
}

lattice_window <- function(window, estimator, support) {
  if (estimator == "continuous") return(setNames(window, c("lo", "hi")))
  if (estimator == "atom_interval") {
    # Use the boundary immediately before the first atom at or above each limit.
    # Thus limits in the same atom gap select identical cells.
    edges <- support$atom
    index <- findInterval(window, support$atoms, left.open = TRUE) + 1L
  } else {
    edges <- support$pixel
    # Nearest edge, with ties rounded up. Never fit a partial pixel cell.
    index <- findInterval(window, head(edges, -1) + LATTICE_PIXEL_UM / 2) + 1L
  }
  if (diff(index) < 2L) stop("The snapped window contains fewer than two cells.")
  setNames(edges[index], c("lo", "hi"))
}

lattice_spec <- function(estimator, window, support, points = support$atoms) {
  limits <- lattice_window(window, estimator, support)
  spec <- list(window = limits, estimator = estimator)
  if (estimator == "continuous") {
    x <- points[in_limits(points, limits)]
    return(c(spec, list(x = x, log_mid = log(x), half_span = rep(0, length(x)))))
  }
  edges <- if (estimator == "atom_interval") support$atom else support$pixel
  edges <- edges[edges >= limits[1] & edges <= limits[2]]
  lo <- head(edges, -1)
  hi <- tail(edges, -1)
  x <- if (estimator == "atom_interval") support$atoms[match(lo, support$atom)] else (lo + hi) / 2
  c(spec, list(edges = edges, x = x, log_mid = (log(lo) + log(hi)) / 2,
               half_span = log(hi / lo) / 2))
}

lattice_cells <- function(x, spec) {
  if (spec$estimator == "continuous") return(match(x, spec$x))
  i <- findInterval(x, spec$edges)
  i[!in_limits(x, spec$window)] <- NA_integer_
  i
}

lattice_counts <- function(cell, group, weight, n_cell, n_group) {
  index <- cell + (group - 1L) * n_cell
  keep <- !is.na(index)
  # The zero-weight sentinel keeps the output dimensions for absent cells/dates.
  total <- rowsum(c(weight[keep], rep(0, n_cell * n_group)),
                  c(index[keep], seq_len(n_cell * n_group)), reorder = TRUE)
  matrix(total, nrow = n_cell, ncol = n_group)
}

# Derivatives of the log integral: mean and variance of log(length) within an
# interval. A series evaluates the removable singularity near a = -1.
lattice_log_moments <- function(mid, half, rate) {
  z <- outer(half, rate)
  small <- is.finite(z) & abs(z) < 0.12
  zs <- z[small]
  z2 <- zs^2
  f <- v <- z
  f[small] <- zs * (1/3 + z2 * (-1/45 + z2 * (2/945 - z2 / 4725)))
  v[small] <- 1/3 + z2 * (-1/15 + z2 * (2/189 - z2 / 675))
  zb <- z[!small]
  f[!small] <- 1 / tanh(zb) - 1 / zb
  v[!small] <- 1 / zb^2 - 1 / sinh(zb)^2
  list(mean = mid + half * f, variance = half^2 * v)
}

lattice_fit <- function(count, spec, n = colSums(count)) {
  total <- colSums(count)
  win_mid <- mean(log(spec$window))
  win_half <- diff(log(spec$window)) / 2
  a_grid <- seq(-10, 5, by = 0.05)
  mean_log <- drop(crossprod(spec$log_mid, count)) / pmax(total, 1)
  grid_mean <- drop(lattice_log_moments(win_mid, win_half, a_grid + 1)$mean)
  a <- approx(grid_mean, a_grid, mean_log, rule = 2)$y
  if (spec$estimator == "continuous") {
    for (i in 1:2) {
      win <- lattice_log_moments(win_mid, win_half, a + 1)
      a <- pmin(5, pmax(-10, a + (mean_log - drop(win$mean)) / drop(win$variance)))
    }
  } else {
    # The midpoint fit is a starting value. Solve the integrated-cell score
    # with a vectorized, bracketed Newton iteration over all count columns.
    lo <- rep(-10, length(a))
    hi <- rep(5, length(a))
    valid <- n >= 10 & total > 0
    for (iteration in seq_len(30L)) {
      win <- lattice_log_moments(win_mid, win_half, a + 1)
      cells <- lattice_log_moments(spec$log_mid, spec$half_span, a + 1)
      score <- colSums(count * cells$mean) / pmax(total, 1) - drop(win$mean)
      info <- drop(win$variance) - colSums(count * cells$variance) / pmax(total, 1)
      lo[score > 0] <- a[score > 0]
      hi[score < 0] <- a[score < 0]
      step <- a + score / pmax(info, 1e-10)
      outside <- step < lo | step > hi
      at_bound <- (a == -10 & score < 0) | (a == 5 & score > 0)
      step[outside] <- (lo[outside] + hi[outside]) / 2
      step[at_bound | !valid] <- a[at_bound | !valid]
      done <- abs(step - a) < 1e-7
      a <- step
      if (all(done)) break
      if (iteration == 30L) stop("Interval likelihood did not converge.")
    }
  }
  a[n < 10 | total <= 0] <- NA_real_
  a
}

lattice_q <- function(draws) {
  unname(quantile(draws, c(0.025, 0.975), na.rm = TRUE))
}

lattice_diameter <- function(dx, dy) LATTICE_PIXEL_UM * (1 + sqrt(dx^2 + dy^2))

lattice_measurement <- function(length_um) {
  observed <- round(length_um, 2)
  axis <- 0:ceiling(max(length_um) / LATTICE_PIXEL_UM)
  attainable <- unique(round(lattice_diameter(rep(axis, each = length(axis)),
                                             rep(axis, times = length(axis))), 2))
  atoms <- sort(unique(observed))
  tibble(length_um = atoms, n = tabulate(match(observed, atoms), length(atoms)),
         matches_center_diameter_plus_pixel = atoms %in% attainable)
}

lattice_rasterize <- function(length_um, width_ratio, angle, x_offset, y_offset) {
  # Center inclusion in a rotated ellipse. For any two occupied rows the
  # diameter is attained by a leftmost and a rightmost occupied center.
  a <- length_um / (2 * LATTICE_PIXEL_UM)
  b <- a * width_ratio
  xx <- (a * cos(angle))^2 + (b * sin(angle))^2
  yy <- (a * sin(angle))^2 + (b * cos(angle))^2
  xy <- (a^2 - b^2) * cos(angle) * sin(angle)
  radius <- floor(sqrt(yy) + abs(y_offset))
  result <- rep(NA_real_, length(a))
  for (group in split(seq_along(a), radius)) {
    r <- radius[group[1]]
    rows <- -r:r
    y <- outer(rows, y_offset[group], "-")
    scale_y <- sqrt(yy[group])
    z <- sweep(y, 2, scale_y, "/")
    x_mid <- sweep(y, 2, xy[group] / yy[group], "*") +
      rep(x_offset[group], each = length(rows))
    half <- sweep(sqrt(pmax(1 - z^2, 0)), 2, a[group] * b[group] / scale_y, "*")
    left <- ceiling(x_mid - half)
    right <- floor(x_mid + half)
    empty <- abs(z) > 1 | left > right
    left[empty] <- Inf
    right[empty] <- -Inf
    diameter2 <- rep(-Inf, length(group))
    for (i in seq_along(rows)) {
      length_x <- right[i, ] - left[i, ]
      diameter2 <- pmax(diameter2, ifelse(is.finite(length_x), length_x^2, -Inf))
      for (j in seq_len(i - 1L)) {
        length_x <- pmax(right[i, ] - left[j, ], right[j, ] - left[i, ])
        diameter2 <- pmax(diameter2, ifelse(is.finite(length_x), length_x^2 + (i - j)^2, -Inf))
      }
    }
    result[group] <- ifelse(is.finite(diameter2), round(lattice_diameter(sqrt(pmax(diameter2, 0)), 0), 2),
                            NA_real_)
  }
  result
}

lattice_sim_lengths <- function(n, a, width_ratio, min_measured = 0) {
  # Inverse CDF of the true 30-1000 um power law, followed by rasterization.
  rate <- a + 1
  truth <- (30^rate + runif(n) * (1000^rate - 30^rate))^(1 / rate)
  # A center-to-center diameter cannot exceed the true major axis.
  possible <- truth + LATTICE_PIXEL_UM >= min_measured - 0.005
  result <- rep(NA_real_, n)
  m <- sum(possible)
  result[possible] <- lattice_rasterize(truth[possible], sample(width_ratio, m, replace = TRUE),
                                        runif(m, 0, pi), runif(m, -0.5, 0.5), runif(m, -0.5, 0.5))
  result
}

lattice_simulation <- function(parts, samples, support, path, reps = 120L) {
  ratios <- with(parts, width_um / length_um)
  ratios <- ratios[is.finite(ratios) & ratios > 0 & ratios <= 1]
  weights <- samples$aliquot_factor
  truth <- c(-2, -2.5, -3)
  sizes <- c(3000L, 700L)
  lowers <- seq(100, 200, 5)
  upper <- 480
  functions <- lapply(c("lattice_simulation", "lattice_sim_lengths", "lattice_rasterize",
                        "lattice_diameter", "lattice_spec", "lattice_window", "lattice_edges", "lattice_cells",
                        "lattice_counts", "lattice_fit", "lattice_log_moments"), function(x) body(get(x)))
  key <- digest::digest(list(functions, support$atoms, ratios, weights, reps, LATTICE_PIXEL_UM,
                            LATTICE_SIM_SEED, LATTICE_ESTIMATORS))
  if (file.exists(path)) {
    cached <- readr::read_csv(path, show_col_types = FALSE)
    expected_rows <- length(truth) * length(sizes) * length(lowers) * length(LATTICE_ESTIMATORS) * 2L
    if (nrow(cached) == expected_rows && "cache_key" %in% names(cached) &&
        all(cached$cache_key %in% key)) return(cached)
  }

  set.seed(LATTICE_SIM_SEED)
  examples <- c(60.36, 80.90, 95.71, 104.06, 115.14)
  # Pilot calibrates latent draws so the number measured in the reference
  # window is about 3000 or 700. Retain all measured lengths for the sweeps.
  pilots <- lapply(truth, function(a) lattice_sim_lengths(20000L, a, ratios))
  seen_examples <- all(examples %in% unlist(pilots))
  min_measured <- min(vapply(LATTICE_ESTIMATORS, function(estimator) {
    lattice_window(c(min(lowers), upper), estimator, support)[[1]]
  }, numeric(1)))
  results <- bind_rows(lapply(seq_along(truth), function(i) {
    a <- truth[i]
    retained <- mean(in_limits(pilots[[i]], c(lo = 115, hi = upper)) %in% TRUE)
    bind_rows(lapply(sizes, function(size) {
      n_drawn <- round(size / retained)
      lengths <- lattice_sim_lengths(n_drawn * reps, a, ratios, min_measured)
      keep <- is.finite(lengths)
      x <- lengths[keep]
      replicate <- rep(seq_len(reps), each = n_drawn)[keep]
      weight <- sample(weights, length(x), replace = TRUE)
      matched <- x %in% support$atoms
      continuous <- sort(unique(x))
      atom <- match(x, continuous)
      unweighted_count <- lattice_counts(atom, replicate, rep(1, length(x)), length(continuous), reps)
      weighted_count <- lattice_counts(atom, replicate, weight, length(continuous), reps)
      ref_n <- sum(x >= 115 & x < upper) / reps
      summaries <- bind_rows(lapply(LATTICE_ESTIMATORS, function(estimator) {
        fits <- lapply(lowers, function(lo) {
          spec <- lattice_spec(estimator, c(lo, upper), support, continuous)
          cell <- lattice_cells(continuous, spec)
          keep <- !is.na(cell)
          collapse <- function(count) {
            rowsum(rbind(count[keep, , drop = FALSE], matrix(0, length(spec$x), reps)),
                   c(cell[keep], seq_along(spec$x)), reorder = TRUE)
          }
          n <- collapse(unweighted_count)
          w <- collapse(weighted_count)
          list(window = spec$window, n = colSums(n),
               weighted = lattice_fit(w, spec, colSums(n)), unweighted = lattice_fit(n, spec))
        })
        bind_rows(lapply(c("weighted", "unweighted"), function(weighting) {
          slopes <- do.call(cbind, lapply(fits, `[[`, weighting))
          valid <- rowSums(!is.finite(slopes)) == 0
          if (!all(valid)) stop("Insufficient simulated particles for a common RMSE comparison.")
          slope_range <- matrixStats::rowRanges(slopes)
          error <- slopes - a
          windows <- do.call(rbind, lapply(fits, `[[`, "window"))
          tibble(estimator, weighting, lower_um = lowers, upper_um = upper,
                 fitted_lo_um = windows[, 1], fitted_hi_um = windows[, 2],
                 mean_n_fit = vapply(fits, function(fit) mean(fit$n), numeric(1)),
                 bias = colMeans(error), rmse = sqrt(colMeans(error^2)),
                 mean_slope_range = mean(slope_range[, 2] - slope_range[, 1]))
        }))
      }))
      mutate(summaries, true_slope = a, target_n = size, mean_n_reference_window = ref_n,
             latent_draws_per_rep = n_drawn, simulated_reps = reps, seed = LATTICE_SIM_SEED,
             fraction_at_observed_atoms_100_500 = mean(matched[x >= 100 & x < 500]),
             example_atoms_seen_in_pilot = seen_examples)
    }))
  }))
  ranking <- summarise(results, selection_mean_rmse = mean(rmse), .by = estimator)
  winner <- ranking$estimator[which.min(ranking$selection_mean_rmse)]
  results <- left_join(results, ranking, by = "estimator") |>
    mutate(selected = estimator == winner, cache_key = key)
  readr::write_csv(results, path)
  results
}

lattice_date_counts <- function(parts, spec, bootstrap, weighting) {
  keys <- function(d) paste(d$river, d$date)
  group <- match(keys(parts), keys(bootstrap$dates))
  stopifnot(!anyNA(group))
  cell <- lattice_cells(parts$length_um, spec)
  n <- lattice_counts(cell, group, rep(1, nrow(parts)), length(spec$x), nrow(bootstrap$dates))
  weighted <- if (weighting == "weighted") {
    lattice_counts(cell, group, parts$aliquot_factor, length(spec$x), nrow(bootstrap$dates))
  } else n
  list(n = n, count = weighted)
}

lattice_cluster_fit <- function(date_counts, date_weights, spec) {
  # The first column is the observed dataset. All other columns resample
  # date clusters, using the same draws as the concentration summaries.
  counts <- Map(`%*%`, date_counts$count, date_weights)
  count <- Reduce(`+`, counts)
  n <- Reduce(`+`, Map(function(x, w) colSums(x) %*% w, date_counts$n, date_weights))
  a <- lattice_fit(count, spec, drop(n))
  win <- lattice_log_moments(mean(log(spec$window)), diff(log(spec$window)) / 2, a + 1)
  cells <- lattice_log_moments(spec$log_mid, spec$half_span, a + 1)
  score <- sweep(cells$mean, 2, drop(win$mean), "-")
  info <- colSums(count) * drop(win$variance) - colSums(count * cells$variance)
  # Use the date-cluster sandwich, with a finite-date correction per stratum.
  # A date drawn twice contributes two cluster scores, not a doubled score.
  sums <- Map(function(x, w) {
    u <- crossprod(x, score)
    d <- nrow(w)
    centered <- sweep(u, 2, colSums(u * w) / d, "-")
    d / (d - 1) * colSums(w * centered^2)
  }, date_counts$count, date_weights)
  se <- sqrt(Reduce(`+`, sums)) / info
  se[!is.finite(se) | info <= 0] <- NA_real_
  list(slope = a, se = se, n = as.integer(n[1]), weighted_n = sum(count[, 1]),
       n_dates = sum(vapply(date_counts$n, function(x) sum(colSums(x) > 0), integer(1))),
       date_count = do.call(cbind, date_counts$count), score = score[, 1], info = info[1])
}

lattice_estimate <- function(parts, spec, bootstrap, weighting, by_river = TRUE, pooled = TRUE) {
  totals <- lattice_date_counts(parts, spec, bootstrap, weighting)
  dates <- bootstrap$river_rows
  totals <- lapply(totals, function(x) lapply(dates, function(i) x[, i, drop = FALSE]))
  weights <- lapply(bootstrap$weights, function(w) cbind(1, w))
  rivers <- if (by_river) {
    setNames(lapply(names(dates), function(river) {
      lattice_cluster_fit(lapply(totals, `[`, river), weights[river], spec)
    }), names(dates))
  }
  if (pooled) rivers[[PSD_POOLED]] <- lattice_cluster_fit(totals, weights, spec)
  rivers
}

lattice_partial_pool <- function(a, variance) {
  # Paule-Mandel solves Q(tau^2) = k - 1 (or returns zero). Each column uses
  # the river slopes and date-sandwich variances re-estimated in that draw.
  valid <- colSums(!is.finite(a) | !is.finite(variance)) == 0
  k <- nrow(a)
  tau2 <- Q <- center <- rep(NA_real_, ncol(a))
  shrunk <- a * NA_real_
  y <- a[, valid, drop = FALSE]
  v <- pmax(variance[, valid, drop = FALSE], .Machine$double.eps)
  calculate <- function(tau) {
    w <- 1 / sweep(v, 2, tau, "+")
    center <- colSums(w * y) / colSums(w)
    list(center = center, Q = colSums(w * sweep(y, 2, center, "-")^2))
  }
  Q[valid] <- calculate(rep(0, ncol(y)))$Q
  lo <- rep(0, ncol(y))
  hi <- ifelse(Q[valid] > k - 1, colSums(sweep(y, 2, colMeans(y), "-")^2) / (k - 1), 0)
  for (i in seq_len(30L)) {
    mid <- (lo + hi) / 2
    above <- calculate(mid)$Q > k - 1
    lo[above] <- mid[above]
    hi[!above] <- mid[!above]
  }
  tau <- (lo + hi) / 2
  center[valid] <- calculate(tau)$center
  tau2[valid] <- tau
  shrink <- sweep(1 / sweep(v, 2, tau, "+"), 2, tau, "*")
  shrunk[, valid] <- shrink * y + sweep(1 - shrink, 2, center[valid], "*")
  list(slopes = shrunk, tau2 = tau2, Q = Q, center = center, df = k - 1L)
}

lattice_study_window <- function(parts, samples, support, window, estimator, weighting = "weighted",
                                 n_boot = LATTICE_BOOT, pooled = TRUE, partial_pool = TRUE) {
  spec <- lattice_spec(estimator, window, support, sort(unique(parts$length_um)))
  concentrations <- sample_concentrations(parts, samples, spec$window)
  bootstrap <- psd_date_bootstrap(concentrations, n_boot)
  fits <- lattice_estimate(parts, spec, bootstrap, weighting, pooled = pooled)
  river_fits <- fits[names(bootstrap$river_rows)]
  slopes <- do.call(rbind, lapply(river_fits, `[[`, "slope"))
  rownames(slopes) <- names(river_fits)
  se <- do.call(rbind, lapply(river_fits, `[[`, "se"))
  pool <- if (partial_pool) lattice_partial_pool(slopes, se^2)
  stopifnot(sum(concentrations$n_window) == sum(vapply(river_fits, `[[`, integer(1), "n")),
            isTRUE(all.equal(sum(concentrations$conc_L) * SAMPLE_VOLUME_L,
                             if (weighting == "weighted") {
                               sum(vapply(river_fits, `[[`, numeric(1), "weighted_n"))
                             } else sum(parts$aliquot_factor[in_limits(parts$length_um, spec$window)]))))
  list(spec = spec, fits = fits, raw = slopes, pool = pool, bootstrap = bootstrap,
       concentrations = concentrations)
}

lattice_slope_table <- function(fit, spec, nominal, river, shape, weighting, shrunk = NA_real_,
                                tau2 = NA_real_) {
  ci <- lattice_q(fit$slope[-1])
  shrink_ci <- lattice_q(shrunk[-1])
  tibble(estimator = spec$estimator, weighting, river, shape, slope = fit$slope[1],
         se = fit$se[1], low95 = ci[1], high95 = ci[2], bootstrap_se = sd(fit$slope[-1], na.rm = TRUE),
         shrunk_slope = shrunk[1], shrunk_low95 = shrink_ci[1], shrunk_high95 = shrink_ci[2], tau2,
         n = fit$n, weighted_n = fit$weighted_n, n_dates = fit$n_dates,
         n_boot = sum(is.finite(fit$slope[-1])), n_boot_shrunk = sum(is.finite(shrunk[-1])),
         requested_lo_um = nominal[1], requested_hi_um = nominal[2],
         fitted_lo_um = spec$window[1], fitted_hi_um = spec$window[2])
}

lattice_rescale <- function(study, slopes, method, targets = c(1, 10, 20, 50), overall_only = FALSE) {
  samples <- study$concentrations
  by_river <- split(samples$conc_L, samples$river, drop = TRUE)[rownames(slopes)]
  sampled <- study$bootstrap$sampled[rownames(slopes)]
  win <- study$spec$window
  row <- function(point, draw, share, share_draw, river, target) {
    mean_ci <- lattice_q(colMeans(draw, na.rm = TRUE))
    median_ci <- lattice_q(matrixStats::colMedians(draw, na.rm = TRUE))
    share_ci <- lattice_q(colSums(share_draw, na.rm = TRUE) / colSums(draw, na.rm = TRUE))
    tibble(method, estimator = study$spec$estimator, river, target_lo_um = target, target_hi_um = 5000,
           fitted_lo_um = win[1], fitted_hi_um = win[2], n_samples = length(point),
           n_boot = sum(colSums(!is.na(draw)) > 0),
           mean_L = mean(point), mean_low95_L = mean_ci[1], mean_high95_L = mean_ci[2],
           median_L = median(point), median_low95_L = median_ci[1], median_high95_L = median_ci[2],
           share_below_10 = sum(share) / sum(point), share_below_10_low95 = share_ci[1],
           share_below_10_high95 = share_ci[2])
  }
  bind_rows(lapply(targets, function(target) {
    cf <- lattice_cf(slopes, win, c(target, 5000))
    point <- Map(`*`, by_river, cf[, 1])
    draw <- Map(function(x, f) sweep(x, 2, f, "*"), sampled, asplit(cf[, -1, drop = FALSE], 1))
    if (target < 10) {
      small <- lattice_cf(slopes, win, c(target, 10))
      share <- Map(`*`, by_river, small[, 1])
      share_draw <- Map(function(x, f) sweep(x, 2, f, "*"), sampled,
                        asplit(small[, -1, drop = FALSE], 1))
    } else {
      share <- lapply(point, `*`, 0)
      share_draw <- lapply(draw, `*`, 0)
    }
    valid <- Reduce(`&`, lapply(draw, function(x) colSums(is.finite(x)) > 0))
    draw <- lapply(draw, function(x) x[, valid, drop = FALSE])
    share_draw <- lapply(share_draw, function(x) x[, valid, drop = FALSE])
    overall <- row(unlist(point), do.call(rbind, draw), unlist(share), do.call(rbind, share_draw),
                   PSD_POOLED, target)
    if (overall_only) return(overall)
    rivers <- Map(row, point, draw, share, share_draw, names(point), target)
    bind_rows(overall, bind_rows(rivers))
  }))
}

lattice_common_slope <- function(fit, template) {
  matrix(rep(fit$slope, each = nrow(template)), nrow(template), dimnames = dimnames(template))
}

lattice_depth <- function(parts, study) {
  fits <- setNames(lapply(PSD_DEPTHS, function(depth_name) {
    p <- filter(parts, depth == depth_name)
    lattice_estimate(p, study$spec, study$bootstrap, "weighted", by_river = FALSE)[[PSD_POOLED]]
  }), PSD_DEPTHS)
  rows <- bind_rows(Map(function(fit, depth) {
    ci <- lattice_q(fit$slope[-1])
    tibble(depth, slope = fit$slope[1], low95 = ci[1], high95 = ci[2],
           se = sd(fit$slope[-1], na.rm = TRUE), n = fit$n, n_dates = fit$n_dates,
           n_boot = sum(is.finite(fit$slope[-1])))
  }, fits, names(fits)))
  # Matched resampling preserves the covariance between depths sampled on the
  # same river-date. Center the bootstrap contrast for a two-sided null test.
  delta <- fits$surface$slope - fits$subsurface$slope
  draws <- delta[-1][is.finite(delta[-1])]
  ci <- lattice_q(draws)
  se <- sd(draws)
  p <- (1 + sum(abs(draws - delta[1]) >= abs(delta[1]))) / (length(draws) + 1)
  power <- function(z) pnorm(z - PSD_CI_Z) + pnorm(-z - PSD_CI_Z)
  mde <- se * uniroot(function(z) power(z) - 0.8, c(0, 10))$root
  bind_rows(rows, tibble(depth = "surface - subsurface", slope = delta[1],
                         low95 = ci[1], high95 = ci[2], se, p, mde_80 = mde,
                         n_boot = length(draws))) |>
    mutate(estimator = study$spec$estimator, weighting = "weighted",
           fitted_lo_um = study$spec$window[1], fitted_hi_um = study$spec$window[2], .before = depth)
}

lattice_group_log_prob <- function(a, spec) {
  if (spec$estimator == "continuous") {
    log_num <- outer(spec$log_mid, a)
  } else {
    lo <- head(spec$edges, -1)
    hi <- tail(spec$edges, -1)
    log_num <- log(matrix(lattice_integral(rep(lo, length(a)), rep(hi, length(a)),
                                          rep(a, each = length(lo))), nrow = length(lo)))
  }
  sweep(log_num, 2, log(lattice_integral(spec$window[1], spec$window[2], a)), "-")
}

lattice_heterogeneity <- function(parts, study, n_perm = 5000L) {
  spec <- study$spec
  strata <- study$bootstrap$river_rows
  win_parts <- filter(parts, in_limits(length_um, spec$window))
  naive_se <- vapply(names(strata), function(river_name) {
    w <- win_parts$aliquot_factor[win_parts$river == river_name]
    # Convert the weighted information to per-particle information, then
    # multiply by Kish n_eff = sum(w)^2 / sum(w^2).
    sqrt(sum(w^2) / (sum(w) * study$fits[[river_name]]$info))
  }, numeric(1))
  a <- study$raw[, 1]
  naive <- psd_cochran_q(a, naive_se, "Cochran Q, particle independence (Kish effective n)")
  date_se <- vapply(study$fits[names(strata)], function(fit) fit$se[1], numeric(1))
  date <- psd_cochran_q(a, date_se, "Cochran Q, date-cluster sandwich SE")
  tau_ci <- lattice_q(study$pool$tau2[-1])
  date <- mutate(date, tau2 = study$pool$tau2[1], tau2_low95 = tau_ci[1], tau2_high95 = tau_ci[2],
                 fraction_boot_zero_tau2 = mean(study$pool$tau2[-1] == 0, na.rm = TRUE),
                 random_effects_center = study$pool$center[1], n_boot = sum(is.finite(study$pool$tau2[-1])))

  # Assign intact river-date clusters to river slots, preserving the four date
  # counts. The common fit stays fixed. Refit all four separate slopes after
  # each assignment and calibrate their weighted likelihood gain by permutation.
  n_dates <- nrow(study$bootstrap$dates)
  set.seed(LATTICE_PERM_SEED)
  assigned <- cbind(seq_len(n_dates), replicate(n_perm, sample.int(n_dates)))
  offsets <- n_dates * (seq_len(ncol(assigned)) - 1L)
  totals <- lattice_date_counts(parts, spec, study$bootstrap, "weighted")
  pooled_log_prob <- drop(lattice_group_log_prob(study$fits[[PSD_POOLED]]$slope[1], spec))
  gains <- lapply(strata, function(rows) {
    select <- matrix(0, n_dates, ncol(assigned))
    select[sweep(assigned[rows, , drop = FALSE], 2, offsets, "+")] <- 1
    count <- totals$count %*% select
    slope <- lattice_fit(count, spec, drop(colSums(totals$n) %*% select))
    2 * colSums(count * (lattice_group_log_prob(slope, spec) - pooled_log_prob))
  })
  statistic <- Reduce(`+`, gains)
  stopifnot(all(is.finite(statistic)))
  n_ge <- sum(statistic[-1] >= statistic[1] - 1e-9)
  permutation <- tibble(method = "Whole river-date permutation", statistic = statistic[1],
                        statistic_name = "Twice the weighted log likelihood gain", n_permutations = n_perm,
                        n_permutations_ge_observed = n_ge, p = (1 + n_ge) / (n_perm + 1))
  bind_rows(mutate(bind_rows(naive, date), statistic = Q, statistic_name = "Cochran Q"), permutation) |>
    rename(I2_pct = I2) |>
    mutate(estimator = spec$estimator, weighting = "weighted", n_dates, .after = method)
}

lattice_leave_one_river <- function(study) {
  a <- study$pool$slopes
  cf <- lattice_cf(a, study$spec$window)
  rivers <- rownames(a)
  observed_sums <- vapply(rivers, function(river) {
    sum(study$concentrations$conc_L[study$concentrations$river == river])
  }, numeric(1)) * cf[, 1]
  resampled_sums <- do.call(rbind, lapply(rivers, function(river) {
    colSums(study$bootstrap$sampled[[river]], na.rm = TRUE) * cf[river, -1]
  }))
  shares <- sweep(resampled_sums, 2, colSums(resampled_sums), "/")
  baseline <- lattice_rescale(study, a, "Partially pooled weighted", targets = 1, overall_only = TRUE)
  bind_rows(lapply(seq_along(rivers), function(i) {
    keep <- rivers[-i]
    se <- do.call(rbind, lapply(study$fits[keep], `[[`, "se"))
    pooled <- lattice_partial_pool(study$raw[keep, , drop = FALSE], se^2)
    refit <- lattice_rescale(study, pooled$slopes, "Partially pooled weighted",
                            targets = 1, overall_only = TRUE)
    fixed <- lattice_rescale(study, a[keep, , drop = FALSE], "Original shrunk slopes",
                            targets = 1, overall_only = TRUE)
    share_ci <- lattice_q(shares[i, ])
    tibble(river_omitted = rivers[i], estimator = study$spec$estimator,
           fitted_lo_um = study$spec$window[1], fitted_hi_um = study$spec$window[2],
           target_lo_um = 1, target_hi_um = 5000, n_samples = refit$n_samples, n_boot = refit$n_boot,
           overall_mean_L = baseline$mean_L, mean_L = refit$mean_L, mean_low95_L = refit$mean_low95_L,
           mean_high95_L = refit$mean_high95_L, mean_change_pct = 100 * (refit$mean_L / baseline$mean_L - 1),
           refit_tau2 = pooled$tau2[1], mean_fixed_slopes_L = fixed$mean_L,
           mean_fixed_slopes_low95_L = fixed$mean_low95_L, mean_fixed_slopes_high95_L = fixed$mean_high95_L,
           share_of_overall_mean = observed_sums[i] / sum(observed_sums),
           share_low95 = share_ci[1], share_high95 = share_ci[2])
  }))
}

lattice_gof <- function(study) {
  spec <- study$spec
  strata <- study$bootstrap$river_rows
  date_weights <- study$bootstrap$weights
  # Use the fitted CDF at cell upper edges (at observed atoms for continuous).
  # Center the bootstrap residuals within river and project out the effect of
  # refitting the slope. This tests fit in the observed window only.
  group <- function(river) {
    pooled <- river == PSD_POOLED
    fit <- study$fits[[river]]
    a <- fit$slope[1]
    count <- fit$date_count
    edge <- if (spec$estimator == "continuous") spec$x else tail(spec$edges, -1)
    lo <- spec$window[1]
    probability <- lattice_integral(lo, edge, a) / lattice_integral(lo, spec$window[2], a)
    rate <- a + 1
    log_m <- lattice_log_moments((log(lo) + log(edge)) / 2, log(edge / lo) / 2, rate)$mean
    win_mean <- lattice_log_moments(mean(log(spec$window)), diff(log(spec$window)) / 2, rate)$mean
    derivative <- probability * drop(log_m - drop(win_mean))
    per_date <- matrixStats::colCumsums(count) - outer(probability, colSums(count))
    observed <- rowSums(per_date) / sum(count)
    projected <- per_date - outer(sum(count) * derivative / fit$info,
                                   drop(crossprod(fit$score, count)))
    rows <- if (pooled) split(seq_len(ncol(count)), rep(names(strata), lengths(strata))) else {
      setNames(list(seq_len(ncol(count))), river)
    }
    draws <- Map(function(i, w) projected[, i, drop = FALSE] %*% (w - 1),
                 rows, date_weights[names(rows)])
    simulated <- matrixStats::colMaxs(abs(Reduce(`+`, draws))) / sum(count)
    statistic <- max(abs(observed))
    worst <- which.max(abs(observed))
    tibble(river, estimator = spec$estimator, n_dates = fit$n_dates, n_boot = length(simulated),
           max_cdf_difference = statistic, size_at_max_um = edge[worst],
           signed_cdf_difference = observed[worst],
           p = (1 + sum(simulated >= statistic)) / (length(simulated) + 1))
  }
  bind_rows(lapply(names(study$fits), group))
}

lattice_stability <- function(parts, samples, support, window, estimator, n_boot) {
  limits <- psd_size_limits(parts)
  windows <- bind_rows(
    tibble(scenario = "Lower limit", window_lo = seq(100, 200, 5), window_hi = window[2]),
    transmute(limits, scenario = "Segur bin width", bin_um, window_lo, window_hi),
    tibble(scenario = "Upper limit", window_lo = window[1],
           window_hi = sort(unique(c(seq(400, 550, 10), window[2]))))
  )
  # Multiple nominal windows can snap to the same cells. Compute them once.
  evaluate <- function(method, fit_estimator, weighting, partial_pool) {
    snapped <- t(vapply(seq_len(nrow(windows)), function(i) {
      lattice_window(unlist(windows[i, c("window_lo", "window_hi")]), fit_estimator, support)
    }, numeric(2)))
    key <- paste(snapped[, 1], snapped[, 2])
    result <- lapply(which(!duplicated(key)), function(i) {
      nominal <- unlist(windows[i, c("window_lo", "window_hi")])
      fit <- lattice_study_window(parts, samples, support, nominal, fit_estimator, weighting,
                                  n_boot, pooled = FALSE, partial_pool = partial_pool)
      a <- if (partial_pool) fit$pool$slopes else fit$raw
      if (!partial_pool) {
        # Reproduce the original point estimates with the same optimizer.
        a[, 1] <- vapply(split(parts$length_um, parts$river)[rownames(a)], function(x) {
          tpl_mle(x, nominal[1], nominal[2])[["a_psd"]]
        }, numeric(1))
      }
      mutate(lattice_rescale(fit, a, method, targets = 1, overall_only = TRUE),
             n_particles = sum(fit$concentrations$n_window),
             mean_measured_L = mean(fit$concentrations$conc_L),
             median_measured_L = median(fit$concentrations$conc_L),
             min_river_slope = min(a[, 1]), max_river_slope = max(a[, 1]),
             n_boot_at_slope_bound = sum(colSums(fit$raw[, -1] <= -10 | fit$raw[, -1] >= 5,
                                                na.rm = TRUE) > 0),
             tau2 = if (partial_pool) fit$pool$tau2[1] else NA_real_)
    })
    bind_cols(windows, bind_rows(result)[match(key, unique(key)), ]) |>
      mutate(weighting, .after = estimator)
  }
  bind_rows(evaluate("Partially pooled weighted", estimator, "weighted", TRUE),
            evaluate("Legacy river-specific unweighted", "continuous", "unweighted", FALSE))
}

lattice_sensitivity <- function(parts, samples, support, window, estimator, baseline, n_boot) {
  post <- filter(parts, !pre_ds)
  restricted <- lattice_study_window(post, samples, support, window, estimator, n_boot = n_boot)
  removed <- function(river, in_window) {
    keep <- parts$pre_ds & (river == PSD_POOLED | parts$river == river)
    if (in_window) keep <- keep & in_limits(parts$length_um, baseline$spec$window)
    sum(keep)
  }
  compare <- function(fit, name) {
    a <- fit$pool$slopes
    rescaling <- lattice_rescale(fit, a, "Partially pooled weighted", targets = 1) |>
      select(-estimator, -n_boot)
    slopes <- bind_rows(lapply(names(fit$fits), function(river) {
      shrunk <- if (river == PSD_POOLED) NA_real_ else a[river, ]
      lattice_slope_table(fit$fits[[river]], fit$spec, window, river, "all", "weighted",
                          shrunk, fit$pool$tau2[1])
    }))
    left_join(slopes, rescaling, by = c("river", "fitted_lo_um", "fitted_hi_um")) |>
      mutate(scenario = name, .before = estimator)
  }
  full <- compare(baseline, "All scans")
  post <- compare(restricted, "Exclude pre-density-separation particles")
  bind_rows(full, post) |>
    mutate(n_removed_all_sizes = if_else(scenario == "All scans", 0L, vapply(river, removed, integer(1), FALSE)),
           n_removed_in_window = if_else(scenario == "All scans", 0L, vapply(river, removed, integer(1), TRUE)),
           mean_change_pct = 100 * (mean_L / full$mean_L[match(river, full$river)] - 1),
           median_change_pct = 100 * (median_L / full$median_L[match(river, full$river)] - 1))
}

# Fig. 6: one panel per river, coloured by shape. Lines are the interval-likelihood
# fits to that river and shape; points are log-spaced bins built from whole
# measurement intervals so that no bin splits a possible length.
lattice_display_edges <- function(window, support, range = c(50, 2000), n = 22) {
  edges <- support$atom[support$atom >= range[1] & support$atom <= range[2]]
  anchors <- sort(unique(c(edges[1], window, tail(edges, 1))))
  step <- diff(log(range(edges))) / n
  inner <- Map(function(lo, hi) {
    k <- max(1L, round(log(hi / lo) / step))
    x <- exp(seq(log(lo), log(hi), length.out = k + 1L))[-c(1L, k + 1L)]
    vapply(x, function(e) edges[which.min(abs(log(edges / e)))], numeric(1))
  }, head(anchors, -1), tail(anchors, -1))
  sort(unique(c(anchors, unlist(inner))))
}

lattice_fig6_data <- function(parts, samples, support, window, n_boot = LATTICE_BOOT) {
  shapes <- names(MS_SHAPE_LEVELS)
  # Every shape uses the date draws of the full data set, so a date without fibers stays in.
  boot <- lattice_study_window(parts, samples, support, window, "atom_interval", n_boot = n_boot,
                               pooled = FALSE, partial_pool = FALSE)$bootstrap
  studies <- setNames(lapply(shapes, function(kind) {
    lo <- if (kind == "fiber") max(window[1], FIBER_FLOOR_UM) else window[1]
    p <- if (kind == "all") parts else filter(parts, shape == kind)
    spec <- lattice_spec("atom_interval", c(lo, window[2]), support, sort(unique(p$length_um)))
    list(spec = spec, fits = lattice_estimate(p, spec, boot, "weighted", pooled = FALSE))
  }), shapes)
  bind_rows(lapply(shapes, function(kind) bind_rows(lapply(RIVERS, function(r) {
    study <- studies[[kind]]
    fit <- study$fits[[r]]
    win <- study$spec$window
    p <- filter(parts, river == r, kind == "all" | shape == kind)
    edges <- lattice_display_edges(win, support)
    cell <- findInterval(p$length_um, edges)
    cell[cell == 0 | cell == length(edges)] <- NA_integer_
    count <- drop(lattice_counts(cell, rep(1L, nrow(p)), p$aliquot_factor, length(edges) - 1L, 1))
    lo <- head(edges, -1)
    hi <- tail(edges, -1)
    a <- fit$slope[1]
    draws <- fit$slope[-1][is.finite(fit$slope[-1])]
    points <- tibble(series = "bin", length_um = sqrt(lo * hi), bin_lo_um = lo, bin_hi_um = hi,
                     weighted_n = count, density = count / (hi - lo), in_window = lo >= win[1] & hi <= win[2]) |>
      filter(count > 0)
    curve <- function(x, a) fit$weighted_n * x^a / lattice_integral(win[1], win[2], a)
    x <- exp(seq(log(win[1]), log(win[2]), length.out = 60))
    band <- matrixStats::rowQuantiles(vapply(draws, function(s) curve(x, s), numeric(length(x))), probs = c(.025, .975))
    outside <- list(c(min(points$bin_lo_um), win[1]), c(win[2], max(points$bin_hi_um)))
    dashed <- lapply(Filter(function(z) z[1] < z[2], outside), function(z) {
      x <- exp(seq(log(z[1]), log(z[2]), length.out = 30))
      tibble(series = "extension", length_um = x, density = curve(x, a), segment = z[1])
    })
    ci <- lattice_q(draws)
    bind_rows(points, tibble(series = "fit", length_um = x, density = curve(x, a), low = band[, 1], high = band[, 2]), dashed) |>
      mutate(river = r, shape = kind, slope = a, low95 = ci[1], high95 = ci[2], n_window = fit$n,
             fitted_lo_um = win[1], fitted_hi_um = win[2])
  }))))
}

lattice_fig6 <- function(data, base_size = 9) {
  d <- mutate(data, river = factor(river, RIVERS), shape = factor(MS_SHAPE_LEVELS[shape], MS_SHAPE_LEVELS))
  limits <- distinct(d, shape, fitted_lo_um, fitted_hi_um)
  main <- filter(limits, shape == "All shapes")
  fiber <- filter(limits, shape == "Fiber")
  floor <- 10^floor(log10(min(filter(d, series == "bin")$density)))
  d <- filter(d, series != "extension" | density >= floor)
  notes <- distinct(d, river, shape, slope, low95, high95) |>
    mutate(text = gsub("-", "\u2212", sprintf("%s: %.2f (%.2f to %.2f)", shape, slope, low95, high95)),
           row = as.integer(shape))
  ggplot(mapping = aes(length_um, density, color = shape)) +
    geom_vline(xintercept = c(main$fitted_lo_um, main$fitted_hi_um), linetype = "dotted", color = "grey40", linewidth = 0.4) +
    geom_vline(xintercept = fiber$fitted_lo_um, linetype = "dotted", color = MS_SHAPE_COLS[["Fiber"]], linewidth = 0.4) +
    geom_ribbon(data = filter(d, series == "fit"), aes(ymin = low, ymax = high, fill = shape), color = NA, alpha = 0.16) +
    geom_point(data = filter(d, series == "bin", !in_window), size = 1.1, alpha = 0.3) +
    geom_point(data = filter(d, series == "bin", in_window), size = 1.4, alpha = 0.65) +
    geom_line(data = filter(d, series == "extension"), aes(group = interaction(shape, segment)), linetype = "22", linewidth = 0.4) +
    geom_line(data = filter(d, series == "fit"), linewidth = 0.8) +
    geom_label(data = notes, aes(x = Inf, y = Inf, label = text, vjust = row * 1.45), hjust = 1.02, size = base_size / 3.3,
              fill = "white", border.color = NA, label.padding = grid::unit(1, "pt"),
              show.legend = FALSE) +
    facet_wrap(~river, nrow = 2) +
    scale_x_log10("Particle length (\u00b5m)", breaks = c(50, 100, 200, 400, 800, 1600)) +
    scale_y_log10(expression("Particles per \u00b5m of length, d" * italic(N) * "/d" * italic(L)),
                  breaks = 10^(-4:3), labels = scales::label_number(drop0trailing = TRUE, big.mark = ","),
                  expand = expansion(mult = c(0.03, 0.24))) +
    scale_color_manual(NULL, values = MS_SHAPE_COLS) +
    scale_fill_manual(NULL, values = MS_SHAPE_COLS, guide = "none") +
    guides(color = guide_legend(override.aes = list(linewidth = 1.1, size = 1.6, alpha = 1))) +
    ms_theme(base_size)
}

lattice_size_limit_figure <- function(parts, study, support, nominal) {
  estimator <- study$spec$estimator
  floors <- sort(unique(c(nominal[1], seq(50, max(nominal[1], FIBER_FLOOR_UM), by = SEGUR_BIN_UM))))
  specs <- lapply(floors, function(lo) {
    lattice_spec(estimator, c(lo, nominal[2]), support, sort(unique(parts$length_um)))
  })
  fitted_lo <- vapply(specs, function(spec) spec$window[1], numeric(1))
  fit_rows <- which(!duplicated(fitted_lo))
  fits <- bind_rows(lapply(specs[fit_rows], function(spec) {
    fit <- lattice_estimate(parts, spec, study$bootstrap, "weighted", by_river = FALSE)[[PSD_POOLED]]
    ci <- lattice_q(fit$slope[-1])
    tibble(fitted_lo_um = spec$window[1], fitted_hi_um = spec$window[2], estimator,
           slope = fit$slope[1], se = fit$se[1], low95 = ci[1], high95 = ci[2],
           n_window = fit$n, weighted_n_window = fit$weighted_n,
           n_boot = sum(is.finite(fit$slope[-1])))
  }))
  slopes <- tibble(floor_um = floors, fitted_lo_um = fitted_lo, used = floors == nominal[1]) |>
    left_join(fits, by = "fitted_lo_um")

  # Match the original figure's log-spaced display bins, but combine whole
  # likelihood cells and preserve both fitted boundaries exactly.
  window <- study$spec$window
  display <- lattice_window(c(50, 2000), estimator, support)
  anchors <- c(display[1], window, display[2])
  step <- diff(log(display)) / 23
  cell_edges <- switch(estimator, atom_interval = support$atom, pixel_interval = support$pixel)
  breaks <- Map(function(lo, hi) {
    n <- max(1L, round(log(hi / lo) / step))
    x <- exp(seq(log(lo), log(hi), length.out = n + 1L))[-c(1L, n + 1L)]
    if (estimator == "continuous") return(x)
    vapply(x, function(edge) cell_edges[which.min(abs(log(cell_edges / edge)))], numeric(1))
  }, head(anchors, -1), tail(anchors, -1))
  edges <- sort(unique(c(anchors, unlist(breaks))))
  cell <- findInterval(parts$length_um, edges)
  cell[cell == 0 | cell == length(edges)] <- NA_integer_
  observed <- drop(lattice_counts(cell, rep(1L, nrow(parts)), parts$aliquot_factor, length(edges) - 1L, 1L))
  fit <- study$fits[[PSD_POOLED]]
  expected <- fit$weighted_n * lattice_integral(head(edges, -1), tail(edges, -1), fit$slope[1]) /
    lattice_integral(window[1], window[2], fit$slope[1])
  ratios <- tibble(bin_lo_um = head(edges, -1), bin_hi_um = tail(edges, -1), observed, expected,
                   ratio = observed / expected, fitted_lo_um = window[1], fitted_hi_um = window[2],
                   estimator)
  inside <- ratios$bin_lo_um >= window[1] & ratios$bin_hi_um <= window[2]
  stopifnot(isTRUE(all.equal(sum(observed[inside]), fit$weighted_n)),
            isTRUE(all.equal(sum(expected[inside]), fit$weighted_n)))

  slope_plot <- lod_plot(slopes, ratios, nominal)[[1]] +
    labs(x = "Requested lower limit (\u00b5m)")
  ratio_plot <- lod_plot(slopes, ratios, window)[[2]] +
    labs(y = "Weighted observed / expected count")
  plot <- patchwork::wrap_plots(slope_plot, ratio_plot) +
    patchwork::plot_annotation(tag_levels = "a",
                               caption = "Slope intervals resample sampling dates within rivers.")
  psd_save_figure(plot, bind_rows(a = slopes, b = ratios, .id = "panel"),
                  river_figure_path("si", "FigS_size_limit_lattice.png"), 9, 4.2)
}

lattice_figures <- function(parts, slopes, support, stability, study, nominal) {
  if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
    old_ctype <- Sys.getlocale("LC_CTYPE")
    on.exit(Sys.setlocale("LC_CTYPE", old_ctype))
    Sys.setlocale("LC_CTYPE", ".UTF-8")
  }
  data <- lattice_fig6_data(parts, read_river_samples(), support, unname(nominal))
  main <- lattice_fig6(data)
  psd_save_figure(main, data, river_figure_path("main", "Fig6_length_psd_lattice.png"), 6.5, 5.6)

  floor <- filter(stability, scenario == "Lower limit")
  estimator_labels <- c("Partially pooled weighted" = "Interval likelihood, partially pooled slopes",
                        "Legacy river-specific unweighted" = "Continuous likelihood, separate slopes")
  plot <- ggplot(floor, aes(window_lo, mean_L, color = method)) +
    geom_ribbon(data = filter(floor, method == "Partially pooled weighted"),
                aes(x = window_lo, ymin = mean_low95_L, ymax = mean_high95_L),
                inherit.aes = FALSE, alpha = 0.20, fill = "#0072B2") +
    geom_line(aes(linetype = method), linewidth = 0.7) +
    geom_point(size = 1.45) +
    scale_color_manual(NULL, labels = estimator_labels, values = c("Partially pooled weighted" = "#0072B2",
                                       "Legacy river-specific unweighted" = "grey32")) +
    scale_linetype_manual(NULL, labels = estimator_labels, values = c("Partially pooled weighted" = "solid",
                                          "Legacy river-specific unweighted" = "dashed")) +
    scale_x_continuous("Requested lower limit (\u00b5m)", breaks = seq(100, 200, 10)) +
    scale_y_log10("Mean extrapolated concentration\n1\u20135000 \u00b5m (particles/L)",
                  breaks = 10^(2:9), labels = scales::label_log()) +
    labs(caption = "Shading shows the 95% date-bootstrap interval for the partially pooled fit.") +
    ms_theme(10) +
    theme(plot.caption = element_text(size = 8))
  psd_save_figure(plot, floor, river_figure_path("si", "FigS_limit_stability.png"), 6.5, 3.5)

  cluster_label <- "95% date-cluster bootstrap CI"
  ours <- slopes |>
    filter(river == PSD_POOLED) |>
    transmute(source = "This study", row = unname(MS_SHAPE_LEVELS[shape]), a_psd = slope,
              lo = low95, hi = high95, interval = cluster_label, estimator,
              fitted_lo_um, fitted_hi_um)
  literature <- readr::read_csv("data_input/literature_slopes.csv", show_col_types = FALSE)
  comparison <- bind_rows(ours, literature)
  interval_styles <- setNames(c("solid", "solid", "dashed"),
                              c(cluster_label, "95% CI (\u00b11.96 SE)", "\u00b11 SD (as reported)"))
  literature_plot <- suppressMessages(plot_slope_literature(comparison) +
                                        scale_linetype_manual(NULL, values = interval_styles))
  psd_save_figure(literature_plot, comparison, river_figure_path("si", "FigS_literature_lattice.png"), 8, 4.5)
  lattice_size_limit_figure(parts, study, support, nominal)
}

psd_lattice <- function(out = river_output_path("revision1"), n_boot = LATTICE_BOOT) {
  river_check_output(out)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  samples <- read_river_samples()
  parts <- read_river_particles(samples)
  measurement <- lattice_measurement(parts$length_um)
  support <- lattice_support(measurement$length_um)
  simulation <- lattice_simulation(parts, samples, support, file.path(out, "psd_simulation.csv"))
  estimator <- unique(simulation$estimator[simulation$selected])
  stopifnot(length(estimator) == 1L)
  message("Selected estimator from the simulation: ", estimator)

  win <- river_analysis_limits(parts)
  main <- lattice_study_window(parts, samples, support, win, estimator, n_boot = n_boot)
  a <- main$pool$slopes
  table <- bind_rows(lapply(names(main$fits), function(river) {
    shrink <- if (river == PSD_POOLED) NA_real_ else a[river, ]
    lattice_slope_table(main$fits[[river]], main$spec, win, river, "all", "weighted", shrink,
                        if (river == PSD_POOLED) NA_real_ else main$pool$tau2[1])
  }))
  shape_windows <- psd_length_windows(win)
  shape_slopes <- bind_rows(lapply(c("fragment", "fiber"), function(shape_name) {
    p <- filter(parts, shape == shape_name)
    nominal <- shape_windows[[shape_name]]
    spec <- lattice_spec(estimator, nominal, support, sort(unique(p$length_um)))
    fit <- lattice_estimate(p, spec, main$bootstrap, "weighted", by_river = FALSE)[[PSD_POOLED]]
    lattice_slope_table(fit, spec, nominal, PSD_POOLED, shape_name, "weighted")
  }))
  unweighted <- lattice_estimate(parts, main$spec, main$bootstrap, "unweighted",
                                 by_river = FALSE)[[PSD_POOLED]]
  slopes <- bind_rows(table, shape_slopes,
                      lattice_slope_table(unweighted, main$spec, win, PSD_POOLED, "all", "unweighted"))
  depth <- lattice_depth(parts, main)
  heterogeneity <- lattice_heterogeneity(parts, main)
  leave_one_river <- lattice_leave_one_river(main)
  rescaled <- bind_rows(lattice_rescale(main, a, "Partially pooled weighted"),
                        lattice_rescale(main, main$raw, "River-specific weighted"),
                        lattice_rescale(main, lattice_common_slope(main$fits[[PSD_POOLED]], a), "Pooled weighted"),
                        lattice_rescale(main, lattice_common_slope(unweighted, a), "Pooled unweighted"))
  rescaled <- mutate(rescaled, slope_weighting = if_else(method == "Pooled unweighted", "unweighted", "weighted"),
                     concentration_weighting = "aliquot factor", .after = estimator)
  stability <- lattice_stability(parts, samples, support, win, estimator, n_boot)
  sensitivity <- lattice_sensitivity(parts, samples, support, win, estimator, main, n_boot)
  tables <- list(measurement = measurement, slopes = slopes, heterogeneity = heterogeneity,
                 depth = depth, leave_one_river = leave_one_river, gof = lattice_gof(main),
                 rescaled = rescaled, stability = stability, sensitivity = sensitivity)
  for (name in names(tables)) readr::write_csv(tables[[name]], file.path(out, paste0("psd_", name, ".csv")))
  lattice_figures(parts, filter(slopes, weighting == "weighted"), support, stability, main, win)
  invisible(tables)
}

if (sys.nframe() == 0L) {
  elapsed <- system.time(psd_lattice())[["elapsed"]]
  cat(sprintf("Lattice PSD analysis completed in %.2f seconds.\n", elapsed))
}

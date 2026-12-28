# Run from the repository root: Rscript R/size_detection_limit.R

lod_floors <- c(50, 62.5, 75, 87.5, 100, 112.5, 125, 150, 175, 200)
lod_upper <- 500

# Use evenly spaced log edges targeting half-octaves, then snap interior edges
# to the 25 um grid. Keep the actual floor even if it is off-grid.
lod_bin_edges <- function(floor) {
  n_bins <- ceiling(2 * log2(lod_upper / floor))
  edges <- exp(seq(log(floor), log(lod_upper), length.out = n_bins + 1L))
  edges <- unique(25 * round(edges[-c(1L, length(edges))] / 25))
  c(floor, edges[edges > floor & edges < lod_upper], lod_upper)
}

lod_bins <- lapply(lod_floors, lod_bin_edges)

lod_integral <- function(lo, hi, a) {
  if (!is.finite(a)) return(rep(NA_real_, length(hi)))
  if (a == -1) return(log(hi / lo))
  lo^(a + 1) * expm1((a + 1) * log(hi / lo)) / (a + 1)
}

# x is sorted. left.open counts observations strictly below each edge.
lod_counts <- function(x, edges) diff(findInterval(edges, x, left.open = TRUE))

lod_expected <- function(edges, floor, a, n) {
  n * lod_integral(head(edges, -1), tail(edges, -1), a) /
    lod_integral(floor, lod_upper, a)
}

lod_fit_ratios <- function(x, i, a, n) {
  edges <- lod_bins[[i]]
  expected <- lod_expected(edges, lod_floors[i], a, n)
  tested <- which(expected >= 50)
  lod_counts(x, edges)[tested] / expected[tested]
}

lod_screen <- function(x, diagnostics = TRUE) {
  x <- sort(x[is.finite(x) & x >= lod_floors[1] & x < lod_upper])
  fits <- vapply(lod_floors, function(f) tpl_mle(x, f, lod_upper), numeric(3))
  a <- fits["a_psd", ]
  se <- fits["se", ]
  n <- fits["n", ]
  delta <- outer(a, a, function(a_f, a_h) a_h - a_f)
  compare <- upper.tri(delta) & rep(n >= 200, each = length(n))
  stable <- is.finite(a) & rowSums(compare & abs(delta) > 0.25) == 0

  if (!diagnostics) {
    for (i in which(stable)) {
      ratio <- lod_fit_ratios(x, i, a[i], n[i])
      if (all(ratio >= 0.8 & ratio <= 1.25)) return(i)
    }
    return(NA_integer_)
  }
  fit_stats <- vapply(seq_along(lod_floors), function(i) {
    ratio <- lod_fit_ratios(x, i, a[i], n[i])
    c(bins_tested = length(ratio), bins_failed = sum(ratio < 0.8 | ratio > 1.25),
      ratio_min = if (length(ratio)) min(ratio) else NA_real_,
      ratio_max = if (length(ratio)) max(ratio) else NA_real_)
  }, numeric(4))
  fit_pass <- is.finite(a) & fit_stats["bins_failed", ] == 0
  list(x = x, a = a, se = se, n = n, delta = delta, compare = compare,
       stable = stable, fit_stats = fit_stats, fit_pass = fit_pass,
       selected = which(stable & fit_pass)[1L])
}

lod_candidates <- function(screen) {
  s <- screen
  variance <- outer(s$se^2, s$se^2, function(var_f, var_h) var_h - var_f)
  valid_z <- which(s$compare & is.finite(variance) & variance > 0)
  z <- matrix(NA_real_, nrow = length(s$a), ncol = length(s$a))
  z[valid_z] <- s$delta[valid_z] / sqrt(variance[valid_z])
  max_delta <- vapply(seq_along(s$a), function(i) {
    delta <- s$delta[i, s$compare[i, ]]
    if (length(delta)) max(abs(delta)) else NA_real_
  }, numeric(1))
  min_p <- apply(z, 1L, function(row) {
    if (all(is.na(row))) return(NA_real_)
    2 * stats::pnorm(-max(abs(row), na.rm = TRUE))
  })
  undefined_z <- rowSums(s$compare & is.na(z))
  strict_pass <- min_p >= 0.05
  strict_pass[undefined_z > 0 & (is.na(strict_pass) | strict_pass)] <- NA

  below_observed <- c(NA_integer_, lod_counts(s$x, lod_floors))
  below_expected <- c(NA_real_, vapply(seq_along(lod_floors)[-1], function(i) {
    lod_expected(lod_floors[c(i - 1L, i)], lod_floors[i], s$a[i], s$n[i])
  }, numeric(1)))
  below_ratio <- below_observed / below_expected
  # Exact one-sided 95% upper confidence bound, conditional on fitted expectation.
  upper95 <- stats::qgamma(0.95, shape = below_observed + 1) / below_expected

  colnames(z) <- paste0("nested_z_vs_", lod_floors)
  data.frame(floor_um = lod_floors, n_window = s$n, a = s$a, se = s$se,
             a_low95 = s$a - 1.96 * s$se, a_high95 = s$a + 1.96 * s$se,
             higher_tested = rowSums(s$compare), max_abs_delta_a = max_delta,
             stability_pass = s$stable, nested_min_p = min_p,
             nested_undefined = undefined_z, nested_pass = strict_pass,
             t(s$fit_stats), fit_pass = s$fit_pass, acceptable = s$stable & s$fit_pass,
             below_lo_um = c(NA_real_, head(lod_floors, -1)),
             below_observed = below_observed, below_expected = below_expected,
             below_ratio = below_ratio, below_ratio_upper95 = upper95,
             deficit_pass = below_ratio < 0.8 & upper95 < 1,
             z[, -1, drop = FALSE], check.names = FALSE)
}

# Clauset et al. (2009), equation 3.9, with a continuous upper-truncated CDF.
# Use each distinct observed positive length and the estimator's 10-particle
# minimum. Check both sides of each ECDF jump, retaining tied lengths.
lod_ks <- function(x) {
  x <- sort(x[is.finite(x) & x > 0 & x < lod_upper])
  lengths <- rle(x)
  last <- cumsum(lengths$lengths)
  first <- last - lengths$lengths + 1L
  eligible <- which(length(x) - first + 1L >= 10)
  if (!length(eligible)) return(c(ks_xmin_um = NA, ks_d = NA, ks_n = NA))
  distance <- vapply(eligible, function(i) {
    xmin <- lengths$values[i]
    fit <- tpl_mle(x[first[i]:length(x)], xmin, lod_upper)
    tail_index <- i:length(last)
    cdf <- lod_integral(xmin, lengths$values[tail_index], fit[["a_psd"]]) /
      lod_integral(xmin, lod_upper, fit[["a_psd"]])
    n <- fit[["n"]]
    left <- (first[tail_index] - first[i]) / n
    right <- (last[tail_index] - first[i] + 1L) / n
    max(c(cdf - left, right - cdf))
  }, numeric(1))
  best <- which.min(distance)
  i <- eligible[best]
  c(ks_xmin_um = lengths$values[i], ks_d = distance[best], ks_n = length(x) - first[i] + 1L)
}

lod_bootstrap <- function(samples, draws) {
  chosen <- apply(draws, 2L, function(draw) {
    lod_screen(unlist(samples[draw], use.names = FALSE), diagnostics = FALSE)
  })
  count <- tabulate(ifelse(is.na(chosen), length(lod_floors) + 1L, chosen),
                    nbins = length(lod_floors) + 1L)
  data.frame(selection = c(as.character(lod_floors), "none"),
             replicates = count, frequency = count / ncol(draws))
}

lod_intervals <- function(screen, edges, fit_floor) {
  i <- match(fit_floor, lod_floors)
  # The sorted vector in screen already excludes all lengths outside [50, 500).
  observed <- lod_counts(screen$x, edges)
  expected <- lod_expected(edges, fit_floor, screen$a[i], screen$n[i])
  width <- diff(edges)
  data.frame(fit_floor_um = fit_floor, lo_um = head(edges, -1), hi_um = tail(edges, -1),
             observed = observed, expected = expected, ratio = observed / expected,
             observed_dndL = observed / width, expected_dndL = expected / width)
}

lod_fix_id <- function(x) {
  dplyr::recode(x, "CR020250611S" = "CR020250611SS", "SRR20240205SS_2" = "SRR20240205SS")
}

lod_read_particles <- function() {
  samples <- readRDS("data_input/Part_dets_summ_final.rds") |>
    dplyr::mutate(id = lod_fix_id(Client_ID_MSSupdate)) |>
    dplyr::filter(sample_type == "river water", sample_or_blank == "sample",
                  material_simple == "plastic", !stringr::str_detect(id, "Blank")) |>
    dplyr::distinct(id)

  parts <- readRDS("data_input/Part_dets_comb.rds") |>
    dplyr::filter(!material_class %in% c("mineral", "organic matter"))
  parts <- parts[spectra_qc_pass(parts), ]
  assert_spectra_qc(parts)
  parts <- parts |>
    dplyr::mutate(id = lod_fix_id(sub("_[0-9]+$", "", Client_ID_MSSupdate))) |>
    dplyr::filter(sample_type == "river water", id %in% samples$id) |>
    dplyr::mutate(
      river = factor(sample_location, levels = c("San Lorenzo", "Pajaro", "Salinas", "Carmel")),
      shape = dplyr::if_else(aspect_ratio >= 3, "fiber", "fragment"),
      length_um = max_length_um,
      depth = dplyr::if_else(sample_depth_general == "depth", "subsurface", sample_depth_general),
      # Some strings are tagged UTF-8 but contain the raw Latin-1 byte B5.
      size_class = sub("(?:\xc2)?\xb5m$", "um", size_class, perl = TRUE, useBytes = TRUE)
    )
  stopifnot(nrow(parts) == 7148L, length(unique(parts$id)) == 56L)
  parts
}

lod_plot <- function(slopes, ratios) {
  theme <- ggplot2::theme_bw(base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
  slope_plot <- ggplot2::ggplot(slopes, ggplot2::aes(floor_um, a)) +
    ggplot2::geom_line(colour = "grey45") +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = a_low95, ymax = a_high95), width = 3) +
    ggplot2::geom_point(ggplot2::aes(colour = acceptable), size = 2) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "#0072B2", `FALSE` = "grey35"), guide = "none") +
    ggplot2::labs(x = "Candidate floor (\u00b5m)", y = "Differential slope, a") + theme

  ratio_plot <- ggplot2::ggplot(ratios, ggplot2::aes(y = ratio, colour = reference)) +
    ggplot2::geom_hline(yintercept = c(0.8, 1.25), linetype = "dotted", colour = "grey50") +
    ggplot2::geom_hline(yintercept = 1, colour = "grey50") +
    ggplot2::geom_segment(ggplot2::aes(x = lo_um, xend = hi_um, yend = ratio), linewidth = 0.8) +
    ggplot2::geom_point(ggplot2::aes(x = sqrt(lo_um * hi_um)), size = 1.6) +
    ggplot2::scale_x_log10(breaks = c(50, 75, 100, 150, 200, 300, 500)) +
    ggplot2::scale_colour_manual(values = c("#0072B2", "#D55E00")) +
    ggplot2::labs(x = "Particle length (\u00b5m)", y = "Observed / expected dN/dL", colour = NULL) +
    theme + ggplot2::theme(legend.position = "bottom")

  patchwork::wrap_plots(slope_plot, ratio_plot) + patchwork::plot_annotation(tag_levels = "a")
}

lod_group_result <- function(task) {
  x <- unlist(task$samples, use.names = FALSE)
  screen <- lod_screen(x)
  candidates <- lod_candidates(screen)
  chosen <- candidates[screen$selected, ]
  ks <- lod_ks(x)
  selection <- data.frame(
    n_particles = length(x), n_samples = length(task$samples),
    selection = if (is.na(chosen$floor_um)) "none" else as.character(chosen$floor_um),
    selected_floor_um = chosen$floor_um, below_lo_um = chosen$below_lo_um,
    below_observed = chosen$below_observed, below_expected = chosen$below_expected,
    below_ratio = chosen$below_ratio, below_ratio_upper95 = chosen$below_ratio_upper95,
    detection_limit = chosen$deficit_pass, ks_xmin_um = ks[["ks_xmin_um"]],
    ks_d = ks[["ks_d"]], ks_n = ks[["ks_n"]]
  )
  bootstrap <- lod_bootstrap(task$samples, task$draws)
  label <- data.frame(stratum = task$stratum, group = task$group)
  list(screen = screen, candidates = cbind(label[rep(1L, nrow(candidates)), ], candidates),
       selection = cbind(label, selection),
       bootstrap = cbind(label[rep(1L, nrow(bootstrap)), ], bootstrap))
}

lod_main <- function() {
  parts <- lod_read_particles()
  strata <- c("river", "shape", "depth", "size_class")
  groups <- c(list(pooled = list("All rivers" = parts)),
              setNames(lapply(strata, function(s) {
                group <- parts[[s]]
                if (!is.factor(group)) group <- factor(group, levels = sort(unique(group), method = "radix"))
                split(parts, group, drop = TRUE)
              }), strata))
  set.seed(1)
  tasks <- lapply(names(groups), function(stratum) {
    lapply(names(groups[[stratum]]), function(group) {
      d <- groups[[stratum]][[group]]
      id <- factor(d$id, levels = sort(unique(d$id), method = "radix"))
      samples <- split(d$length_um, id, drop = TRUE)
      n <- length(samples)
      draws <- matrix(sample.int(n, n * 500L, replace = TRUE), ncol = 500L)
      list(stratum = stratum, group = group, samples = samples, draws = draws)
    })
  })
  tasks <- unlist(tasks, recursive = FALSE)
  # Workers only evaluate prepared draws. The seed and outputs are independent
  # of the number of workers and the order in which groups finish.
  workers <- min(6L, parallel::detectCores(), na.rm = TRUE)
  if (workers > 1L) {
    cluster <- parallel::makePSOCKcluster(workers)
    on.exit(parallel::stopCluster(cluster), add = TRUE)
    parallel::clusterCall(cluster, sys.source, "R/size_detection_limit.R", envir = .GlobalEnv)
    largest_first <- order(vapply(tasks, function(task) sum(lengths(task$samples)), integer(1)),
                           decreasing = TRUE)
    results <- parallel::parLapplyLB(cluster, tasks[largest_first], lod_group_result)[order(largest_first)]
  } else {
    results <- lapply(tasks, lod_group_result)
  }
  pooled <- results[[1L]]
  floor <- pooled$selection$selected_floor_um
  completeness_edges <- lod_floors[lod_floors <= 100]
  completeness <- rbind(
    data.frame(reference = "100 um fit", lod_intervals(pooled$screen, completeness_edges, 100)),
    data.frame(reference = "Selected-floor fit", lod_intervals(pooled$screen, completeness_edges, floor))
  )
  length_counts <- rle(sort(parts$length_um[parts$length_um >= 50 & parts$length_um <= 200]))

  out_data <- "data_output/manuscript"
  out_fig <- "figures/manuscript/si"
  dir.create(out_data, showWarnings = FALSE, recursive = TRUE)
  dir.create(out_fig, showWarnings = FALSE, recursive = TRUE)
  for (name in c("candidates", "selection", "bootstrap")) {
    table <- do.call(rbind, lapply(results, `[[`, name))
    readr::write_csv(table, file.path(out_data, paste0("lod_", name, ".csv")))
  }
  readr::write_csv(completeness, file.path(out_data, "lod_completeness.csv"))
  readr::write_csv(data.frame(length_um = length_counts$values, n = length_counts$lengths),
                   file.path(out_data, "lod_length_counts.csv"))

  slopes <- pooled$candidates[, c("floor_um", "a", "a_low95", "a_high95", "acceptable")]
  plot_floor <- if (is.na(floor)) 100 else floor
  edges <- c(lod_floors[lod_floors < plot_floor], lod_bin_edges(plot_floor))
  plot_fits <- unique(c(100, plot_floor))
  ratios <- do.call(rbind, lapply(plot_fits, function(f) {
    data.frame(reference = paste(f, "\u00b5m fit"), lod_intervals(pooled$screen, edges, f))
  }))
  figure_data <- dplyr::bind_rows(data.frame(panel = "a", slopes), data.frame(panel = "b", ratios))
  readr::write_csv(figure_data, file.path(out_fig, "FigS_size_limit_data.csv"))
  ggplot2::ggsave(file.path(out_fig, "FigS_size_limit.png"), lod_plot(slopes, ratios),
                  width = 9, height = 4.2, dpi = 300, bg = "white")
}

# testthat sources from tests/testthat, while Rscript runs from the project root.
source(if (file.exists("R/mp_risk_utils.R")) "R/mp_risk_utils.R" else "../../R/mp_risk_utils.R",
       local = TRUE)
if (sys.nframe() == 0L) lod_main()

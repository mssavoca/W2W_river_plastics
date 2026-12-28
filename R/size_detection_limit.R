# Run from the repository root with Rscript R/size_detection_limit.R.
# The lower-floor screen below is an exploratory diagnostic. The manuscript
# figure uses the pooled size_limits() window and its differential MLE.

# Use evenly spaced log edges targeting half-octaves, then snap interior edges
# to the 25 um grid. Keep the actual floor even if it is off-grid.
lod_bin_edges <- function(floor, upper) {
  n_bins <- ceiling(2 * log2(upper / floor))
  edges <- exp(seq(log(floor), log(upper), length.out = n_bins + 1L))
  edges <- unique(25 * round(edges[-c(1L, length(edges))] / 25))
  c(floor, edges[edges > floor & edges < upper], upper)
}

lod_integral <- function(lo, hi, a) {
  if (!is.finite(a)) return(rep(NA_real_, length(hi)))
  if (a == -1) return(log(hi / lo))
  lo^(a + 1) * expm1((a + 1) * log(hi / lo)) / (a + 1)
}

# x is sorted. left.open counts observations strictly below each edge.
lod_counts <- function(x, edges) diff(findInterval(edges, x, left.open = TRUE))

lod_expected <- function(edges, window, a, n) {
  n * lod_integral(head(edges, -1), tail(edges, -1), a) /
    lod_integral(window[[1]], window[[2]], a)
}

lod_fit_ratios <- function(x, floor, upper, a, n) {
  edges <- lod_bin_edges(floor, upper)
  expected <- lod_expected(edges, c(floor, upper), a, n)
  tested <- which(expected >= 50)
  lod_counts(x, edges)[tested] / expected[tested]
}

lod_screen <- function(x, floors, upper) {
  x <- sort(x[is.finite(x) & x >= floors[1] & x < upper])
  fits <- vapply(floors, function(f) tpl_mle(x, f, upper), numeric(3))
  a <- fits["a_psd", ]
  se <- fits["se", ]
  n <- fits["n", ]
  delta <- outer(a, a, function(a_f, a_h) a_h - a_f)
  compare <- upper.tri(delta) & rep(n >= 200, each = length(n))
  stable <- is.finite(a) & rowSums(compare & abs(delta) > 0.25) == 0

  fit_stats <- vapply(seq_along(floors), function(i) {
    ratio <- lod_fit_ratios(x, floors[i], upper, a[i], n[i])
    c(bins_tested = length(ratio), bins_failed = sum(ratio < 0.8 | ratio > 1.25),
      ratio_min = if (length(ratio)) min(ratio) else NA_real_,
      ratio_max = if (length(ratio)) max(ratio) else NA_real_)
  }, numeric(4))
  fit_pass <- is.finite(a) & fit_stats["bins_failed", ] == 0
  list(x = x, floors = floors, upper = upper, a = a, se = se, n = n, delta = delta, compare = compare,
       stable = stable, fit_stats = fit_stats, fit_pass = fit_pass,
       selected = which(stable & fit_pass)[1L])
}

lod_candidates <- function(screen) {
  s <- screen
  floors <- s$floors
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

  below_observed <- c(NA_integer_, lod_counts(s$x, floors))
  below_expected <- c(NA_real_, vapply(seq_along(floors)[-1], function(i) {
    lod_expected(floors[c(i - 1L, i)], c(floors[i], s$upper), s$a[i], s$n[i])
  }, numeric(1)))
  below_ratio <- below_observed / below_expected
  # Exact one-sided 95% upper confidence bound, conditional on fitted expectation.
  upper95 <- stats::qgamma(0.95, shape = below_observed + 1) / below_expected

  colnames(z) <- paste0("nested_z_vs_", floors)
  data.frame(floor_um = floors, n_window = s$n, a = s$a, se = s$se,
             a_low95 = s$a - 1.96 * s$se, a_high95 = s$a + 1.96 * s$se,
             higher_tested = rowSums(s$compare), max_abs_delta_a = max_delta,
             stability_pass = s$stable, nested_min_p = min_p,
             nested_undefined = undefined_z, nested_pass = strict_pass,
             t(s$fit_stats), fit_pass = s$fit_pass, acceptable = s$stable & s$fit_pass,
             below_lo_um = c(NA_real_, head(floors, -1)),
             below_observed = below_observed, below_expected = below_expected,
             below_ratio = below_ratio, below_ratio_upper95 = upper95,
             deficit_pass = below_ratio < 0.8 & upper95 < 1,
             z[, -1, drop = FALSE], check.names = FALSE)
}


lod_figure_data <- function(length_um, lim) {
  lo <- lim[["lo"]]
  hi <- lim[["hi"]]
  floors <- sort(unique(c(lo, seq(50, max(lo, FIBER_FLOOR_UM), by = SEGUR_BIN_UM))))
  floors <- floors[floors < hi]
  z <- qnorm(0.975)
  fits <- t(vapply(floors, function(floor) tpl_mle(length_um, floor, hi), numeric(3)))
  slopes <- data.frame(floor_um = floors, window_hi_um = hi, slope = fits[, "a_psd"],
                       se = fits[, "se"], n_window = fits[, "n"], used = floors == lo)
  slopes <- transform(slopes, low95 = slope - z * se, high95 = slope + z * se)

  headline <- slopes[slopes$used, ]
  # Space bins within each region so the exact limits are edges and
  # no narrow remainder bins are created next to the limits.
  anchors <- sort(unique(c(50, lo, hi, 2000)))
  step <- log(2000 / 50) / 23
  interiors <- Map(function(a, b) {
    n <- max(1, round(log(b / a) / step))
    exp(seq(log(a), log(b), length.out = n + 1))[-c(1, n + 1)]
  }, head(anchors, -1), tail(anchors, -1))
  edges <- sort(c(anchors, unlist(interiors)))
  observed <- lod_counts(sort(length_um[is.finite(length_um)]), edges)
  expected <- lod_expected(edges, lim, headline$slope, headline$n_window)
  ratios <- data.frame(bin_lo_um = head(edges, -1), bin_hi_um = tail(edges, -1),
                       observed, expected, ratio = observed / expected,
                       window_lo_um = lo, window_hi_um = hi)
  list(slopes = slopes, ratios = ratios)
}

lod_plot <- function(slopes, ratios, lim) {
  theme <- ggplot2::theme_bw(base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
  slope_plot <- ggplot2::ggplot(slopes, ggplot2::aes(floor_um, slope)) +
    ggplot2::geom_vline(xintercept = lim[["lo"]], linetype = "dotted", colour = "#0072B2") +
    ggplot2::geom_line(colour = "grey45") +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = low95, ymax = high95), width = 2, colour = "grey45") +
    ggplot2::geom_point(ggplot2::aes(colour = used), size = 1.6) +
    ggplot2::scale_colour_manual(values = c("TRUE" = "#0072B2", "FALSE" = "grey35"), guide = "none") +
    ggplot2::scale_x_continuous(breaks = sort(unique(c(pretty(slopes$floor_um, n = 3), lim[["lo"]])))) +
    ggplot2::labs(x = "Candidate lower limit (\u00b5m)", y = "Differential slope, a") + theme

  ratio_plot <- ggplot2::ggplot(ratios, ggplot2::aes(y = ratio)) +
    ggplot2::geom_hline(yintercept = 1, colour = "grey50") +
    ggplot2::geom_vline(xintercept = unname(lim), linetype = "dotted", colour = "grey35") +
    ggplot2::geom_segment(ggplot2::aes(x = bin_lo_um, xend = bin_hi_um, yend = ratio),
                          linewidth = 0.75, colour = "#0072B2") +
    ggplot2::geom_point(ggplot2::aes(x = sqrt(bin_lo_um * bin_hi_um)), size = 1.4, colour = "#0072B2") +
    ggplot2::scale_x_log10(breaks = sort(unique(c(50, unname(lim), 1000, 2000))),
                          labels = scales::label_comma()) +
    ggplot2::labs(x = "Particle length (\u00b5m)", y = "Observed / expected particles") + theme
  patchwork::wrap_plots(slope_plot, ratio_plot) + patchwork::plot_annotation(tag_levels = "a")
}

write_size_limit_figure <- function(length_um, lim, out_fig = "figures/manuscript/si") {
  d <- lod_figure_data(length_um, lim)
  dir.create(out_fig, showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(dplyr::bind_rows(a = d$slopes, b = d$ratios, .id = "panel"),
                   file.path(out_fig, "FigS_size_limit_data.csv"))
  ggplot2::ggsave(file.path(out_fig, "FigS_size_limit.png"), lod_plot(d$slopes, d$ratios, lim),
                  width = 9, height = 4.2, dpi = 300, bg = "white")
}

if (sys.nframe() == 0L) {
  source("R/river_data.R", local = TRUE)
  parts <- read_river_particles()
  write_size_limit_figure(parts$length_um, size_limits(parts))
}

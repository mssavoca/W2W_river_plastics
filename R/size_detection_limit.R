# Run from the repository root with Rscript R/size_detection_limit.R.
# Draws the size-limit figure: how the pooled slope changes with the lower limit,
# and how observed counts compare with the fitted power law outside the limits.
# The limits themselves come from size_limits() in R/river_data.R.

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

write_size_limit_figure <- function(length_um, lim, out_fig = river_figure_path("si")) {
  river_check_output(out_fig, "figures")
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
  write_size_limit_figure(parts$length_um, river_analysis_limits(parts))
}

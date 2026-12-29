# manuscript_figures.R
# Figures for the Savoca et al. manuscript and SI that are drawn from pipeline
# outputs. Each function is called by BOTH the analysis report
# (R/probabilistic_risk_characterization.qmd) and the manuscript provenance
# documents (docs/provenance/*.qmd), so the report and the manuscript can never
# show different versions of the same figure.
#
# Conventions (see AGENTS.md):
#   * Every slope shown is the DIFFERENTIAL slope a (dN/dL ∝ L^a). The
#     cumulative-convention value a + 1 is never plotted or reported.
#   * Uncertainty bars are 95% intervals (±1.96 SE) unless a source reports
#     only an SD, which is then labelled as such.
#
# Requires: dplyr, tidyr, tibble, ggplot2. tpl_mle() comes from R/mp_risk_utils.R.

MS_SHAPE_COLS <- c("All shapes" = "#009E73", "Fragment" = "#0072B2", "Fiber" = "#D55E00")
MS_SHAPE_LEVELS <- c(all = "All shapes", fragment = "Fragment", fiber = "Fiber")

ms_theme <- function(base_size = 10) {
  ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   strip.background = ggplot2::element_rect(fill = "grey92", colour = "grey60"),
                   strip.text = ggplot2::element_text(face = "bold"),
                   legend.position = "bottom",
                   plot.title.position = "plot")
}

.fmt_a <- function(a, se) sprintf("%s ± %.2f", sub("^-", "−", sprintf("%.2f", a)), 1.96 * se)

#' Log-spaced bin edges that include both window limits exactly
#'
#' The step is chosen so that `window` spans a whole number of bins (about
#' `per_decade` per decade); the grid is then extended outward to `range_um`.
#' Each value in `snap` (other window limits) replaces the nearest grid edge, so
#' no bin straddles any fit-window limit.
ms_bin_edges <- function(window, range_um, per_decade = 10, snap = numeric(0)) {
  lw <- log10(window)
  k <- max(1, round(diff(lw) * per_decade))
  step <- diff(lw) / k
  lo <- lw[1] - step * ceiling((lw[1] - log10(range_um[1])) / step)
  hi <- lw[2] + step * ceiling((log10(range_um[2]) - lw[2]) / step)
  e <- 10^seq(lo, hi, by = step)
  for (x in setdiff(snap, window)) e[which.min(abs(log10(e) - log10(x)))] <- x
  sort(e)
}

#' Differential (bin-normalised) length PSD, fixed-window MLE fits by river and shape
#'
#' Main-text Figure 6. Points are particles per µm of length (dN/dL) in
#' log-spaced bins, summed over each river's samples; a power law is a straight
#' line on these axes with slope a. Bins inside the fit window are solid,
#' bins outside are faded. Solid lines are the doubly truncated MLE fits
#' (tpl_mle(), the headline estimator) scaled to the in-window particle count,
#' with 95% bands; dashed lines extend the same fit outside the window to show
#' where the data depart from it. Grey dotted verticals mark the all-shapes
#' window; a dotted vertical in the fiber colour marks a different fiber floor.
#'
#' @param particles QC-passed particle table with `length_um`, `shape`
#'   ("fragment"/"fiber") and `sample_location`.
#' @param windows Fit windows (µm): one c(lower, upper) for every shape, or a
#'   list(all, fragment, fiber) of per-shape windows (fibers use a higher floor;
#'   AGENTS.md).
#' @param include_curves Include the plotted differential curves in the result.
#' @param slope_draws Optional list by shape of matrices of bootstrap slopes (rows
#'   named by river); the bands are then pointwise 95% quantiles of the fitted curves,
#'   scaled to the observed count.
#' @return list(plot, fits, bins): the ggplot, the fit table and the binned data.
plot_length_psd_differential <- function(particles, windows = c(100, 500), per_decade = 10,
                                         base_size = 10, include_curves = FALSE, slope_ci = NULL,
                                         slope_draws = NULL) {
  if (!is.list(windows)) windows <- list(all = windows, fragment = windows, fiber = windows)
  win <- function(shape) windows[[shape]]
  rivers <- sort(unique(particles$sample_location))
  rng <- range(particles$length_um[particles$length_um > 0], na.rm = TRUE)
  edges <- ms_bin_edges(windows$all, rng, per_decade, snap = unlist(windows))
  subsets <- function() {
    out <- list()
    for (r in rivers) for (s in names(MS_SHAPE_LEVELS)) {
      d <- particles[particles$sample_location == r, ]
      if (s != "all") d <- d[d$shape == s, ]
      out[[length(out) + 1]] <- list(river = r, shape = s, x = d$length_um[is.finite(d$length_um)])
    }
    out
  }
  ss <- subsets()
  fits <- dplyr::bind_rows(lapply(ss, function(z) {
    m <- tpl_mle(z$x, win(z$shape)[1], win(z$shape)[2])
    tibble::tibble(river = z$river, shape = z$shape, a_psd = m[["a_psd"]], se = m[["se"]], n_window = m[["n"]])
  }))
  # `slope_ci` (river, shape, a_low, a_high) replaces the particle-level +/-1.96 SE intervals.
  fits <- if (is.null(slope_ci)) {
    dplyr::mutate(fits, a_low = .data$a_psd - 1.96 * .data$se, a_high = .data$a_psd + 1.96 * .data$se)
  } else {
    dplyr::left_join(fits, dplyr::mutate(slope_ci, river = as.character(.data$river)), by = c("river", "shape"))
  }
  bins <- dplyr::bind_rows(lapply(ss, function(z) {
    cnt <- graphics::hist(z$x[z$x >= min(edges) & z$x < max(edges)], breaks = edges, plot = FALSE, right = FALSE)$counts
    tibble::tibble(river = z$river, shape = z$shape, L_lo = utils::head(edges, -1), L_hi = utils::tail(edges, -1),
                   n = cnt) |>
      dplyr::mutate(L_mid = sqrt(.data$L_lo * .data$L_hi), dNdL = .data$n / (.data$L_hi - .data$L_lo),
                    in_window = .data$L_lo >= win(z$shape)[1] - 1e-9 & .data$L_hi <= win(z$shape)[2] + 1e-9)
  })) |> dplyr::filter(.data$n > 0)
  # Truncated power law scaled to the in-window count: dN/dL = n_w (1 - α) L^-α / (hi^(1-α) - lo^(1-α)).
  dens <- function(L, al, n_w, w) n_w * (1 - al) * L^(-al) / (w[2]^(1 - al) - w[1]^(1 - al))
  lines <- dplyr::bind_rows(lapply(seq_len(nrow(fits)), function(i) {
    f <- fits[i, ]
    # Extend the fit only across the size range where this subset has data.
    b <- bins[bins$river == f$river & bins$shape == f$shape, ]
    L <- 10^seq(log10(min(b$L_lo)), log10(max(b$L_hi)), length.out = 200)
    al <- -f$a_psd; w <- win(f$shape)
    if (is.null(slope_draws)) {
      b1 <- dens(L, -f$a_high, f$n_window, w); b2 <- dens(L, -f$a_low, f$n_window, w)
    } else {
      # Pointwise quantiles over bootstrap slopes: the density at a given length is not
      # monotonic in the slope, so the two slope limits do not bound the curve.
      a <- slope_draws[[f$shape]][f$river, ]
      a <- a[is.finite(a) & a != -1]
      q <- vapply(L, function(l) stats::quantile(dens(l, -a, f$n_window, w), c(0.025, 0.975), names = FALSE), numeric(2))
      b1 <- q[1, ]; b2 <- q[2, ]
    }
    tibble::tibble(river = f$river, shape = f$shape, L = L, fit = dens(L, al, f$n_window, w),
                   lo = pmin(b1, b2), hi = pmax(b1, b2),
                   in_window = L >= w[1] & L <= w[2])
  }))
  lab <- function(d) dplyr::mutate(d, shape = factor(MS_SHAPE_LEVELS[.data$shape], levels = MS_SHAPE_LEVELS),
                                   river = factor(.data$river, levels = rivers))
  bins <- lab(bins); lines <- lab(lines); fl <- lab(fits)
  ann <- fl |>
    dplyr::arrange(.data$river, .data$shape) |>
    dplyr::group_by(.data$river) |>
    dplyr::mutate(txt = if (is.null(slope_ci)) paste0(.data$shape, ": a = ", .fmt_a(.data$a_psd, .data$se)) else
                    gsub("-", "−", sprintf("%s: a = %.2f (%.2f to %.2f)", .data$shape, .data$a_psd, .data$a_low, .data$a_high)),
                  vj = dplyr::row_number()) |>
    dplyr::ungroup()
  ymax <- max(bins$dNdL)
  # Window-limit markers: the all-shapes limits in grey, any other shape's limits in that shape's colour.
  vl <- dplyr::bind_rows(
    tibble::tibble(x = windows$all, col = "grey30", lab = paste0(windows$all, " µm")),
    dplyr::bind_rows(lapply(c("fragment", "fiber"), function(sh) {
      x <- setdiff(windows[[sh]], windows$all)
      tibble::tibble(x = x, col = rep(MS_SHAPE_COLS[[MS_SHAPE_LEVELS[[sh]]]], length(x)),
                     lab = paste0(x, " µm (", tolower(MS_SHAPE_LEVELS[[sh]]), "s)"))
    })))
  vl$vj <- ifelse(vl$x == max(vl$x), 1.3, -0.4)
  p <- ggplot2::ggplot() +
    lapply(split(vl, vl$col), function(v) ggplot2::geom_vline(data = v, ggplot2::aes(xintercept = .data$x), colour = v$col[1],
                                                               linetype = "dotted", linewidth = 0.5)) +
    ggplot2::geom_ribbon(data = dplyr::filter(lines, .data$in_window),
                         ggplot2::aes(x = .data$L, ymin = .data$lo, ymax = .data$hi, fill = .data$shape), alpha = 0.18) +
    ggplot2::geom_line(data = lines, ggplot2::aes(x = .data$L, y = .data$fit, colour = .data$shape),
                       linetype = "dashed", linewidth = 0.3, alpha = 0.6) +
    ggplot2::geom_line(data = dplyr::filter(lines, .data$in_window),
                       ggplot2::aes(x = .data$L, y = .data$fit, colour = .data$shape), linewidth = 0.9) +
    ggplot2::geom_point(data = dplyr::filter(bins, !.data$in_window),
                        ggplot2::aes(x = .data$L_mid, y = .data$dNdL, colour = .data$shape), size = 1.2, alpha = 0.3) +
    ggplot2::geom_point(data = dplyr::filter(bins, .data$in_window),
                        ggplot2::aes(x = .data$L_mid, y = .data$dNdL, colour = .data$shape), size = 1.6) +
    ggplot2::geom_text(data = ann, ggplot2::aes(x = max(edges), y = ymax, label = .data$txt, colour = .data$shape),
                       hjust = 1, vjust = ann$vj * 1.5 - 0.5, size = base_size / 3.3, show.legend = FALSE) +
    lapply(split(vl, vl$col), function(v) ggplot2::geom_text(data = v, ggplot2::aes(x = .data$x, y = min(bins$dNdL), label = .data$lab, vjust = .data$vj),
                                                              angle = 90, hjust = 0, size = base_size / 3.6, colour = v$col[1])) +
    ggplot2::facet_wrap(~ river, nrow = 2) +
    ggplot2::scale_x_log10("Particle length, L (µm)", labels = scales::label_comma(),
                           breaks = c(30, 100, 300, 1000, 3000)) +
    ggplot2::scale_y_log10(expression("Particles per µm of length, d" * italic(N) * "/d" * italic(L)),
                           labels = scales::label_log()) +
    ggplot2::scale_colour_manual(NULL, values = MS_SHAPE_COLS) +
    ggplot2::scale_fill_manual(NULL, values = MS_SHAPE_COLS, guide = "none") +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(linetype = "solid", linewidth = 0.9, size = 1.6, alpha = 1))) +
    ms_theme(base_size)
  if (include_curves) return(list(plot = p, fits = fits, bins = bins, curves = lines))
  list(plot = p, fits = fits, bins = bins)
}

#' Fiber-slope window sensitivity (evidence for the 200 um fiber floor)
#'
#' Refits the fiber length slope by tpl_mle() over several windows. A stable
#' power law gives similar slopes; a slope that steepens as the lower limit
#' rises indicates fibers are undercounted near the lower limit. This table is
#' why fiber fits use 200-500 um (AGENTS.md).
fiber_window_sensitivity <- function(particles, windows = list(c(100, 500), c(150, 500), c(200, 500),
                                                                c(200, 1000), c(250, 2000), c(300, 3000))) {
  x <- particles$length_um[particles$shape == "fiber"]
  dplyr::bind_rows(lapply(windows, function(w) {
    m <- tpl_mle(x, w[1], w[2])
    tibble::tibble(window_um = sprintf("%g–%g", w[1], w[2]), a_psd = m[["a_psd"]], se = m[["se"]], n = m[["n"]])
  }))
}

#' Differential slope by size metric and river (SI figure)
#'
#' @param slopes Table with columns `group` (river), `metric`, `a_psd`, `se`.
plot_slopes_by_metric <- function(slopes, base_size = 11) {
  ggplot2::ggplot(slopes, ggplot2::aes(x = .data$group, y = .data$a_psd)) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$a_psd - 1.96 * .data$se, ymax = .data$a_psd + 1.96 * .data$se),
                           width = 0.2, linewidth = 0.6, colour = "#0072B2") +
    ggplot2::geom_point(size = 2.6, colour = "#0072B2") +
    ggplot2::facet_wrap(~ metric, nrow = 1, scales = "free_y") +
    ggplot2::labs(x = NULL, y = expression("Differential PSD slope, " * italic(a))) +
    ms_theme(base_size) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}

#' Particle-length slopes, this study vs. freshwater literature (SI figure)
#'
#' One labelled row per estimate, grouped into facets by source, so each
#' river is read from the axis rather than from point labels.
#'
#' @param lit Table with `source` (facet), `row` (axis label), `a_psd`
#'   (signed differential slope), `lo`, `hi` (interval) and `interval`
#'   (legend label of the interval type). Row order is taken from the table.
plot_slope_literature <- function(lit, base_size = 11) {
  lit <- dplyr::mutate(lit, row = factor(.data$row, levels = rev(unique(.data$row))),
                       source = factor(.data$source, levels = unique(.data$source)))
  ggplot2::ggplot(lit, ggplot2::aes(x = .data$a_psd, y = .data$row)) +
    ggplot2::geom_linerange(ggplot2::aes(xmin = .data$lo, xmax = .data$hi, linetype = .data$interval),
                            linewidth = 0.6, colour = "#0072B2", na.rm = TRUE) +
    ggplot2::geom_point(size = 2.4, colour = "#0072B2") +
    ggplot2::facet_grid(source ~ ., scales = "free_y", space = "free_y", switch = "y") +
    ggplot2::scale_linetype_manual(NULL, values = c("95% CI (±1.96 SE)" = "solid", "±1 SD (as reported)" = "dashed")) +
    ggplot2::labs(x = expression("Differential particle-length PSD slope, " * italic(a)), y = NULL) +
    ms_theme(base_size) +
    ggplot2::theme(strip.placement = "outside", strip.text.y.left = ggplot2::element_text(angle = 0, hjust = 1),
                   panel.grid.major.y = ggplot2::element_blank())
}

#' Build the river literature table for plot_slope_literature() from the
#' report's alpha_forest_df export (data_output/slope_literature_comparison_v1.csv)
slope_literature_rows <- function(forest) {
  f <- dplyr::filter(forest, .data$Matrix == "Freshwater")
  shape_lab <- c(all = "All rivers, all shapes", fragment = "All rivers, fragments", fiber = "All rivers, fibers")
  # Per-river rows appear twice in the report table (labelled by river and by shape "all-site"); keep the river-labelled set.
  ours_sites <- dplyr::filter(f, grepl("^This study", .data$Source), .data$Shape == "all-site", .data$point_label != "all-site") |>
    dplyr::arrange(.data$point_label) |>
    dplyr::mutate(row = .data$point_label)
  ours_pool <- dplyr::filter(f, grepl("^This study", .data$Source), .data$Shape %in% names(shape_lab)) |>
    dplyr::mutate(row = shape_lab[as.character(.data$Shape)]) |>
    dplyr::arrange(match(.data$Shape, names(shape_lab)))
  lit <- dplyr::filter(f, !grepl("^This study", .data$Source)) |>
    dplyr::mutate(row = dplyr::coalesce(.data$point_label, ifelse(grepl("^Kooi", .data$Source), "Freshwater default",
                                                                  sub(" — .*", "", .data$Source))))
  src <- function(s) dplyr::case_when(grepl("^This study", s) ~ "This study (µFTIR)",
                                      grepl("^Wang", s) ~ "Wang et al. 2026\n(µFTIR, Rhine/Meuse)",
                                      grepl("^Kooi", s) ~ "Kooi et al. 2021\n(freshwater default)",
                                      TRUE ~ sub(" — .*", "", s))
  dplyr::bind_rows(ours_sites, ours_pool, lit) |>
    dplyr::transmute(source = src(.data$Source), row = .data$row, a_psd = -.data$alpha_abs,
                     lo = a_psd - .data$ci_mult * .data$se, hi = a_psd + .data$ci_mult * .data$se,
                     interval = ifelse(.data$se_kind == "SE", "95% CI (±1.96 SE)", "±1 SD (as reported)"))
}


#' Observed buoyant share by depth, with particle-level binomial intervals.
plot_psd_buoyancy <- function(data) {
  ggplot2::ggplot(data, ggplot2::aes(.data$depth, .data$prop)) +
    ggplot2::geom_col(width = 0.6, fill = "#0072B2") +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$low95, ymax = .data$high95), width = 0.15) +
    ggplot2::geom_text(ggplot2::aes(y = 0.04, label = paste(.data$k, "/", .data$n)),
                       colour = "white") +
    ggplot2::scale_y_continuous(labels = scales::label_percent()) +
    ggplot2::labs(x = NULL, y = "Buoyant (PP + PE) share of particles") +
    ms_theme(11)
}

#' Differential particle-size distributions by metric, shape and river.
plot_psd_metric_fits <- function(data, rivers) {
  river_cols <- stats::setNames(c("#CC79A7", "#56B4E9", "#009E73", "#E69F00"), rivers)
  bins <- dplyr::filter(data, .data$series == "bins", .data$dN_dSize > 0)
  curves <- dplyr::filter(data, .data$series == "curve", .data$in_window)
  ggplot2::ggplot() +
    ggplot2::geom_point(data = bins, ggplot2::aes(.data$x, .data$dN_dSize,
                                                 colour = .data$river, alpha = .data$in_window), size = 0.8) +
    ggplot2::geom_line(data = curves, ggplot2::aes(.data$x, .data$dN_dSize, colour = .data$river),
                       linewidth = 0.7) +
    ggplot2::scale_alpha_manual(values = c("FALSE" = 0.2, "TRUE" = 0.85), guide = "none") +
    ggplot2::scale_colour_manual(NULL, values = river_cols) +
    ggplot2::scale_x_log10(labels = scales::label_log()) +
    ggplot2::scale_y_log10(labels = scales::label_log()) +
    ggplot2::facet_grid(shape ~ metric, scales = "free") +
    ggplot2::labs(x = "Particle size", y = "Particles per unit size, dN/d(size)") +
    ms_theme(11)
}

# Particle-size-distribution numbers and figures for the river manuscript
# (Savoca et al.). Run from the project root:  Rscript R/manuscript_psd.R
#
# Inputs: data_input/Part_dets_comb.rds (particle records) and
# data_input/Part_dets_summ_final.rds (per-sample summary).
# Outputs: data_output/manuscript/*.csv and figures/manuscript/*.png
#
# Same spectral QC (spectra_qc_pass), slope estimator (tpl_mle, 100-500 um) and
# volume definition as R/probabilistic_risk_characterization.qmd. Concentrations
# use the lab summary (extrapolated counts), not the particle rebuild.

suppressMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(stringr); library(purrr)
})
source("R/mp_risk_utils.R")

out_data <- "data_output/manuscript"
out_fig <- "figures/manuscript"
dir.create(out_data, showWarnings = FALSE, recursive = TRUE)
dir.create(out_fig, showWarnings = FALSE, recursive = TRUE)

win <- c(100, 500)
rivers <- c("San Lorenzo", "Pajaro", "Salinas", "Carmel")

# ── Data ─────────────────────────────────────────────────────────────────────
fix_id <- function(x) dplyr::recode(x, "CR020250611S" = "CR020250611SS", "SRR20240205SS_2" = "SRR20240205SS")

samples <- readRDS("data_input/Part_dets_summ_final.rds") |>
  mutate(id = fix_id(Client_ID_MSSupdate)) |>
  filter(sample_type == "river water", sample_or_blank == "sample",
         material_simple == "plastic", !str_detect(id, "Blank")) |>
  group_by(id, river = sample_location) |>
  summarise(conc = sum(extrap_conc_PPL), .groups = "drop")

parts <- readRDS("data_input/Part_dets_comb.rds") |>
  filter(!material_class %in% c("mineral", "organic matter"))
parts <- parts[spectra_qc_pass(parts), ]
assert_spectra_qc(parts)
parts <- parts |>
  mutate(id = fix_id(sub("_[0-9]+$", "", Client_ID_MSSupdate))) |>
  filter(sample_type == "river water", id %in% samples$id) |>
  mutate(
    river = factor(sample_location, levels = rivers),
    shape = if_else(aspect_ratio >= 3, "fiber", "fragment"),
    length_um = max_length_um, width_um = min_length_um,
    depth = if_else(sample_depth_general == "depth", "subsurface", as.character(sample_depth_general))
  )

# Volume (estimated), as in the risk report: thickness H = median(W/L) * width;
# fragments are ellipsoids, fibers cylinders.
r_med <- parts |> group_by(shape) |> summarise(r_med = median(1 / aspect_ratio), .groups = "drop")
parts <- parts |>
  left_join(r_med, by = "shape") |>
  mutate(volume_um3 = if_else(shape == "fragment",
                              pi / 6 * length_um * width_um^2 * r_med,
                              pi * (width_um / 2)^2 * length_um))

groups <- c(list("All rivers" = parts), split(parts, parts$river))
shapes <- c("all", "fragment", "fiber")
pick <- function(d, sh) if (sh == "all") d else d[d$shape == sh, ]

# ── Slopes: length, area, volume x river x shape ─────────────────────────────
area_win <- area_window_from_length(parts, win)
r_frag <- r_med$r_med[r_med$shape == "fragment"]
r_fib <- r_med$r_med[r_med$shape == "fiber"]
vol_win <- volume_lod_bounds(list(lower_lod_um = win[1], upper_lod_um = win[2]),
                             list(lower_lod_um = win[1], upper_lod_um = win[2]), r_frag, r_fib)
metrics <- list(
  length = list(col = "length_um", bin = 5, win = list(all = win, fragment = win, fiber = win)),
  area = list(col = "area_um2", bin = 500, win = area_win),
  volume = list(col = "volume_um3", bin = 2e4, win = vol_win)
)

fits <- list()
slopes <- map_dfr(names(metrics), function(m) map_dfr(names(groups), function(g) map_dfr(shapes, function(sh) {
  x <- pick(groups[[g]], sh)[[metrics[[m]]$col]]
  w <- metrics[[m]]$win[[sh]]
  f <- tryCatch(fit_cpsd_segur_r(x, bin_um = metrics[[m]]$bin), error = function(e) NULL)
  if (!is.null(f)) f <- as_headline_fit(f, x, w)
  fits[[paste(m, g, sh)]] <<- f
  mle <- unname(tpl_mle(x, w[1], w[2]))
  tibble(metric = m, river = g, shape = sh, n = length(x), n_window = mle[3],
         window_lo = w[1], window_hi = w[2], slope_mle = mle[1], se_mle = mle[2],
         slope_cpsd = f$cpsd$a_psd %||% f$a_psd, se_cpsd = f$cpsd$se_a_psd %||% f$se_a_psd,
         cpsd_lo = f$cpsd$lower_lod_um %||% f$lower_lod_um, cpsd_hi = f$cpsd$upper_lod_um %||% f$upper_lod_um)
})))
readr::write_csv(slopes, file.path(out_data, "slopes.csv"))

het <- map_dfr(c("slope_mle", "slope_cpsd"), function(v) {
  d <- filter(slopes, metric == "length", shape == "all", river != "All rivers")
  se <- if (v == "slope_mle") d$se_mle else d$se_cpsd
  w <- 1 / se^2
  Q <- sum(w * (d[[v]] - sum(w * d[[v]]) / sum(w))^2)
  df <- nrow(d) - 1
  tibble(estimator = v, Q = Q, df = df, p = pchisq(Q, df, lower.tail = FALSE), I2 = max(0, 100 * (Q - df) / Q))
})
readr::write_csv(het, file.path(out_data, "heterogeneity.csv"))

# ── Rescaling 100-500 um -> 1-5000 um ────────────────────────────────────────
# Each sample's summary concentration x the share of its particle records that
# fall in the fit window; samples without particle records are left out.
frac <- parts |> group_by(id) |>
  summarise(f_win = mean(length_um >= win[1] & length_um < win[2]), .groups = "drop")
s <- inner_join(samples, frac, by = "id") |> mutate(conc_win = conc * f_win)
cf <- function(a, lo = win[1]) correction_factor(a, lo, 500, 1, 5000, slope_convention = "differential")

row <- function(label, a, se, lo, C) tibble(
  estimate = label, slope = a, se = se, measured_lo_um = lo, conc_measured = C,
  CF = cf(a, lo), CF_low = cf(a + 1.96 * se, lo), CF_high = cf(a - 1.96 * se, lo),
  conc_1_5000 = C * cf(a, lo), low95 = C * cf(a + 1.96 * se, lo), high95 = C * cf(a - 1.96 * se, lo))

L <- filter(slopes, metric == "length", shape == "all")
pooled <- L[L$river == "All rivers", ]
C_win <- mean(s$conc_win)
rescaled <- bind_rows(
  row("Headline: pooled MLE, 100-500 um", pooled$slope_mle, pooled$se_mle, 100, C_win),
  map_dfr(rivers, function(r) row(paste("MLE,", r), L$slope_mle[L$river == r], L$se_mle[L$river == r], 100,
                                  mean(s$conc_win[s$river == r]))),
  row("Pooled MLE slope applied to 50-500 um", pooled$slope_mle, pooled$se_mle, 50, mean(s$conc)),
  row("Pooled C-PSD slope, 100-500 um", pooled$slope_cpsd, pooled$se_cpsd, 100, C_win),
  row("Pooled C-PSD slope applied to 50-500 um", pooled$slope_cpsd, pooled$se_cpsd, 50, mean(s$conc))
)

# Two-segment diagnostic on the pooled C-PSD window
f_cpsd <- fit_cpsd_segur_r(parts$length_um, bin_um = 5)
pw <- piecewise_cpsd_diagnostic(f_cpsd)
cf_pw <- correction_factor_piecewise(pw$slope_low - 1, pw$slope_high - 1, pw$break_um, 100, 500, 1, 5000)
rescaled <- bind_rows(rescaled, tibble(estimate = "Two-segment C-PSD, 100-500 um", measured_lo_um = 100,
                                       conc_measured = C_win, CF = cf_pw, conc_1_5000 = C_win * cf_pw))
readr::write_csv(rescaled, file.path(out_data, "rescaled_concentrations.csv"))
readr::write_csv(mutate(pw, single_cf = cf(f_cpsd$a_psd), piecewise_cf = cf_pw),
                 file.path(out_data, "two_segment.csv"))

# Headline interval that also resamples samples (concentration uncertainty)
set.seed(1)
boot <- replicate(10000, mean(sample(s$conc_win, replace = TRUE)) * cf(rnorm(1, pooled$slope_mle, pooled$se_mle)))
readr::write_csv(tibble(n_samples = nrow(s), mean_conc_50_500 = mean(s$conc), mean_in_window_fraction = mean(s$f_win),
                        mean_conc_window = C_win, boot_low95 = quantile(boot, .025), boot_high95 = quantile(boot, .975)),
                 file.path(out_data, "rescaling_inputs.csv"))

# ── Buoyancy by depth ────────────────────────────────────────────────────────
buoy <- parts |>
  mutate(buoyant = material_class %in% c("poly(propylene)", "poly(ethylene)")) |>
  group_by(depth) |>
  summarise(k = sum(buoyant), n = n(), .groups = "drop") |>
  mutate(prop = k / n)
p_one <- prop.test(c(buoy$k[buoy$depth == "surface"], buoy$k[buoy$depth == "subsurface"]),
                   c(buoy$n[buoy$depth == "surface"], buoy$n[buoy$depth == "subsurface"]),
                   alternative = "greater")$p.value
readr::write_csv(mutate(buoy, p_surface_greater = p_one), file.path(out_data, "buoyancy.csv"))

# ── Particle metrics table ───────────────────────────────────────────────────
fmt <- function(x) sprintf("%s (%s-%s)", format(signif(median(x), 3), big.mark = ",", scientific = FALSE, trim = TRUE),
                           format(signif(quantile(x, .25), 3), big.mark = ",", scientific = FALSE, trim = TRUE),
                           format(signif(quantile(x, .75), 3), big.mark = ",", scientific = FALSE, trim = TRUE))
metric_tbl <- map_dfr(names(groups), function(g) map_dfr(shapes, function(sh) {
  d <- pick(groups[[g]], sh)
  tibble(river = g, shape = sh, n = nrow(d), length_um = fmt(d$length_um), width_um = fmt(d$width_um),
         area_um2 = fmt(d$area_um2), volume_um3 = fmt(d$volume_um3))
}))
readr::write_csv(metric_tbl, file.path(out_data, "particle_metrics.csv"))

# ── Figures ──────────────────────────────────────────────────────────────────
shape_cols <- c(all = "#009E73", fragment = "#0072B2", fiber = "#D55E00")
shape_labs <- c(all = "All shapes", fragment = "Fragments", fiber = "Fibers")
river_cols <- setNames(c("#CC79A7", "#56B4E9", "#009E73", "#E69F00"), rivers)
theme_ms <- theme_bw(base_size = 11) + theme(panel.grid.minor = element_blank(), legend.position = "bottom")

ccdf <- function(x) { x <- sort(x); tibble(x = x, N = rev(seq_along(x))) }
curve_for <- function(f) {
  L <- exp(seq(log(f$lower_lod_um), log(f$upper_lod_um * 0.999), length.out = 80))
  fit_curve_logN(f, L) |> transmute(x = L_low, fit = 10^logN_fit, lo = 10^logN_lo, hi = 10^logN_hi)
}
psd_layers <- function(metric, groups_used, shapes_used) {
  pts <- map_dfr(groups_used, function(g) map_dfr(shapes_used, function(sh) {
    f <- fits[[paste(metric, g, sh)]]
    ccdf(pick(groups[[g]], sh)[[metrics[[metric]]$col]]) |>
      mutate(river = g, shape = sh, inwin = x >= f$lower_lod_um & x < f$upper_lod_um)
  }))
  lines <- map_dfr(groups_used, function(g) map_dfr(shapes_used, function(sh)
    curve_for(fits[[paste(metric, g, sh)]]) |> mutate(river = g, shape = sh)))
  list(pts = pts, lines = lines)
}
save_fig <- function(p, name, w, h) ggsave(file.path(out_fig, name), p, width = w, height = h, dpi = 300, bg = "white")

# Fig 6: length, by river and shape
d <- psd_layers("length", rivers, shapes)
d$pts$river <- factor(d$pts$river, rivers); d$lines$river <- factor(d$lines$river, rivers)
save_fig(
  ggplot() +
    geom_point(data = d$pts, aes(x, N, colour = shape, alpha = inwin), size = 0.7) +
    geom_line(data = d$lines, aes(x, fit, colour = shape), linewidth = 0.8) +
    scale_alpha_manual(values = c(`FALSE` = 0.12, `TRUE` = 0.8), guide = "none") +
    scale_colour_manual(NULL, values = shape_cols, labels = shape_labs) +
    geom_vline(xintercept = win, linetype = "dotted", colour = "grey50") +
    scale_x_log10() + scale_y_log10() + facet_wrap(~ river, nrow = 1) +
    labs(x = "Particle length (µm)", y = "Number of particles ≥ L") + theme_ms,
  "fig6_length_by_river_shape.png", 9, 4.2)

# SI: single-slope (MLE and C-PSD) vs two-segment, pooled length
all_pts <- ccdf(parts$length_um)
seg <- f_cpsd$data |> mutate(x = L_low, segment = if_else(x < pw$break_um, "fine", "coarse"))
seg_fit <- seg |> group_by(segment) |> mutate(fit = 10^fitted(lm(log10(N_ge) ~ log10(x)))) |> ungroup()
single <- tibble(x = seg$x, fit = 10^fitted(f_cpsd$fit))
mle_line <- curve_for(fits[["length All rivers all"]])
panels <- c("Single slope", "Two-segment (C-PSD)")
save_fig(
  ggplot() +
    geom_point(data = crossing(all_pts, panel = panels), aes(x, N), size = 0.6, alpha = 0.15, colour = "#0072B2") +
    geom_line(data = mutate(mle_line, panel = panels[1]), aes(x, fit, linetype = "Fixed-window MLE, 100-500 µm"), linewidth = 0.9) +
    geom_line(data = mutate(single, panel = panels[1]), aes(x, fit, linetype = "C-PSD"), linewidth = 0.9) +
    geom_line(data = mutate(seg_fit, panel = panels[2]), aes(x, fit, group = segment, linetype = "C-PSD"), linewidth = 0.9) +
    geom_vline(data = tibble(panel = panels[2], x = pw$break_um), aes(xintercept = x), colour = "grey40", linetype = "dotted") +
    scale_linetype_manual(NULL, values = c("Fixed-window MLE, 100-500 µm" = "solid", "C-PSD" = "dashed")) +
    scale_x_log10() + scale_y_log10() + facet_wrap(~ panel) +
    labs(x = "Particle length (µm)", y = "Number of particles ≥ L") + theme_ms,
  "figS_single_vs_two_segment.png", 8, 4.5)

# SI: buoyant fraction by depth
ci <- t(mapply(function(k, n) binom.test(k, n)$conf.int, buoy$k, buoy$n))
save_fig(
  ggplot(mutate(buoy, lo = ci[, 1], hi = ci[, 2], depth = factor(depth, c("surface", "subsurface"))),
         aes(depth, prop)) +
    geom_col(width = 0.6, fill = "grey55") + geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15) +
    geom_text(aes(y = 0.04, label = sprintf("%s / %s", format(k, big.mark = ",", trim = TRUE), format(n, big.mark = ",", trim = TRUE)))) +
    scale_y_continuous(labels = scales::percent, limits = c(0, 0.75)) +
    labs(x = NULL, y = "Buoyant (PP + PE) share of particles") + theme_ms,
  "figS_buoyant_by_depth.png", 4, 4)

# SI: fits by size metric and shape, coloured by river
dm <- map(names(metrics), function(m) { z <- psd_layers(m, rivers, shapes); lapply(z, mutate, metric = m) })
pts <- bind_rows(map(dm, "pts")); lines <- bind_rows(map(dm, "lines"))
mlab <- c(length = "Length (µm)", area = "Surface area (µm²)", volume = "Volume (µm³)")
lay <- function(z) mutate(z, metric = factor(mlab[metric], mlab), shape = factor(shape_labs[shape], shape_labs))
save_fig(
  ggplot() +
    geom_point(data = lay(pts), aes(x, N, colour = river, alpha = inwin), size = 0.4) +
    geom_line(data = lay(lines), aes(x, fit, colour = river), linewidth = 0.7) +
    scale_alpha_manual(values = c(`FALSE` = 0.08, `TRUE` = 0.7), guide = "none") +
    scale_colour_manual(NULL, values = river_cols) + scale_x_log10(labels = scales::label_log()) + scale_y_log10() +
    facet_grid(shape ~ metric, scales = "free_x") +
    labs(x = "Particle size", y = "Number of particles ≥ size") + theme_ms,
  "figS_metrics_fits.png", 8, 7)

# SI: slopes by metric and river (all shapes)
sm <- slopes |> filter(shape == "all") |>
  mutate(metric = factor(mlab[metric], mlab), river = factor(river, c("All rivers", rivers)))
save_fig(
  ggplot(sm, aes(river, slope_mle)) +
    geom_pointrange(aes(ymin = slope_mle - 1.96 * se_mle, ymax = slope_mle + 1.96 * se_mle)) +
    facet_wrap(~ metric, scales = "free_y") +
    labs(x = NULL, y = "Differential slope, a (fixed-window MLE)") + theme_ms +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)),
  "figS_metrics_slopes.png", 8, 3.8)

# SI: length slopes against published values (published values as taken in the risk report)
ours <- slopes |> filter(metric == "length", river == "All rivers" | shape == "all") |>
  transmute(source = "This study",
            label = case_when(river != "All rivers" ~ river, shape == "all" ~ "All rivers", TRUE ~ shape_labs[shape]),
            a = slope_mle, lo = slope_mle - 1.96 * se_mle, hi = slope_mle + 1.96 * se_mle)
lit <- tribble(
  ~source, ~label, ~a, ~lo, ~hi,
  "Wang et al. 2026 (Dutch rivers)", "Rhine, Lobith", -3.89, -4.25, -3.53,
  "Wang et al. 2026 (Dutch rivers)", "Meuse, Eijsden", -3.19, -3.77, -2.61,
  "Wang et al. 2026 (Dutch rivers)", "Combined", -3.65, -3.86, -3.44,
  "Kooi et al. 2021", "Freshwater default", -2.64, -2.66, -2.62,
  "Segur et al. 2026 (ocean and air, mean ± SD)", "Fragments", -2.66, -3.34, -1.98,
  "Segur et al. 2026 (ocean and air, mean ± SD)", "Fibers", -1.86, -2.22, -1.50
)
comp <- bind_rows(ours, lit) |> mutate(source = factor(source, unique(source)), row = paste(source, label))
comp$row <- factor(comp$row, rev(unique(comp$row)))
save_fig(
  ggplot(comp, aes(a, row)) +
    geom_pointrange(aes(xmin = lo, xmax = hi)) +
    scale_y_discrete(labels = setNames(comp$label, comp$row)) +
    facet_grid(source ~ ., scales = "free_y", space = "free_y", labeller = label_wrap_gen(22)) +
    labs(x = "Differential length-PSD slope, a", y = NULL) + theme_ms + theme(strip.text.y = element_text(angle = 0)),
  "figS_literature.png", 8, 5.5)

options(width = 220)
print(as.data.frame(slopes |> filter(metric == "length")), digits = 4)
print(as.data.frame(het), digits = 4)
print(as.data.frame(rescaled), digits = 4)
print(as.data.frame(buoy)); cat("p (surface > subsurface):", p_one, "\n")
print(as.data.frame(metric_tbl))
print(as.data.frame(slopes |> filter(shape == "all") |> select(metric, river, window_lo, window_hi, slope_mle, se_mle)), digits = 4)

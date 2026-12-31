# How far below the size limits can the measured concentration be extrapolated?
# 1. Reasonable analysis choices (lower limit, pooling, shapes) for this study.
# 2. Hindcasts: predict counts that other studies measured below about 100 um from
#    their own particles above that size, with the same likelihood.
# Run from the repository root with Rscript R/psd_extrapolation.R (about 30 s).
suppressPackageStartupMessages(source("R/psd_lattice.R", local = TRUE, encoding = "UTF-8"))
source("R/manuscript_figures.R", local = TRUE, encoding = "UTF-8")

EXTRAP_FLOORS <- seq(100, 200, 5)
EXTRAP_TARGETS <- c(1, 10, 20, 50)
EXTRAP_BOOT <- LATTICE_BOOT
EXTRAP_RIVM <- "data_input/external/rivm/MicroplasticsERA_water/rawdata"
EXTRAP_MPSIZE <- "assets/SI/SI 3 code and data/MPsizeBase_v15_05_2026.xlsx"
# Materials in the Mintenig files that are not synthetic polymers.
EXTRAP_NOT_PLASTIC <- c("cellulose.plant fibres", "animal furs.natural polyamides", "chitin", "quartz",
                        "coal", "charcoal", "Cellulose artfical modified", "Cellophane")

extrapolation_choices <- function(parts, samples, support, upper, n_boot = EXTRAP_BOOT) {
  one_slope <- function(study, method) {
    lattice_rescale(study, lattice_common_slope(study$fits[[PSD_POOLED]], study$raw), method,
                    EXTRAP_TARGETS, overall_only = TRUE)
  }
  # Fragments and fibers each get one slope; the two concentrations are added.
  # Matching date draws keep the covariance between the shapes.
  by_shape <- function(floor) {
    stopifnot(all(parts$shape %in% c("fragment", "fiber")))
    parts_by <- lapply(c("fragment", "fiber"), function(kind) {
      p <- filter(parts, shape == kind)
      lo <- if (kind == "fiber") max(floor, FIBER_FLOOR_UM) else floor
      spec <- lattice_spec("atom_interval", c(lo, upper), support, sort(unique(p$length_um)))
      # A sample without this shape has a concentration of zero and stays in.
      n <- p |> summarise(n_window = sum(in_limits(length_um, spec$window)), .by = id)
      conc <- samples |> left_join(n, by = "id") |>
        mutate(n_window = coalesce(n_window, 0L), conc_L = n_window * aliquot_factor / SAMPLE_VOLUME_L)
      boot <- psd_date_bootstrap(conc, n_boot)
      a <- lattice_estimate(p, spec, boot, "weighted", by_river = FALSE)[[PSD_POOLED]]$slope
      draw <- c(mean(conc$conc_L), colMeans(do.call(rbind, boot$sampled), na.rm = TRUE))
      list(L = vapply(EXTRAP_TARGETS, function(t) draw * lattice_cf(a, spec$window, c(t, 5000)), numeric(n_boot + 1L)),
           weights = boot$weights)
    })
    stopifnot(identical(parts_by[[1]]$weights, parts_by[[2]]$weights))
    parts_by <- lapply(parts_by, `[[`, "L")
    total <- parts_by[[1]] + parts_by[[2]]
    ci <- apply(total[-1, ], 2, lattice_q)
    tibble(method = "Separate slopes for fragments and fibers", target_lo_um = EXTRAP_TARGETS,
           mean_L = total[1, ], mean_low95_L = ci[1, ], mean_high95_L = ci[2, ],
           fragment_L = parts_by[[1]][1, ], fiber_L = parts_by[[2]][1, ])
  }
  bind_rows(lapply(EXTRAP_FLOORS, function(floor) {
    study <- lattice_study_window(parts, samples, support, c(floor, upper), "atom_interval", n_boot = n_boot)
    bind_rows(
      lattice_rescale(study, study$pool$slopes, "Partially pooled river slopes", EXTRAP_TARGETS, overall_only = TRUE),
      lattice_rescale(study, study$raw, "Separate river slopes", EXTRAP_TARGETS, overall_only = TRUE),
      one_slope(study, "One slope for all particles")) |>
      select(method, target_lo_um, mean_L, mean_low95_L, mean_high95_L) |>
      bind_rows(by_shape(floor)) |>
      mutate(lower_limit_um = floor, .before = 1)
  }))
}

extrapolation_summary <- function(choices, nominal_lo) {
  nearest <- EXTRAP_FLOORS[which.min(abs(EXTRAP_FLOORS - nominal_lo))]
  span <- function(d) summarise(d, min_L = min(mean_L), max_L = max(mean_L), fold = max_L / min_L,
                                at_limit_L = mean_L[lower_limit_um == nearest][1],
                                at_limit_low95_L = mean_low95_L[lower_limit_um == nearest][1],
                                at_limit_high95_L = mean_high95_L[lower_limit_um == nearest][1],
                                .by = c(method, target_lo_um))
  shared <- choices |> mutate(method = "All choices")
  bind_rows(span(choices), span(shared) |> mutate(across(starts_with("at_limit"), \(x) NA_real_))) |>
    arrange(target_lo_um, method)
}

# One particle per row with the concentration it represents (per L).
read_dutch_particles <- function() {
  a <- readxl::read_excel(file.path(EXTRAP_RIVM, "Mintenig_2020/Mintenig_2020_SurfaceWater.xlsx"))
  names(a) <- make.names(names(a))
  a <- a |>
    # The 300 um sieve fraction was measured by ATR-FTIR, so only uFTIR fractions stay.
    filter(water_type == "surface water, freshwater", !material %in% EXTRAP_NOT_PLASTIC, sieve_LL < 300) |>
    mutate(analyzed = coalesce(filter_area, 1) * if_else(subsample_perc > 1, subsample_perc / 100, subsample_perc)) |>
    transmute(study = "Mintenig et al. 2020", site = Filename, length_um = diameter,
              weight = 1 / (Sample_volume_m3 * 1000 * analyzed))
  b <- read.csv(file.path(EXTRAP_RIVM, "Mintenig_2025/MP_Dommel_WUR_2025.csv")) |>
    filter(sampletype == "sample", !polymer_name %in% EXTRAP_NOT_PLASTIC) |>
    transmute(study = "Mintenig et al. 2025", site = location, length_um = length, weight = 1 / sample_volume)
  stopifnot(all(is.finite(a$weight)), all(is.finite(b$weight)))
  bind_rows(a, b)
}

# Fit particles in [fit_lo, fit_hi] and predict the number in [t, fit_lo]. `ratio`
# scores only those held-out sizes; `ratio_total` also counts the fitted sizes and
# is the error of a concentration rescaled to start at t.
hindcast_one <- function(length_um, weight, fit, targets) {
  keep <- length_um >= fit[1] & length_um < fit[2]
  x <- length_um[keep]
  spec <- list(window = fit, estimator = "continuous", log_mid = log(x), half_span = rep(0, length(x)))
  # lattice_fit() expects counts, so rescale the weights to average one.
  a <- lattice_fit(matrix(weight[keep] / mean(weight[keep])), spec, length(x))
  inside <- sum(weight[keep])
  tibble(target_lo_um = targets, slope = a, n_fit = length(x),
         n_below = vapply(targets, function(t) sum(length_um >= t & length_um < fit[1]), numeric(1)),
         observed_L = vapply(targets, function(t) sum(weight[length_um >= t & length_um < fit[1]]), numeric(1)),
         predicted_L = inside * vapply(targets, function(t) lattice_cf(a, fit, c(t, fit[1])), numeric(1))) |>
    mutate(ratio = predicted_L / observed_L, ratio_total = (predicted_L + inside) / (observed_L + inside))
}

hindcast_dutch <- function(fit, targets = c(20, 30, 50, 75)) {
  d <- read_dutch_particles()
  # The mean concentration over samples, so that each sample counts once. A "site"
  # is one sampling record; some places were sampled more than once.
  sites <- d |> summarise(n = sum(length_um >= fit[1] & length_um < fit[2]), .by = c(study, site)) |> filter(n >= 30)
  one <- function(x, name) mutate(hindcast_one(x$length_um, x$weight, fit, targets), study = x$study[1], site = name, .before = 1)
  bind_rows(c(
    lapply(split(d, d$study), \(x) one(mutate(x, weight = weight / n_distinct(site)), "All samples")),
    lapply(split(semi_join(d, sites, by = c("study", "site")), ~ study + site, drop = TRUE), \(x) one(x, x$site[1])))) |>
    mutate(fit_lo_um = fit[1], fit_hi_um = fit[2])
}

# Published binned distributions (MPsizeBase, Segur et al. 2026). Predictions stop
# at the lower size limit that Segur et al. found for each distribution.
read_mpsizebase <- function() {
  d <- suppressMessages(readxl::read_excel(EXTRAP_MPSIZE, "Literature PSD data", col_names = FALSE, col_types = "text"))
  header <- unlist(d[3, ])
  d <- d[-(1:3), !is.na(header)]
  names(d) <- make.unique(header[!is.na(header)])
  d |>
    transmute(PSD_ID, study = sub(",.*", "", Study), sample_type = Sample_type, shape = MP_shape,
              lo = as.numeric(Low_size), hi = as.numeric(High_size), conc = as.numeric(Bin_concentration),
              limit = as.numeric(filtered_low_size)) |>
    filter(is.finite(lo), is.finite(hi), hi > lo, is.finite(conc)) |>
    arrange(PSD_ID, lo)
}

# Only distributions whose fit reaches 400 um are used, as ours reaches 480 um.
hindcast_literature <- function(fit_from = 100, fit_to = 1000, min_fit_hi = 400) {
  one <- function(d) {
    limit <- suppressWarnings(min(d$limit, na.rm = TRUE))
    use <- d$lo >= fit_from & d$hi <= fit_to
    below <- d$lo < min(d$lo[use], Inf) & d$lo >= limit
    if (sum(use & d$conc > 0) < 2 || !any(below) || max(d$hi[use]) < min_fit_hi) return(NULL)
    # No gaps between the bins that are used.
    b <- d[use | below, ]
    if (any(abs(head(b$hi, -1) - tail(b$lo, -1)) >= 0.02 * tail(b$lo, -1))) return(NULL)
    edges <- c(d$lo[use], max(d$hi[use]))
    spec <- list(window = range(edges), estimator = "bins", log_mid = (log(d$lo[use]) + log(d$hi[use])) / 2,
                 half_span = log(d$hi[use] / d$lo[use]) / 2)
    a <- lattice_fit(matrix(1000 * d$conc[use] / sum(d$conc[use])), spec, 1000)
    t <- d$lo[below]
    observed <- vapply(t, \(x) sum(d$conc[d$lo >= x & d$lo < edges[1]]), numeric(1))
    predicted <- sum(d$conc[use]) * vapply(t, \(x) lattice_cf(a, range(edges), c(x, edges[1])), numeric(1))
    tibble(PSD_ID = d$PSD_ID[1], study = d$study[1], sample_type = d$sample_type[1], shape = d$shape[1],
           slope = a, n_bins_fit = sum(use), fit_lo_um = edges[1], fit_hi_um = max(edges), target_lo_um = t,
           reported_floor_um = limit, observed, predicted, ratio = predicted / observed,
           ratio_total = (predicted + sum(d$conc[use])) / (observed + sum(d$conc[use])),
           profile = paste(signif(d$conc[use | below] / sum(d$conc[use]), 6), collapse = " "))
  }
  d <- read_mpsizebase()
  # Several samples of one study can carry the same relative distribution.
  bind_rows(lapply(split(d, d$PSD_ID), one)) |>
    distinct(study, shape, profile, target_lo_um, .keep_all = TRUE) |>
    select(-profile)
}

# Error by how far below the fitted range the prediction reaches (fit limit / new
# limit). Studies count equally: distributions are averaged (log scale) within one.
EXTRAP_REACH <- c("1.5 to 2.5" = 1.5, "2.5 to 6.5" = 2.5, "above 6.5" = 6.5)

hindcast_combine <- function(dutch, literature) {
  bind_rows(
    dutch |> filter(site == "All samples") |>
      transmute(study, distribution = study, shape = "All", slope, fit_lo_um, target_lo_um, ratio, ratio_total),
    literature |> transmute(study, distribution = PSD_ID, shape, slope, fit_lo_um, target_lo_um, ratio, ratio_total))
}

hindcast_summary <- function(all) {
  all |>
    mutate(reach = cut(fit_lo_um / target_lo_um, c(EXTRAP_REACH, Inf), labels = names(EXTRAP_REACH), right = FALSE)) |>
    filter(!is.na(reach)) |>
    slice_min(target_lo_um, n = 1, by = c(reach, distribution)) |>
    summarise(log_ratio = mean(log(ratio)), log_total = mean(log(ratio_total)), n_distributions = n(), lowest_um = min(target_lo_um),
              highest_um = max(target_lo_um), .by = c(reach, study)) |>
    summarise(n_studies = n(), n_distributions = sum(n_distributions), lowest_um = min(lowest_um),
              highest_um = max(highest_um), median_ratio = exp(median(log_ratio)),
              min_ratio = exp(min(log_ratio)), max_ratio = exp(max(log_ratio)),
              n_within_2x = sum(abs(log_ratio) <= log(2)),
              total_median = exp(median(log_total)), total_min = exp(min(log_total)), total_max = exp(max(log_total)),
              total_within_2x = sum(abs(log_total) <= log(2)), .by = reach) |>
    arrange(reach)
}

extrapolation_figure <- function(choices, all, path = river_figure_path("si", "FigS_extrapolation.png")) {
  river_check_output(path, "figures")
  methods <- c("Separate slopes for fragments and fibers" = "#D55E00", "Separate river slopes" = "#8B4F9E",
               "One slope for all particles" = "#009E73", "Partially pooled river slopes" = "#0072B2")
  number <- function(x) vapply(x, \(v) format(signif(v, 2), big.mark = ",", scientific = FALSE), "")
  bands <- summarise(choices, lo = min(mean_L), hi = max(mean_L), .by = c(method, target_lo_um)) |>
    mutate(method = factor(method, names(methods)),
           target = factor(target_lo_um, EXTRAP_TARGETS, paste0(EXTRAP_TARGETS, "\u20135000 \u00b5m")))
  a <- ggplot(bands, aes(y = method, xmin = lo, xmax = hi, color = method)) +
    geom_errorbar(orientation = "y", width = 0, linewidth = 2.6) +
    geom_text(aes(x = hi, label = paste0(number(lo), "\u2013", number(hi))),
              hjust = -0.1, size = 2.5, color = "grey20") +
    facet_wrap(~target, ncol = 1) +
    scale_x_log10("Mean concentration (particles/L)", breaks = 10^c(0, 2, 4), labels = scales::label_comma(),
                  expand = expansion(mult = c(0.04, 0.55))) +
    scale_y_discrete(NULL) +
    scale_color_manual(values = methods, guide = "none") +
    labs(title = "a  This study: range across lower limits") + ms_theme(9)
  b <- ggplot(all, aes(target_lo_um, ratio, group = distribution, color = startsWith(study, "Mintenig"))) +
    geom_hline(yintercept = c(0.5, 2), linetype = "dashed", color = "grey50", linewidth = 0.4) +
    geom_hline(yintercept = 1, linewidth = 0.4) +
    geom_line(linewidth = 0.5) + geom_point(size = 1.4) +
    scale_color_manual(NULL, values = c("FALSE" = "grey45", "TRUE" = "#0072B2"),
                       labels = c("FALSE" = "Published binned distributions", "TRUE" = "Dutch river particles")) +
    scale_x_log10("Lower size limit of the prediction (\u00b5m)", breaks = c(5, 10, 20, 30, 50, 100)) +
    scale_y_log10("Predicted / measured count below the fitted range", breaks = c(0.5, 1, 2, 5, 10, 20, 50, 100), labels = scales::label_number(drop0trailing = TRUE)) +
    labs(title = "b  Test on other data") + ms_theme(9) +
    theme(legend.position = "bottom", legend.direction = "vertical", legend.margin = margin(0, 0, 0, 0),
          legend.key.height = grid::unit(10, "pt"))
  plot <- patchwork::wrap_plots(a, b, widths = c(1.15, 1)) &
    theme(plot.title = element_text(face = "bold", size = 9.5), plot.title.position = "plot")
  data <- bind_rows(bands |> transmute(panel = "A", series = as.character(method), target_lo_um, low = lo, high = hi),
                    all |> transmute(panel = "B", series = distribution, target_lo_um, ratio))
  psd_save_figure(plot, data, path, 7, 4.8)
}

if (sys.nframe() == 0L) {
  if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) Sys.setlocale("LC_CTYPE", ".UTF-8")
  t0 <- proc.time()[["elapsed"]]
  out <- river_output_path("revision1")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  samples <- read_river_samples()
  parts <- read_river_particles(samples)
  lim <- river_analysis_limits(parts)
  support <- lattice_support(lattice_measurement(parts$length_um)$length_um)
  choices <- extrapolation_choices(parts, samples, support, lim[["hi"]])
  res <- list(extrapolation_choices = choices,
              extrapolation_summary = extrapolation_summary(choices, lim[["lo"]]),
              extrapolation_dutch = hindcast_dutch(unname(c(lim[["lo"]], lim[["hi"]]))),
              extrapolation_literature = hindcast_literature())
  res$extrapolation_hindcast <- hindcast_combine(res$extrapolation_dutch, res$extrapolation_literature)
  res$extrapolation_hindcast_summary <- hindcast_summary(res$extrapolation_hindcast)
  extrapolation_figure(choices, res$extrapolation_hindcast)
  inside <- parts$length_um[in_limits(parts$length_um, lim)]
  res$particle_length_range <- tibble(set = c("quality-screened river particles", "within the size limits"),
                                      n = c(nrow(parts), length(inside)), min_um = c(min(parts$length_um), min(inside)),
                                      max_um = c(max(parts$length_um), max(inside)))
  for (n in names(res)) readr::write_csv(res[[n]], file.path(out, paste0(n, ".csv")))
  for (n in setdiff(names(res), c("extrapolation_choices", "extrapolation_literature", "extrapolation_dutch"))) { cat("\n==", n, "\n"); print(as.data.frame(res[[n]]), digits = 3) }
  cat(sprintf("Extrapolation checks completed in %.1f seconds.\n", proc.time()[["elapsed"]] - t0))
}

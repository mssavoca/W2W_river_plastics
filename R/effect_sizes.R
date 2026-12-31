# Journal revision T4. Run from the repository root with Rscript R/effect_sizes.R.
source("R/river_concentrations.R")
suppressPackageStartupMessages(library(ggplot2))

EFFECT_SEED <- 20261229L
EFFECT_SEASONS <- c("Season 1", "Season 2")
EFFECT_DEPTHS <- c("subsurface", "surface")
EFFECT_POLYMERS <- setNames(sub(" / PET$", "", RIVER_PLOT_POLYMERS), names(RIVER_PLOT_POLYMERS))

effect_ratio <- function(estimate, se, df, critical = qt(.975, df)) {
  tibble(ratio = 10^estimate, ci_low = 10^(estimate - critical * se),
         ci_high = 10^(estimate + critical * se))
}

effect_tost <- function(estimate, se, df, bound, alpha = .05) {
  margin <- log10(bound)
  half <- qt(1 - alpha, df) * se
  p_lower <- pt((estimate + margin) / se, df, lower.tail = FALSE)
  p_upper <- pt((estimate - margin) / se, df)
  tibble(bound_factor = bound, lower_bound = 1 / bound, upper_bound = bound,
         ci90_low = 10^(estimate - half), ci90_high = 10^(estimate + half),
         p_lower, p_upper, p_tost = pmax(p_lower, p_upper),
         equivalent = p_tost < alpha, smallest_bound_factor = 10^(abs(estimate) + half))
}

effect_sampling_table <- function(samples) {
  starts <- as.Date(c("2023-12-01", "2024-12-01"))
  ends <- as.Date(c("2024-05-31", "2025-05-31"))
  season <- match(samples$season, EFFECT_SEASONS)
  stopifnot(!anyNA(season), all(samples$date >= starts[season] & samples$date <= ends[season]),
            !anyDuplicated(samples$id), all(samples$depth %in% EFFECT_DEPTHS))
  samples |>
    group_by(river, season, depth) |>
    summarise(n_dates = n_distinct(date), n_samples = n(), first_date = min(date),
              last_date = max(date), dates = paste(sort(unique(date)), collapse = " | "),
              .groups = "drop") |>
    tidyr::complete(river, season = EFFECT_SEASONS, depth = EFFECT_DEPTHS,
                    fill = list(n_dates = 0L, n_samples = 0L, dates = "")) |>
    mutate(season_start = starts[match(season, EFFECT_SEASONS)],
           season_end = ends[match(season, EFFECT_SEASONS)])
}

effect_contrasts <- function(include_depth) {
  grid <- tibble(river = factor(c(RIVERS, RIVERS[1], RIVERS[1]), RIVERS),
                 season = factor(rep(EFFECT_SEASONS, c(4, 2)), EFFECT_SEASONS),
                 depth = factor(c(rep(EFFECT_DEPTHS[1], 5), EFFECT_DEPTHS[2]), EFFECT_DEPTHS))
  x <- if (include_depth) model.matrix(~ river + season + depth, grid) else
    model.matrix(~ river + season, grid)
  pairs <- combn(seq_along(RIVERS), 2)
  numerator <- c(RIVERS[pairs[1, ]], EFFECT_SEASONS[2])
  denominator <- c(RIVERS[pairs[2, ]], EFFECT_SEASONS[1])
  term <- c(rep("river", ncol(pairs)), "season")
  L <- rbind(x[pairs[1, ], ] - x[pairs[2, ], ], x[5, ] - x[1, ])
  if (include_depth) {
    L <- rbind(L, x[6, ] - x[5, ])
    numerator <- c(numerator, EFFECT_DEPTHS[2])
    denominator <- c(denominator, EFFECT_DEPTHS[1])
    term <- c(term, "depth")
  }
  list(labels = tibble(term, numerator, denominator,
                       contrast = paste(numerator, denominator, sep = " / ")), L = L)
}

effect_model_contrasts <- function(model, contrasts, satterthwaite = FALSE) {
  L <- contrasts$L
  V <- as.matrix(vcov(model))
  if (satterthwaite) {
    coef <- lme4::fixef(model)
    df <- vapply(seq_len(nrow(L)), function(i) {
      lmerTest::contest1D(model, L[i, ])[1, "df"]
    }, numeric(1))
  } else {
    coef <- coef(model)
    df <- rep(df.residual(model), nrow(L))
  }
  bind_cols(contrasts$labels,
            tibble(estimate_log10 = drop(L %*% coef), se_log10 = sqrt(diag(L %*% V %*% t(L))), df))
}

effect_concentration_models <- function(samples) {
  stopifnot(all(is.finite(samples$conc_L) & samples$conc_L >= 0))
  # Match the existing sample-level ANOVA's positive-only log10 basis.
  dat <- samples |>
    filter(conc_L > 0) |>
    mutate(log_conc = log10(conc_L), river = factor(river, RIVERS),
           season = factor(season, EFFECT_SEASONS), depth = factor(depth, EFFECT_DEPTHS),
           date_id = interaction(river, date, drop = TRUE))
  satterthwaite <- requireNamespace("lmerTest", quietly = TRUE)
  fit_mixed <- if (satterthwaite) lmerTest::lmer else lme4::lmer
  mixed <- fit_mixed(log_conc ~ river + season + depth + (1 | date_id), dat, na.action = na.fail)
  between_var <- as.numeric(lme4::VarCorr(mixed)$date_id)
  residual_var <- sigma(mixed)^2
  paired_mean_var <- between_var + residual_var / 2

  dates <- dat |>
    summarise(log_conc = mean(log_conc), n = n(), .by = c(river, season, date_id)) |>
    mutate(weight = paired_mean_var / (between_var + residual_var / n))
  paired <- dat |>
    summarise(n_depth = n_distinct(depth),
              difference = mean(log_conc[depth == "surface"]) - mean(log_conc[depth == "subsurface"]),
              .by = date_id) |>
    filter(n_depth == 2L)
  paired_model <- lm(difference ~ 1, paired, na.action = na.fail)
  ct_full <- effect_contrasts(TRUE)
  depth_row <- filter(ct_full$labels, term == "depth") |>
    mutate(estimate_log10 = unname(coef(paired_model)), se_log10 = sqrt(vcov(paired_model)[1, 1]),
           df = df.residual(paired_model), method = "Paired-date t")

  primary <- mixed
  design_data <- dat
  contrasts <- ct_full
  method <- "River-date random intercept, Satterthwaite t"
  date_mean_var <- paired_mean_var
  if (!satterthwaite) {
    primary <- lm(log_conc ~ river + season, dates, weights = weight, na.action = na.fail)
    design_data <- dates
    contrasts <- effect_contrasts(FALSE)
    method <- "Inverse-variance weighted date-mean LM, t"
    date_mean_var <- sigma(primary)^2  # weights are relative to a complete two-depth date
  }
  main <- effect_model_contrasts(primary, contrasts, satterthwaite) |> mutate(method = method)
  if (!satterthwaite) main <- bind_rows(main, depth_row)
  sample_model <- lm(log_conc ~ river + season + depth, dat, na.action = na.fail)
  naive <- effect_model_contrasts(sample_model, ct_full) |>
    mutate(method = "Sample-level LM, independent errors")

  estimates <- bind_rows(mutate(main, analysis = "date-aware"),
                         mutate(naive, analysis = "sample-level")) |>
    mutate(n_samples = nrow(dat), n_river_dates = nrow(dates), n_paired_dates = nrow(paired),
           n_zero_excluded = nrow(samples) - nrow(dat),
           zero_ids = paste(samples$id[samples$conc_L == 0], collapse = " | "),
           n_units = case_when(analysis == "sample-level" ~ n_samples,
                               method == "Paired-date t" ~ n_paired_dates,
                               TRUE ~ n_river_dates),
           model_residual_sd_log10 = case_when(analysis == "sample-level" ~ sigma(sample_model),
                                              method == "Paired-date t" ~ sigma(paired_model),
                                              TRUE ~ sigma(primary)),
           mixed_residual_sd_log10 = sqrt(residual_var), mixed_between_date_sd_log10 = sqrt(between_var),
           mixed_icc = between_var / (between_var + residual_var),
           mixed_singular = lme4::isSingular(mixed),
           p_two_sided = 2 * pt(-abs(estimate_log10 / se_log10), df))
  list(estimates = estimates, main = main, primary = primary, design_data = design_data,
       L = contrasts$L, satterthwaite = satterthwaite, date_mean_var = date_mean_var,
       depth_row = depth_row, paired_diff_var = sigma(paired_model)^2, n_paired = nrow(paired))
}

effect_ratio_table <- function(estimates) {
  pointwise <- effect_ratio(estimates$estimate_log10, estimates$se_log10, estimates$df)
  rivers <- filter(estimates, term == "river")
  simultaneous <- effect_ratio(rivers$estimate_log10, rivers$se_log10, rivers$df,
                                qtukey(.95, length(RIVERS), rivers$df) / sqrt(2)) |>
    transmute(tukey_ci_low = ci_low, tukey_ci_high = ci_high)
  bind_cols(estimates, pointwise) |>
    left_join(bind_cols(select(rivers, analysis, contrast), simultaneous),
              by = c("analysis", "contrast"), relationship = "one-to-one")
}

effect_equivalence_table <- function(estimates) {
  bind_rows(lapply(c(2, 3), function(bound) {
    bind_cols(select(estimates, analysis, method, term, contrast, estimate_log10, se_log10, df),
              effect_tost(estimates$estimate_log10, estimates$se_log10, estimates$df, bound))
  })) |>
    mutate(p_holm_river = if (first(term) == "river") p.adjust(p_tost, "holm") else NA_real_,
           equivalent_holm_river = p_holm_river < .05, .by = c(analysis, bound_factor, term))
}

# A one-df noncentral F is the squared two-sided noncentral t test.
effect_test_power <- function(effect, information, df1, df2, alpha = .05) {
  pf(qf(1 - alpha, df1, df2), df1, df2, ncp = effect^2 * information, lower.tail = FALSE)
}

effect_minimum <- function(information, df1, df2, target = .8) {
  # Solve for sqrt(noncentrality) on a fixed scale, then convert to effect units.
  uniroot(function(x) effect_test_power(x, 1, df1, df2) - target,
          c(0, 20), tol = 1e-9)$root / sqrt(information)
}

effect_future_dates <- function(term, date_mean_var, paired_diff_var, target = .8) {
  # Balanced across four rivers, both depths each date, the same (near-even)
  # split across seasons in each river. For odd n give each season floor/ceiling.
  for (n in 2:1000) {
    design <- switch(term,
      river_omnibus = c(.75 * n / date_mean_var, 3, 4 * n - 5),
      river = c(n / (2 * date_mean_var), 1, 4 * n - 5),
      season = c(4 / (date_mean_var * (1 / floor(n / 2) + 1 / ceiling(n / 2))), 1, 4 * n - 5),
      depth = c(4 * n / paired_diff_var, 1, 4 * n - 1)
    )
    achieved <- effect_test_power(log10(2), design[1], design[2], design[3])
    if (achieved >= target) return(tibble(dates_per_river_for_twofold = n, planned_power_at_twofold = achieved))
  }
  stop("The date-count search did not reach the target power for ", term)
}

effect_power_table <- function(fits) {
  primary <- fits$primary
  # First k-1 rows are the contrasts of the reference river with every other river.
  C <- fits$L[seq_len(length(RIVERS) - 1L), , drop = FALSE]
  V <- C %*% as.matrix(vcov(primary)) %*% t(C)
  x <- if (fits$satterthwaite) lme4::getME(primary, "X") else model.matrix(primary)
  df1 <- nrow(C)
  if (fits$satterthwaite) {
    test <- lmerTest::contestMD(primary, C)
    df2 <- test[1, "DenDF"]
    observed_f <- test[1, "F value"]
  } else {
    df2 <- df.residual(primary)
    observed <- drop(C %*% coef(primary))
    observed_f <- drop(crossprod(observed, solve(V, observed))) / df1
  }
  omnibus <- bind_rows(lapply(RIVERS, function(river) {
    shift <- drop(C %*% qr.solve(x, as.numeric(fits$design_data$river == river)))
    tibble(term = "river_omnibus", contrast = paste(river, "/ other three (equal)"),
           method = fits$main$method[1], df1, df2, information = drop(crossprod(shift, solve(V, shift))),
           observed_f, observed_p = pf(observed_f, df1, df2, lower.tail = FALSE))
  }))
  one_df <- bind_rows(filter(fits$main, term != "depth"), fits$depth_row) |>
    transmute(term, contrast, method, df1 = 1L, df2 = df, information = 1 / se_log10^2,
              observed_f = (estimate_log10 / se_log10)^2,
              observed_p = pf(observed_f, df1, df2, lower.tail = FALSE))
  planned <- bind_rows(lapply(c("river_omnibus", "river", "season", "depth"), function(term) {
    mutate(effect_future_dates(term, fits$date_mean_var, fits$paired_diff_var), term = term)
  }))
  bind_rows(omnibus, one_df) |>
    mutate(alpha = .05, target_power = .8, n_river_dates = nrow(fits$design_data |> distinct(date_id)),
           n_paired_dates = fits$n_paired,
           minimum_detectable_ratio = 10^mapply(effect_minimum, information, df1, df2),
           power_at_twofold = effect_test_power(log10(2), information, df1, df2),
           date_mean_variance_log10 = fits$date_mean_var,
           paired_difference_variance_log10 = fits$paired_diff_var,
           multiplicity = if_else(term == "river_omnibus", "Single omnibus test", "Pointwise test"),
           effect_definition = if_else(term == "river_omnibus", "Max/min when one river differs",
                                       "Larger/smaller adjusted geometric mean"),
           planning_design = "Independent dates, equal per river, near-even seasons, both depths each date") |>
    left_join(planned, by = "term", relationship = "many-to-one")
}

effect_buoyancy_table <- function(parts) {
  buoyant <- names(EFFECT_POLYMERS)[EFFECT_POLYMERS %in% c("polypropylene", "polyethylene")]
  counts <- parts |>
    summarise(k = sum(polymer %in% buoyant), n = n(), .by = c(river, date, id, depth))
  pooled <- counts |> summarise(share = sum(k) / sum(n), .by = depth)
  # Each sample supplies one share. Each complete river-date supplies one row
  # and contributes both depths together to the covariance estimate.
  dates <- counts |>
    summarise(share = mean(k / n), samples = n(), particles = sum(n), .by = c(river, date, depth)) |>
    tidyr::pivot_wider(names_from = depth, values_from = c(share, samples, particles)) |>
    filter(!is.na(share_surface) & !is.na(share_subsurface))
  p_surface <- mean(dates$share_surface)
  p_subsurface <- mean(dates$share_subsurface)
  diff <- dates$share_surface - dates$share_subsurface
  # Delta method for the marginal OR of the two date-averaged probabilities.
  log_or <- qlogis(p_surface) - qlogis(p_subsurface)
  log_or_influence <- dates$share_surface / (p_surface * (1 - p_surface)) -
    dates$share_subsurface / (p_subsurface * (1 - p_subsurface))
  n_dates <- nrow(dates)
  df <- n_dates - 1L
  se_diff <- sd(diff) / sqrt(n_dates)
  half_diff <- qt(.975, df) * se_diff
  half_or <- qt(.975, df) * sd(log_or_influence) / sqrt(n_dates)
  tibble(contrast = "surface / subsurface", method = "Paired river-date shares, equal date weight",
         n_paired_dates = n_dates, n_unpaired_dates = n_distinct(counts$river, counts$date) - n_dates,
         n_samples = sum(dates$samples_surface, dates$samples_subsurface),
         n_particles = sum(dates$particles_surface, dates$particles_subsurface), df,
         surface_percent = 100 * p_surface, subsurface_percent = 100 * p_subsurface,
         difference_pp = 100 * mean(diff), difference_ci_low_pp = 100 * (mean(diff) - half_diff),
         difference_ci_high_pp = 100 * (mean(diff) + half_diff),
         p_two_sided = 2 * pt(-abs(mean(diff) / se_diff), df),
         odds_ratio = exp(log_or), or_ci_low = exp(log_or - half_or), or_ci_high = exp(log_or + half_or),
         paired_sd_pp = 100 * sd(diff), alpha = .05, target_power = .8,
         minimum_detectable_difference_pp = 100 * effect_minimum(1 / se_diff^2, 1, df),
         pooled_surface_percent = 100 * pooled$share[match("surface", pooled$depth)],
         pooled_subsurface_percent = 100 * pooled$share[match("subsurface", pooled$depth)])
}

effect_polymer_table <- function(parts, B = 10000L, all_pairs = FALSE) {
  # Match river_sources.R's polymer groups and pool counts within each river-date.
  # All dates enter equally within a river, and all comparison rivers enter equally.
  dates <- parts |>
    mutate(polymer = coalesce(unname(EFFECT_POLYMERS[polymer]), "other")) |>
    count(river, date, polymer) |>
    mutate(percent = 100 * n / sum(n), .by = c(river, date)) |>
    select(-n) |>
    tidyr::pivot_wider(names_from = polymer, values_from = percent, values_fill = 0)
  groups <- split(dates, dates$river)
  n_dates <- vapply(groups, nrow, integer(1))
  features <- unname(EFFECT_POLYMERS)
  shares <- lapply(groups, function(x) as.matrix(x[features]))
  centers <- vapply(shares, colMeans, numeric(length(features)))
  draws <- withr::with_seed(EFFECT_SEED, lapply(shares, river_sample_bootstrap, B = B))
  reference <- read.csv(river_output_path("source_mixed_models.csv"), check.names = FALSE)
  pairs <- combn(seq_along(RIVERS), 2)

  results <- lapply(seq_along(features), function(i) {
    center <- setNames(centers[i, ], names(groups))[RIVERS]
    simulation <- do.call(rbind, lapply(draws[RIVERS], function(x) x[i, ]))
    contrast_table <- function(type, numerator, denominator, difference, bootstrap, family) {
      ci <- river_bootstrap_intervals(bootstrap)
      # Bootstrap simultaneous intervals over all candidate contrasts in this
      # polymer. The max statistic accounts for choosing the largest pair.
      se <- apply(bootstrap, 1L, sd)
      centered <- sweep(bootstrap, 1L, difference, "-")
      scaled <- sweep(centered, 1L, ifelse(se > 0, se, 1), "/")
      critical <- unname(quantile(apply(abs(scaled), 2L, max), .95))
      tibble(polymer = features[i], comparison = type, numerator, denominator,
             difference_pp = unname(difference), ci_low_pp = ci[, 1], ci_high_pp = ci[, 2],
             simultaneous_ci_low_pp = unname(difference) - critical * se,
             simultaneous_ci_high_pp = unname(difference) + critical * se,
             simultaneous_family = family)
    }
    rest_draws <- sweep(length(RIVERS) * simulation, 2L, colSums(simulation), "-") / (length(RIVERS) - 1L)
    rest_effects <- (length(RIVERS) * center - sum(center)) / (length(RIVERS) - 1L)
    rest <- contrast_table("River vs mean of other rivers", RIVERS, "Mean of other rivers",
                           rest_effects, rest_draws, "Four river-vs-rest contrasts within polymer")
    pair_effects <- center[pairs[1, ]] - center[pairs[2, ]]
    direction <- ifelse(pair_effects < 0, -1, 1)
    a <- ifelse(direction > 0, pairs[1, ], pairs[2, ])
    b <- ifelse(direction > 0, pairs[2, ], pairs[1, ])
    pair_draws <- simulation[a, , drop = FALSE] - simulation[b, , drop = FALSE]
    pair_label <- if (all_pairs) "Pairwise difference" else "Largest observed pairwise difference"
    pairwise <- contrast_table(pair_label, RIVERS[a], RIVERS[b],
                               abs(pair_effects), pair_draws, "Six river pairs within polymer")
    if (!all_pairs) pairwise <- slice(pairwise, which.max(abs(pair_effects)))
    source <- reference[tolower(reference$feature) == features[i], ]
    pooled <- setNames(as.numeric(source[source$set == "all", paste0("percent_", RIVERS)]), RIVERS)
    bind_rows(rest, pairwise) |>
      mutate(numerator_percent = unname(center[numerator]),
             denominator_percent = numerator_percent - difference_pp,
             n_dates_numerator = unname(n_dates[numerator]),
             n_dates_denominator = if_else(comparison == "River vs mean of other rivers",
                                            nrow(dates) - n_dates_numerator,
                                            unname(n_dates[denominator])),
             source_pooled_numerator_percent = unname(pooled[numerator]),
             source_pooled_denominator_percent = if_else(comparison == "River vs mean of other rivers",
                                                          (sum(pooled) - pooled[numerator]) / (length(RIVERS) - 1L),
                                                          unname(pooled[denominator])),
             source_all_omnibus_p = source$p[source$set == "all"],
             source_all_bh_p = source$p_adjusted[source$set == "all"],
             source_no_pre_bh_p = source$p_adjusted[source$set == "no_pre"], bootstrap_draws = B)
  })
  bind_rows(results)
}

effect_small_flow_figure <- function(samples, lim) {
  label <- river_window_label(lim, right_open = TRUE)
  large <- river_large_variants(read_large_river_samples())$all
  flow <- river_concentration_flow_data(samples, large, read_river_daily_flow(), label)
  both <- plot_river_concentration_flow(flow, label)
  # Reuse the four original small-particle subplots and lay them out in two rows.
  panels <- lapply(seq_along(RIVERS), function(i) {
    p <- both[[2L * i - 1L]] + labs(tag = NULL, subtitle = NULL, x = NULL) +
      theme(plot.margin = margin(2, 4, 2, 4), plot.title = element_text(size = 9, face = "bold"),
            axis.title.y = element_text(size = 8), axis.text.y = element_text(size = 7),
            axis.title.y.left = element_text(size = 8), axis.title.y.right = element_text(size = 8),
            axis.text.x = if (i > 2L) element_text(size = 7, angle = 0, hjust = .5) else element_blank())
    p$layers[[3]]$geom_params$arrow$length <- grid::unit(.12, "cm")
    p$layers[[3]]$aes_params$linewidth <- .42
    suppressMessages(p + scale_x_date(limits = range(flow$date), date_breaks = "6 months", date_labels = "%b %Y"))
  })
  list(plot = patchwork::wrap_plots(panels, ncol = 2) +
         patchwork::plot_annotation(subtitle = "Mean across samples per date",
                                    theme = theme(plot.subtitle = element_text(size = 9))),
       data = filter(flow, panel == label))
}

effect_forest_figure <- function(ratios, power) {
  dat <- ratios |>
    filter(analysis == "date-aware") |>
    left_join(select(power, contrast, minimum_detectable_ratio), by = "contrast", relationship = "one-to-one") |>
    mutate(contrast = factor(contrast, rev(contrast)), mde_lower = 1 / minimum_detectable_ratio)
  plot <- ggplot(dat, aes(y = contrast)) +
    geom_vline(xintercept = c(.5, 2), linetype = "dashed", color = "grey46", linewidth = .4) +
    geom_vline(xintercept = 1, color = "grey46", linewidth = .4) +
    geom_segment(data = filter(dat, term == "river"),
                 aes(x = tukey_ci_low, xend = tukey_ci_high, yend = contrast, color = "95% Tukey-type CI"),
                 linewidth = 1.25) +
    geom_segment(aes(x = ci_low, xend = ci_high, yend = contrast, color = "95% pointwise CI"), linewidth = .65) +
    geom_point(aes(x = ratio), size = 2, color = "#244767") +
    geom_point(aes(x = minimum_detectable_ratio, shape = "80% power threshold"), color = "#A25000", size = 1.9) +
    geom_point(aes(x = mde_lower, shape = "80% power threshold"), color = "#A25000", size = 1.9) +
    scale_color_manual(values = c("95% pointwise CI" = "#244767", "95% Tukey-type CI" = "#B1C4D4")) +
    scale_shape_manual(values = c("80% power threshold" = 18)) +
    scale_x_log10(breaks = c(.1, .2, .5, 1, 2, 5, 10), labels = scales::label_number()) +
    scale_y_discrete(limits = levels(dat$contrast)) +
    labs(x = "Ratio of geometric mean concentrations", y = NULL, color = NULL, shape = NULL) +
    guides(color = guide_legend(order = 1), shape = guide_legend(order = 2)) +
    theme_minimal(base_size = 10) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(color = "grey93", linewidth = .3),
          axis.text.y = element_text(color = "grey15"), legend.position = "bottom",
          legend.text = element_text(size = 8), legend.margin = margin(0), legend.box.spacing = grid::unit(1, "pt"))
  # Preserve plain-text labels and their top-to-bottom order in the exported data.
  list(plot = plot, data = mutate(dat, contrast = as.character(contrast)))
}

run_effect_sizes <- function() {
  samples <- read_river_samples()
  parts <- read_river_particles(samples)
  lim <- river_analysis_limits(parts)
  concentrations <- sample_concentrations(parts, samples, lim)
  window <- filter(parts, in_limits(length_um, lim))
  fits <- effect_concentration_models(concentrations)
  ratios <- effect_ratio_table(fits$estimates)
  power <- effect_power_table(fits)
  outputs <- list(effect_ratios = ratios, effect_power = power,
                  effect_equivalence = effect_equivalence_table(fits$estimates),
                  effect_buoyancy = effect_buoyancy_table(window), effect_polymers = effect_polymer_table(window, all_pairs = river_particle_export() == "june"),
                  sampling_dates = effect_sampling_table(concentrations))
  flow <- effect_small_flow_figure(concentrations, lim)
  forest <- effect_forest_figure(ratios, power)
  out <- river_output_path("revision1")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  for (name in names(outputs)) readr::write_csv(outputs[[name]], file.path(out, paste0(name, ".csv")))
  save_river_concentration_figure(flow$plot, flow$data,
                                 river_figure_path("main", "Fig2_concentration_flow_small.png"), 6.5, 3.6)
  save_river_concentration_figure(forest$plot, forest$data, river_figure_path("si", "FigS_effects.png"), 6.5, 3.5)
  invisible(outputs)
}

if (sys.nframe() == 0L) run_effect_sizes()

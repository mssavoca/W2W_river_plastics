# First high-flow transport and concentration-discharge analysis for revision 1.
# Source the earlier script for its pure helpers (its driver runs only directly).
source("R/storm_flux.R", local = TRUE)

FLUX_AREA_MI2 <- c("San Lorenzo" = 115, Pajaro = 1272, Salinas = 4156, Carmel = 247)
FLUX_START <- as.Date(c("2023-11-01", "2024-11-01"))
FLUX_END <- as.Date(c("2024-05-31", "2025-05-31"))
FLUX_SECONDS_L <- 3600 * 1000
FLUX_KM2_PER_MI2 <- 1.609344^2

flux_day <- function(hour) as.Date(hour, tz = STORM_TZ)
flux_midnight <- function(date) as.POSIXct(as.character(date), tz = STORM_TZ)
flux_flow <- function(cfs) ifelse(is.finite(cfs) & cfs >= 0, cfs * STORM_CFS_TO_M3S, NA_real_)

read_flux_gauges <- function(cache) {
  rivers <- names(FLUX_AREA_MI2)
  setNames(lapply(rivers, function(river) {
    key <- gsub(" ", "", river)
    daily <- read.csv(file.path(cache, paste0("dv_", key, ".csv")))
    daily$date <- as.Date(daily$date)
    daily <- daily[order(daily$date), ]
    expected <- seq(STORM_REFERENCE[1], STORM_REFERENCE[2], by = "day")
    stopifnot(length(daily$date) == length(expected), all(daily$date == expected))
    daily$flow_m3s <- flux_flow(daily$flow_cfs)
    daily$prior_m3s <- c(NA_real_, head(daily$flow_m3s, -1L))
    raw <- read.csv(file.path(cache, paste0("hourly_", key, ".csv")))
    raw$hour <- as.POSIXct(raw$hour, format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC")
    stopifnot(all(raw$river == key), all(daily$river == river),
              !anyNA(raw$hour), !anyDuplicated(raw$hour))
    hourly <- lapply(seq_along(FLUX_START), function(s) {
      hour <- seq(flux_midnight(FLUX_START[s]), flux_midnight(FLUX_END[s] + 1L) - 3600,
                  by = "hour")
      date <- flux_day(hour)
      index <- match(hour, raw$hour)
      observed <- flux_flow(raw$flow_cfs[index])
      fallback <- daily$flow_m3s[match(date, daily$date)]
      filled <- is.na(observed) & is.finite(fallback)
      flow <- replace(observed, filled, fallback[filled])
      volume <- flow * FLUX_SECONDS_L
      data.frame(hour, date, flow_m3s = flow, observed_m3s = observed, filled,
                 n_readings = raw$n_readings[index], volume_L = volume,
                 # Cumulative specific volume at the midpoint of each hour.
                 cumulative_q = (cumsum(volume) - volume / 2) / (1e6 * FLUX_AREA_MI2[[river]]))
    })
    list(daily = daily, hourly = hourly)
  }), rivers)
}

# Input is a regular hourly grid. An unknown hour confirms neither a high
# run nor a low run. If the record ends before closure, mark right censoring.
first_flux_period <- function(flow, threshold) {
  start <- storm_first_run(flow > threshold, 13L)$first
  if (is.na(start)) return(c(start = NA_integer_, end = NA_integer_, closed = FALSE))
  low <- storm_first_run(flow[seq.int(start, length(flow))] <= threshold, 24L)$first
  c(start = start, end = if (is.na(low)) length(flow) else start + low - 2L,
    closed = !is.na(low))
}

flux_periods <- function(gauges, conc) {
  windows <- storm_windows()
  tables <- list()
  hours <- list()
  for (key in c("85", "90", "95", "previous window", "season2_p90")) {
    s <- if (key == "season2_p90") 2L else 1L
    p <- if (key == "previous window") NA_real_ else if (s == 2L) 90 else as.numeric(key)
    hours[[key]] <- setNames(vector("list", nrow(windows)), windows$river)
    tables[[key]] <- dplyr::bind_rows(lapply(seq_len(nrow(windows)), function(i) {
      river <- windows$river[i]
      gauge <- gauges[[river]]
      h <- gauge$hourly[[s]]
      threshold <- if (is.na(p)) NA_real_ else
        unname(quantile(gauge$daily$flow_m3s, p / 100, na.rm = TRUE))
      if (is.na(p)) {
        index <- which(h$date >= windows$start[i] & h$date <= windows$end[i])
        closed <- TRUE
      } else {
        bounds <- first_flux_period(h$flow_m3s, threshold)
        index <- if (is.na(bounds["start"])) integer() else seq(bounds["start"], bounds["end"])
        closed <- as.logical(bounds["closed"])
      }
      event <- h[index, ]
      hours[[key]][[river]] <<- event
      samples <- sort(unique(conc$date[conc$river == river & conc$date %in% event$date]))
      volume <- if (nrow(event)) sum(event$volume_L, na.rm = TRUE) else NA_real_
      data.frame(river, season = paste("Season", s),
                 percentile = if (is.na(p)) "previous window" else as.character(p),
                 threshold_m3s = threshold, onset = storm_time_label(event$hour[1L]),
                 end = storm_time_label(tail(event$hour, 1L)[1L]), hours = nrow(event),
                 volume_L = volume,
                 peak_m3s = if (any(is.finite(event$flow_m3s))) max(event$flow_m3s, na.rm = TRUE) else NA_real_,
                 season_volume_L = sum(h$volume_L, na.rm = TRUE),
                 season_discharge_share = volume / sum(h$volume_L, na.rm = TRUE),
                 sampling_dates = paste(samples, collapse = " | "),
                 hours_filled = sum(event$filled), hours_missing = sum(is.na(event$flow_m3s)),
                 season_hours_filled = sum(h$filled), season_hours_missing = sum(is.na(h$flow_m3s)),
                 closed, stringsAsFactors = FALSE)
    }))
  }
  list(table = dplyr::bind_rows(tables), hours = hours)
}

flux_log_q <- function(q, offset) log10(q + offset)

flux_cq_data <- function(conc, gauges, periods) {
  d <- conc |>
    dplyr::group_by(river, date, season) |>
    dplyr::summarise(n_zero_samples = sum(conc_L == 0), conc_L = mean(conc_L),
                     n_samples = dplyr::n(), .groups = "drop")
  rows <- lapply(seq_len(nrow(d)), function(i) {
    row <- d[i, ]
    river <- as.character(row$river)
    s <- match(row$season, c("Season 1", "Season 2"))
    gauge <- gauges[[river]]
    daily <- gauge$daily[match(row$date, gauge$daily$date), ]
    h <- gauge$hourly[[s]]
    h <- h[h$date == row$date, ]
    onset <- periods$hours[[if (s == 1L) "90" else "season2_p90"]][[river]]$date[1L]
    day_delta <- as.integer(row$date - onset)
    have_hours <- any(is.finite(h$flow_m3s))
    data.frame(row, area_mi2 = FLUX_AREA_MI2[[river]],
               flow_m3s = daily$flow_m3s, prior_flow_m3s = daily$prior_m3s,
               flow_hour_min_m3s = if (have_hours) min(h$flow_m3s, na.rm = TRUE) else NA_real_,
               flow_hour_max_m3s = if (have_hours) max(h$flow_m3s, na.rm = TRUE) else NA_real_,
               hours_observed = sum(is.finite(h$observed_m3s)), hours_filled = sum(h$filled),
               limb = ifelse(daily$flow_m3s > daily$prior_m3s, "Rising", "Falling"),
               first_high_flow_date = onset, days_since_onset = day_delta,
               phase = ifelse(day_delta < 0, "Before", "On/after"),
               # Clock times are unknown. Average the hourly midpoint cumulative
               # volumes over the Pacific sampling date.
               cumulative_q = if (have_hours) mean(h$cumulative_q) else NA_real_)
  })
  d <- dplyr::bind_rows(rows)
  d$q <- d$flow_m3s / d$area_mi2
  d$q_hour_min <- d$flow_hour_min_m3s / d$area_mi2
  d$q_hour_max <- d$flow_hour_max_m3s / d$area_mi2
  # Half the smallest positive observed sample-date q keeps the zero date in
  # the primary fit. Range and zero-date deletion are checked explicitly.
  offset <- if (any(d$q == 0, na.rm = TRUE)) min(d$q[d$q > 0], na.rm = TRUE) / 2 else 0
  d$q_offset <- offset
  d$log_q <- flux_log_q(d$q, offset)
  d$log_conc <- ifelse(d$conc_L > 0, log10(pmax(d$conc_L, .Machine$double.xmin)), NA_real_)
  d
}

flux_mde <- function(se, df) {
  # Two-sided alpha = .05, conditional on fitted variance and observed design.
  tail_power <- if (is.finite(df)) {
    cutoff <- qt(.975, df)
    function(ncp) pt(-cutoff, df, ncp = ncp) + pt(cutoff, df, ncp = ncp, lower.tail = FALSE)
  } else {
    cutoff <- qnorm(.975)
    function(ncp) pnorm(-cutoff - ncp) + pnorm(cutoff - ncp, lower.tail = FALSE)
  }
  se * uniroot(function(ncp) tail_power(ncp) - .8, c(0, 20))$root
}

flux_model_row <- function(fit, term) {
  mixed <- inherits(fit, "merMod")
  if (mixed) {
    estimate <- lme4::fixef(fit)[[term]]
    se <- sqrt(as.matrix(vcov(fit))[term, term])
    df <- Inf
    fixed_var <- var(predict(fit, re.form = NA))
    random_var <- sum(vapply(lme4::VarCorr(fit), function(x) x[1L, 1L], numeric(1)))
    r2 <- fixed_var / (fixed_var + random_var + sigma(fit)^2)
  } else {
    coeff <- coef(summary(fit))
    estimate <- coeff[term, 1]
    se <- coeff[term, 2]
    df <- df.residual(fit)
    y <- model.response(model.frame(fit))
    r2 <- 1 - deviance(fit) / sum((y - mean(y))^2)
  }
  cutoff <- if (mixed) qnorm(.975) else qt(.975, df)
  data.frame(b = estimate, low95 = estimate - cutoff * se, high95 = estimate + cutoff * se,
             p = if (mixed) 2 * pnorm(-abs(estimate / se)) else 2 * pt(-abs(estimate / se), df),
             r2_marginal = r2, n = nobs(fit), residual_sd_log10 = sigma(fit), slope_se = se,
             minimum_detectable_abs_b_80pct = flux_mde(se, df),
             singular = if (mixed) lme4::isSingular(fit) else NA)
}

flux_cq_models <- function(dates, conc, post_ds_dates) {
  samples <- dplyr::left_join(conc, dates[, c("river", "date", "log_q", "limb", "phase")],
                             by = c("river", "date"))
  samples$log_conc <- ifelse(samples$conc_L > 0,
                             log10(pmax(samples$conc_L, .Machine$double.xmin)), NA_real_)
  samples$date_id <- interaction(samples$river, samples$date, drop = TRUE)
  covariates <- c("q only" = "", "+ limb" = " + limb",
                  "+ phase" = " + phase", "+ limb + phase" = " + limb + phase")
  results <- list()
  for (season in c("Both seasons", "Season 1")) {
    for (model in c("date, random river", "date, fixed river", "sample, random river and date",
                    "sample, fixed river and random date")) {
      is_sample <- startsWith(model, "sample")
      data <- if (is_sample) samples else dates
      if (season == "Season 1") data <- subset(data, season == "Season 1")
      random <- grepl("random river", model)
      for (adjustment in names(covariates)) {
        formula <- as.formula(paste0("log_conc ~ log_q", covariates[[adjustment]],
                                     if (random) " + (1 | river)" else " + river",
                                     if (is_sample) " + (1 | date_id)" else ""))
        fit <- if (random || is_sample)
          lme4::lmer(formula, data, control = lme4::lmerControl(check.conv.singular = "ignore")) else
          lm(formula, data)
        results[[length(results) + 1L]] <- cbind(
          model, season, adjustment, q_offset = dates$q_offset[1L],
          n_dates = if (is_sample) length(unique(model.frame(fit)$date_id)) else nobs(fit),
          nonpositive_conc_excluded = sum(data$conc_L <= 0),
          flux_model_row(fit, "log_q"))
      }
    }
  }
  offset <- dates$q_offset[1L]
  if (offset > 0) {
    for (season in c("Both seasons", "Season 1")) {
      data <- if (season == "Season 1") subset(dates, season == "Season 1") else dates
      for (factor in c(0, .5, 2)) {
        keep <- if (factor == 0) subset(data, q > 0) else data
        keep$log_q <- flux_log_q(keep$q, offset * factor)
        fit <- lm(log_conc ~ log_q + river, keep)
        results[[length(results) + 1L]] <- cbind(
          model = "date, fixed river", season,
          adjustment = if (factor == 0) "omit zero-flow date" else "offset sensitivity",
          q_offset = offset * factor, n_dates = nobs(fit),
          nonpositive_conc_excluded = sum(keep$conc_L <= 0), flux_model_row(fit, "log_q"))
      }
    }
  }
  # Hold the discharge transformation fixed for the scan sensitivity.
  post_ds_dates$log_q <- flux_log_q(post_ds_dates$q, offset)
  fit <- lm(log_conc ~ log_q + river, post_ds_dates)
  results[[length(results) + 1L]] <- cbind(
    model = "date, fixed river", season = "Both seasons",
    adjustment = "q only, pre-density-separation scans excluded",
    q_offset = offset, n_dates = nobs(fit),
    nonpositive_conc_excluded = sum(post_ds_dates$conc_L <= 0), flux_model_row(fit, "log_q"))
  dplyr::bind_rows(results) |>
    dplyr::mutate(primary = model == "date, fixed river" & season == "Both seasons" &
                    adjustment == "q only")
}

flux_cq_confounding <- function(dates) {
  dplyr::bind_rows(lapply(c("Both seasons", "Season 1"), function(season) {
    d <- if (season == "Season 1") subset(dates, season == "Season 1") else dates
    dplyr::bind_rows(lapply(c("limb", "phase", "limb + phase"), function(term) {
      adj <- lm(as.formula(paste("log_q ~ river +", term)), d)
      base <- lm(log_q ~ river, model.frame(adj))
      partial <- 1 - deviance(adj) / deviance(base)
      data.frame(season, term, partial_r2_given_river = partial,
                 q_vif_given_river = 1 / (1 - partial),
                 n = nobs(adj),
                 n_rising = sum(d$limb == "Rising"), n_falling = sum(d$limb == "Falling"),
                 n_before = sum(d$phase == "Before"), n_on_after = sum(d$phase == "On/after"))
    }))
  }))
}

flux_pooled_stats <- function(date_means) {
  stopifnot(all(vapply(date_means, function(x) length(x) > 0 && all(x > 0), logical(1))))
  x <- lapply(date_means, log)
  n <- lengths(x)
  center <- vapply(x, mean, numeric(1))
  ss <- sum(vapply(x, function(y) sum((y - mean(y))^2), numeric(1)))
  list(n = n, center = center, df = sum(n - 1L), ss = ss)
}

flux_lognormal <- function(stats, variance_pool, n_draw) {
  stopifnot(variance_pool$df > 0, is.finite(variance_pool$ss))
  variance <- variance_pool$ss / rchisq(n_draw, variance_pool$df)
  z <- matrix(rnorm(n_draw * length(stats$n)), nrow = n_draw)
  mu <- sweep(sweep(z * sqrt(variance), 2, sqrt(stats$n), "/"), 2, stats$center, "+")
  means <- exp(mu + variance / 2)
  colnames(means) <- names(stats$center)
  means
}

flux_centers <- function(samples) {
  vapply(samples, function(x) mean(x$conc_L), numeric(1))
}

flux_date_means <- function(samples) {
  lapply(samples, function(x) {
    clustered <- storm_date_clusters(x)
    clustered$sum_conc_L / clustered$n
  })
}

flux_volume <- function(events) {
  vapply(events, function(h) {
    if (!nrow(h) || !any(is.finite(h$volume_L))) return(NA_real_)
    sum(h$volume_L, na.rm = TRUE)
  }, numeric(1))
}

flux_draw_totals <- function(draws) {
  cbind(draws, Total = rowSums(draws))
}

flux_scenario <- function(scenario, percentile, volume, particles, draws, note,
                          above = rep(NA_real_, ncol(draws)), n_samples = NA_integer_,
                          n_dates = NA_integer_, variance_pool = NULL) {
  stopifnot(length(particles) == ncol(draws), length(volume) == ncol(draws))
  if (any(!is.finite(volume))) stop("Flux scenario requires a period with available flow in every river")
  total_draws <- flux_draw_totals(draws)
  ci <- matrixStats::colQuantiles(total_draws, probs = c(.025, .975))
  volume <- c(volume, sum(volume))
  particles <- c(particles, sum(particles))
  # A shared variance draw couples the rivers. Split probability across ties.
  first <- draws == matrixStats::rowMaxs(draws)
  probability <- colMeans(first / rowSums(first))
  data.frame(scenario, percentile, river = c(colnames(draws), "Total"),
             volume_L = unname(volume), mean_conc_L = unname(particles / volume),
             particles = unname(particles), low95 = ci[, 1], high95 = ci[, 2],
             draw_median_particles = matrixStats::colMedians(total_draws),
             draw_mean_particles = colMeans(total_draws), n_draws = nrow(draws),
             rank = c(rank(-head(particles, -1L), ties.method = "min"), NA),
             probability_first = c(probability, NA),
             volume_share_above_sampled_q = c(above, sum(above * head(volume, -1L)) / tail(volume, 1L)),
             n_samples = c(rep_len(n_samples, ncol(draws)), sum(n_samples)),
             n_dates = c(rep_len(n_dates, ncol(draws)), sum(n_dates)),
             variance_pool_df = if (is.null(variance_pool)) NA_integer_ else variance_pool$df,
             pooled_log_variance = if (is.null(variance_pool)) NA_real_ else variance_pool$ss / variance_pool$df,
             draw_mean_note = if (is.null(variance_pool)) "Mean of parametric bootstrap draws." else
               "Finite-run draw average; theoretical posterior mean is infinite.",
             note = c(rep_len(note, ncol(draws)),
                      "Sum of four river periods. Interval and draw summaries use paired sums."),
             row.names = NULL)
}

flux_constant_p90 <- function(scenario, samples, volume, n_draw, note) {
  stats <- flux_pooled_stats(flux_date_means(samples))
  draws <- flux_lognormal(stats, stats, n_draw)
  flux_scenario(scenario, "90", volume, flux_centers(samples) * volume,
                sweep(draws, 2, volume, "*"), note,
                n_samples = vapply(samples, nrow, integer(1)), n_dates = stats$n,
                variance_pool = stats)
}

flux_without_carmel_dec7 <- function(samples) {
  samples$Carmel <- subset(samples$Carmel, date != as.Date("2023-12-07"))
  samples
}

flux_scan_scenarios <- function(conc, volume, n_draw, lim = c(lo = 115, hi = 480)) {
  samples <- split(conc, factor(conc$river, names(volume)))
  scenario <- "p90 constant, scans before density separation excluded"
  note <- sprintf("Season 1 sample-weighted mean after excluding pre-density-separation scans at %g to <%g um.",
                  lim[["lo"]], lim[["hi"]])
  dplyr::bind_rows(
    flux_constant_p90(scenario, samples, volume, n_draw, note),
    flux_constant_p90(paste0(scenario, ", Carmel Dec 7 omitted"),
                      flux_without_carmel_dec7(samples), volume, n_draw,
                      paste(note, "Carmel 2023-12-07 removed; pooled variance re-estimated."))
  )
}

flux_summary <- function(scenarios) {
  total <- subset(scenarios, river == "Total")
  primary_p90 <- c("a: season 1 constant", "b: Carmel Dec 7 omitted", "c: event or nearest date",
                   "d: rating curve capped", "e: supply limited")
  p90_range <- range(total$particles[total$percentile == "90" & total$scenario %in% primary_p90])
  percentile_range <- range(total$particles[total$percentile %in% c("85", "90", "95") &
                                              total$scenario == "a: season 1 constant"])
  river_columns <- c("San Lorenzo" = "san_lorenzo", Pajaro = "pajaro", Salinas = "salinas",
                     Carmel = "carmel", Total = "total")
  estimates <- scenarios |>
    dplyr::transmute(scenario, percentile, river = unname(river_columns[river]), particles) |>
    tidyr::pivot_wider(names_from = river, values_from = particles)
  summary <- dplyr::left_join(estimates, total[, c("scenario", "percentile", "low95", "high95")],
                              by = c("scenario", "percentile"))
  summary$p90_a_to_e_min_total <- p90_range[1L]
  summary$p90_a_to_e_max_total <- p90_range[2L]
  summary$p85_to_p95_min_total <- percentile_range[1L]
  summary$p85_to_p95_max_total <- percentile_range[2L]
  names(summary)[names(summary) %in% c("low95", "high95")] <- c("total_low95", "total_high95")
  values <- summary[, setdiff(names(summary), c("scenario", "percentile"))] / 1e9
  dplyr::bind_cols(summary[, c("scenario", "percentile")],
                   setNames(signif(values, 2), paste0(names(values), "_billions")),
                   setNames(values, paste0(names(values), "_billions_unrounded")))
}

# The time of day of sampling is not recorded. Refit the primary model with a flow
# drawn log-uniformly between the lowest and highest hourly flow of each date.
flux_cq_timing <- function(dates, n_draw = 5000L) {
  d <- dates[is.finite(dates$log_conc) & is.finite(dates$q_hour_min) & is.finite(dates$q_hour_max), ]
  lo <- log(d$q_hour_min + d$q_offset)
  hi <- log(d$q_hour_max + d$q_offset)
  slope <- function(x) {
    d$x <- x
    fit <- summary(lm(log_conc ~ 0 + river + x, d))$coefficients["x", ]
    c(fit[["Estimate"]], fit[["Pr(>|t|)"]])
  }
  draws <- vapply(seq_len(n_draw), function(i) slope((lo + runif(nrow(d)) * (hi - lo)) / log(10)), numeric(2))
  data.frame(n_dates = nrow(d), n_draws = n_draw, median_hourly_ratio = median(exp(hi - lo)),
             max_hourly_ratio = max(exp(hi - lo)), b_daily_mean = slope(d$log_q)[1L],
             b_median = median(draws[1L, ]), b_min = min(draws[1L, ]), b_max = max(draws[1L, ]),
             share_p_below_05 = mean(draws[2L, ] < 0.05))
}

# Parametric bootstrap on dates. A Gaussian residual is drawn once per observed
# date. Coefficients and Duan factors are refitted jointly for each response draw.
flux_curve <- function(data, predictor, n_draw, declining = FALSE) {
  data <- data[is.finite(data$log_conc) & is.finite(data[[predictor]]), ]
  data$x <- data[[predictor]]
  fit <- lm(log_conc ~ 0 + river + x, data)
  X <- model.matrix(fit)
  y <- cbind(data$log_conc, fitted(fit) + sigma(fit) *
               matrix(rnorm(nrow(data) * n_draw), nrow = nrow(data)))
  beta <- qr.coef(qr(X), y)
  if (declining) {
    # With a slope constrained to be nonpositive, the boundary fit consists
    # of separate river means whenever the unconstrained slope is positive.
    boundary <- beta["x", ] > 0
    intercepts <- X[, colnames(X) != "x", drop = FALSE]
    beta[, boundary] <- rbind(crossprod(intercepts, y[, boundary, drop = FALSE]) /
                                colSums(intercepts), 0)
  }
  smear <- colMeans(10^(y - X %*% beta))
  list(beta = beta, smear = smear, fit = fit, n = nrow(data),
       max_q = max(data$q), min_q = min(data$q),
       q_by_river = split(data$q, data$river))
}

flux_curve_event <- function(curve, river, x, event) {
  # Batch hourly predictions to bound memory for long periods and 20,000 draws.
  volume <- replace(event$volume_L, is.na(event$volume_L), 0)
  x[volume == 0 & !is.finite(x)] <- 0
  stopifnot(all(is.finite(x)))
  slope <- curve$beta["x", ]
  prefactor <- 10^curve$beta[paste0("river", river), ] * curve$smear
  hourly <- 10^(x * slope[1L]) * prefactor[1L] * volume
  # Many hours share the same discharge, especially after capping. Integrate
  # their combined volume once per unique predictor in the bootstrap.
  unique_x <- unique(x)
  volume_by_x <- drop(rowsum(volume, match(x, unique_x), reorder = FALSE))
  draw_index <- seq.int(2L, length(slope))
  batches <- split(draw_index, (seq_along(draw_index) - 1L) %/% 1024L)
  draws <- unlist(lapply(batches, function(i) {
    prefactor[i] * drop(crossprod(volume_by_x, exp(outer(unique_x, log(10) * slope[i]))))
  }), use.names = FALSE)
  list(hourly = hourly, draws = draws)
}

flux_estimates <- function(conc, dates, periods, n_draw) {
  events <- periods$hours[["90"]]
  rivers <- names(events)
  season <- subset(conc, season == "Season 1")
  samples <- split(season, factor(season$river, rivers))
  base_stats <- flux_pooled_stats(flux_date_means(samples))
  base_draws <- flux_lognormal(base_stats, base_stats, n_draw)
  a <- "a: season 1 constant"
  b <- "b: Carmel Dec 7 omitted"
  c <- "c: event or nearest date"
  d <- "d: rating curve uncapped"
  capped <- "d: rating curve capped"
  e <- "e: supply limited"
  tables <- lapply(c("90", "85", "95", "previous window"), function(key) {
    volume <- flux_volume(periods$hours[[key]])
    flux_scenario(a, key, volume, flux_centers(samples) * volume,
                  sweep(base_draws, 2, volume, "*"),
                  "Season 1 sample-weighted arithmetic mean. Interval from lognormal date means.",
                  n_samples = vapply(samples, nrow, integer(1)), n_dates = base_stats$n,
                  variance_pool = base_stats)
  })
  volume <- flux_volume(events)
  tables[[b]] <- flux_constant_p90(b, flux_without_carmel_dec7(samples), volume, n_draw,
                                   "Carmel 2023-12-07 removed; pooled variance re-estimated.")
  chose <- Map(function(s, h) {
    observed <- sort(unique(s$date))
    inside <- observed[observed %in% h$date]
    if (length(inside)) return(list(samples = subset(s, date %in% inside),
                                    note = paste("In-period by date:", paste(inside, collapse = " | "))))
    gap <- pmax(as.integer(h$date[1L] - observed), as.integer(observed - tail(h$date, 1L)), 0L)
    closest <- observed[which.min(gap)]
    list(samples = subset(s, date == closest),
         note = sprintf("Nearest Pacific date: %s (%d days outside window).", closest, min(gap)))
  }, samples, events)
  keep <- lapply(chose, `[[`, "samples")
  event_stats <- flux_pooled_stats(flux_date_means(keep))
  event_draws <- flux_lognormal(event_stats, base_stats, n_draw)
  tables[[c]] <- flux_scenario(c, "90", volume, flux_centers(keep) * volume,
                              sweep(event_draws, 2, volume, "*"),
                              vapply(chose, `[[`, character(1), "note"),
                              n_samples = vapply(keep, nrow, integer(1)), n_dates = event_stats$n,
                              variance_pool = base_stats)
  offset <- dates$q_offset[1L]
  rating <- flux_curve(dates, "log_q", n_draw)
  season_dates <- subset(dates, season == "Season 1")
  supply <- flux_curve(season_dates, "cumulative_q", n_draw, declining = TRUE)
  flow_q <- Map(function(h, area) h$flow_m3s / area, events, FLUX_AREA_MI2)
  support <- dplyr::bind_rows(lapply(rivers, function(river) {
    q <- flow_q[[river]]
    h <- events[[river]]
    q_min <- min(rating$q_by_river[[river]])
    q_max <- max(rating$q_by_river[[river]])
    share <- function(outside) sum(h$volume_L[outside], na.rm = TRUE) / volume[[river]]
    supply_max <- max(season_dates$cumulative_q[season_dates$river == river])
    data.frame(river, sampled_q_min = q_min, sampled_q_max = q_max,
               period_q_min = min(q, na.rm = TRUE), period_q_max = max(q, na.rm = TRUE),
               share_volume_above_river_max = share(q > q_max),
               share_volume_below_river_min = share(q < q_min),
               pooled_sampled_q_max = rating$max_q,
               share_volume_above_pooled_max = share(q > rating$max_q),
               cumulative_q_max_sampled = supply_max,
               share_volume_above_sampled_cumulative_q = share(h$cumulative_q > supply_max))
  }))
  for (scenario in c(d, capped, e)) {
    curve <- if (scenario == e) supply else rating
    pred <- lapply(rivers, function(river) {
      q <- flow_q[[river]]
      max_q <- support$sampled_q_max[match(river, support$river)]
      x <- if (scenario == e) events[[river]]$cumulative_q else
        flux_log_q(if (scenario == capped) pmin(q, max_q) else q, offset)
      flux_curve_event(curve, river, x, events[[river]])
    })
    names(pred) <- rivers
    draws <- do.call(cbind, lapply(pred, `[[`, "draws"))
    colnames(draws) <- rivers
    note <- if (scenario == e) "Season 1 fit; common nonpositive slope. Duan smearing." else
      if (scenario == capped) "Both seasons, river intercepts; Duan smearing; capped at each river's sampled maximum q." else
        "Both seasons, river intercepts; Duan smearing; unconstrained hourly q."
    tables[[scenario]] <- flux_scenario(scenario, "90", volume,
                                       vapply(pred, function(x) sum(x$hourly), numeric(1)), draws,
                                       note, if (scenario == e) rep(NA_real_, length(rivers)) else
                                         support$share_volume_above_river_max,
                                       n_dates = table(if (scenario == e) season_dates$river else dates$river)[rivers])
  }
  diagnostics <- dplyr::bind_rows(lapply(c("rating", "supply"), function(type) {
    curve <- if (type == "rating") rating else supply
    cbind(type, term = if (type == "rating") "log10(q + offset)" else "cumulative q (1000 m3/mi2)",
          flux_model_row(curve$fit, "x"), fitted_slope = curve$beta["x", 1L],
          bootstrap_low95 = unname(quantile(curve$beta["x", -1L], .025)),
          bootstrap_high95 = unname(quantile(curve$beta["x", -1L], .975)),
          proportion_at_constraint = if (type == "supply") mean(curve$beta["x", -1L] == 0) else NA_real_,
          smear = curve$smear[1L], min_sampled_q = curve$min_q, max_sampled_q = curve$max_q)
  }))
  list(table = dplyr::bind_rows(tables), samples = samples, base_stats = base_stats,
       base_draws = base_draws, volume = volume, diagnostics = diagnostics,
       rating = rating$fit, support = support)
}

flux_coverage_sim <- function(stats, volume, n_sim = 3000L, n_draw = 2048L) {
  variance <- stats$ss / stats$df
  truth <- exp(stats$center + variance / 2) * volume
  truth <- c(truth, Total = sum(truth))
  rivers <- names(volume)
  dplyr::bind_rows(lapply(c(4L, 5L), function(n) {
    df <- (n - 1L) * length(rivers)
    # Generate all datasets up front, then batch their inner interval draws.
    data <- lapply(stats$center, function(mu) {
      matrix(rnorm(n_sim * n, mu, sqrt(variance)), nrow = n_sim)
    })
    batches <- split(seq_len(n_sim), (seq_len(n_sim) - 1L) %/% 150L)
    hit <- lapply(batches, function(index) {
      m <- length(index)
      x <- lapply(data, function(z) z[index, , drop = FALSE])
      sse <- Reduce(`+`, lapply(x, function(z) rowSums((z - rowMeans(z))^2)))
      v <- sse / matrix(rchisq(m * n_draw, df), nrow = m)
      posterior <- bootstrap <- vector("list", length(rivers))
      for (i in seq_along(rivers)) {
        z <- x[[i]]
        posterior[[i]] <- exp(rowMeans(z) + sqrt(v / n) *
                                matrix(rnorm(m * n_draw), nrow = m) + v / 2) * volume[i]
        # Independent resampling across rivers. A common set of resampling
        # indices across simulated datasets keeps each calculation vectorized.
        counts <- rmultinom(n_draw, n, rep(1 / n, n))
        bootstrap[[i]] <- (exp(z) %*% (counts / n)) * volume[i]
      }
      check <- function(draws) {
        draws[[length(draws) + 1L]] <- Reduce(`+`, draws)
        vapply(seq_along(draws), function(i) {
          ci <- matrixStats::rowQuantiles(draws[[i]], probs = c(.025, .975))
          sum(ci[, 1L] <= truth[i] & truth[i] <= ci[, 2L])
        }, numeric(1))
      }
      cbind(lognormal = check(posterior), percentile_bootstrap = check(bootstrap))
    })
    coverage <- Reduce(`+`, hit) / n_sim
    data.frame(n_dates_per_river = n, river = rep(names(truth), times = ncol(coverage)),
               method = rep(colnames(coverage), each = length(truth)),
               n_sim, interval_draws_per_dataset = n_draw, pooled_log_variance = variance,
               interval_pool_df = df, truth_particles = rep(truth, times = ncol(coverage)),
               coverage = as.vector(coverage),
               mc_se = as.vector(sqrt(coverage * (1 - coverage) / n_sim)))
  }))
}

flux_aliquot_draws <- function(samples, n_draw, sample_volume_L) {
  # Bootstrap binomial inclusion in the aliquot from the estimated full-sample
  # count. Round the count and calibrate p to preserve the observed mean.
  # Whole samples (factor = 1) have no aliquot-selection variance.
  full_count <- round(samples$n_window * samples$aliquot_factor)
  p <- ifelse(full_count > 0, samples$n_window / pmax(1, full_count), 1)
  counts <- matrix(rbinom(n_draw * nrow(samples), rep(full_count, each = n_draw),
                          rep(p, each = n_draw)), nrow = n_draw)
  drop(counts %*% samples$aliquot_factor) / (sample_volume_L * nrow(samples))
}

flux_uncertainty_budget <- function(estimates, blank_file, sample_volume_L) {
  samples <- estimates$samples
  means <- flux_centers(samples)
  volume <- estimates$volume
  n <- nrow(estimates$base_draws)
  base <- unname(means * volume)
  concentration <- sweep(estimates$base_draws, 2, volume, "*")
  blank <- read.csv(blank_file)
  bounds <- range(1 + subset(blank, basis == "main" & grouping == "overall" &
                               scenario == "All field blanks")$percent_change / 100)
  stopifnot(all(is.finite(bounds)), all(bounds > 0 & bounds < 1))
  blank_multiplier <- runif(n, bounds[1], bounds[2])
  aliquot <- vapply(samples, flux_aliquot_draws, numeric(n), n_draw = n,
                    sample_volume_L = sample_volume_L)
  aliquot_multiplier <- sweep(aliquot, 2, means, "/")
  gauge <- matrix(rnorm(n * length(base), 1, .15 / qnorm(.975)), nrow = n)
  area_ratio <- c((115 + 17.3) / 115, 1291.9 / 1263.7, 4274.6 / 4038.9, 253.6 / 247.1)
  area <- 1 + sweep(matrix(runif(n * length(base)), nrow = n), 2, area_ratio - 1, "*")
  only <- function(multiplier) rowSums(sweep(multiplier, 2, base, "*"))
  total <- sum(base)
  draws <- cbind(
    concentration = rowSums(concentration),
    field_blanks = total * blank_multiplier,
    aliquot_subsampling = only(aliquot_multiplier),
    gauge_discharge = only(gauge),
    ungauged_area = only(area),
    all_together = rowSums(concentration * aliquot_multiplier * gauge * area) * blank_multiplier,
    recovery_only = total / runif(n, .6, .7)
  )
  ci <- matrixStats::colQuantiles(draws, probs = c(.025, .975))
  log_var <- apply(log(draws), 2, var)
  data.frame(component = colnames(draws), baseline_particles = total,
             median_particles = matrixStats::colMedians(draws), low95 = ci[, 1], high95 = ci[, 2],
             high_low_ratio = ci[, 2] / ci[, 1], log_variance = log_var,
             share_standalone_log_variance = c(log_var[1:5] / sum(log_var[1:5]), NA, NA),
             standalone_to_joint_log_variance = c(log_var[1:5] / log_var[6], NA, NA),
             n_draws = n, blank_multiplier_min = bounds[1], blank_multiplier_max = bounds[2],
             note = c("Date-mean lognormal draws on the arithmetic-flux volume basis.",
                      "One overall multiplier shared by rivers; bounds from blank sensitivity.",
                      "Binomial aliquot inclusion per sample; whole samples contribute zero aliquot variance.",
                      "Independent river-systematic normal multipliers with central 95% limits of +/-15%.",
                      "Independent river multipliers uniform from 1 to the gauge-to-site area ratio.",
                      "Product of draws; measured date variation can already contain aliquot noise.",
                      "Recovery multiplier only. Excluded from the joint budget."), row.names = NULL)
}

flux_panel_b_data <- function(scenarios, x_limits = c(10, 1000)) {
  rows <- data.frame(
    scenario = c("a: season 1 constant", "b: Carmel Dec 7 omitted",
                 "p90 constant, scans before density separation excluded",
                 "c: event or nearest date", "d: rating curve capped", "e: supply limited",
                 rep("a: season 1 constant", 3L)),
    percentile = c(rep("90", 6L), "85", "95", "previous window"),
    scenario_label = c("Constant concentration", "Constant, without Carmel 7 Dec 2023",
                       "Constant, without scans made before density separation",
                       "Samples during or nearest the period", "Rating curve", "Supply-limited",
                       "85th percentile", "95th percentile", "Fixed calendar windows"),
    group = rep(c("First high-flow period (90th percentile)",
                  "Other period definitions, constant concentration"), c(6L, 3L)),
    plot_y = c(10:5, 3.3, 2.3, 1.3))
  total <- subset(scenarios, river == "Total", select = c(scenario, percentile, particles, low95, high95))
  rows <- dplyr::left_join(rows, total, by = c("scenario", "percentile"), relationship = "one-to-one")
  stopifnot(all(is.finite(rows$particles)), all(is.finite(rows$low95)), all(is.finite(rows$high95)))
  rows |>
    dplyr::transmute(panel = "B", series = "total flux interval", river = "Total",
                     scenario, percentile, scenario_label, group, plot_y,
                     particles_billions = particles / 1e9, low95_billions = low95 / 1e9,
                     high95_billions = high95 / 1e9,
                     plot_low95_billions = pmax(low95_billions, x_limits[1L]),
                     plot_high95_billions = pmin(high95_billions, x_limits[2L]),
                     low95_clipped = low95_billions < x_limits[1L],
                     high95_clipped = high95_billions > x_limits[2L])
}

flux_figure_data <- function(gauges, events, scenarios, conc, limits) {
  a <- dplyr::bind_rows(lapply(names(events), function(river) {
    daily <- subset(gauges[[river]]$daily, date >= FLUX_START[1] & date <= FLUX_END[1])
    sample <- conc[conc$season == "Season 1" & conc$river == river, ]
    h <- events[[river]]
    scale <- max(sample$conc_L) / max(daily$flow_m3s, na.rm = TRUE)
    dplyr::bind_rows(
      data.frame(panel = "A", series = "daily flow", river, date = daily$date,
                 flow_m3s = daily$flow_m3s, flow_scale = scale),
      data.frame(panel = "A", series = "sample", river, date = sample$date,
                 sample_id = sample$id, depth = sample$depth, conc_L = sample$conc_L),
      data.frame(panel = "A", series = "period", river,
                 onset = storm_time_label(h$hour[1L]), end = storm_time_label(tail(h$hour, 1L)),
                 start_plot = as.numeric(h$hour[1L]), stop_plot = as.numeric(tail(h$hour, 1L) + 3600))
    )
  }))
  dplyr::bind_rows(a, flux_panel_b_data(scenarios)) |>
    dplyr::mutate(river = factor(river, c(names(events), "Total")), size_lo_um = limits[["lo"]],
                  size_hi_um = limits[["hi"]], upper_exclusive = TRUE)
}

plot_high_flow_flux <- function(data) {
  library(ggplot2)
  daily <- subset(data, series == "daily flow")
  sample <- subset(data, series == "sample")
  period <- subset(data, series == "period")
  daily$river <- droplevels(daily$river)
  totals <- subset(data, panel == "B")
  daily$time <- flux_midnight(daily$date)
  sample$time <- flux_midnight(sample$date)
  period$start <- as.POSIXct(period$start_plot, origin = "1970-01-01", tz = STORM_TZ)
  period$stop <- as.POSIXct(period$stop_plot, origin = "1970-01-01", tz = STORM_TZ)
  flow_blue <- "steelblue4"
  maroon <- "maroon"
  axis_scales <- function(d, flow_label, breaks = scales::breaks_extended(n = 3)) {
    lapply(levels(d$river), function(river) {
      k <- d$flow_scale[match(river, d$river)]
      scale_y_continuous(breaks = breaks, labels = scales::label_number(),
                         sec.axis = sec_axis(function(z) z / k, name = flow_label, breaks = breaks,
                                             labels = scales::label_number()))
    })
  }
  common <- theme_minimal(base_size = 8) +
    theme(axis.text = element_text(size = 7),
          axis.title = element_text(size = 8),
          panel.grid.minor = element_blank(),
          plot.title = element_text(face = "bold", size = 10))
  a <- ggplot() +
    geom_rect(data = period, aes(xmin = start, xmax = stop, ymin = -Inf, ymax = Inf),
              fill = "grey87") +
    geom_line(data = daily, aes(time, flow_m3s * flow_scale), colour = flow_blue, linewidth = .32) +
    geom_point(data = sample, aes(time, conc_L), colour = maroon, size = 1.05, alpha = .85) +
    ggh4x::facet_wrap2(vars(river), ncol = 1, scales = "free_y") +
    ggh4x::facetted_pos_scales(y = axis_scales(daily, "Daily flow (m\u00b3/s)")) +
    scale_y_continuous(sec.axis = dup_axis(name = "Daily flow (m\u00b3/s)")) +
    scale_x_datetime(breaks = flux_midnight(seq(FLUX_START[1], FLUX_END[1], by = "month")),
                     date_labels = "%b", timezone = STORM_TZ, expand = expansion(mult = .02)) +
    labs(title = "A   Sampling season", x = NULL, y = "Microplastics (particles/L)") +
    common + theme(strip.text = element_text(face = "bold", size = 8, margin = margin(3, 0, 3, 0)),
                   panel.spacing.y = grid::unit(2, "mm"),
                   axis.text.y.left = element_text(colour = maroon),
                   axis.title.y.left = element_text(colour = maroon),
                   axis.text.y.right = element_text(colour = flow_blue),
                   axis.title.y.right = element_text(colour = flow_blue),
                   plot.margin = margin(4, 5, 8, 4))
  headings <- totals[!duplicated(totals$group), ]
  labels <- totals
  labels$scenario_label <- sub("made before", "made\nbefore", labels$scenario_label, fixed = TRUE)
  interval_arrow <- grid::arrow(length = grid::unit(1.55, "mm"), type = "closed")
  b <- ggplot(totals, aes(y = plot_y, colour = group)) +
    geom_segment(aes(x = plot_low95_billions, xend = plot_high95_billions, yend = plot_y),
                 linewidth = .5) +
    geom_segment(data = subset(totals, high95_clipped),
                 aes(x = plot_high95_billions / 1.2, xend = plot_high95_billions, yend = plot_y),
                 linewidth = .5, arrow = interval_arrow) +
    geom_segment(data = subset(totals, low95_clipped),
                 aes(x = plot_low95_billions * 1.2, xend = plot_low95_billions, yend = plot_y),
                 linewidth = .5, arrow = interval_arrow) +
    geom_point(aes(x = particles_billions), size = 2.05) +
    geom_text(data = labels, aes(x = 8.7, y = plot_y + .19, label = scenario_label),
              inherit.aes = FALSE, hjust = 0, vjust = 0, size = 7.3, size.unit = "pt",
              lineheight = .97) +
    geom_text(data = headings, aes(x = 8.7, y = plot_y + .78, label = group),
              inherit.aes = FALSE, hjust = 0, size = 7.7, size.unit = "pt", fontface = "bold") +
    scale_colour_manual(values = c("#1D6286", "#62666B"), guide = "none") +
    scale_x_log10(breaks = c(10, 30, 100, 300, 1000), labels = scales::label_comma(),
                  limits = c(8.5, 1120), expand = expansion(0)) +
    scale_y_continuous(breaks = NULL, limits = c(.72, 11.18), expand = expansion(0)) +
    labs(title = "B   Four-river total", x = "Transport (billion particles)", y = NULL,
         caption = "Dots show estimates. Lines show 95% intervals.\nArrows mark limits beyond the axis.") +
    common + theme(panel.grid.major.y = element_blank(),
                   axis.ticks.x = element_line(colour = "grey70"),
                   axis.line.x = element_line(colour = "grey70"),
                   plot.caption = element_text(size = 7, hjust = 0, lineheight = 1.05),
                   plot.margin = margin(4, 5, 5, 5))
  patchwork::wrap_plots(patchwork::wrap_elements(full = a), patchwork::wrap_elements(full = b),
                       widths = c(.55, .45))
}

flux_cq_figure <- function(dates, rating) {
  library(ggplot2)
  d <- subset(dates, is.finite(log_conc) & is.finite(log_q))
  grid_q <- seq(min(d$log_q), max(d$log_q), length.out = 200L)
  frame <- data.frame(x = grid_q, river = factor(levels(d$river)[1L], levels(d$river)))
  X <- model.matrix(delete.response(terms(rating)), frame, contrasts.arg = rating$contrasts)
  # One common slope and the equal-river average intercept on the log scale.
  X[, colnames(X) != "x"] <- 1 / nlevels(d$river)
  center <- drop(X %*% coef(rating))
  half <- qt(.975, df.residual(rating)) * sqrt(rowSums((X %*% vcov(rating)) * X))
  fit <- data.frame(series = "pooled fit", q_plot_m3s_km2 = 10^grid_q / FLUX_KM2_PER_MI2,
                    fit_L = 10^center,
                    low95_L = 10^(center - half), high95_L = 10^(center + half))
  d$series <- "date mean"
  d$q_offset_m3s_km2 <- d$q_offset / FLUX_KM2_PER_MI2
  d$q_plot_m3s_km2 <- d$q / FLUX_KM2_PER_MI2 + d$q_offset_m3s_km2
  p <- ggplot(d, aes(q_plot_m3s_km2, conc_L)) +
    geom_ribbon(data = fit, aes(q_plot_m3s_km2, ymin = low95_L, ymax = high95_L),
                inherit.aes = FALSE, fill = "grey86") +
    geom_line(data = fit, aes(q_plot_m3s_km2, fit_L), inherit.aes = FALSE, colour = "grey30", linewidth = .55) +
    geom_point(aes(colour = river, shape = phase), size = 2.4, stroke = .85) +
    scale_colour_manual(values = c("San Lorenzo" = "#0072B2", Pajaro = "#BD5100",
                                   Salinas = "#007D5A", Carmel = "#974B89")) +
    scale_shape_manual(values = c(Before = 1, "On/after" = 17)) +
    scale_x_log10(labels = scales::label_number()) +
    scale_y_log10(labels = scales::label_number()) +
    labs(x = "Specific discharge + offset (m\u00b3/s/km\u00b2)", y = "Date-mean microplastics per L",
         colour = "River", shape = "First high flow",
         caption = sprintf("Discharge offset = %.3g m\u00b3/s/km\u00b2. Line and 95%% band use the average river intercept.",
                           d$q_offset_m3s_km2[1L])) +
    theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank(), legend.position = "bottom",
          legend.box = "vertical", plot.caption = element_text(hjust = 0, size = 7))
  list(data = dplyr::bind_rows(d, fit), plot = p)
}

run_flux_scenarios <- function(cache = "data_input/usgs",
                               blank_file = river_output_path("blank_sensitivity.csv"),
                               n_draw = 20000L, n_sim = 3000L, seed = 194713L) {
  set.seed(seed)
  samples <- read_river_samples()
  particles <- read_river_particles(samples)
  limits <- river_analysis_limits(particles)
  conc <- sample_concentrations(particles, samples, limits)
  gauges <- read_flux_gauges(cache)
  periods <- flux_periods(gauges, conc)
  dates <- flux_cq_data(conc, gauges, periods)
  post_ds <- sample_concentrations(subset(particles, !pre_ds), samples, limits)
  post_ds_dates <- flux_cq_data(post_ds, gauges, periods)
  estimates <- flux_estimates(conc, dates, periods, n_draw)
  tables <- list(flux_periods = periods$table, cq_data = dates,
                 cq_models = flux_cq_models(dates, conc, post_ds_dates),
                 cq_confounding = flux_cq_confounding(dates), flux_scenarios = estimates$table,
                 flux_curve_models = estimates$diagnostics, flux_q_support = estimates$support,
                 flux_coverage = flux_coverage_sim(estimates$base_stats, estimates$volume, n_sim),
                 flux_uncertainty_budget = flux_uncertainty_budget(estimates, blank_file, SAMPLE_VOLUME_L))
  # Generate these draws last so the existing seeded intervals stay reproducible.
  tables$flux_scenarios <- dplyr::bind_rows(tables$flux_scenarios,
                                           flux_scan_scenarios(subset(post_ds, season == "Season 1"),
                                                               estimates$volume, n_draw, limits))
  tables$flux_summary <- flux_summary(tables$flux_scenarios)
  tables$cq_timing <- flux_cq_timing(dates)
  fig5 <- flux_figure_data(gauges, periods$hours[["90"]], tables$flux_scenarios, conc, limits)
  cq <- flux_cq_figure(dates, estimates$rating)
  list(tables = tables, fig5 = list(data = fig5, plot = plot_high_flow_flux(fig5)), cq = cq)
}

if (sys.nframe() == 0L) {
  results <- run_flux_scenarios()
  output <- river_output_path("revision1")
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  for (name in names(results$tables)) {
    utils::write.csv(results$tables[[name]], file.path(output, paste0(name, ".csv")),
                     row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }
  for (key in c("fig5", "cq")) {
    stem <- if (key == "fig5") river_figure_path("main", "Fig5_high_flow_flux") else
      river_figure_path("si", "FigS_cq")
    dir.create(dirname(stem), recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(results[[key]]$data, paste0(stem, "_data.csv"),
                     row.names = FALSE, na = "", fileEncoding = "UTF-8")
    ggplot2::ggsave(paste0(stem, ".png"), results[[key]]$plot, device = ragg::agg_png,
                    width = 6.5, height = if (key == "fig5") 5 else 4.2, dpi = 300, bg = "white")
  }
}

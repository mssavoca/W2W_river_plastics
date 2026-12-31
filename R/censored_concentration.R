# Run from the repository root with Rscript R/censored_concentration.R.
source("R/river_concentrations.R", local = TRUE)

CENSORED_BOOT <- 2000L
CENSORED_PERM <- 9999L
CENSORED_PROBS <- c(p10 = .1, p25 = .25, median = .5, p75 = .75, p90 = .9, p95 = .95)

censored_data <- function(samples, limit) {
  limit <- rep_len(limit, nrow(samples))
  detected <- samples$conc_L >= limit
  list(obs = ifelse(detected, samples$conc_L, limit), detected = detected, limit = limit)
}

censored_dates <- function(samples) split(seq_len(nrow(samples)), paste(samples$river, samples$date))

censored_bootstrap <- function(dates, river, n_boot) {
  strata <- split(seq_along(dates), river)
  lapply(seq_len(n_boot), function(b) {
    selected <- unlist(lapply(strata, function(i) i[sample.int(length(i), replace = TRUE)]))
    dates[selected]
  })
}

censored_quantile <- function(x, probs, type = 7L) {
  if (!length(x)) return(rep(NA_real_, length(probs)))
  quantile(x, probs, names = FALSE, type = type)
}

censored_stats <- function(x) {
  c(mean = if (length(x)) mean(x) else NA_real_,
    setNames(censored_quantile(x, CENSORED_PROBS), names(CENSORED_PROBS)))
}

censored_risk <- function(obs, detected) {
  # Increasing time on the flipped concentration scale.
  time <- sort(unique(obs[detected]), decreasing = TRUE)
  removed <- findInterval(time, sort(obs))
  events <- tabulate(match(obs[detected], time), length(time))
  data.frame(time, risk = removed, events)
}

censored_km <- function(obs, detected, probs = CENSORED_PROBS) {
  events <- censored_risk(obs, detected)
  survival <- cumprod(1 - events$events / events$risk)
  before <- c(1, survival)[seq_along(survival)]
  mass <- before - survival
  leftover <- tail(c(1, survival), 1)
  lower_mean <- sum(events$time * mass)
  tail_limit <- min(obs)
  identified <- probs > leftover + 1e-12
  value <- vapply(probs, function(p) {
    if (p <= leftover + 1e-12) return(NA_real_)
    at <- which(leftover + cumsum(rev(mass)) >= p - 1e-12)[1]
    rev(events$time)[at]
  }, numeric(1))
  list(mean = c(lower = lower_mean, upper = lower_mean + leftover * tail_limit),
       q_lower = ifelse(identified, value, 0),
       q_upper = ifelse(identified, value, tail_limit), identified = identified,
       tail_mass = leftover)
}

censored_hc <- function(obs, detected) {
  # Helsel-Cohn interval exceedance probabilities (Lee and Helsel, 2005).
  positions <- numeric(length(obs))
  if (all(detected)) {
    positions[order(obs)] <- ppoints(obs)
    return(positions)
  }
  limits <- sort(unique(obs[!detected]))
  if (any(obs[detected] < limits[1])) limits <- c(0, limits)
  bands <- findInterval(obs, limits)
  above <- tabulate(bands[detected], length(limits))
  below <- vapply(limits, function(limit) sum(obs < limit | (obs == limit & !detected)), integer(1))
  cdf <- c(rev(cumprod(rev(below / (above + below)))), 1)
  for (j in seq_along(limits)) {
    exact <- which(detected & bands == j)
    exact <- exact[order(obs[exact])]
    missing <- which(!detected & bands == j)
    positions[exact] <- cdf[j] + diff(cdf[c(j, j + 1L)]) * seq_along(exact) / (length(exact) + 1)
    positions[missing] <- cdf[j] * seq_along(missing) / (length(missing) + 1)
  }
  positions
}

censored_ros <- function(obs, detected) {
  if (length(unique(obs[detected])) < 3L) return(NULL)
  if (all(detected)) return(obs)
  scores <- qnorm(censored_hc(obs, detected))
  fit_x <- scores[detected]
  fit_y <- log(obs[detected])
  slope <- cov(fit_x, fit_y) / var(fit_x)
  obs[!detected] <- exp(mean(fit_y) + slope * (scores[!detected] - mean(fit_x)))
  if (all(is.finite(obs))) obs else NULL
}

censored_lognormal <- function(obs, detected, start = NULL, dates = NULL) {
  if (length(unique(obs[detected])) < 2L) return(list(status = "fewer than 2 distinct detections"))
  y <- log(obs[detected])
  cut <- log(obs[!detected])
  if (is.null(start)) start <- c(mean(y) - .5, log(max(sd(y), .2)))
  objective <- function(par) {
    sigma <- exp(par[2])
    -sum(dnorm(y, par[1], sigma, log = TRUE)) - sum(pnorm(cut, par[1], sigma, log.p = TRUE))
  }
  lower <- c(-50, -8)
  upper <- c(30, 4)
  if (!is.null(dates)) {
    # Use the exact bivariate likelihood for up to two samples per river-date.
    stopifnot(length(unique(cut)) <= 1L, max(lengths(dates)) <= 2L)
    pairs <- matrix(unlist(dates[lengths(dates) == 2L]), nrow = 2L)
    n_detect <- colSums(matrix(detected[pairs], nrow = 2L))
    double <- matrix(log(obs[pairs[, n_detect == 2L]]), nrow = 2L)
    single <- pairs[, n_detect == 1L]
    mixed <- log(obs[single[detected[single]]])
    n_both_censored <- sum(n_detect == 0L)
    alone <- unlist(dates[lengths(dates) == 1L])
    y <- log(obs[alone[detected[alone]]])
    cut <- log(obs[alone[!detected[alone]]])
    pair_cut <- log(obs[which(!detected)[1]])
    objective <- function(par) {
      sigma <- exp(par[2])
      rho <- par[3]
      residual <- sqrt(1 - rho^2)
      z <- (pair_cut - par[1]) / sigma
      d1 <- (double[1, ] - par[1]) / sigma
      d2 <- (double[2, ] - par[1]) / sigma
      pair_ll <- sum(dnorm(d1, log = TRUE) + dnorm((d2 - rho * d1) / residual, log = TRUE)) -
        ncol(double) * (2 * par[2] + log(residual))
      if (length(mixed)) {
        m <- (mixed - par[1]) / sigma
        pair_ll <- pair_ll + sum(dnorm(m, log = TRUE) - par[2] + pnorm((z - rho * m) / residual, log.p = TRUE))
      }
      if (n_both_censored) pair_ll <- pair_ll + n_both_censored * log(censored_bvn(z, rho))
      -pair_ll - sum(dnorm(y, par[1], sigma, log = TRUE)) - sum(pnorm(cut, par[1], sigma, log.p = TRUE))
    }
    start <- c(start, .3)
    lower <- c(lower, 0)
    upper <- c(upper, .999)
  }
  fit <- nlminb(start, objective, lower = lower, upper = upper)
  if (fit$convergence != 0L || !is.finite(fit$objective)) return(list(status = "optimizer failed"))
  if (any(fit$par[1:2] - lower[1:2] < 1e-6 | upper[1:2] - fit$par[1:2] < 1e-6))
    return(list(status = "location or scale at optimization bound"))
  if (!is.null(dates) && fit$par[3] >= .999 - 1e-6)
    return(list(status = "date correlation at upper optimization bound"))
  sigma <- exp(fit$par[2])
  estimates <- c(mean = exp(fit$par[1] + sigma^2 / 2), median = exp(fit$par[1]))
  if (any(!is.finite(estimates))) return(list(status = "non-finite concentration estimate"))
  list(status = "ok", par = fit$par, estimate = estimates, sigma = sigma)
}

censored_bvn <- function(z, rho) {
  # Plackett's identity for two equal cutoffs. Substitution rho = sin(angle).
  p <- pnorm(z)^2
  if (rho == 0) return(p)
  p + integrate(function(angle) exp(-z^2 / (1 + sin(angle))) / (2 * pi),
                0, asin(rho), rel.tol = 1e-8, abs.tol = 0)$value
}

censored_mle_below <- function(fit, limit) {
  mu <- fit$par[1]
  sigma <- fit$sigma
  z <- (log(limit) - mu) / sigma
  log_p <- pnorm(z, log.p = TRUE)
  log_q <- log(c(.25, .5, .75)) + log_p
  c(mean = exp(mu + sigma^2 / 2 + pnorm(z - sigma, log.p = TRUE) - log_p),
    setNames(exp(mu + sigma * qnorm(log_q, log.p = TRUE)), c("p25", "median", "p75")))
}

censored_fit_draw <- function(samples, limit, dates, mixed_start = NULL, common = TRUE) {
  d <- censored_data(samples, limit)
  obs <- d$obs
  detected <- d$detected
  km <- censored_km(obs, detected)
  ros <- censored_ros(obs, detected)
  fit <- if (common) censored_lognormal(obs, detected) else list(status = "skipped")
  mixed <- if (is.null(mixed_start)) list(status = "skipped") else
    censored_lognormal(obs, detected, start = mixed_start, dates = dates)
  below <- samples$conc_L[!detected]
  recorded <- censored_stats(below)
  ros_below <- censored_stats(ros[!detected])
  mle_below <- recorded[c("mean", "p25", "median", "p75")] * NA_real_
  if (fit$status == "ok" && length(below)) mle_below <- censored_mle_below(fit, limit[1])
  replace_stats <- function(fraction) censored_stats(ifelse(detected, obs, fraction * limit))[c("mean", "median")]
  values <- c(n_below = sum(!detected), n_detected = sum(detected),
              setNames(censored_stats(samples$conc_L), paste0("recorded_", names(recorded))),
              setNames(replace_stats(0), c("zero_mean", "zero_median")),
              setNames(replace_stats(.5), c("half_mean", "half_median")),
              setNames(replace_stats(1), c("limit_mean", "limit_median")),
              setNames(km$mean, c("km_mean_lower", "km_mean_upper")),
              setNames(km$q_lower, paste0("km_lo_", names(CENSORED_PROBS))),
              setNames(km$q_upper, paste0("km_hi_", names(CENSORED_PROBS))),
              setNames(as.numeric(km$identified), paste0("km_id_", names(CENSORED_PROBS))),
              km_tail_mass = km$tail_mass,
              km_no_detections = as.integer(!any(detected)),
              ros_too_few = as.integer(length(unique(obs[detected])) < 3L),
              setNames(censored_stats(ros), paste0("ros_", names(recorded))),
              ros_over_limit = if (is.null(ros)) NA_real_ else sum(ros[!detected] > d$limit[!detected]),
              ros_high_censor = as.integer(mean(!detected) > .8),
              mle_mean = unname(fit$estimate["mean"]), mle_median = unname(fit$estimate["median"]),
              mixed_mean = unname(mixed$estimate["mean"]), mixed_median = unname(mixed$estimate["median"]),
              mixed_rho = mixed$par[3],
              setNames(recorded, paste0("below_recorded_", names(recorded))),
              setNames(ros_below, paste0("below_ros_", names(recorded))),
              setNames(mle_below, paste0("below_mle_", names(mle_below))))
  # Keep a fixed schema even when a fit or a below-limit summary is unavailable.
  missing <- c("mle_mean", "mle_median", "mixed_mean", "mixed_median", "mixed_rho",
               paste0("below_mle_", c("mean", "p25", "median", "p75")))
  values[setdiff(missing, names(values))] <- NA_real_
  list(value = values, mle = fit, mixed = mixed)
}

censored_interval <- function(x) censored_quantile(x[is.finite(x)], c(.025, .975))

censored_row <- function(limit, method, statistic, estimate, draws, note = "", upper_draws = draws) {
  data.frame(limit, method, statistic, estimate = unname(estimate),
             low95 = censored_interval(draws)[1], high95 = censored_interval(upper_draws)[2],
             n_boot_ok = sum(is.finite(draws) & is.finite(upper_draws)), note)
}

censored_km_rows <- function(limit, point, draws) {
  row <- function(statistic, key, note)
    censored_row(limit, "Reverse KM", statistic, point[key], draws[key, ], note)
  rows <- list(row("mean lower bound", "km_mean_lower", "Put unresolved KM mass at zero."),
               row("mean upper bound", "km_mean_upper", "Put unresolved KM mass at its last censoring threshold."))
  for (q in names(CENSORED_PROBS)) {
    lo <- paste0("km_lo_", q)
    hi <- paste0("km_hi_", q)
    id <- paste0("km_id_", q)
    bound <- if (point[id] == 1) "" else sprintf("Below %.8g particles/L. ", point[hi])
    note <- paste0(bound, sum(draws[id, ] == 0), "/", ncol(draws),
                   " draws with unidentified quantile. Interval uses lower and upper bootstrap endpoints.")
    rows[[length(rows) + 1L]] <- censored_row(
      limit, "Reverse KM", q, if (point[id] == 1) point[hi] else NA_real_,
      draws[lo, ], note, draws[hi, ])
  }
  bind_rows(rows)
}

censored_scenario <- function(samples, limit, label, dates, boot, common = TRUE) {
  limit <- rep_len(limit, nrow(samples))
  run <- function(clusters, start) {
    i <- unlist(clusters, use.names = FALSE)
    censored_fit_draw(samples[i, ], limit[i], relist(seq_along(i), clusters), start, common)
  }
  initial <- run(dates, NULL)
  start <- initial$mle$par
  observed <- run(dates, start)
  result <- lapply(boot, run, start = start)
  point <- observed$value
  draws <- vapply(result, function(draw) draw$value[names(point)], point)
  row <- function(method, statistic, key, note = "") {
    censored_row(label, method, statistic, point[key], draws[key, ], note)
  }
  km <- censored_km_rows(label, point, draws)
  if (sum(draws["km_no_detections", ]) > 0)
    km$note <- paste0(km$note, " ", sum(draws["km_no_detections", ]),
                      " fully censored draws retained as bounds.")
  ros_note <- sprintf(
    "%d/%d draws with fewer than 3 distinct detections. %d draws over 80%% censored. %d draws with an imputation above its limit.",
    sum(draws["ros_too_few", ]), length(boot), sum(draws["ros_high_censor", ]),
    sum(draws["ros_over_limit", ] > 0, na.rm = TRUE))
  if (point["ros_high_censor"] == 1) ros_note <- paste("Unreliable at over 80% censoring.", ros_note)
  if (isTRUE(point["ros_over_limit"] > 0))
    ros_note <- paste(sprintf("%d observed-data ROS imputations above their limits retained.", point["ros_over_limit"]), ros_note)
  ros <- bind_rows(lapply(c("mean", names(CENSORED_PROBS)), function(q)
    row("Robust ROS", q, paste0("ros_", q), ros_note)))
  if (!common) {
    summary <- bind_rows(km, ros[ros$statistic == "mean", ])
    note <- sprintf("Sample limits span %.8g to %.8g particles/L (%d distinct).",
                    min(limit), max(limit), length(unique(limit)))
    check <- bind_rows(row("Censoring", "samples below limit", "n_below", note),
                       row("Censoring", "samples at or above limit", "n_detected", note),
                       row("Robust ROS", "imputations above respective limits", "ros_over_limit"))
    return(list(summary = summary, check = check))
  }

  failed <- function(which_fit) {
    status <- vapply(result, function(x) x[[which_fit]]$status, character(1))
    failures <- table(status[status != "ok"])
    paste0(sum(failures), "/", length(boot), " failed draws",
           if (length(failures)) paste0(" (", paste(names(failures), failures, collapse = ", "), ")"), ".")
  }
  mixed_note <- paste("Marginal mean and median from the random-intercept model.",
                    failed("mixed"), sum(draws["mixed_rho", ] < 1e-6, na.rm = TRUE),
                    "successful draws on the zero date-variance boundary.")
  if (observed$mixed$status != "ok") mixed_note <- paste(observed$mixed$status, mixed_note)
  parametric <- bind_rows(lapply(c("mean", "median"), function(q) bind_rows(
    row("Log-normal MLE", q, paste0("mle_", q), failed("mle")),
    row("Log-normal MLE with date effect", q, paste0("mixed_", q), mixed_note))))
  substitution <- c(zero = "Substitute zero", half = "Substitute half limit", limit = "Substitute limit")
  sub <- bind_rows(lapply(names(substitution), function(key) bind_rows(lapply(c("mean", "median"), function(q)
    row(substitution[[key]], q, paste0(key, "_", q))))))
  recorded <- bind_rows(lapply(c("mean", "median"), function(q) row("Recorded counts", q, paste0("recorded_", q))))
  summary <- bind_rows(recorded, sub, km, ros, parametric)

  d <- censored_data(samples, limit)
  fit <- observed$mle
  descriptive <- function(method, statistic, estimate, note = "")
    censored_row(label, method, statistic, estimate, numeric(), note)
  check <- list(row("Censoring", "samples below limit", "n_below"),
                row("Censoring", "samples at or above limit", "n_detected"),
                row("Reverse KM", "unresolved lower-tail mass", "km_tail_mass"),
                row("Robust ROS", "imputations above respective limits", "ros_over_limit"),
                row("Log-normal MLE with date effect", "date ICC on log scale", "mixed_rho", mixed_note))
  if (fit$status == "ok") {
    detected <- sort(d$obs[d$detected])
    n <- length(detected)
    log_survival <- function(y) plnorm(y, fit$par[1], fit$sigma, lower.tail = FALSE, log.p = TRUE)
    cut <- log_survival(limit[1])
    conditional_cdf <- -expm1(log_survival(detected) - cut)
    ranks <- seq_len(n)
    ks <- max(ranks / n - conditional_cdf, conditional_cdf - (ranks - 1) / n)
    check <- c(check, list(
      descriptive("Log-normal MLE", "log scale SD", fit$sigma),
      descriptive("Log-normal MLE", "fitted fraction below limit", -expm1(cut)),
      descriptive("Detected tail fit", "conditional KS distance", ks,
                  "Conditional on detection. Descriptive because parameters were fitted and dates are clustered.")))
    probs <- c(p25 = .25, median = .5, p75 = .75)
    fitted <- qlnorm(log1p(-probs) + cut, fit$par[1], fit$sigma, lower.tail = FALSE, log.p = TRUE)
    for (q in names(probs)) {
      check <- c(check, list(
        descriptive("Detected values", q, censored_quantile(detected, probs[q])),
        descriptive("Detected tail fit", q, fitted[q], "Log-normal quantile conditional on detection.")))
    }
  }
  for (q in c("mean", "p25", "median", "p75")) {
    check <- c(check, list(row("Recorded below limit", q, paste0("below_recorded_", q)),
                          row("ROS below limit", q, paste0("below_ros_", q)),
                          row("MLE below limit", q, paste0("below_mle_", q), "Log-normal conditional on being below the limit.")))
    for (method in c("ros", "mle")) {
      model <- paste0("below_", method, "_", q)
      record <- paste0("below_recorded_", q)
      check <- c(check, list(censored_row(label, paste(toupper(method), "minus recorded below limit"), q,
                                         point[model] - point[record], draws[model, ] - draws[record, ])))
    }
  }
  list(summary = summary, check = bind_rows(check))
}

censored_groups <- function(samples, limit, n_boot) {
  groups <- c(unname(split(samples, samples$river)), unname(split(samples, list(samples$river, samples$depth))))
  bind_rows(lapply(groups, function(s) {
    d <- censored_data(s, limit)
    dates <- censored_dates(s)
    boot <- censored_bootstrap(dates, rep(s$river[1], length(dates)), n_boot)
    detect_boot <- vapply(boot, function(i) mean(d$detected[unlist(i)]), numeric(1))
    ci <- censored_interval(100 * detect_boot)
    depth <- if (length(unique(s$depth)) == 1L) s$depth[1] else "all"
    median <- censored_km(d$obs, d$detected, c(median = .5))
    ros <- NULL
    ros_boot <- matrix(numeric(), 2, 0)
    if (depth == "all") ros <- censored_ros(d$obs, d$detected)
    if (!is.null(ros)) {
      ros_boot <- vapply(boot, function(i) {
        i <- unlist(i)
        censored_stats(censored_ros(d$obs[i], d$detected[i]))[c("mean", "median")]
      }, numeric(2))
    }
    detect_note <- if (length(dates) < 2L) "Too few dates for an interval." else
      if (diff(ci) == 0) "Date bootstrap interval is degenerate." else "Percentile interval from river-date resampling."
    ros_note <- if (depth != "all") "" else if (is.null(ros)) "Fewer than 3 distinct detections." else
      if (mean(!d$detected) > .8) "Unreliable at over 80% censoring." else "At least 3 distinct detections in the observed data."
    ros_ok <- if (is.null(ros)) NA_integer_ else sum(is.finite(ros_boot[1, ]))
    mean_ci <- censored_interval(ros_boot[1, ])
    median_ci <- censored_interval(ros_boot[2, ])
    data.frame(river = s$river[1], depth, limit, n_dates = length(dates), n = nrow(s),
               n_detected = sum(d$detected), percent_detected = 100 * mean(d$detected),
               percent_low95 = if (length(dates) > 1L) ci[1] else NA_real_,
               percent_high95 = if (length(dates) > 1L) ci[2] else NA_real_, detection_note = detect_note,
               km_median = if (median$identified) unname(median$q_upper) else NA_real_,
               km_median_upper_bound = if (median$identified) NA_real_ else unname(median$q_upper),
               ros_mean = unname(censored_stats(ros)["mean"]), ros_mean_low95 = mean_ci[1],
               ros_mean_high95 = mean_ci[2], ros_median = unname(censored_stats(ros)["median"]),
               ros_median_low95 = median_ci[1], ros_median_high95 = median_ci[2],
               ros_n_boot_ok = ros_ok, ros_n_boot_failed = n_boot - ros_ok,
               ros_n_above_limit = if (is.null(ros)) NA_integer_ else sum(ros[!d$detected] > limit),
               ros_note)
  }))
}

censored_peto_scores <- function(obs, detected) {
  event <- censored_risk(obs, detected)
  weight <- cumprod(c(1, 1 - event$events / event$risk))[seq_len(nrow(event))]
  expected <- as.vector(outer(obs, event$time, "<=") %*% (weight * event$events / event$risk))
  observed <- numeric(length(obs))
  observed[detected] <- weight[match(obs[detected], event$time)]
  observed - expected
}

censored_comparisons <- function(samples, limit, dates, n_perm) {
  get_labels <- function(column) as.character(samples[[column]][vapply(dates, head, integer(1), n = 1L)])
  river <- get_labels("river")
  season <- get_labels("season")
  score <- function(s) {
    d <- censored_data(s, limit)
    censored_peto_scores(d$obs, d$detected)
  }
  result <- function(comparison, statistic, draws, n_samples, n_dates, note) {
    extreme <- sum(draws >= statistic - 1e-12)
    data.frame(comparison, method = "Peto-Peto weighted rank scores", limit,
               statistic, n_samples, n_dates, n_permutations = length(draws), n_as_extreme = extreme,
               p = (extreme + 1) / (length(draws) + 1), note)
  }
  all_scores <- score(samples)
  totals <- vapply(dates, function(i) sum(all_scores[i]), numeric(1))
  omnibus <- function(labels, strata, comparison, note) {
    strata <- split(seq_along(labels), strata)
    statistic <- function(g) {
      g <- factor(g, levels = unique(labels))
      sum(rowsum(totals, g)^2 / rowsum(lengths(dates), g))
    }
    draws <- replicate(n_perm, {
      permuted <- labels
      for (i in strata) permuted[i] <- labels[i[sample.int(length(i))]]
      statistic(permuted)
    })
    result(comparison, statistic(labels), draws, nrow(samples), length(dates), note)
  }
  pairs <- dates[vapply(dates, function(i) length(i) == 2L && length(unique(samples$depth[i])) == 2L, logical(1))]
  i <- unlist(pairs, use.names = FALSE)
  pair_score <- score(samples[i, ])
  surface <- samples$depth[i] == "surface"
  delta <- pair_score[surface] - pair_score[!surface]
  draws <- replicate(n_perm, abs(sum(delta * sample(c(-1, 1), length(delta), replace = TRUE))))
  bind_rows(
    omnibus(river, season, "rivers", "Omnibus. Whole river-dates relabeled within season."),
    omnibus(season, river, "seasons", "Whole river-dates relabeled within river."),
    result("depths", abs(sum(delta)), draws, length(i), length(pairs),
           "Surface/subsurface labels swapped within complete river-date pairs."))
}

run_censored_concentration <- function(out = river_output_path("revision2"),
                                       n_boot = CENSORED_BOOT, n_perm = CENSORED_PERM) {
  river_check_output(out)
  set.seed(20040329L)
  inputs <- read_river_concentration_bases()
  samples <- inputs$main$samples
  blanks <- filter(inputs$blank_inventory, used, in_main_basis)
  field <- blanks$plastic_count_main[blanks$type == "field blank"]
  lab <- blanks$plastic_count_main[blanks$type == "lab blank"]
  mda <- read.csv(river_output_path("revision1", "blank_mda.csv"))
  mda <- mda[mda$blank_type == "field blank" | (mda$blank_type == "lab blank" & mda$n_excluded == 0), ]
  mda <- mda[order(mda$blank_type, mda$n_excluded), ]
  n_highest <- sum(field == max(field))
  counts <- list(field, field[field < max(field)], lab)
  stopifnot(identical(as.integer(mda$n_excluded), c(0L, n_highest, 0L)),
            all(mda$n_blanks == lengths(counts)),
            isTRUE(all.equal(mda$mean_count, vapply(counts, mean, numeric(1)))),
            isTRUE(all.equal(mda$sd_count, vapply(counts, sd, numeric(1)))))
  reduced_label <- switch(as.character(n_highest),
                          "1" = "Field blank MDA excluding highest",
                          "2" = "Field blank MDA excluding two highest",
                          sprintf("Field blank MDA excluding %d tied highest", n_highest))
  limits <- setNames(mda$mda_count / SAMPLE_VOLUME_L,
                    c("Field blank MDA", reduced_label, "Laboratory blank MDA"))
  dates <- censored_dates(samples)
  first <- vapply(dates, head, integer(1), n = 1L)
  boot <- censored_bootstrap(dates, samples$river[first], n_boot)
  all_limits <- c(as.list(limits), list("Field blank MDA scaled by aliquot factor" = limits[1] * samples$aliquot_factor))
  scenarios <- lapply(names(all_limits), function(label) {
    censored_scenario(samples, all_limits[[label]], label, dates, boot, common = label %in% names(limits))
  })
  # Blank counts used in MDA are observed counts in the main analysis window.
  props <- read_river_records() |>
    filter(sample_type %in% RIVER_BLANK_TYPES) |>
    summarise(n_records = n(), props = paste(sort(unique(sample_prop), na.last = TRUE), collapse = " | "),
              whole = all(!is.na(sample_prop) & sample_prop == 1), .by = sample_type)
  blank_check <- bind_rows(lapply(seq_len(nrow(props)), function(i)
    censored_row(props$sample_type[i], "Blank audit", "all sample_prop equal to one",
                 as.numeric(props$whole[i]), numeric(),
                 sprintf("%d blanks used in MDA. %d particle-file records audited. sample_prop values: %s.",
                         sum(blanks$type == props$sample_type[i]), props$n_records[i], props$props[i]))))
  limit_check <- bind_rows(lapply(names(limits), function(label)
    censored_row(label, "Censoring", "limit particles/L", limits[label], numeric())))
  tables <- list(summary = bind_rows(lapply(scenarios, "[[", "summary")),
                 groups = censored_groups(samples, unname(limits[1]), n_boot),
                 comparisons = censored_comparisons(samples, unname(limits[1]), dates, n_perm),
                 check = bind_rows(limit_check, blank_check, lapply(scenarios, "[[", "check")))
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  for (name in names(tables)) readr::write_csv(tables[[name]], file.path(out, paste0("censored_", name, ".csv")))
  invisible(tables)
}

if (sys.nframe() == 0L) {
  elapsed <- system.time(run_censored_concentration())[["elapsed"]]
  cat(sprintf("Censored concentration analysis completed in %.1f seconds.\n", elapsed))
}

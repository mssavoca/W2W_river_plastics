flux_test_root <- normalizePath(testthat::test_path("../.."))
flux_test_env <- environment()
withr::with_dir(flux_test_root, {
  sys.source("R/flux_scenarios.R", envir = flux_test_env)
})

testthat::test_that("the first qualifying event requires 13 high and 24 low hours", {
  x <- c(rep(2, 12), NA, rep(2, 13),
         rep(1, 23), 2, rep(1, 12), NA, rep(1, 12), 2, rep(0, 24))
  testthat::expect_equal(first_flux_period(x, 1), c(start = 14, end = 76, closed = 1))
  testthat::expect_equal(first_flux_period(c(rep(2, 13), rep(1, 24)), 1),
                         c(start = 1, end = 13, closed = 1))
  testthat::expect_equal(first_flux_period(c(rep(2, 13), rep(1, 23)), 1),
                         c(start = 1, end = 36, closed = 0))
  testthat::expect_true(is.na(first_flux_period(c(rep(2, 12), NA, 2), 1)[["start"]]))
})

testthat::test_that("the observed periods reproduce Pacific endpoints and hourly volumes", {
  gauges <- withr::with_dir(flux_test_root, read_flux_gauges("data_input/usgs"))
  no_samples <- data.frame(river = character(), date = as.Date(character()))
  periods <- flux_periods(gauges, no_samples)
  p90 <- subset(periods$table, percentile == "90" & season == "Season 1")
  testthat::expect_equal(p90$onset, c("2023-12-29T23:00:00-0800", "2024-01-23T07:00:00-0800",
                                    "2024-02-04T16:00:00-0800", "2024-02-04T05:00:00-0800"))
  testthat::expect_equal(p90$end, c("2023-12-30T19:00:00-0800", "2024-01-25T03:00:00-0800",
                                  "2024-02-17T08:00:00-0800", "2024-03-17T03:00:00-0700"))
  testthat::expect_equal(p90$hours, c(21, 45, 305, 1006))
  testthat::expect_equal(p90$season_hours_filled[p90$river == "Salinas"], 819)
  testthat::expect_true(all(p90$hours_missing == 0))
  for (i in seq_len(nrow(p90))) {
    h <- periods$hours[["90"]][[p90$river[i]]]
    testthat::expect_equal(p90$volume_L[i], sum(h$flow_m3s) * 3600 * 1000)
    testthat::expect_equal(p90$season_discharge_share[i], p90$volume_L[i] / p90$season_volume_L[i])
  }
})

testthat::test_that("the arithmetic point uses samples and totals use paired draws", {
  samples <- list(A = data.frame(date = as.Date("2024-01-01") + c(0, 0, 1), conc_L = c(2, 4, 9)),
                  B = data.frame(date = as.Date("2024-01-01") + c(0, 1), conc_L = c(5, 3)))
  volume <- c(A = 10, B = 25)
  point <- flux_centers(samples) * volume
  draws <- cbind(A = seq_len(100), B = rev(seq_len(100)))
  out <- flux_scenario("test", "90", volume, point, draws, "test")
  testthat::expect_equal(out$particles, c(50, 100, 150))
  testthat::expect_equal(out$volume_L, c(10, 25, 35))
  testthat::expect_equal(out$mean_conc_L[3L], 150 / 35)
  testthat::expect_equal(out$probability_first[1:2], c(.5, .5))
  testthat::expect_equal(out$low95[3L], 101)
  testthat::expect_equal(out$high95[3L], 101)
})

testthat::test_that("a single event date borrows pooled variance and draws use a common sigma", {
  stats <- flux_pooled_stats(list(A = exp(c(0, 2, 4)), B = exp(c(3, 5))))
  event <- flux_pooled_stats(list(A = exp(1), B = exp(2)))
  testthat::expect_equal(stats$ss, 10)
  testthat::expect_equal(stats$df, 3)
  set.seed(139)
  draws <- flux_lognormal(event, stats, 1000L)
  set.seed(139)
  variance <- 10 / rchisq(1000, 3)
  z <- matrix(rnorm(2000), ncol = 2)
  expected_log <- cbind(1 + variance / 2 + sqrt(variance) * z[, 1],
                        2 + variance / 2 + sqrt(variance) * z[, 2])
  testthat::expect_equal(unname(draws), exp(expected_log))
  testthat::expect_true(all(matrixStats::colQuantiles(draws, probs = .025) <
                               matrixStats::colQuantiles(draws, probs = .975)))
})

testthat::test_that("a discharge offset includes the zero date and leaves the unshifted option available", {
  testthat::expect_equal(flux_log_q(c(0, .02), .01), log10(c(.01, .03)))
  testthat::expect_equal(flux_log_q(.02, 0), log10(.02))
})

testthat::test_that("aliquot draws preserve sample-based concentration and a census is constant", {
  set.seed(481)
  census <- data.frame(n_window = 10, aliquot_factor = 1)
  aliquot <- data.frame(n_window = 10, aliquot_factor = 4)
  testthat::expect_equal(flux_aliquot_draws(census, 10L, 200), rep(.05, 10L))
  draws <- flux_aliquot_draws(aliquot, 20000L, 200)
  testthat::expect_equal(mean(draws), .2, tolerance = .005)
  testthat::expect_equal(var(draws), 40 * .25 * .75 * (.02)^2, tolerance = .0001)
})

testthat::test_that("the scan sensitivity refits the variance pool after omitting the Carmel date", {
  rivers <- names(FLUX_AREA_MI2)
  conc <- data.frame(river = rep(rivers, each = 3),
                     date = rep(as.Date("2023-12-07") + c(0, 1, 2), 4),
                     conc_L = rep(c(9, 1, 2), 4))
  volume <- setNames(c(10, 20, 30, 40), rivers)
  set.seed(42)
  out <- flux_scan_scenarios(conc, volume, 200L)
  testthat::expect_equal(out$particles, c(40, 80, 120, 160, 400, 40, 80, 120, 60, 300))
  testthat::expect_equal(out$variance_pool_df, rep(c(8, 7), each = 5))
  testthat::expect_true(all(out$low95 < out$high95))
})

testthat::test_that("the summary keeps full precision and uses only the specified range rows", {
  scenarios <- data.frame(
    scenario = c(rep("a: season 1 constant", 4), "b: Carmel Dec 7 omitted",
                 "c: event or nearest date", "d: rating curve capped", "e: supply limited",
                 "d: rating curve uncapped", "p90 constant, scans before density separation excluded"),
    percentile = c("90", "85", "95", "previous window", rep("90", 6)),
    value = c(40.123, 64.56, 50.789, 4, 18.456, 14.123, 24.567, 30.012, 100, 1)
  )
  input <- dplyr::bind_rows(lapply(seq_len(nrow(scenarios)), function(i) {
    value <- scenarios$value[i] * 1e9
    data.frame(scenarios[i, c("scenario", "percentile")],
               river = c(names(FLUX_AREA_MI2), "Total"),
               particles = value * c(rep(.25, 4), 1), low95 = value / 2, high95 = value * 2,
               row.names = NULL)
  }))
  out <- flux_summary(input)
  testthat::expect_equal(nrow(out), nrow(scenarios))
  testthat::expect_equal(out$total_billions_unrounded, scenarios$value)
  testthat::expect_equal(out$total_low95_billions_unrounded, scenarios$value / 2)
  testthat::expect_equal(out$total_high95_billions_unrounded, scenarios$value * 2)
  testthat::expect_equal(out$san_lorenzo_billions, signif(scenarios$value / 4, 2))
  testthat::expect_equal(unique(out$p90_a_to_e_min_total_billions_unrounded), 14.123)
  testthat::expect_equal(unique(out$p90_a_to_e_max_total_billions_unrounded), 40.123)
  testthat::expect_equal(unique(out$p85_to_p95_min_total_billions_unrounded), 40.123)
  testthat::expect_equal(unique(out$p85_to_p95_max_total_billions_unrounded), 64.56)
})

testthat::test_that("the flux figure shows the nine selected totals and records clipping", {
  totals <- data.frame(
    scenario = c(rep("a: season 1 constant", 4), "b: Carmel Dec 7 omitted",
                 "c: event or nearest date", "d: rating curve capped", "e: supply limited",
                 "d: rating curve uncapped", "p90 constant, scans before density separation excluded"),
    percentile = c("90", "85", "95", "previous window", rep("90", 6)),
    river = "Total", particles = (10:19) * 1e9, low95 = 8e9, high95 = 1200e9
  )
  rows <- flux_panel_b_data(totals)
  testthat::expect_equal(nrow(rows), 9)
  testthat::expect_equal(rows$percentile, c(rep("90", 6), "85", "95", "previous window"))
  testthat::expect_equal(rows$particles_billions[rows$scenario_label == "Rating curve"], 16)
  testthat::expect_true(all(rows$low95_billions == 8 & rows$high95_billions == 1200))
  testthat::expect_true(all(rows$low95_clipped & rows$high95_clipped))
  testthat::expect_true(all(rows$plot_low95_billions == 10 & rows$plot_high95_billions == 1000))
})

testthat::test_that("the timing check returns the daily-mean slope when flow is constant within days", {
  set.seed(1)
  d <- data.frame(river = rep(c("A", "B"), each = 6), q = rep(10^seq(-2, 0, length.out = 6), 2), q_offset = 0)
  d$q_hour_min <- d$q_hour_max <- d$q
  d$log_q <- log10(d$q)
  d$log_conc <- ifelse(d$river == "A", 0.2, -0.4) - 0.3 * d$log_q + rnorm(12, sd = 0.01)
  out <- flux_cq_timing(d, 5L)
  testthat::expect_equal(c(out$b_min, out$b_max), rep(out$b_daily_mean, 2))
  testthat::expect_equal(out$max_hourly_ratio, 1)
  testthat::expect_equal(out$b_daily_mean, -0.3, tolerance = 0.1)
  d$q_hour_max <- 3 * d$q
  wide <- flux_cq_timing(d, 20L)
  testthat::expect_lt(wide$b_min, wide$b_max)
  testthat::expect_equal(wide$max_hourly_ratio, 3)
})

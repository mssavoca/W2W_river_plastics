storm_test_root <- normalizePath(testthat::test_path("../.."))
storm_test_env <- environment()
withr::with_dir(storm_test_root, {
  sys.source("R/mp_risk_utils.R", envir = storm_test_env)
  sys.source("R/river_data.R", envir = storm_test_env)
  sys.source("R/storm_flux.R", envir = storm_test_env)
})

storm_test_results <- withr::with_dir(storm_test_root, {
  samples <- read_river_samples()
  storm_flux_results(samples, read_river_particles(samples))
})

testthat::test_that("the seeded main flux and total interval reproduce Figure 5", {
  main <- subset(storm_test_results$tables$flux, basis == "MAIN")
  testthat::expect_equal(round(main$particles / 1e9, 1), c(2.3, 4.6, 9.8, 13.9, 30.6))
  testthat::expect_equal(round(c(main$low95_particles[5], main$high95_particles[5]) / 1e9, 1), c(13.8, 52.2))
})

testthat::test_that("the seeded RAW flux and total interval reproduce Figure S10", {
  raw <- subset(storm_test_results$tables$flux, basis == "RAW")
  testthat::expect_identical(raw$river, c("San Lorenzo", "Pajaro", "Salinas", "Carmel", "Total"))
  testthat::expect_equal(round(raw$particles[1:4] / 1e9, 2), c(4.40, 4.72, 14.88, 7.24))
  testthat::expect_equal(round(raw$particles[5] / 1e9, 1), 31.2)
  testthat::expect_equal(round(c(raw$low95_particles[5], raw$high95_particles[5]) / 1e9, 1),
                         c(16.5, 48.3))
  testthat::expect_equal(raw$n_samples, c(8, 8, 10, 9, 35))
  testthat::expect_equal(raw$n_dates, c(4, 4, 5, 5, 18))
  testthat::expect_true(all(raw$bootstrap_replicates == 10000L))
})

testthat::test_that("vectorized resampling keeps all samples from a date together", {
  samples <- data.frame(date = as.Date("2024-01-01") + c(0, 1, 1, 2, 2),
                        conc_L = c(1, 2, 3, 5, 8))
  by_date <- split(samples$conc_L, samples$date)
  reference <- withr::with_seed(123, replicate(100, {
    draw <- sample.int(3L, size = 3L, replace = TRUE)
    mean(unlist(by_date[draw], use.names = FALSE))
  }))
  actual <- withr::with_seed(123, storm_boot_mean(storm_date_clusters(samples), 100L))
  testthat::expect_equal(actual, reference)
  for (k in 4:5) {
    patterns <- storm_bootstrap_patterns(k)
    testthat::expect_true(all(rowSums(patterns$counts) == k))
    testthat::expect_equal(sum(patterns$multiplicity), k^k)
  }
})

testthat::test_that("hourly coverage uses the full inclusive local window", {
  window <- data.frame(river = "Test", start = as.Date("2024-01-01"), end = as.Date("2024-01-01"))
  unit <- data.frame(time = as.POSIXct("2024-01-01 09:00:00", tz = "UTC") + c(0, 900, 7200),
                     flow_m3s = c(2, 4, 10))
  hourly <- storm_hourly(unit, window)
  testthat::expect_equal(nrow(hourly), 24L)
  testthat::expect_equal(storm_time_label(hourly$hour[c(1, 24)]),
                         c("2024-01-01T00:00:00-0800", "2024-01-01T23:00:00-0800"))
  testthat::expect_equal(unname(hourly$flow_m3s[1:4]), c(NA, 3, NA, 10))
  testthat::expect_equal(sum(hourly$volume_L, na.rm = TRUE), 13 * 3600 * 1000)
  testthat::expect_equal(hourly$segment[2:4], c(1, 2, 2))

  coverage <- storm_test_results$tables$flux_coverage
  raw <- subset(coverage, basis == "RAW")
  testthat::expect_equal(raw$expected_hours, c(408, 360, 408, 504))
  testthat::expect_equal(raw$available_hours, c(408, 360, 408, 503))
  testthat::expect_equal(raw$partial_hours, c(0, 0, 2, 56))
  gap <- subset(coverage, missing_hours > 0L)
  testthat::expect_equal(gap$missing_local_hours, rep("2024-02-08T20:00:00-0800", 2))
  testthat::expect_equal(gap$neighbour_max_m3s, rep(1020 * 0.0283168, 2))
  testthat::expect_equal(round(gap$missing_bound_particles / 1e6, 2), c(44.60, 23.22))
  testthat::expect_equal(round(gap$missing_bound_pct_of_total, 3), c(0.146, 0.074))
})

testthat::test_that("strict threshold runs and in-window samples reveal timing differences", {
  run <- storm_first_run(c(rep(TRUE, 12), NA, rep(TRUE, 13)), 13L)
  testthat::expect_equal(run$first, 14)
  testthat::expect_equal(run$duration, 13L)
  testthat::expect_true(is.na(storm_first_run(rep(TRUE, 12), 13L)$first))

  check <- subset(storm_test_results$tables$storm_window_check, basis == "MAIN")
  testthat::expect_equal(check$hours_above_p90, c(21, 55, 272, 301))
  testthat::expect_equal(check$first_hour_from_start_hours, c(143, 175, 136, 221))
  testthat::expect_equal(check$first_daily_from_start_days, c(6L, 6L, 6L, 9L))
  timing <- storm_test_results$tables$flux_concentration_timing
  sampled <- subset(timing, inside_window)
  testthat::expect_equal(as.character(sampled$sample_date),
                         rep(c("2024-01-23", "2024-02-05", "2024-02-06"), 2))
  testthat::expect_equal(sampled$in_window_n_samples, rep(2L, 6))
  testthat::expect_equal(round(sampled$in_window_flux_particles / 1e9, 2),
                         c(12.33, 4.18, 2.51, 13.41, 4.79, 3.08))
  testthat::expect_true(all(is.na(timing$in_window_flux_particles[timing$river == "San Lorenzo"])))
})

testthat::test_that("interval sensitivity reports observed cluster designs and coverage", {
  methods <- storm_test_results$tables$flux_ci_methods
  sim <- subset(methods, record == "simulation")
  testthat::expect_equal(nrow(sim), 18L)
  testthat::expect_setequal(sim$sim_samples_per_date, c("2/2/2/2", "2/2/2/2/2", "1/2/2/2/2"))
  testthat::expect_true(all(sim$sim_n == 10000L))
  testthat::expect_true(all(sim$sim_coverage > 0 & sim$sim_coverage < 1))
  testthat::expect_equal(sim$sim_mc_se, sqrt(sim$sim_coverage * (1 - sim$sim_coverage) / 10000))
  testthat::expect_true(max(subset(sim, method == storm_method[["percentile"]])$sim_coverage) < 0.7)
  testthat::expect_true(min(subset(sim, method == storm_method[["lognormal"]])$sim_coverage) > 0.9)
})

testthat::test_that("figure data preserve the size basis and recover the flux table", {
  figures <- storm_test_results$figures
  testthat::expect_equal(unique(figures$MAIN[c("size_lo_um", "size_hi_um", "upper_exclusive")]),
                         data.frame(size_lo_um = 115, size_hi_um = 480, upper_exclusive = TRUE))
  testthat::expect_equal(unique(figures$RAW[c("size_lo_um", "size_hi_um", "upper_exclusive")]),
                         data.frame(size_lo_um = 50, size_hi_um = 500, upper_exclusive = FALSE))
  for (which_basis in names(figures)) {
    data <- subset(figures[[which_basis]], panel == "B")
    tab <- subset(storm_test_results$tables$flux, basis == which_basis & river != "Total")
    for (i in seq_len(nrow(tab))) {
      last <- tail(subset(data, river == tab$river[i]), 1)
      testthat::expect_equal(last$cumulative_particles, tab$particles[i])
      testthat::expect_equal(last$cumulative_low95_particles, tab$low95_particles[i])
      testthat::expect_equal(last$cumulative_high95_particles, tab$high95_particles[i])
    }
    testthat::expect_equal(sum(is.na(data$hourly_particles)), 1L)
    testthat::expect_equal(sum(data$n_readings), 6625L)
  }
})

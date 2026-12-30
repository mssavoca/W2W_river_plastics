season_test_root <- normalizePath(testthat::test_path("../.."))
season_test_env <- environment()
withr::with_dir(season_test_root, {
  sys.source("R/flux_season.R", envir = season_test_env)
  season_test <- run_flux_season(n_draw = 256L, n_sim = 40L)$tables
})

testthat::test_that("Pacific November–May hourly volumes reconcile to the reference", {
  gauges <- withr::with_dir(season_test_root, read_flux_gauges("data_input/usgs"))
  reference <- withr::with_dir(season_test_root, read.csv("data_output/manuscript/revision1/flux_periods.csv"))
  v <- season_test$flux_season_volume
  testthat::expect_equal(v$n_hours, rep(c(5112, 5088), each = 5))
  testthat::expect_equal(v$hours_filled[v$river == "Salinas"], c(819, 1234))
  for (s in seq_along(FLUX_START)) {
    rows <- subset(v, season == paste("Season", s) & river != "Total")
    ref <- subset(reference, season == paste("Season", s) & percentile == "90")
    ref <- ref[match(rows$river, ref$river), ]
    testthat::expect_equal(rows$volume_L, ref$volume_L / ref$season_discharge_share, tolerance = 1e-12)
    for (i in seq_len(nrow(rows))) {
      h <- gauges[[rows$river[i]]]$hourly[[s]]
      testthat::expect_equal(h$hour[1], flux_midnight(FLUX_START[s]))
      testthat::expect_equal(tail(h$hour, 1) + 3600, flux_midnight(FLUX_END[s] + 1L))
      testthat::expect_equal(rows$volume_L[i], sum(h$flow_m3s) * 3600 * 1000)
      testthat::expect_equal(rows$volume_share_above_sampled_daily[i],
                             sum(h$volume_L[h$flow_m3s > rows$highest_sampled_daily_m3s[i]]) / sum(h$volume_L))
    }
  }
})

testthat::test_that("interpolation weights integrate a toy hydrograph and hold both endpoints", {
  hour <- as.POSIXct("2024-01-01 12:00:00", tz = STORM_TZ) + 3600 * (-1:3)
  volume <- 1:5
  weights <- flux_season_interp_weights(hour, volume, hour[c(2, 4)])
  testthat::expect_equal(weights, c(4.5, 10.5))
  testthat::expect_equal(sum(weights * c(2, 6)), sum(volume * c(2, 2, 4, 6, 6)))
  testthat::expect_equal(flux_season_interp_weights(hour, volume, hour[2]), sum(volume))
  hour <- hour[2] + c(-1, 0, 12, 24, 25) * 3600
  samples <- list(A = data.frame(date = as.Date("2024-01-01") + 0:1, conc_L = c(2, 6)))
  hydrograph <- list(A = data.frame(hour = hour - 1800, volume_L = volume))
  interp <- flux_season_interpolated(samples, hydrograph, cbind(A = c(2, 4, 8)))
  testthat::expect_equal(interp$particles, c(A = 72))
  testthat::expect_equal(interp$draws, cbind(A = c(36, 72, 144)))
})

testthat::test_that("family ranges include constant concentration and stay within each family", {
  toy <- data.frame(family = c("concentration", "concentration", "treatment", "treatment", "season"),
                    scenario = c("Constant concentration", "Curve", "Blank", "Recovery", "Season 2"),
                    river = "Total", particles = c(10, 18, 7, 23, 4), low95 = NA_real_, high95 = NA_real_)
  summary <- flux_season_summary(toy)
  testthat::expect_equal(summary$family_min_particles, c(10, 10, 7, 7, 4))
  testthat::expect_equal(summary$family_max_particles, c(18, 18, 23, 23, 4))
  testthat::expect_equal(summary$concentration_min_particles, rep(10, 5))
  testthat::expect_equal(summary$concentration_max_particles, rep(18, 5))
  testthat::expect_equal(as.integer(table(season_test$flux_season_summary$family)), c(7L, 1L, 5L))
})

testthat::test_that("leaving out early scans lowers every scenario and matches the constant-concentration row", {
  early <- season_test$flux_season_without_early_scans
  testthat::expect_equal(nrow(early), 20L)
  testthat::expect_true(all(early$particles_without_early_scans <= early$particles_all_scans * (1 + 1e-9)))
  main <- subset(season_test$flux_season, scenario == "Without scans before density separation")
  testthat::expect_equal(subset(early, scenario == "Constant concentration")$particles_without_early_scans, main$particles)
})

testthat::test_that("each scenario total sums the rivers and uses their combined volume and area", {
  scenarios <- season_test$flux_season
  for (rows in split(scenarios, scenarios$scenario)) {
    total <- subset(rows, river == "Total")
    individual <- subset(rows, river != "Total")
    testthat::expect_equal(nrow(individual), 4L)
    testthat::expect_equal(total$particles, sum(individual$particles))
    testthat::expect_equal(total$volume_L, sum(individual$volume_L))
    testthat::expect_equal(total$drainage_area_km2, sum(individual$drainage_area_km2))
    testthat::expect_equal(total$flow_weighted_conc_L, total$particles / total$volume_L)
    testthat::expect_equal(total$particles_per_km2, total$particles / total$drainage_area_km2)
  }
})

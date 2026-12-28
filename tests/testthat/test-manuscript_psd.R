old_psd_dir <- setwd(testthat::test_path("../.."))
withr::defer(setwd(old_psd_dir), testthat::teardown_env())
source("R/manuscript_psd.R", local = TRUE)

psd_samples <- read_river_samples()
psd_particles <- read_river_particles(psd_samples)
psd_groups <- c(setNames(list(psd_particles), PSD_POOLED), split(psd_particles, psd_particles$river))

testthat::test_that("the forced legacy window recovers the reference differential fit and Q", {
  legacy <- c(lo = 100, hi = 500)
  fits <- psd_fit_groups(psd_groups, "length_um", psd_length_windows(legacy))
  headline <- filter(fits, river == PSD_POOLED, shape == "all")
  testthat::expect_equal(round(headline$slope, 4), -2.3938)
  testthat::expect_equal(round(headline$se, 4), 0.0399)
  testthat::expect_equal(round(psd_heterogeneity(fits)$Q, 1), 19.9)
})

testthat::test_that("the shared limits produce the expected headline counts and rescaling", {
  limits <- psd_size_limits(psd_particles)
  chosen <- filter(limits, used)
  lim <- c(lo = chosen$window_lo, hi = chosen$window_hi)
  testthat::expect_identical(limits$bin_um, c(5, 10, 25, 50))
  testthat::expect_identical(limits$failed, c(FALSE, FALSE, FALSE, TRUE))
  testthat::expect_equal(lim, size_limits(psd_particles))
  fits <- psd_fit_groups(psd_groups, "length_um", psd_length_windows(lim))
  headline <- filter(fits, river == PSD_POOLED, shape == "all")
  testthat::expect_equal(headline$n_window, 3062L)
  testthat::expect_equal(round(headline$slope, 3), -2.509)
  testthat::expect_equal(round(headline$se, 4), 0.0489)
  testthat::expect_true(all(fits$window_lo[fits$shape == "fiber"] == FIBER_FLOOR_UM))
  testthat::expect_true(all(fits$window_hi == lim[["hi"]]))

  s <- sample_concentrations(psd_particles, psd_samples, lim)
  all_slopes <- filter(fits, shape == "all")
  rescaled <- psd_rescaling_tables(s, all_slopes, lim)
  rows <- rescaled$rescaled_concentrations
  main <- filter(rows, basis_role == "headline")
  pooled <- filter(rows, basis_role == "SI comparison")
  rivers <- filter(rows, basis_role == "river")

  testthat::expect_equal(main$river, "All rivers, river-specific slopes")
  testthat::expect_equal(main$bootstrap_replicates, 10000)
  testthat::expect_true(all(is.na(c(main$slope, main$se, main$CF))))
  testthat::expect_equal(round(main$mean_conc_L, 4), 0.3657)
  testthat::expect_equal(round(main$mean_1_5000_L, 1), 892.7)
  testthat::expect_equal(round(main$median_1_5000_L, 1), 210.3)
  testthat::expect_equal(round(c(main$q25_1_5000_L, main$q75_1_5000_L), 1), c(45.9, 513.3))
  testthat::expect_equal(round(pooled$CF), 1455)
  testthat::expect_equal(round(pooled$mean_1_5000_L, 1), 532.3)
  testthat::expect_equal(round(pooled$median_1_5000_L, 1), 234.1)
  testthat::expect_equal(rivers$slope, all_slopes$slope[all_slopes$river != PSD_POOLED])
  testthat::expect_equal(rivers$median_1_5000_L, rivers$median_conc_L * rivers$CF)
  testthat::expect_equal(main$mean_1_5000_L, mean(rivers$mean_1_5000_L))
  testthat::expect_lt(main$combined_low95_L, main$slope_low95_L)
  testthat::expect_gt(main$combined_high95_L, main$slope_high95_L)
  testthat::expect_true(main$median_combined_low95_L < main$median_1_5000_L &&
                        main$median_1_5000_L < main$median_combined_high95_L)
  testthat::expect_equal(rescaled$rescaling_inputs$n_samples[1], 56L)
  testthat::expect_equal(rescaled$rescaling_inputs$n_particles[1], headline$n_window)
})

testthat::test_that("bootstrap draws keep date clusters intact within rivers", {
  d <- tibble(river = c("A", "A", "A", "B"),
              date = as.Date("2026-01-01") + c(0, 0, 1, 0),
              conc_L = c(0, 2, 7, 10))
  set.seed(2)
  boot <- psd_date_bootstrap(d, 1000L)
  # Draws for A contain the first date twice, each date once, or the second date twice.
  a <- colMeans(boot$A, na.rm = TRUE)
  pooled <- rbind(boot$A, boot$B)
  testthat::expect_equal(sort(unique(a)), c(1, 3, 7))
  testthat::expect_equal(unique(colMeans(boot$B)), 10)
  testthat::expect_equal(sort(unique(colMeans(pooled, na.rm = TRUE))), c(2.8, 4.75, 8))
  testthat::expect_equal(colMeans(pooled[, a == 3], na.rm = TRUE), rep(4.75, sum(a == 3)))
  testthat::expect_equal(sort(unique(matrixStats::colMedians(pooled, na.rm = TRUE))), c(2, 4.5, 7))
})

testthat::test_that("the range refits river slopes and preserves the pooled comparison", {
  lim <- size_limits(psd_particles)
  d <- psd_rescaling_range(psd_groups, psd_samples, lim, psd_size_limits(psd_particles))
  cases <- filter(d, !is.na(window_lo))
  testthat::expect_equal(nrow(cases), 9L)
  testthat::expect_equal(cases$n_window, as.integer(rowSums(select(cases, n_san_lorenzo, n_pajaro,
                                                                n_salinas, n_carmel))))
  testthat::expect_false(any(cases$any_river_n_below_100))
  headline <- filter(cases, window_lo == lim[["lo"]], window_hi == lim[["hi"]],
                     scenario == "Lower limit")
  testthat::expect_equal(round(c(headline$mean_1_5000_L, headline$median_1_5000_L,
                                headline$pooled_mean_1_5000_L, headline$pooled_median_1_5000_L), 1),
                         c(892.7, 210.3, 532.3, 234.1))
  bounds <- filter(d, is.na(window_lo))
  testthat::expect_equal(round(bounds$mean_1_5000_L, 1), c(379.6, 8442.0))
  testthat::expect_equal(round(bounds$median_1_5000_L, 1), c(100.2, 629.8))
})

testthat::test_that("leave-one-out and floor-share tables use the individual river slopes", {
  lim <- size_limits(psd_particles)
  fits <- psd_fit_groups(psd_groups, "length_um", list(all = lim), shapes = "all")
  s <- sample_concentrations(psd_particles, psd_samples, lim)
  leave_one <- psd_leave_one_river(s, fits, lim)
  testthat::expect_equal(sum(leave_one$share_of_headline_mean), 1)
  testthat::expect_true(all(leave_one$n_samples == 42))
  pajaro <- filter(leave_one, river_omitted == "Pajaro")
  testthat::expect_equal(round(c(pajaro$mean_1_5000_L, pajaro$median_1_5000_L), 1), c(413.4, 133.5))
  testthat::expect_equal(round(pajaro$share_of_headline_mean, 3), 0.653)

  shares <- psd_floor_share(fits, lim)
  testthat::expect_equal(unique(shares$cutoff_um), c(10, 50, lim[["lo"]]))
  testthat::expect_equal(nrow(shares), 12L)
  testthat::expect_true(all(shares$share_below_cutoff > 0 & shares$share_below_cutoff < 1))
  below_10 <- filter(shares, cutoff_um == 10)
  testthat::expect_equal(round(below_10$share_below_cutoff, 3), c(0.974, 0.984, 0.957, 0.935))
})

testthat::test_that("depth comparison reports a two-sided z test and the 80 percent power effect", {
  lim <- size_limits(psd_particles)
  comparison <- psd_depth_slopes(psd_particles, lim)
  delta <- comparison[3, ]
  testthat::expect_equal(sum(comparison$n_window[1:2]), psd_fit(psd_particles$length_um, lim)$n_window)
  testthat::expect_equal(delta$slope, -diff(comparison$slope[1:2]))
  testthat::expect_equal(delta$p, 2 * pnorm(-abs(delta$z)))
  effect_z <- delta$mde_80 / delta$se
  testthat::expect_equal(pnorm(effect_z - PSD_CI_Z) + pnorm(-effect_z - PSD_CI_Z), 0.8,
                         tolerance = 0.00001)
})

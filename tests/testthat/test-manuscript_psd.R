old_psd_dir <- setwd(testthat::test_path("../.."))
withr::defer(setwd(old_psd_dir), testthat::teardown_env())
source("R/manuscript_psd.R", local = TRUE)

psd_samples <- read_river_samples()
psd_particles <- read_river_particles(psd_samples)
psd_groups <- c(setNames(list(psd_particles), PSD_POOLED), split(psd_particles, psd_particles$river))
psd_lim <- size_limits(psd_particles)
psd_concentrations <- sample_concentrations(psd_particles, psd_samples, psd_lim)
psd_boot <- psd_date_bootstrap(psd_concentrations)
psd_totals <- psd_date_totals(psd_particles, "length_um", psd_lim, psd_boot)
psd_all_draws <- psd_slope_draws(psd_totals, psd_lim, psd_boot)

testthat::test_that("the forced legacy window recovers the reference differential fit and Q", {
  legacy <- c(lo = 100, hi = 500)
  fits <- psd_fit_groups(psd_groups, "length_um", psd_length_windows(legacy))
  headline <- filter(fits, river == PSD_POOLED, shape == "all")
  testthat::expect_equal(round(headline$slope, 4), -2.3945)
  testthat::expect_equal(round(headline$se, 4), 0.0397)
  rivers <- filter(fits, river != PSD_POOLED, shape == "all")
  testthat::expect_equal(round(psd_cochran_q(rivers$slope, rivers$se, "particle-level SE")$Q, 1), 19.7)
})

testthat::test_that("the shared limits produce the expected headline counts and rescaling", {
  limits <- psd_size_limits(psd_particles)
  chosen <- filter(limits, used)
  lim <- c(lo = chosen$window_lo, hi = chosen$window_hi)
  testthat::expect_identical(limits$bin_um, c(5, 10, 25, 50))
  testthat::expect_identical(limits$failed, rep(FALSE, 4))
  testthat::expect_equal(lim, size_limits(psd_particles))
  fits <- psd_fit_groups(psd_groups, "length_um", psd_length_windows(lim))
  headline <- filter(fits, river == PSD_POOLED, shape == "all")
  testthat::expect_equal(headline$n_window, 3085L)
  testthat::expect_equal(round(headline$slope, 3), -2.509)
  testthat::expect_equal(round(headline$se, 4), 0.0487)
  testthat::expect_true(all(fits$window_lo[fits$shape == "fiber"] == FIBER_FLOOR_UM))
  testthat::expect_true(all(fits$window_hi == lim[["hi"]]))

  all_slopes <- filter(fits, shape == "all")
  testthat::expect_equal(round(all_slopes$slope, 3), c(-2.509, -2.580, -2.802, -2.372, -2.187))
  rescaled <- psd_rescaling_tables(psd_concentrations, all_slopes, lim,
                                    psd_boot$sampled, psd_all_draws$slopes)
  rows <- rescaled$rescaled_concentrations
  main <- filter(rows, basis_role == "headline")
  pooled <- filter(rows, basis_role == "SI comparison")
  rivers <- filter(rows, basis_role == "river")

  testthat::expect_equal(main$river, "All rivers, river-specific slopes")
  testthat::expect_equal(main$bootstrap_replicates, 10000)
  testthat::expect_true(all(is.na(c(main$slope, main$se, main$CF))))
  testthat::expect_equal(round(main$mean_conc_L, 4), 0.3613)
  testthat::expect_equal(round(main$mean_1_5000_L, 1), 880.0)
  testthat::expect_equal(round(main$median_1_5000_L, 1), 201.1)
  testthat::expect_equal(round(c(main$q25_1_5000_L, main$q75_1_5000_L), 1), c(47.0, 504.9))
  testthat::expect_equal(round(pooled$CF), 1456)
  testthat::expect_equal(round(pooled$mean_1_5000_L, 1), 526.2)
  testthat::expect_equal(round(pooled$median_1_5000_L, 1), 225.7)
  testthat::expect_equal(rivers$slope, all_slopes$slope[all_slopes$river != PSD_POOLED])
  testthat::expect_equal(rivers$median_1_5000_L, rivers$median_conc_L * rivers$CF)
  testthat::expect_equal(main$mean_1_5000_L, weighted.mean(rivers$mean_1_5000_L, table(psd_concentrations$river)[rivers$river]))
  testthat::expect_true(all(c("concentration_low95_L", "concentration_high95_L",
                             "median_concentration_low95_L", "median_concentration_high95_L",
                             "median_slope_low95_L", "median_slope_high95_L") %in% names(rows)))
  testthat::expect_true(main$combined_low95_L < main$mean_1_5000_L &&
                        main$mean_1_5000_L < main$combined_high95_L)
  testthat::expect_true(main$median_combined_low95_L < main$median_1_5000_L &&
                        main$median_1_5000_L < main$median_combined_high95_L)
  testthat::expect_equal(rescaled$rescaling_inputs$n_samples[1], 57L)
  testthat::expect_equal(rescaled$rescaling_inputs$n_particles[1], headline$n_window)
})

testthat::test_that("the sufficient statistics recover the exact length fits on real particles", {
  windows <- psd_length_windows(psd_lim)
  fits <- psd_fit_groups(psd_groups, "length_um", windows)
  fast <- vapply(seq_len(nrow(fits)), function(i) {
    p <- psd_groups[[fits$river[i]]]
    shape <- fits$shape[i]
    w <- windows[[shape]]
    if (shape != "all") p <- filter(p, .data$shape == .env$shape)
    totals <- psd_date_totals(p, "length_um", w, psd_boot)
    if (fits$river[i] != PSD_POOLED) totals <- filter(totals, river == fits$river[i])
    psd_fast_slope(sum(totals$n), sum(totals$log_sum), w)
  }, numeric(1))
  testthat::expect_lt(max(abs(fast - fits$slope)), 1e-3)
})

testthat::test_that("date-cluster slopes widen uncertainty and support the heterogeneity comparison", {
  fits <- psd_fit_groups(psd_groups, "length_um", list(all = psd_lim), shapes = "all")
  cluster <- psd_cluster_intervals(psd_all_draws$slopes, psd_all_draws$n_dates)
  testthat::expect_named(cluster, c("n_dates", "se_cluster", "low95_cluster", "high95_cluster"))
  testthat::expect_equal(sum(cluster$n_dates[-1]), 30L)
  testthat::expect_true(all(cluster$se_cluster[-1] > fits$se[-1]))
  testthat::expect_true(all(cluster$low95_cluster < fits$slope & fits$slope < cluster$high95_cluster))
  too_few <- psd_cluster_intervals(psd_all_draws$slopes[1, , drop = FALSE], 2L)
  testthat::expect_true(all(is.na(select(too_few, -n_dates))))
  q <- psd_heterogeneity(bind_cols(fits, cluster), psd_totals, psd_boot)
  testthat::expect_equal(q$method, c("particle-level SE", "date-cluster SE", "date permutation"))
  testthat::expect_equal(round(q$Q[1], 1), 24.9)
  testthat::expect_gt(q$p[2], 0.05)
  testthat::expect_true(q$p[3] > 0 && q$p[3] <= 1 && is.finite(q$statistic[3]))
  testthat::expect_true(all(is.na(select(q[3, ], Q, df, I2))))
})

testthat::test_that("bootstrap draws keep date clusters intact within rivers", {
  d <- tibble(river = c("A", "A", "A", "B"),
              date = as.Date("2026-01-01") + c(0, 0, 1, 0),
              conc_L = c(0, 2, 7, 10))
  boot <- psd_date_bootstrap(d, 1000L)$sampled
  # Draws for A contain the first date twice, each date once, or the second date twice.
  a <- colMeans(boot$A, na.rm = TRUE)
  pooled <- rbind(boot$A, boot$B)
  testthat::expect_equal(sort(unique(a)), c(1, 3, 7))
  testthat::expect_equal(unique(colMeans(boot$B)), 10)
  testthat::expect_equal(sort(unique(colMeans(pooled, na.rm = TRUE))), c(2.8, 4.75, 8))
  testthat::expect_equal(colMeans(pooled[, a == 3], na.rm = TRUE), rep(4.75, sum(a == 3)))
  testthat::expect_equal(sort(unique(matrixStats::colMedians(pooled, na.rm = TRUE))), c(2, 4.5, 7))
})

testthat::test_that("the fixed seed reproduces the shared date draws and slope fits", {
  set.seed(2)
  boot <- psd_date_bootstrap(psd_concentrations)
  testthat::expect_identical(boot, psd_boot)
  testthat::expect_identical(psd_slope_draws(psd_totals, psd_lim, boot), psd_all_draws)
})

testthat::test_that("the range refits river slopes and preserves the pooled comparison", {
  lim <- size_limits(psd_particles)
  d <- psd_rescaling_range(psd_groups, psd_samples, lim, psd_size_limits(psd_particles))
  cases <- filter(d, !is.na(window_lo))
  testthat::expect_equal(nrow(cases), 25L)
  testthat::expect_equal(cases$n_window, as.integer(rowSums(select(cases, n_san_lorenzo, n_pajaro,
                                                                n_salinas, n_carmel))))
  testthat::expect_false(any(cases$any_river_n_below_100))
  headline <- filter(cases, window_lo == lim[["lo"]], window_hi == lim[["hi"]],
                     scenario == "Lower limit")
  testthat::expect_equal(round(c(headline$mean_1_5000_L, headline$median_1_5000_L,
                                headline$pooled_mean_1_5000_L, headline$pooled_median_1_5000_L), 1),
                         c(880.0, 201.1, 526.2, 225.7))
  bounds <- filter(d, is.na(window_lo))
  testthat::expect_equal(round(bounds$mean_1_5000_L, 1), c(80.5, 8294.3))
  testthat::expect_equal(round(bounds$median_1_5000_L, 1), c(19.5, 629.8))
})

testthat::test_that("leave-one-out and floor-share tables use the individual river slopes", {
  lim <- size_limits(psd_particles)
  fits <- psd_fit_groups(psd_groups, "length_um", list(all = lim), shapes = "all")
  s <- sample_concentrations(psd_particles, psd_samples, lim)
  leave_one <- psd_leave_one_river(s, fits, lim)
  testthat::expect_equal(sum(leave_one$share_of_headline_mean), 1)
  testthat::expect_equal(leave_one$n_samples, c(43, 43, 42, 43))
  pajaro <- filter(leave_one, river_omitted == "Pajaro")
  testthat::expect_equal(round(c(pajaro$mean_1_5000_L, pajaro$median_1_5000_L), 1), c(407.7, 130.5))
  testthat::expect_equal(round(pajaro$share_of_headline_mean, 3), 0.650)

  shares <- psd_floor_share(fits, lim)
  testthat::expect_equal(unique(shares$cutoff_um), c(10, 50, lim[["lo"]]))
  testthat::expect_equal(nrow(shares), 12L)
  testthat::expect_true(all(shares$share_below_cutoff > 0 & shares$share_below_cutoff < 1))
  below_10 <- filter(shares, cutoff_um == 10)
  testthat::expect_equal(round(below_10$share_below_cutoff, 3), c(0.974, 0.984, 0.958, 0.935))
})

testthat::test_that("depth comparison reports a two-sided z test and the 80 percent power effect", {
  lim <- size_limits(psd_particles)
  comparison <- psd_depth_slopes(psd_particles, lim, psd_boot)
  delta <- comparison[3, ]
  testthat::expect_equal(sum(comparison$n_window[1:2]), psd_fit(psd_particles$length_um, lim)$n_window)
  testthat::expect_equal(delta$slope, -diff(comparison$slope[1:2]))
  testthat::expect_equal(delta$p, 2 * pnorm(-abs(delta$z)))
  testthat::expect_gt(delta$se_cluster, delta$se)
  testthat::expect_true(delta$low95_cluster < delta$slope && delta$slope < delta$high95_cluster)
  testthat::expect_true(delta$p_cluster > 0 && delta$p_cluster <= 1)
  effect_z <- delta$mde_80 / delta$se
  testthat::expect_equal(pnorm(effect_z - PSD_CI_Z) + pnorm(-effect_z - PSD_CI_Z), 0.8,
                         tolerance = 0.00001)
})

old <- setwd(testthat::test_path("../.."))
withr::defer(setwd(old), testthat::teardown_env())
source("R/effect_sizes.R")

testthat::test_that("log10 effects and symmetric t limits become ratios", {
  x <- effect_ratio(log10(2), log10(1.5) / qt(.975, 20), 20)
  testthat::expect_equal(x$ratio, 2)
  testthat::expect_equal(c(x$ci_low, x$ci_high), c(2 / 1.5, 3))
  reverse <- effect_ratio(log10(.5), log10(1.5) / qt(.975, 20), 20)
  testthat::expect_equal(c(reverse$ci_low, reverse$ci_high), 1 / c(x$ci_high, x$ci_low))
})

testthat::test_that("TOST requires both one-sided tests and the full 90% interval", {
  equivalent <- effect_tost(0, .10, 20, 2)
  testthat::expect_true(equivalent$equivalent)
  testthat::expect_equal(equivalent$p_tost, max(equivalent$p_lower, equivalent$p_upper))
  testthat::expect_gt(equivalent$ci90_low, 1 / 2)
  testthat::expect_lt(equivalent$ci90_high, 2)

  uncertain <- effect_tost(0, .20, 20, 2)
  testthat::expect_false(uncertain$equivalent)
  testthat::expect_true(effect_tost(0, .20, 20, 3)$equivalent)

  above <- effect_tost(log10(2), .03, 20, 2)
  below <- effect_tost(-log10(2), .03, 20, 2)
  testthat::expect_false(above$equivalent)
  testthat::expect_false(below$equivalent)
  testthat::expect_equal(above$p_upper, .5)
  testthat::expect_equal(below$p_lower, .5)

  boundary <- effect_tost(.12, .10, 20, 2)$smallest_bound_factor
  testthat::expect_false(effect_tost(.12, .10, 20, boundary * .999)$equivalent)
  testthat::expect_true(effect_tost(.12, .10, 20, boundary * 1.001)$equivalent)
})

testthat::test_that("sampling table reconciles 57 samples and both season ranges", {
  samples <- read_river_samples()
  parts <- read_river_particles(samples)
  concentrations <- sample_concentrations(parts, samples, size_limits(parts))
  table <- effect_sampling_table(concentrations)
  testthat::expect_equal(nrow(table), 16L)
  testthat::expect_equal(sum(table$n_samples), 57L)
  testthat::expect_equal(sum(table$n_samples[table$depth == "surface"]), 29L)
  testthat::expect_equal(sum(table$n_samples[table$season == "Season 1"]), 35L)
  testthat::expect_equal(n_distinct(concentrations$river, concentrations$date), 30L)
  testthat::expect_equal(c(min(table$first_date), max(table$last_date)),
                         as.Date(c("2023-12-07", "2025-04-03")))
  testthat::expect_true(all(table$first_date >= table$season_start & table$last_date <= table$season_end))
  testthat::expect_equal(lengths(strsplit(table$dates, " | ", fixed = TRUE)), table$n_dates)
})

source(testthat::test_path("../../R/mp_risk_utils.R"), local = TRUE)
source(testthat::test_path("../../R/size_detection_limit.R"), local = TRUE)

size_limit_test_lengths <- function(n = 10000) {
  # Mid-quantiles of a differential slope of -2 on [50, 500).
  p <- (seq_len(n) - 0.5) / n
  1 / (1 / 50 - p * (1 / 50 - 1 / 500))
}

testthat::test_that("size-limit panel bins preserve the exact headline count and expectation", {
  old_dir <- setwd(testthat::test_path("../.."))
  withr::defer(setwd(old_dir))
  source("R/river_data.R", local = environment(lod_figure_data))
  x <- c(size_limit_test_lengths(), 115, 480, 1100)
  lim <- c(lo = 115, hi = 480)
  figure <- lod_figure_data(x, lim)
  panel_a <- figure$slopes[figure$slopes$used, ]
  testthat::expect_equal(panel_a$floor_um, lim[["lo"]])
  testthat::expect_equal(panel_a$window_hi_um, lim[["hi"]])
  b <- figure$ratios
  testthat::expect_equal(range(c(b$bin_lo_um, b$bin_hi_um)), c(50, 2000))
  in_window <- b$bin_lo_um >= lim[["lo"]] & b$bin_hi_um <= lim[["hi"]]
  testthat::expect_equal(sum(b$observed[in_window]), panel_a$n_window)
  testthat::expect_equal(sum(b$expected[in_window]), panel_a$n_window)
  testthat::expect_equal(sum(b$observed[b$bin_lo_um >= lim[["hi"]]]), sum(x >= lim[["hi"]]))
})

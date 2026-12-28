source(testthat::test_path("../../R/mp_risk_utils.R"), local = TRUE)
source(testthat::test_path("../../R/size_detection_limit.R"), local = TRUE)

test_floors <- c(50, 62.5, 75, 87.5, 100, 112.5, 125, 150, 175, 200)
test_screen <- function(x) lod_screen(x, test_floors, upper = 500)

size_limit_test_lengths <- function(n = 10000) {
  # Mid-quantiles of a differential slope of -2 on [50, 500).
  p <- (seq_len(n) - 0.5) / n
  1 / (1 / 50 - p * (1 / 50 - 1 / 500))
}

testthat::test_that("a deficit below 100 um recovers the known detection floor", {
  x <- size_limit_test_lengths()
  x <- c(x[x >= 100], x[which(x < 100)[seq(1, sum(x < 100), by = 4)]])
  screen <- test_screen(x)
  candidates <- lod_candidates(screen)
  testthat::expect_equal(candidates$floor_um[screen$selected], 100)
  testthat::expect_true(candidates$deficit_pass[screen$selected])
  testthat::expect_equal(candidates$below_ratio[screen$selected], 0.25, tolerance = 0.005)
})

testthat::test_that("a complete power law selects the lowest candidate", {
  screen <- test_screen(size_limit_test_lengths())
  candidates <- lod_candidates(screen)
  testthat::expect_equal(candidates$floor_um[screen$selected], 50)
  testthat::expect_true(candidates$acceptable[screen$selected])
  testthat::expect_true(is.na(candidates$deficit_pass[screen$selected]))
})

testthat::test_that("separated modes fail the power-law fit screen at every candidate", {
  x <- c(seq(210, 240, length.out = 2000), seq(380, 410, length.out = 2000))
  screen <- test_screen(x)
  testthat::expect_false(any(screen$fit_pass))
  testthat::expect_true(is.na(screen$selected))
})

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

source(testthat::test_path("../../R/size_detection_limit.R"), local = TRUE)

size_limit_test_lengths <- function(n = 10000) {
  # Mid-quantiles of a differential slope of -2 on [50, 500).
  p <- (seq_len(n) - 0.5) / n
  1 / (1 / 50 - p * (1 / 50 - 1 / 500))
}

testthat::test_that("a deficit below 100 um recovers the known detection floor", {
  x <- size_limit_test_lengths()
  x <- c(x[x >= 100], x[which(x < 100)[seq(1, sum(x < 100), by = 4)]])
  screen <- lod_screen(x)
  candidates <- lod_candidates(screen)
  testthat::expect_equal(candidates$floor_um[screen$selected], 100)
  testthat::expect_true(candidates$deficit_pass[screen$selected])
  testthat::expect_equal(candidates$below_ratio[screen$selected], 0.25, tolerance = 0.005)
})

testthat::test_that("a complete power law selects the lowest candidate", {
  screen <- lod_screen(size_limit_test_lengths())
  candidates <- lod_candidates(screen)
  testthat::expect_equal(candidates$floor_um[screen$selected], 50)
  testthat::expect_true(candidates$acceptable[screen$selected])
  testthat::expect_true(is.na(candidates$deficit_pass[screen$selected]))
})

testthat::test_that("separated modes fail the power-law fit screen at every candidate", {
  x <- c(seq(210, 240, length.out = 2000), seq(380, 410, length.out = 2000))
  screen <- lod_screen(x)
  testthat::expect_false(any(screen$fit_pass))
  testthat::expect_true(is.na(screen$selected))
})

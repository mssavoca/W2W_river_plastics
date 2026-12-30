root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
withr::local_dir(root)
suppressPackageStartupMessages(source("R/blank_correction.R", local = TRUE, encoding = "UTF-8"))

test_that("the minimum detectable amount follows SWB-MP1-rev1", {
  x <- c(3, 4, 45, 6, 0, 0, 6, 45, 0)
  expect_equal(blank_mda(x), mean(x) + 3 + 3.29 * sd(x) * sqrt(1 + 1 / 9))
  expect_equal(blank_mda(rep(2, 5)), 5)
})

test_that("blank subtraction shifts every mean by the same background", {
  conc <- tibble(id = 1:8, river = rep(c("A", "B"), each = 4), date = rep(1:4, 2), depth = "surface",
                 conc_L = c(1:4, 3:6) / 10)
  r <- blank_corrected_concentration(conc, c(0, 10, 20), n_boot = 200L)
  expect_equal(r$mean_L - r$corrected_mean_L, rep(10 / SAMPLE_VOLUME_L, 3))
  expect_true(all(r$corrected_low95_L < r$corrected_mean_L & r$corrected_high95_L > r$corrected_mean_L))
})

test_that("exported corrected polymer shares sum to 100", {
  p <- read.csv("data_output/manuscript/revision1/blank_corrected_polymers.csv")
  expect_equal(sum(p$corrected_percent), 100)
  expect_equal(sum(p$net), sum(p$river) - sum(p$blank))
})

test_that("corrected fluxes equal the scenario minus background times volume", {
  f <- read.csv("data_output/manuscript/revision1/blank_corrected_flux.csv")
  b <- read.csv("data_output/manuscript/revision1/blank_corrected_concentration.csv")$background_L[1]
  expect_equal(f$particles - f$corrected_particles, b * f$volume_L)
})

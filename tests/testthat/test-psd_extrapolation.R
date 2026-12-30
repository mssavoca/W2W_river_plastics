root <- normalizePath(testthat::test_path("..", ".."), winslash = "/")
withr::local_dir(root)
suppressPackageStartupMessages(source("R/psd_extrapolation.R", local = TRUE, encoding = "UTF-8"))

test_that("a hindcast recovers a true power law", {
  set.seed(1)
  a <- -2.5
  u <- runif(2e5)
  x <- (20^(a + 1) + u * (480^(a + 1) - 20^(a + 1)))^(1 / (a + 1))
  h <- hindcast_one(x, rep(0.001, length(x)), c(115, 480), c(20, 50))
  expect_equal(h$slope, rep(a, 2), tolerance = 0.03)
  expect_equal(h$predicted_L / h$observed_L, c(1, 1), tolerance = 0.1)
})

test_that("weights are scale free", {
  x <- exp(seq(log(20), log(470), length.out = 500))
  w <- rep(c(1, 3), 250)
  a <- hindcast_one(x, w, c(115, 480), 50)
  b <- hindcast_one(x, w / 1e6, c(115, 480), 50)
  expect_equal(a$slope, b$slope, tolerance = 1e-6)
  expect_equal(a$predicted_L / a$observed_L, b$predicted_L / b$observed_L, tolerance = 1e-6)
})

test_that("the summary counts each study once per band", {
  d <- tibble(study = c("A", "A", "B"), distribution = c("a1", "a2", "b1"), shape = "All", slope = -2,
              fit_lo_um = 100, target_lo_um = 50, ratio = c(1, 4, 2), ratio_total = c(1, 2, 1.5))
  s <- hindcast_summary(d)
  expect_equal(s$n_studies, 2)
  expect_equal(s$median_ratio, 2)
})

test_that("choices at the selected limits agree with the main rescaling", {
  d <- "data_output/manuscript/revision1/"
  ch <- read.csv(paste0(d, "extrapolation_choices.csv"))
  z <- read.csv(paste0(d, "psd_rescaled.csv"))
  z <- z[z$method == "Partially pooled weighted" & z$river == "All rivers" & z$estimator == "atom_interval", ]
  k <- ch[ch$method == "Partially pooled river slopes" & ch$lower_limit_um == 115, ]
  expect_equal(k$mean_L[order(k$target_lo_um)], z$mean_L[order(z$target_lo_um)])
})

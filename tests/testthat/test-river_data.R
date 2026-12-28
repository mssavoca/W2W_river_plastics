old <- setwd(testthat::test_path("../..")); withr::defer(setwd(old), testthat::teardown_env())
source("R/river_data.R")
samples <- read_river_samples(); particles <- read_river_particles(samples); lim <- size_limits(particles)

testthat::test_that("ingestion reproduces the canonical counts", {
  testthat::expect_equal(nrow(samples), 57L)
  testthat::expect_equal(sum(samples$count_raw), 3777)
  testthat::expect_equal(nrow(particles), 7148L)
  testthat::expect_equal(dplyr::n_distinct(particles$id), 56L)
})
testthat::test_that("pooled Segur limits are 115-480 um", {
  testthat::expect_equal(unname(lim), c(115, 480))
})
testthat::test_that("concentrations count only particles inside the limits", {
  s <- sample_concentrations(particles, samples, lim)
  testthat::expect_equal(nrow(s), 56L)
  testthat::expect_equal(sum(s$n_window), sum(particles$length_um >= 115 & particles$length_um < 480))
  extra <- dplyr::bind_rows(particles, dplyr::mutate(particles[1:50, ], length_um = 60),
                            dplyr::mutate(particles[1:50, ], length_um = 480))
  testthat::expect_equal(sample_concentrations(extra, samples, lim)$conc_L, s$conc_L)
})

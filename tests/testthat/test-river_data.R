old <- setwd(testthat::test_path("../..")); withr::defer(setwd(old), testthat::teardown_env())
source("R/river_data.R")
samples <- read_river_samples(); particles <- read_river_particles(samples); lim <- size_limits(particles)

testthat::test_that("ingestion reproduces the canonical counts", {
  testthat::expect_equal(nrow(samples), 57L)
  testthat::expect_equal(sum(samples$count_raw), 3777)
  testthat::expect_equal(nrow(particles), 7202L)
  testthat::expect_equal(dplyr::n_distinct(particles$id), 57L)
})
testthat::test_that("pooled Segur limits are 115-480 um", {
  testthat::expect_equal(unname(lim), c(115, 480))
})
testthat::test_that("concentrations count only particles inside the limits", {
  s <- sample_concentrations(particles, samples, lim)
  testthat::expect_equal(nrow(s), 57L)
  testthat::expect_equal(sum(s$n_window), sum(particles$length_um >= 115 & particles$length_um < 480))
  extra <- dplyr::bind_rows(particles, dplyr::mutate(particles[1:50, ], length_um = 60),
                            dplyr::mutate(particles[1:50, ], length_um = 480))
  testthat::expect_equal(sample_concentrations(extra, samples, lim)$conc_L, s$conc_L)
})

testthat::test_that("June uses the same 57 samples and keeps both windows isolated", {
  withr::local_envvar(c(W2W_PARTICLE_EXPORT = "june", W2W_SIZE_WINDOW = NA_character_))
  withr::local_options(w2w.january_output_root = "scratch")
  testthat::expect_identical(river_particle_path(), "data_input/Part_dets_final.rds")
  testthat::expect_identical(river_size_window(), "fixed_115_480")
  testthat::expect_identical(river_output_path("revision1"),
    "data_output/manuscript/revision4_june/window_115_480/revision1")
  june <- read_river_particles()
  testthat::expect_setequal(june$id, particles$id)
  fixed <- sample_concentrations(june, samples, river_analysis_limits(june))
  testthat::expect_equal(nrow(fixed), 57L)
  testthat::expect_equal(sum(fixed$n_window), 1358)
  testthat::expect_equal(mean(fixed$conc_L), 0.16842342250261352, tolerance = 1e-12)
  raw <- read_river_records()
  water <- raw[raw$Client_ID_MSSupdate %in% june_water_blank_ids, ]
  testthat::expect_setequal(water$Client_ID_MSSupdate, june_water_blank_ids)
  testthat::expect_true(all(water$sample_type == "field blank" & water$sample_or_blank == "blank"))
  testthat::expect_equal(dplyr::n_distinct(raw$Client_ID_MSSupdate[raw$sample_type == "field blank"]), 22L)
  Sys.setenv(W2W_SIZE_WINDOW = "derived")
  testthat::expect_equal(river_analysis_limits(june), c(lo = 135, hi = 385))
  testthat::expect_identical(river_figure_path("si"), "figures/manuscript/revision4_june/window_derived/si")
  testthat::expect_no_error(river_check_output(river_output_path("revision1")))
  testthat::expect_error(river_check_output("data_output/manuscript"), "June outputs must be inside")
  testthat::expect_error(river_check_output(river_output_path("..", "window_115_480")),
                         "June outputs must be inside")
  Sys.setenv(W2W_SIZE_WINDOW = "typo")
  testthat::expect_error(river_analysis_limits(june), "W2W_SIZE_WINDOW")
  Sys.setenv(W2W_PARTICLE_EXPORT = "typo")
  testthat::expect_error(river_particle_path(), "W2W_PARTICLE_EXPORT")
})

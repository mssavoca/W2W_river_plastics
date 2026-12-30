open_items_old_wd <- setwd(testthat::test_path("../.."))
withr::defer(setwd(open_items_old_wd), testthat::teardown_env())
source("R/open_items.R", local = TRUE)

open_items_test_out <- withr::local_tempdir(.local_envir = testthat::teardown_env())
open_items_test <- run_open_items(open_items_test_out, n_boot = 500L)

testthat::test_that("case effects reproduce the observed baseline and propagate scan and factor choices", {
  effects <- open_items_test$effects
  y <- function(which) filter(effects, metric == which)$estimate
  testthat::expect_equal(y("observed_particles"), c(3085, 2562, 2458, 2436, 2441, 3089, 3085))
  testthat::expect_equal(y("n_samples"), c(57, 57, 57, 57, 57, 59, 57))
  testthat::expect_equal(y("n_river_dates"), rep(30, 7))
  testthat::expect_equal(round(y("mean_L"), 3), c(.361, .315, .306, .304, .305, .349, .363))
  testthat::expect_equal(y("median_L"), c(.155, .15, .15, .15, .15, .15, .155))
  testthat::expect_equal(y("Carmel_2023-12-07_mean_L"), c(1.575, .8, .615, .615, .615, 1.575, 1.575))
  testthat::expect_equal(y("n_below_field_MDA"), c(43, 46, 46, 46, 46, 45, 43))
  testthat::expect_equal(y("pooled_length_slope")[1], -2.4145632552609286, tolerance = 1e-7)
  testthat::expect_equal(y("season_flux_total"), y("season_flux_Carmel") + y("season_flux_Pajaro") +
                           y("season_flux_San Lorenzo") + y("season_flux_Salinas"))
  testthat::expect_equal(y("season_flux_total")[1], 2.826343859e11, tolerance = 1e-9)
  testthat::expect_equal(y("season_flux_total")[6], y("season_flux_total")[1])
  testthat::expect_equal(effects$change_from_base, effects$estimate - effects$base)
  intervals <- filter(effects, metric %in% c("mean_L", "median_L"))
  testthat::expect_true(all(intervals$low95 < intervals$estimate & intervals$estimate < intervals$high95))
})

testthat::test_that("inventory distinguishes separation stages, scan repeats and unlabeled runs", {
  scans <- open_items_test$scans
  testthat::expect_equal(n_distinct(scans$id), 57L)
  testthat::expect_equal(nrow(scans), 143L)
  testthat::expect_setequal(scans$id[scans$n_stages > 1L],
                            c("CRR20231207SD", "CRR20231207SS", "PRR20231218SS",
                              "SLR20231220SD", "SRR20231207SS"))
  carmel <- filter(scans, id == "CRR20231207SS")
  testthat::expect_equal(sum(carmel$n_window[carmel$stage == "Pst1DS"]), 74)
  testthat::expect_equal(sum(carmel$n_window[carmel$keep_final]), 193)
  repeats <- filter(scans, repeated)
  testthat::expect_equal(unique(repeats$id), "PRR20231218SS")
  testthat::expect_equal(sum(repeats$n_window[repeats$keep_unsuffixed]), 17)
  testthat::expect_equal(sum(repeats$n_window[repeats$keep_suffixed]), 22)
  testthat::expect_true(all(filter(scans, id == "SRR20250403SD")$keep_final))
})

testthat::test_that("blank counts distinguish zero, absence and the two scans of one blank", {
  blanks <- open_items_test$blanks
  koh <- filter(blanks, stage == "PstKOH")
  testthat::expect_equal(koh$date, as.Date("2024-02-07"))
  testthat::expect_equal(koh$raw_particle_rows, 339L)
  testthat::expect_equal(koh$plastic_all_sizes, 267L)
  testthat::expect_equal(koh$qc_plastic_all_sizes, 262L)
  testthat::expect_equal(koh$particles_115_to_480_um, 112L)
  testthat::expect_equal(koh$summary_plastic, 11)
  missing <- filter(blanks, summary_only_with_plastic, sample_type %in% RIVER_BLANK_TYPES)
  testthat::expect_equal(nrow(missing), 16L)
  testthat::expect_true(all(is.na(missing$particles_115_to_480_um)))
  testthat::expect_equal(filter(blanks, id == "SLR20240122_WaterBlank")$particles_115_to_480_um, 0L)
  mda <- open_items_test$blank_mda
  testthat::expect_equal(mda$n_measured, c(6, 5, 5))
  testthat::expect_equal(mda$mda_whole_particles,
                         vapply(list(c(4, 112, 1, 4, 1, 0), c(116, 1, 4, 1, 0),
                                     c(4, 1, 4, 1, 0)), blank_mda, numeric(1)))
  testthat::expect_true(all(file.exists(file.path(open_items_test_out,
    paste0("open_items_", names(open_items_test), ".csv")))))
})

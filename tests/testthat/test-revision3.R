root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
r3 <- new.env(parent = globalenv())
withr::with_dir(root, sys.source("R/revision3.R", envir = r3))

toy <- dplyr::tibble(id = c("A", "A", "B", "B", "C"), filter_no = c("MBMS_16", "MBMS_16", "MBMS_04", "MBMS_06", NA),
                     stage = c("PreDS", "PstDS", "PreDS", "Pst3DS", NA), stage_no = c(0, 9, 0, 3, NA), weight = 1)

testthat::test_that("early scans are dropped only on filters scanned at both stages", {
  testthat::expect_equal(r3$r3_drop_early(toy)$stage, c("PstDS", "PreDS", "Pst3DS", NA))
})

testthat::test_that("the last stage is kept per group and unstaged particles stay", {
  testthat::expect_equal(r3$r3_last_stage(toy, "id")$stage, c("PstDS", "Pst3DS", NA))
  testthat::expect_equal(nrow(r3$r3_last_stage(toy, "filter_no")), 4L)
})

testthat::test_that("relabelling moves whole filters and nothing else", {
  moved <- r3$r3_relabel(toy, c(MBMS_16 = "Z"))
  testthat::expect_equal(moved$id, c("Z", "Z", "B", "B", "C"))
})

testthat::test_that("exports agree with the published basis", {
  read <- function(f) readr::read_csv(file.path(root, "data_output/manuscript/revision3", f), show_col_types = FALSE)
  labels <- read("label_readings.csv")
  value <- function(case, metric) labels$estimate[labels$case == case & labels$metric == metric]
  testthat::expect_equal(value("used", "mean_L"), value("by_number", "mean_L"))
  testthat::expect_equal(value("used", "n_below_mda"), 43)
  testthat::expect_equal(value("other_way", "n_samples"), 55)
  sets <- read("blank_sets.csv")
  testthat::expect_equal(sets$n[sets$set == "summary_22"], 22)
  testthat::expect_equal(round(sets$mda_particles[sets$set == "particle_9"], 1), 80.3)
  shares <- read("polymer_shares.csv")
  corrected <- readr::read_csv(file.path(root, "data_output/manuscript/revision1/blank_corrected_polymers.csv"), show_col_types = FALSE)
  all_scans <- shares[shares$case == "all", ]
  testthat::expect_equal(all_scans$percent, corrected$percent[match(all_scans$polymer, corrected$polymer)], tolerance = 1e-8)
})

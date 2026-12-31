root <- testthat::test_path("../..")
raw_dir <- file.path(root, "data_input", "lab_raw")
input <- function(name) readRDS(file.path(root, "data_input", name))
source(file.path(root, "R", "build_particle_files.R"), local = TRUE)

testthat::test_that("raw files retain the supplied bytes", {
  expected <- c(
    "full_particle_data_06182026.csv" = "9862bbdd83dd406ac25e711493e6da78",
    "5,000-500 um river sample data_8.18.25.xlsx" = "4fbcccd7c0eff5c1f777f4d09879a4fa",
    "5,000-500 um beach sample data_10.24.25.xlsx" = "03dec85a458770ed044f3fe18bc284f4",
    "5,000-500 um seawater sample data_10.19.24.xlsx" = "42cdcbf4ad38a791ec4c4cc58a6fe73a",
    "LabBlanks_10.30.25.xlsx" = "4998ad9b3261008ad9a17fc834116de6"
  )
  testthat::expect_identical(unname(tools::md5sum(file.path(raw_dir, names(expected)))),
    unname(expected))
})

testthat::test_that("the June particles and December summary reproduce exactly", {
  corrections <- read_lab_id_corrections(raw_dir)
  raw <- read_lab_particles(raw_dir)
  particles <- clean_lab_particles(raw, corrections)
  summary <- summarise_lab_particles(particles, corrections)
  expected <- readRDS(file.path(root, "data_output", "manuscript", "matt_update",
    "Part_dets_summ_rebuilt.rds"))

  testthat::expect_identical(dim(raw), c(57000L, 29L))
  testthat::expect_identical(dim(particles), c(55862L, 35L))
  testthat::expect_identical(particles, input("Part_dets_final.rds"))
  testthat::expect_identical(dim(summary), c(1479L, 12L))
  testthat::expect_identical(summary, expected)
  verify_summary <- function(x) verify_lab_build(list(Part_dets_summ_final.rds = x),
    file.path(root, "data_input"))
  testthat::expect_message(verify_summary(summary),
    "Verified with documented differences: Part_dets_summ_final\\.rds")
  summary$count[1] <- summary$count[1] + 1L
  testthat::expect_error(suppressMessages(verify_summary(summary)),
    "Part_dets_summ_final\\.rds differs from")
})

testthat::test_that("the optical build reproduces the stored data except one lab blank", {
  optical <- build_lab_optical_summary(raw_dir)
  stored <- input("Opt_micro_all_cut.rds")
  blank <- which(optical$Sample_ID == "LabBlank_072825")

  testthat::expect_identical(dim(optical), c(192L, 13L))
  testthat::expect_length(blank, 1L)
  testthat::expect_identical(optical$Total_Count[blank], 5)
  testthat::expect_identical(optical$Total_Fibers[blank], 4)
  testthat::expect_identical(stored$Total_Count[blank], 15)
  testthat::expect_identical(stored$Total_Fibers[blank], 14)
  verify_optical <- function(x) verify_lab_build(list(Opt_micro_all_cut.rds = x),
    file.path(root, "data_input"))
  testthat::expect_message(verify_optical(optical),
    "Verified with documented differences: Opt_micro_all_cut\\.rds")
  changed <- optical
  changed$Total_Fibers[blank] <- 6
  testthat::expect_error(suppressMessages(verify_optical(changed)),
    "Opt_micro_all_cut\\.rds differs from")
  stored[blank, c("Total_Count", "Total_Fibers")] <- optical[blank, c("Total_Count", "Total_Fibers")]
  testthat::expect_identical(optical, stored)
  testthat::expect_identical(dim(build_lab_optical_river_details(raw_dir)), c(253L, 7L))
  testthat::expect_identical(nrow(read_lab_optical_sheet("lab blank", sheet = 2L, raw_dir = raw_dir)), 183L)
})

testthat::test_that("the public LabGuru worksheet matches the link-removed source", {
  workbook <- file.path(root, "data_input", "MBMS_LabGuruSampleWorksheet.xlsx")
  testthat::expect_identical(unname(tools::md5sum(workbook)),
                             "713750066b9f5594e0439f50bef71182")
  cell <- readxl::read_excel(workbook, sheet = "MBMS_01", range = "AN3:AN3", col_names = FALSE)
  testthat::expect_identical(cell[[1]], "[Google Drive folder link removed]")
})

qaqc_old_dir <- setwd(testthat::test_path("../.."))
withr::defer(setwd(qaqc_old_dir), testthat::teardown_env())
source("R/qaqc_revision.R", local = TRUE)

qaqc_test_raw <- readRDS(QAQC_PARTICLES)
qaqc_test_bases <- read_river_concentration_bases()
qaqc_test_recon <- qaqc_reconcile(qaqc_test_raw, qaqc_test_bases$raw$samples,
                                 qaqc_test_bases$particles, qaqc_test_bases$lim)

testthat::test_that("reconciliation closes from the source rows to the corrected count", {
  table <- qaqc_test_recon$table
  waterfall <- filter(table, block == "waterfall")
  testthat::expect_equal(waterfall$n_rows,
                         c(77335, 36355, 8918, 8903, 8406, 7202, 3085, 3085))
  testthat::expect_equal(head(waterfall$n_rows, -1) - waterfall$n_removed[-1],
                         tail(waterfall$n_rows, -1))
  testthat::expect_equal(sum(waterfall$n_removed), 77335 - 3085)
  testthat::expect_equal(nrow(qaqc_test_recon$by_sample), 57L)
  testthat::expect_equal(sum(qaqc_test_recon$by_sample$spectra_qc), 7202L)
  testthat::expect_equal(sum(qaqc_test_recon$by_sample$length_window), 3085L)
  testthat::expect_equal(sum(qaqc_test_recon$by_sample$subsampling_corrected),
                         tail(waterfall$particle_total, 1))

  old <- filter(table, block == "pre-typo-fix")
  testthat::expect_equal(old$n_rows, c(8840, 7148, 1195, 497, 63, 54))
  testthat::expect_true(all(old$matches_expected))
  testthat::expect_equal(sum(filter(table, block == "QC by length and season")$n_rows), 7202)
})

testthat::test_that("blank limits use sample SD and censor at the comparison scale", {
  toy <- qaqc_blank_stats(c(0, 2, 4))
  testthat::expect_equal(toy$lod_count, 8)
  testthat::expect_equal(toy$loq_count, 22)
  testthat::expect_equal(toy$p95_count, 3.8)
  testthat::expect_equal(toy$lod_L_200, 8 / 200)
  testthat::expect_equal(toy$loq_L_200, 22 / 200)

  result <- qaqc_blank_analysis(qaqc_test_bases)
  measured <- filter(result$blanks, block == "blank statistics", scenario == "all measured")
  testthat::expect_equal(setNames(measured$n_positive, measured$blank_type),
                         c("field blank" = 6L, "lab blank" = 5L, pooled = 11L))
  flags <- filter(result$flagged_samples, blank_type == "pooled",
                   scenario == "all measured", limit == "LOD")
  aliquot <- filter(flags, basis == "raw aliquot")
  corrected <- filter(flags, basis == "subsampling corrected")
  testthat::expect_equal(sum(aliquot$below_limit), sum(aliquot$n_window < aliquot$threshold_count))
  testthat::expect_true(sum(aliquot$below_limit) >= sum(corrected$below_limit))
  lod <- filter(result$lod, blank_type == "pooled", scenario == "all measured",
                 limit == "LOD", group == "Overall", basis == "raw aliquot")
  testthat::expect_equal(lod$mean_replace_half_limit_L,
                         mean(if_else(aliquot$below_limit,
                                      aliquot$threshold_count * aliquot$aliquot_factor / 400,
                                      aliquot$conc_L)))
})

testthat::test_that("fixed-seed verification samples each occupied stratum up to its cap", {
  window <- qaqc_test_recon$window
  result <- qaqc_verification(window)
  actual <- result$subsample |> count(polymer_group, length_class, name = "n_actual")
  strata <- left_join(result$strata, actual, by = c("polymer_group", "length_class"))
  testthat::expect_equal(strata$n_actual, pmin(strata$n_available, 15L))
  testthat::expect_equal(nrow(strata), 18L)
  testthat::expect_equal(nrow(distinct(result$subsample, sample_id, particle_id)),
                         nrow(result$subsample))
  testthat::expect_identical(result, qaqc_verification(window))
  testthat::expect_true(all(result$subsample$verified_class == ""))
  testthat::expect_true(all(result$subsample$verified_ok == ""))
  testthat::expect_true(all(result$subsample$analyst == ""))
})

testthat::test_that("density summaries preserve the four distinct before-after contrasts", {
  density <- qaqc_density_separation(qaqc_test_recon$eligible, qaqc_test_bases$lim)
  pairs <- filter(density, block == "paired samples")
  summary <- filter(density, block == "paired summary")
  testthat::expect_equal(summary$n_pairs, 4L)
  testthat::expect_equal(summary$n_pairs_with_lower_dense_share_after, 3L)
  testthat::expect_equal(summary$after_minus_before_dense_share, mean(pairs$after_minus_before_dense_share))
  testthat::expect_equal(sum(pairs$n_window_before), 523L)
  testthat::expect_equal(sum(pairs$n_window_after), 398L)
})

testthat::test_that("the optical-to-small crosswalk identifies the two omitted river samples", {
  result <- qaqc_dropped_samples(qaqc_test_raw, readRDS(QAQC_SUMMARY), readRDS(QAQC_OPTICAL),
                                 qaqc_test_recon$concentrations, qaqc_test_bases$lim)
  dropped <- filter(result, included_in_sensitivity)
  testthat::expect_equal(dropped$id, c("CRR20250313SS", "SRR20250314SD"))
  testthat::expect_equal(dropped$n_qc_all_lengths, c(9L, 2L))
  testthat::expect_equal(dropped$n_qc_window, c(4L, 0L))
  testthat::expect_equal(dropped$added_conc_L, c(4 / .6 / 200, 0))
  coverage <- filter(result, block == "coverage summary")
  testthat::expect_equal(coverage$n_optical_ids, 55L)
  testthat::expect_equal(coverage$n_without_small_fraction, 0L)
  overall <- filter(result, group == "Overall")
  testthat::expect_equal(overall$n_samples, 59L)
  testthat::expect_equal(overall$mean_concentration_L,
                         (sum(qaqc_test_recon$concentrations$conc_L) + 4 / .6 / 200) / 59)
})

testthat::test_that("the optical lab blank counts differ from the SI by one substitution", {
  blanks <- qaqc_large_blanks(readRDS(QAQC_OPTICAL))
  testthat::expect_equal(nrow(blanks), 58L)
  testthat::expect_equal(sum(blanks$total_particles_data), 183)
  testthat::expect_equal(sum(blanks$total_particles_SI_same_row), 173)
  data_counts <- sort(blanks$total_particles_data)
  si_counts <- sort(replace(blanks$total_particles_SI_same_row, blanks$difference_same_row != 0, 15))
  testthat::expect_equal(data_counts, si_counts)
  different <- filter(blanks, difference_same_row != 0)
  testthat::expect_equal(different$sample_id, "LabBlank_072825")
  testthat::expect_equal(different$total_particles_SI_same_row, 5)
})

old <- setwd(testthat::test_path("../.."))
withr::defer(setwd(old), testthat::teardown_env())
source("R/river_concentrations.R")

inputs <- read_river_concentration_bases()
bases <- inputs[c("main", "raw")]
matrices <- lapply(bases, river_polymer_matrices)
large <- river_large_variants(read_large_river_samples())

testthat::test_that("both bases use their prescribed inventory and concentrations", {
  main <- bases$main$samples
  raw <- bases$raw$samples
  testthat::expect_equal(nrow(main), 57L)
  testthat::expect_equal(nrow(raw), 57L)
  testthat::expect_equal(sum(raw$observed_particles), 3777)
  testthat::expect_equal(sort(main$id), sort(raw$id))
  testthat::expect_equal(main$observed_particles, main$n_window)
  testthat::expect_equal(sum(main$n_window), sum(in_limits(inputs$particles$length_um, inputs$lim)))
  testthat::expect_equal(main$conc_L, main$n_window * main$aliquot_factor / main$volume_L)
  testthat::expect_equal(raw$conc_L, raw$conc_raw_L)
  for (name in names(bases)) {
    samples <- bases[[name]]$samples
    counts <- matrices[[name]][["river water"]]
    testthat::expect_equal(unname(rowSums(counts)[samples$id]), samples$observed_particles)
    comparison <- river_basis_comparison(inputs, matrices) |>
      filter(basis == name, scope == "overall")
    testthat::expect_equal(sum(comparison$polymer_percent), 100)
  }
  comparison <- river_basis_comparison(inputs, matrices) |>
    filter(basis == "main", scope == "sample_counts", id == "SRR20250303SD")
  testthat::expect_true(comparison$has_particle_records)
  testthat::expect_equal(comparison$qc_all_lengths_count, 54L)
  testthat::expect_equal(comparison$inside_limits_count, 23L)
})

testthat::test_that("raw ANOVA reproduces the manuscript and main fits the same model", {
  raw <- river_concentration_anova(bases$raw$samples)
  overall <- filter(raw$anova, term == "overall")
  river <- filter(raw$anova, term == "river")
  testthat::expect_equal(c(overall$df, overall$df_residual), c(5, 51))
  testthat::expect_equal(round(overall$f, 3), 1.011)
  testthat::expect_equal(round(overall$p, 3), .421)
  testthat::expect_equal(round(overall$r2, 2), .09)
  testthat::expect_equal(round(river$f, 2), 1.10)
  testthat::expect_equal(round(river$p, 3), .356)
  testthat::expect_true(all(raw$anova_coefficients$reference_river == "San Lorenzo"))
  testthat::expect_false("riverSan Lorenzo" %in% raw$anova_coefficients$term)

  main <- river_concentration_anova(bases$main$samples)$anova
  overall <- filter(main, term == "overall")
  testthat::expect_equal(c(overall$df, overall$df_residual), c(5, 51))
  testthat::expect_equal(round(overall$f, 3), .403)
  testthat::expect_equal(main$n_zero, rep(0L, 4))
  testthat::expect_equal(main$df_residual, rep(51L, 4))
  samples <- bases$main$samples
  samples$conc_L[1] <- 0
  explicit <- river_concentration_anova(samples)
  refit <- river_concentration_anova(samples[-1, ])
  testthat::expect_equal(explicit$anova$n_zero, rep(1L, 4))
  testthat::expect_equal(explicit$anova$zero_ids, rep(samples$id[1], 4))
  testthat::expect_equal(explicit$anova_coefficients$estimate, refit$anova_coefficients$estimate)
})

testthat::test_that("date-averaged ANOVA fits river and season to one mean per river-date", {
  for (basis in bases) {
    means <- aggregate(conc_L ~ river + date + season, basis$samples, mean)
    model <- lm(log10(conc_L) ~ river + season, data = means)
    expected <- car::Anova(model, type = "II")
    out <- river_date_averaged_anova(basis$samples)
    testthat::expect_identical(out$term, c("overall", "river", "season"))
    testthat::expect_equal(out$n_model, rep(30L, 3))
    testthat::expect_equal(out$df, c(4, 3, 1))
    testthat::expect_equal(out$df_residual, rep(25L, 3))
    testthat::expect_equal(out$f, c(summary(model)$fstatistic[[1]], expected[1:2, "F value"]))
    testthat::expect_equal(out$p, c(pf(out$f[1], 4, 25, lower.tail = FALSE),
                                    expected[1:2, "Pr(>F)"]))
    testthat::expect_equal(out$r2[1], summary(model)$r.squared)
  }
})

testthat::test_that("large-only duplicate handling preserves particles and explains Table 1", {
  testthat::expect_equal(sum(large$all$observed_particles), 236)
  testthat::expect_equal(sum(large$named$observed_particles), 236)
  testthat::expect_false(anyDuplicated(large$all$id) > 0L)
  testthat::expect_equal(nrow(large$all), 55L)
  testthat::expect_equal(mean(large$all$observed_particles), 236 / 55)
  testthat::expect_equal(median(large$all$observed_particles), 3)
  carmel <- dplyr::filter(large$all, id == "CRR20240506LS")
  testthat::expect_equal(carmel$observed_particles, 5)
  testthat::expect_identical(carmel$depth, "surface")
  testthat::expect_false(any(grepl("^PRR20240209", large$all$id)))
  testthat::expect_setequal(filter(large$duplicates, !changes_variant)$id,
                            c("SLR20240122LS", "SRR20240205LD", "CRR20240506LS"))
  extra <- filter(large$duplicates, changes_variant)
  testthat::expect_setequal(extra$id, c("SRR20240221LS", "SRR20250403LD", "SRR20250403LS"))
  testthat::expect_true(all(extra$river == "Salinas"))
  for (basis in bases) {
    table1 <- river_table1(basis$samples, large)
    testthat::expect_equal(sum(table1$n_small), nrow(basis$samples))
    testthat::expect_equal(sum(table1$n_large_two_named_merged - table1$n_large), 3)
  }
})

testthat::test_that("sample-level raw polymer means and whole-sample intervals match", {
  results <- river_polymer_bootstrap(matrices$raw)
  river <- filter(results$polymer_composition, sample_type == "river water")
  select_polymer <- function(x) filter(river, polymer == x)
  pp <- select_polymer("poly(propylene)")
  testthat::expect_equal(round(pp$mean_percent, 1), 29.4)
  testthat::expect_lt(abs(pp$ci_low_percent - 24.9), .4)
  testthat::expect_lt(abs(pp$ci_high_percent - 34.2), .4)
  testthat::expect_equal(round(select_polymer("poly(acrylamide/amid)s")$mean_percent, 1), 22.8)
  testthat::expect_equal(round(select_polymer("poly(ethylene)")$mean_percent, 1), 14.2)
  testthat::expect_equal(sum(river$pooled_count), 3777)
  testthat::expect_equal(sum(river$mean_percent), 100)
  for (diff in split(results$polymer_differences, results$polymer_differences$comparison)) {
    testthat::expect_true(all(diff$p_boot >= .0001 & diff$p_boot <= 1))
    testthat::expect_equal(diff$p_bh, p.adjust(diff$p_boot, method = "BH"))
  }
  testthat::expect_equal(
    withr::with_seed(123, river_sample_bootstrap(matrix(c(0, 1), ncol = 1), 100L)),
    withr::with_seed(123, matrix(rmultinom(100L, 2, c(.5, .5))[2, ] / 2, nrow = 1))
  )
})

testthat::test_that("blank inventory merges scans, excludes LFB from analysis, and distinguishes missing from zero", {
  inventory <- inputs$blank_inventory
  fortified <- filter(inventory, type == "lab-fortified blank")
  testthat::expect_equal(nrow(fortified), 13L)
  testthat::expect_true(all(fortified$in_raw_basis & !fortified$in_main_basis & !fortified$used))
  testthat::expect_equal(anyDuplicated(inventory$id), 0L)
  testthat::expect_false(any(grepl("_(lft|rt|[12]of2)$", inventory$id, ignore.case = TRUE)))
  testthat::expect_equal(river_blank_id(c("scan_1of2", "scan_2OF2", "scan_lft", "scan_rt")),
                         rep("scan", 4))
  procedural <- filter(inventory, grepl("PrcdrlBlnk", id))
  testthat::expect_equal(procedural$id, paste0("MIPPR_MBMS_PrcdrlBlnk_7Feb24_", c("PstDS", "PstKOH_Fltr")))
  testthat::expect_equal(procedural$plastic_count_main, c(4, 112))
  testthat::expect_equal(procedural$plastic_count_raw, c(1, 11))
  missing <- filter(inventory, id == "SRR20250403_blank")
  testthat::expect_false(missing$in_main_basis)
  testthat::expect_true(missing$in_raw_basis & missing$is_river_campaign & missing$used)
  testthat::expect_true(is.na(missing$plastic_count_main))
  testthat::expect_equal(missing$plastic_count_raw, 27)
  testthat::expect_identical(missing$reason, "No particle records")
  for (name in names(bases)) {
    blanks <- matrices[[name]][RIVER_BLANK_TYPES]
    testthat::expect_equal(unname(vapply(blanks, nrow, integer(1))),
                           if (name == "main") c(9L, 6L) else c(19L, 13L))
    testthat::expect_equal(unname(vapply(blanks, \(x) sum(rowSums(x) == 0), integer(1))),
                           if (name == "main") c(3L, 1L) else c(3L, 2L))
    testthat::expect_false(any(grepl("LFB", bases[[name]]$counts$id)))
    for (type in RIVER_BLANK_TYPES) {
      rows <- filter(inventory, used, .data$type == .env$type, .data[[paste0("in_", name, "_basis")]])
      totals <- rowSums(blanks[[type]])
      testthat::expect_setequal(names(totals), rows$id)
      testthat::expect_equal(unname(totals[rows$id]), rows[[paste0("plastic_count_", name)]])
    }
  }
})

testthat::test_that("blank correction scenarios retain zero blanks and floor corrected counts", {
  samples <- tibble(id = c("A", "B", "C"), river = factor(rep("Pajaro", 3), RIVERS),
                    observed_particles = c(5, 10, 1), aliquot_factor = c(4, 2, 2),
                    volume_L = 200, conc_L = c(.1, .1, .01))
  counts <- list(
    "river water" = rbind(A = c(1, 4), B = c(10, 0), C = c(1, 0)),
    "field blank" = rbind(offsite = c(0, 0), CRR_blank = c(4, 2)),
    "lab blank" = rbind(c(0, 0), c(1, 3))
  )
  x <- river_blank_sensitivity(samples, counts)
  field <- filter(x, group == "field blank")
  overall <- filter(x, grouping == "overall")
  testthat::expect_equal(c(field$n_samples, field$n_zero, field$mean_count), c(2, 1, 3))
  testthat::expect_identical(overall$method, c("By polymer at aliquot scale", "Total count at aliquot scale",
                                             "Total count at whole-sample scale", "By polymer at aliquot scale"))
  testthat::expect_identical(overall$scenario, c(rep("All field blanks", 3), "River campaign field blanks"))
  testthat::expect_equal(overall$n_field_blanks, c(2L, 2L, 2L, 1L))
  testthat::expect_equal(overall$uncorrected_mean_L, rep(.07, 4))
  testthat::expect_equal(overall$corrected_mean_L, c(28, 22, 34, 20) / 600)
  testthat::expect_equal(overall$percent_change, 100 * (c(28, 22, 34, 20) / 42 - 1))
  testthat::expect_equal(overall$n_below_field_median[1], 1L)
  testthat::expect_equal(overall$n_below_field_p95[1], 2L)
  for (name in names(bases)) {
    corrected <- river_blank_sensitivity(bases[[name]]$samples, matrices[[name]])
    rows <- corrected[corrected$grouping != "blank_type", ]
    testthat::expect_true(all(rows$percent_change <= 0))
    if (name == "main") {
      testthat::expect_equal(round(filter(rows, grouping == "overall")$corrected_mean_L, 3),
                             c(.283, .256, .308, .278))
    }
  }
})

testthat::test_that("sample-level permutation analyses and the flow data are usable on both bases", {
  flow <- read_river_daily_flow()
  for (name in names(bases)) {
    basis <- bases[[name]]
    a <- river_analyze_concentrations(basis, large, matrices[[name]], B = 100L, permutations = 99L)
    testthat::expect_equal(nrow(a$permanova), 2L)
    testthat::expect_true(all(is.finite(a$permanova$p)))
    testthat::expect_equal(length(unique(a$permanova$n_samples)), 1L)
    fibers <- filter(a$source_evidence, feature == "fiber")
    testthat::expect_equal(nrow(fibers), length(RIVERS))
    testthat::expect_equal(unique(fibers$test_n_samples), sum(fibers$n_samples))
    testthat::expect_lte(sum(fibers$n_samples), nrow(basis$samples))
    summary <- filter(a$concentration_summary, grouping == "overall")
    testthat::expect_equal(summary$volume_L, nrow(basis$samples) * SAMPLE_VOLUME_L)

    label <- river_window_label(basis$window, basis$right_open)
    plotted <- river_concentration_flow_data(basis$samples, large$all, flow, label)
    testthat::expect_false(anyDuplicated(plotted[c("panel", "river", "date")]) > 0L)
    testthat::expect_equal(plotted$flow_plot_L / plotted$flow_scale, plotted$flow_m3_s)
    testthat::expect_equal(sum(filter(plotted, panel == label)$n_samples, na.rm = TRUE),
                           nrow(basis$samples))
    testthat::expect_equal(sum(filter(plotted, panel != label)$n_samples, na.rm = TRUE),
                           nrow(large$all))
    testthat::expect_identical(unique(plotted$aggregation[!is.na(plotted$n_samples)]),
                               "mean across samples per date")
    panel_b <- filter(plotted, panel != label, !is.na(n_samples))
    expected <- aggregate(conc_L ~ river + date, large$all, mean)
    testthat::expect_true(any(panel_b$n_samples > 1))
    testthat::expect_equal(panel_b$conc_L,
                           left_join(select(panel_b, river, date), expected, by = c("river", "date"))$conc_L)
  }
})

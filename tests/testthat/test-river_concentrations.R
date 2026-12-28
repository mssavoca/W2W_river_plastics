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
  testthat::expect_equal(nrow(main), 56L)
  testthat::expect_equal(nrow(raw), 57L)
  testthat::expect_equal(sum(raw$observed_particles), 3777)
  testthat::expect_equal(setdiff(raw$id, main$id), "SRR20250303SD")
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
  testthat::expect_false(comparison$has_particle_records)
  testthat::expect_equal(comparison$qc_all_lengths_count, 0L)
  testthat::expect_true(is.na(comparison$inside_limits_count))
})

testthat::test_that("raw ANOVA reproduces the manuscript and main fits the same model", {
  raw <- river_concentration_anova(bases$raw$samples)
  overall <- filter(raw$anova, term == "overall")
  river <- filter(raw$anova, term == "river")
  testthat::expect_equal(c(overall$df, overall$df_residual), c(5, 51))
  testthat::expect_equal(round(overall$f, 2), 1.01)
  testthat::expect_equal(round(overall$p, 3), .421)
  testthat::expect_equal(round(overall$r2, 2), .09)
  testthat::expect_equal(round(river$f, 2), 1.10)
  testthat::expect_equal(round(river$p, 3), .356)
  testthat::expect_true(all(raw$anova_coefficients$reference_river == "San Lorenzo"))
  testthat::expect_false("riverSan Lorenzo" %in% raw$anova_coefficients$term)

  main <- river_concentration_anova(bases$main$samples)$anova
  testthat::expect_equal(main$n_zero, rep(0L, 4))
  testthat::expect_equal(main$df_residual, rep(50L, 4))
  samples <- bases$main$samples
  samples$conc_L[1] <- 0
  explicit <- river_concentration_anova(samples)
  refit <- river_concentration_anova(samples[-1, ])
  testthat::expect_equal(explicit$anova$n_zero, rep(1L, 4))
  testthat::expect_equal(explicit$anova$zero_ids, rep(samples$id[1], 4))
  testthat::expect_equal(explicit$anova_coefficients$estimate, refit$anova_coefficients$estimate)
})

testthat::test_that("large-only duplicate handling preserves particles and explains Table 1", {
  testthat::expect_equal(sum(large$all$observed_particles), 236)
  testthat::expect_equal(sum(large$named$observed_particles), 236)
  testthat::expect_false(anyDuplicated(large$all$id) > 0L)
  testthat::expect_setequal(filter(large$duplicates, !changes_variant)$id,
                            c("SLR20240122LS", "SRR20240205LD"))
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

testthat::test_that("blank correction includes zero blanks and floors before scaling", {
  samples <- tibble(id = c("A", "B"), river = factor(c("Pajaro", "Pajaro"), RIVERS),
                    observed_particles = c(5, 10), aliquot_factor = c(4, 2),
                    volume_L = c(200, 200), conc_L = c(.1, .1))
  counts <- list(
    "river water" = rbind(A = c(1, 4), B = c(10, 0)),
    "field blank" = rbind(c(0, 0), c(4, 2)),
    "lab blank" = rbind(c(0, 0), c(1, 3))
  )
  x <- river_blank_sensitivity(samples, counts)
  field <- filter(x, group == "field blank")
  overall <- filter(x, grouping == "overall")
  testthat::expect_equal(c(field$n_samples, field$n_zero, field$mean_count), c(2, 1, 3))
  testthat::expect_equal(overall$uncorrected_mean_L, .1)
  testthat::expect_equal(overall$corrected_mean_L, .07)
  testthat::expect_equal(overall$percent_change, -30)
  testthat::expect_equal(overall$n_below_field_median, 0L)
  testthat::expect_equal(overall$n_below_field_p95, 1L)
  for (name in names(bases)) {
    corrected <- river_blank_sensitivity(bases[[name]]$samples, matrices[[name]])
    rows <- corrected[corrected$grouping != "blank_type", ]
    testthat::expect_true(all(rows$percent_change <= 0))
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
  }
})

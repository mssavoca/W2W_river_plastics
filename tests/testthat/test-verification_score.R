verification_old_wd <- setwd(testthat::test_path("../.."))
withr::defer(setwd(verification_old_wd), testthat::teardown_env())
source("R/verification_score.R", local = TRUE)

verification_test_design <- verification_design()
verification_test_csv <- verification_read(VERIFICATION_INPUT)

verification_fixture <- function(name) verification_read(file.path(QAQC_OUTPUT, "..", "revision2", name))
verification_test_sheet <- verification_fixture("verification_sheet.csv")
verification_test_key <- verification_fixture("verification_key.csv")

testthat::test_that("the existing blind sheet and key work and no templates are written", {
  out <- withr::local_tempdir()
  testthat::expect_message(run_verification(out = out), "Fill verified_class on all 270 rows")
  testthat::expect_length(list.files(out), 0L)
  sheet <- verification_test_sheet
  testthat::expect_identical(names(sheet)[1:3], VERIFICATION_ANALYST)
  testthat::expect_length(intersect(VERIFICATION_SOFTWARE, names(sheet)), 0L)
  testthat::expect_false(identical(sheet$sample_id, verification_test_csv$sample_id))
  testthat::expect_null(verification_validate(sheet, verification_test_design, verification_test_key))
  withr::local_envvar(W2W_PARTICLE_EXPORT = "june")
  testthat::expect_error(run_verification(out = out), "historical verification design")
  testthat::expect_length(list.files(out), 0L)
})

testthat::test_that("missing, changed, duplicated and incompletely reviewed rows are rejected", {
  original <- verification_test_csv
  validate <- function(data) verification_validate(data, verification_test_design)
  testthat::expect_null(validate(original))
  testthat::expect_error(validate(original[-1, ]), "same 270 rows")
  tampered <- mutate(original, particle_id = replace(particle_id, 1L, "999999"))
  testthat::expect_error(validate(tampered), "unchanged particle and sample IDs")
  testthat::expect_error(validate(bind_rows(original[1, ], original[-2, ])), "unchanged")
  testthat::expect_error(validate(mutate(original, verified_ok = "maybe")), "yes, no or uncertain")
  testthat::expect_error(validate(mutate(original, verified_ok = "no")), "Fill verified_class")
  testthat::expect_error(validate(mutate(original, verified_ok = "no", verified_class = "typo")),
                         "Unrecognized verified_class")
  testthat::expect_error(validate(mutate(original, polymer_group = "other")), "metadata changed")
})

testthat::test_that("a blind sheet with classes only is scored against the key", {
  key <- verification_test_key
  sheet <- verification_test_sheet
  truth <- key$polymer_group[match(paste(sheet$sample_id, sheet$particle_id, sheet$river_sample_id),
                                   paste(key$sample_id, key$particle_id, key$river_sample_id))]
  sheet$verified_class <- truth
  pa <- which(truth == "polyamide")
  sheet$verified_class[pa[1:3]] <- c("polyacrylamide", "Protein", "uncertain")
  scored <- verification_validate(sheet, verification_test_design, key)
  testthat::expect_equal(as.integer(table(scored$verified_ok)[c("no", "uncertain", "yes")]), c(2L, 1L, 267L))
  testthat::expect_setequal(scored$confirmed_group[scored$verified_ok != "yes"], c("other", "nonplastic", "unresolved"))
  score <- function(data) verification_validate(data, verification_test_design, key)
  testthat::expect_error(score(mutate(sheet, verified_class = replace(verified_class, 1L, ""))), "all 270 rows")
  testthat::expect_error(score(mutate(sheet, verified_class = replace(verified_class, 1L, "typo"))), "Unrecognized")
})

testthat::test_that("full and blind submissions agree, and correction uses finite strata sizes", {
  out <- withr::local_tempdir()
  sheet_path <- file.path(out, "reviewed.csv")
  key_path <- file.path(QAQC_OUTPUT, "..", "revision2", "verification_key.csv")
  key <- verification_test_key
  sheet <- verification_test_sheet
  reviewed <- mutate(verification_test_csv, verified_ok = "yes")
  pe <- which(reviewed$polymer_group == "PE" & reviewed$length_class == "[115,150)")
  reviewed$verified_ok[pe[1:2]] <- c("no", "uncertain")
  reviewed$verified_class[pe[1]] <- "polypropylene"
  index <- verification_match_ids(sheet, reviewed, "Blind sheet")
  sheet[VERIFICATION_ANALYST] <- reviewed[index, VERIFICATION_ANALYST]
  run_scoring <- run_verification
  read_fixture <- function(path) if (identical(path, sheet_path)) sheet else key
  environment(run_scoring) <- list2env(list(verification_read = read_fixture),
                                       parent = environment(run_verification))
  full <- verification_validate(reviewed, verification_test_design)
  blind <- verification_validate(sheet, verification_test_design, key)
  joined <- inner_join(sheet, key, by = VERIFICATION_IDS)
  testthat::expect_equal(blind, verification_validate(joined, verification_test_design))
  testthat::expect_equal(arrange(blind, sample_id, particle_id), arrange(full, sample_id, particle_id))
  testthat::expect_message(result <- run_scoring(sheet_path, key_path, out = out, n_boot = 250L),
                           "Scored 270 reviewed particles across 18 strata \\(1 uncertain\\)")
  testthat::expect_true(all(file.exists(file.path(out, paste0("verification_", names(result), ".csv")))))
  pe_size <- filter(verification_test_design$strata, polymer_group == "PE",
                    length_class == "[115,150)")$n_available
  shares <- result$shares
  testthat::expect_equal(filter(shares, confirmed_group == "PP")$weighted_count,
                         1167 + pe_size / c(15, 14))
  testthat::expect_equal(filter(shares, confirmed_group == "unresolved")$weighted_count,
                         c(pe_size / 15, 0))
  testthat::expect_equal(summarise(shares, total = sum(weighted_count), .by = scenario)$total,
                         c(3085, 3085))
  pp <- filter(shares, confirmed_group == "PP")
  testthat::expect_equal(pp$reported_mean_low95_percent, rep(31.35132675727757, 2))
  testthat::expect_equal(pp$reported_mean_high95_percent, rep(41.7909463156192, 2))
  testthat::expect_equal(pp$materially_changed, c(FALSE, FALSE))
  testthat::expect_true(all(pp$corrected_low95_percent <= pp$corrected_high95_percent))
  precision <- filter(result$precision, polymer_group == "PE")
  testthat::expect_equal(precision$precision, c(43 / 45, 43 / 44))
  testthat::expect_equal(precision$weighted_precision, 1 - pe_size / 548 * c(2 / 15, 1 / 14))
  testthat::expect_true(all(precision$wilson_low95 < precision$precision &
                              precision$precision < precision$wilson_high95))
})

testthat::test_that("the exclusion scenario exposes an unadjudicated stratum", {
  reviewed <- verification_test_csv |>
    mutate(verified_ok = if_else(polymer_group == "PS" & length_class == "[150,212)",
                                 "uncertain", "yes"))
  validated <- verification_validate(reviewed, verification_test_design)
  scored <- verification_score(validated, verification_test_design, n_boot = 25L)
  shares <- filter(scored$shares, scenario == "uncertain_excluded")
  testthat::expect_true(all(is.na(shares$corrected_percent)))
  testthat::expect_equal(unique(shares$n_empty_strata), 1L)
  precision <- filter(scored$precision, scenario == "uncertain_excluded", polymer_group == "PS")
  testthat::expect_equal(precision$precision, 1)
  testthat::expect_true(is.na(precision$weighted_precision))
})

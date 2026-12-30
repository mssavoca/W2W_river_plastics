lattice_old_dir <- setwd(testthat::test_path("../.."))
withr::defer(setwd(lattice_old_dir), testthat::teardown_env())
source("R/psd_lattice.R", local = TRUE)

lattice_test_atoms <- sort(unique(round(c(25, lattice_diameter(rep(0:20, each = 21),
                                                              rep(0:20, times = 21))), 2)))
lattice_test_support <- lattice_support(lattice_test_atoms)

testthat::test_that("the grouped likelihood recovers the slope of simulated lattice data", {
  set.seed(74)
  target <- -2.5
  for (estimator in c("atom_interval", "pixel_interval")) {
    spec <- lattice_spec(estimator, c(115, 480), lattice_test_support)
    lo <- head(spec$edges, -1)
    hi <- tail(spec$edges, -1)
    probability <- lattice_integral(lo, hi, target) / lattice_integral(lo[1], tail(hi, 1), target)
    testthat::expect_equal(sum(probability), 1)
    counts <- rmultinom(1, 100000, probability)
    fit <- lattice_fit(counts, spec)
    testthat::expect_lt(abs(fit - target), 0.035)
    objective <- function(a) {
      p <- lattice_integral(lo, hi, a) / lattice_integral(lo[1], tail(hi, 1), a)
      -sum(counts * log(p))
    }
    testthat::expect_equal(unname(fit), unname(optimize(objective, c(-10, 5), tol = 1e-9)$minimum),
                           tolerance = 1e-6)
  }
})

testthat::test_that("nominal limits within one observed atom gap cannot change fit or correction", {
  low <- lattice_spec("atom_interval", c(105, 480), lattice_test_support)
  high <- lattice_spec("atom_interval", c(115, 480), lattice_test_support)
  testthat::expect_identical(low$window, high$window)
  testthat::expect_identical(low$edges, high$edges)
  counts <- matrix(seq_along(low$x), ncol = 1)
  a <- lattice_fit(counts, low)
  testthat::expect_identical(a, lattice_fit(counts, high))
  testthat::expect_identical(lattice_cf(a, low$window), lattice_cf(a, high$window))
})

testthat::test_that("unit aliquot weights reproduce unweighted fits for every candidate", {
  set.seed(52)
  parts <- tibble(length_um = sample(lattice_test_atoms, 1000, replace = TRUE),
                  river = factor(RIVERS[1], RIVERS), date = as.Date("2026-01-01") + rep(0:3, 250),
                  aliquot_factor = 1, conc_L = 0)
  boot <- psd_date_bootstrap(parts, n_boot = 30)
  for (estimator in LATTICE_ESTIMATORS) {
    spec <- lattice_spec(estimator, c(115, 480), lattice_test_support)
    weighted <- lattice_estimate(parts, spec, boot, "weighted")[[RIVERS[1]]]
    unweighted <- lattice_estimate(parts, spec, boot, "unweighted")[[RIVERS[1]]]
    testthat::expect_identical(weighted$slope, unweighted$slope)
    testthat::expect_identical(weighted$se, unweighted$se)
    if (estimator == "continuous") {
      legacy <- tpl_mle(parts$length_um, 115, 480)[["a_psd"]]
      testthat::expect_equal(weighted$slope[1], legacy, tolerance = 1e-4)
    }
  }
})

testthat::test_that("closed-form correction matches numerical integration including a = -1", {
  source_window <- c(109.60, 479.49)
  target_window <- c(1, 5000)
  slopes <- c(-3.1, -2, -1.00000001, -1, -0.99999999, 0.7)
  numeric_cf <- vapply(slopes, function(a) {
    integrate(function(x) x^a, target_window[1], target_window[2], rel.tol = 1e-10)$value /
      integrate(function(x) x^a, source_window[1], source_window[2], rel.tol = 1e-10)$value
  }, numeric(1))
  testthat::expect_equal(lattice_cf(slopes, source_window, target_window), numeric_cf,
                         tolerance = 1e-9)
  testthat::expect_equal(lattice_cf(-1, source_window), log(5000) / log(479.49 / 109.60))
})

testthat::test_that("the measurement rule reproduces the diagnostic lattice atoms", {
  examples <- c(60.36, 80.90, 95.71, 104.06, 115.14)
  testthat::expect_equal(round(lattice_diameter(c(1, 2, 2, 3, 3), c(1, 1, 2, 1, 2)), 2), examples)
  testthat::expect_equal(lattice_rasterize(c(52, 52), c(0.6, 0.4), c(0, pi / 4),
                                           c(0, 0.5), c(0, 0.5)), c(75, 60.36))
})

testthat::test_that("Paule-Mandel is recomputed separately for each bootstrap draw", {
  a <- cbind(c(-2, -2, -2, -2), c(-1, -2, -3, -4), c(-1, -2, -3, -4))
  v <- cbind(rep(0.1, 4), rep(0.1, 4), rep(0.3, 4))
  pooled <- lattice_partial_pool(a, v)
  testthat::expect_equal(pooled$tau2, c(0, 5 / 3 - 0.1, 5 / 3 - 0.3), tolerance = 1e-8)
  testthat::expect_equal(pooled$center, c(-2, -2.5, -2.5))
  testthat::expect_equal(unname(pooled$slopes[, 2]),
                         -2.5 + (1 - 0.1 / (5 / 3)) * (a[, 2] + 2.5), tolerance = 1e-8)
})

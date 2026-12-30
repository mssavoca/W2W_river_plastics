cc <- new.env()
withr::with_dir(file.path("..", ".."), sys.source("R/censored_concentration.R", envir = cc))

test_that("reverse KM retains the unresolved common-limit mass", {
  km <- cc$censored_km(c(1, 1, 2, 4), c(FALSE, FALSE, TRUE, TRUE),
                       c(median = .5, p75 = .75, p90 = .9))
  expect_equal(km$tail_mass, .5)
  expect_equal(km$mean, c(lower = 1.5, upper = 2))
  expect_equal(km$identified, c(median = FALSE, p75 = TRUE, p90 = TRUE))
  expect_equal(km$q_lower, c(median = 0, p75 = 2, p90 = 4))
  expect_equal(km$q_upper, c(median = 1, p75 = 2, p90 = 4))
  all_censored <- cc$censored_km(rep(1, 3), rep(FALSE, 3))
  expect_equal(all_censored$mean, c(lower = 0, upper = 1))
  expect_false(any(all_censored$identified))
})

test_that("reverse KM redistributes risk at different censoring limits", {
  obs <- c(7, 5, 4, 2, 1)
  detected <- c(TRUE, FALSE, TRUE, TRUE, FALSE)
  km <- cc$censored_km(obs, detected, c(p25 = .25, median = .5, p75 = .75, p90 = .9))
  expect_equal(km$tail_mass, 4 / 15)
  expect_equal(km$mean, c(lower = 3, upper = 3 + 4 / 15))
  expect_equal(km$q_upper, c(p25 = 1, median = 2, p75 = 4, p90 = 7))
  fit <- survival::survfit(survival::Surv(-obs, detected) ~ 1)
  expect_equal(km$tail_mass, tail(fit$surv, 1))
})

test_that("Helsel-Cohn positions match the published multiple-limit example", {
  # https://rdrr.io/cran/NADA/man/hc.ppoints.html
  obs <- c(.5, .5, 1, 1.5, 5, 10, 100)
  detected <- c(FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE)
  expected <- c(2 / 21, 20 / 63, 4 / 9, 2 / 7, 19 / 28, 11 / 14, 25 / 28)
  expect_equal(cc$censored_hc(obs, detected), expected)
  if (requireNamespace("NADA", quietly = TRUE)) {
    expect_equal(cc$censored_ros(obs, detected), NADA::ros(obs, !detected)$modeled)
  } else if (requireNamespace("NADA2", quietly = TRUE)) {
    expect_equal(cc$censored_ros(obs, detected), NADA2::ros(obs, !detected)$modeled)
  }
})

test_that("ROS imputes along the detected-value line and keeps detections", {
  z <- qnorm(c(.55, .7, .85))
  obs <- c(.9, .9, exp(2 * z))
  detected <- c(FALSE, FALSE, TRUE, TRUE, TRUE)
  expected <- c(exp(2 * qnorm(c(2 / 15, 4 / 15))), obs[detected])
  expect_equal(cc$censored_ros(obs, detected), expected)
  expect_null(cc$censored_ros(obs[-5], detected[-5]))

  # Even a censor above the largest detection stays in the analysis.
  highest_censor <- cc$censored_ros(c(obs, 20), c(detected, FALSE))
  expect_length(highest_censor, 6)
  expect_equal(highest_censor[3:5], obs[detected])
})

test_that("the left-censored likelihood agrees with survreg", {
  obs <- c(rep(1, 5), 1.2, 1.8, 2.3, 3.5)
  detected <- obs > 1
  fit <- cc$censored_lognormal(obs, detected)
  reference <- survival::survreg(survival::Surv(obs, detected, type = "left") ~ 1,
                                 dist = "lognormal")
  expect_identical(fit$status, "ok")
  expect_equal(fit$par, unname(c(coef(reference), log(reference$scale))), tolerance = 1e-6)
  expect_equal(cc$censored_bvn(.3, 0), pnorm(.3)^2)
  expect_equal(cc$censored_bvn(0, .5), 1 / 3)
})

test_that("date resampling preserves complete clusters within rivers", {
  set.seed(41)
  dates <- list(1:2, 3:4, 5:6, 7L)
  draws <- cc$censored_bootstrap(dates, c("A", "A", "B", "B"), 25L)
  expect_length(draws, 25)
  expect_true(all(vapply(draws, function(draw) {
    all(draw[1:2] %in% dates[1:2]) && all(draw[3:4] %in% dates[3:4])
  }, logical(1))))
  expect_true(any(vapply(draws, anyDuplicated, integer(1)) > 0))
})

test_that("Peto-Peto scores tie unresolved values and score detected ranks", {
  expect_equal(cc$censored_peto_scores(c(1, 1, 2, 4), c(FALSE, FALSE, TRUE, TRUE)),
               c(-.5, -.5, .25, .75))
})

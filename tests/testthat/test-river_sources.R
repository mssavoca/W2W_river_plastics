old_source_dir <- setwd(testthat::test_path("../.."))
withr::defer(setwd(old_source_dir), testthat::teardown_env())
source("R/river_sources.R", local = TRUE)
src_particles <- read_river_particles(); src_lim <- size_limits(src_particles)
src_d <- source_particles(src_particles, src_lim); src_x <- source_date_counts(src_d)

testthat::test_that("the source analysis uses the main-text particles, by date", {
  testthat::expect_equal(nrow(src_d), sum(in_limits(src_particles$length_um, src_lim)))
  testthat::expect_equal(dplyr::n_distinct(src_d$date_id), 30L)
  testthat::expect_equal(nrow(src_x$counts), 25L)
  testthat::expect_true(all(rowSums(src_x$counts) >= SOURCE_MIN_PARTICLES))
  testthat::expect_equal(rownames(src_x$counts), src_x$meta$date_id)
  testthat::expect_equal(sum(source_particles(src_particles, src_lim, "no_pre")$pre_ds), 0L)
})

testthat::test_that("the adjusted Rand index is 1 for identical groupings and 0 by chance", {
  g <- rep(1:4, each = 5)
  testthat::expect_equal(adjusted_rand(g, letters[g]), 1)
  set.seed(1); testthat::expect_lt(abs(mean(replicate(500, adjusted_rand(g, sample(g))))), 0.02)
})

testthat::test_that("the tests find rivers when each river has its own particle type", {
  set.seed(1); x <- src_x
  fake <- diag(4)[as.integer(x$meta$river), ] * 60 + 5
  fake[] <- rpois(length(fake), fake); colnames(fake) <- letters[1:4]
  x$counts <- fake; rownames(x$counts) <- x$meta$date_id
  r <- source_clustering(x, 199L, 50L)$tests
  testthat::expect_equal(r$statistic[r$test == "Clusters of dates vs. river"][1], 1)
  testthat::expect_lt(source_permanova(hellinger(x$counts), x$meta, "", 199L)$p, 0.01)
})

testthat::test_that("the dendrogram segments cover every merge", {
  tree <- hclust(dist(hellinger(src_x$counts)), "ward.D2"); s <- dendrogram_segments(tree)
  testthat::expect_equal(nrow(s), 3 * (nrow(src_x$counts) - 1))
  testthat::expect_equal(max(s$xend), max(tree$height))
})

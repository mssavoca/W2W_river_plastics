# Do the four rivers carry different kinds of particles? The sampling date is the
# unit of analysis, because particles collected on one date are not independent.
# Methods: hierarchical clustering of dates, PERMANOVA, random forest, mixed models
# and UMAP (UMAP is a picture, not a test).
# Run from the repository root: Rscript R/river_sources.R

suppressPackageStartupMessages({library(tidyr); library(ggplot2); library(patchwork)})
if (!exists("read_river_samples")) source("R/river_data.R")

SOURCE_SEED <- 20261228L
SOURCE_MIN_PARTICLES <- 10L     # dates with fewer particles have unstable shares
SOURCE_SETS <- c(all = "All scans", no_pre = "Without scans made before density separation")
SOURCE_COLORS <- c("San Lorenzo" = "#0072B2", Pajaro = "#D55E00", Salinas = "#009E73", Carmel = "#CC79A7")
SOURCE_POLYMERS <- c("poly(propylene)" = "Polypropylene", "poly(ethylene)" = "Polyethylene",
                     "poly(acrylamide/amid)s" = "Polyamide",
                     "polystyrenes (polyphenylethylenes, -methylstyrene)" = "Polystyrene",
                     "poly(esters/ethers/diglycidylethers/terephthalates)s" = "Polyester")

# Particles inside the size limits, with the grouped polymer and the date label.
source_particles <- function(particles, lim, set = "all") {
  d <- particles[in_limits(particles$length_um, lim), ]
  if (set == "no_pre") d <- d[!d$pre_ds, ]
  d |> mutate(polymer_group = unname(coalesce(SOURCE_POLYMERS[polymer], "Other")),
              type = paste(polymer_group, shape), date_id = paste(river, date))
}

# Particle counts by date and type, for dates with enough particles.
source_date_counts <- function(d) {
  counts <- as.data.frame.matrix(table(d$date_id, d$type)) |> as.matrix()
  counts <- counts[rowSums(counts) >= SOURCE_MIN_PARTICLES, , drop = FALSE]
  counts <- counts[, order(-colSums(counts)), drop = FALSE]
  meta <- distinct(d, date_id, river, date, season)
  list(counts = counts, meta = meta[match(rownames(counts), meta$date_id), ])
}

hellinger <- function(counts) sqrt(counts / rowSums(counts))

# Adjusted Rand index: 1 = identical groupings, 0 = agreement expected by chance.
adjusted_rand <- function(a, b) {
  t <- table(a, b); pairs <- function(x) sum(choose(x, 2))
  expected <- pairs(rowSums(t)) * pairs(colSums(t)) / choose(sum(t), 2)
  (pairs(t) - expected) / ((pairs(rowSums(t)) + pairs(colSums(t))) / 2 - expected)
}

source_test_row <- function(test, statistic_name, statistic, p = NA_real_, detail = NA_character_) {
  tibble(test, statistic_name, statistic = unname(statistic), p = unname(p), detail)
}

# Ward clustering of dates: agreement with river, stability, and excess over counting noise.
source_clustering <- function(x, permutations = 9999L, resamples = 1000L) {
  y <- hellinger(x$counts); distance <- dist(y); tree <- hclust(distance, "ward.D2")
  silhouette <- vapply(2:8, function(k) mean(cluster::silhouette(cutree(tree, k), distance)[, 3]), 0)
  best <- which.max(silhouette) + 1L
  agree <- bind_rows(lapply(unique(c(best, 4L)), function(k) {
    cl <- cutree(tree, k); observed <- adjusted_rand(cl, x$meta$river)
    null <- replicate(permutations, adjusted_rand(cl, sample(x$meta$river)))
    source_test_row("Clusters of dates vs. river", "adjusted Rand index", observed,
                    (1 + sum(null >= observed)) / (permutations + 1), paste(k, "clusters"))
  }))
  n <- rowSums(x$counts); best_cl <- cutree(tree, best)
  resampled <- replicate(resamples, {
    z <- t(apply(x$counts, 1, function(v) rmultinom(1, sum(v), v)))
    adjusted_rand(cutree(hclust(dist(hellinger(z)), "ward.D2"), best), best_cl)
  })
  pooled <- colSums(x$counts) / sum(x$counts); observed <- mean(distance)
  noise <- replicate(resamples, mean(dist(hellinger(t(vapply(n, function(m) rmultinom(1, m, pooled)[, 1],
                                                              numeric(length(pooled))))))))
  list(tree = tree, tests = bind_rows(
    source_test_row("Silhouette width", "mean silhouette width", max(silhouette), detail = paste(best, "clusters")),
    agree,
    source_test_row("Cluster stability", "mean adjusted Rand index", mean(resampled), detail = paste(best, "clusters")),
    source_test_row("Variation among dates vs. counting noise", "mean Hellinger distance", observed,
                    (1 + sum(noise >= observed)) / (resamples + 1), sprintf("%.3f expected from counting", mean(noise)))))
}

# Shape and size summaries per date, scaled to the spread of the composition columns.
source_features <- function(d, x) {
  traits <- d |> group_by(date_id) |>
    summarise(fiber = mean(shape == "fiber"), length = mean(log(length_um)), length_sd = sd(log(length_um)),
              aspect = mean(log(aspect_ratio)), .groups = "drop")
  y <- hellinger(x$counts)
  cbind(y, scale(as.matrix(traits[match(rownames(y), traits$date_id), -1])) * mean(apply(y, 2, sd)))
}

source_permanova <- function(y, meta, label, permutations = 9999L) {
  a <- vegan::adonis2(dist(y) ~ season + river, meta, permutations = permutations, by = "margin")
  source_test_row("PERMANOVA by river", "R2", a["river", "R2"], a["river", "Pr(>F)"], label)
}

# Share of dates whose river a random forest predicts when that date is held out (out of bag).
source_forest <- function(y, river, repeats = 10L, permutations = 400L) {
  d <- as.data.frame(y); names(d) <- paste0("v", seq_along(d))
  accuracy <- function(r) mean(ranger::ranger(x = d, y = r, num.trees = 500, num.threads = 2,
                                              seed = sample.int(1e6, 1))$predictions == r)
  observed <- mean(replicate(repeats, accuracy(river)))
  null <- replicate(permutations, accuracy(sample(river)))
  source_test_row("Random forest", "share of dates assigned to the right river", observed,
                  (1 + sum(null >= observed)) / (permutations + 1), sprintf("%.2f expected by chance", mean(null)))
}

# Power of the PERMANOVA if a share of every river's particles were a river-specific type.
source_power <- function(x, shares = c(0.1, 0.2), simulations = 300L, permutations = 199L) {
  basis <- qr.Q(qr(model.matrix(~ season + river, x$meta))); base <- basis[, 1:2]; extra <- basis[, -(1:2)]
  n <- nrow(x$counts)
  f <- function(y) { between <- sum(crossprod(extra, y)^2)
    between / (sum(y^2) - sum(crossprod(base, y)^2) - between) }
  types <- paste(c("Polypropylene", "Polystyrene", "Polyethylene", "Polyamide"), "fragment")
  own <- cbind(seq_len(n), match(types[as.integer(x$meta$river)], colnames(x$counts)))
  bind_rows(lapply(shares, function(share) {
    hits <- replicate(simulations, {
      moved <- matrix(rbinom(length(x$counts), x$counts, share), n)
      z <- x$counts - moved; z[own] <- z[own] + rowSums(moved); y <- hellinger(z)
      observed <- f(y)
      (1 + sum(replicate(permutations, f(y[sample.int(n), ])) >= observed)) / (permutations + 1) <= 0.05
    })
    source_test_row("Power of the PERMANOVA", "power", mean(hits),
                    detail = sprintf("%g%% of particles river-specific", 100 * share))
  }))
}

# Binomial mixed models: how much of the variation in each share lies between rivers?
source_mixed_models <- function(d) {
  features <- c("Fiber", unname(SOURCE_POLYMERS), "Other")
  fit <- function(formula, z) suppressMessages(suppressWarnings(
    lme4::glmer(formula, z, binomial, control = lme4::glmerControl(optimizer = "bobyqa"))))
  bind_rows(lapply(features, function(feature) {
    z <- d |> mutate(hit = if (feature == "Fiber") shape == "fiber" else polymer_group == feature) |>
      summarise(k = sum(hit), n = n(), .by = c(id, date_id, river, season))
    levels <- fit(cbind(k, n - k) ~ season + (1 | river) + (1 | date_id) + (1 | id), z)
    v <- vapply(c("river", "date_id", "id"), function(g) lme4::VarCorr(levels)[[g]][1], 0)
    full <- fit(cbind(k, n - k) ~ season + river + (1 | date_id) + (1 | id), z)
    reduced <- fit(cbind(k, n - k) ~ season + (1 | date_id) + (1 | id), z)
    shares <- z |> summarise(percent = 100 * sum(k) / sum(n), .by = river)
    tibble(feature, !!!setNames(as.list(shares$percent[match(RIVERS, shares$river)]), paste0("percent_", RIVERS)),
           sd_river = sqrt(v[[1]]), sd_date = sqrt(v[[2]]), sd_sample = sqrt(v[[3]]),
           river_share = v[[1]] / sum(v), n_samples = nrow(z), n_dates = n_distinct(z$date_id),
           p = pchisq(2 * as.numeric(logLik(full) - logLik(reduced)), 3, lower.tail = FALSE))
  })) |> mutate(p_adjusted = p.adjust(p, "BH"))
}

source_umap_data <- function(d, x, y) {
  embed <- function(m, neighbors) {
    u <- uwot::umap(m, n_neighbors = neighbors, min_dist = 0.3, n_threads = 1, seed = SOURCE_SEED)
    tibble(umap1 = u[, 1], umap2 = u[, 2])
  }
  p <- d[d$date_id %in% rownames(x$counts), ]
  m <- cbind(model.matrix(~ polymer_group - 1, p),
             scale(cbind(log(p$length_um), log(p$width_um), log(p$aspect_ratio))))
  m <- m + rnorm(length(m), 0, 0.01)      # separates particles with identical measurements
  bind_rows(bind_cols(panel = "A) Sampling dates", select(x$meta, date_id, river, season), embed(y, 8)),
            bind_cols(panel = "B) Single particles", select(p, date_id, river, season, type), embed(m, 30)))
}

plot_source_umap <- function(u) {
  dates <- filter(u, grepl("^A", panel)); particles <- filter(u, grepl("^B", panel))
  ggplot(mapping = aes(umap1, umap2, color = river)) +
    geom_point(data = particles, size = 0.6, alpha = 0.5) +
    geom_point(data = dates, aes(shape = season), size = 3) +
    facet_wrap(~panel, scales = "free") + scale_color_manual(values = SOURCE_COLORS) +
    labs(x = "UMAP 1", y = "UMAP 2", color = NULL, shape = NULL) +
    guides(color = guide_legend(override.aes = list(size = 3, alpha = 1))) +
    theme_bw(12) + theme(legend.position = "bottom")
}

# Line segments of a dendrogram, with leaves at 1..n on y and height on x.
dendrogram_segments <- function(tree) {
  n <- length(tree$order); pos <- numeric(n - 1); place <- function(i) if (i < 0) match(-i, tree$order) else pos[i]
  height <- function(i) if (i < 0) 0 else tree$height[i]
  bind_rows(lapply(seq_len(n - 1), function(i) {
    a <- tree$merge[i, 1]; b <- tree$merge[i, 2]; ya <- place(a); yb <- place(b); pos[i] <<- (ya + yb) / 2
    tibble(x = c(height(a), height(b), tree$height[i]), xend = tree$height[i],
           y = c(ya, yb, ya), yend = c(ya, yb, yb))
  }))
}

plot_source_clusters <- function(x, tree) {
  n <- nrow(x$counts); limits <- c(0.5, n + 0.5); river <- as.character(x$meta$river)
  label <- paste(river, format(x$meta$date, "%Y-%m-%d"))
  cells <- as.data.frame(100 * x$counts / rowSums(x$counts)) |>
    mutate(row = match(seq_len(n), tree$order)) |> pivot_longer(-row, names_to = "type", values_to = "percent")
  left <- ggplot(dendrogram_segments(tree)) + geom_segment(aes(x, y, xend = xend, yend = yend)) +
    scale_x_reverse() + scale_y_continuous(limits = limits, expand = c(0, 0)) + theme_void()
  right <- ggplot(cells, aes(factor(type, colnames(x$counts)), row, fill = percent)) + geom_tile(color = "white") +
    scale_fill_gradient(low = "#F7FBFF", high = "#08306B", name = "% of particles") +
    scale_y_continuous(breaks = seq_len(n), labels = label[tree$order], limits = limits, expand = c(0, 0),
                       position = "right") +
    labs(x = NULL, y = NULL) + theme_minimal(10) +
    theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "bottom")
  # ggplot2 accepts one color per axis label, with a warning that this is unofficial.
  right <- suppressWarnings(right + theme(axis.text.y.right = element_text(color = SOURCE_COLORS[river[tree$order]])))
  left + right + plot_layout(widths = c(1, 3))
}

source_analysis <- function(particles, lim, set) {
  set.seed(SOURCE_SEED)
  d <- source_particles(particles, lim, set); x <- source_date_counts(d); y <- source_features(d, x)
  clusters <- source_clustering(x)
  tests <- bind_rows(clusters$tests,
    source_permanova(hellinger(x$counts), x$meta, "polymer and shape"),
    source_permanova(y, x$meta, "polymer, shape and size"),
    source_forest(y, droplevels(x$meta$river)), source_power(x)) |>
    mutate(set = set, n_dates = nrow(x$counts), n_particles = sum(x$counts), .before = 1)
  list(particles = d, dates = x, features = y, tree = clusters$tree, tests = tests,
       mixed = mutate(source_mixed_models(d), set = set, .before = 1))
}

run_river_sources <- function(sets = names(SOURCE_SETS), out_data = river_output_path(),
                              out_figures = river_figure_path("si")) {
  river_check_output(out_data)
  river_check_output(out_figures, "figures")
  particles <- read_river_particles(); lim <- river_analysis_limits(particles)
  results <- lapply(setNames(sets, sets), function(s) source_analysis(particles, lim, s))
  dir.create(out_data, recursive = TRUE, showWarnings = FALSE); dir.create(out_figures, recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(bind_rows(lapply(results, `[[`, "tests")), file.path(out_data, "source_tests.csv"))
  readr::write_csv(bind_rows(lapply(results, `[[`, "mixed")), file.path(out_data, "source_mixed_models.csv"))
  main <- results$all; set.seed(SOURCE_SEED)
  u <- source_umap_data(main$particles, main$dates, main$features)
  save <- function(plot, data, name, width, height) {
    suppressWarnings(ggsave(file.path(out_figures, paste0(name, ".png")), plot, width = width, height = height,
                            dpi = 300, bg = "white"))
    readr::write_csv(data, file.path(out_figures, paste0(name, "_data.csv")))
  }
  save(plot_source_umap(u), u, "FigS_source_umap", 9, 5)
  save(plot_source_clusters(main$dates, main$tree),
       bind_cols(select(main$dates$meta, date_id, river, season), as_tibble(main$dates$counts)) |>
         slice(rev(main$tree$order)), "FigS_source_clusters", 9, 7)
  invisible(results)
}

if (sys.nframe() == 0L) run_river_sources()

# Run from the repository root with Rscript R/verification_score.R [completed.csv] [key.csv].
source("R/qaqc_revision.R", local = TRUE)

VERIFICATION_OUT <- "data_output/manuscript/revision2"
VERIFICATION_INPUT <- file.path(QAQC_OUTPUT, "verification_subsample.csv")
VERIFICATION_IDS <- c("sample_id", "particle_id", "river_sample_id")
VERIFICATION_ANALYST <- c("verified_class", "verified_ok", "analyst")
VERIFICATION_SOFTWARE <- c("polymer_group", "length_class", "material_class", "max_cor_val")
VERIFICATION_GROUPS <- c(unname(QAQC_MAIN_POLYMERS), "other")
VERIFICATION_CLASSES <- c(VERIFICATION_GROUPS, "nonplastic", "unresolved")

verification_read <- function(path) {
  readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()),
                  na = "", show_col_types = FALSE)
}

verification_design <- function() {
  bases <- read_river_concentration_bases()
  raw <- readRDS(QAQC_PARTICLES)
  recon <- qaqc_reconcile(raw, bases$raw$samples, bases$particles, bases$lim)
  design <- qaqc_verification(recon$window)
  stopifnot(nrow(design$subsample) == 270L, nrow(design$strata) == 18L,
            all(design$strata$n_drawn == 15L), sum(design$strata$n_available) == 3085L)
  list(reference = design$subsample, strata = design$strata, basis = bases$main)
}

verification_match_ids <- function(rows, reference, label) {
  if (!all(VERIFICATION_IDS %in% names(rows))) {
    stop(label, " must include sample_id, particle_id and river_sample_id.", call. = FALSE)
  }
  row_keys <- rows[VERIFICATION_IDS]
  ref_keys <- reference[VERIFICATION_IDS]
  row_keys$particle_id <- as.character(row_keys$particle_id)
  ref_keys$particle_id <- as.character(ref_keys$particle_id)
  if (nrow(rows) != nrow(reference) || anyNA(row_keys) || anyDuplicated(row_keys) ||
      nrow(anti_join(row_keys, ref_keys, by = VERIFICATION_IDS))) {
    stop(label, " must contain the same 270 rows with unchanged particle and sample IDs.",
         call. = FALSE)
  }
  left_join(row_keys, mutate(ref_keys, reference_row = row_number()),
            by = VERIFICATION_IDS, relationship = "one-to-one")$reference_row
}

verification_check_software <- function(rows, reference) {
  columns <- intersect(VERIFICATION_SOFTWARE, names(rows))
  for (column in columns) {
    supplied <- rows[[column]]
    expected <- reference[[column]]
    matches <- if (column == "max_cor_val") {
      isTRUE(all.equal(suppressWarnings(as.numeric(supplied)), expected, tolerance = 1e-10))
    } else identical(as.character(supplied), as.character(expected))
    if (!matches) stop("Software metadata changed in column ", column, ".", call. = FALSE)
  }
}

verification_class <- function(x, polymers) {
  aliases <- c(QAQC_MAIN_POLYMERS,
               setNames(VERIFICATION_GROUPS, VERIFICATION_GROUPS),
               "polypropylene" = "PP", "polyethylene" = "PE", "polystyrene" = "PS",
               "polyamides" = "polyamide", "nylon" = "polyamide",
               "polyesters" = "polyester", "PET" = "polyester", "polyester / PET" = "polyester",
               "other plastic" = "other", "nonplastic" = "nonplastic", "non-plastic" = "nonplastic",
               "non plastic" = "nonplastic", "mineral" = "nonplastic", "organic matter" = "nonplastic",
               "protein" = "nonplastic", "polyacrylamide" = "other")
  names(aliases) <- tolower(names(aliases))
  known_other <- setdiff(tolower(polymers), names(aliases))
  aliases <- c(aliases, setNames(rep("other", length(known_other)), known_other))
  unname(aliases[tolower(trimws(x))])
}

verification_validate <- function(rows, design, key = NULL) {
  reference <- design$reference
  index <- verification_match_ids(rows, reference, "The verification sheet")
  if (!all(VERIFICATION_ANALYST %in% names(rows))) {
    stop("Include verified_class, verified_ok and analyst columns.", call. = FALSE)
  }
  if (!is.null(key)) {
    key_index <- verification_match_ids(key, reference, "The verification key")
    if (!all(VERIFICATION_SOFTWARE %in% names(key))) {
      stop("The verification key is missing software metadata.", call. = FALSE)
    }
    verification_check_software(key, reference[key_index, ])
    aligned_key <- key[match(index, key_index), ]
    for (column in setdiff(VERIFICATION_SOFTWARE, names(rows))) rows[[column]] <- aligned_key[[column]]
  }
  if (!all(VERIFICATION_SOFTWARE %in% names(rows))) {
    stop("Supply verification_key.csv alongside the blind sheet or as the second argument.",
         call. = FALSE)
  }
  verification_check_software(rows, reference[index, ])
  for (column in VERIFICATION_ANALYST) rows[[column]] <- trimws(coalesce(rows[[column]], ""))
  if (all(vapply(rows[VERIFICATION_ANALYST], function(x) all(x == ""), logical(1)))) return(NULL)
  # Blind review: the analyst names the class only, and agreement is worked out from the key.
  if (all(rows$verified_ok == "")) {
    blind <- tolower(rows$verified_class)
    if (any(blind == "")) stop("Fill verified_class on all 270 rows (use uncertain if unsure).", call. = FALSE)
    unsure <- blind %in% c("uncertain", "unresolved", "unknown")
    named <- verification_class(rows$verified_class, design$basis$shapes$polymer)
    if (any(is.na(named) & !unsure)) {
      stop("Unrecognized verified_class: ", paste(unique(rows$verified_class[is.na(named) & !unsure]), collapse = ", "),
           ". Use a polymer group, an exact library class, other, nonplastic, or uncertain.", call. = FALSE)
    }
    rows$verified_ok <- case_when(unsure ~ "uncertain", named == reference$polymer_group[index] ~ "yes", TRUE ~ "no")
  }
  status <- tolower(rows$verified_ok)
  if (!all(status %in% c("yes", "no", "uncertain"))) {
    stop("Fill verified_ok on all 270 rows with yes, no or uncertain.", call. = FALSE)
  }
  wrong <- status == "no"
  if (any(wrong & rows$verified_class == "")) {
    stop("Fill verified_class wherever verified_ok is no.", call. = FALSE)
  }
  confirmed_class <- verification_class(rows$verified_class, design$basis$shapes$polymer)
  if (any(wrong & is.na(confirmed_class))) {
    stop("Unrecognized verified_class for a 'no': ",
         paste(unique(rows$verified_class[wrong & is.na(confirmed_class)]), collapse = ", "),
         ". Use a polymer group, an exact library class, other, or nonplastic.", call. = FALSE)
  }
  reference[index, ] |>
    mutate(verified_ok = status, verified_class = rows$verified_class, analyst = rows$analyst,
           confirmed_group = case_when(status == "yes" ~ polymer_group,
                                       wrong ~ confirmed_class, TRUE ~ "unresolved"))
}

verification_wilson <- function(k, n) {
  p <- ifelse(n > 0, k / n, NA_real_)
  z <- qnorm(.975)
  center <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half_width <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  cbind(low = pmax(0, center - half_width), high = pmin(1, center + half_width))
}

verification_precision <- function(strata) {
  summarize <- function(x, label) {
    k <- sum(x$n_yes)
    n <- sum(x$n_scored)
    wilson <- verification_wilson(k, n)
    w <- x$n_available / sum(x$n_available)
    p <- ifelse(x$n_scored > 0, x$n_yes / x$n_scored, NA_real_)
    stratum_ci <- verification_wilson(x$n_yes, x$n_scored)
    weighted <- sum(w * p)
    # Combine stratum Wilson limits using the method of variance estimates recovery.
    low <- max(0, weighted - sqrt(sum((w * (p - stratum_ci[, "low"]))^2)))
    high <- min(1, weighted + sqrt(sum((w * (stratum_ci[, "high"] - p))^2)))
    tibble(polymer_group = label, n_available = sum(x$n_available), n_reviewed = sum(x$n_drawn),
           n_uncertain = sum(x$n_uncertain), n_scored = n, n_yes = k,
           precision = ifelse(n > 0, k / n, NA_real_), wilson_low95 = wilson[1, "low"],
           wilson_high95 = wilson[1, "high"], weighted_precision = weighted,
           weighted_low95 = low, weighted_high95 = high,
           n_empty_strata = sum(x$n_scored == 0L),
           weighted_interval = "Stratum-weighted Wilson MOVER")
  }
  by_group <- split(strata, strata$polymer_group)
  bind_rows(c(Map(summarize, by_group, names(by_group)), list(summarize(strata, "All groups"))))
}

verification_reported <- function(basis, n_boot = 10000L) {
  counts <- river_polymer_matrices(basis)[["river water"]]
  group <- coalesce(unname(QAQC_MAIN_POLYMERS[colnames(counts)]), "other")
  counts <- t(rowsum(t(counts), group))
  proportions <- river_polymer_proportions(counts)
  # Match the published Figure 3 equal-sample mean and its original bootstrap.
  draws <- withr::with_seed(123L, river_sample_bootstrap(proportions, n_boot))
  ci <- river_bootstrap_intervals(draws) * 100
  tibble(confirmed_group = colnames(counts),
         reported_pooled_percent = 100 * unname(colSums(counts)) / sum(counts),
         reported_mean_percent = 100 * unname(colMeans(proportions)),
         reported_mean_low95_percent = unname(ci[, 1]), reported_mean_high95_percent = unname(ci[, 2]))
}

verification_scenario <- function(rows, design, reported, exclude, n_boot) {
  assigned <- rows |>
    summarise(n_yes = sum(verified_ok == "yes"), n_uncertain = sum(verified_ok == "uncertain"),
              .by = c(polymer_group, length_class))
  strata <- left_join(design$strata, assigned, by = c("polymer_group", "length_class")) |>
    mutate(n_scored = n_drawn - if (exclude) n_uncertain else 0L)
  scored <- if (exclude) filter(rows, verified_ok != "uncertain") else rows
  confusion <- tidyr::expand_grid(strata, confirmed_group = VERIFICATION_CLASSES) |>
    left_join(count(scored, polymer_group, length_class, confirmed_group, name = "reviewed_count"),
              by = c("polymer_group", "length_class", "confirmed_group")) |>
    mutate(reviewed_count = coalesce(reviewed_count, 0L),
           weighted_count = if_else(n_scored > 0, n_available * reviewed_count / n_scored, NA_real_))
  population <- sum(strata$n_available)
  empty <- sum(strata$n_scored == 0L)
  if (empty == 0L) {
    weighted <- vapply(VERIFICATION_CLASSES, function(class) {
      sum(confusion$weighted_count[confusion$confirmed_group == class])
    }, numeric(1))
    groups <- group_split(confusion, polymer_group, length_class)
    draws <- withr::with_seed(27023L, lapply(groups, function(x) {
      rmultinom(n_boot, x$n_scored[1], x$reviewed_count) * x$n_available[1] / x$n_scored[1]
    }))
    ci <- 100 * river_bootstrap_intervals(Reduce("+", draws) / population)
  } else {
    weighted <- rep(NA_real_, length(VERIFICATION_CLASSES))
    ci <- matrix(NA_real_, length(VERIFICATION_CLASSES), 2L)
  }
  shares <- tibble(confirmed_group = VERIFICATION_CLASSES, weighted_count = unname(weighted),
                   corrected_percent = 100 * weighted_count / population,
                   corrected_low95_percent = unname(ci[, 1]), corrected_high95_percent = unname(ci[, 2]),
                   population, n_empty_strata = empty) |>
    left_join(reported, by = "confirmed_group") |>
    mutate(materially_changed = corrected_percent < reported_mean_low95_percent |
             corrected_percent > reported_mean_high95_percent,
           reported_pooled_outside_mean_interval =
             reported_pooled_percent < reported_mean_low95_percent |
               reported_pooled_percent > reported_mean_high95_percent,
           material_change_rule = paste("Corrected pooled point share outside the 95% interval",
                                        "of the reported equal-sample mean share"),
           correction_rule = if (exclude) {
             "Redistribute each stratum over adjudicated rows; estimates unavailable if a stratum is empty"
           } else {
             "Count uncertain as wrong for precision and unresolved for shares"
           })
  list(precision = verification_precision(strata), shares = shares, confusion = confusion)
}

verification_score <- function(rows, design, n_boot = 10000L) {
  reported <- verification_reported(design$basis)
  results <- lapply(c(uncertain_as_wrong = FALSE, uncertain_excluded = TRUE), function(exclude) {
    verification_scenario(rows, design, reported, exclude, n_boot)
  })
  lapply(setNames(names(results[[1L]]), names(results[[1L]])), function(table) {
    bind_rows(lapply(results, "[[", table), .id = "scenario")
  })
}

verification_write_templates <- function(reference, out) {
  shuffled <- withr::with_seed(27024L, reference[sample.int(nrow(reference)), ])
  sheet <- shuffled |> select(-all_of(VERIFICATION_SOFTWARE)) |> relocate(all_of(VERIFICATION_ANALYST))
  key <- shuffled |> select(all_of(c(VERIFICATION_IDS, VERIFICATION_SOFTWARE)))
  files <- c("verification_sheet.csv", "verification_key.csv")
  for (i in seq_along(files)) {
    path <- file.path(out, files[i])
    # Preserve a sheet the analyst may already have started filling out.
    if (!file.exists(path)) readr::write_csv(list(sheet, key)[[i]], path, na = "")
  }
}

run_verification <- function(path = VERIFICATION_INPUT, key_path = NULL, out = VERIFICATION_OUT,
                             n_boot = 10000L) {
  rows <- verification_read(path)
  if (is.null(key_path) && !all(VERIFICATION_SOFTWARE %in% names(rows))) {
    candidates <- file.path(c(dirname(path), out), "verification_key.csv")
    key_path <- candidates[file.exists(candidates)][1]
    if (is.na(key_path)) key_path <- NULL
  }
  design <- verification_design()
  key <- if (!is.null(key_path)) verification_read(key_path)
  validated <- verification_validate(rows, design, key)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  verification_write_templates(design$reference, out)
  if (is.null(validated)) {
    message("Fill verified_class on all 270 rows of the blind sheet (a polymer group, library class, ",
            "other, nonplastic or uncertain) and leave verified_ok blank. If the software's answer was visible, ",
            "fill verified_ok (yes, no or uncertain) on all rows and verified_class for each no. ",
            "Use analyst to record who reviewed the row. No scores were written.")
    return(invisible(NULL))
  }
  results <- verification_score(validated, design, n_boot)
  for (name in names(results)) {
    readr::write_csv(results[[name]], file.path(out, paste0("verification_", name, ".csv")), na = "")
  }
  message(sprintf("Scored %d reviewed particles across %d strata (%d uncertain).",
                  nrow(validated), nrow(design$strata), sum(validated$verified_ok == "uncertain")))
  invisible(results)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) > 2L) stop("Usage: Rscript R/verification_score.R [completed.csv] [key.csv]")
  do.call(run_verification, as.list(args))
}

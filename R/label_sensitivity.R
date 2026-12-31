# Run from the repository root: Rscript R/label_sensitivity.R
source("R/new_export_diagnostics.R", encoding = "UTF-8")

DEPTH_WORKBOOK <- "data_input/MBMS_LabGuruSampleWorksheet.xlsx"
DEPTH_CONTAINERS <- seq.int(22L, 86L, 2L)

read_intake_labels <- function(path) {
  columns <- c(MBMS_06 = "A", Metadata = "C", Multiplier = "B")
  entries <- bind_rows(lapply(names(columns), function(tab) {
    column <- columns[[tab]]
    labels <- readxl::read_xlsx(path, sheet = tab,
      range = readxl::cell_cols(column), col_names = FALSE, col_types = "text",
      .name_repair = "minimal")[[1]]
    tibble(tab, cell = paste0(tab, "!", column, seq_along(labels)),
           worksheet_label = str_trim(labels),
           container = as.integer(str_extract(labels, "^\\s*[0-9]+(?=-)"))) |>
      filter(container %in% DEPTH_CONTAINERS)
  }))
  stopifnot(setequal(entries$container, DEPTH_CONTAINERS),
            all(table(entries$container, entries$tab) == 1L),
            all(count(distinct(entries, container, worksheet_label), container)$n == 1L))
  labels <- entries |>
    summarise(worksheet_cells = paste(cell, collapse = " | "), .by = c(container, worksheet_label))
  parsed_depth <- str_match(labels$worksheet_label, "@\\s*([0-9]+(?:\\.[0-9]+)?)\\s*(cm|m)\\b")
  labels <- labels |>
    mutate(worksheet_river = str_match(worksheet_label, "^[0-9]+-(.*?),")[, 2] |>
             str_remove(" River$"),
           intake_cm = as.numeric(parsed_depth[, 2]) * if_else(parsed_depth[, 3] == "m", 100, 1),
           field_blank = str_detect(worksheet_label, regex("blank", ignore_case = TRUE)))
  stopifnot(all(labels$worksheet_river %in% RIVERS),
            identical(is.na(labels$intake_cm), labels$field_blank))
  labels
}

join_intake_labels <- function(labels, raw) {
  matches <- bind_rows(lapply(raw, function(d) {
    d |>
      mutate(container = as.integer(str_extract(str_trim(client_id), "^[0-9]+(?=-|$)")),
             scan_container = as.integer(str_match(scan_key, "^MBMS_06_([0-9]+)(?:_|$)")[, 2])) |>
      filter(scan_container %in% labels$container) |>
      summarise(raw_client_id = collapse_ids(str_trim(client_id)),
                client_matches_scan = all(container == scan_container, na.rm = FALSE),
                client_id = collapse_ids(Client_ID_MSSupdate), pipeline_id = collapse_ids(id),
                filed_river = collapse_ids(sample_location), filed_type = collapse_ids(sample_type),
                scans = collapse_ids(sample_id), records = n(), n_window = sum(eligible),
                .by = scan_container) |>
      rename(container = scan_container)
  }), .id = "export")
  stopifnot(all(matches$client_matches_scan), all(table(matches$export, matches$container) == 1L),
            !any(str_detect(matches$client_id, fixed(" | "))))
  matches |>
    select(-client_matches_scan) |>
    left_join(labels, by = "container", relationship = "many-to-one") |>
    mutate(filed_depth = case_when(str_detect(client_id, "SS(_[0-9]+)?$") ~ "surface",
                                   str_detect(client_id, "SD(_[0-9]+)?$") ~ "subsurface"),
           # The observed intake depths fall in two separated bands. This
           # describes the worksheet labels and does not define a field rule.
           depth_band = case_when(intake_cm <= 15 ~ "surface", intake_cm >= 47 ~ "subsurface"),
           river_conflict = worksheet_river != filed_river,
           depth_conflict = !is.na(depth_band) & depth_band != filed_depth,
           export_assignment_conflict = n_distinct(pipeline_id) > 1L,
           any_conflict = any(river_conflict | depth_conflict | export_assignment_conflict),
           .by = container) |>
    arrange(container, export)
}

compute_label_sensitivity <- function(inputs, labels) {
  cases <- list("June as filed" = integer(), "22 to subsurface" = 22L,
    "38 to surface" = 38L, "50 excluded" = 50L, "All three" = c(22L, 38L, 50L))
  from <- filter(labels, export == "June", container %in% cases[["All three"]])
  moved_ids <- setNames(from$pipeline_id, from$container)
  samples <- inputs$samples
  stopifnot(moved_ids[["22"]] == "CRR20240116SS", moved_ids[["38"]] == "CRR20240124SD",
            moved_ids[["50"]] == "SRR20240205SS")
  target_22 <- "CRR20240116SD"
  target_38 <- "CRR20240124SS"
  stopifnot(!target_22 %in% samples$id, target_38 %in% samples$id,
            length(unique(samples$aliquot_factor[samples$id %in% c(target_38, moved_ids[["38"]])])) == 1L,
            !any(samples$river == "Carmel" & samples$date == as.Date("2024-02-05")))
  bind_rows(lapply(cases, function(containers) {
    s <- samples
    parts <- mutate(inputs$river$June,
                    container = as.integer(str_match(scan_key, "^MBMS_06_([0-9]+)(?:_|$)")[, 2]))
    if (22L %in% containers) {
      # Container 22 is the entire sample, so retain its date, volume and factor.
      stopifnot(all(parts$container[parts$id == moved_ids[["22"]]] %in% 22L))
      parts <- mutate(parts, id = if_else(id == moved_ids[["22"]], target_22, id))
      s <- mutate(s, depth = if_else(id == moved_ids[["22"]], "subsurface", depth),
                  id = if_else(id == moved_ids[["22"]], target_22, id))
    }
    if (38L %in% containers) {
      # Merge 38 into the same day's surface sample. Keep 40 in subsurface.
      parts <- mutate(parts, id = if_else(container %in% 38L, target_38, id))
    }
    if (50L %in% containers) {
      # No Carmel sample is recorded on 5 February. Retain Salinas container 48.
      parts <- filter(parts, !container %in% 50L)
    }
    stopifnot(setequal(parts$id, s$id))
    conc <- count_samples(filter(parts, eligible), s)
    post <- filter(parts, !pre_ds, plastic, qc)
    post_conc <- count_samples(filter(post, eligible), filter(s, id %in% post$id))
    fits <- effect_concentration_models(conc)
    river_model <- fits$primary
    if (fits$satterthwaite) {
      # Reproduce the weighted-date model used in R3 even with lmerTest installed.
      variance <- as.numeric(lme4::VarCorr(fits$primary)$date_id)
      residual <- sigma(fits$primary)^2
      dates <- fits$design_data |>
        summarise(log_conc = mean(log_conc), n = n(), .by = c(river, season, date_id))
      river_model <- lm(log_conc ~ river + season, dates,
                        weights = (variance + residual / 2) / (variance + residual / n))
    }
    depth <- fits$depth_row
    flux <- seasonal_transport(conc, post_conc, inputs$gauges, inputs$periods) |>
      filter(river == "Total", season == "Season 1")
    stopifnot(nrow(flux) == 7L, all(is.finite(flux$particles)))
    tibble(samples = nrow(conc), particles = sum(conc$n_window), mean_L = mean(conc$conc_L),
           surface_mean_L = mean(conc$conc_L[conc$depth == "surface"]),
           subsurface_mean_L = mean(conc$conc_L[conc$depth == "subsurface"]),
           paired_dates = fits$n_paired, depth_p = 2 * pt(-abs(depth$estimate_log10 / depth$se_log10), depth$df),
           river_p = drop1(river_model, test = "F")["river", "Pr(>F)"],
           flux_min_billions = min(flux$particles) / 1e9,
           flux_max_billions = max(flux$particles) / 1e9)
  }), .id = "scenario")
}

if (sys.nframe() == 0L) {
  inputs <- check_inputs()
  labels <- join_intake_labels(read_intake_labels(DEPTH_WORKBOOK), inputs$raw)
  cases <- compute_label_sensitivity(inputs, labels)
  baseline <- filter(inputs$headline, export == "June")
  stopifnot(isTRUE(all.equal(select(cases[1, ], all_of(names(baseline)[2:4]),
                    flux_min_billions, flux_max_billions),
                    select(baseline, samples, particles, mean_L, flux_min_billions, flux_max_billions))))
  readr::write_csv(labels, "data_output/manuscript/labguru/depth_labels.csv")
  readr::write_csv(cases, file.path(OUT, "label_sensitivity.csv"))
}

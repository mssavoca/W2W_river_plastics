# Checks added for the decision on R2: filter labels, all field blanks, polymer shares on one basis, second season.
# Run from the repository root with Rscript R/revision3.R (about 20 seconds). Exports: data_output/manuscript/revision3/.
source("R/open_items.R", local = TRUE, encoding = "UTF-8")
source("R/flux_season.R", local = TRUE, encoding = "UTF-8")

R3_RELABEL <- list(by_number = c(MBMS_11 = "SRR20231207SD", MBMS_16 = "PRR20231218SD"),
                   other_way = c(MBMS_11 = "CRR20231207SD", MBMS_16 = "PRR20231218SS"))

#' Quality-screened particles within the size limits, with laboratory filter number and scan stage (December 2023 only).
r3_particles <- function(raw, samples, lim) {
  open_items_raw(raw, lim) |>
    filter(sample_type == "river water", plastic, qc, in_window) |>
    mutate(id = fix_sample_id(sub("_[0-9]+$", "", Client_ID_MSSupdate))) |>
    inner_join(select(samples, id, date, weight = aliquot_factor), by = "id") |>
    mutate(december = date < as.Date("2024-01-01"),
           filter_no = if_else(december, str_extract(sample_id, "^MBMS_[0-9]+"), NA_character_),
           stage = if_else(december, str_extract(sample_id, "PreDS|Pst[0-9]*DS"), NA_character_),
           stage_no = case_when(stage == "PreDS" ~ 0, stage == "PstDS" ~ 9,
                                TRUE ~ as.numeric(str_extract(stage, "[0-9]+"))),
           length_um = max_length_um) |>
    select(id, sample_id, date, weight, filter_no, stage, stage_no, length_um, material_class)
}

r3_relabel <- function(parts, map) {
  hit <- parts$filter_no %in% names(map)
  parts$id[hit] <- unname(map[parts$filter_no[hit]])
  parts
}

#' Drop scans made before separation, but only on filter numbers that were also scanned after it.
r3_drop_early <- function(parts) {
  both <- parts |> filter(!is.na(filter_no)) |>
    summarise(both = any(stage_no == 0) & any(stage_no > 0), .by = filter_no) |> filter(both)
  filter(parts, !(filter_no %in% both$filter_no & stage_no %in% 0))
}

#' Keep the last scan stage within each group (filter number or sample); particles without a stage are kept.
r3_last_stage <- function(parts, group) {
  parts |> mutate(last = is.na(stage_no) | stage_no == suppressWarnings(max(stage_no, na.rm = TRUE)), .by = all_of(group)) |>
    filter(last) |> select(-last)
}

r3_cases <- function(parts) {
  number <- r3_relabel(parts, R3_RELABEL$by_number)
  early <- r3_drop_early(number)
  list(used = parts, by_number = number, other_way = r3_relabel(parts, R3_RELABEL$other_way),
       by_number_no_early = early, by_number_last = r3_last_stage(early, "filter_no"))
}

#' Concentrations and point estimates of the November-May flux for one reading of the labels.
r3_effect <- function(parts, samples, lim, mda, hours, gauges, periods) {
  roster <- select(samples, id, river, depth, date, season, aliquot_factor)
  conc <- sample_concentrations(parts, roster, lim)
  if (!river_r3_settings()) {
    conc <- left_join(roster, select(conc, id, n_window, conc_L), by = "id") |>
      mutate(n_window = coalesce(n_window, 0L), conc_L = coalesce(conc_L, 0))
  }
  rivers <- names(gauges)
  by_river <- function(d) split(d, factor(d$river, rivers))
  s1 <- by_river(subset(conc, season == "Season 1"))
  volume <- flux_volume(hours)
  constant <- function(s) flux_centers(s) * volume
  dates <- flux_cq_data(conc, gauges, periods)
  curve <- function(supply) {
    d <- if (supply) subset(dates, season == "Season 1") else dates
    fit <- suppressWarnings(flux_curve(d, if (supply) "cumulative_q" else "log_q", 2L, declining = supply))
    vapply(rivers, function(river) {
      h <- hours[[river]]
      x <- if (supply) h$cumulative_q else
        flux_log_q(pmin(h$flow_m3s / FLUX_AREA_MI2[[river]], max(fit$q_by_river[[river]])), d$q_offset[1L])
      sum(flux_curve_event(fit, river, x, h)$hourly)
    }, numeric(1))
  }
  base <- constant(s1)
  interp <- flux_season_interpolated(s1, hours, matrix(flux_centers(s1), 1, dimnames = list(NULL, rivers)))$particles
  totals <- c(constant = sum(base), no_carmel_dec7 = sum(constant(flux_without_carmel_dec7(s1))),
              interpolated = sum(interp), rating = sum(curve(FALSE)), supply = sum(curve(TRUE)))
  river_mean <- tapply(conc$conc_L, factor(conc$river, rivers), mean)
  tibble(metric = c("n_samples", "particles", "mean_L", "median_L", paste0("mean_", rivers), "carmel_dec7_mean_L", "n_below_mda",
                    paste0("flux_", rivers), "flux_Total", paste0("flux_", names(totals)[-1], "_Total")),
         estimate = c(nrow(conc), nrow(parts), mean(conc$conc_L), median(conc$conc_L), river_mean,
                      mean(conc$conc_L[conc$river == "Carmel" & conc$date == as.Date("2023-12-07")]),
                      sum(conc$n_window * conc$aliquot_factor < mda), base, totals) |> unname())
}

#' Every field blank with its laboratory summary count; three are filed there as samples.
r3_blank_sets <- function(raw, summary, conc, lim) {
  plastic <- function(x) !x %in% c("mineral", "organic matter")
  lab <- summary |> filter(sample_type == "field blank" |
                             (sample_or_blank == "sample" & str_detect(Client_ID_MSSupdate, "WaterBlank"))) |>
    summarise(summary_count = sum(count[plastic(material_class)]), .by = Client_ID_MSSupdate)
  counted <- open_items_raw(raw, lim) |> filter(sample_type == "field blank") |>
    summarise(particle_count = sum(plastic & qc & in_window), .by = Client_ID_MSSupdate)
  blanks <- full_join(lab, counted, by = "Client_ID_MSSupdate") |>
    mutate(water = str_detect(Client_ID_MSSupdate, regex("water", ignore_case = TRUE)))
  expected_measured <- if (river_particle_export() == "june") 22L else 9L
  stopifnot(nrow(blanks) == 22L, !anyNA(blanks$summary_count),
            sum(!is.na(blanks$particle_count)) == expected_measured)
  has <- !is.na(blanks$particle_count)
  river <- summary |> filter(sample_type == "river water", material_simple == "plastic") |>
    mutate(id = fix_sample_id(sub("_[0-9]+$", "", Client_ID_MSSupdate))) |> filter(id %in% conc$id) |>
    summarise(n = sum(extrap_count), .by = id)
  stopifnot(nrow(river) == nrow(conc))
  whole <- conc$n_window * conc$aliquot_factor
  row <- function(set, x, against) {
    m <- blank_mda(x)
    tibble(set, n = length(x), mean = mean(x), sd = sd(x), median = median(x), max = max(x),
           mda_particles = m, mda_L = m / SAMPLE_VOLUME_L, n_below = sum(against < m))
  }
  sets <- bind_rows(row(paste0("particle_", sum(has)), blanks$particle_count[has], whole),
                    row(paste0("particle_water_", sum(has & blanks$water)), blanks$particle_count[has & blanks$water], whole),
                    row("mixed_22", coalesce(blanks$particle_count, blanks$summary_count), whole),
                    row(paste0("summary_", sum(has)), blanks$summary_count[has], river$n), row("summary_22", blanks$summary_count, river$n))
  list(sets = distinct(sets), blanks = arrange(blanks, Client_ID_MSSupdate))
}

r3_shares <- function(parts) {
  bind_rows(lapply(list(all = parts, no_preds = filter(parts, !stage %in% "PreDS"), last_stage = r3_last_stage(parts, "id")), function(d)
    tibble(polymer = names(OPEN_ITEMS_POLYMERS), label = unname(OPEN_ITEMS_POLYMERS),
           percent = 100 * vapply(polymer, function(p) sum(d$weight[d$material_class == p]), numeric(1)) / sum(d$weight))), .id = "case")
}

run_revision3 <- function(out = river_output_path("revision3"), seed = 20261230L) {
  river_check_output(out)
  set.seed(seed)
  bases <- read_river_concentration_bases()
  raw <- read_river_records()
  summary <- read_river_records("data_input/Part_dets_summ_final.rds")
  samples <- bases$main$samples
  parts <- r3_particles(raw, samples, bases$lim)
  stopifnot(nrow(samples) == 57L)
  if (river_r3_settings()) stopifnot(nrow(parts) == 3085L)
  gauges <- read_flux_gauges("data_input/usgs")
  periods <- flux_periods(gauges, samples)
  hours <- lapply(gauges, function(g) g$hourly[[1L]])
  field <- r3_blank_sets(raw, summary, samples, bases$lim)
  mda <- field$sets$mda_particles[1]
  readings <- bind_rows(lapply(r3_cases(parts), r3_effect, samples = samples, lim = bases$lim, mda = mda,
                               hours = hours, gauges = gauges, periods = periods), .id = "case")
  # The first case must reproduce the published scenarios.
  season <- readr::read_csv(river_output_path("revision2", "flux_season.csv"), show_col_types = FALSE)
  published <- season$particles[season$river == "Total"]; names(published) <- season$scenario[season$river == "Total"]
  used <- filter(readings, case == "used"); got <- function(m) used$estimate[used$metric == m]
  stopifnot(isTRUE(all.equal(c(got("flux_Total"), got("flux_no_carmel_dec7_Total"), got("flux_interpolated_Total"), got("flux_rating_Total"), got("flux_supply_Total")),
                             unname(published[c("Constant concentration", "Without Carmel samples of 7 Dec 2023", "Interpolated between sample dates",
                                                "Capped rating curve", "Supply-limited curve")]), tolerance = 1e-8)))
  second <- season$scenario == "Constant concentration, November 2024 to May 2025" & season$river == "Total"
  first <- season$scenario == "Constant concentration" & season$river == "Total"
  compare <- tibble(metric = c("water_L", "particles", "conc_L"),
                    season1 = unlist(season[first, c("volume_L", "particles", "flow_weighted_conc_L")]),
                    season2 = unlist(season[second, c("volume_L", "particles", "flow_weighted_conc_L")])) |> mutate(ratio = season1 / season2)
  factors <- raw |> filter(sample_type == "river water") |>
    mutate(id = fix_sample_id(sub("_[0-9]+$", "", Client_ID_MSSupdate))) |> inner_join(select(samples, id, aliquot_factor), by = "id") |>
    summarise(summary_factor = first(aliquot_factor), particle_file_factor = n() / sum(sample_prop),
              particle_file_props = paste(sort(unique(sample_prop)), collapse = " | "), .by = id) |>
    filter(vapply(strsplit(particle_file_props, " | ", fixed = TRUE), function(p) any(abs(1 / as.numeric(p) - 1) > 0), logical(1)) | summary_factor != 1) |>
    mutate(differs = vapply(seq_along(id), function(i) any(abs(1 / as.numeric(strsplit(particle_file_props[i], " | ", fixed = TRUE)[[1]]) - summary_factor[i]) > .01), logical(1)))
  # For the email to Win only: polymers on the filters scanned both before and after separation.
  pair <- r3_particles(raw, samples, bases$lim) |> filter(filter_no %in% c("MBMS_09", "MBMS_16")) |>
    summarise(particles = n(), polyamides = sum(material_class == "poly(acrylamide/amid)s"), .by = c(filter_no, stage))
  inventory <- open_items_scans(open_items_raw(raw, bases$lim) |> filter(sample_type == "river water") |>
      mutate(id = fix_sample_id(sub("_[0-9]+$", "", Client_ID_MSSupdate))) |> filter(id %in% samples$id)) |>
    filter(grepl("202312", id)) |> mutate(filter_no = str_extract(sample_id, "^MBMS_[0-9]+")) |>
    summarise(particles_115_480 = sum(n_window), plastic_records = sum(n_plastic), .by = c(filter_no, stage, id, client_ids)) |> arrange(filter_no, stage)
  if (!identical(bases$lim, RIVER_FIXED_WINDOW)) inventory <- rename(inventory, particles_in_window = particles_115_480)
  # One row per laboratory filter number; later filters have the batch and the number in the prefix.
  numbers <- raw |> filter(sample_type == "river water", str_detect(sample_id, "^MBMS")) |>
    mutate(id = fix_sample_id(sub("_[0-9]+$", "", Client_ID_MSSupdate)),
           filter_no = if_else(str_detect(sample_id, "07DEC23"), str_extract(sample_id, "^MBMS_[0-9]+"), str_extract(sample_id, "^MBMS_[0-9]+[A-Z]?_[0-9]+"))) |>
    summarise(n_samples = n_distinct(id), ids = paste(sort(unique(id)), collapse = " | "), .by = filter_no) |> arrange(desc(n_samples), filter_no)
  stopifnot(!anyNA(numbers$filter_no))
  tables <- list(label_readings = readings, blank_sets = field$sets, blank_list = field$blanks, polymer_shares = r3_shares(parts),
                 season_comparison = compare, subsampling_factors = factors, separation_pairs = pair, filter_inventory = inventory, filter_numbers = numbers)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  for (name in names(tables)) readr::write_csv(tables[[name]], file.path(out, paste0(name, ".csv")), na = "")
  invisible(tables)
}

if (sys.nframe() == 0L) { t <- system.time(x <- run_revision3())[["elapsed"]]; cat(sprintf("Revision 3 checks written to %s in %.0f seconds.\n", river_output_path("revision3"), t)) }

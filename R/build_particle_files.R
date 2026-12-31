# Run from the repository root. Default: verify against data_input.
# Pass --write to stage rebuilds in data_output/manuscript/matt_update.
LAB_RAW_DIR <- file.path("data_input", "lab_raw")
LAB_PARTICLE_CSV <- "full_particle_data_06182026.csv"
LAB_OPTICAL_FILES <- c(
  "beach sand" = "5,000-500 um beach sample data_10.24.25.xlsx",
  "river water" = "5,000-500 um river sample data_8.18.25.xlsx",
  "ocean water" = "5,000-500 um seawater sample data_10.19.24.xlsx",
  "lab blank" = "LabBlanks_10.30.25.xlsx"
)

read_lab_particles <- function(raw_dir = LAB_RAW_DIR) {
  particles <- readr::read_csv(file.path(raw_dir, LAB_PARTICLE_CSV), show_col_types = FALSE)
  readr::stop_for_problems(particles)
  particles
}

read_lab_id_corrections <- function(raw_dir = LAB_RAW_DIR) {
  corrections <- readr::read_csv(file.path(raw_dir, "sample_id_corrections.csv"),
    col_types = readr::cols(.default = readr::col_character()), trim_ws = FALSE)
  readr::stop_for_problems(corrections)
  corrections
}

correct_lab_ids <- function(ids, corrections, stage) {
  map <- corrections[endsWith(corrections$source, paste0(" (", stage, ")")), ]
  stopifnot(!anyNA(map$lab_id), !anyNA(map$corrected_id), !anyDuplicated(map$lab_id))
  dplyr::coalesce(map$corrected_id[match(ids, map$lab_id)], ids)
}

lab_sample_location <- function(id) {
  locations <- c(SL = "San Lorenzo", PR = "Pajaro", SR = "Salinas", CR = "Carmel")
  unname(locations[substr(id, 1L, 2L)])
}

lab_sample_depth <- function(id, type) {
  dplyr::case_when(
    type == "river water" & grepl("SS", id, ignore.case = TRUE) ~ "surface",
    type == "river water" & grepl("SD", id, ignore.case = TRUE) ~ "depth"
  )
}

clean_lab_particles <- function(raw, corrections = read_lab_id_corrections()) {
  # Exact scan lists from Util.R lines 176-251, including the legacy treatment of LFBs.
  lab_blank_ids <- c(
    "MIPPR_MBMS_PrcdrlBlnk_7Feb24", "MIPPR_LFB3_12Mar24", "MIPPR_LFB4_12Mar24",
    "MIPPR_LFB02_18JUL24", "MIPPR_PB_23JUL24", "MIPPR_PB_08JAN25",
    "MIPPR_LFB02_03SEP24", "MIPPR_PB_7FEB25", "MIPPR_LFB05_31JAN25",
    "MIPPR_PB_13MAR25", "MIPPR_LFB06_06MAR25", "MIPPR_LFB06_03SEP24",
    "MIPPR_PB_30JAN25", "MIPPR_PB_05AUG25", "MIPPR_LFB03_16JUL25",
    "MIPPR_AirBlnk_5AUG25", "MIPPR_PB_15AUG25", "MIPPR_LFB04_16JUL25",
    "MIPPR_AirBlank_15AUG25", "MIPPR_PB_27AUG25", "MIPPR_LFB05_16JUL25",
    "MIPPR_AirBlank_27AUG25", "MIPPR_PB_24APR26", "MIPPR_LFB04_15DEC25",
    "MIPPR_AirBlank_28APR26", "MIPPR_PB_29APR26", "MIPPR_LFB01_28APR26",
    "MIPPR_AirBlank", "MIPPR_PB_06MAY26", "MIPPR_LFB02_28APR26",
    "MIPPR_AirBlank_06MAY26", "MIPPR_LFB02_03SEP24_Redo",
    "MIPPR_MBMS_LFB3_12MAR24_PstDS_lft", "MIPPR_MBMS_LFB3_12MAR24_PstDS_rt",
    "MIPPR_MBMS_LFB4_12MAR24_lft", "MIPPR_MBMS_LFB4_12MAR24_rt",
    "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstDS_lft", "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstDS_rt",
    "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstKOH_Fltr_lft",
    "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstKOH_Fltr_rt", "MIPPR_PB_08JAN25_Redo",
    "MIPPR_PB_30JAN25_REDO"
  )
  field_blank_ids <- c(
    "MBMS_07B_140", "MBMS_03_SL_4OZBLNK", "MBMS_06_30", "MBMS_06_42", "MBMS_06_44",
    "MBMS_11A_S03", "MBMS_03_CR_ARBLNK", "MBMS_11A_S06", "MBMS_07_07DEC23",
    "MBMS_11A_S10", "MBMS_11A_S11", "MBMS_11B_S18", "MBMS_11B_S22",
    "MBMS_11B_S21", "MBMS_03_SLAIRBLANK", "MBMS_11C_S34", "MBMS_11B_S33",
    "MBMS_11C_S39", "MBMS_03_SRAIRBLANK", "MBMS_03_SRWATERBLANK", "MBMS_11C_S44",
    "MBMS_11C_S52", "MBMS_06_WaterBlank", "MBMS_03_SL_4OZBLNK_REDO5",
    "MBMS_03_SRAIRBLANK_REDO", "MBMS_03_SRWATERBLANK_1OF2",
    "MBMS_03_SRWATERBLANK_2OF2", "MBMS_06_42_1of2", "MBMS_06_42_2of2"
  )
  other_plastic_classes <- c(
    "other plastic", "styrene-butadiene", "styrene-isoprene", "styrene-maleic",
    "ethylene-vinyl acetate", "styrene-acrylonitrile (san)",
    "cellulose derivatives (ether cellulose)", "acrylonitrile butadiene styrene (abs)"
  )

  # Classification precedes the second round of ID changes in the delivered file.
  raw |>
    dplyr::mutate(
      Client_ID_MSSupdate = dplyr::coalesce(correct_lab_ids(client_id, corrections, "client"), sample_id),
      material_simple = dplyr::if_else(
        material_class %in% other_plastic_classes | grepl("poly", material_class),
        "plastic", material_class),
      sample_location = lab_sample_location(Client_ID_MSSupdate),
      sample_type = dplyr::case_when(
        sample_id %in% lab_blank_ids ~ "lab blank",
        sample_id %in% field_blank_ids ~ "field blank",
        substr(Client_ID_MSSupdate, 3L, 3L) == "R" ~ "river water",
        substr(Client_ID_MSSupdate, 3L, 3L) == "O" ~ "ocean water",
        substr(Client_ID_MSSupdate, 3L, 3L) %in% c("L", "M", "U") ~ "beach sand"
      ),
      sample_or_blank = dplyr::case_when(
        sample_type %in% c("lab blank", "field blank") ~ "blank",
        sample_type %in% c("river water", "ocean water", "beach sand") ~ "sample"
      ),
      sample_depth_general = lab_sample_depth(Client_ID_MSSupdate, sample_type),
      Client_ID_MSSupdate = correct_lab_ids(Client_ID_MSSupdate, corrections, "particle"),
      Client_ID_MSSupdate = sub("^PRR20250218SS.*", "PRR20250218SS", Client_ID_MSSupdate)
    ) |>
    dplyr::rename(sample_prop = sample_percent) |>
    # Util.R lines 424-425 say this blank combines surface and deep water.
    dplyr::filter(Client_ID_MSSupdate != "CRR20231207_WaterBlank") |>
    tibble::as_tibble()
}

summarise_lab_particles <- function(particles, corrections = read_lab_id_corrections()) {
  particles |>
    dplyr::mutate(Client_ID_MSSupdate = correct_lab_ids(Client_ID_MSSupdate, corrections, "summary")) |>
    dplyr::group_by(Client_ID_MSSupdate, material_class, material_simple,
      sample_or_blank, sample_type, sample_location) |>
    dplyr::summarise(count = dplyr::n(), sample_prop = mean(sample_prop, na.rm = TRUE),
      .groups = "drop") |>
    dplyr::mutate(
      extrap_count = count * (1 / sample_prop),
      extrap_conc_PPL = dplyr::case_when(
        sample_type %in% c("river water", "ocean water") ~ extrap_count / 200,
        sample_type == "beach sand" ~ extrap_count / 24
      ),
      transect_level = dplyr::recode(substr(Client_ID_MSSupdate, 3L, 3L),
        L = "lower", M = "middle", U = "upper", .default = "", .missing = ""),
      sample_depth_general = lab_sample_depth(Client_ID_MSSupdate, sample_type)
    )
}

read_lab_optical_sheet <- function(sample_type, sheet = 1L, raw_dir = LAB_RAW_DIR) {
  # The river and beach worksheets have unnamed notes columns.
  suppressMessages(readxl::read_xlsx(file.path(raw_dir, LAB_OPTICAL_FILES[[sample_type]]), sheet))
}

build_lab_optical_summary <- function(raw_dir = LAB_RAW_DIR,
                                      corrections = read_lab_id_corrections(raw_dir)) {
  summaries <- lapply(names(LAB_OPTICAL_FILES), function(type) {
    volume <- if (type == "beach sand") "Volume_Sand_L" else "Volume_Pumped_L"
    read_lab_optical_sheet(type, raw_dir = raw_dir) |>
      dplyr::select(Site_ID, Sample_ID, Volume_Pumped_L = dplyr::all_of(volume),
        Total_Count:Total_Foams) |>
      dplyr::mutate(sample_type = type)
  })
  do.call(rbind, summaries) |>
    dplyr::filter(Sample_ID != "CRL20240529L") |>
    dplyr::mutate(
      Sample_ID = correct_lab_ids(Sample_ID, corrections, "optical"),
      sample_type = dplyr::if_else(grepl("_Blank", Sample_ID), "field blank", sample_type),
      Site_type = dplyr::case_when(
        grepl("SR|PR", Sample_ID, ignore.case = TRUE) ~ "agricultural",
        grepl("CR|SL", Sample_ID, ignore.case = TRUE) ~ "urban"
      ),
      Volume_Pumped_L = as.numeric(dplyr::na_if(as.character(Volume_Pumped_L), "NA")),
      Volume_Pumped_L = dplyr::if_else(grepl("beach", Site_ID, ignore.case = TRUE), 24, Volume_Pumped_L),
      Plastics_per_L = Total_Count / Volume_Pumped_L,
      sample_location = lab_sample_location(ifelse(grepl("^(SL|PR|SR|CR)[R|O|U|M|L]", Sample_ID),
        Sample_ID, NA_character_)),
      dplyr::across(Total_Count:Total_Foams, as.numeric)
    )
}

build_lab_optical_river_details <- function(raw_dir = LAB_RAW_DIR) {
  read_lab_optical_sheet("river water", sheet = 2L, raw_dir = raw_dir) |>
    dplyr::select(-Site_ID, -Original_ID)
}

expected_lab_summary <- function(reference) {
  blanks <- data.frame(
    stored_id = c("CR20240904_AirBlank", "SL20240903_AirBlank", "SR20240904_AirBlank",
                  "SR20240904_WaterBlank", "PRB20250709 Airblank"),
    rebuilt_id = c("CRR20240904_AirBlank", "SLR20240903_AirBlank", "SRR20240904_AirBlank",
                   "SRR20240904_WaterBlank", "PRB20250709 Airblank"),
    location = c("Carmel", "San Lorenzo", "Salinas", "Salinas", "Pajaro"),
    groups = c(4L, 1L, 5L, 10L, 2L)
  )
  keys <- c("Client_ID_MSSupdate", "material_class", "material_simple",
            "sample_or_blank", "sample_type", "sample_location")
  sort_summary <- function(x) dplyr::arrange(x, dplyr::across(dplyr::all_of(keys)))
  if (!identical(reference, sort_summary(reference))) return(NULL)
  for (i in seq_len(nrow(blanks))) {
    rows <- which(reference$Client_ID_MSSupdate == blanks$stored_id[i])
    if (length(rows) != blanks$groups[i] || !all(is.na(reference$sample_location[rows])) ||
        !all(reference$sample_type[rows] %in% "field blank")) return(NULL)
    reference$Client_ID_MSSupdate[rows] <- blanks$rebuilt_id[i]
    reference$sample_location[rows] <- blanks$location[i]
  }
  # Hexadecimal doubles preserve the documented one-bit rounding differences.
  fractions <- data.frame(
    id = c(rep("SLR20240122SS", 4), "SRR20250403SS"),
    material = c("mineral", "organic matter", "poly(acrylamide/amid)s",
                 "polyacrylates (propenoates)", "organic matter"),
    stored = c(0x1.9b55e96ff21d7p-1, 0x1.62fc962fc962fp-1, 0x1.5d9289b5d9289p-1,
               0x1.86fb586fb586fp-1, 0x1.9555555555556p-1),
    rebuilt = c(0x1.9b55e96ff21d8p-1, 0x1.62fc962fc963p-1, 0x1.5d9289b5d928ap-1,
                0x1.86fb586fb587p-1, 0x1.9555555555555p-1)
  )
  for (i in seq_len(nrow(fractions))) {
    row <- which(reference$Client_ID_MSSupdate == fractions$id[i] &
                   reference$material_class == fractions$material[i])
    if (length(row) != 1L ||
        !identical(reference$sample_prop[row], fractions$stored[i])) return(NULL)
    old_count <- reference$count[row] * (1 / fractions$stored[i])
    if (!identical(reference$extrap_count[row], old_count) ||
        !identical(reference$extrap_conc_PPL[row], old_count / 200)) return(NULL)
    reference$sample_prop[row] <- fractions$rebuilt[i]
    reference$extrap_count[row] <- reference$count[row] * (1 / fractions$rebuilt[i])
    reference$extrap_conc_PPL[row] <- reference$extrap_count[row] / 200
  }
  sort_summary(reference)
}

expected_lab_optical_summary <- function(reference) {
  row <- which(reference$Sample_ID == "LabBlank_072825")
  if (length(row) != 1L || !identical(reference$Total_Count[row], 15) ||
      !identical(reference$Total_Fibers[row], 14)) return(NULL)
  reference$Total_Count[row] <- 5
  reference$Total_Fibers[row] <- 4
  reference
}

verify_lab_build <- function(products, input_dir = "data_input") {
  stored <- names(products)[file.exists(file.path(input_dir, names(products)))]
  expected <- c(
    Part_dets_summ_final.rds = "five blanks' ID/location metadata and five scan-fraction rounding differences",
    Opt_micro_all_cut.rds = "LabBlank_072825 workbook summary total/fibers 5/4 versus stored 15/14"
  )
  verified_with_differences <- character()
  differences <- vapply(stored, function(name) {
    actual <- products[[name]]
    reference <- readRDS(file.path(input_dir, name))
    if (identical(actual, reference)) return("")
    documented <- switch(name,
      Part_dets_summ_final.rds = expected_lab_summary(reference),
      Opt_micro_all_cut.rds = expected_lab_optical_summary(reference))
    if (!is.null(documented) && identical(actual, documented)) {
      verified_with_differences <<- c(verified_with_differences, name)
      return("")
    }
    sprintf("%s differs from %s (%d rebuilt rows, %d stored rows).",
      name, file.path(input_dir, name), nrow(actual), nrow(reference))
  }, character(1))
  missing <- setdiff(names(products), c(stored, "Opt_micro_river_dets_cut.rds"))
  failures <- c(sprintf("Missing reference: %s", file.path(input_dir, missing)),
    differences[nzchar(differences)])
  verified <- stored[!nzchar(differences)]
  exact <- setdiff(verified, verified_with_differences)
  if (length(exact)) message("Exact matches: ", paste(exact, collapse = ", "))
  for (name in verified_with_differences) {
    message("Verified with documented differences: ", name, " (", expected[[name]], ").")
  }
  if ("Opt_micro_river_dets_cut.rds" %in% setdiff(names(products), stored)) {
    message("Opt_micro_river_dets_cut.rds rebuilt from sheet 2. No stored RDS is available for comparison.")
  }
  if (length(failures)) {
    stop(paste(c("Lab rebuild verification failed.", failures,
      "See data_input/lab_raw/PROVENANCE.md for documented differences."), collapse = "\n"),
      call. = FALSE)
  }
  invisible(verified)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) && !identical(args, "--write")) {
    stop("Usage: Rscript R/build_particle_files.R [--write]", call. = FALSE)
  }
  corrections <- read_lab_id_corrections()
  particles <- clean_lab_particles(read_lab_particles(), corrections)
  products <- list(
    Part_dets_final.rds = particles,
    Part_dets_summ_final.rds = summarise_lab_particles(particles, corrections),
    Opt_micro_all_cut.rds = build_lab_optical_summary(corrections = corrections),
    Opt_micro_river_dets_cut.rds = build_lab_optical_river_details()
  )
  if (identical(args, "--write")) {
    out <- file.path("data_output", "manuscript", "matt_update")
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    for (name in names(products)) saveRDS(products[[name]], file.path(out, name))
    message("Rebuilt files written to ", out)
  } else {
    verify_lab_build(products)
  }
}

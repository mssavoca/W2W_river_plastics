# Utilies file to pre-load for all analysis of W2W river plastics project----

#Load packages----
library(tidyverse)
library(janitor)
library(ggExtra)
library(scales)
library(RColorBrewer)
library(broom)
library(readxl)
library(tidyr)
library(knitr)


# Define a custom color palette----
custom_palette <- c(
  "fiber" = "#E69F00",      # Orange
  "fragment" = "#56B4E9",   # Light Blue
  "film" = "#009E73",       # Green
  "nurdle" = "#F0E442",     # Yellow
  "foam" = "#0072B2",       # Dark Blue
  "other" = "#D55E00"       # Red (for any unexpected categories)
)

##### Project inputs----
source("R/build_particle_files.R", local = TRUE)

#large microplastics----
large_MPs_summ <- readRDS("data_input/Opt_micro_all_cut.rds")

river_MPs_summ <- large_MPs_summ %>% 
  filter(sample_type == "river water") %>% 
  mutate(
    # extract the first 8-digit block from the ID
    date_raw = str_extract(Sample_ID, "\\d{8}"),
    
    # convert YYYYMMDD → Date
    date = ymd(date_raw), 
    MPs_L = Total_Count/200
  )



large_MPs_river_dets_master <- bind_rows(
  
  # ---- River + field blank detections
  build_lab_optical_river_details() %>%
    mutate(
      Morphology = case_when(
        Morphology %in% c("Fiber", "Fiber Clump", "fiber", "fiber clump", "Fibers", "fibers") ~ "fiber",
        Morphology %in% c("Fragment", "fragment") ~ "fragment",
        tolower(Morphology) == "film" ~ "film",
        Morphology %in% c("Foams", "Foam") ~ "foam",
        TRUE ~ as.character(Morphology)
      ),
      
      Color = case_when(
        Color %in% c("Navy blue", "Blue", "Light Blue", "Navy Blue", "Teal", "blue", "Light blue") ~ "blue",
        tolower(Color) == "clear" ~ "clear",
        Color %in% c("Black", "Gray", "Gold/Black") ~ "black",
        Color %in% c("Red", "Maroon", "Pink", "Red/Black/Clear", "Red/Black", "red") ~ "red",
        Color %in% c("Burgendy", "Tan", "brown", "Brown") ~ "brown",
        Color %in% c("White", "White/Blue", "Silver", "white") ~ "white",
        Color %in% c("Green", "Dark Green") ~ "green",
        Color %in% c("Orange") ~ "orange",
        Color %in% c("Yellow", "Gold") ~ "yellow",
        Color %in% c("Purple") ~ "purple",
        TRUE ~ as.character(Color)
      ),
      
      sample_type = case_when(
        str_detect(Sample_ID, regex("blank", ignore_case = TRUE)) ~ "field blank",
        TRUE ~ "river water"
      )
    ),
  
  # ---- Lab blanks
  read_lab_optical_sheet("lab blank", sheet = 2L) %>%
    rename(
      Sample_ID    = Blank_ID,
      Date_Sampled = Date_Picked
    ) %>%
    mutate(
      Morphology = case_when(
        Morphology %in% c("Fiber", "Fiber Clump", "fiber", "fiber clump", "Fibers", "fibers") ~ "fiber",
        Morphology %in% c("Fragment", "fragment") ~ "fragment",
        tolower(Morphology) == "film" ~ "film",
        Morphology %in% c("Foams", "Foam") ~ "foam",
        TRUE ~ as.character(Morphology)
      ),
      
      Color = case_when(
        Color %in% c("Navy blue", "Blue", "Light Blue", "Navy Blue", "Teal", "blue", "Light blue") ~ "blue",
        tolower(Color) == "clear" ~ "clear",
        Color %in% c("Black", "Gray", "Gold/Black") ~ "black",
        Color %in% c("Red", "Maroon", "Pink", "Red/Black/Clear", "Red/Black", "red") ~ "red",
        Color %in% c("Burgendy", "Tan", "brown", "Brown") ~ "brown",
        Color %in% c("White", "White/Blue", "Silver", "white") ~ "white",
        Color %in% c("Green", "Dark Green") ~ "green",
        Color %in% c("Orange") ~ "orange",
        Color %in% c("Yellow", "Gold") ~ "yellow",
        Color %in% c("Purple") ~ "purple",
        TRUE ~ as.character(Color)
      ),
      
      sample_type = "lab blank"
    )
)




# Small microplastics----
Part_dets_comb <- readRDS("data_input/Part_dets_comb.rds")

Part_dets_summ <- readRDS("data_input/Part_dets_summ.rds")



#refine dataset for what's needed here

Part_dets_comb_river <- Part_dets_comb %>%
  dplyr::filter(
    sample_type == "river water",
  ) %>% 
mutate(
    # extract the first 8-digit block from the ID
    date_raw = str_extract(Client_ID_MSSupdate, "\\d{8}"),
    
    # convert YYYYMMDD → Date
    date = ymd(date_raw)
  )



Part_dets_summ_river <- Part_dets_summ %>%
  filter(sample_type == "river water") %>% 
  mutate(
    # extract the first 8-digit block from the ID
    date_raw = str_extract(Client_ID_MSSupdate, "\\d{8}"),
    
    # convert YYYYMMDD → Date
    date = ymd(date_raw),
    
    # correct the specific sample date
    date = case_when(
      Client_ID_MSSupdate == "SRR20250303SS" ~ ymd("20250303"),
      TRUE ~ date
    ),
    sample_dets = case_when(Client_ID_MSSupdate %in% c("CRR20231207SS", "CRR20231207SD") ~ "lagoon",
                            Client_ID_MSSupdate %in% c("SRR20231207SS", "SRR20231207SD") ~ "lagoon"),
    # recode depth to subsurface
    sample_depth_general = recode(sample_depth_general,
                                  "depth" = "subsurface"),
    sample_depth_general = factor(
      sample_depth_general,
      levels = c("subsurface", "surface")
    ) 
  ) %>%
  rename(river = sample_location)



###### River flow data----
source("R/legacy_usgs.R", local = TRUE)
legacy_flows <- read_legacy_usgs()
all_rivers_flow <- legacy_flows$daily

# Add a new column for cubic meters per second
all_rivers_flow <- all_rivers_flow %>%
  mutate(
    Flow_m3s = Flow_cfps * 0.0283168, 
    sampling_year = case_when(
      date < as.Date("2024-10-01")  ~ "Year 1",
      date >= as.Date("2024-10-01") ~ "Year 2"
    )
  ) %>%
  arrange(river, sampling_year, date) %>%
  group_by(river, sampling_year) %>%
  mutate(
    Flow_m3s_cumsum = cumsum(Flow_m3s * 86400) - first(Flow_m3s)
  ) %>%
  ungroup()







#combine the data----


Part_dets_river_full <- Part_dets_summ_river %>%
  right_join(
    all_rivers_flow,
    by = c("date", "river")
  )





# Hourly flow data for "first flush" estimates-----


flow_quantiles <- all_rivers_flow %>%
  group_by(river) %>%
  summarise(
    p25_flow   = quantile(Flow_m3s, 0.25, na.rm = TRUE),
    median_flow = median(Flow_m3s, na.rm = TRUE),
    p75_flow   = quantile(Flow_m3s, 0.75, na.rm = TRUE),
    p90_flow = quantile(Flow_m3s, 0.90, na.rm = TRUE),
    n          = sum(!is.na(Flow_m3s)),
    .groups = "drop"
  )

#View(flow_quantiles)

# Unit values in the original first-flush windows, about every 15 minutes.
flow_hourly_SanLorenzo_clean <- legacy_flows$units_by_river$SanLorenzo
flow_hourly_Pajaro_clean <- legacy_flows$units_by_river$Pajaro
flow_hourly_Salinas_clean <- legacy_flows$units_by_river$Salinas
flow_hourly_Carmel_clean <- legacy_flows$units_by_river$Carmel
all_FF_flow <- legacy_flows$unit

# Average available readings within each hour.
all_FF_flow_hourly <- all_FF_flow %>%
  mutate(
    date_hour = floor_date(date_time, unit = "hour"),
    river = factor(
      river,
      levels = c("San Lorenzo", "Pajaro", "Salinas", "Carmel")
    )
  ) %>%
  group_by(river, date_hour) %>%
  summarise(
    Flow_m3s = mean(Flow_m3s, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  mutate(
    MP_flux_per_hr_yr1 = case_when(
      river == "San Lorenzo" ~ Flow_m3s * 1000 * 0.771 * 3600,
      river == "Pajaro"      ~ Flow_m3s * 1000 * 0.390 * 3600,
      river == "Salinas"     ~ Flow_m3s * 1000 * 0.198 * 3600,
      river == "Carmel"      ~ Flow_m3s * 1000 * 0.210 * 3600,
      TRUE ~ NA_real_
    ),
    MP_flux_per_hr_p25_yr1 = case_when(
      river == "San Lorenzo" ~ Flow_m3s * 1000 * 0.203 * 3600,
      river == "Pajaro"      ~ Flow_m3s * 1000 * 0.083 * 3600,
      river == "Salinas"     ~ Flow_m3s * 1000 * 0.080 * 3600,
      river == "Carmel"      ~ Flow_m3s * 1000 * 0.129 * 3600,
      TRUE ~ NA_real_
    ),
    MP_flux_per_hr_p75_yr1 = case_when(
      river == "San Lorenzo" ~ Flow_m3s * 1000 * 1.525 * 3600,
      river == "Pajaro"      ~ Flow_m3s * 1000 * 1.333 * 3600,
      river == "Salinas"     ~ Flow_m3s * 1000 * 0.458 * 3600,
      river == "Carmel"      ~ Flow_m3s * 1000 * 0.414 * 3600,
      TRUE ~ NA_real_
    )
  ) %>% 
  arrange(river, date_hour) %>%
  group_by(river) %>%
  mutate(
    MP_flux_cumulative_med = lag(cumsum(MP_flux_per_hr_yr1), default = 0),
    MP_flux_cumulative_p25 = lag(cumsum(MP_flux_per_hr_p25_yr1), default = 0),
    MP_flux_cumulative_p75 = lag(cumsum(MP_flux_per_hr_p75_yr1), default = 0)
  ) %>%
  ungroup()


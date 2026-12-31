## Util file for pre-load for all analyses


#Load packages----
library(tidyverse)
library(readxl)
library(tidytext)
library(ggExtra)
library(vegan)



# Define custom color palettes----
custom_palette <- c(
  "fiber" = "#E69F00",      # Orange
  "fragment" = "#56B4E9",   # Light Blue
  "film" = "#009E73",       # Green
  "nurdle" = "#F0E442",     # Yellow
  "foam" = "#0072B2",       # Dark Blue
  "other" = "#D55E00"       # Red (for any unexpected categories)
)

custom_color_palette <- c(
  "blue" = "blue",
  "clear" = "#e0e0e0", 
  "black" = "#000000",
  "red" = "#ff0000",
  "brown" = "#8b4513",
  "white" = "#ffffff",
  "green" = "green4",
  "orange" = "darkorange1",
  "yellow" = "yellow"
)


# Read in sample metadata for linking to microscopy and FTIR data



# large MP data----

Opt_micro_river_summ <- read_xlsx("5,000-500 um river sample data_8.18.25.xlsx")
Opt_micro_river_dets <- read_xlsx("5,000-500 um river sample data_8.18.25.xlsx", sheet = 2)

Opt_micro_beach_summ <- read_xlsx("5,000-500 um beach sample data_10.24.25.xlsx")
Opt_micro_beach_dets <- read_xlsx("5,000-500 um beach sample data_10.24.25.xlsx", sheet = 2)

Opt_micro_ocean_summ <- read_xlsx("5,000-500 um seawater sample data_10.19.24.xlsx")
Opt_micro_ocean_dets <- read_xlsx("5,000-500 um seawater sample data_10.19.24.xlsx", sheet = 2)

Opt_micro_lab_blanks_summ <- read_xlsx("LabBlanks_10.30.25.xlsx")
Opt_micro_lab_blanks_dets <- read_xlsx("LabBlanks_10.30.25.xlsx", sheet = 2)



Opt_micro_beach_cut <- Opt_micro_beach_summ %>% 
  select(Site_ID, Sample_ID, Volume_Sand_L, Total_Count:Total_Foams) %>% 
  mutate(sample_type = "beach sand") %>% 
  rename(Volume_Pumped_L = Volume_Sand_L)

Opt_micro_river_cut <- Opt_micro_river_summ %>% 
  select(Site_ID, Sample_ID, Volume_Pumped_L, Total_Count:Total_Foams) %>% 
  mutate(sample_type = "river water")

Opt_micro_ocean_cut <- Opt_micro_ocean_summ %>% 
  select(Site_ID, Sample_ID, Volume_Pumped_L, Total_Count:Total_Foams) %>% 
  mutate(sample_type = "ocean water")

Opt_micro_blanks_cut <- Opt_micro_lab_blanks_summ %>% 
  select(Site_ID, Sample_ID, Volume_Pumped_L, Total_Count:Total_Foams) %>% 
  mutate(sample_type = "lab blank")


library(dplyr)
library(stringr)

Opt_micro_all_cut <- rbind(Opt_micro_beach_cut, Opt_micro_river_cut, 
                           Opt_micro_ocean_cut, Opt_micro_blanks_cut) %>% 
  filter(Sample_ID != "CRL20240529L") %>% 
  mutate(
    Sample_ID = case_when(
      Sample_ID %in% c("SRR20240221LS_2", "SRR20240221LS") ~ "SRR20240221LS",
      TRUE ~ Sample_ID
    ),
    sample_type = case_when(
      str_detect(Sample_ID, "_Blank") ~ "field blank",
      TRUE ~ sample_type
    ),
    Site_type = case_when(
      grepl("SR|PR", Sample_ID, ignore.case = TRUE) ~ "agricultural",
      grepl("CR|SL", Sample_ID, ignore.case = TRUE) ~ "urban",
      TRUE ~ NA_character_
    ),
    Volume_Pumped_L = as.numeric(Volume_Pumped_L),
    Volume_Pumped_L = if_else(grepl("beach", Site_ID, ignore.case = TRUE), 
                              24, Volume_Pumped_L),
    Plastics_per_L = Total_Count / Volume_Pumped_L,
    sample_location = case_when(
      str_detect(Sample_ID, "^SL[R|O|U|M|L]") ~ "San Lorenzo",
      str_detect(Sample_ID, "^PR[R|O|U|M|L]") ~ "Pajaro",
      str_detect(Sample_ID, "^SR[R|O|U|M|L]") ~ "Salinas",
      str_detect(Sample_ID, "^CR[R|O|U|M|L]") ~ "Carmel",
      TRUE ~ NA_character_
    )
  ) %>%
  mutate(across(Total_Count:Total_Foams, as.numeric))

saveRDS(Opt_micro_all_cut, file = "Opt_micro_all_cut.rds")




Opt_micro_river_dets_cut <- Opt_micro_river_dets %>% 
  select(-Site_ID, -Original_ID)

saveRDS(Opt_micro_river_dets_cut, file = "Opt_micro_river_dets_cut.rds")


Opt_micro_beach_dets_cut <- Opt_micro_beach_dets %>% 
  select(-Notes)

Opt_micro_dets_all_cut <- rbind(Opt_micro_river_dets_cut, Opt_micro_ocean_dets, Opt_micro_beach_dets_cut) %>% 
  mutate(Morphology = case_when(
    Morphology %in% c("Fiber", "Fiber Clump", "fiber", "fiber clump", "Fibers") ~ "fiber",
    Morphology %in% c("Fragment", "fragment") ~ "fragment",
    tolower(Morphology) == "film" ~ "film",
    Morphology %in% c("Foams", "Foam") ~ "foam",
    TRUE ~ as.character(Morphology)  # Keep any other categories as they are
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
    Color %in% c("Yellow") ~ "yellow",
    Color %in% c("Purple") ~ "purple",
    TRUE ~ as.character(Color)  # Keep any other colors as they are
  )
  )


# Create a cleaned-up version of the data
Opt_micro_dets_clean <- Opt_micro_dets_all_cut %>%
  mutate(Morphology = case_when(
    tolower(Morphology) %in% c("fiber", "fibers") ~ "fiber",
    tolower(Morphology) == "nurdle" ~ "nurdle",
    TRUE ~ Morphology
  ))


saveRDS(Opt_micro_dets_clean, file = "Opt_micro_dets_clean.rds")








#small MP data----


# Data sheet with conversion factor to account for aliquot extrapolation

Ali_conv <- read_csv("Aliquot_multiplier.csv")

#left_join(Ali_conv %>% select(sample_id, SampleProp), by = "sample_id") %>% 


# define which samples are which type of blank (control)

lab_blank_ids <- c(
  "MIPPR_MBMS_PrcdrlBlnk_7Feb24",
  "MIPPR_LFB3_12Mar24",
  "MIPPR_LFB4_12Mar24",
  "MIPPR_LFB02_18JUL24",
  "MIPPR_PB_23JUL24",
  "MIPPR_PB_08JAN25",
  "MIPPR_LFB02_03SEP24",
  "MIPPR_PB_7FEB25",
  "MIPPR_LFB05_31JAN25",
  "MIPPR_PB_13MAR25",
  "MIPPR_LFB06_06MAR25",
  "MIPPR_LFB06_03SEP24",
  "MIPPR_PB_30JAN25",
  "MIPPR_PB_05AUG25",
  "MIPPR_LFB03_16JUL25",
  "MIPPR_AirBlnk_5AUG25",
  "MIPPR_PB_15AUG25",
  "MIPPR_LFB04_16JUL25",
  "MIPPR_AirBlank_15AUG25",
  "MIPPR_PB_27AUG25",
  "MIPPR_LFB05_16JUL25",
  "MIPPR_AirBlank_27AUG25",
  "MIPPR_PB_24APR26",
  "MIPPR_LFB04_15DEC25",
  "MIPPR_AirBlank_28APR26",
  "MIPPR_PB_29APR26",
  "MIPPR_LFB01_28APR26",
  "MIPPR_AirBlank",
  "MIPPR_PB_06MAY26",
  "MIPPR_LFB02_28APR26",
  "MIPPR_AirBlank_06MAY26",
  "MIPPR_LFB02_03SEP24_Redo",
  "MIPPR_MBMS_LFB3_12MAR24_PstDS_lft",
  "MIPPR_MBMS_LFB3_12MAR24_PstDS_rt",
  "MIPPR_MBMS_LFB4_12MAR24_lft",
  "MIPPR_MBMS_LFB4_12MAR24_rt",
  "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstDS_lft",
  "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstDS_rt",
  "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstKOH_Fltr_lft",
  "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstKOH_Fltr_rt",
  "MIPPR_PB_08JAN25_Redo",
  "MIPPR_PB_30JAN25_REDO"
)

field_blank_ids <- c(
  "MBMS_07B_140",
  "MBMS_03_SL_4OZBLNK",
  "MBMS_06_30",
  "MBMS_06_42",
  "MBMS_06_44",
  "MBMS_11A_S03",
  "MBMS_03_CR_ARBLNK",
  "MBMS_11A_S06",
  "MBMS_07_07DEC23",
  "MBMS_11A_S10",
  "MBMS_11A_S11",
  "MBMS_11B_S18",
  "MBMS_11B_S22",
  "MBMS_11B_S21",
  "MBMS_03_SLAIRBLANK",
  "MBMS_11C_S34",
  "MBMS_11B_S33",
  "MBMS_11C_S39",
  "MBMS_03_SRAIRBLANK",
  "MBMS_03_SRWATERBLANK",
  "MBMS_11C_S44",
  "MBMS_11C_S52",
  "MBMS_06_WaterBlank",
  "MBMS_03_SL_4OZBLNK_REDO5",
  "MBMS_03_SRAIRBLANK_REDO",
  "MBMS_03_SRWATERBLANK_1OF2",
  "MBMS_03_SRWATERBLANK_2OF2",
  "MBMS_06_42_1of2",
  "MBMS_06_42_2of2"
)


# read in and combine uFTIR data

Part_dets_final <- read_csv("full_particle_data_06182026.csv") %>% 
  mutate(
    Client_ID_MSSupdate = case_when(
      client_id == "22-Carmel River, 50um @130cm" ~ "CRR20240116SS",
      client_id == "24-San Lorenzo River, 50um @12cm" ~ "SLR20240122SS_1",
      client_id == "26-San Lorenzo River, 50um @1m" ~ "SLR20240122SD",
      client_id == "28-San Lorenzo River, 50um @9cm" ~ "SLR20240122SS_2",
      client_id == "30-San Lorenzo River, 50um Field Blank" ~ "SLR20240122_WaterBlank",
      client_id == "32-Pajaro River, 50um @12cm" ~ "PRR20240123SS",
      client_id == "34-Pajaro River, 50um @1m" ~ "PRR20240123SD",
      client_id == "36-Carmel River, 50um @8cm" ~ "CRR20240124SS_1",
      client_id == "38-Carmel River, 50um @9cm" ~ "CRR20240124SD_1",
      client_id == "40-Carmel River, 50um @0.7m" ~ "CRR20240124SD_2",
      client_id == "42-Carmel River, 50um, FieldBlank" ~ "CRR20240124_WaterBlank",
      client_id == "44-Salinas River, 50um, BLANK" ~ "SRR20240205_WaterBlank",
      client_id == "46-Salinas River, 50um @1m\r\n" ~ "SRR20240205SD",
      client_id == "48-Salinas River, 50um @8cm" ~ "SRR20240205SS_1?",
      client_id == "50-Carmel River, 50um @56cm" ~ "SRR20240205SS_2",
      client_id == "52-Carmel River, 50um @15cm" ~ "CRR20240206SS",
      client_id == "54-Carmel River, 50um @47cm" ~ "CRR20240206SD",
      client_id == "56-Pajaro River, 50um @8cm" ~ "PRR20240208SS",
      client_id == "58-Pajaro River, 50um @100cm" ~ "PRR20240208SD",
      client_id == "60-Salinas River, 50um @8cm\r\n\r\n" ~ "SRR20240221SS",
      client_id == "62-Salinas River, 50um @1m" ~ "SRR20240221SD",
      client_id == "64-Salinas River, 50um @8cm" ~ "SRR20240303SS",
      client_id == "66-Salinas River, 50um @1m" ~ "SRR20240303SD",
      client_id == "68-San Lorenzo, 50um @8cm" ~ "SLR20240330SS",
      client_id == "70-San Lorenzo, 50um @60cm" ~ "SLR20240330SD",
      client_id == "72-Salinas River, 50um @13cm" ~ "SRR20240429SS",
      client_id == "74-Salinas River, 50um @1m" ~ "SRR20240429SD",
      client_id == "76-San Lorenzo River, 50 um @13cm" ~ "SLR20240430SS",
      client_id == "78-San Lorenzo River, 50 um @1m" ~ "SLR20240430SD",
      client_id == "80-Pajaro River, 50um @13cm" ~ "PRR20240501SS",
      client_id == "82-Pajaro River, 50um @90cm" ~ "PRR20240501SD",
      client_id == "84-Carmel River, 50um, @13cm" ~ "CRR20240506SS",
      client_id == "86-Carmel River, 50um @50cm" ~ "CRR20240506SD",
      client_id == "CRU20241205S small" ~ "CRU20241205S",
      client_id == "PRU20241204S small" ~ "PRU20241204S",
      client_id == "SLM20240314S small" ~ "SLM20240314S",
      client_id == "SRU20241205S small" ~ "SRU20241205S",
      client_id == "WaterBlank PRU20241204" ~ "PRU20241204_WaterBlank",
      client_id == "100 PRR20250218SS" ~ "PRR20250218SS",
      client_id == "102 PRR20250218SD" ~ "PRR20250218SD",
      client_id == "104 SLR20250220SD" ~ "SLR20250220SD",
      client_id == "106 SLR20250220SS" ~ "SLR20250220SS",
      client_id == "108 SRR20230303SS" ~ "SRR20230303SS",
      client_id == "110 SRR20230303SD" ~ "SRR20230303SD",
      client_id == "112 PRR20250306SS" ~ "PRR20250306SS",
      client_id == "114 PRR20250306SD" ~ "PRR20250306SD",
      client_id == "116 SLR20250308SS" ~ "SLR20250308SS",
      client_id == "118 SLR20250308SD" ~ "SLR20250308SD",
      client_id == "120 CRR20250313SD" ~ "CRR20250313SD",
      client_id == "122 CRR20250313SD" ~ "CRR20250313SD",
      client_id == "124 SRR20250314SS" ~ "SRR20250314SS",
      client_id == "126 SRR20250314SD" ~ "SRR20250314SD",
      client_id == "88 SLR20250205SD" ~ "SLR20250205SD",
      client_id == "90 SLR20250205SS" ~ "SLR20250205SS",
      client_id == "92 PRR20250207SD" ~ "PRR20250207SD",
      client_id == "94 PRR20250207SS" ~ "PRR20250207SS",
      client_id == "96 CRR20250214SS" ~ "CRR20250214SS",
      client_id == "98 CRR20250214SD" ~ "CRR20250214SD",
      client_id == "128 CRR20250318SS" ~ "CRR20250318SS",
      client_id == "130 CRR20250318SD" ~ "CRR20250318SD",
      client_id == "132 SRR20250403SD_1" ~ "SRR20250403SD_1",
      client_id == "134 SRR20250403SD_2" ~ "SRR20250403SD_2",
      client_id == "136 SRR20250403SS_1" ~ "SRR20250403SS_1",
      client_id == "138 SRR20250403SS_2" ~ "SRR20250403SS_2",
      client_id == "140 SRR20250403_blank" ~ "SRR20250403_blank",
      client_id == "CR020250611 DI Water Blank" ~ "CRO20250611_WaterBlank",
      client_id == "CRO20251212 Small" ~ "CRO20251212",
      client_id == "PRO20251210 Small" ~ "PRO20251210S",
      client_id == "PRO20250616 Small" ~ "PRO20250616S",
      client_id == "SLO20251210 Small" ~ "SLO20251210S",
      client_id == "SRO20250616 Small" ~ "SRO20250616",
      client_id == "CR020250611S" ~ "CRO20250611S",
      
      # Preserve records with missing client_id
      is.na(client_id) & !is.na(sample_id) ~ sample_id,
      
      TRUE ~ client_id
    ),
  
    material_simple = case_when(
      material_class %in% c(
        "other plastic",
        "styrene-butadiene",
        "styrene-isoprene",
        "styrene-maleic",
        "ethylene-vinyl acetate",
        "styrene-acrylonitrile (san)",
        "cellulose derivatives (ether cellulose)",
        "acrylonitrile butadiene styrene (abs)"
      ) ~ "plastic",
      str_detect(material_class, "poly") ~ "plastic",
      TRUE ~ material_class
    ),
    
    sample_location = case_when(
      str_detect(Client_ID_MSSupdate, "^SL") ~ "San Lorenzo",
      str_detect(Client_ID_MSSupdate, "^PR") ~ "Pajaro",
      str_detect(Client_ID_MSSupdate, "^SR") ~ "Salinas",
      str_detect(Client_ID_MSSupdate, "^CR") ~ "Carmel",
      TRUE ~ NA_character_
    ),
    
    sample_type = case_when(
      sample_id %in% lab_blank_ids ~ "lab blank",
      sample_id %in% field_blank_ids ~ "field blank",
      str_sub(Client_ID_MSSupdate, 3, 3) == "R" ~ "river water",
      str_sub(Client_ID_MSSupdate, 3, 3) == "O" ~ "ocean water",
      str_sub(Client_ID_MSSupdate, 3, 3) %in% c("L", "M", "U") ~ "beach sand",
      TRUE ~ NA_character_
    ),
    
    sample_or_blank = case_when(
      sample_type %in% c("lab blank", "field blank") ~ "blank",
      sample_type %in% c("river water", "ocean water", "beach sand") ~ "sample",
      TRUE ~ NA_character_
    ),
    
    sample_depth_general = case_when(
      sample_type == "river water" &
        grepl("SS", Client_ID_MSSupdate, ignore.case = TRUE) ~ "surface",
      
      sample_type == "river water" &
        grepl("SD", Client_ID_MSSupdate, ignore.case = TRUE) ~ "depth",
      
      TRUE ~ NA_character_
    )
  ) %>% 
  mutate(
    Client_ID_MSSupdate = case_when(
      Client_ID_MSSupdate == "SRR20230303SS" ~ "SRR20250303SS",
      Client_ID_MSSupdate == "SRR20240205SS_1?" ~ "SRR20240205SS",
      Client_ID_MSSupdate == "SRR20240205SS_2?" ~ "SRR20240205SS",
      Client_ID_MSSupdate == "CR20240904_AirBlank" ~ "CRR20240904_AirBlank",
      Client_ID_MSSupdate == "SR20240904_AirBlank" ~ "SRR20240904_AirBlank",
      Client_ID_MSSupdate == "SR20240904_WaterBlank" ~ "SRR20240904_WaterBlank",
      Client_ID_MSSupdate == "SL20240903_AirBlank" ~ "SLR20240903_AirBlank",
      
      str_detect(Client_ID_MSSupdate, "^PRR20250218SS") ~ "PRR20250218SS",
      
      Client_ID_MSSupdate %in% c(
        "SLR20240122SS_1",
        "SLR20240122SS_2"
      ) ~ "SLR20240122SS",
      
      Client_ID_MSSupdate %in% c(
        "CRR20240124SD_1",
        "CRR20240124SD_2"
      ) ~ "CRR20240124SD",
      
      Client_ID_MSSupdate %in% c(
        "SRR20250403SD_1",
        "SRR20250403SD_2"
      ) ~ "SRR20250403SD",
      
      Client_ID_MSSupdate %in% c(
        "SRR20250403SS_1",
        "SRR20250403SS_2"
      ) ~ "SRR20250403SS",
      
      TRUE ~ Client_ID_MSSupdate
    )
  ) %>%
  
  rename(sample_prop = sample_percent) %>%
  
  # Exclude this blank because it combines surface and deep water samples
  filter(Client_ID_MSSupdate != "CRR20231207_WaterBlank")


#Save this as an Rdata file that can be loaded in another R studio project
saveRDS(Part_dets_final, file = "Part_dets_final.rds")





# Create per-sample particle summaries ----
Part_dets_summ_final <- Part_dets_final %>%
  mutate(Client_ID_MSSupdate = case_when(
    Client_ID_MSSupdate %in% c("CRR20231207SS_1", "CRR20231207SS_2") ~ "CRR20231207SS",
    Client_ID_MSSupdate %in% c("CRR20231207SD", "CRR20231207SD_2") ~ "CRR20231207SD",
    Client_ID_MSSupdate %in% c("CRR20240124SS_1", "CRR20240124SS_2") ~ "CRR20240124SS",
    Client_ID_MSSupdate %in% c("SLR20240122SS_1", "SLR20240122SS_2") ~ "SLR20240122SS",
    Client_ID_MSSupdate %in% c("SRR20250403SD_1", "SRR20250403SD_2") ~ "SRR20250403SD",
    Client_ID_MSSupdate == "SRR20230303SS" ~ "SRR20250303SS",
    Client_ID_MSSupdate == "SRR20230303SD" ~ "SRR20250303SD",
    TRUE ~ Client_ID_MSSupdate
  )) %>%
  group_by(Client_ID_MSSupdate, material_class, material_simple, sample_or_blank, sample_type, sample_location) %>%
  summarise(
    count = n(),
    sample_prop = mean(sample_prop, na.rm = TRUE),
    .groups = "drop"
  ) %>%   
  mutate(extrap_count = count * (1/sample_prop),
         extrap_conc_PPL = case_when(
           sample_type %in% c("river water", "ocean water") ~ extrap_count / 200,
           sample_type %in% c("field blank", "lab blank") ~ NA_real_,
           sample_type == "beach sand" ~ extrap_count / 24,
           TRUE ~ NA_real_
         ),
         transect_level = case_when(
           substr(Client_ID_MSSupdate, 3, 3) == "L" ~ "lower",
           substr(Client_ID_MSSupdate, 3, 3) == "M" ~ "middle",
           substr(Client_ID_MSSupdate, 3, 3) == "U" ~ "upper",
           TRUE ~ ""
         ),
         sample_depth_general = case_when(
           sample_type == "river water" & grepl("SS", Client_ID_MSSupdate, ignore.case = TRUE) ~ "surface",
           sample_type == "river water" & grepl("SD", Client_ID_MSSupdate, ignore.case = TRUE) ~ "depth",
           TRUE ~ NA_character_
         )
  )




#Save this as an Rdata file that can be loaded in another R studio project
saveRDS(Part_dets_summ_final, file = "Part_dets_summ_final.rds")


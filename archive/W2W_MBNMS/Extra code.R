#Extra code----




# data for Cori ----

River_sample_metadata <- read_xlsx("RiverMicroplasticSamples.xlsx") %>% 
  rename("client_id" = "Sample Number")

joined_df <- merge(
  Part_dets,
  River_sample_metadata[, c("client_id", "Sample Date", "Mesh Size (micron)", "Sample Depth (cm)")],
  by = "client_id",
  all.x = TRUE
) %>%
  mutate(`Sample Depth (cm)` = as.numeric(`Sample Depth (cm)`))



River_data_for_Cori <- joined_df %>% 
  filter(sample_type == "river water",
         acc_analy_conf == "confident"
  )

# View(River_data_for_Cori)

# write.csv(River_data_for_Cori, "River_data_for_Cori_full.csv")



Summ_river_data_for_Cori <- joined_df %>%
  filter(sample_type == "river water",
         acc_analy_conf == "confident"
  ) %>%
  group_by(Client_ID_MSSupdate, material_class) %>%
  summarise(
    total_particles = n(),
    client_id = first(client_id),
    `Sample Date` = first(`Sample Date`),
    `Mesh Size (micron)` = first(`Mesh Size (micron)`),
    `Sample Depth (cm)` = first(`Sample Depth (cm)`),
    sample_location = first(sample_location)
  )

Summ_river_data_for_Cori


# write.csv(Summ_river_data_for_Cori, "River_data_for_Cori_summ.csv")


Simple_summ_river_data_for_Cori <- joined_df %>%
  filter(sample_type == "river water",
         acc_analy_conf == "confident"
  ) %>%
  group_by(Client_ID_MSSupdate, material_simple) %>%
  summarise(total_particles = n(),
            `Sample Date` = first(`Sample Date`),
            `Mesh Size (micron)` = first(`Mesh Size (micron)`),
            `Sample Depth (cm)` = first(`Sample Depth (cm)`),
            sample_location = first(sample_location)
  )

# write.csv(Simple_summ_river_data_for_Cori, "River_data_for_Cori_simple_summ.csv")







# Older part dets ----


Part_dets <- read_csv("particle_details_all_mbms_06122025.csv") %>% 
  mutate(
    Client_ID_MSSupdate = case_when(
      sample_id %in% c("MBMS_02_07Dec23_PreDS_1of1_lft", "MBMS_02_07Dec23_PreDS_1of1_rt",
                       "MBMS_02_07DEC23_PreDS_1of1_lft", "MBMS_02_07DEC23_PreDS_1of1_rt") ~ "CRR20231207SS_1",
      sample_id %in% c("MBMS_02_SLL_AQ1_redo", "MBMS_02_SLL_AQ2", "MBMS_02_SLL_AQ3") ~ "SLL20240528S",
      
      
      sample_id %in% c("MBMS_06_07DEC23_Pst1DS_1of1_lft", "MBMS_06_07DEC23_Pst1DS_1of1_rt", "MBMS_06_07DEC23_Pst3DS_1of2_lft",
                       "MBMS_06_07DEC23_Pst3DS_1of2_rt", "MBMS_06_07DEC23_Pst3DS_2of2_lft", "MBMS_06_07DEC23_Pst3DS_2of2_rt") ~ "CRR20231207SS_2",
      
      sample_id %in% c("MBMS_18_07DEC23_PstDS_1of3_lft", "MBMS_18_07DEC23_PstDS_1of3_rt", "MBMS_18_07DEC23_PstDS_2of3_lft",
                       "MBMS_18_07DEC23_PstDS_2of3_rt", "MBMS_18_07DEC23_PstDS_3of3_lft", "MBMS_18_07DEC23_PstDS_3of3_rt") ~ "SLR20231220SS",
      sample_id %in% c("MBMS_20_07DEC23_Pst2DS_1of1_lft", "MBMS_20_07DEC23_Pst2DS_1of1_rt", "MBMS_20_07DEC23_Pst3DS_1of2_lft",
                       "MBMS_20_07DEC23_Pst3DS_1of2_rt", "MBMS_20_07DEC23_Pst3DS_2of2_lft", "MBMS_20_07DEC23_Pst3DS_2of2_rt") ~ "SLR20231220SD",
      
      sample_id %in% c("MBMS_07_07DEC23_PreDS_1of1_lft", "MBMS_07_07DEC23_PreDS_1of1_rt",
                       "MBMS_07_07DEC23_PstDS_1of1_lft", "MBMS_07_07DEC23_PstDS_1of1_rt") ~ "CRR20231207_WaterBlank",
      
      sample_id %in% c("MBMS_09_07DEC23_PstDS_1of1_lft", "MBMS_09_07DEC23_PstDS_1of1_rt",
                       "MBMS_09_07DEC23_PreDS_2of3_lft", "MBMS_09_07DEC23_PreDS_2of3_rt") ~ "SRR20231207SS",
      sample_id == "MBMS_11_07DEC23_Pst3DS_1of2_lft" ~  "SRR20231207SD", 
      sample_id %in% c("MBMS_11_07DEC23_Pst3DS_1of2_rt", "MBMS_11_07DEC23_Pst3DS_2of2_lft",
                       "MBMS_11_07DEC23_Pst3DS_2of2_rt") ~ "CRR20231207SD",
      sample_id %in% c("MBMS_14_07DEC23_Pst3DS_1of2_lft", "MBMS_14_07DEC23_Pst3DS_1of2_rt", "MBMS_14_07DEC23_Pst3DS_2of2_lft",
                       "MBMS_14_07DEC23_Pst3DS_2of2_lft_2", "MBMS_14_07DEC23_Pst3DS_2of2_rt", "MBMS_14_07DEC23_Pst3DS_2of2_rt_2",
                       "MBMS_16_07DEC23_PreDS_1of3_lft", "MBMS_16_07DEC23_PreDS_1of3_rt", "MBMS_16_07DEC23_PreDS_2of3_lft",
                       "MBMS_16_07DEC23_PreDS_3of3_lft", "MBMS_16_07DEC23_PreDS_2of3_rt", "MBMS_16_07DEC23_PreDS_3of3_rt") ~ "PRR20231218SS",
      sample_id %in% c("MBMS_16_07Dec23_PreDS_1of3_lft", "MBMS_16_07Dec23_PreDS_1of3_rt", "MBMS_16_07Dec23_PreDS_2of3_lft",
                       "MBMS_16_07Dec23_PreDS_2of3_rt", "MBMS_16_07Dec23_PreDS_3of3_lft", "MBMS_16_07Dec23_PreDS_3of3_rt", 
                       "MBMS_16_07DEC23_PstDS_1of1_lft", "MBMS_16_07DEC23_PstDS_1of1_rt", "MBMS_16_07DEC23_PstDS_lft", "MBMS_16_07DEC23_PstDS_rt") ~ "PRR20231218SD",
      sample_id %in% c("MBMS02_CRL_1OF2", "MBMS02_CRL_2OF2") ~ "CRL20240529S",
      sample_id %in% c("MBMS02_CRM_1OF2", "MBMS02_CRM_2OF2") ~ "CRM20240529S",
      sample_id %in% c("MBMS02_CRO_1OF2", "MBMS02_CRO_2OF2") ~ "CRO20240605S",
      sample_id %in% c("MBMS02_CRU_1OF2", "MBMS02_CRU_2OF2") ~ "CRU20240529S",
      sample_id %in% c("MBMS02_PRL_1OF2", "MBMS02_PRL_2OF2") ~ "PRL20240528S",
      sample_id %in% c("MBMS02_PRM_1OF3", "MBMS02_PRM_2OF3", "MBMS02_PRM_3OF3") ~ "PRM20240528S",
      sample_id == "MBMS02_PRO" ~ "PRO20240606S",
      sample_id %in% c("MBMS02_PRU_1OF3", "MBMS02_PRU_2OF3", "MBMS02_PRU_3OF3") ~ "PRU20240528S",
      sample_id %in% c("MBMS02_SLM_AQ1", "MBMS02_SLM_AQ2", "MBMS02_SLM_AQ3") ~ "SLM20240528S",
      sample_id %in% c("MBMS02_SLO_1OF3", "MBMS02_SLO_2OF3", "MBMS02_SLO_3OF3") ~ "SLO20240606S",
      sample_id %in% c("MBMS02_SLU_AQ1", "MBMS02_SLU_AQ2", "MBMS02_SLU_AQ3") ~ "SLU20240528S",
      sample_id %in% c("MBMS02_SRL_AQ1", "MBMS02_SRL_AQ2", "MBMS02_SRL_AQ3") ~ "SRL20240529S",
      sample_id %in% c("MBMS02_SRO_1OF3", "MBMS02_SRO_2OF3", "MBMS02_SRO_3OF3") ~ "SRO20240606S",
      sample_id %in% c("MBMS02_SRU_AQ1", "MBMS02_SRU_AQ2", "MBMS02_SRU_AQ3") ~ "SRU20240529S",
      sample_id %in% c("MBMS_06_22_1of2", "MBMS_06_22_2of2") ~ "CRR20240116SS",
      sample_id %in% c("MBMS_06_24_1of3", "MBMS_06_24_2of3", "MBMS_06_24_3of3") ~ "SLR20240122SS_1",
      sample_id %in% c("MBMS_06_26_1of3", "MBMS_06_26_2of3", "MBMS_06_26_3of3") ~ "SLR20240122SD",
      sample_id %in% c("MBMS_06_28_AQ1", "MBMS_06_28_AQ2", "MBMS_06_28_AQ3_redo2", "MBMS_06_28_AQ32") ~ "SLR20240122SS_2",
      sample_id == "MBMS_06_30_1of1" ~ "SLR20240122_WaterBlank",
      sample_id %in% c("MBMS_06_32_1of3", "MBMS_06_32_2of3", "MBMS_06_32_3of3_REDO", "MBMS_06_32_3of3") ~ "PRR20240123SS",
      sample_id %in% c("MBMS_06_34_1of3", "MBMS_06_34_2of3", "MBMS_06_34_3of3") ~ "PRR20240123SD",
      sample_id %in% c("MBMS_06_36_1OF2", "MBMS_06_36_2OF2_REDO", "MBMS_06_36_2OF2") ~ "CRR20240124SS_1",
      sample_id %in% c("MBMS_06_38_1OF2", "MBMS_06_38_2OF2") ~ "CRR20240124SS_2",
      sample_id %in% c("MBMS_06_40_1of3_REDO", "MBMS_06_40_1of3", "MBMS_06_40_2of3", "MBMS_06_40_3of3") ~ "CRR20240124SD",
      sample_id %in% c("MBMS_06_42_1of2", "MBMS_06_42_2of2") ~ "CRR20240124_WaterBlank",
      sample_id == "MBMS_06_44_1of1" ~ "SRR20240205_WaterBlank",
      
      
      sample_id %in% c("MBMS_06_46_1of3", "MBMS_06_46_2of3", "MBMS_06_46_3of3", 
                       "MBMS_06_46_3OF3A", "MBMS_06_46_3OF3B", "MBMS_06_46_3OF3C") ~ "SRR20240205SD",
      
      sample_id %in% c("MBMS_06_48_1OF2", "MBMS_06_48_2OF2") ~ "SRR20240205SS",
      
      sample_id == "MBMS_06_50_1of1" ~ "SRR20240205SS_2",
      
      
      sample_id == "MBMS_06_52_1of1" ~ "CRR20240206SS",
      sample_id %in% c("MBMS_06_54_1OF2", "MBMS_06_54_2OF2") ~ "CRR20240206SD",
      sample_id == "MBMS_06_56_1of1" ~ "PRR20240208SS",
      sample_id == "MBMS_06_58_1of1" ~ "PRR20240208SD",
      sample_id == "MBMS_06_60_1of1" ~ "SRR20240221SS", 
      sample_id %in% c("MBMS_06B_62_AQ1_REDO3", "MBMS_06B_62_AQ2_REDO", "MBMS_06B_62_AQ3_REDO",
                       "MBMS_06_62_AQ13", "MBMS_06_62_AQ2", "MBMS_06_62_AQ3") ~ "SRR20240221SD",
      sample_id %in% c("MBMS_06B_64_1of2", "MBMS_06B_64_2of2",
                       "MBMS_06_64_1of2", "MBMS_06_64_2of2") ~ "SRR20240303SS",
      sample_id %in% c("MBMS_06_66_AQ1", "MBMS_06_66_AQ2", "MBMS_06_66_AQ3") ~ "SRR20240303SD",   # What is the deal with batch 6 and 6B; is this double counting?
      sample_id %in% c("MBMS_06B_68_1OF2_REDO2", "MBMS_06B_68_2OF2",
                       "MBMS_06_68_1OF22", "MBMS_06_68_2of2A", "MBMS_06_68_2of2B", "MBMS_06_68_2OF2C") ~ "SLR20240330SS",
      sample_id %in% c("MBMS_06B_70_1of2", "MBMS_06B_70_2of2",
                       "MBMS_06_70_1OF2A", "MBMS_06_70_1OF2B", "MBMS_06_70_1OF2C", 
                       "MBMS_06_70_2OF2A", "MBMS_06_70_2OF2B", "MBMS_06_70_2OF2C") ~ "SLR20240330SD",      
      sample_id == "MBMS_06_72_1of1" ~ "SRR20240429SS",
      sample_id == "MBMS_06_74_1of1" ~ "SRR20240429SD",
      sample_id %in% c("MBMS_06_76_1OF1A", "MBMS_06_76_1OF1B", "MBMS_06_76_1OF1C") ~ "SLR20240430SS",
      sample_id %in% c("MBMS_06_78_1of2", "MBMS_06_78_2of2") ~ "SLR20240430SD",
      sample_id == "MBMS_06_80_1of1" ~ "PRR20240501SS",
      sample_id %in% c("MBMS_06_82_1OF1A", "MBMS_06_82_1OF1B", "MBMS_06_82_1OF1C") ~ "PRR20240501SD",
      sample_id %in% c("MBMS_06B_84_1of2", "MBMS_06B_84_2of2",
                       "MBMS_06_84_1of2", "MBMS_06_84_2of2") ~ "CRR20240506SS",
      sample_id %in% c("MBMS_06_86_1of2", "MBMS_06_86_2of2") ~ "CRR20240506SD",
      sample_id == "MBMS_06C_CRL_1OF1_Redo" ~ "CRL20241205S",
      sample_id %in% c("MBMS_06C_CRU_1OF3_REDO", "MBMS_06C_CRU_2OF3", "MBMS_06C_CRU_3OF3",
                       "MBMS_06_CRU_1OF3", "MBMS_06_CRU_2OF3", "MBMS_06_CRU_3OF3") ~ "CRU20241205S",
      sample_id %in% c("MBMS_06C_PRL_2OF3", "MBMS_06C_PRL_3OF3_REDO") ~ "PRL20241204S",          # is MBMS_06C_PRL_1OF3 missing?!?
      sample_id %in% c("MBMS_06C_PRU_1OF2", "MBMS_06C_PRU_2OF2",
                       "MBMS_06_PRU_1OF2", "MBMS_06_PRU_2OF2"
      ) ~ "PRU20241204S",
      sample_id %in% c("MBMS_06C_SLL_DEC_1of3", "MBMS_06C_SLL_DEC_2of3", "MBMS_06C_SLL_DEC_3of3") ~ "SLL20241204S",
      sample_id %in% c("MBMS_06C_SLL_MAR_1of3", "MBMS_06C_SLL_MAR_2OF3_REDO2", "MBMS_06C_SLL_MAR_3OF3") ~ "SLL20240314S",
      sample_id %in% c("MBMS_06C_SLM_1of3", "MBMS_06C_SLM_3OF3",
                       "MBMS_06_SLM_1of3", "MBMS_06_SLM_2of34", "MBMS_06_SLM_3OF3") ~ "SLM20240314S",
      sample_id %in% c("MBMS_06C_SLU_DEC_1of3", "MBMS_06C_SLU_DEC_2of3", "MBMS_06C_SLU_DEC_3OF3") ~ "SLU20241204S",
      sample_id %in% c("MBMS_06C_SLU_MAR_AQ1", "MBMS_06C_SLU_MAR_AQ2", "MBMS_06C_SLU_MAR_AQ3") ~ "SLU20240314S",
      sample_id %in% c("MBMS_06C_SRL_DEC_AQ1", "MBMS_06C_SRL_DEC_AQ2", "MBMS_06C_SRL_DEC_AQ3") ~ "SRL20241205S",
      sample_id %in% c("MBMS_06C_SRL_MAR_1OF3_REDO2", "MBMS_06C_SRL_MAR_2OF3", "MBMS_06C_SRL_MAR_3of3") ~ "SRL20240315S",
      sample_id %in% c("MBMS_06C_SRU_DEC_ 1OF3", "MBMS_06C_SRU_DEC_ 2OF3", "MBMS_06C_SRU_DEC_ 3OF3",
                       "MBMS_06_SRU_DEC") ~ "SRU20241205S",
      sample_id %in% c("MBMS_06C_SRU_MAR_1OF2", "MBMS_06C_SRU_MAR_2OF2") ~ "SRU20240315S",
      sample_id %in% c("MBMS_06C_WATERBLANK_2OF2", 
                       "MBMS_06_WaterBlank_1of2", "MBMS_06_WaterBlank_2of2") ~ "PRU20241204_WaterBlank",                         # is MBMS_06C_WATERBLANK_1OF2 missing?!?
      sample_id %in% c("MIPPR_LFB02_03SEP24_180",  "MIPPR_LFB02_23JUL24", "MIPPR_LFB02_03SEP24_Redo") ~ "Lab-fortified blank, batch 2",
      sample_id %in% c("MIPPR_LFB04_12Feb24_lft", "MIPPR_LFB04_12Feb24_rt") ~ "Lab-fortified blank 1, batch 1",
      sample_id %in% c("MIPPR_LFB3_12Mar24_PstDS_lft", "MIPPR_LFB3_12Mar24_PstDS_rt") ~ "Lab-fortified blank 2, batch 1",
      sample_id %in% c("MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstDS_lft", "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstDS_rt",  "MIPPR_PB_08JAN25_Redo") ~ "Procedural blank 1, batch 1",
      sample_id %in% c("MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstKOH_Fltr_lft(1)", "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstKOH_Fltr_lft", "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstKOH_Fltr_rt") ~ "Procedural blank 2, batch 1",
      sample_id %in% c("MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstKOH_Fltr_lft(1)", "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstKOH_Fltr_lft", "MIPPR_MBMS_PrcdrlBlnk_7Feb24_PstKOH_Fltr_rt") ~ "Procedural blank 2, batch 1",
      sample_id == "MIPPR_PB_23JUL24" ~ "Procedural blank, batch 2",
      TRUE ~ client_id
    ),
    
    Client_ID_MSSupdate = case_when(
      mippr_id ==  "MBMS_04_07DEC23" ~ "CRR20231207SD_2",
      TRUE ~ Client_ID_MSSupdate),
    
    sample_type = case_when(
      Client_ID_MSSupdate %in% c("2", "4", "9", "11", "14", "16", "18", "20",
                                 "SRR20231207SS", "PRR20231218SD", "CRR20240116SS",
                                 "SLR20240122SS_1", "SLR20240122SD", "SLR20240122SS_2",
                                 "PRR20240123SS", "PRR20240123SD", "CRR20240124SS_1",
                                 "CRR20240124SS_2", "CRR20240124SD", "SRR20240205SD",
                                 "SRR20240205SS", "SRR20240205SS_2", "SRR20240205SD",
                                 "CRR20240206SS", "CRR20240206SD", "PRR20240208SS",
                                 "PRR20240208SD", "SRR20240221SS", "SRR20240221SD",
                                 "SRR20240303SS", "SRR20240303SD", "SLR20240330SS",
                                 "SLR20240330SD", "SRR20240429SS", "SRR20240429SD",
                                 "SLR20240430SS", "SLR20240430SD", "PRR20240501SS",
                                 "PRR20240501SD", "CRR20240506SS", "CRR20240506SD",
                                 "CRR20231207SD", "CRR20231207SD_2", "CRR20231207SS_1",
                                 "CRR20231207SS_2", "PRR20231218SS", "SLR20231220SD", "SLR20231220SS",
                                 "SRR20231207SD") ~ "river water",
      
      Client_ID_MSSupdate %in% c("SLL20240528S", "CRL20240904S", "PRL20240903S", "SLM20240903S", 
                                 "SLU20240903S", "SRL20240904S", "CRL20240529S", "CRM20240529S",
                                 "CRU20240529S", "PRL20240528S", "PRM20240528S", 
                                 "PRU20240528S","SLM20240528S", "SLU20240528S", "SRL20240529S", 
                                 "SRU20240529S", "CRL20241205S", "CRU20241205S","PRL20241204S",
                                 "PRU20241204S", "SLL20241204S", "SLL20240314S", "SLM20240314S",
                                 "SLU20241204S", "SLU20240314S", "SRL20241205S", "SRL20240315S",
                                 "SRU20241205S",  "SRU20240315S", "SRM20240315S") ~ "beach sand",
      
      Client_ID_MSSupdate %in% c("PRO20240918S", "SLO20240918S", "CRO20240605S", "PRO20240606S", 
                                 "SLO20240606S", "SRO20240606S") ~ "ocean water",
      
      Client_ID_MSSupdate == "6" ~ "sediment",
      
      Client_ID_MSSupdate %in% c("CR20240904_AirBlank", "20240917_4ozWaterBlank", 
                                 "SL20240903_AirBlank", "SR20240904_AirBlank", "7",
                                 "SR20240904_WaterBlank", "CRR20231207_WaterBlank",
                                 "SLR20240122_WaterBlank", "CRR20240124_WaterBlank",
                                 "SRR20240205_WaterBlank", "PRU20241204_WaterBlank") ~ "field blank",
      
      Client_ID_MSSupdate %in% c("Lab-fortified blank, batch 2",
                                 "Lab-fortified blank 1, batch 1",
                                 "Lab-fortified blank 2, batch 1") ~ "lab spike & recovery",
      Client_ID_MSSupdate %in% c("Procedural blank 1, batch 1", 
                                 "Procedural blank 2, batch 1", 
                                 "Procedural blank, batch 2") ~ "lab blank",
      TRUE ~ Client_ID_MSSupdate),
    material_simple = case_when(
      material_class %in% c("other plastic",
                            "styrene-butadiene",
                            "styrene-isoprene",
                            "ethylene-vinyl acetate",
                            "styrene-acrylonitrile (san)",
                            "cellulose derivatives (ether cellulose)",
                            "acrylonitrile butadiene styrene (abs)" ) ~ "plastic",
      str_detect(material_class, "poly") ~ "plastic",
      TRUE ~ material_class
    ),
    # Client_ID_MSSupdate = ifelse(client_id == "66-Salinas River, 50um @1m", 
    #                              "SRR20240303SD", Client_ID_MSSupdate),
    # sample_type = ifelse(sample_type == "66-Salinas River, 50um @1m", 
    #                      "river water", sample_type),
    sample_or_blank = if_else(str_detect(sample_type, "blank"), "blank", "sample"),
    sample_location = case_when(
      str_detect(Client_ID_MSSupdate, "^SL[R|O|U|M|L]") ~ "San Lorenzo",
      str_detect(Client_ID_MSSupdate, "^PR[R|O|U|M|L]") ~ "Pajaro",
      str_detect(Client_ID_MSSupdate, "^SR[R|O|U|M|L]") ~ "Salinas",
      str_detect(Client_ID_MSSupdate, "^CR[R|O|U|M|L]") ~ "Carmel",
      TRUE ~ NA_character_
    ),
    client_id = as.integer(sub("^(\\d+).*", "\\1", client_id))
  ) %>%
  rename("sample_prop" = "sample_percent") %>% 
  filter(Client_ID_MSSupdate != "CRR20231207_WaterBlank") # exclude this blank because it combines the surface and deep water samples



Part_dets_addition_raw <- read_csv("full_particle_data_10.20.25_addition.csv") %>%
  
  # Remove the blank sample completely
  filter(
    Client_ID_MSSupdate != "Lab air blank, batch 7",
    Client_ID_MSSupdate != "SRR20250403_blank"
  ) %>%
  
  mutate(
    # Fix all bad ID cases
    Client_ID_MSSupdate = case_when(
      Client_ID_MSSupdate == "SRR20230303SS" ~ "SRR20250303SS",
      
      # Remove stray newline characters
      str_detect(Client_ID_MSSupdate, "^PRR20250218SS") ~ "PRR20250218SS",
      
      # Merge _1 and _2 into a single ID
      Client_ID_MSSupdate %in% c("SRR20250403SS_1", "SRR20250403SS_2") ~ "SRR20250403SS",
      
      TRUE ~ Client_ID_MSSupdate
    ),
    
    # Sample type
    sample_type = case_when(
      str_sub(Client_ID_MSSupdate, 3, 3) == "R" ~ "river water",
      str_sub(Client_ID_MSSupdate, 3, 3) %in% c("U", "L", "M") ~ "beach sand",
      str_sub(Client_ID_MSSupdate, 3, 3) == "O" ~ "ocean water",
      Client_ID_MSSupdate %in% c("SRR20250403_blank") ~ "field blank",
      str_detect(Client_ID_MSSupdate, regex("Lab-fortified blank", ignore_case = TRUE)) ~ "lab spike & recovery",
      str_detect(Client_ID_MSSupdate, regex("Process blank", ignore_case = TRUE)) ~ "lab blank",
      TRUE ~ NA_character_
    ),
    
    # Material simplification
    material_simple = case_when(
      material_class %in% c(
        "other plastic", "styrene-butadiene", "styrene-isoprene", "ethylene-vinyl acetate",
        "styrene-acrylonitrile (san)", "cellulose derivatives (ether cellulose)",
        "acrylonitrile butadiene styrene (abs)"
      ) ~ "plastic",
      str_detect(material_class, "poly") ~ "plastic",
      TRUE ~ material_class
    ),
    
    sample_or_blank = if_else(str_detect(sample_type, "blank"), "blank", "sample"),
    
    # Sample location
    sample_location = case_when(
      str_detect(Client_ID_MSSupdate, "^SL[R|O|U|M|L]") ~ "San Lorenzo",
      str_detect(Client_ID_MSSupdate, "^PR[R|O|U|M|L]") ~ "Pajaro",
      str_detect(Client_ID_MSSupdate, "^SR[R|O|U|M|L]") ~ "Salinas",
      str_detect(Client_ID_MSSupdate, "^CR[R|O|U|M|L]") ~ "Carmel",
      TRUE ~ NA_character_
    ),
    
    # override ID for client_id == 120
    Client_ID_MSSupdate = if_else(
      client_id == 120,
      "CRR20250313SS",
      Client_ID_MSSupdate
    ),
    
    client_id = as.integer(sub("^(\\d+).*", "\\1", client_id)),
    particle_id = as.double(particle_id)
  ) %>%
  
  rename(sample_prop = filter_ratio)


# Find the columns that are common to both data frames
common_cols <- intersect(colnames(Part_dets), colnames(Part_dets_addition_raw))

# Subset both data frames to only those columns
Part_dets_sub <- Part_dets[, common_cols]
Part_dets_addition_raw_sub <- Part_dets_addition_raw[, common_cols]

# rbind them together: Part_dets first, then Part_dets_addition_raw
Part_dets_comb <- rbind(Part_dets_sub, Part_dets_addition_raw_sub)

Part_dets_comb <- Part_dets_comb %>%
  mutate(sample_depth_general = case_when(
    sample_type == "river water" & grepl("SS", Client_ID_MSSupdate, ignore.case = TRUE) ~ "surface",
    sample_type == "river water" & grepl("SD", Client_ID_MSSupdate, ignore.case = TRUE) ~ "depth",
    TRUE ~ NA_character_
  ))

#Save this as an Rdata file that can be loaded in another R studio project

saveRDS(Part_dets_comb, file = "Part_dets_comb.rds")

# Small_MPs_beach <- Part_dets_comb %>% 
#   filter(sample_type == "beach sand")
# 
# SmallMPdata_BeachSand <- write_csv(Small_MPs_beach, "SmallMPdata_BeachSand.csv")




Part_dets_summ <- Part_dets_comb %>%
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



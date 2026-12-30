
###################################################################################
##                     SUMMARY: GROUND-TRUTHED DATA POINTS                       ##
###################################################################################

##----------------------- Alison Long - Dec 2026 -------------------------

# STEP 7: Summarize new point dataset from AAFC and conduct exploratory data analysis

# Original version of v3 dataset was missing data for a bunch of the binary rasters so
# AAFC provided a revised version the following day

# load packages
library(tidyverse)
library(readxl)

# set directories
pt_dir   <- ("R:/CanadianGrasslands/WG_Classification/processed/groundtruthed_data_points/new_dataset_from_EL_Dec2026")
proc_dir <- ("R:/CanadianGrasslands/processeddatasets")
ccs_dir  <- ("R:/CanadianGrasslands/processeddatasets/boundaries/census-consolidated-subdivisions")

############################# load and prep data ####################################

# new point dataset
pts <- read.csv(file.path(pt_dir, "point_raster_extract_v3.csv"))

ref_cols <- c("Source_ID", "Year_Colle", "LC_Class_O", "LC_Class_N")
binary_cols <- names(pts)[5:31]
triclass_cols <- names(pts)[32:48]
au_cols <- names(pts)[49:50]
raster_cols <- c(binary_cols, triclass_cols)

stopifnot(identical(names(pts)[1:4], ref_cols), ncol(pts) == 50)

# Convert raster classifications to long format
raster_long <- pts %>%
  select(all_of(ref_cols), all_of(raster_cols)) %>%
  pivot_longer(all_of(raster_cols),
               names_to = "raster", values_to = "raster_value") %>%
  mutate(raster_type = if_else(raster %in% binary_cols, "Binary", "Triclass"))

# load CCS lookup file
ccs <- read.csv(file.path(ccs_dir, "ccs_aligned_class_sa_rast_lookup_Dec2026_BAD.csv"))
str(ccs)

# Add CCSUID to points using the CCS lookup table
pts <- pts %>%
  left_join(ccs %>% select(ID, CCSUID),
            by = c("ccs_aligned_class_sa_rast" = "ID"),
            relationship = "many-to-one") %>%
  rename(ccsuid = CCSUID)

# Check for unmatched IDs
pts %>%
  filter(!is.na(ccs_aligned_class_sa_rast), is.na(ccsuid)) %>%
  count(ccs_aligned_class_sa_rast)

# check where AAFC_FieldData points fall (ecodistricts 730 to 1018 - AB and BC)
pts %>%
  count(Source_ID, ecodistricts_clean_rast_Oct2026, name = "n") %>%
  group_by(Source_ID) %>%
  ungroup() %>%
  print(n = Inf)

#      Source_ID               ecodistricts_clean_rast_Oct2026     n
# 1006 AAFC_FieldData                                      730    25
# 1007 AAFC_FieldData                                      731    21
# 1008 AAFC_FieldData                                      738     1
# 1009 AAFC_FieldData                                      739    21
# 1010 AAFC_FieldData                                      740    14
# 1011 AAFC_FieldData                                      744     2
# 1012 AAFC_FieldData                                      750    39
# 1013 AAFC_FieldData                                      757     3
# 1014 AAFC_FieldData                                      758     3
# 1015 AAFC_FieldData                                      769    17
# 1016 AAFC_FieldData                                      771    23
# 1017 AAFC_FieldData                                      777    10
# 1018 AAFC_FieldData                                      779     7
# 1019 AAFC_FieldData                                      786     3
# 1020 AAFC_FieldData                                      787    75
# 1021 AAFC_FieldData                                      790    13
# 1022 AAFC_FieldData                                      791     7
# 1023 AAFC_FieldData                                      793    44
# 1024 AAFC_FieldData                                      797    23
# 1025 AAFC_FieldData                                      798     2
# 1026 AAFC_FieldData                                      799    44
# 1027 AAFC_FieldData                                      800    72
# 1028 AAFC_FieldData                                      801    12
# 1029 AAFC_FieldData                                      802     5
# 1030 AAFC_FieldData                                      804    47
# 1031 AAFC_FieldData                                      805     1
# 1032 AAFC_FieldData                                      806   245
# 1033 AAFC_FieldData                                      807    26
# 1034 AAFC_FieldData                                      808    82
# 1035 AAFC_FieldData                                      809   112
# 1036 AAFC_FieldData                                      811     4
# 1037 AAFC_FieldData                                      812   130
# 1038 AAFC_FieldData                                      814   138
# 1039 AAFC_FieldData                                      815   115
# 1040 AAFC_FieldData                                      818    65
# 1041 AAFC_FieldData                                      819    29
# 1042 AAFC_FieldData                                      820     7
# 1043 AAFC_FieldData                                      821    51
# 1044 AAFC_FieldData                                      823    89
# 1045 AAFC_FieldData                                      828   122
# 1046 AAFC_FieldData                                      829    43
# 1047 AAFC_FieldData                                      832    89
# 1048 AAFC_FieldData                                      833   141
# 1049 AAFC_FieldData                                      834     6
# 1050 AAFC_FieldData                                      836     1
# 1051 AAFC_FieldData                                      838    59
# 1052 AAFC_FieldData                                     1017     6
# 1053 AAFC_FieldData                                     1018    45

# isolate ccs in temperate scope
ccs_temp <- read.csv(file.path(ccs_dir, "ccs_aligned_tempscope_rast_lookup_Dec2026.csv"))

# filter point dataset to only include CCS that fall in temperate scope
pts_temp <- pts %>%
  semi_join(ccs_temp, by = c("ccsuid" = "CCSUID"))

# points excluded from pts_temp
pts %>%
  anti_join(pts_temp, by = "ccsuid") %>%
  count(ccsuid, name = "n_points", sort = TRUE) %>%
  as_tibble() %>%
  print(n = Inf)

#    ccsuid n_points
# 1 4816037     7242
# 2 4812037     3364
# 3 4816051     3044
# 4 4817033     2505
# 5 4622046     2426
# 6 4623062     2145
# 7 4813044     2133
# 8      NA     1740
# 9 4718090     1437
# 10 4714067     1279
# 11 4618091     1022
# 12 5921030      104
# 13 5947021       89
# 14 5921016       79
# 15 5919015       78
# 16 5917029       69
# 17 5919008       65
# 18 5917021       49
# 19 5917027       48
# 20 5923035       44
# 21 5921007       40
# 22 5947027       40
# 23 5915001       39
# 24 5917015       39
# 25 5921036       39
# 26 5917005       37
# 27 5919033       33
# 28 4601046       31
# 29 5926021       28
# 30 5915075       24
# 31 5921034       21
# 32 5923033       20
# 33 4601057       18
# 34 4601071       18
# 35 5923039       18
# 36 5909052       16
# 37 5909062       15
# 38 5927010       13
# 39 5917056        9
# 40 5909036        7
# 41 5927016        7
# 42 3556027        5
# 43 5915015        5
# 44 5921032        5
# 45 5909034        4
# 46 5926022        4
# 47 5926024        4

# rows of pts_temp where ccs is NA - 0
pts_temp %>%
  filter(is.na(ccsuid)) %>%
  as_tibble() %>%
  print(n = Inf)

# Convert raster classifications to long format
raster_long_temp <- pts_temp %>%
  select(all_of(ref_cols), all_of(raster_cols)) %>%
  pivot_longer(all_of(raster_cols),
               names_to = "raster", values_to = "raster_value") %>%
  mutate(raster_type = if_else(raster %in% binary_cols, "Binary", "Triclass"))

############################# data exploration ####################################

# ============================================================
# 1. REFERENCE DATA COMPOSITION
# ============================================================

# Reference class frequencies
class_summary <- pts %>%
  count(LC_Class_N, name = "n") %>%
  mutate(percent = 100 * n / sum(n)) %>%
  arrange(desc(n))

print(class_summary)

# original (bad):
#   LC_Class_N      n   percent
# 1      OTHER 693295 86.729416
# 2       TAME  61482  7.691240
# 3     NATIVE  44600  5.579345

# revised:
#   LC_Class_N      n   percent
# 1      OTHER 693295 86.729416
# 2       TAME  61482  7.691240
# 3     NATIVE  44600  5.579345

# Reference source frequencies
source_summary <- pts %>%
  count(Source_ID, name = "n") %>%
  mutate(percent = 100 * n / sum(n)) %>%
  arrange(desc(n))

print(source_summary)

# original (bad):
#                  Source_ID      n     percent
# 1             AAFC_CI_2020 356050 44.54093625
# 2             AAFC_CI_2025 303323 37.94492461
# 3     AAFC_LUTS_Woody_2020  71465  8.94008709
# 4             AAFC_CI_2023  18591  2.32568613
# 5            OpenWater_pts   9264  1.15890250
# 6  AAFC_ACI_DU_Wetlands_Pr   7720  0.96575208
# 7      AAFC_ACI_Field_2023   6095  0.76246877
# 8       AAFC_PFRA_CP_Ortho   5559  0.69541656
# 9                 CFGA_NGI   4317  0.54004556
# 10          ACI_field_2024   4154  0.51965468
# 11          CFGA_UnknownYr   2269  0.28384605
# 12          AAFC_FieldData   2139  0.26758338
# 13     AAFC_ACI_Field_2025   2127  0.26608221
# 14   AAFC_BAREpts_Prairies   2125  0.26583202
# 15           SK_PLI_Native   2075  0.25957715
# 16              ORTHO_2025    905  0.11321316
# 17            AAFC_CI_2022    538  0.06730241
# 18              ORTHO_2023    439  0.05491777
# 19          CFGA_Woody_pts    222  0.02777163

# revised: 
#                  Source_ID      n     percent
# 1             AAFC_CI_2020 356050 44.54093625
# 2             AAFC_CI_2025 303323 37.94492461
# 3     AAFC_LUTS_Woody_2020  71465  8.94008709
# 4             AAFC_CI_2023  18591  2.32568613
# 5            OpenWater_pts   9264  1.15890250
# 6  AAFC_ACI_DU_Wetlands_Pr   7720  0.96575208
# 7      AAFC_ACI_Field_2023   6095  0.76246877
# 8       AAFC_PFRA_CP_Ortho   5559  0.69541656
# 9                 CFGA_NGI   4317  0.54004556
# 10          ACI_field_2024   4154  0.51965468
# 11          CFGA_UnknownYr   2269  0.28384605
# 12          AAFC_FieldData   2139  0.26758338
# 13     AAFC_ACI_Field_2025   2127  0.26608221
# 14   AAFC_BAREpts_Prairies   2125  0.26583202
# 15           SK_PLI_Native   2075  0.25957715
# 16              ORTHO_2025    905  0.11321316
# 17            AAFC_CI_2022    538  0.06730241
# 18              ORTHO_2023    439  0.05491777
# 19          CFGA_Woody_pts    222  0.02777163

# Reference class composition by source
class_by_source <- pts %>%
  count(Source_ID, LC_Class_N, name = "n") %>%
  group_by(Source_ID) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

print(class_by_source, n = Inf)

#   Source_ID               LC_Class_N      n percent
# 1 AAFC_ACI_DU_Wetlands_Pr OTHER        7720 100    
# 2 AAFC_ACI_Field_2023     OTHER        6095 100    
# 3 AAFC_ACI_Field_2025     NATIVE         69   3.24 
# 4 AAFC_ACI_Field_2025     OTHER         586  27.6  
# 5 AAFC_ACI_Field_2025     TAME         1472  69.2  
# 6 AAFC_BAREpts_Prairies   OTHER        2125 100    
# 7 AAFC_CI_2020            NATIVE       1274   0.358
# 8 AAFC_CI_2020            OTHER      331097  93.0  
# 9 AAFC_CI_2020            TAME        23679   6.65 
# 10 AAFC_CI_2022            NATIVE        254  47.2  
# 11 AAFC_CI_2022            OTHER         284  52.8  
# 12 AAFC_CI_2023            NATIVE      18591 100    
# 13 AAFC_CI_2025            NATIVE      10958   3.61 
# 14 AAFC_CI_2025            OTHER      262375  86.5  
# 15 AAFC_CI_2025            TAME        29990   9.89 
# 16 AAFC_FieldData          NATIVE       2139 100    
# 17 AAFC_LUTS_Woody_2020    OTHER       71465 100    
# 18 AAFC_PFRA_CP_Ortho      NATIVE       5559 100    
# 19 ACI_field_2024          NATIVE        190   4.57 
# 20 ACI_field_2024          TAME         3964  95.4  
# 21 CFGA_NGI                NATIVE       3075  71.2  
# 22 CFGA_NGI                OTHER        1242  28.8  
# 23 CFGA_UnknownYr          NATIVE        149   6.57 
# 24 CFGA_UnknownYr          OTHER          62   2.73 
# 25 CFGA_UnknownYr          TAME         2058  90.7  
# 26 CFGA_Woody_pts          OTHER         222 100    
# 27 ORTHO_2023              NATIVE        115  26.2  
# 28 ORTHO_2023              OTHER         324  73.8  
# 29 ORTHO_2025              NATIVE        152  16.8  
# 30 ORTHO_2025              OTHER         434  48.0  
# 31 ORTHO_2025              TAME          319  35.2  
# 32 OpenWater_pts           OTHER        9264 100    
# 33 SK_PLI_Native           NATIVE       2075 100  

# Reference points by collection year
year_summary <- pts %>%
  count(Year_Colle, name = "n") %>%
  arrange(Year_Colle)

print(year_summary)

# original (bad):
#   Year_Colle      n
# 1       2020 427529
# 2       2022   8480
# 3       2023  25125
# 4       2024   6229
# 5       2025 311900
# 6       9999  20114

# revised:
#   Year_Colle      n
# 1       2020 427529
# 2       2022   8196
# 3       2023  27264
# 4       2024   6229
# 5       2025 311009
# 6       9999  19150

# Reference year by source
year_by_source <- pts %>%
  count(Source_ID, Year_Colle, name = "n") %>%
  group_by(Source_ID) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

print(year_by_source, n = Inf)

#   Source_ID               Year_Colle      n percent
# 1 AAFC_ACI_DU_Wetlands_Pr       2022   7720  100   
# 2 AAFC_ACI_Field_2023           2023   6095  100   
# 3 AAFC_ACI_Field_2025           2025   2127  100   
# 4 AAFC_BAREpts_Prairies         9999   2125  100   
# 5 AAFC_CI_2020                  2020 356050  100   
# 6 AAFC_CI_2022                  2022    254   47.2 
# 7 AAFC_CI_2022                  9999    284   52.8 
# 8 AAFC_CI_2023                  2023  18591  100   
# 9 AAFC_CI_2025                  2025 303323  100   
# 10 AAFC_FieldData                2023   2139  100   
# 11 AAFC_LUTS_Woody_2020          2020  71465  100   
# 12 AAFC_PFRA_CP_Ortho            2025   5559  100   
# 13 ACI_field_2024                2024   4154  100   
# 14 CFGA_NGI                      9999   4317  100   
# 15 CFGA_UnknownYr                9999   2269  100   
# 16 CFGA_Woody_pts                2022    222  100   
# 17 ORTHO_2023                    2023    439  100   
# 18 ORTHO_2025                    2020     14    1.55
# 19 ORTHO_2025                    9999    891   98.5 
# 20 OpenWater_pts                 9999   9264  100   
# 21 SK_PLI_Native                 2024   2075  100  

# Reference class composition by year
class_by_year <- pts %>%
  count(Year_Colle, LC_Class_N, name = "n") %>%
  group_by(Year_Colle) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

# Plot class distribution
p1 <- ggplot(class_summary,
             aes(x = reorder(LC_Class_N, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(x = "Reference class", y = "Number of points",
       title = "Reference class distribution") +
  theme_minimal()

print(p1)

# Plot source distribution
p2 <- ggplot(source_summary,
             aes(x = reorder(Source_ID, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(x = "Reference source", y = "Number of points",
       title = "Reference points by source") +
  theme_minimal()

print(p2)

# Plot class composition by source
p3 <- ggplot(class_by_source,
             aes(x = Source_ID, y = percent, fill = LC_Class_N)) +
  geom_col() +
  coord_flip() +
  labs(x = "Reference source", y = "Percentage of points",
       fill = "Reference class",
       title = "Reference class composition by source") +
  theme_minimal()

print(p3)

# Plot collection years
p4 <- ggplot(year_summary,
             aes(x = factor(Year_Colle), y = n)) +
  geom_col(fill = "steelblue") +
  labs(x = "Collection year", y = "Number of points",
       title = "Reference points by collection year") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p4)

# ============================================================
# 2. RASTER COVERAGE
# ============================================================

# Overall raster coverage
raster_coverage <- raster_long %>%
  group_by(raster_type, raster) %>%
  summarise(n_total = n(),
            n_valid = sum(!is.na(raster_value)),
            n_missing = sum(is.na(raster_value)),
            percent_coverage = 100 * n_valid / n_total,
            .groups = "drop") %>%
  arrange(raster_type, desc(percent_coverage))

print(raster_coverage, n = Inf)

# orginal (bad):
#   raster_type raster                                         n_total n_valid n_missing percent_coverage
# 1 Binary      dw_reproj_algn_masked_binary                    799377  799318        59         100.0   
# 2 Binary      esri_reproj_algn_masked_binary                  799377  799318        59         100.0   
# 3 Binary      nalcms_reproj_algn_binary_noshrub_masked        799377  799314        63         100.0   
# 4 Binary      luts30_reproj_algn_binary_masked_croplandasta~  799377  799312        65         100.0   
# 5 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshr~  799377  799303        74         100.0   
# 6 Binary      glc_reproj_algn_binary_noshrub_masked           799377  799286        91         100.0   
# 7 Binary      cfga_ngi_merged_reproj_algn_binary              799377  741286     58091          92.7   
# 8 Binary      pudl_reclass_reproj_algn_binary_noshrub         799377  720440     78937          90.1   
# 9 Binary      cgr_reproj_algn_binary_masked                   799377  624415    174962          78.1   
# 10 Binary      sk_pli_merged_reproj_algn_binary_noshrub        799377  349208    450169          43.7   
# 11 Binary      hfi_reproj_algn_binary_gte2015                  799377    1140    798237           0.143 
# 12 Binary      gcc_reproj_algn_binary                          799377     445    798932           0.0557
# 13 Triclass    luts10_reproj_algn_natvtam_masked_croplandast~  799377  799313        64         100.0   
# 14 Triclass    luts30_reproj_algn_natvtam_masked_croplandast~  799377  799312        65         100.0   
# 15 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nosh~  799377  799303        74         100.0   
# 16 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nosh~  799377  798964       413          99.9   
# 17 Triclass    eccc_reclass_reproj_algn_natvtam_masked         799377  778792     20585          97.4   
# 18 Triclass    gpw_reproj_algn_natvtam_noshrub_masked          799377  752422     46955          94.1   
# 19 Triclass    cnvc_algn_mask_natvtam_Dec2026                  799377  722291     77086          90.4   
# 20 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub        799377  720440     78937          90.1   
# 21 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good        799377  629206    170171          78.7   
# 22 Triclass    cgr_reproj_algn_natvtam_masked                  799377  624415    174962          78.1   
# 23 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub       799377  349208    450169          43.7   
# 24 Triclass    pglc_reproj_algn_natvtam                        799377  348574    450803          43.6   
# 25 Triclass    mb_mgi_reproj_algn_natvtam_noshrub              799377  130523    668854          16.3   
# 26 Triclass    plvi_reproj_algn_natvtam_gte2015                799377   26803    772574           3.35 

# revised: 
#   raster_type raster                                         n_total n_valid n_missing percent_coverage
# 1 Binary      dw_reproj_algn_masked_binary                    799377  799318        59         100.0   
# 2 Binary      esri_reproj_algn_masked_binary                  799377  799318        59         100.0   
# 3 Binary      lcc_reproj_algn_binary_noshrub_masked           799377  799316        61         100.0   
# 4 Binary      lcr_reproj_algn_binary_masked                   799377  799315        62         100.0   
# 5 Binary      nalcms_reproj_algn_binary_noshrub_masked        799377  799314        63         100.0   
# 6 Binary      luts10_reproj_algn_binary_masked_croplandasta~  799377  799313        64         100.0   
# 7 Binary      luts30_reproj_algn_binary_masked_croplandasta~  799377  799312        65         100.0   
# 8 Binary      esa_reproj_algn_binary_noshrub_masked           799377  799306        71         100.0   
# 9 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshr~  799377  799303        74         100.0   
# 10 Binary      glc_reproj_algn_binary_noshrub_masked           799377  799286        91         100.0   
# 11 Binary      aafc_aci_2024_merged_reproj_algn_binary_noshr~  799377  798964       413          99.9   
# 12 Binary      eccc_reclass_reproj_algn_binary_masked          799377  778792     20585          97.4   
# 13 Binary      plow_reproj_algn_intact_masked                  799377  776883     22494          97.2   
# 14 Binary      gpw_reproj_algn_binary_noshrub_masked           799377  752422     46955          94.1   
# 15 Binary      cfga_ngi_merged_reproj_algn_binary              799377  741286     58091          92.7   
# 16 Binary      cnvc_algn_mask_binary_Dec2026                   799377  722291     77086          90.4   
# 17 Binary      pudl_reclass_reproj_algn_binary_noshrub         799377  720440     78937          90.1   
# 18 Binary      cgr_reproj_algn_binary_masked                   799377  624415    174962          78.1   
# 19 Binary      pglc_reproj_algn_binary                         799377  348574    450803          43.6   
# 20 Binary      sk_pli_mg_reproj_algn_binary_noshrub            799377  131377    668000          16.4   
# 21 Binary      mb_mgi_reproj_algn_binary_noshrub               799377  130523    668854          16.3   
# 22 Binary      sk_pli_mm_reproj_algn_binary_noshrub            799377  113970    685407          14.3   
# 23 Binary      sk_pli_ap_reproj_algn_binary_noshrub            799377  100615    698762          12.6   
# 24 Binary      plvi_reproj_algn_binary_gte2015                 799377   26803    772574           3.35  
# 25 Binary      sk_pli_cu_reproj_algn_binary_noshrub            799377    3251    796126           0.407 
# 26 Binary      hfi_reproj_algn_binary_gte2015                  799377    1140    798237           0.143 
# 27 Binary      gcc_reproj_algn_binary                          799377     445    798932           0.0557
# 28 Triclass    luts10_reproj_algn_natvtam_masked_croplandast~  799377  799313        64         100.0   
# 29 Triclass    luts30_reproj_algn_natvtam_masked_croplandast~  799377  799312        65         100.0   
# 30 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nosh~  799377  799303        74         100.0   
# 31 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nosh~  799377  798964       413          99.9   
# 32 Triclass    eccc_reclass_reproj_algn_natvtam_masked         799377  778792     20585          97.4   
# 33 Triclass    gpw_reproj_algn_natvtam_noshrub_masked          799377  752422     46955          94.1   
# 34 Triclass    cnvc_algn_mask_natvtam_Dec2026                  799377  722291     77086          90.4   
# 35 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub        799377  720440     78937          90.1   
# 36 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good        799377  629206    170171          78.7   
# 37 Triclass    cgr_reproj_algn_natvtam_masked                  799377  624415    174962          78.1   
# 38 Triclass    pglc_reproj_algn_natvtam                        799377  348574    450803          43.6   
# 39 Triclass    sk_pli_mg_reproj_algn_natvtam_noshrub           799377  131377    668000          16.4   
# 40 Triclass    mb_mgi_reproj_algn_natvtam_noshrub              799377  130523    668854          16.3   
# 41 Triclass    sk_pli_mm_reproj_algn_natvtam_noshrub           799377  113970    685407          14.3   
# 42 Triclass    sk_pli_ap_reproj_algn_natvtam_noshrub           799377  100615    698762          12.6   
# 43 Triclass    plvi_reproj_algn_natvtam_gte2015                799377   26803    772574           3.35  
# 44 Triclass    sk_pli_cu_reproj_algn_natvtam_noshrub           799377    3251    796126           0.407

# Raster coverage by reference class
coverage_by_class <- raster_long %>%
  group_by(raster_type, raster, LC_Class_N) %>%
  summarise(n_total = n(),
            n_valid = sum(!is.na(raster_value)),
            percent_coverage = 100 * n_valid / n_total,
            .groups = "drop")

print(coverage_by_class, n = Inf)

# original (bad):
#   raster_type raster                                        LC_Class_N n_total n_valid percent_coverage
# 1 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ NATIVE       44600   44599        100.0    
# 2 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ OTHER       693295  693244        100.0    
# 3 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ TAME         61482   61460        100.0    
# 4 Binary      cfga_ngi_merged_reproj_algn_binary            NATIVE       44600   44032         98.7    
# 5 Binary      cfga_ngi_merged_reproj_algn_binary            OTHER       693295  643000         92.7    
# 6 Binary      cfga_ngi_merged_reproj_algn_binary            TAME         61482   54254         88.2    
# 7 Binary      cgr_reproj_algn_binary_masked                 NATIVE       44600   42737         95.8    
# 8 Binary      cgr_reproj_algn_binary_masked                 OTHER       693295  536717         77.4    
# 9 Binary      cgr_reproj_algn_binary_masked                 TAME         61482   44961         73.1    
# 10 Binary      dw_reproj_algn_masked_binary                  NATIVE       44600   44600        100      
# 11 Binary      dw_reproj_algn_masked_binary                  OTHER       693295  693268        100.0    
# 12 Binary      dw_reproj_algn_masked_binary                  TAME         61482   61450         99.9    
# 13 Binary      esri_reproj_algn_masked_binary                NATIVE       44600   44600        100      
# 14 Binary      esri_reproj_algn_masked_binary                OTHER       693295  693268        100.0    
# 15 Binary      esri_reproj_algn_masked_binary                TAME         61482   61450         99.9    
# 16 Binary      gcc_reproj_algn_binary                        NATIVE       44600     255          0.572  
# 17 Binary      gcc_reproj_algn_binary                        OTHER       693295      25          0.00361
# 18 Binary      gcc_reproj_algn_binary                        TAME         61482     165          0.268  
# 19 Binary      glc_reproj_algn_binary_noshrub_masked         NATIVE       44600   44600        100      
# 20 Binary      glc_reproj_algn_binary_noshrub_masked         OTHER       693295  693237        100.0    
# 21 Binary      glc_reproj_algn_binary_noshrub_masked         TAME         61482   61449         99.9    
# 22 Binary      hfi_reproj_algn_binary_gte2015                NATIVE       44600      53          0.119  
# 23 Binary      hfi_reproj_algn_binary_gte2015                OTHER       693295     872          0.126  
# 24 Binary      hfi_reproj_algn_binary_gte2015                TAME         61482     215          0.350  
# 25 Binary      luts30_reproj_algn_binary_masked_croplandast~ NATIVE       44600   44599        100.0    
# 26 Binary      luts30_reproj_algn_binary_masked_croplandast~ OTHER       693295  693264        100.0    
# 27 Binary      luts30_reproj_algn_binary_masked_croplandast~ TAME         61482   61449         99.9    
# 28 Binary      nalcms_reproj_algn_binary_noshrub_masked      NATIVE       44600   44599        100.0    
# 29 Binary      nalcms_reproj_algn_binary_noshrub_masked      OTHER       693295  693266        100.0    
# 30 Binary      nalcms_reproj_algn_binary_noshrub_masked      TAME         61482   61449         99.9    
# 31 Binary      pudl_reclass_reproj_algn_binary_noshrub       NATIVE       44600   43429         97.4    
# 32 Binary      pudl_reclass_reproj_algn_binary_noshrub       OTHER       693295  623033         89.9    
# 33 Binary      pudl_reclass_reproj_algn_binary_noshrub       TAME         61482   53978         87.8    
# 34 Binary      sk_pli_merged_reproj_algn_binary_noshrub      NATIVE       44600   19193         43.0    
# 35 Binary      sk_pli_merged_reproj_algn_binary_noshrub      OTHER       693295  305571         44.1    
# 36 Binary      sk_pli_merged_reproj_algn_binary_noshrub      TAME         61482   24444         39.8    
# 37 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ NATIVE       44600   44599        100.0    
# 38 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ OTHER       693295  692905         99.9    
# 39 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ TAME         61482   61460        100.0    
# 40 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ NATIVE       44600   44599        100.0    
# 41 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ OTHER       693295  693244        100.0    
# 42 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ TAME         61482   61460        100.0    
# 43 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      NATIVE       44600   42759         95.9    
# 44 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      OTHER       693295  540140         77.9    
# 45 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      TAME         61482   46307         75.3    
# 46 Triclass    cgr_reproj_algn_natvtam_masked                NATIVE       44600   42737         95.8    
# 47 Triclass    cgr_reproj_algn_natvtam_masked                OTHER       693295  536717         77.4    
# 48 Triclass    cgr_reproj_algn_natvtam_masked                TAME         61482   44961         73.1    
# 49 Triclass    cnvc_algn_mask_natvtam_Dec2026                NATIVE       44600   43620         97.8    
# 50 Triclass    cnvc_algn_mask_natvtam_Dec2026                OTHER       693295  621959         89.7    
# 51 Triclass    cnvc_algn_mask_natvtam_Dec2026                TAME         61482   56712         92.2    
# 52 Triclass    eccc_reclass_reproj_algn_natvtam_masked       NATIVE       44600   44285         99.3    
# 53 Triclass    eccc_reclass_reproj_algn_natvtam_masked       OTHER       693295  679002         97.9    
# 54 Triclass    eccc_reclass_reproj_algn_natvtam_masked       TAME         61482   55505         90.3    
# 55 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        NATIVE       44600   44313         99.4    
# 56 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        OTHER       693295  646956         93.3    
# 57 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        TAME         61482   61153         99.5    
# 58 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ NATIVE       44600   44599        100.0    
# 59 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ OTHER       693295  693265        100.0    
# 60 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ TAME         61482   61449         99.9    
# 61 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ NATIVE       44600   44599        100.0    
# 62 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ OTHER       693295  693264        100.0    
# 63 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ TAME         61482   61449         99.9    
# 64 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            NATIVE       44600    2432          5.45   
# 65 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            OTHER       693295  124053         17.9    
# 66 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            TAME         61482    4038          6.57   
# 67 Triclass    pglc_reproj_algn_natvtam                      NATIVE       44600   36147         81.0    
# 68 Triclass    pglc_reproj_algn_natvtam                      OTHER       693295  280338         40.4    
# 69 Triclass    pglc_reproj_algn_natvtam                      TAME         61482   32089         52.2    
# 70 Triclass    plvi_reproj_algn_natvtam_gte2015              NATIVE       44600     708          1.59   
# 71 Triclass    plvi_reproj_algn_natvtam_gte2015              OTHER       693295   24153          3.48   
# 72 Triclass    plvi_reproj_algn_natvtam_gte2015              TAME         61482    1942          3.16   
# 73 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      NATIVE       44600   43429         97.4    
# 74 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      OTHER       693295  623033         89.9    
# 75 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      TAME         61482   53978         87.8    
# 76 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     NATIVE       44600   19193         43.0    
# 77 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     OTHER       693295  305571         44.1    
# 78 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     TAME         61482   24444         39.8  

# revised: 
#   raster_type raster                                       LC_Class_N n_total n_valid percent_coverage
# 1 Binary      aafc_aci_2024_merged_reproj_algn_binary_nos~ NATIVE       44600   44599        100.0    
# 2 Binary      aafc_aci_2024_merged_reproj_algn_binary_nos~ OTHER       693295  692905         99.9    
# 3 Binary      aafc_aci_2024_merged_reproj_algn_binary_nos~ TAME         61482   61460        100.0    
# 4 Binary      aafc_aci_2025_merged_reproj_algn_binary_nos~ NATIVE       44600   44599        100.0    
# 5 Binary      aafc_aci_2025_merged_reproj_algn_binary_nos~ OTHER       693295  693244        100.0    
# 6 Binary      aafc_aci_2025_merged_reproj_algn_binary_nos~ TAME         61482   61460        100.0    
# 7 Binary      cfga_ngi_merged_reproj_algn_binary           NATIVE       44600   44032         98.7    
# 8 Binary      cfga_ngi_merged_reproj_algn_binary           OTHER       693295  643000         92.7    
# 9 Binary      cfga_ngi_merged_reproj_algn_binary           TAME         61482   54254         88.2    
# 10 Binary      cgr_reproj_algn_binary_masked                NATIVE       44600   42737         95.8    
# 11 Binary      cgr_reproj_algn_binary_masked                OTHER       693295  536717         77.4    
# 12 Binary      cgr_reproj_algn_binary_masked                TAME         61482   44961         73.1    
# 13 Binary      cnvc_algn_mask_binary_Dec2026                NATIVE       44600   43620         97.8    
# 14 Binary      cnvc_algn_mask_binary_Dec2026                OTHER       693295  621959         89.7    
# 15 Binary      cnvc_algn_mask_binary_Dec2026                TAME         61482   56712         92.2    
# 16 Binary      dw_reproj_algn_masked_binary                 NATIVE       44600   44600        100      
# 17 Binary      dw_reproj_algn_masked_binary                 OTHER       693295  693268        100.0    
# 18 Binary      dw_reproj_algn_masked_binary                 TAME         61482   61450         99.9    
# 19 Binary      eccc_reclass_reproj_algn_binary_masked       NATIVE       44600   44285         99.3    
# 20 Binary      eccc_reclass_reproj_algn_binary_masked       OTHER       693295  679002         97.9    
# 21 Binary      eccc_reclass_reproj_algn_binary_masked       TAME         61482   55505         90.3    
# 22 Binary      esa_reproj_algn_binary_noshrub_masked        NATIVE       44600   44600        100      
# 23 Binary      esa_reproj_algn_binary_noshrub_masked        OTHER       693295  693256        100.0    
# 24 Binary      esa_reproj_algn_binary_noshrub_masked        TAME         61482   61450         99.9    
# 25 Binary      esri_reproj_algn_masked_binary               NATIVE       44600   44600        100      
# 26 Binary      esri_reproj_algn_masked_binary               OTHER       693295  693268        100.0    
# 27 Binary      esri_reproj_algn_masked_binary               TAME         61482   61450         99.9    
# 28 Binary      gcc_reproj_algn_binary                       NATIVE       44600     255          0.572  
# 29 Binary      gcc_reproj_algn_binary                       OTHER       693295      25          0.00361
# 30 Binary      gcc_reproj_algn_binary                       TAME         61482     165          0.268  
# 31 Binary      glc_reproj_algn_binary_noshrub_masked        NATIVE       44600   44600        100      
# 32 Binary      glc_reproj_algn_binary_noshrub_masked        OTHER       693295  693237        100.0    
# 33 Binary      glc_reproj_algn_binary_noshrub_masked        TAME         61482   61449         99.9    
# 34 Binary      gpw_reproj_algn_binary_noshrub_masked        NATIVE       44600   44313         99.4    
# 35 Binary      gpw_reproj_algn_binary_noshrub_masked        OTHER       693295  646956         93.3    
# 36 Binary      gpw_reproj_algn_binary_noshrub_masked        TAME         61482   61153         99.5    
# 37 Binary      hfi_reproj_algn_binary_gte2015               NATIVE       44600      53          0.119  
# 38 Binary      hfi_reproj_algn_binary_gte2015               OTHER       693295     872          0.126  
# 39 Binary      hfi_reproj_algn_binary_gte2015               TAME         61482     215          0.350  
# 40 Binary      lcc_reproj_algn_binary_noshrub_masked        NATIVE       44600   44599        100.0    
# 41 Binary      lcc_reproj_algn_binary_noshrub_masked        OTHER       693295  693268        100.0    
# 42 Binary      lcc_reproj_algn_binary_noshrub_masked        TAME         61482   61449         99.9    
# 43 Binary      lcr_reproj_algn_binary_masked                NATIVE       44600   44599        100.0    
# 44 Binary      lcr_reproj_algn_binary_masked                OTHER       693295  693267        100.0    
# 45 Binary      lcr_reproj_algn_binary_masked                TAME         61482   61449         99.9    
# 46 Binary      luts10_reproj_algn_binary_masked_croplandas~ NATIVE       44600   44599        100.0    
# 47 Binary      luts10_reproj_algn_binary_masked_croplandas~ OTHER       693295  693265        100.0    
# 48 Binary      luts10_reproj_algn_binary_masked_croplandas~ TAME         61482   61449         99.9    
# 49 Binary      luts30_reproj_algn_binary_masked_croplandas~ NATIVE       44600   44599        100.0    
# 50 Binary      luts30_reproj_algn_binary_masked_croplandas~ OTHER       693295  693264        100.0    
# 51 Binary      luts30_reproj_algn_binary_masked_croplandas~ TAME         61482   61449         99.9    
# 52 Binary      mb_mgi_reproj_algn_binary_noshrub            NATIVE       44600    2432          5.45   
# 53 Binary      mb_mgi_reproj_algn_binary_noshrub            OTHER       693295  124053         17.9    
# 54 Binary      mb_mgi_reproj_algn_binary_noshrub            TAME         61482    4038          6.57   
# 55 Binary      nalcms_reproj_algn_binary_noshrub_masked     NATIVE       44600   44599        100.0    
# 56 Binary      nalcms_reproj_algn_binary_noshrub_masked     OTHER       693295  693266        100.0    
# 57 Binary      nalcms_reproj_algn_binary_noshrub_masked     TAME         61482   61449         99.9    
# 58 Binary      pglc_reproj_algn_binary                      NATIVE       44600   36147         81.0    
# 59 Binary      pglc_reproj_algn_binary                      OTHER       693295  280338         40.4    
# 60 Binary      pglc_reproj_algn_binary                      TAME         61482   32089         52.2    
# 61 Binary      plow_reproj_algn_intact_masked               NATIVE       44600   44559         99.9    
# 62 Binary      plow_reproj_algn_intact_masked               OTHER       693295  672137         96.9    
# 63 Binary      plow_reproj_algn_intact_masked               TAME         61482   60187         97.9    
# 64 Binary      plvi_reproj_algn_binary_gte2015              NATIVE       44600     708          1.59   
# 65 Binary      plvi_reproj_algn_binary_gte2015              OTHER       693295   24153          3.48   
# 66 Binary      plvi_reproj_algn_binary_gte2015              TAME         61482    1942          3.16   
# 67 Binary      pudl_reclass_reproj_algn_binary_noshrub      NATIVE       44600   43429         97.4    
# 68 Binary      pudl_reclass_reproj_algn_binary_noshrub      OTHER       693295  623033         89.9    
# 69 Binary      pudl_reclass_reproj_algn_binary_noshrub      TAME         61482   53978         87.8    
# 70 Binary      sk_pli_ap_reproj_algn_binary_noshrub         NATIVE       44600    1606          3.60   
# 71 Binary      sk_pli_ap_reproj_algn_binary_noshrub         OTHER       693295   94668         13.7    
# 72 Binary      sk_pli_ap_reproj_algn_binary_noshrub         TAME         61482    4341          7.06   
# 73 Binary      sk_pli_cu_reproj_algn_binary_noshrub         NATIVE       44600    1163          2.61   
# 74 Binary      sk_pli_cu_reproj_algn_binary_noshrub         OTHER       693295    1489          0.215  
# 75 Binary      sk_pli_cu_reproj_algn_binary_noshrub         TAME         61482     599          0.974  
# 76 Binary      sk_pli_mg_reproj_algn_binary_noshrub         NATIVE       44600   13000         29.1    
# 77 Binary      sk_pli_mg_reproj_algn_binary_noshrub         OTHER       693295  106414         15.3    
# 78 Binary      sk_pli_mg_reproj_algn_binary_noshrub         TAME         61482   11963         19.5    
# 79 Binary      sk_pli_mm_reproj_algn_binary_noshrub         NATIVE       44600    3424          7.68   
# 80 Binary      sk_pli_mm_reproj_algn_binary_noshrub         OTHER       693295  103005         14.9    
# 81 Binary      sk_pli_mm_reproj_algn_binary_noshrub         TAME         61482    7541         12.3    
# 82 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_no~ NATIVE       44600   44599        100.0    
# 83 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_no~ OTHER       693295  692905         99.9    
# 84 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_no~ TAME         61482   61460        100.0    
# 85 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_no~ NATIVE       44600   44599        100.0    
# 86 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_no~ OTHER       693295  693244        100.0    
# 87 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_no~ TAME         61482   61460        100.0    
# 88 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good     NATIVE       44600   42759         95.9    
# 89 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good     OTHER       693295  540140         77.9    
# 90 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good     TAME         61482   46307         75.3    
# 91 Triclass    cgr_reproj_algn_natvtam_masked               NATIVE       44600   42737         95.8    
# 92 Triclass    cgr_reproj_algn_natvtam_masked               OTHER       693295  536717         77.4    
# 93 Triclass    cgr_reproj_algn_natvtam_masked               TAME         61482   44961         73.1    
# 94 Triclass    cnvc_algn_mask_natvtam_Dec2026               NATIVE       44600   43620         97.8    
# 95 Triclass    cnvc_algn_mask_natvtam_Dec2026               OTHER       693295  621959         89.7    
# 96 Triclass    cnvc_algn_mask_natvtam_Dec2026               TAME         61482   56712         92.2    
# 97 Triclass    eccc_reclass_reproj_algn_natvtam_masked      NATIVE       44600   44285         99.3    
# 98 Triclass    eccc_reclass_reproj_algn_natvtam_masked      OTHER       693295  679002         97.9    
# 99 Triclass    eccc_reclass_reproj_algn_natvtam_masked      TAME         61482   55505         90.3    
# 100 Triclass    gpw_reproj_algn_natvtam_noshrub_masked       NATIVE       44600   44313         99.4    
# 101 Triclass    gpw_reproj_algn_natvtam_noshrub_masked       OTHER       693295  646956         93.3    
# 102 Triclass    gpw_reproj_algn_natvtam_noshrub_masked       TAME         61482   61153         99.5    
# 103 Triclass    luts10_reproj_algn_natvtam_masked_croplanda~ NATIVE       44600   44599        100.0    
# 104 Triclass    luts10_reproj_algn_natvtam_masked_croplanda~ OTHER       693295  693265        100.0    
# 105 Triclass    luts10_reproj_algn_natvtam_masked_croplanda~ TAME         61482   61449         99.9    
# 106 Triclass    luts30_reproj_algn_natvtam_masked_croplanda~ NATIVE       44600   44599        100.0    
# 107 Triclass    luts30_reproj_algn_natvtam_masked_croplanda~ OTHER       693295  693264        100.0    
# 108 Triclass    luts30_reproj_algn_natvtam_masked_croplanda~ TAME         61482   61449         99.9    
# 109 Triclass    mb_mgi_reproj_algn_natvtam_noshrub           NATIVE       44600    2432          5.45   
# 110 Triclass    mb_mgi_reproj_algn_natvtam_noshrub           OTHER       693295  124053         17.9    
# 111 Triclass    mb_mgi_reproj_algn_natvtam_noshrub           TAME         61482    4038          6.57   
# 112 Triclass    pglc_reproj_algn_natvtam                     NATIVE       44600   36147         81.0    
# 113 Triclass    pglc_reproj_algn_natvtam                     OTHER       693295  280338         40.4    
# 114 Triclass    pglc_reproj_algn_natvtam                     TAME         61482   32089         52.2    
# 115 Triclass    plvi_reproj_algn_natvtam_gte2015             NATIVE       44600     708          1.59   
# 116 Triclass    plvi_reproj_algn_natvtam_gte2015             OTHER       693295   24153          3.48   
# 117 Triclass    plvi_reproj_algn_natvtam_gte2015             TAME         61482    1942          3.16   
# 118 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub     NATIVE       44600   43429         97.4    
# 119 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub     OTHER       693295  623033         89.9    
# 120 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub     TAME         61482   53978         87.8    
# 121 Triclass    sk_pli_ap_reproj_algn_natvtam_noshrub        NATIVE       44600    1606          3.60   
# 122 Triclass    sk_pli_ap_reproj_algn_natvtam_noshrub        OTHER       693295   94668         13.7    
# 123 Triclass    sk_pli_ap_reproj_algn_natvtam_noshrub        TAME         61482    4341          7.06   
# 124 Triclass    sk_pli_cu_reproj_algn_natvtam_noshrub        NATIVE       44600    1163          2.61   
# 125 Triclass    sk_pli_cu_reproj_algn_natvtam_noshrub        OTHER       693295    1489          0.215  
# 126 Triclass    sk_pli_cu_reproj_algn_natvtam_noshrub        TAME         61482     599          0.974  
# 127 Triclass    sk_pli_mg_reproj_algn_natvtam_noshrub        NATIVE       44600   13000         29.1    
# 128 Triclass    sk_pli_mg_reproj_algn_natvtam_noshrub        OTHER       693295  106414         15.3    
# 129 Triclass    sk_pli_mg_reproj_algn_natvtam_noshrub        TAME         61482   11963         19.5    
# 130 Triclass    sk_pli_mm_reproj_algn_natvtam_noshrub        NATIVE       44600    3424          7.68   
# 131 Triclass    sk_pli_mm_reproj_algn_natvtam_noshrub        OTHER       693295  103005         14.9    
# 132 Triclass    sk_pli_mm_reproj_algn_natvtam_noshrub        TAME         61482    7541         12.3  

# Raster coverage by reference source
coverage_by_source <- raster_long %>%
  group_by(raster_type, raster, Source_ID) %>%
  summarise(n_total = n(),
            n_valid = sum(!is.na(raster_value)),
            percent_coverage = 100 * n_valid / n_total,
            .groups = "drop")

print(coverage_by_source, n = Inf)

# original (bad):
#   raster_type raster                                        Source_ID n_total n_valid percent_coverage
# 1 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ AAFC_ACI~    7720    7719         100.0   
# 2 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ AAFC_ACI~    6095    6093         100.0   
# 3 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ AAFC_ACI~    2127    2127         100     
# 4 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ AAFC_BAR~    2125    2125         100     
# 5 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ AAFC_CI_~  356050  356047         100.0   
# 6 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ AAFC_CI_~     538     538         100     
# 7 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ AAFC_CI_~   18591   18591         100     
# 8 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ AAFC_CI_~  303323  303323         100     
# 9 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ AAFC_Fie~    2139    2139         100     
# 10 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ AAFC_LUT~   71465   71464         100.0   
# 11 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ AAFC_PFR~    5559    5559         100     
# 12 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ ACI_fiel~    4154    4133          99.5   
# 13 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ CFGA_NGI     4317    4317         100     
# 14 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ CFGA_Unk~    2269    2268         100.0   
# 15 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ CFGA_Woo~     222     222         100     
# 16 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ ORTHO_20~     439     439         100     
# 17 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ ORTHO_20~     905     905         100     
# 18 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ OpenWate~    9264    9219          99.5   
# 19 Binary      aafc_aci_2025_merged_reproj_algn_binary_nosh~ SK_PLI_N~    2075    2075         100     
# 20 Binary      cfga_ngi_merged_reproj_algn_binary            AAFC_ACI~    7720    7483          96.9   
# 21 Binary      cfga_ngi_merged_reproj_algn_binary            AAFC_ACI~    6095       0           0     
# 22 Binary      cfga_ngi_merged_reproj_algn_binary            AAFC_ACI~    2127       0           0     
# 23 Binary      cfga_ngi_merged_reproj_algn_binary            AAFC_BAR~    2125    1740          81.9   
# 24 Binary      cfga_ngi_merged_reproj_algn_binary            AAFC_CI_~  356050  349817          98.2   
# 25 Binary      cfga_ngi_merged_reproj_algn_binary            AAFC_CI_~     538     538         100     
# 26 Binary      cfga_ngi_merged_reproj_algn_binary            AAFC_CI_~   18591   18474          99.4   
# 27 Binary      cfga_ngi_merged_reproj_algn_binary            AAFC_CI_~  303323  288792          95.2   
# 28 Binary      cfga_ngi_merged_reproj_algn_binary            AAFC_Fie~    2139    2128          99.5   
# 29 Binary      cfga_ngi_merged_reproj_algn_binary            AAFC_LUT~   71465   50295          70.4   
# 30 Binary      cfga_ngi_merged_reproj_algn_binary            AAFC_PFR~    5559    5559         100     
# 31 Binary      cfga_ngi_merged_reproj_algn_binary            ACI_fiel~    4154       0           0     
# 32 Binary      cfga_ngi_merged_reproj_algn_binary            CFGA_NGI     4317    4282          99.2   
# 33 Binary      cfga_ngi_merged_reproj_algn_binary            CFGA_Unk~    2269    2154          94.9   
# 34 Binary      cfga_ngi_merged_reproj_algn_binary            CFGA_Woo~     222     203          91.4   
# 35 Binary      cfga_ngi_merged_reproj_algn_binary            ORTHO_20~     439     439         100     
# 36 Binary      cfga_ngi_merged_reproj_algn_binary            ORTHO_20~     905     905         100     
# 37 Binary      cfga_ngi_merged_reproj_algn_binary            OpenWate~    9264    6412          69.2   
# 38 Binary      cfga_ngi_merged_reproj_algn_binary            SK_PLI_N~    2075    2065          99.5   
# 39 Binary      cgr_reproj_algn_binary_masked                 AAFC_ACI~    7720    6825          88.4   
# 40 Binary      cgr_reproj_algn_binary_masked                 AAFC_ACI~    6095       0           0     
# 41 Binary      cgr_reproj_algn_binary_masked                 AAFC_ACI~    2127       0           0     
# 42 Binary      cgr_reproj_algn_binary_masked                 AAFC_BAR~    2125    1538          72.4   
# 43 Binary      cgr_reproj_algn_binary_masked                 AAFC_CI_~  356050  313458          88.0   
# 44 Binary      cgr_reproj_algn_binary_masked                 AAFC_CI_~     538     538         100     
# 45 Binary      cgr_reproj_algn_binary_masked                 AAFC_CI_~   18591   18040          97.0   
# 46 Binary      cgr_reproj_algn_binary_masked                 AAFC_CI_~  303323  253029          83.4   
# 47 Binary      cgr_reproj_algn_binary_masked                 AAFC_Fie~    2139    2085          97.5   
# 48 Binary      cgr_reproj_algn_binary_masked                 AAFC_LUT~   71465   11000          15.4   
# 49 Binary      cgr_reproj_algn_binary_masked                 AAFC_PFR~    5559    5559         100     
# 50 Binary      cgr_reproj_algn_binary_masked                 ACI_fiel~    4154       0           0     
# 51 Binary      cgr_reproj_algn_binary_masked                 CFGA_NGI     4317    4099          95.0   
# 52 Binary      cgr_reproj_algn_binary_masked                 CFGA_Unk~    2269    1668          73.5   
# 53 Binary      cgr_reproj_algn_binary_masked                 CFGA_Woo~     222     191          86.0   
# 54 Binary      cgr_reproj_algn_binary_masked                 ORTHO_20~     439     439         100     
# 55 Binary      cgr_reproj_algn_binary_masked                 ORTHO_20~     905     905         100     
# 56 Binary      cgr_reproj_algn_binary_masked                 OpenWate~    9264    3050          32.9   
# 57 Binary      cgr_reproj_algn_binary_masked                 SK_PLI_N~    2075    1991          96.0   
# 58 Binary      dw_reproj_algn_masked_binary                  AAFC_ACI~    7720    7720         100     
# 59 Binary      dw_reproj_algn_masked_binary                  AAFC_ACI~    6095    6068          99.6   
# 60 Binary      dw_reproj_algn_masked_binary                  AAFC_ACI~    2127    2127         100     
# 61 Binary      dw_reproj_algn_masked_binary                  AAFC_BAR~    2125    2125         100     
# 62 Binary      dw_reproj_algn_masked_binary                  AAFC_CI_~  356050  356050         100     
# 63 Binary      dw_reproj_algn_masked_binary                  AAFC_CI_~     538     538         100     
# 64 Binary      dw_reproj_algn_masked_binary                  AAFC_CI_~   18591   18591         100     
# 65 Binary      dw_reproj_algn_masked_binary                  AAFC_CI_~  303323  303323         100     
# 66 Binary      dw_reproj_algn_masked_binary                  AAFC_Fie~    2139    2139         100     
# 67 Binary      dw_reproj_algn_masked_binary                  AAFC_LUT~   71465   71465         100     
# 68 Binary      dw_reproj_algn_masked_binary                  AAFC_PFR~    5559    5559         100     
# 69 Binary      dw_reproj_algn_masked_binary                  ACI_fiel~    4154    4122          99.2   
# 70 Binary      dw_reproj_algn_masked_binary                  CFGA_NGI     4317    4317         100     
# 71 Binary      dw_reproj_algn_masked_binary                  CFGA_Unk~    2269    2269         100     
# 72 Binary      dw_reproj_algn_masked_binary                  CFGA_Woo~     222     222         100     
# 73 Binary      dw_reproj_algn_masked_binary                  ORTHO_20~     439     439         100     
# 74 Binary      dw_reproj_algn_masked_binary                  ORTHO_20~     905     905         100     
# 75 Binary      dw_reproj_algn_masked_binary                  OpenWate~    9264    9264         100     
# 76 Binary      dw_reproj_algn_masked_binary                  SK_PLI_N~    2075    2075         100     
# 77 Binary      esri_reproj_algn_masked_binary                AAFC_ACI~    7720    7720         100     
# 78 Binary      esri_reproj_algn_masked_binary                AAFC_ACI~    6095    6068          99.6   
# 79 Binary      esri_reproj_algn_masked_binary                AAFC_ACI~    2127    2127         100     
# 80 Binary      esri_reproj_algn_masked_binary                AAFC_BAR~    2125    2125         100     
# 81 Binary      esri_reproj_algn_masked_binary                AAFC_CI_~  356050  356050         100     
# 82 Binary      esri_reproj_algn_masked_binary                AAFC_CI_~     538     538         100     
# 83 Binary      esri_reproj_algn_masked_binary                AAFC_CI_~   18591   18591         100     
# 84 Binary      esri_reproj_algn_masked_binary                AAFC_CI_~  303323  303323         100     
# 85 Binary      esri_reproj_algn_masked_binary                AAFC_Fie~    2139    2139         100     
# 86 Binary      esri_reproj_algn_masked_binary                AAFC_LUT~   71465   71465         100     
# 87 Binary      esri_reproj_algn_masked_binary                AAFC_PFR~    5559    5559         100     
# 88 Binary      esri_reproj_algn_masked_binary                ACI_fiel~    4154    4122          99.2   
# 89 Binary      esri_reproj_algn_masked_binary                CFGA_NGI     4317    4317         100     
# 90 Binary      esri_reproj_algn_masked_binary                CFGA_Unk~    2269    2269         100     
# 91 Binary      esri_reproj_algn_masked_binary                CFGA_Woo~     222     222         100     
# 92 Binary      esri_reproj_algn_masked_binary                ORTHO_20~     439     439         100     
# 93 Binary      esri_reproj_algn_masked_binary                ORTHO_20~     905     905         100     
# 94 Binary      esri_reproj_algn_masked_binary                OpenWate~    9264    9264         100     
# 95 Binary      esri_reproj_algn_masked_binary                SK_PLI_N~    2075    2075         100     
# 96 Binary      gcc_reproj_algn_binary                        AAFC_ACI~    7720       0           0     
# 97 Binary      gcc_reproj_algn_binary                        AAFC_ACI~    6095      22           0.361 
# 98 Binary      gcc_reproj_algn_binary                        AAFC_ACI~    2127     126           5.92  
# 99 Binary      gcc_reproj_algn_binary                        AAFC_BAR~    2125       0           0     
# 100 Binary      gcc_reproj_algn_binary                        AAFC_CI_~  356050       0           0     
# 101 Binary      gcc_reproj_algn_binary                        AAFC_CI_~     538       0           0     
# 102 Binary      gcc_reproj_algn_binary                        AAFC_CI_~   18591       0           0     
# 103 Binary      gcc_reproj_algn_binary                        AAFC_CI_~  303323       0           0     
# 104 Binary      gcc_reproj_algn_binary                        AAFC_Fie~    2139       0           0     
# 105 Binary      gcc_reproj_algn_binary                        AAFC_LUT~   71465       0           0     
# 106 Binary      gcc_reproj_algn_binary                        AAFC_PFR~    5559       0           0     
# 107 Binary      gcc_reproj_algn_binary                        ACI_fiel~    4154     297           7.15  
# 108 Binary      gcc_reproj_algn_binary                        CFGA_NGI     4317       0           0     
# 109 Binary      gcc_reproj_algn_binary                        CFGA_Unk~    2269       0           0     
# 110 Binary      gcc_reproj_algn_binary                        CFGA_Woo~     222       0           0     
# 111 Binary      gcc_reproj_algn_binary                        ORTHO_20~     439       0           0     
# 112 Binary      gcc_reproj_algn_binary                        ORTHO_20~     905       0           0     
# 113 Binary      gcc_reproj_algn_binary                        OpenWate~    9264       0           0     
# 114 Binary      gcc_reproj_algn_binary                        SK_PLI_N~    2075       0           0     
# 115 Binary      glc_reproj_algn_binary_noshrub_masked         AAFC_ACI~    7720    7720         100     
# 116 Binary      glc_reproj_algn_binary_noshrub_masked         AAFC_ACI~    6095    6056          99.4   
# 117 Binary      glc_reproj_algn_binary_noshrub_masked         AAFC_ACI~    2127    2127         100     
# 118 Binary      glc_reproj_algn_binary_noshrub_masked         AAFC_BAR~    2125    2125         100     
# 119 Binary      glc_reproj_algn_binary_noshrub_masked         AAFC_CI_~  356050  356035         100.0   
# 120 Binary      glc_reproj_algn_binary_noshrub_masked         AAFC_CI_~     538     538         100     
# 121 Binary      glc_reproj_algn_binary_noshrub_masked         AAFC_CI_~   18591   18591         100     
# 122 Binary      glc_reproj_algn_binary_noshrub_masked         AAFC_CI_~  303323  303319         100.0   
# 123 Binary      glc_reproj_algn_binary_noshrub_masked         AAFC_Fie~    2139    2139         100     
# 124 Binary      glc_reproj_algn_binary_noshrub_masked         AAFC_LUT~   71465   71464         100.0   
# 125 Binary      glc_reproj_algn_binary_noshrub_masked         AAFC_PFR~    5559    5559         100     
# 126 Binary      glc_reproj_algn_binary_noshrub_masked         ACI_fiel~    4154    4122          99.2   
# 127 Binary      glc_reproj_algn_binary_noshrub_masked         CFGA_NGI     4317    4317         100     
# 128 Binary      glc_reproj_algn_binary_noshrub_masked         CFGA_Unk~    2269    2269         100     
# 129 Binary      glc_reproj_algn_binary_noshrub_masked         CFGA_Woo~     222     222         100     
# 130 Binary      glc_reproj_algn_binary_noshrub_masked         ORTHO_20~     439     439         100     
# 131 Binary      glc_reproj_algn_binary_noshrub_masked         ORTHO_20~     905     905         100     
# 132 Binary      glc_reproj_algn_binary_noshrub_masked         OpenWate~    9264    9264         100     
# 133 Binary      glc_reproj_algn_binary_noshrub_masked         SK_PLI_N~    2075    2075         100     
# 134 Binary      hfi_reproj_algn_binary_gte2015                AAFC_ACI~    7720      19           0.246 
# 135 Binary      hfi_reproj_algn_binary_gte2015                AAFC_ACI~    6095       0           0     
# 136 Binary      hfi_reproj_algn_binary_gte2015                AAFC_ACI~    2127       0           0     
# 137 Binary      hfi_reproj_algn_binary_gte2015                AAFC_BAR~    2125       0           0     
# 138 Binary      hfi_reproj_algn_binary_gte2015                AAFC_CI_~  356050     118           0.0331
# 139 Binary      hfi_reproj_algn_binary_gte2015                AAFC_CI_~     538       0           0     
# 140 Binary      hfi_reproj_algn_binary_gte2015                AAFC_CI_~   18591      32           0.172 
# 141 Binary      hfi_reproj_algn_binary_gte2015                AAFC_CI_~  303323     707           0.233 
# 142 Binary      hfi_reproj_algn_binary_gte2015                AAFC_Fie~    2139       8           0.374 
# 143 Binary      hfi_reproj_algn_binary_gte2015                AAFC_LUT~   71465     247           0.346 
# 144 Binary      hfi_reproj_algn_binary_gte2015                AAFC_PFR~    5559       0           0     
# 145 Binary      hfi_reproj_algn_binary_gte2015                ACI_fiel~    4154       0           0     
# 146 Binary      hfi_reproj_algn_binary_gte2015                CFGA_NGI     4317       8           0.185 
# 147 Binary      hfi_reproj_algn_binary_gte2015                CFGA_Unk~    2269       0           0     
# 148 Binary      hfi_reproj_algn_binary_gte2015                CFGA_Woo~     222       0           0     
# 149 Binary      hfi_reproj_algn_binary_gte2015                ORTHO_20~     439       1           0.228 
# 150 Binary      hfi_reproj_algn_binary_gte2015                ORTHO_20~     905       0           0     
# 151 Binary      hfi_reproj_algn_binary_gte2015                OpenWate~    9264       0           0     
# 152 Binary      hfi_reproj_algn_binary_gte2015                SK_PLI_N~    2075       0           0     
# 153 Binary      luts30_reproj_algn_binary_masked_croplandast~ AAFC_ACI~    7720    7719         100.0   
# 154 Binary      luts30_reproj_algn_binary_masked_croplandast~ AAFC_ACI~    6095    6068          99.6   
# 155 Binary      luts30_reproj_algn_binary_masked_croplandast~ AAFC_ACI~    2127    2127         100     
# 156 Binary      luts30_reproj_algn_binary_masked_croplandast~ AAFC_BAR~    2125    2125         100     
# 157 Binary      luts30_reproj_algn_binary_masked_croplandast~ AAFC_CI_~  356050  356048         100.0   
# 158 Binary      luts30_reproj_algn_binary_masked_croplandast~ AAFC_CI_~     538     538         100     
# 159 Binary      luts30_reproj_algn_binary_masked_croplandast~ AAFC_CI_~   18591   18591         100     
# 160 Binary      luts30_reproj_algn_binary_masked_croplandast~ AAFC_CI_~  303323  303323         100     
# 161 Binary      luts30_reproj_algn_binary_masked_croplandast~ AAFC_Fie~    2139    2139         100     
# 162 Binary      luts30_reproj_algn_binary_masked_croplandast~ AAFC_LUT~   71465   71463         100.0   
# 163 Binary      luts30_reproj_algn_binary_masked_croplandast~ AAFC_PFR~    5559    5559         100     
# 164 Binary      luts30_reproj_algn_binary_masked_croplandast~ ACI_fiel~    4154    4122          99.2   
# 165 Binary      luts30_reproj_algn_binary_masked_croplandast~ CFGA_NGI     4317    4317         100     
# 166 Binary      luts30_reproj_algn_binary_masked_croplandast~ CFGA_Unk~    2269    2268         100.0   
# 167 Binary      luts30_reproj_algn_binary_masked_croplandast~ CFGA_Woo~     222     222         100     
# 168 Binary      luts30_reproj_algn_binary_masked_croplandast~ ORTHO_20~     439     439         100     
# 169 Binary      luts30_reproj_algn_binary_masked_croplandast~ ORTHO_20~     905     905         100     
# 170 Binary      luts30_reproj_algn_binary_masked_croplandast~ OpenWate~    9264    9264         100     
# 171 Binary      luts30_reproj_algn_binary_masked_croplandast~ SK_PLI_N~    2075    2075         100     
# 172 Binary      nalcms_reproj_algn_binary_noshrub_masked      AAFC_ACI~    7720    7719         100.0   
# 173 Binary      nalcms_reproj_algn_binary_noshrub_masked      AAFC_ACI~    6095    6068          99.6   
# 174 Binary      nalcms_reproj_algn_binary_noshrub_masked      AAFC_ACI~    2127    2127         100     
# 175 Binary      nalcms_reproj_algn_binary_noshrub_masked      AAFC_BAR~    2125    2125         100     
# 176 Binary      nalcms_reproj_algn_binary_noshrub_masked      AAFC_CI_~  356050  356049         100.0   
# 177 Binary      nalcms_reproj_algn_binary_noshrub_masked      AAFC_CI_~     538     538         100     
# 178 Binary      nalcms_reproj_algn_binary_noshrub_masked      AAFC_CI_~   18591   18591         100     
# 179 Binary      nalcms_reproj_algn_binary_noshrub_masked      AAFC_CI_~  303323  303323         100     
# 180 Binary      nalcms_reproj_algn_binary_noshrub_masked      AAFC_Fie~    2139    2139         100     
# 181 Binary      nalcms_reproj_algn_binary_noshrub_masked      AAFC_LUT~   71465   71464         100.0   
# 182 Binary      nalcms_reproj_algn_binary_noshrub_masked      AAFC_PFR~    5559    5559         100     
# 183 Binary      nalcms_reproj_algn_binary_noshrub_masked      ACI_fiel~    4154    4122          99.2   
# 184 Binary      nalcms_reproj_algn_binary_noshrub_masked      CFGA_NGI     4317    4317         100     
# 185 Binary      nalcms_reproj_algn_binary_noshrub_masked      CFGA_Unk~    2269    2268         100.0   
# 186 Binary      nalcms_reproj_algn_binary_noshrub_masked      CFGA_Woo~     222     222         100     
# 187 Binary      nalcms_reproj_algn_binary_noshrub_masked      ORTHO_20~     439     439         100     
# 188 Binary      nalcms_reproj_algn_binary_noshrub_masked      ORTHO_20~     905     905         100     
# 189 Binary      nalcms_reproj_algn_binary_noshrub_masked      OpenWate~    9264    9264         100     
# 190 Binary      nalcms_reproj_algn_binary_noshrub_masked      SK_PLI_N~    2075    2075         100     
# 191 Binary      pudl_reclass_reproj_algn_binary_noshrub       AAFC_ACI~    7720    7281          94.3   
# 192 Binary      pudl_reclass_reproj_algn_binary_noshrub       AAFC_ACI~    6095       0           0     
# 193 Binary      pudl_reclass_reproj_algn_binary_noshrub       AAFC_ACI~    2127     588          27.6   
# 194 Binary      pudl_reclass_reproj_algn_binary_noshrub       AAFC_BAR~    2125    1633          76.8   
# 195 Binary      pudl_reclass_reproj_algn_binary_noshrub       AAFC_CI_~  356050  348494          97.9   
# 196 Binary      pudl_reclass_reproj_algn_binary_noshrub       AAFC_CI_~     538     538         100     
# 197 Binary      pudl_reclass_reproj_algn_binary_noshrub       AAFC_CI_~   18591   18328          98.6   
# 198 Binary      pudl_reclass_reproj_algn_binary_noshrub       AAFC_CI_~  303323  293489          96.8   
# 199 Binary      pudl_reclass_reproj_algn_binary_noshrub       AAFC_Fie~    2139    2085          97.5   
# 200 Binary      pudl_reclass_reproj_algn_binary_noshrub       AAFC_LUT~   71465   28057          39.3   
# 201 Binary      pudl_reclass_reproj_algn_binary_noshrub       AAFC_PFR~    5559    5559         100     
# 202 Binary      pudl_reclass_reproj_algn_binary_noshrub       ACI_fiel~    4154       0           0     
# 203 Binary      pudl_reclass_reproj_algn_binary_noshrub       CFGA_NGI     4317    4200          97.3   
# 204 Binary      pudl_reclass_reproj_algn_binary_noshrub       CFGA_Unk~    2269    2252          99.3   
# 205 Binary      pudl_reclass_reproj_algn_binary_noshrub       CFGA_Woo~     222     196          88.3   
# 206 Binary      pudl_reclass_reproj_algn_binary_noshrub       ORTHO_20~     439     439         100     
# 207 Binary      pudl_reclass_reproj_algn_binary_noshrub       ORTHO_20~     905     905         100     
# 208 Binary      pudl_reclass_reproj_algn_binary_noshrub       OpenWate~    9264    4327          46.7   
# 209 Binary      pudl_reclass_reproj_algn_binary_noshrub       SK_PLI_N~    2075    2069          99.7   
# 210 Binary      sk_pli_merged_reproj_algn_binary_noshrub      AAFC_ACI~    7720    2591          33.6   
# 211 Binary      sk_pli_merged_reproj_algn_binary_noshrub      AAFC_ACI~    6095       0           0     
# 212 Binary      sk_pli_merged_reproj_algn_binary_noshrub      AAFC_ACI~    2127       0           0     
# 213 Binary      sk_pli_merged_reproj_algn_binary_noshrub      AAFC_BAR~    2125     694          32.7   
# 214 Binary      sk_pli_merged_reproj_algn_binary_noshrub      AAFC_CI_~  356050  190494          53.5   
# 215 Binary      sk_pli_merged_reproj_algn_binary_noshrub      AAFC_CI_~     538       0           0     
# 216 Binary      sk_pli_merged_reproj_algn_binary_noshrub      AAFC_CI_~   18591    9883          53.2   
# 217 Binary      sk_pli_merged_reproj_algn_binary_noshrub      AAFC_CI_~  303323  132211          43.6   
# 218 Binary      sk_pli_merged_reproj_algn_binary_noshrub      AAFC_Fie~    2139     240          11.2   
# 219 Binary      sk_pli_merged_reproj_algn_binary_noshrub      AAFC_LUT~   71465    2196           3.07  
# 220 Binary      sk_pli_merged_reproj_algn_binary_noshrub      AAFC_PFR~    5559    5380          96.8   
# 221 Binary      sk_pli_merged_reproj_algn_binary_noshrub      ACI_fiel~    4154       0           0     
# 222 Binary      sk_pli_merged_reproj_algn_binary_noshrub      CFGA_NGI     4317       9           0.208 
# 223 Binary      sk_pli_merged_reproj_algn_binary_noshrub      CFGA_Unk~    2269    1512          66.6   
# 224 Binary      sk_pli_merged_reproj_algn_binary_noshrub      CFGA_Woo~     222      31          14.0   
# 225 Binary      sk_pli_merged_reproj_algn_binary_noshrub      ORTHO_20~     439       6           1.37  
# 226 Binary      sk_pli_merged_reproj_algn_binary_noshrub      ORTHO_20~     905     749          82.8   
# 227 Binary      sk_pli_merged_reproj_algn_binary_noshrub      OpenWate~    9264    1224          13.2   
# 228 Binary      sk_pli_merged_reproj_algn_binary_noshrub      SK_PLI_N~    2075    1988          95.8   
# 229 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ AAFC_ACI~    7720    7715          99.9   
# 230 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ AAFC_ACI~    6095    6094         100.0   
# 231 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ AAFC_ACI~    2127    2127         100     
# 232 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ AAFC_BAR~    2125    2122          99.9   
# 233 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ AAFC_CI_~  356050  356047         100.0   
# 234 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ AAFC_CI_~     538     538         100     
# 235 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ AAFC_CI_~   18591   18591         100     
# 236 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ AAFC_CI_~  303323  303322         100.0   
# 237 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ AAFC_Fie~    2139    2139         100     
# 238 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ AAFC_LUT~   71465   71214          99.6   
# 239 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ AAFC_PFR~    5559    5559         100     
# 240 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ ACI_fiel~    4154    4133          99.5   
# 241 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ CFGA_NGI     4317    4317         100     
# 242 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ CFGA_Unk~    2269    2268         100.0   
# 243 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ CFGA_Woo~     222     222         100     
# 244 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ ORTHO_20~     439     439         100     
# 245 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ ORTHO_20~     905     905         100     
# 246 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ OpenWate~    9264    9137          98.6   
# 247 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nos~ SK_PLI_N~    2075    2075         100     
# 248 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ AAFC_ACI~    7720    7719         100.0   
# 249 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ AAFC_ACI~    6095    6093         100.0   
# 250 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ AAFC_ACI~    2127    2127         100     
# 251 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ AAFC_BAR~    2125    2125         100     
# 252 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ AAFC_CI_~  356050  356047         100.0   
# 253 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ AAFC_CI_~     538     538         100     
# 254 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ AAFC_CI_~   18591   18591         100     
# 255 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ AAFC_CI_~  303323  303323         100     
# 256 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ AAFC_Fie~    2139    2139         100     
# 257 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ AAFC_LUT~   71465   71464         100.0   
# 258 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ AAFC_PFR~    5559    5559         100     
# 259 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ ACI_fiel~    4154    4133          99.5   
# 260 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ CFGA_NGI     4317    4317         100     
# 261 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ CFGA_Unk~    2269    2268         100.0   
# 262 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ CFGA_Woo~     222     222         100     
# 263 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ ORTHO_20~     439     439         100     
# 264 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ ORTHO_20~     905     905         100     
# 265 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ OpenWate~    9264    9219          99.5   
# 266 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nos~ SK_PLI_N~    2075    2075         100     
# 267 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      AAFC_ACI~    7720    6803          88.1   
# 268 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      AAFC_ACI~    6095       0           0     
# 269 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      AAFC_ACI~    2127       0           0     
# 270 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      AAFC_BAR~    2125    1541          72.5   
# 271 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      AAFC_CI_~  356050  314749          88.4   
# 272 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      AAFC_CI_~     538     538         100     
# 273 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      AAFC_CI_~   18591   18104          97.4   
# 274 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      AAFC_CI_~  303323  255011          84.1   
# 275 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      AAFC_Fie~    2139    2088          97.6   
# 276 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      AAFC_LUT~   71465   12428          17.4   
# 277 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      AAFC_PFR~    5559    5559         100     
# 278 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      ACI_fiel~    4154       0           0     
# 279 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      CFGA_NGI     4317    4108          95.2   
# 280 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      CFGA_Unk~    2269    1664          73.3   
# 281 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      CFGA_Woo~     222     143          64.4   
# 282 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      ORTHO_20~     439     439         100     
# 283 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      ORTHO_20~     905     905         100     
# 284 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      OpenWate~    9264    3138          33.9   
# 285 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good      SK_PLI_N~    2075    1988          95.8   
# 286 Triclass    cgr_reproj_algn_natvtam_masked                AAFC_ACI~    7720    6825          88.4   
# 287 Triclass    cgr_reproj_algn_natvtam_masked                AAFC_ACI~    6095       0           0     
# 288 Triclass    cgr_reproj_algn_natvtam_masked                AAFC_ACI~    2127       0           0     
# 289 Triclass    cgr_reproj_algn_natvtam_masked                AAFC_BAR~    2125    1538          72.4   
# 290 Triclass    cgr_reproj_algn_natvtam_masked                AAFC_CI_~  356050  313458          88.0   
# 291 Triclass    cgr_reproj_algn_natvtam_masked                AAFC_CI_~     538     538         100     
# 292 Triclass    cgr_reproj_algn_natvtam_masked                AAFC_CI_~   18591   18040          97.0   
# 293 Triclass    cgr_reproj_algn_natvtam_masked                AAFC_CI_~  303323  253029          83.4   
# 294 Triclass    cgr_reproj_algn_natvtam_masked                AAFC_Fie~    2139    2085          97.5   
# 295 Triclass    cgr_reproj_algn_natvtam_masked                AAFC_LUT~   71465   11000          15.4   
# 296 Triclass    cgr_reproj_algn_natvtam_masked                AAFC_PFR~    5559    5559         100     
# 297 Triclass    cgr_reproj_algn_natvtam_masked                ACI_fiel~    4154       0           0     
# 298 Triclass    cgr_reproj_algn_natvtam_masked                CFGA_NGI     4317    4099          95.0   
# 299 Triclass    cgr_reproj_algn_natvtam_masked                CFGA_Unk~    2269    1668          73.5   
# 300 Triclass    cgr_reproj_algn_natvtam_masked                CFGA_Woo~     222     191          86.0   
# 301 Triclass    cgr_reproj_algn_natvtam_masked                ORTHO_20~     439     439         100     
# 302 Triclass    cgr_reproj_algn_natvtam_masked                ORTHO_20~     905     905         100     
# 303 Triclass    cgr_reproj_algn_natvtam_masked                OpenWate~    9264    3050          32.9   
# 304 Triclass    cgr_reproj_algn_natvtam_masked                SK_PLI_N~    2075    1991          96.0   
# 305 Triclass    cnvc_algn_mask_natvtam_Dec2026                AAFC_ACI~    7720    7053          91.4   
# 306 Triclass    cnvc_algn_mask_natvtam_Dec2026                AAFC_ACI~    6095    6052          99.3   
# 307 Triclass    cnvc_algn_mask_natvtam_Dec2026                AAFC_ACI~    2127     577          27.1   
# 308 Triclass    cnvc_algn_mask_natvtam_Dec2026                AAFC_BAR~    2125    1961          92.3   
# 309 Triclass    cnvc_algn_mask_natvtam_Dec2026                AAFC_CI_~  356050  353784          99.4   
# 310 Triclass    cnvc_algn_mask_natvtam_Dec2026                AAFC_CI_~     538     538         100     
# 311 Triclass    cnvc_algn_mask_natvtam_Dec2026                AAFC_CI_~   18591   18260          98.2   
# 312 Triclass    cnvc_algn_mask_natvtam_Dec2026                AAFC_CI_~  303323  291622          96.1   
# 313 Triclass    cnvc_algn_mask_natvtam_Dec2026                AAFC_Fie~    2139    2139         100     
# 314 Triclass    cnvc_algn_mask_natvtam_Dec2026                AAFC_LUT~   71465   18300          25.6   
# 315 Triclass    cnvc_algn_mask_natvtam_Dec2026                AAFC_PFR~    5559    5559         100     
# 316 Triclass    cnvc_algn_mask_natvtam_Dec2026                ACI_fiel~    4154    4082          98.3   
# 317 Triclass    cnvc_algn_mask_natvtam_Dec2026                CFGA_NGI     4317    4191          97.1   
# 318 Triclass    cnvc_algn_mask_natvtam_Dec2026                CFGA_Unk~    2269    2141          94.4   
# 319 Triclass    cnvc_algn_mask_natvtam_Dec2026                CFGA_Woo~     222     203          91.4   
# 320 Triclass    cnvc_algn_mask_natvtam_Dec2026                ORTHO_20~     439     439         100     
# 321 Triclass    cnvc_algn_mask_natvtam_Dec2026                ORTHO_20~     905     905         100     
# 322 Triclass    cnvc_algn_mask_natvtam_Dec2026                OpenWate~    9264    2469          26.7   
# 323 Triclass    cnvc_algn_mask_natvtam_Dec2026                SK_PLI_N~    2075    2016          97.2   
# 324 Triclass    eccc_reclass_reproj_algn_natvtam_masked       AAFC_ACI~    7720    7706          99.8   
# 325 Triclass    eccc_reclass_reproj_algn_natvtam_masked       AAFC_ACI~    6095       0           0     
# 326 Triclass    eccc_reclass_reproj_algn_natvtam_masked       AAFC_ACI~    2127       0           0     
# 327 Triclass    eccc_reclass_reproj_algn_natvtam_masked       AAFC_BAR~    2125    2124         100.0   
# 328 Triclass    eccc_reclass_reproj_algn_natvtam_masked       AAFC_CI_~  356050  356003         100.0   
# 329 Triclass    eccc_reclass_reproj_algn_natvtam_masked       AAFC_CI_~     538     538         100     
# 330 Triclass    eccc_reclass_reproj_algn_natvtam_masked       AAFC_CI_~   18591   18555          99.8   
# 331 Triclass    eccc_reclass_reproj_algn_natvtam_masked       AAFC_CI_~  303323  296100          97.6   
# 332 Triclass    eccc_reclass_reproj_algn_natvtam_masked       AAFC_Fie~    2139    2139         100     
# 333 Triclass    eccc_reclass_reproj_algn_natvtam_masked       AAFC_LUT~   71465   70771          99.0   
# 334 Triclass    eccc_reclass_reproj_algn_natvtam_masked       AAFC_PFR~    5559    5559         100     
# 335 Triclass    eccc_reclass_reproj_algn_natvtam_masked       ACI_fiel~    4154       0           0     
# 336 Triclass    eccc_reclass_reproj_algn_natvtam_masked       CFGA_NGI     4317    4317         100     
# 337 Triclass    eccc_reclass_reproj_algn_natvtam_masked       CFGA_Unk~    2269    2269         100     
# 338 Triclass    eccc_reclass_reproj_algn_natvtam_masked       CFGA_Woo~     222     222         100     
# 339 Triclass    eccc_reclass_reproj_algn_natvtam_masked       ORTHO_20~     439     439         100     
# 340 Triclass    eccc_reclass_reproj_algn_natvtam_masked       ORTHO_20~     905     905         100     
# 341 Triclass    eccc_reclass_reproj_algn_natvtam_masked       OpenWate~    9264    9070          97.9   
# 342 Triclass    eccc_reclass_reproj_algn_natvtam_masked       SK_PLI_N~    2075    2075         100     
# 343 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        AAFC_ACI~    7720    7569          98.0   
# 344 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        AAFC_ACI~    6095    6022          98.8   
# 345 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        AAFC_ACI~    2127    2072          97.4   
# 346 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        AAFC_BAR~    2125    2014          94.8   
# 347 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        AAFC_CI_~  356050  355836          99.9   
# 348 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        AAFC_CI_~     538     529          98.3   
# 349 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        AAFC_CI_~   18591   18397          99.0   
# 350 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        AAFC_CI_~  303323  303003          99.9   
# 351 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        AAFC_Fie~    2139    2139         100     
# 352 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        AAFC_LUT~   71465   34291          48.0   
# 353 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        AAFC_PFR~    5559    5559         100     
# 354 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        ACI_fiel~    4154    4107          98.9   
# 355 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        CFGA_NGI     4317    4191          97.1   
# 356 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        CFGA_Unk~    2269    2258          99.5   
# 357 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        CFGA_Woo~     222     221          99.5   
# 358 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        ORTHO_20~     439     422          96.1   
# 359 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        ORTHO_20~     905     837          92.5   
# 360 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        OpenWate~    9264     882           9.52  
# 361 Triclass    gpw_reproj_algn_natvtam_noshrub_masked        SK_PLI_N~    2075    2073          99.9   
# 362 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ AAFC_ACI~    7720    7719         100.0   
# 363 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ AAFC_ACI~    6095    6068          99.6   
# 364 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ AAFC_ACI~    2127    2127         100     
# 365 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ AAFC_BAR~    2125    2125         100     
# 366 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ AAFC_CI_~  356050  356049         100.0   
# 367 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ AAFC_CI_~     538     538         100     
# 368 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ AAFC_CI_~   18591   18591         100     
# 369 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ AAFC_CI_~  303323  303323         100     
# 370 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ AAFC_Fie~    2139    2139         100     
# 371 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ AAFC_LUT~   71465   71463         100.0   
# 372 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ AAFC_PFR~    5559    5559         100     
# 373 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ ACI_fiel~    4154    4122          99.2   
# 374 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ CFGA_NGI     4317    4317         100     
# 375 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ CFGA_Unk~    2269    2268         100.0   
# 376 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ CFGA_Woo~     222     222         100     
# 377 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ ORTHO_20~     439     439         100     
# 378 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ ORTHO_20~     905     905         100     
# 379 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ OpenWate~    9264    9264         100     
# 380 Triclass    luts10_reproj_algn_natvtam_masked_croplandas~ SK_PLI_N~    2075    2075         100     
# 381 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ AAFC_ACI~    7720    7719         100.0   
# 382 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ AAFC_ACI~    6095    6068          99.6   
# 383 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ AAFC_ACI~    2127    2127         100     
# 384 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ AAFC_BAR~    2125    2125         100     
# 385 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ AAFC_CI_~  356050  356048         100.0   
# 386 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ AAFC_CI_~     538     538         100     
# 387 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ AAFC_CI_~   18591   18591         100     
# 388 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ AAFC_CI_~  303323  303323         100     
# 389 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ AAFC_Fie~    2139    2139         100     
# 390 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ AAFC_LUT~   71465   71463         100.0   
# 391 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ AAFC_PFR~    5559    5559         100     
# 392 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ ACI_fiel~    4154    4122          99.2   
# 393 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ CFGA_NGI     4317    4317         100     
# 394 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ CFGA_Unk~    2269    2268         100.0   
# 395 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ CFGA_Woo~     222     222         100     
# 396 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ ORTHO_20~     439     439         100     
# 397 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ ORTHO_20~     905     905         100     
# 398 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ OpenWate~    9264    9264         100     
# 399 Triclass    luts30_reproj_algn_natvtam_masked_croplandas~ SK_PLI_N~    2075    2075         100     
# 400 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            AAFC_ACI~    7720    1458          18.9   
# 401 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            AAFC_ACI~    6095       0           0     
# 402 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            AAFC_ACI~    2127       0           0     
# 403 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            AAFC_BAR~    2125     248          11.7   
# 404 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            AAFC_CI_~  356050   55185          15.5   
# 405 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            AAFC_CI_~     538       0           0     
# 406 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            AAFC_CI_~   18591       9           0.0484
# 407 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            AAFC_CI_~  303323   56589          18.7   
# 408 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            AAFC_Fie~    2139       6           0.281 
# 409 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            AAFC_LUT~   71465   14089          19.7   
# 410 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            AAFC_PFR~    5559     170           3.06  
# 411 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            ACI_fiel~    4154       0           0     
# 412 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            CFGA_NGI     4317     588          13.6   
# 413 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            CFGA_Unk~    2269      79           3.48  
# 414 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            CFGA_Woo~     222     191          86.0   
# 415 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            ORTHO_20~     439       0           0     
# 416 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            ORTHO_20~     905      28           3.09  
# 417 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            OpenWate~    9264    1883          20.3   
# 418 Triclass    mb_mgi_reproj_algn_natvtam_noshrub            SK_PLI_N~    2075       0           0     
# 419 Triclass    pglc_reproj_algn_natvtam                      AAFC_ACI~    7720    2100          27.2   
# 420 Triclass    pglc_reproj_algn_natvtam                      AAFC_ACI~    6095       0           0     
# 421 Triclass    pglc_reproj_algn_natvtam                      AAFC_ACI~    2127       0           0     
# 422 Triclass    pglc_reproj_algn_natvtam                      AAFC_BAR~    2125     946          44.5   
# 423 Triclass    pglc_reproj_algn_natvtam                      AAFC_CI_~  356050  178367          50.1   
# 424 Triclass    pglc_reproj_algn_natvtam                      AAFC_CI_~     538     488          90.7   
# 425 Triclass    pglc_reproj_algn_natvtam                      AAFC_CI_~   18591   16306          87.7   
# 426 Triclass    pglc_reproj_algn_natvtam                      AAFC_CI_~  303323  134651          44.4   
# 427 Triclass    pglc_reproj_algn_natvtam                      AAFC_Fie~    2139    1858          86.9   
# 428 Triclass    pglc_reproj_algn_natvtam                      AAFC_LUT~   71465    1391           1.95  
# 429 Triclass    pglc_reproj_algn_natvtam                      AAFC_PFR~    5559    5009          90.1   
# 430 Triclass    pglc_reproj_algn_natvtam                      ACI_fiel~    4154       0           0     
# 431 Triclass    pglc_reproj_algn_natvtam                      CFGA_NGI     4317    2671          61.9   
# 432 Triclass    pglc_reproj_algn_natvtam                      CFGA_Unk~    2269    1026          45.2   
# 433 Triclass    pglc_reproj_algn_natvtam                      CFGA_Woo~     222      31          14.0   
# 434 Triclass    pglc_reproj_algn_natvtam                      ORTHO_20~     439     390          88.8   
# 435 Triclass    pglc_reproj_algn_natvtam                      ORTHO_20~     905     873          96.5   
# 436 Triclass    pglc_reproj_algn_natvtam                      OpenWate~    9264     779           8.41  
# 437 Triclass    pglc_reproj_algn_natvtam                      SK_PLI_N~    2075    1688          81.3   
# 438 Triclass    plvi_reproj_algn_natvtam_gte2015              AAFC_ACI~    7720     786          10.2   
# 439 Triclass    plvi_reproj_algn_natvtam_gte2015              AAFC_ACI~    6095       0           0     
# 440 Triclass    plvi_reproj_algn_natvtam_gte2015              AAFC_ACI~    2127       0           0     
# 441 Triclass    plvi_reproj_algn_natvtam_gte2015              AAFC_BAR~    2125      25           1.18  
# 442 Triclass    plvi_reproj_algn_natvtam_gte2015              AAFC_CI_~  356050   11546           3.24  
# 443 Triclass    plvi_reproj_algn_natvtam_gte2015              AAFC_CI_~     538       0           0     
# 444 Triclass    plvi_reproj_algn_natvtam_gte2015              AAFC_CI_~   18591     413           2.22  
# 445 Triclass    plvi_reproj_algn_natvtam_gte2015              AAFC_CI_~  303323   12901           4.25  
# 446 Triclass    plvi_reproj_algn_natvtam_gte2015              AAFC_Fie~    2139      32           1.50  
# 447 Triclass    plvi_reproj_algn_natvtam_gte2015              AAFC_LUT~   71465     973           1.36  
# 448 Triclass    plvi_reproj_algn_natvtam_gte2015              AAFC_PFR~    5559       0           0     
# 449 Triclass    plvi_reproj_algn_natvtam_gte2015              ACI_fiel~    4154       0           0     
# 450 Triclass    plvi_reproj_algn_natvtam_gte2015              CFGA_NGI     4317       0           0     
# 451 Triclass    plvi_reproj_algn_natvtam_gte2015              CFGA_Unk~    2269       0           0     
# 452 Triclass    plvi_reproj_algn_natvtam_gte2015              CFGA_Woo~     222       0           0     
# 453 Triclass    plvi_reproj_algn_natvtam_gte2015              ORTHO_20~     439       0           0     
# 454 Triclass    plvi_reproj_algn_natvtam_gte2015              ORTHO_20~     905       0           0     
# 455 Triclass    plvi_reproj_algn_natvtam_gte2015              OpenWate~    9264     127           1.37  
# 456 Triclass    plvi_reproj_algn_natvtam_gte2015              SK_PLI_N~    2075       0           0     
# 457 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      AAFC_ACI~    7720    7281          94.3   
# 458 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      AAFC_ACI~    6095       0           0     
# 459 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      AAFC_ACI~    2127     588          27.6   
# 460 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      AAFC_BAR~    2125    1633          76.8   
# 461 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      AAFC_CI_~  356050  348494          97.9   
# 462 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      AAFC_CI_~     538     538         100     
# 463 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      AAFC_CI_~   18591   18328          98.6   
# 464 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      AAFC_CI_~  303323  293489          96.8   
# 465 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      AAFC_Fie~    2139    2085          97.5   
# 466 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      AAFC_LUT~   71465   28057          39.3   
# 467 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      AAFC_PFR~    5559    5559         100     
# 468 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      ACI_fiel~    4154       0           0     
# 469 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      CFGA_NGI     4317    4200          97.3   
# 470 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      CFGA_Unk~    2269    2252          99.3   
# 471 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      CFGA_Woo~     222     196          88.3   
# 472 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      ORTHO_20~     439     439         100     
# 473 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      ORTHO_20~     905     905         100     
# 474 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      OpenWate~    9264    4327          46.7   
# 475 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub      SK_PLI_N~    2075    2069          99.7   
# 476 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     AAFC_ACI~    7720    2591          33.6   
# 477 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     AAFC_ACI~    6095       0           0     
# 478 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     AAFC_ACI~    2127       0           0     
# 479 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     AAFC_BAR~    2125     694          32.7   
# 480 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     AAFC_CI_~  356050  190494          53.5   
# 481 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     AAFC_CI_~     538       0           0     
# 482 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     AAFC_CI_~   18591    9883          53.2   
# 483 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     AAFC_CI_~  303323  132211          43.6   
# 484 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     AAFC_Fie~    2139     240          11.2   
# 485 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     AAFC_LUT~   71465    2196           3.07  
# 486 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     AAFC_PFR~    5559    5380          96.8   
# 487 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     ACI_fiel~    4154       0           0     
# 488 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     CFGA_NGI     4317       9           0.208 
# 489 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     CFGA_Unk~    2269    1512          66.6   
# 490 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     CFGA_Woo~     222      31          14.0   
# 491 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     ORTHO_20~     439       6           1.37  
# 492 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     ORTHO_20~     905     749          82.8   
# 493 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     OpenWate~    9264    1224          13.2   
# 494 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub     SK_PLI_N~    2075    1988          95.8  

# Plot overall raster coverage
p5 <- ggplot(raster_coverage,
             aes(x = reorder(raster, percent_coverage),
                 y = percent_coverage, fill = raster_type)) +
  geom_col() +
  coord_flip() +
  labs(x = "Raster", y = "Reference points with valid values (%)",
       fill = "Raster type",
       title = "Raster coverage at reference locations") +
  theme_minimal()

print(p5)

# Plot coverage by reference class
p6 <- ggplot(coverage_by_class,
             aes(x = raster, y = LC_Class_N, fill = percent_coverage)) +
  geom_tile() +
  facet_grid(~raster_type, scales = "free_x", space = "free_x") +
  scale_fill_viridis_c(limits = c(0, 100)) +
  labs(x = "Raster", y = "Reference class",
       fill = "Coverage (%)",
       title = "Raster coverage by reference class") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

print(p6)

# ============================================================
# 3. RASTER CLASSIFICATION DISTRIBUTIONS
# ============================================================

# Frequency of each raster value
raster_class_summary <- raster_long %>%
  filter(!is.na(raster_value)) %>%
  count(raster_type, raster, raster_value, name = "n") %>%
  group_by(raster) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

print(raster_class_summary, n = Inf)

# original (bad)
#   raster_type raster                                           raster_value      n percent
# 1 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshrub             0 696681  87.2  
# 2 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshrub             1 102622  12.8  
# 3 Binary      cfga_ngi_merged_reproj_algn_binary                          0 589621  79.5  
# 4 Binary      cfga_ngi_merged_reproj_algn_binary                          1 151665  20.5  
# 5 Binary      cgr_reproj_algn_binary_masked                               0 535392  85.7  
# 6 Binary      cgr_reproj_algn_binary_masked                               1  89023  14.3  
# 7 Binary      dw_reproj_algn_masked_binary                                0 684049  85.6  
# 8 Binary      dw_reproj_algn_masked_binary                                1 115269  14.4  
# 9 Binary      esri_reproj_algn_masked_binary                              0 675834  84.6  
# 10 Binary      esri_reproj_algn_masked_binary                              1 123484  15.4  
# 11 Binary      gcc_reproj_algn_binary                                      0      1   0.225
# 12 Binary      gcc_reproj_algn_binary                                      1    444  99.8  
# 13 Binary      glc_reproj_algn_binary_noshrub_masked                       0 709285  88.7  
# 14 Binary      glc_reproj_algn_binary_noshrub_masked                       1  90001  11.3  
# 15 Binary      hfi_reproj_algn_binary_gte2015                              1   1140 100    
# 16 Binary      luts30_reproj_algn_binary_masked_croplandastame             0 656797  82.2  
# 17 Binary      luts30_reproj_algn_binary_masked_croplandastame             1 142515  17.8  
# 18 Binary      nalcms_reproj_algn_binary_noshrub_masked                    0 734670  91.9  
# 19 Binary      nalcms_reproj_algn_binary_noshrub_masked                    1  64644   8.09 
# 20 Binary      pudl_reclass_reproj_algn_binary_noshrub                     0 674690  93.6  
# 21 Binary      pudl_reclass_reproj_algn_binary_noshrub                     1  45750   6.35 
# 22 Binary      sk_pli_merged_reproj_algn_binary_noshrub                    0 294150  84.2  
# 23 Binary      sk_pli_merged_reproj_algn_binary_noshrub                    1  55058  15.8  
# 24 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub            0 695709  87.1  
# 25 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub            1  45566   5.70 
# 26 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub            2  57689   7.22 
# 27 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub            0 696681  87.2  
# 28 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub            1  42900   5.37 
# 29 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub            2  59722   7.47 
# 30 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good                    0 477546  75.9  
# 31 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good                    1  88604  14.1  
# 32 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good                    2  63056  10.0  
# 33 Triclass    cgr_reproj_algn_natvtam_masked                              0 535392  85.7  
# 34 Triclass    cgr_reproj_algn_natvtam_masked                              1  11949   1.91 
# 35 Triclass    cgr_reproj_algn_natvtam_masked                              2  77074  12.3  
# 36 Triclass    cnvc_algn_mask_natvtam_Dec2026                              0 546306  75.6  
# 37 Triclass    cnvc_algn_mask_natvtam_Dec2026                              1 121305  16.8  
# 38 Triclass    cnvc_algn_mask_natvtam_Dec2026                              2  54680   7.57 
# 39 Triclass    eccc_reclass_reproj_algn_natvtam_masked                     0 679972  87.3  
# 40 Triclass    eccc_reclass_reproj_algn_natvtam_masked                     1  60451   7.76 
# 41 Triclass    eccc_reclass_reproj_algn_natvtam_masked                     2  38369   4.93 
# 42 Triclass    gpw_reproj_algn_natvtam_noshrub_masked                      0 621130  82.6  
# 43 Triclass    gpw_reproj_algn_natvtam_noshrub_masked                      1  44280   5.88 
# 44 Triclass    gpw_reproj_algn_natvtam_noshrub_masked                      2  87012  11.6  
# 45 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame            0 660456  82.6  
# 46 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame            1  92238  11.5  
# 47 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame            2  46619   5.83 
# 48 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame            0 656797  82.2  
# 49 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame            1  93678  11.7  
# 50 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame            2  48837   6.11 
# 51 Triclass    mb_mgi_reproj_algn_natvtam_noshrub                          0 119526  91.6  
# 52 Triclass    mb_mgi_reproj_algn_natvtam_noshrub                          1   6605   5.06 
# 53 Triclass    mb_mgi_reproj_algn_natvtam_noshrub                          2   4392   3.36 
# 54 Triclass    pglc_reproj_algn_natvtam                                    0 283638  81.4  
# 55 Triclass    pglc_reproj_algn_natvtam                                    1  35658  10.2  
# 56 Triclass    pglc_reproj_algn_natvtam                                    2  29278   8.40 
# 57 Triclass    plvi_reproj_algn_natvtam_gte2015                            0  23502  87.7  
# 58 Triclass    plvi_reproj_algn_natvtam_gte2015                            1   2785  10.4  
# 59 Triclass    plvi_reproj_algn_natvtam_gte2015                            2    516   1.93 
# 60 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub                    0 674690  93.6  
# 61 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub                    1   9913   1.38 
# 62 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub                    2  35837   4.97 
# 63 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub                   0 294150  84.2  
# 64 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub                   1  22424   6.42 
# 65 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub                   2  32634   9.35 

# Number of distinct classes in each raster
raster_unique_values <- raster_long %>%
  group_by(raster_type, raster) %>%
  summarise(n_unique = n_distinct(raster_value, na.rm = TRUE),
            values = paste(sort(unique(na.omit(raster_value))),
                           collapse = ", "),
            .groups = "drop")

print(raster_unique_values, n = Inf)

#   raster_type raster                                           n_unique values 
# 1 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshrub         2 0, 1   
# 2 Binary      cfga_ngi_merged_reproj_algn_binary                      2 0, 1   
# 3 Binary      cgr_reproj_algn_binary_masked                           2 0, 1   
# 4 Binary      dw_reproj_algn_masked_binary                            2 0, 1   
# 5 Binary      esri_reproj_algn_masked_binary                          2 0, 1   
# 6 Binary      gcc_reproj_algn_binary                                  2 0, 1   
# 7 Binary      glc_reproj_algn_binary_noshrub_masked                   2 0, 1   
# 8 Binary      hfi_reproj_algn_binary_gte2015                          1 1      
# 9 Binary      luts30_reproj_algn_binary_masked_croplandastame         2 0, 1   
# 10 Binary      nalcms_reproj_algn_binary_noshrub_masked                2 0, 1   
# 11 Binary      pudl_reclass_reproj_algn_binary_noshrub                 2 0, 1   
# 12 Binary      sk_pli_merged_reproj_algn_binary_noshrub                2 0, 1   
# 13 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub        3 0, 1, 2
# 14 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub        3 0, 1, 2
# 15 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good                3 0, 1, 2
# 16 Triclass    cgr_reproj_algn_natvtam_masked                          3 0, 1, 2
# 17 Triclass    cnvc_algn_mask_natvtam_Dec2026                          3 0, 1, 2
# 18 Triclass    eccc_reclass_reproj_algn_natvtam_masked                 3 0, 1, 2
# 19 Triclass    gpw_reproj_algn_natvtam_noshrub_masked                  3 0, 1, 2
# 20 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame        3 0, 1, 2
# 21 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame        3 0, 1, 2
# 22 Triclass    mb_mgi_reproj_algn_natvtam_noshrub                      3 0, 1, 2
# 23 Triclass    pglc_reproj_algn_natvtam                                3 0, 1, 2
# 24 Triclass    plvi_reproj_algn_natvtam_gte2015                        3 0, 1, 2
# 25 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub                3 0, 1, 2
# 26 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub               3 0, 1, 2

# Plot raster class distributions
p7 <- ggplot(raster_class_summary,
             aes(x = factor(raster_value), y = percent,
                 fill = factor(raster_value))) +
  geom_col() +
  facet_wrap(~raster, scales = "free_x") +
  labs(x = "Raster class code", y = "Percentage of valid points",
       fill = "Raster value",
       title = "Distribution of raster classifications") +
  theme_minimal()

print(p7)

# ============================================================
# 4. REFERENCE-RASTER RELATIONSHIPS
# ============================================================

# Cross-tabulation of reference class and raster class
class_raster_summary <- raster_long %>%
  filter(!is.na(raster_value), !is.na(LC_Class_N)) %>%
  count(raster_type, raster, LC_Class_N, raster_value, name = "n") %>%
  group_by(raster, LC_Class_N) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

print(class_raster_summary, n = Inf)

#   raster_type raster                                           LC_Class_N raster_value      n percent
# 1 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshrub  NATIVE                0   4673  10.5  
# 2 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshrub  NATIVE                1  39926  89.5  
# 3 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshrub  OTHER                 0 680970  98.2  
# 4 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshrub  OTHER                 1  12274   1.77 
# 5 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshrub  TAME                  0  11038  18.0  
# 6 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshrub  TAME                  1  50422  82.0  
# 7 Binary      cfga_ngi_merged_reproj_algn_binary               NATIVE                0   4187   9.51 
# 8 Binary      cfga_ngi_merged_reproj_algn_binary               NATIVE                1  39845  90.5  
# 9 Binary      cfga_ngi_merged_reproj_algn_binary               OTHER                 0 572124  89.0  
# 10 Binary      cfga_ngi_merged_reproj_algn_binary               OTHER                 1  70876  11.0  
# 11 Binary      cfga_ngi_merged_reproj_algn_binary               TAME                  0  13310  24.5  
# 12 Binary      cfga_ngi_merged_reproj_algn_binary               TAME                  1  40944  75.5  
# 13 Binary      cgr_reproj_algn_binary_masked                    NATIVE                0   7530  17.6  
# 14 Binary      cgr_reproj_algn_binary_masked                    NATIVE                1  35207  82.4  
# 15 Binary      cgr_reproj_algn_binary_masked                    OTHER                 0 510467  95.1  
# 16 Binary      cgr_reproj_algn_binary_masked                    OTHER                 1  26250   4.89 
# 17 Binary      cgr_reproj_algn_binary_masked                    TAME                  0  17395  38.7  
# 18 Binary      cgr_reproj_algn_binary_masked                    TAME                  1  27566  61.3  
# 19 Binary      dw_reproj_algn_masked_binary                     NATIVE                0  23004  51.6  
# 20 Binary      dw_reproj_algn_masked_binary                     NATIVE                1  21596  48.4  
# 21 Binary      dw_reproj_algn_masked_binary                     OTHER                 0 640468  92.4  
# 22 Binary      dw_reproj_algn_masked_binary                     OTHER                 1  52800   7.62 
# 23 Binary      dw_reproj_algn_masked_binary                     TAME                  0  20577  33.5  
# 24 Binary      dw_reproj_algn_masked_binary                     TAME                  1  40873  66.5  
# 25 Binary      esri_reproj_algn_masked_binary                   NATIVE                0   3639   8.16 
# 26 Binary      esri_reproj_algn_masked_binary                   NATIVE                1  40961  91.8  
# 27 Binary      esri_reproj_algn_masked_binary                   OTHER                 0 645463  93.1  
# 28 Binary      esri_reproj_algn_masked_binary                   OTHER                 1  47805   6.90 
# 29 Binary      esri_reproj_algn_masked_binary                   TAME                  0  26732  43.5  
# 30 Binary      esri_reproj_algn_masked_binary                   TAME                  1  34718  56.5  
# 31 Binary      gcc_reproj_algn_binary                           NATIVE                0      1   0.392
# 32 Binary      gcc_reproj_algn_binary                           NATIVE                1    254  99.6  
# 33 Binary      gcc_reproj_algn_binary                           OTHER                 1     25 100    
# 34 Binary      gcc_reproj_algn_binary                           TAME                  1    165 100    
# 35 Binary      glc_reproj_algn_binary_noshrub_masked            NATIVE                0   6112  13.7  
# 36 Binary      glc_reproj_algn_binary_noshrub_masked            NATIVE                1  38488  86.3  
# 37 Binary      glc_reproj_algn_binary_noshrub_masked            OTHER                 0 676051  97.5  
# 38 Binary      glc_reproj_algn_binary_noshrub_masked            OTHER                 1  17186   2.48 
# 39 Binary      glc_reproj_algn_binary_noshrub_masked            TAME                  0  27122  44.1  
# 40 Binary      glc_reproj_algn_binary_noshrub_masked            TAME                  1  34327  55.9  
# 41 Binary      hfi_reproj_algn_binary_gte2015                   NATIVE                1     53 100    
# 42 Binary      hfi_reproj_algn_binary_gte2015                   OTHER                 1    872 100    
# 43 Binary      hfi_reproj_algn_binary_gte2015                   TAME                  1    215 100    
# 44 Binary      luts30_reproj_algn_binary_masked_croplandastame  NATIVE                0   3932   8.82 
# 45 Binary      luts30_reproj_algn_binary_masked_croplandastame  NATIVE                1  40667  91.2  
# 46 Binary      luts30_reproj_algn_binary_masked_croplandastame  OTHER                 0 640455  92.4  
# 47 Binary      luts30_reproj_algn_binary_masked_croplandastame  OTHER                 1  52809   7.62 
# 48 Binary      luts30_reproj_algn_binary_masked_croplandastame  TAME                  0  12410  20.2  
# 49 Binary      luts30_reproj_algn_binary_masked_croplandastame  TAME                  1  49039  79.8  
# 50 Binary      nalcms_reproj_algn_binary_noshrub_masked         NATIVE                0   7895  17.7  
# 51 Binary      nalcms_reproj_algn_binary_noshrub_masked         NATIVE                1  36704  82.3  
# 52 Binary      nalcms_reproj_algn_binary_noshrub_masked         OTHER                 0 683732  98.6  
# 53 Binary      nalcms_reproj_algn_binary_noshrub_masked         OTHER                 1   9534   1.38 
# 54 Binary      nalcms_reproj_algn_binary_noshrub_masked         TAME                  0  43043  70.0  
# 55 Binary      nalcms_reproj_algn_binary_noshrub_masked         TAME                  1  18406  30.0  
# 56 Binary      pudl_reclass_reproj_algn_binary_noshrub          NATIVE                0   9910  22.8  
# 57 Binary      pudl_reclass_reproj_algn_binary_noshrub          NATIVE                1  33519  77.2  
# 58 Binary      pudl_reclass_reproj_algn_binary_noshrub          OTHER                 0 619017  99.4  
# 59 Binary      pudl_reclass_reproj_algn_binary_noshrub          OTHER                 1   4016   0.645
# 60 Binary      pudl_reclass_reproj_algn_binary_noshrub          TAME                  0  45763  84.8  
# 61 Binary      pudl_reclass_reproj_algn_binary_noshrub          TAME                  1   8215  15.2  
# 62 Binary      sk_pli_merged_reproj_algn_binary_noshrub         NATIVE                0   2937  15.3  
# 63 Binary      sk_pli_merged_reproj_algn_binary_noshrub         NATIVE                1  16256  84.7  
# 64 Binary      sk_pli_merged_reproj_algn_binary_noshrub         OTHER                 0 286461  93.7  
# 65 Binary      sk_pli_merged_reproj_algn_binary_noshrub         OTHER                 1  19110   6.25 
# 66 Binary      sk_pli_merged_reproj_algn_binary_noshrub         TAME                  0   4752  19.4  
# 67 Binary      sk_pli_merged_reproj_algn_binary_noshrub         TAME                  1  19692  80.6  
# 68 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub NATIVE                0   6016  13.5  
# 69 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub NATIVE                1   2296   5.15 
# 70 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub NATIVE                2  36287  81.4  
# 71 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub OTHER                 0 677247  97.7  
# 72 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub OTHER                 1   8573   1.24 
# 73 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub OTHER                 2   7085   1.02 
# 74 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub TAME                  0  12446  20.3  
# 75 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub TAME                  1  34697  56.5  
# 76 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub TAME                  2  14317  23.3  
# 77 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub NATIVE                0   4673  10.5  
# 78 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub NATIVE                1   2164   4.85 
# 79 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub NATIVE                2  37762  84.7  
# 80 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub OTHER                 0 680970  98.2  
# 81 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub OTHER                 1   6824   0.984
# 82 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub OTHER                 2   5450   0.786
# 83 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub TAME                  0  11038  18.0  
# 84 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub TAME                  1  33912  55.2  
# 85 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub TAME                  2  16510  26.9  
# 86 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good         NATIVE                0   2914   6.81 
# 87 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good         NATIVE                1   8192  19.2  
# 88 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good         NATIVE                2  31653  74.0  
# 89 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good         OTHER                 0 469268  86.9  
# 90 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good         OTHER                 1  53067   9.82 
# 91 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good         OTHER                 2  17805   3.30 
# 92 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good         TAME                  0   5364  11.6  
# 93 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good         TAME                  1  27345  59.1  
# 94 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good         TAME                  2  13598  29.4  
# 95 Triclass    cgr_reproj_algn_natvtam_masked                   NATIVE                0   7530  17.6  
# 96 Triclass    cgr_reproj_algn_natvtam_masked                   NATIVE                1   4298  10.1  
# 97 Triclass    cgr_reproj_algn_natvtam_masked                   NATIVE                2  30909  72.3  
# 98 Triclass    cgr_reproj_algn_natvtam_masked                   OTHER                 0 510467  95.1  
# 99 Triclass    cgr_reproj_algn_natvtam_masked                   OTHER                 1   3582   0.667
# 100 Triclass    cgr_reproj_algn_natvtam_masked                   OTHER                 2  22668   4.22 
# 101 Triclass    cgr_reproj_algn_natvtam_masked                   TAME                  0  17395  38.7  
# 102 Triclass    cgr_reproj_algn_natvtam_masked                   TAME                  1   4069   9.05 
# 103 Triclass    cgr_reproj_algn_natvtam_masked                   TAME                  2  23497  52.3  
# 104 Triclass    cnvc_algn_mask_natvtam_Dec2026                   NATIVE                0   6538  15.0  
# 105 Triclass    cnvc_algn_mask_natvtam_Dec2026                   NATIVE                1   9232  21.2  
# 106 Triclass    cnvc_algn_mask_natvtam_Dec2026                   NATIVE                2  27850  63.8  
# 107 Triclass    cnvc_algn_mask_natvtam_Dec2026                   OTHER                 0 505728  81.3  
# 108 Triclass    cnvc_algn_mask_natvtam_Dec2026                   OTHER                 1  99991  16.1  
# 109 Triclass    cnvc_algn_mask_natvtam_Dec2026                   OTHER                 2  16240   2.61 
# 110 Triclass    cnvc_algn_mask_natvtam_Dec2026                   TAME                  0  34040  60.0  
# 111 Triclass    cnvc_algn_mask_natvtam_Dec2026                   TAME                  1  12082  21.3  
# 112 Triclass    cnvc_algn_mask_natvtam_Dec2026                   TAME                  2  10590  18.7  
# 113 Triclass    eccc_reclass_reproj_algn_natvtam_masked          NATIVE                0   6073  13.7  
# 114 Triclass    eccc_reclass_reproj_algn_natvtam_masked          NATIVE                1   5571  12.6  
# 115 Triclass    eccc_reclass_reproj_algn_natvtam_masked          NATIVE                2  32641  73.7  
# 116 Triclass    eccc_reclass_reproj_algn_natvtam_masked          OTHER                 0 663590  97.7  
# 117 Triclass    eccc_reclass_reproj_algn_natvtam_masked          OTHER                 1  13356   1.97 
# 118 Triclass    eccc_reclass_reproj_algn_natvtam_masked          OTHER                 2   2056   0.303
# 119 Triclass    eccc_reclass_reproj_algn_natvtam_masked          TAME                  0  10309  18.6  
# 120 Triclass    eccc_reclass_reproj_algn_natvtam_masked          TAME                  1  41524  74.8  
# 121 Triclass    eccc_reclass_reproj_algn_natvtam_masked          TAME                  2   3672   6.62 
# 122 Triclass    gpw_reproj_algn_natvtam_noshrub_masked           NATIVE                0   1661   3.75 
# 123 Triclass    gpw_reproj_algn_natvtam_noshrub_masked           NATIVE                1   3967   8.95 
# 124 Triclass    gpw_reproj_algn_natvtam_noshrub_masked           NATIVE                2  38685  87.3  
# 125 Triclass    gpw_reproj_algn_natvtam_noshrub_masked           OTHER                 0 609443  94.2  
# 126 Triclass    gpw_reproj_algn_natvtam_noshrub_masked           OTHER                 1  17883   2.76 
# 127 Triclass    gpw_reproj_algn_natvtam_noshrub_masked           OTHER                 2  19630   3.03 
# 128 Triclass    gpw_reproj_algn_natvtam_noshrub_masked           TAME                  0  10026  16.4  
# 129 Triclass    gpw_reproj_algn_natvtam_noshrub_masked           TAME                  1  22430  36.7  
# 130 Triclass    gpw_reproj_algn_natvtam_noshrub_masked           TAME                  2  28697  46.9  
# 131 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame NATIVE                0   3740   8.39 
# 132 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame NATIVE                1   4507  10.1  
# 133 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame NATIVE                2  36352  81.5  
# 134 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame OTHER                 0 644424  93.0  
# 135 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame OTHER                 1  46164   6.66 
# 136 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame OTHER                 2   2677   0.386
# 137 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame TAME                  0  12292  20.0  
# 138 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame TAME                  1  41567  67.6  
# 139 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame TAME                  2   7590  12.4  
# 140 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame NATIVE                0   3932   8.82 
# 141 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame NATIVE                1   4172   9.35 
# 142 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame NATIVE                2  36495  81.8  
# 143 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame OTHER                 0 640455  92.4  
# 144 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame OTHER                 1  49063   7.08 
# 145 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame OTHER                 2   3746   0.540
# 146 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame TAME                  0  12410  20.2  
# 147 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame TAME                  1  40443  65.8  
# 148 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame TAME                  2   8596  14.0  
# 149 Triclass    mb_mgi_reproj_algn_natvtam_noshrub               NATIVE                0    270  11.1  
# 150 Triclass    mb_mgi_reproj_algn_natvtam_noshrub               NATIVE                1    879  36.1  
# 151 Triclass    mb_mgi_reproj_algn_natvtam_noshrub               NATIVE                2   1283  52.8  
# 152 Triclass    mb_mgi_reproj_algn_natvtam_noshrub               OTHER                 0 117925  95.1  
# 153 Triclass    mb_mgi_reproj_algn_natvtam_noshrub               OTHER                 1   4265   3.44 
# 154 Triclass    mb_mgi_reproj_algn_natvtam_noshrub               OTHER                 2   1863   1.50 
# 155 Triclass    mb_mgi_reproj_algn_natvtam_noshrub               TAME                  0   1331  33.0  
# 156 Triclass    mb_mgi_reproj_algn_natvtam_noshrub               TAME                  1   1461  36.2  
# 157 Triclass    mb_mgi_reproj_algn_natvtam_noshrub               TAME                  2   1246  30.9  
# 158 Triclass    pglc_reproj_algn_natvtam                         NATIVE                0   3882  10.7  
# 159 Triclass    pglc_reproj_algn_natvtam                         NATIVE                1   7801  21.6  
# 160 Triclass    pglc_reproj_algn_natvtam                         NATIVE                2  24464  67.7  
# 161 Triclass    pglc_reproj_algn_natvtam                         OTHER                 0 274800  98.0  
# 162 Triclass    pglc_reproj_algn_natvtam                         OTHER                 1   4383   1.56 
# 163 Triclass    pglc_reproj_algn_natvtam                         OTHER                 2   1155   0.412
# 164 Triclass    pglc_reproj_algn_natvtam                         TAME                  0   4956  15.4  
# 165 Triclass    pglc_reproj_algn_natvtam                         TAME                  1  23474  73.2  
# 166 Triclass    pglc_reproj_algn_natvtam                         TAME                  2   3659  11.4  
# 167 Triclass    plvi_reproj_algn_natvtam_gte2015                 NATIVE                0    374  52.8  
# 168 Triclass    plvi_reproj_algn_natvtam_gte2015                 NATIVE                1    163  23.0  
# 169 Triclass    plvi_reproj_algn_natvtam_gte2015                 NATIVE                2    171  24.2  
# 170 Triclass    plvi_reproj_algn_natvtam_gte2015                 OTHER                 0  22426  92.8  
# 171 Triclass    plvi_reproj_algn_natvtam_gte2015                 OTHER                 1   1491   6.17 
# 172 Triclass    plvi_reproj_algn_natvtam_gte2015                 OTHER                 2    236   0.977
# 173 Triclass    plvi_reproj_algn_natvtam_gte2015                 TAME                  0    702  36.1  
# 174 Triclass    plvi_reproj_algn_natvtam_gte2015                 TAME                  1   1131  58.2  
# 175 Triclass    plvi_reproj_algn_natvtam_gte2015                 TAME                  2    109   5.61 
# 176 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub         NATIVE                0   9910  22.8  
# 177 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub         NATIVE                1   5345  12.3  
# 178 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub         NATIVE                2  28174  64.9  
# 179 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub         OTHER                 0 619017  99.4  
# 180 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub         OTHER                 1   2005   0.322
# 181 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub         OTHER                 2   2011   0.323
# 182 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub         TAME                  0  45763  84.8  
# 183 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub         TAME                  1   2563   4.75 
# 184 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub         TAME                  2   5652  10.5  
# 185 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub        NATIVE                0   2937  15.3  
# 186 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub        NATIVE                1   3010  15.7  
# 187 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub        NATIVE                2  13246  69.0  
# 188 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub        OTHER                 0 286461  93.7  
# 189 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub        OTHER                 1   8487   2.78 
# 190 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub        OTHER                 2  10623   3.48 
# 191 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub        TAME                  0   4752  19.4  
# 192 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub        TAME                  1  10927  44.7  
# 193 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub        TAME                  2   8765  35.9 

# Plot raster classifications within each reference class
p8 <- ggplot(class_raster_summary,
             aes(x = LC_Class_N, y = percent,
                 fill = factor(raster_value))) +
  geom_col() +
  facet_wrap(~raster) +
  labs(x = "Reference class", y = "Percentage of valid points",
       fill = "Raster class",
       title = "Raster classifications by reference class") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p8)

# Reference class composition within each raster class
raster_reference_summary <- raster_long %>%
  filter(!is.na(raster_value), !is.na(LC_Class_N)) %>%
  count(raster_type, raster, raster_value, LC_Class_N, name = "n") %>%
  group_by(raster, raster_value) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

# Plot reference composition of raster classes
p9 <- ggplot(raster_reference_summary,
             aes(x = factor(raster_value), y = percent,
                 fill = LC_Class_N)) +
  geom_col() +
  facet_wrap(~raster, scales = "free_x") +
  labs(x = "Raster class", y = "Reference class composition (%)",
       fill = "Reference class",
       title = "Reference composition within raster classes") +
  theme_minimal()

print(p9)

# ============================================================
# 5. SPATIAL COVERAGE BY ANALYTICAL UNIT
# ============================================================

# Summarize points within each analytical unit
au_long <- pts %>%
  select(all_of(ref_cols), all_of(au_cols)) %>%
  pivot_longer(all_of(au_cols),
               names_to = "au_type", values_to = "au_id")

# Number of points per analytical unit
au_summary <- au_long %>%
  filter(!is.na(au_id)) %>%
  count(au_type, au_id, name = "n_points") %>%
  arrange(au_type, desc(n_points))

print(au_summary, n = Inf)

#   au_type                         au_id n_points
# 1 ccs_aligned_class_sa_rast         700    11824
# 2 ccs_aligned_class_sa_rast         709    10043
# 3 ccs_aligned_class_sa_rast         699    10006
# 4 ccs_aligned_class_sa_rast         393     8421
# 5 ccs_aligned_class_sa_rast         711     8394
# 6 ccs_aligned_class_sa_rast         708     8381
# 7 ccs_aligned_class_sa_rast         722     7338
# 8 ccs_aligned_class_sa_rast         731     7242
# 9 ccs_aligned_class_sa_rast         703     6308
# 10 ccs_aligned_class_sa_rast         701     5963
# 11 ccs_aligned_class_sa_rast         714     5679
# 12 ccs_aligned_class_sa_rast         728     5330
# 13 ccs_aligned_class_sa_rast         615     5216
# 14 ccs_aligned_class_sa_rast         712     5148
# 15 ccs_aligned_class_sa_rast         707     5077
# 16 ccs_aligned_class_sa_rast         327     5045
# 17 ccs_aligned_class_sa_rast         549     4648
# 18 ccs_aligned_class_sa_rast         635     4644
# 19 ccs_aligned_class_sa_rast         723     4356
# 20 ccs_aligned_class_sa_rast         727     4289
# 21 ccs_aligned_class_sa_rast         729     4258
# 22 ccs_aligned_class_sa_rast         460     4165
# 23 ccs_aligned_class_sa_rast         704     4142
# 24 ccs_aligned_class_sa_rast         730     4126
# 25 ccs_aligned_class_sa_rast         547     3920
# 26 ccs_aligned_class_sa_rast         702     3873
# 27 ccs_aligned_class_sa_rast         542     3847
# 28 ccs_aligned_class_sa_rast         747     3841
# 29 ccs_aligned_class_sa_rast         718     3801
# 30 ccs_aligned_class_sa_rast         721     3774
# 31 ccs_aligned_class_sa_rast         705     3766
# 32 ccs_aligned_class_sa_rast         713     3757
# 33 ccs_aligned_class_sa_rast         741     3744
# 34 ccs_aligned_class_sa_rast         724     3722
# 35 ccs_aligned_class_sa_rast         463     3707
# 36 ccs_aligned_class_sa_rast         710     3706
# 37 ccs_aligned_class_sa_rast         550     3675
# 38 ccs_aligned_class_sa_rast         720     3364
# 39 ccs_aligned_class_sa_rast         347     3358
# 40 ccs_aligned_class_sa_rast         695     3316
# 41 ccs_aligned_class_sa_rast         346     3315
# 42 ccs_aligned_class_sa_rast         545     3314
# 43 ccs_aligned_class_sa_rast         716     3289
# 44 ccs_aligned_class_sa_rast         750     3241
# 45 ccs_aligned_class_sa_rast         754     3236
# 46 ccs_aligned_class_sa_rast         650     3177
# 47 ccs_aligned_class_sa_rast         395     3115
# 48 ccs_aligned_class_sa_rast         715     3074
# 49 ccs_aligned_class_sa_rast         344     3070
# 50 ccs_aligned_class_sa_rast         648     3064
# 51 ccs_aligned_class_sa_rast         732     3044
# 52 ccs_aligned_class_sa_rast         743     3003
# 53 ccs_aligned_class_sa_rast         328     2973
# 54 ccs_aligned_class_sa_rast         748     2960
# 55 ccs_aligned_class_sa_rast         733     2890
# 56 ccs_aligned_class_sa_rast         739     2869
# 57 ccs_aligned_class_sa_rast         725     2866
# 58 ccs_aligned_class_sa_rast         719     2842
# 59 ccs_aligned_class_sa_rast         636     2818
# 60 ccs_aligned_class_sa_rast         544     2815
# 61 ccs_aligned_class_sa_rast         742     2815
# 62 ccs_aligned_class_sa_rast         734     2805
# 63 ccs_aligned_class_sa_rast         548     2795
# 64 ccs_aligned_class_sa_rast         316     2781
# 65 ccs_aligned_class_sa_rast         751     2606
# 66 ccs_aligned_class_sa_rast         744     2590
# 67 ccs_aligned_class_sa_rast         462     2551
# 68 ccs_aligned_class_sa_rast         629     2537
# 69 ccs_aligned_class_sa_rast         363     2531
# 70 ccs_aligned_class_sa_rast         468     2513
# 71 ccs_aligned_class_sa_rast         450     2507
# 72 ccs_aligned_class_sa_rast         735     2505
# 73 ccs_aligned_class_sa_rast         332     2501
# 74 ccs_aligned_class_sa_rast         337     2468
# 75 ccs_aligned_class_sa_rast         543     2459
# 76 ccs_aligned_class_sa_rast         376     2426
# 77 ccs_aligned_class_sa_rast         706     2410
# 78 ccs_aligned_class_sa_rast         570     2389
# 79 ccs_aligned_class_sa_rast         540     2380
# 80 ccs_aligned_class_sa_rast         396     2379
# 81 ccs_aligned_class_sa_rast         464     2356
# 82 ccs_aligned_class_sa_rast         608     2344
# 83 ccs_aligned_class_sa_rast         495     2317
# 84 ccs_aligned_class_sa_rast         326     2289
# 85 ccs_aligned_class_sa_rast         438     2273
# 86 ccs_aligned_class_sa_rast         584     2271
# 87 ccs_aligned_class_sa_rast         538     2238
# 88 ccs_aligned_class_sa_rast         493     2231
# 89 ccs_aligned_class_sa_rast         370     2220
# 90 ccs_aligned_class_sa_rast         749     2206
# 91 ccs_aligned_class_sa_rast         746     2179
# 92 ccs_aligned_class_sa_rast         319     2156
# 93 ccs_aligned_class_sa_rast         377     2145
# 94 ccs_aligned_class_sa_rast         726     2133
# 95 ccs_aligned_class_sa_rast         317     2124
# 96 ccs_aligned_class_sa_rast         523     2095
# 97 ccs_aligned_class_sa_rast         651     2072
# 98 ccs_aligned_class_sa_rast         331     2070
# 99 ccs_aligned_class_sa_rast         522     2054
# 100 ccs_aligned_class_sa_rast         683     2052
# 101 ccs_aligned_class_sa_rast         576     2030
# 102 ccs_aligned_class_sa_rast         324     2025
# 103 ccs_aligned_class_sa_rast         494     2025
# 104 ccs_aligned_class_sa_rast         455     2024
# 105 ccs_aligned_class_sa_rast         745     2012
# 106 ccs_aligned_class_sa_rast         343     1998
# 107 ccs_aligned_class_sa_rast         461     1993
# 108 ccs_aligned_class_sa_rast         421     1988
# 109 ccs_aligned_class_sa_rast         539     1972
# 110 ccs_aligned_class_sa_rast         696     1967
# 111 ccs_aligned_class_sa_rast         601     1966
# 112 ccs_aligned_class_sa_rast         318     1959
# 113 ccs_aligned_class_sa_rast         323     1932
# 114 ccs_aligned_class_sa_rast         527     1928
# 115 ccs_aligned_class_sa_rast         579     1926
# 116 ccs_aligned_class_sa_rast         456     1913
# 117 ccs_aligned_class_sa_rast         594     1908
# 118 ccs_aligned_class_sa_rast         451     1907
# 119 ccs_aligned_class_sa_rast         496     1906
# 120 ccs_aligned_class_sa_rast         304     1899
# 121 ccs_aligned_class_sa_rast         572     1898
# 122 ccs_aligned_class_sa_rast         537     1894
# 123 ccs_aligned_class_sa_rast         345     1893
# 124 ccs_aligned_class_sa_rast         620     1888
# 125 ccs_aligned_class_sa_rast         448     1870
# 126 ccs_aligned_class_sa_rast         646     1858
# 127 ccs_aligned_class_sa_rast         643     1850
# 128 ccs_aligned_class_sa_rast         329     1849
# 129 ccs_aligned_class_sa_rast         583     1839
# 130 ccs_aligned_class_sa_rast         505     1836
# 131 ccs_aligned_class_sa_rast         619     1834
# 132 ccs_aligned_class_sa_rast         372     1827
# 133 ccs_aligned_class_sa_rast         390     1802
# 134 ccs_aligned_class_sa_rast         422     1791
# 135 ccs_aligned_class_sa_rast         397     1790
# 136 ccs_aligned_class_sa_rast         607     1789
# 137 ccs_aligned_class_sa_rast         378     1785
# 138 ccs_aligned_class_sa_rast         647     1771
# 139 ccs_aligned_class_sa_rast         639     1763
# 140 ccs_aligned_class_sa_rast         602     1759
# 141 ccs_aligned_class_sa_rast         373     1745
# 142 ccs_aligned_class_sa_rast         338     1703
# 143 ccs_aligned_class_sa_rast         614     1700
# 144 ccs_aligned_class_sa_rast         433     1698
# 145 ccs_aligned_class_sa_rast         342     1683
# 146 ccs_aligned_class_sa_rast         457     1680
# 147 ccs_aligned_class_sa_rast         603     1677
# 148 ccs_aligned_class_sa_rast         322     1670
# 149 ccs_aligned_class_sa_rast         623     1668
# 150 ccs_aligned_class_sa_rast         591     1658
# 151 ccs_aligned_class_sa_rast         586     1653
# 152 ccs_aligned_class_sa_rast         312     1642
# 153 ccs_aligned_class_sa_rast         677     1641
# 154 ccs_aligned_class_sa_rast         682     1640
# 155 ccs_aligned_class_sa_rast         439     1626
# 156 ccs_aligned_class_sa_rast         533     1622
# 157 ccs_aligned_class_sa_rast         588     1613
# 158 ccs_aligned_class_sa_rast         518     1606
# 159 ccs_aligned_class_sa_rast         407     1605
# 160 ccs_aligned_class_sa_rast         621     1605
# 161 ccs_aligned_class_sa_rast         645     1603
# 162 ccs_aligned_class_sa_rast         582     1600
# 163 ccs_aligned_class_sa_rast         440     1599
# 164 ccs_aligned_class_sa_rast         452     1589
# 165 ccs_aligned_class_sa_rast         408     1581
# 166 ccs_aligned_class_sa_rast         515     1572
# 167 ccs_aligned_class_sa_rast         752     1571
# 168 ccs_aligned_class_sa_rast         668     1565
# 169 ccs_aligned_class_sa_rast         541     1561
# 170 ccs_aligned_class_sa_rast         359     1560
# 171 ccs_aligned_class_sa_rast         325     1559
# 172 ccs_aligned_class_sa_rast         599     1551
# 173 ccs_aligned_class_sa_rast         642     1548
# 174 ccs_aligned_class_sa_rast         662     1544
# 175 ccs_aligned_class_sa_rast         557     1539
# 176 ccs_aligned_class_sa_rast         517     1538
# 177 ccs_aligned_class_sa_rast         358     1535
# 178 ccs_aligned_class_sa_rast         587     1534
# 179 ccs_aligned_class_sa_rast         698     1534
# 180 ccs_aligned_class_sa_rast         360     1525
# 181 ccs_aligned_class_sa_rast         644     1525
# 182 ccs_aligned_class_sa_rast         529     1519
# 183 ccs_aligned_class_sa_rast         606     1519
# 184 ccs_aligned_class_sa_rast         445     1513
# 185 ccs_aligned_class_sa_rast         565     1511
# 186 ccs_aligned_class_sa_rast         506     1509
# 187 ccs_aligned_class_sa_rast         693     1493
# 188 ccs_aligned_class_sa_rast         622     1492
# 189 ccs_aligned_class_sa_rast         525     1489
# 190 ccs_aligned_class_sa_rast         446     1488
# 191 ccs_aligned_class_sa_rast         432     1482
# 192 ccs_aligned_class_sa_rast         492     1476
# 193 ccs_aligned_class_sa_rast         577     1470
# 194 ccs_aligned_class_sa_rast         437     1469
# 195 ccs_aligned_class_sa_rast         609     1466
# 196 ccs_aligned_class_sa_rast         680     1460
# 197 ccs_aligned_class_sa_rast         443     1457
# 198 ccs_aligned_class_sa_rast         315     1454
# 199 ccs_aligned_class_sa_rast         447     1447
# 200 ccs_aligned_class_sa_rast         674     1437
# 201 ccs_aligned_class_sa_rast         524     1434
# 202 ccs_aligned_class_sa_rast         431     1430
# 203 ccs_aligned_class_sa_rast         628     1421
# 204 ccs_aligned_class_sa_rast         471     1419
# 205 ccs_aligned_class_sa_rast         581     1415
# 206 ccs_aligned_class_sa_rast         449     1414
# 207 ccs_aligned_class_sa_rast         534     1411
# 208 ccs_aligned_class_sa_rast         652     1411
# 209 ccs_aligned_class_sa_rast         490     1405
# 210 ccs_aligned_class_sa_rast         546     1405
# 211 ccs_aligned_class_sa_rast         616     1404
# 212 ccs_aligned_class_sa_rast         561     1399
# 213 ccs_aligned_class_sa_rast         697     1397
# 214 ccs_aligned_class_sa_rast         532     1394
# 215 ccs_aligned_class_sa_rast         671     1394
# 216 ccs_aligned_class_sa_rast         692     1392
# 217 ccs_aligned_class_sa_rast         685     1390
# 218 ccs_aligned_class_sa_rast         605     1381
# 219 ccs_aligned_class_sa_rast         737     1367
# 220 ccs_aligned_class_sa_rast         552     1365
# 221 ccs_aligned_class_sa_rast         486     1362
# 222 ccs_aligned_class_sa_rast         649     1359
# 223 ccs_aligned_class_sa_rast         429     1358
# 224 ccs_aligned_class_sa_rast         626     1358
# 225 ccs_aligned_class_sa_rast         528     1349
# 226 ccs_aligned_class_sa_rast         472     1348
# 227 ccs_aligned_class_sa_rast         497     1348
# 228 ccs_aligned_class_sa_rast         508     1346
# 229 ccs_aligned_class_sa_rast         563     1344
# 230 ccs_aligned_class_sa_rast         659     1343
# 231 ccs_aligned_class_sa_rast         681     1336
# 232 ccs_aligned_class_sa_rast         405     1324
# 233 ccs_aligned_class_sa_rast         558     1323
# 234 ccs_aligned_class_sa_rast         531     1319
# 235 ccs_aligned_class_sa_rast         656     1316
# 236 ccs_aligned_class_sa_rast         427     1307
# 237 ccs_aligned_class_sa_rast         469     1307
# 238 ccs_aligned_class_sa_rast         634     1307
# 239 ccs_aligned_class_sa_rast         566     1304
# 240 ccs_aligned_class_sa_rast         511     1295
# 241 ccs_aligned_class_sa_rast         435     1293
# 242 ccs_aligned_class_sa_rast         736     1293
# 243 ccs_aligned_class_sa_rast         625     1291
# 244 ccs_aligned_class_sa_rast         653     1285
# 245 ccs_aligned_class_sa_rast         637     1282
# 246 ccs_aligned_class_sa_rast         530     1280
# 247 ccs_aligned_class_sa_rast         624     1279
# 248 ccs_aligned_class_sa_rast         675     1278
# 249 ccs_aligned_class_sa_rast         428     1276
# 250 ccs_aligned_class_sa_rast         389     1275
# 251 ccs_aligned_class_sa_rast         630     1275
# 252 ccs_aligned_class_sa_rast         585     1274
# 253 ccs_aligned_class_sa_rast         514     1268
# 254 ccs_aligned_class_sa_rast         305     1266
# 255 ccs_aligned_class_sa_rast         657     1262
# 256 ccs_aligned_class_sa_rast         352     1260
# 257 ccs_aligned_class_sa_rast         454     1260
# 258 ccs_aligned_class_sa_rast         694     1260
# 259 ccs_aligned_class_sa_rast         580     1255
# 260 ccs_aligned_class_sa_rast         690     1252
# 261 ccs_aligned_class_sa_rast         562     1248
# 262 ccs_aligned_class_sa_rast         589     1248
# 263 ccs_aligned_class_sa_rast         479     1247
# 264 ccs_aligned_class_sa_rast         364     1241
# 265 ccs_aligned_class_sa_rast         491     1239
# 266 ccs_aligned_class_sa_rast         404     1230
# 267 ccs_aligned_class_sa_rast         596     1229
# 268 ccs_aligned_class_sa_rast         765     1228
# 269 ccs_aligned_class_sa_rast         574     1223
# 270 ccs_aligned_class_sa_rast         610     1222
# 271 ccs_aligned_class_sa_rast         381     1219
# 272 ccs_aligned_class_sa_rast         477     1213
# 273 ccs_aligned_class_sa_rast         663     1210
# 274 ccs_aligned_class_sa_rast         411     1207
# 275 ccs_aligned_class_sa_rast         434     1204
# 276 ccs_aligned_class_sa_rast         638     1198
# 277 ccs_aligned_class_sa_rast         398     1195
# 278 ccs_aligned_class_sa_rast         600     1193
# 279 ccs_aligned_class_sa_rast         410     1191
# 280 ccs_aligned_class_sa_rast         664     1191
# 281 ccs_aligned_class_sa_rast         501     1187
# 282 ccs_aligned_class_sa_rast         412     1180
# 283 ccs_aligned_class_sa_rast         453     1180
# 284 ccs_aligned_class_sa_rast         465     1179
# 285 ccs_aligned_class_sa_rast         415     1178
# 286 ccs_aligned_class_sa_rast         627     1172
# 287 ccs_aligned_class_sa_rast         578     1168
# 288 ccs_aligned_class_sa_rast         536     1161
# 289 ccs_aligned_class_sa_rast         655     1156
# 290 ccs_aligned_class_sa_rast         575     1155
# 291 ccs_aligned_class_sa_rast         466     1153
# 292 ccs_aligned_class_sa_rast         504     1151
# 293 ccs_aligned_class_sa_rast         590     1150
# 294 ccs_aligned_class_sa_rast         403     1149
# 295 ccs_aligned_class_sa_rast         478     1148
# 296 ccs_aligned_class_sa_rast         321     1134
# 297 ccs_aligned_class_sa_rast         362     1131
# 298 ccs_aligned_class_sa_rast         571     1127
# 299 ccs_aligned_class_sa_rast         526     1116
# 300 ccs_aligned_class_sa_rast         661     1116
# 301 ccs_aligned_class_sa_rast         684     1116
# 302 ccs_aligned_class_sa_rast         382     1096
# 303 ccs_aligned_class_sa_rast         633     1094
# 304 ccs_aligned_class_sa_rast         416     1091
# 305 ccs_aligned_class_sa_rast         335     1087
# 306 ccs_aligned_class_sa_rast         509     1084
# 307 ccs_aligned_class_sa_rast         320     1083
# 308 ccs_aligned_class_sa_rast         366     1073
# 309 ccs_aligned_class_sa_rast         430     1068
# 310 ccs_aligned_class_sa_rast         498     1062
# 311 ccs_aligned_class_sa_rast         564     1060
# 312 ccs_aligned_class_sa_rast         654     1060
# 313 ccs_aligned_class_sa_rast         535     1058
# 314 ccs_aligned_class_sa_rast         676     1056
# 315 ccs_aligned_class_sa_rast         436     1054
# 316 ccs_aligned_class_sa_rast         673     1044
# 317 ccs_aligned_class_sa_rast         487     1043
# 318 ccs_aligned_class_sa_rast         500     1042
# 319 ccs_aligned_class_sa_rast         503     1039
# 320 ccs_aligned_class_sa_rast         484     1038
# 321 ccs_aligned_class_sa_rast         499     1030
# 322 ccs_aligned_class_sa_rast         476     1028
# 323 ccs_aligned_class_sa_rast         516     1028
# 324 ccs_aligned_class_sa_rast         679     1027
# 325 ccs_aligned_class_sa_rast         336     1025
# 326 ccs_aligned_class_sa_rast         672     1025
# 327 ccs_aligned_class_sa_rast         367     1022
# 328 ccs_aligned_class_sa_rast         689     1021
# 329 ccs_aligned_class_sa_rast         618     1020
# 330 ccs_aligned_class_sa_rast         598     1019
# 331 ccs_aligned_class_sa_rast         311     1017
# 332 ccs_aligned_class_sa_rast         507     1014
# 333 ccs_aligned_class_sa_rast         573     1012
# 334 ccs_aligned_class_sa_rast         521     1006
# 335 ccs_aligned_class_sa_rast         348      999
# 336 ccs_aligned_class_sa_rast         470      995
# 337 ccs_aligned_class_sa_rast         334      994
# 338 ccs_aligned_class_sa_rast         419      987
# 339 ccs_aligned_class_sa_rast         444      979
# 340 ccs_aligned_class_sa_rast         597      976
# 341 ccs_aligned_class_sa_rast         406      973
# 342 ccs_aligned_class_sa_rast         409      973
# 343 ccs_aligned_class_sa_rast         686      973
# 344 ccs_aligned_class_sa_rast         340      972
# 345 ccs_aligned_class_sa_rast         611      963
# 346 ccs_aligned_class_sa_rast         641      959
# 347 ccs_aligned_class_sa_rast         313      958
# 348 ccs_aligned_class_sa_rast         660      955
# 349 ccs_aligned_class_sa_rast         314      941
# 350 ccs_aligned_class_sa_rast         355      939
# 351 ccs_aligned_class_sa_rast         485      939
# 352 ccs_aligned_class_sa_rast         413      915
# 353 ccs_aligned_class_sa_rast         666      913
# 354 ccs_aligned_class_sa_rast         483      908
# 355 ccs_aligned_class_sa_rast         333      905
# 356 ccs_aligned_class_sa_rast         392      904
# 357 ccs_aligned_class_sa_rast         520      900
# 358 ccs_aligned_class_sa_rast         473      892
# 359 ccs_aligned_class_sa_rast         669      889
# 360 ccs_aligned_class_sa_rast         513      883
# 361 ccs_aligned_class_sa_rast         361      881
# 362 ccs_aligned_class_sa_rast         388      881
# 363 ccs_aligned_class_sa_rast         555      877
# 364 ccs_aligned_class_sa_rast         551      872
# 365 ccs_aligned_class_sa_rast         632      872
# 366 ccs_aligned_class_sa_rast         424      869
# 367 ccs_aligned_class_sa_rast         738      869
# 368 ccs_aligned_class_sa_rast         560      866
# 369 ccs_aligned_class_sa_rast         604      860
# 370 ccs_aligned_class_sa_rast         375      853
# 371 ccs_aligned_class_sa_rast         612      849
# 372 ccs_aligned_class_sa_rast         764      845
# 373 ccs_aligned_class_sa_rast         357      839
# 374 ccs_aligned_class_sa_rast         339      834
# 375 ccs_aligned_class_sa_rast         420      829
# 376 ccs_aligned_class_sa_rast         353      821
# 377 ccs_aligned_class_sa_rast         613      821
# 378 ccs_aligned_class_sa_rast         301      815
# 379 ccs_aligned_class_sa_rast         380      815
# 380 ccs_aligned_class_sa_rast         510      813
# 381 ccs_aligned_class_sa_rast         567      800
# 382 ccs_aligned_class_sa_rast         631      790
# 383 ccs_aligned_class_sa_rast         458      771
# 384 ccs_aligned_class_sa_rast         475      771
# 385 ccs_aligned_class_sa_rast         556      759
# 386 ccs_aligned_class_sa_rast         306      758
# 387 ccs_aligned_class_sa_rast         369      757
# 388 ccs_aligned_class_sa_rast         384      756
# 389 ccs_aligned_class_sa_rast         678      740
# 390 ccs_aligned_class_sa_rast         489      737
# 391 ccs_aligned_class_sa_rast         640      735
# 392 ccs_aligned_class_sa_rast         481      729
# 393 ccs_aligned_class_sa_rast         488      716
# 394 ccs_aligned_class_sa_rast         459      710
# 395 ccs_aligned_class_sa_rast         766      708
# 396 ccs_aligned_class_sa_rast         559      705
# 397 ccs_aligned_class_sa_rast         379      702
# 398 ccs_aligned_class_sa_rast         553      698
# 399 ccs_aligned_class_sa_rast         568      688
# 400 ccs_aligned_class_sa_rast         365      681
# 401 ccs_aligned_class_sa_rast         688      679
# 402 ccs_aligned_class_sa_rast         569      672
# 403 ccs_aligned_class_sa_rast         759      670
# 404 ccs_aligned_class_sa_rast         691      669
# 405 ccs_aligned_class_sa_rast         554      668
# 406 ccs_aligned_class_sa_rast         426      667
# 407 ccs_aligned_class_sa_rast         394      665
# 408 ccs_aligned_class_sa_rast         402      660
# 409 ccs_aligned_class_sa_rast         502      657
# 410 ccs_aligned_class_sa_rast         387      653
# 411 ccs_aligned_class_sa_rast         658      644
# 412 ccs_aligned_class_sa_rast         760      639
# 413 ccs_aligned_class_sa_rast         442      638
# 414 ccs_aligned_class_sa_rast         423      634
# 415 ccs_aligned_class_sa_rast         667      634
# 416 ccs_aligned_class_sa_rast         761      631
# 417 ccs_aligned_class_sa_rast         341      629
# 418 ccs_aligned_class_sa_rast         399      628
# 419 ccs_aligned_class_sa_rast         768      627
# 420 ccs_aligned_class_sa_rast         665      625
# 421 ccs_aligned_class_sa_rast         467      621
# 422 ccs_aligned_class_sa_rast         297      611
# 423 ccs_aligned_class_sa_rast         592      611
# 424 ccs_aligned_class_sa_rast         371      606
# 425 ccs_aligned_class_sa_rast         414      603
# 426 ccs_aligned_class_sa_rast         670      602
# 427 ccs_aligned_class_sa_rast         474      592
# 428 ccs_aligned_class_sa_rast         482      584
# 429 ccs_aligned_class_sa_rast         302      576
# 430 ccs_aligned_class_sa_rast         374      574
# 431 ccs_aligned_class_sa_rast         441      572
# 432 ccs_aligned_class_sa_rast         769      569
# 433 ccs_aligned_class_sa_rast         418      562
# 434 ccs_aligned_class_sa_rast         762      560
# 435 ccs_aligned_class_sa_rast         309      555
# 436 ccs_aligned_class_sa_rast         687      555
# 437 ccs_aligned_class_sa_rast         519      553
# 438 ccs_aligned_class_sa_rast         417      551
# 439 ccs_aligned_class_sa_rast         763      550
# 440 ccs_aligned_class_sa_rast         298      536
# 441 ccs_aligned_class_sa_rast         299      499
# 442 ccs_aligned_class_sa_rast         356      478
# 443 ccs_aligned_class_sa_rast         593      468
# 444 ccs_aligned_class_sa_rast         330      447
# 445 ccs_aligned_class_sa_rast         757      433
# 446 ccs_aligned_class_sa_rast         480      431
# 447 ccs_aligned_class_sa_rast         425      424
# 448 ccs_aligned_class_sa_rast         617      422
# 449 ccs_aligned_class_sa_rast         386      407
# 450 ccs_aligned_class_sa_rast         886      358
# 451 ccs_aligned_class_sa_rast         307      343
# 452 ccs_aligned_class_sa_rast         740      332
# 453 ccs_aligned_class_sa_rast         310      315
# 454 ccs_aligned_class_sa_rast         512      302
# 455 ccs_aligned_class_sa_rast         758      289
# 456 ccs_aligned_class_sa_rast         770      279
# 457 ccs_aligned_class_sa_rast         308      277
# 458 ccs_aligned_class_sa_rast         157      271
# 459 ccs_aligned_class_sa_rast         385      266
# 460 ccs_aligned_class_sa_rast         134      264
# 461 ccs_aligned_class_sa_rast          36      244
# 462 ccs_aligned_class_sa_rast         846      240
# 463 ccs_aligned_class_sa_rast         368      237
# 464 ccs_aligned_class_sa_rast         899      235
# 465 ccs_aligned_class_sa_rast         300      232
# 466 ccs_aligned_class_sa_rast         897      223
# 467 ccs_aligned_class_sa_rast         767      209
# 468 ccs_aligned_class_sa_rast         383      199
# 469 ccs_aligned_class_sa_rast         889      198
# 470 ccs_aligned_class_sa_rast         135      193
# 471 ccs_aligned_class_sa_rast         121      186
# 472 ccs_aligned_class_sa_rast         843      172
# 473 ccs_aligned_class_sa_rast         717      169
# 474 ccs_aligned_class_sa_rast         898      165
# 475 ccs_aligned_class_sa_rast         391      163
# 476 ccs_aligned_class_sa_rast         133      146
# 477 ccs_aligned_class_sa_rast         296      140
# 478 ccs_aligned_class_sa_rast          72      132
# 479 ccs_aligned_class_sa_rast         285      126
# 480 ccs_aligned_class_sa_rast         849      124
# 481 ccs_aligned_class_sa_rast         858      119
# 482 ccs_aligned_class_sa_rast         595      118
# 483 ccs_aligned_class_sa_rast         771      115
# 484 ccs_aligned_class_sa_rast          33      106
# 485 ccs_aligned_class_sa_rast         848      105
# 486 ccs_aligned_class_sa_rast         866      105
# 487 ccs_aligned_class_sa_rast         888      105
# 488 ccs_aligned_class_sa_rast         800      104
# 489 ccs_aligned_class_sa_rast         292      103
# 490 ccs_aligned_class_sa_rast         146      101
# 491 ccs_aligned_class_sa_rast         206       97
# 492 ccs_aligned_class_sa_rast         125       95
# 493 ccs_aligned_class_sa_rast         200       95
# 494 ccs_aligned_class_sa_rast         855       89
# 495 ccs_aligned_class_sa_rast         862       89
# 496 ccs_aligned_class_sa_rast         853       83
# 497 ccs_aligned_class_sa_rast          86       82
# 498 ccs_aligned_class_sa_rast         845       82
# 499 ccs_aligned_class_sa_rast         129       81
# 500 ccs_aligned_class_sa_rast         197       80
# 501 ccs_aligned_class_sa_rast         844       80
# 502 ccs_aligned_class_sa_rast         303       79
# 503 ccs_aligned_class_sa_rast         799       79
# 504 ccs_aligned_class_sa_rast         795       78
# 505 ccs_aligned_class_sa_rast         293       75
# 506 ccs_aligned_class_sa_rast         871       73
# 507 ccs_aligned_class_sa_rast          27       72
# 508 ccs_aligned_class_sa_rast          28       72
# 509 ccs_aligned_class_sa_rast         232       72
# 510 ccs_aligned_class_sa_rast         131       71
# 511 ccs_aligned_class_sa_rast         140       71
# 512 ccs_aligned_class_sa_rast         792       69
# 513 ccs_aligned_class_sa_rast         194       67
# 514 ccs_aligned_class_sa_rast         291       67
# 515 ccs_aligned_class_sa_rast         892       67
# 516 ccs_aligned_class_sa_rast         893       67
# 517 ccs_aligned_class_sa_rast         794       65
# 518 ccs_aligned_class_sa_rast         198       64
# 519 ccs_aligned_class_sa_rast          24       63
# 520 ccs_aligned_class_sa_rast          29       63
# 521 ccs_aligned_class_sa_rast         894       63
# 522 ccs_aligned_class_sa_rast         203       62
# 523 ccs_aligned_class_sa_rast         865       62
# 524 ccs_aligned_class_sa_rast         152       61
# 525 ccs_aligned_class_sa_rast         289       60
# 526 ccs_aligned_class_sa_rast         208       57
# 527 ccs_aligned_class_sa_rast         890       57
# 528 ccs_aligned_class_sa_rast         257       55
# 529 ccs_aligned_class_sa_rast          78       54
# 530 ccs_aligned_class_sa_rast         114       54
# 531 ccs_aligned_class_sa_rast         166       54
# 532 ccs_aligned_class_sa_rast         201       53
# 533 ccs_aligned_class_sa_rast         230       53
# 534 ccs_aligned_class_sa_rast         350       53
# 535 ccs_aligned_class_sa_rast         147       52
# 536 ccs_aligned_class_sa_rast         189       52
# 537 ccs_aligned_class_sa_rast         199       52
# 538 ccs_aligned_class_sa_rast         847       52
# 539 ccs_aligned_class_sa_rast         165       51
# 540 ccs_aligned_class_sa_rast         190       51
# 541 ccs_aligned_class_sa_rast         259       50
# 542 ccs_aligned_class_sa_rast         290       50
# 543 ccs_aligned_class_sa_rast         193       49
# 544 ccs_aligned_class_sa_rast         790       49
# 545 ccs_aligned_class_sa_rast         900       49
# 546 ccs_aligned_class_sa_rast         202       48
# 547 ccs_aligned_class_sa_rast         791       48
# 548 ccs_aligned_class_sa_rast         116       46
# 549 ccs_aligned_class_sa_rast         124       46
# 550 ccs_aligned_class_sa_rast         185       46
# 551 ccs_aligned_class_sa_rast          32       45
# 552 ccs_aligned_class_sa_rast         204       45
# 553 ccs_aligned_class_sa_rast         145       44
# 554 ccs_aligned_class_sa_rast         148       44
# 555 ccs_aligned_class_sa_rast         252       44
# 556 ccs_aligned_class_sa_rast         354       44
# 557 ccs_aligned_class_sa_rast         805       44
# 558 ccs_aligned_class_sa_rast          26       42
# 559 ccs_aligned_class_sa_rast         115       42
# 560 ccs_aligned_class_sa_rast         183       42
# 561 ccs_aligned_class_sa_rast         859       42
# 562 ccs_aligned_class_sa_rast          39       41
# 563 ccs_aligned_class_sa_rast          90       41
# 564 ccs_aligned_class_sa_rast         111       41
# 565 ccs_aligned_class_sa_rast         169       41
# 566 ccs_aligned_class_sa_rast         279       41
# 567 ccs_aligned_class_sa_rast         175       40
# 568 ccs_aligned_class_sa_rast         798       40
# 569 ccs_aligned_class_sa_rast         841       40
# 570 ccs_aligned_class_sa_rast         856       40
# 571 ccs_aligned_class_sa_rast         173       39
# 572 ccs_aligned_class_sa_rast         176       39
# 573 ccs_aligned_class_sa_rast         779       39
# 574 ccs_aligned_class_sa_rast         789       39
# 575 ccs_aligned_class_sa_rast         803       39
# 576 ccs_aligned_class_sa_rast         872       39
# 577 ccs_aligned_class_sa_rast         885       39
# 578 ccs_aligned_class_sa_rast          58       38
# 579 ccs_aligned_class_sa_rast         196       38
# 580 ccs_aligned_class_sa_rast          42       37
# 581 ccs_aligned_class_sa_rast         141       37
# 582 ccs_aligned_class_sa_rast         180       37
# 583 ccs_aligned_class_sa_rast         788       37
# 584 ccs_aligned_class_sa_rast         887       37
# 585 ccs_aligned_class_sa_rast         213       36
# 586 ccs_aligned_class_sa_rast         273       35
# 587 ccs_aligned_class_sa_rast         283       35
# 588 ccs_aligned_class_sa_rast         144       34
# 589 ccs_aligned_class_sa_rast         151       34
# 590 ccs_aligned_class_sa_rast         174       34
# 591 ccs_aligned_class_sa_rast         177       34
# 592 ccs_aligned_class_sa_rast         263       34
# 593 ccs_aligned_class_sa_rast         105       33
# 594 ccs_aligned_class_sa_rast         171       33
# 595 ccs_aligned_class_sa_rast         796       33
# 596 ccs_aligned_class_sa_rast         861       33
# 597 ccs_aligned_class_sa_rast         103       32
# 598 ccs_aligned_class_sa_rast          41       31
# 599 ccs_aligned_class_sa_rast          80       31
# 600 ccs_aligned_class_sa_rast         139       31
# 601 ccs_aligned_class_sa_rast         142       31
# 602 ccs_aligned_class_sa_rast         214       31
# 603 ccs_aligned_class_sa_rast         271       31
# 604 ccs_aligned_class_sa_rast         276       31
# 605 ccs_aligned_class_sa_rast         349       31
# 606 ccs_aligned_class_sa_rast          54       30
# 607 ccs_aligned_class_sa_rast         184       30
# 608 ccs_aligned_class_sa_rast         205       30
# 609 ccs_aligned_class_sa_rast          30       29
# 610 ccs_aligned_class_sa_rast          47       29
# 611 ccs_aligned_class_sa_rast         136       29
# 612 ccs_aligned_class_sa_rast         158       29
# 613 ccs_aligned_class_sa_rast         186       29
# 614 ccs_aligned_class_sa_rast         207       29
# 615 ccs_aligned_class_sa_rast          25       28
# 616 ccs_aligned_class_sa_rast          31       28
# 617 ccs_aligned_class_sa_rast          34       28
# 618 ccs_aligned_class_sa_rast         179       28
# 619 ccs_aligned_class_sa_rast         191       28
# 620 ccs_aligned_class_sa_rast         192       28
# 621 ccs_aligned_class_sa_rast         810       28
# 622 ccs_aligned_class_sa_rast          53       27
# 623 ccs_aligned_class_sa_rast         113       27
# 624 ccs_aligned_class_sa_rast         132       27
# 625 ccs_aligned_class_sa_rast         275       27
# 626 ccs_aligned_class_sa_rast         167       26
# 627 ccs_aligned_class_sa_rast         178       26
# 628 ccs_aligned_class_sa_rast         238       26
# 629 ccs_aligned_class_sa_rast         172       25
# 630 ccs_aligned_class_sa_rast          35       24
# 631 ccs_aligned_class_sa_rast          37       24
# 632 ccs_aligned_class_sa_rast          45       24
# 633 ccs_aligned_class_sa_rast         160       24
# 634 ccs_aligned_class_sa_rast         170       24
# 635 ccs_aligned_class_sa_rast         224       24
# 636 ccs_aligned_class_sa_rast         787       24
# 637 ccs_aligned_class_sa_rast          91       23
# 638 ccs_aligned_class_sa_rast         109       23
# 639 ccs_aligned_class_sa_rast         295       22
# 640 ccs_aligned_class_sa_rast          50       21
# 641 ccs_aligned_class_sa_rast          57       21
# 642 ccs_aligned_class_sa_rast         110       21
# 643 ccs_aligned_class_sa_rast         143       21
# 644 ccs_aligned_class_sa_rast         212       21
# 645 ccs_aligned_class_sa_rast         239       21
# 646 ccs_aligned_class_sa_rast         288       21
# 647 ccs_aligned_class_sa_rast         802       21
# 648 ccs_aligned_class_sa_rast         818       21
# 649 ccs_aligned_class_sa_rast         836       21
# 650 ccs_aligned_class_sa_rast         287       20
# 651 ccs_aligned_class_sa_rast         804       20
# 652 ccs_aligned_class_sa_rast         104       19
# 653 ccs_aligned_class_sa_rast         153       19
# 654 ccs_aligned_class_sa_rast         286       19
# 655 ccs_aligned_class_sa_rast          43       18
# 656 ccs_aligned_class_sa_rast          64       18
# 657 ccs_aligned_class_sa_rast          79       18
# 658 ccs_aligned_class_sa_rast          98       18
# 659 ccs_aligned_class_sa_rast         168       18
# 660 ccs_aligned_class_sa_rast         236       18
# 661 ccs_aligned_class_sa_rast         277       18
# 662 ccs_aligned_class_sa_rast         278       18
# 663 ccs_aligned_class_sa_rast         806       18
# 664 ccs_aligned_class_sa_rast          63       17
# 665 ccs_aligned_class_sa_rast          77       17
# 666 ccs_aligned_class_sa_rast         128       17
# 667 ccs_aligned_class_sa_rast         155       17
# 668 ccs_aligned_class_sa_rast         234       17
# 669 ccs_aligned_class_sa_rast          93       16
# 670 ccs_aligned_class_sa_rast         108       16
# 671 ccs_aligned_class_sa_rast         149       16
# 672 ccs_aligned_class_sa_rast         154       16
# 673 ccs_aligned_class_sa_rast         187       16
# 674 ccs_aligned_class_sa_rast         195       16
# 675 ccs_aligned_class_sa_rast         776       16
# 676 ccs_aligned_class_sa_rast          48       15
# 677 ccs_aligned_class_sa_rast          75       15
# 678 ccs_aligned_class_sa_rast          92       15
# 679 ccs_aligned_class_sa_rast         130       15
# 680 ccs_aligned_class_sa_rast         264       15
# 681 ccs_aligned_class_sa_rast         778       15
# 682 ccs_aligned_class_sa_rast         261       14
# 683 ccs_aligned_class_sa_rast         280       14
# 684 ccs_aligned_class_sa_rast         835       14
# 685 ccs_aligned_class_sa_rast         860       14
# 686 ccs_aligned_class_sa_rast          73       13
# 687 ccs_aligned_class_sa_rast         100       13
# 688 ccs_aligned_class_sa_rast         106       13
# 689 ccs_aligned_class_sa_rast         813       13
# 690 ccs_aligned_class_sa_rast          59       12
# 691 ccs_aligned_class_sa_rast          99       12
# 692 ccs_aligned_class_sa_rast         150       12
# 693 ccs_aligned_class_sa_rast         226       12
# 694 ccs_aligned_class_sa_rast         231       12
# 695 ccs_aligned_class_sa_rast         256       12
# 696 ccs_aligned_class_sa_rast         284       12
# 697 ccs_aligned_class_sa_rast          44       11
# 698 ccs_aligned_class_sa_rast          74       11
# 699 ccs_aligned_class_sa_rast          81       11
# 700 ccs_aligned_class_sa_rast         119       11
# 701 ccs_aligned_class_sa_rast         188       11
# 702 ccs_aligned_class_sa_rast         266       11
# 703 ccs_aligned_class_sa_rast         895       11
# 704 ccs_aligned_class_sa_rast          38       10
# 705 ccs_aligned_class_sa_rast          49       10
# 706 ccs_aligned_class_sa_rast          76       10
# 707 ccs_aligned_class_sa_rast          82       10
# 708 ccs_aligned_class_sa_rast         159       10
# 709 ccs_aligned_class_sa_rast         209       10
# 710 ccs_aligned_class_sa_rast         824       10
# 711 ccs_aligned_class_sa_rast         156        9
# 712 ccs_aligned_class_sa_rast         161        9
# 713 ccs_aligned_class_sa_rast         281        9
# 714 ccs_aligned_class_sa_rast         793        9
# 715 ccs_aligned_class_sa_rast          96        8
# 716 ccs_aligned_class_sa_rast         215        8
# 717 ccs_aligned_class_sa_rast         821        8
# 718 ccs_aligned_class_sa_rast         876        8
# 719 ccs_aligned_class_sa_rast          40        7
# 720 ccs_aligned_class_sa_rast          62        7
# 721 ccs_aligned_class_sa_rast         123        7
# 722 ccs_aligned_class_sa_rast         182        7
# 723 ccs_aligned_class_sa_rast         211        7
# 724 ccs_aligned_class_sa_rast         233        7
# 725 ccs_aligned_class_sa_rast         237        7
# 726 ccs_aligned_class_sa_rast         260        7
# 727 ccs_aligned_class_sa_rast         267        7
# 728 ccs_aligned_class_sa_rast         773        7
# 729 ccs_aligned_class_sa_rast         775        7
# 730 ccs_aligned_class_sa_rast         814        7
# 731 ccs_aligned_class_sa_rast         826        7
# 732 ccs_aligned_class_sa_rast          61        6
# 733 ccs_aligned_class_sa_rast          69        6
# 734 ccs_aligned_class_sa_rast         112        6
# 735 ccs_aligned_class_sa_rast         262        6
# 736 ccs_aligned_class_sa_rast         819        6
# 737 ccs_aligned_class_sa_rast         822        6
# 738 ccs_aligned_class_sa_rast          89        5
# 739 ccs_aligned_class_sa_rast         127        5
# 740 ccs_aligned_class_sa_rast         248        5
# 741 ccs_aligned_class_sa_rast         265        5
# 742 ccs_aligned_class_sa_rast         782        5
# 743 ccs_aligned_class_sa_rast         801        5
# 744 ccs_aligned_class_sa_rast         817        5
# 745 ccs_aligned_class_sa_rast          51        4
# 746 ccs_aligned_class_sa_rast          65        4
# 747 ccs_aligned_class_sa_rast          70        4
# 748 ccs_aligned_class_sa_rast          87        4
# 749 ccs_aligned_class_sa_rast         118        4
# 750 ccs_aligned_class_sa_rast         120        4
# 751 ccs_aligned_class_sa_rast         181        4
# 752 ccs_aligned_class_sa_rast         282        4
# 753 ccs_aligned_class_sa_rast         351        4
# 754 ccs_aligned_class_sa_rast         774        4
# 755 ccs_aligned_class_sa_rast         811        4
# 756 ccs_aligned_class_sa_rast         812        4
# 757 ccs_aligned_class_sa_rast         863        4
# 758 ccs_aligned_class_sa_rast          46        3
# 759 ccs_aligned_class_sa_rast          67        3
# 760 ccs_aligned_class_sa_rast         272        3
# 761 ccs_aligned_class_sa_rast          55        2
# 762 ccs_aligned_class_sa_rast          95        2
# 763 ccs_aligned_class_sa_rast         107        2
# 764 ccs_aligned_class_sa_rast         138        2
# 765 ccs_aligned_class_sa_rast         164        2
# 766 ccs_aligned_class_sa_rast         254        2
# 767 ccs_aligned_class_sa_rast         268        2
# 768 ccs_aligned_class_sa_rast         854        2
# 769 ccs_aligned_class_sa_rast           0        1
# 770 ccs_aligned_class_sa_rast          88        1
# 771 ccs_aligned_class_sa_rast          97        1
# 772 ccs_aligned_class_sa_rast         102        1
# 773 ccs_aligned_class_sa_rast         126        1
# 774 ccs_aligned_class_sa_rast         137        1
# 775 ccs_aligned_class_sa_rast         216        1
# 776 ccs_aligned_class_sa_rast         218        1
# 777 ccs_aligned_class_sa_rast         227        1
# 778 ccs_aligned_class_sa_rast         228        1
# 779 ccs_aligned_class_sa_rast         229        1
# 780 ccs_aligned_class_sa_rast         825        1
# 781 ccs_aligned_class_sa_rast         827        1
# 782 ccs_aligned_class_sa_rast         832        1
# 783 ccs_aligned_class_sa_rast         874        1
# 784 ecodistricts_clean_rast_Oct2026   808    21098
# 785 ecodistricts_clean_rast_Oct2026   792    19570
# 786 ecodistricts_clean_rast_Oct2026   826    18268
# 787 ecodistricts_clean_rast_Oct2026   849    18095
# 788 ecodistricts_clean_rast_Oct2026   745    17889
# 789 ecodistricts_clean_rast_Oct2026   828    17471
# 790 ecodistricts_clean_rast_Oct2026   782    13486
# 791 ecodistricts_clean_rast_Oct2026   765    12896
# 792 ecodistricts_clean_rast_Oct2026   767    12537
# 793 ecodistricts_clean_rast_Oct2026   753    12387
# 794 ecodistricts_clean_rast_Oct2026   730    12321
# 795 ecodistricts_clean_rast_Oct2026   729    11829
# 796 ecodistricts_clean_rast_Oct2026   731    11234
# 797 ecodistricts_clean_rast_Oct2026   825    11159
# 798 ecodistricts_clean_rast_Oct2026   752    11015
# 799 ecodistricts_clean_rast_Oct2026   748    10845
# 800 ecodistricts_clean_rast_Oct2026   794    10777
# 801 ecodistricts_clean_rast_Oct2026   760    10450
# 802 ecodistricts_clean_rast_Oct2026   709     9794
# 803 ecodistricts_clean_rast_Oct2026   780     9566
# 804 ecodistricts_clean_rast_Oct2026   727     8986
# 805 ecodistricts_clean_rast_Oct2026   816     8323
# 806 ecodistricts_clean_rast_Oct2026   832     8015
# 807 ecodistricts_clean_rast_Oct2026   793     7865
# 808 ecodistricts_clean_rast_Oct2026   798     7864
# 809 ecodistricts_clean_rast_Oct2026   770     7812
# 810 ecodistricts_clean_rast_Oct2026   749     7778
# 811 ecodistricts_clean_rast_Oct2026   809     7753
# 812 ecodistricts_clean_rast_Oct2026   795     7534
# 813 ecodistricts_clean_rast_Oct2026   830     7236
# 814 ecodistricts_clean_rast_Oct2026   773     7179
# 815 ecodistricts_clean_rast_Oct2026   834     7086
# 816 ecodistricts_clean_rast_Oct2026   687     6839
# 817 ecodistricts_clean_rast_Oct2026   717     6304
# 818 ecodistricts_clean_rast_Oct2026   783     6280
# 819 ecodistricts_clean_rast_Oct2026   705     6267
# 820 ecodistricts_clean_rast_Oct2026   736     6238
# 821 ecodistricts_clean_rast_Oct2026   806     6220
# 822 ecodistricts_clean_rast_Oct2026   756     5802
# 823 ecodistricts_clean_rast_Oct2026   678     5788
# 824 ecodistricts_clean_rast_Oct2026   763     5650
# 825 ecodistricts_clean_rast_Oct2026   728     5578
# 826 ecodistricts_clean_rast_Oct2026   707     5301
# 827 ecodistricts_clean_rast_Oct2026   766     5171
# 828 ecodistricts_clean_rast_Oct2026   833     5163
# 829 ecodistricts_clean_rast_Oct2026   820     5055
# 830 ecodistricts_clean_rast_Oct2026   803     5015
# 831 ecodistricts_clean_rast_Oct2026   821     4988
# 832 ecodistricts_clean_rast_Oct2026   724     4977
# 833 ecodistricts_clean_rast_Oct2026   817     4950
# 834 ecodistricts_clean_rast_Oct2026   838     4877
# 835 ecodistricts_clean_rast_Oct2026   852     4832
# 836 ecodistricts_clean_rast_Oct2026   781     4829
# 837 ecodistricts_clean_rast_Oct2026   744     4731
# 838 ecodistricts_clean_rast_Oct2026   754     4548
# 839 ecodistricts_clean_rast_Oct2026   758     4529
# 840 ecodistricts_clean_rast_Oct2026   738     4505
# 841 ecodistricts_clean_rast_Oct2026   789     4440
# 842 ecodistricts_clean_rast_Oct2026   823     4381
# 843 ecodistricts_clean_rast_Oct2026   813     4287
# 844 ecodistricts_clean_rast_Oct2026   771     4070
# 845 ecodistricts_clean_rast_Oct2026   839     4055
# 846 ecodistricts_clean_rast_Oct2026   735     4025
# 847 ecodistricts_clean_rast_Oct2026   787     3928
# 848 ecodistricts_clean_rast_Oct2026   684     3883
# 849 ecodistricts_clean_rast_Oct2026   850     3840
# 850 ecodistricts_clean_rast_Oct2026   815     3818
# 851 ecodistricts_clean_rast_Oct2026   841     3755
# 852 ecodistricts_clean_rast_Oct2026   714     3732
# 853 ecodistricts_clean_rast_Oct2026   733     3705
# 854 ecodistricts_clean_rast_Oct2026   755     3675
# 855 ecodistricts_clean_rast_Oct2026   740     3552
# 856 ecodistricts_clean_rast_Oct2026   680     3534
# 857 ecodistricts_clean_rast_Oct2026   791     3521
# 858 ecodistricts_clean_rast_Oct2026   741     3495
# 859 ecodistricts_clean_rast_Oct2026   822     3488
# 860 ecodistricts_clean_rast_Oct2026   694     3484
# 861 ecodistricts_clean_rast_Oct2026   769     3434
# 862 ecodistricts_clean_rast_Oct2026   831     3420
# 863 ecodistricts_clean_rast_Oct2026   784     3370
# 864 ecodistricts_clean_rast_Oct2026   696     3271
# 865 ecodistricts_clean_rast_Oct2026   681     3206
# 866 ecodistricts_clean_rast_Oct2026   702     3184
# 867 ecodistricts_clean_rast_Oct2026   718     3179
# 868 ecodistricts_clean_rast_Oct2026   723     3114
# 869 ecodistricts_clean_rast_Oct2026   746     3063
# 870 ecodistricts_clean_rast_Oct2026   704     3062
# 871 ecodistricts_clean_rast_Oct2026   706     3040
# 872 ecodistricts_clean_rast_Oct2026   737     2997
# 873 ecodistricts_clean_rast_Oct2026   807     2973
# 874 ecodistricts_clean_rast_Oct2026   715     2946
# 875 ecodistricts_clean_rast_Oct2026   697     2781
# 876 ecodistricts_clean_rast_Oct2026   805     2714
# 877 ecodistricts_clean_rast_Oct2026   716     2684
# 878 ecodistricts_clean_rast_Oct2026   623     2668
# 879 ecodistricts_clean_rast_Oct2026   375     2614
# 880 ecodistricts_clean_rast_Oct2026   800     2513
# 881 ecodistricts_clean_rast_Oct2026   757     2505
# 882 ecodistricts_clean_rast_Oct2026   812     2504
# 883 ecodistricts_clean_rast_Oct2026   840     2490
# 884 ecodistricts_clean_rast_Oct2026   810     2432
# 885 ecodistricts_clean_rast_Oct2026   827     2388
# 886 ecodistricts_clean_rast_Oct2026   693     2340
# 887 ecodistricts_clean_rast_Oct2026   854     2277
# 888 ecodistricts_clean_rast_Oct2026   700     2234
# 889 ecodistricts_clean_rast_Oct2026   847     2217
# 890 ecodistricts_clean_rast_Oct2026   686     2206
# 891 ecodistricts_clean_rast_Oct2026   750     2201
# 892 ecodistricts_clean_rast_Oct2026   739     2174
# 893 ecodistricts_clean_rast_Oct2026  1017     2169
# 894 ecodistricts_clean_rast_Oct2026   804     2168
# 895 ecodistricts_clean_rast_Oct2026   711     2102
# 896 ecodistricts_clean_rast_Oct2026   837     2060
# 897 ecodistricts_clean_rast_Oct2026   726     2033
# 898 ecodistricts_clean_rast_Oct2026   775     1975
# 899 ecodistricts_clean_rast_Oct2026   844     1967
# 900 ecodistricts_clean_rast_Oct2026   679     1962
# 901 ecodistricts_clean_rast_Oct2026   703     1955
# 902 ecodistricts_clean_rast_Oct2026   796     1889
# 903 ecodistricts_clean_rast_Oct2026   764     1876
# 904 ecodistricts_clean_rast_Oct2026   851     1856
# 905 ecodistricts_clean_rast_Oct2026   743     1851
# 906 ecodistricts_clean_rast_Oct2026   690     1816
# 907 ecodistricts_clean_rast_Oct2026   814     1812
# 908 ecodistricts_clean_rast_Oct2026   786     1770
# 909 ecodistricts_clean_rast_Oct2026   629     1752
# 910 ecodistricts_clean_rast_Oct2026   751     1692
# 911 ecodistricts_clean_rast_Oct2026   692     1691
# 912 ecodistricts_clean_rast_Oct2026   853     1676
# 913 ecodistricts_clean_rast_Oct2026   824     1636
# 914 ecodistricts_clean_rast_Oct2026   811     1628
# 915 ecodistricts_clean_rast_Oct2026   698     1611
# 916 ecodistricts_clean_rast_Oct2026   628     1603
# 917 ecodistricts_clean_rast_Oct2026   846     1539
# 918 ecodistricts_clean_rast_Oct2026   799     1537
# 919 ecodistricts_clean_rast_Oct2026   689     1527
# 920 ecodistricts_clean_rast_Oct2026   762     1517
# 921 ecodistricts_clean_rast_Oct2026   788     1493
# 922 ecodistricts_clean_rast_Oct2026   818     1481
# 923 ecodistricts_clean_rast_Oct2026   672     1467
# 924 ecodistricts_clean_rast_Oct2026   650     1422
# 925 ecodistricts_clean_rast_Oct2026   688     1395
# 926 ecodistricts_clean_rast_Oct2026   819     1390
# 927 ecodistricts_clean_rast_Oct2026   591     1380
# 928 ecodistricts_clean_rast_Oct2026   785     1367
# 929 ecodistricts_clean_rast_Oct2026   747     1341
# 930 ecodistricts_clean_rast_Oct2026   708     1338
# 931 ecodistricts_clean_rast_Oct2026   779     1332
# 932 ecodistricts_clean_rast_Oct2026  1018     1320
# 933 ecodistricts_clean_rast_Oct2026   710     1318
# 934 ecodistricts_clean_rast_Oct2026   644     1287
# 935 ecodistricts_clean_rast_Oct2026   776     1280
# 936 ecodistricts_clean_rast_Oct2026   843     1249
# 937 ecodistricts_clean_rast_Oct2026   685     1226
# 938 ecodistricts_clean_rast_Oct2026   774     1221
# 939 ecodistricts_clean_rast_Oct2026   593     1216
# 940 ecodistricts_clean_rast_Oct2026   701     1214
# 941 ecodistricts_clean_rast_Oct2026   734     1209
# 942 ecodistricts_clean_rast_Oct2026   829     1199
# 943 ecodistricts_clean_rast_Oct2026   797     1171
# 944 ecodistricts_clean_rast_Oct2026   802     1116
# 945 ecodistricts_clean_rast_Oct2026   772     1110
# 946 ecodistricts_clean_rast_Oct2026   835     1090
# 947 ecodistricts_clean_rast_Oct2026   695     1086
# 948 ecodistricts_clean_rast_Oct2026   777     1029
# 949 ecodistricts_clean_rast_Oct2026   682      995
# 950 ecodistricts_clean_rast_Oct2026   759      979
# 951 ecodistricts_clean_rast_Oct2026   661      969
# 952 ecodistricts_clean_rast_Oct2026   712      946
# 953 ecodistricts_clean_rast_Oct2026   652      945
# 954 ecodistricts_clean_rast_Oct2026   617      921
# 955 ecodistricts_clean_rast_Oct2026   595      919
# 956 ecodistricts_clean_rast_Oct2026   615      916
# 957 ecodistricts_clean_rast_Oct2026   801      888
# 958 ecodistricts_clean_rast_Oct2026   790      877
# 959 ecodistricts_clean_rast_Oct2026   660      838
# 960 ecodistricts_clean_rast_Oct2026   631      830
# 961 ecodistricts_clean_rast_Oct2026   596      788
# 962 ecodistricts_clean_rast_Oct2026   848      783
# 963 ecodistricts_clean_rast_Oct2026   618      773
# 964 ecodistricts_clean_rast_Oct2026   626      765
# 965 ecodistricts_clean_rast_Oct2026   768      761
# 966 ecodistricts_clean_rast_Oct2026   616      759
# 967 ecodistricts_clean_rast_Oct2026   683      757
# 968 ecodistricts_clean_rast_Oct2026   674      754
# 969 ecodistricts_clean_rast_Oct2026   732      734
# 970 ecodistricts_clean_rast_Oct2026   592      727
# 971 ecodistricts_clean_rast_Oct2026   630      717
# 972 ecodistricts_clean_rast_Oct2026   622      710
# 973 ecodistricts_clean_rast_Oct2026   657      710
# 974 ecodistricts_clean_rast_Oct2026   742      695
# 975 ecodistricts_clean_rast_Oct2026   972      675
# 976 ecodistricts_clean_rast_Oct2026   658      640
# 977 ecodistricts_clean_rast_Oct2026   676      630
# 978 ecodistricts_clean_rast_Oct2026   619      621
# 979 ecodistricts_clean_rast_Oct2026   778      616
# 980 ecodistricts_clean_rast_Oct2026   551      590
# 981 ecodistricts_clean_rast_Oct2026   675      579
# 982 ecodistricts_clean_rast_Oct2026   380      544
# 983 ecodistricts_clean_rast_Oct2026   699      537
# 984 ecodistricts_clean_rast_Oct2026   669      531
# 985 ecodistricts_clean_rast_Oct2026   999      514
# 986 ecodistricts_clean_rast_Oct2026   624      513
# 987 ecodistricts_clean_rast_Oct2026  1016      510
# 988 ecodistricts_clean_rast_Oct2026   565      490
# 989 ecodistricts_clean_rast_Oct2026   713      487
# 990 ecodistricts_clean_rast_Oct2026   588      484
# 991 ecodistricts_clean_rast_Oct2026   647      481
# 992 ecodistricts_clean_rast_Oct2026   671      451
# 993 ecodistricts_clean_rast_Oct2026   586      450
# 994 ecodistricts_clean_rast_Oct2026  1006      443
# 995 ecodistricts_clean_rast_Oct2026   855      440
# 996 ecodistricts_clean_rast_Oct2026   761      434
# 997 ecodistricts_clean_rast_Oct2026   558      432
# 998 ecodistricts_clean_rast_Oct2026   982      430
# 999 ecodistricts_clean_rast_Oct2026   691      424
# 1000 ecodistricts_clean_rast_Oct2026   720      415
# 1001 ecodistricts_clean_rast_Oct2026   959      407
# 1002 ecodistricts_clean_rast_Oct2026   544      406
# 1003 ecodistricts_clean_rast_Oct2026   381      403
# 1004 ecodistricts_clean_rast_Oct2026  1005      399
# 1005 ecodistricts_clean_rast_Oct2026   677      387
# 1006 ecodistricts_clean_rast_Oct2026  1007      380
# 1007 ecodistricts_clean_rast_Oct2026   570      367
# 1008 ecodistricts_clean_rast_Oct2026   598      358
# 1009 ecodistricts_clean_rast_Oct2026   659      342
# 1010 ecodistricts_clean_rast_Oct2026   553      341
# 1011 ecodistricts_clean_rast_Oct2026   568      339
# 1012 ecodistricts_clean_rast_Oct2026   557      338
# 1013 ecodistricts_clean_rast_Oct2026   567      329
# 1014 ecodistricts_clean_rast_Oct2026   599      327
# 1015 ecodistricts_clean_rast_Oct2026   556      322
# 1016 ecodistricts_clean_rast_Oct2026   627      318
# 1017 ecodistricts_clean_rast_Oct2026   836      310
# 1018 ecodistricts_clean_rast_Oct2026   590      301
# 1019 ecodistricts_clean_rast_Oct2026   569      296
# 1020 ecodistricts_clean_rast_Oct2026   594      280
# 1021 ecodistricts_clean_rast_Oct2026   547      270
# 1022 ecodistricts_clean_rast_Oct2026   371      268
# 1023 ecodistricts_clean_rast_Oct2026   564      256
# 1024 ecodistricts_clean_rast_Oct2026   555      249
# 1025 ecodistricts_clean_rast_Oct2026   620      233
# 1026 ecodistricts_clean_rast_Oct2026   560      225
# 1027 ecodistricts_clean_rast_Oct2026   383      206
# 1028 ecodistricts_clean_rast_Oct2026   411      203
# 1029 ecodistricts_clean_rast_Oct2026   543      199
# 1030 ecodistricts_clean_rast_Oct2026   566      199
# 1031 ecodistricts_clean_rast_Oct2026   550      189
# 1032 ecodistricts_clean_rast_Oct2026   542      164
# 1033 ecodistricts_clean_rast_Oct2026   597      152
# 1034 ecodistricts_clean_rast_Oct2026   978      149
# 1035 ecodistricts_clean_rast_Oct2026   956      128
# 1036 ecodistricts_clean_rast_Oct2026   552      126
# 1037 ecodistricts_clean_rast_Oct2026  1010      124
# 1038 ecodistricts_clean_rast_Oct2026   408      123
# 1039 ecodistricts_clean_rast_Oct2026  1009      121
# 1040 ecodistricts_clean_rast_Oct2026   378      118
# 1041 ecodistricts_clean_rast_Oct2026  1004      115
# 1042 ecodistricts_clean_rast_Oct2026   546      112
# 1043 ecodistricts_clean_rast_Oct2026   610      106
# 1044 ecodistricts_clean_rast_Oct2026   379      102
# 1045 ecodistricts_clean_rast_Oct2026   979      102
# 1046 ecodistricts_clean_rast_Oct2026   412       98
# 1047 ecodistricts_clean_rast_Oct2026  1008       94
# 1048 ecodistricts_clean_rast_Oct2026  1019       88
# 1049 ecodistricts_clean_rast_Oct2026   587       77
# 1050 ecodistricts_clean_rast_Oct2026   413       70
# 1051 ecodistricts_clean_rast_Oct2026   545       68
# 1052 ecodistricts_clean_rast_Oct2026   554       65
# 1053 ecodistricts_clean_rast_Oct2026   607       59
# 1054 ecodistricts_clean_rast_Oct2026   376       55
# 1055 ecodistricts_clean_rast_Oct2026   991       54
# 1056 ecodistricts_clean_rast_Oct2026   377       48
# 1057 ecodistricts_clean_rast_Oct2026   600       46
# 1058 ecodistricts_clean_rast_Oct2026  1011       46
# 1059 ecodistricts_clean_rast_Oct2026  1015       42
# 1060 ecodistricts_clean_rast_Oct2026   950       41
# 1061 ecodistricts_clean_rast_Oct2026   549       40
# 1062 ecodistricts_clean_rast_Oct2026   401       34
# 1063 ecodistricts_clean_rast_Oct2026   541       34
# 1064 ecodistricts_clean_rast_Oct2026   656       34
# 1065 ecodistricts_clean_rast_Oct2026   662       34
# 1066 ecodistricts_clean_rast_Oct2026   562       32
# 1067 ecodistricts_clean_rast_Oct2026   571       32
# 1068 ecodistricts_clean_rast_Oct2026   585       31
# 1069 ecodistricts_clean_rast_Oct2026   409       30
# 1070 ecodistricts_clean_rast_Oct2026   648       30
# 1071 ecodistricts_clean_rast_Oct2026   572       27
# 1072 ecodistricts_clean_rast_Oct2026   611       21
# 1073 ecodistricts_clean_rast_Oct2026   425       20
# 1074 ecodistricts_clean_rast_Oct2026   612       18
# 1075 ecodistricts_clean_rast_Oct2026   561       15
# 1076 ecodistricts_clean_rast_Oct2026   382       13
# 1077 ecodistricts_clean_rast_Oct2026   651       13
# 1078 ecodistricts_clean_rast_Oct2026   655       13
# 1079 ecodistricts_clean_rast_Oct2026   969       12
# 1080 ecodistricts_clean_rast_Oct2026   668       11
# 1081 ecodistricts_clean_rast_Oct2026  1001       10
# 1082 ecodistricts_clean_rast_Oct2026   410        9
# 1083 ecodistricts_clean_rast_Oct2026   583        6
# 1084 ecodistricts_clean_rast_Oct2026   609        5
# 1085 ecodistricts_clean_rast_Oct2026   951        5
# 1086 ecodistricts_clean_rast_Oct2026   988        5
# 1087 ecodistricts_clean_rast_Oct2026  1012        5
# 1088 ecodistricts_clean_rast_Oct2026   373        4
# 1089 ecodistricts_clean_rast_Oct2026   559        4
# 1090 ecodistricts_clean_rast_Oct2026   601        4
# 1091 ecodistricts_clean_rast_Oct2026   995        4
# 1092 ecodistricts_clean_rast_Oct2026   400        3
# 1093 ecodistricts_clean_rast_Oct2026   589        3
# 1094 ecodistricts_clean_rast_Oct2026   391        2
# 1095 ecodistricts_clean_rast_Oct2026   955        2
# 1096 ecodistricts_clean_rast_Oct2026   976        2
# 1097 ecodistricts_clean_rast_Oct2026   992        2
# 1098 ecodistricts_clean_rast_Oct2026   374        1
# 1099 ecodistricts_clean_rast_Oct2026   402        1
# 1100 ecodistricts_clean_rast_Oct2026   584        1
# 1101 ecodistricts_clean_rast_Oct2026   962        1
# 1102 ecodistricts_clean_rast_Oct2026   971        1

# Summary of reference point availability across analytical units
au_stats <- au_summary %>%
  group_by(au_type) %>%
  summarise(n_units = n(),
            total_points = sum(n_points),
            min_points = min(n_points),
            median_points = median(n_points),
            mean_points = mean(n_points),
            max_points = max(n_points),
            .groups = "drop")

print(au_stats)

# original (bad):
#   au_type                         n_units total_points min_points median_points mean_points max_points
# 1 ccs_aligned_class_sa_rast           783       799311          1           729       1021.      11824
# 2 ecodistricts_clean_rast_Oct2026     319       799372          1          1171       2506.      21098

# revised:
#   au_type                         n_units total_points min_points median_points mean_points max_points
# 1 ccs_aligned_class_sa_rast           783       799311          1           729       1021.      11824
# 2 ecodistricts_clean_rast_Oct2026     319       799372          1          1171       2506.      21098

# Reference class composition by analytical unit
au_class_summary <- au_long %>%
  filter(!is.na(au_id)) %>%
  count(au_type, au_id, LC_Class_N, name = "n") %>%
  group_by(au_type, au_id) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

# Number of distinct reference classes per analytical unit
au_class_diversity <- au_long %>%
  filter(!is.na(au_id)) %>%
  group_by(au_type, au_id) %>%
  summarise(n_points = n(),
            n_classes = n_distinct(LC_Class_N, na.rm = TRUE),
            .groups = "drop")

print(au_class_diversity, n = 30)

# Plot distribution of reference point counts across analytical units
p10 <- ggplot(au_summary, aes(x = n_points)) +
  geom_histogram(bins = 40, fill = "steelblue", color = "white") +
  facet_wrap(~au_type, scales = "free") +
  labs(x = "Reference points per analytical unit",
       y = "Number of analytical units",
       title = "Distribution of reference sampling across analytical units") +
  theme_minimal()

print(p10)

# Plot number of reference classes represented per analytical unit
p11 <- ggplot(au_class_diversity, aes(x = factor(n_classes))) +
  geom_bar(fill = "steelblue") +
  facet_wrap(~au_type, scales = "free_y") +
  labs(x = "Number of reference classes represented",
       y = "Number of analytical units",
       title = "Reference class diversity across analytical units") +
  theme_minimal()

print(p11)

# ============================================================
# 6. EXPORT SUMMARY TABLES
# ============================================================

summary_tables <- list(
  reference_classes = class_summary,
  reference_sources = source_summary,
  classes_by_source = class_by_source,
  reference_years = year_summary,
  classes_by_year = class_by_year,
  raster_coverage = raster_coverage,
  coverage_by_class = coverage_by_class,
  coverage_by_source = coverage_by_source,
  raster_class_distribution = raster_class_summary,
  raster_unique_values = raster_unique_values,
  reference_raster_relationships = class_raster_summary,
  raster_reference_composition = raster_reference_summary,
  analytical_unit_counts = au_summary,
  analytical_unit_stats = au_stats,
  analytical_unit_classes = au_class_summary,
  analytical_unit_class_diversity = au_class_diversity
)

out_dir <- file.path(pt_dir, "EDA_output_classSA")
iwalk(summary_tables, ~write_csv(.x, file.path(out_dir, paste0(.y, ".csv"))))

# ============================================================
# 7. EXPORT FIGURES
# ============================================================

plots <- list(
  reference_classes = p1,
  reference_sources = p2,
  classes_by_source = p3,
  collection_years = p4,
  raster_coverage = p5,
  coverage_by_class = p6,
  raster_class_distribution = p7,
  raster_by_reference_class = p8,
  reference_by_raster_class = p9,
  analytical_unit_counts = p10,
  analytical_unit_class_diversity = p11
)

iwalk(plots, ~ggsave(file.path(out_dir, paste0(.y, ".png")),
                     plot = .x, width = 12, height = 8, dpi = 300))

cat("EDA complete. Results saved to:", out_dir, "\n")

###################################################################################
############################# data exploration ####################################

# FILTERED FOR POINTS IN CCS IN TEMPERATE SCOPE

# ============================================================
# 1. REFERENCE DATA COMPOSITION
# ============================================================

# Reference class frequencies
class_summary_temp <- pts_temp %>%
  count(LC_Class_N, name = "n") %>%
  mutate(percent = 100 * n / sum(n)) %>%
  arrange(desc(n))

print(class_summary_temp)

#   LC_Class_N      n   percent
# 1      OTHER 669104 86.910619
# 2       TAME  57210  7.431067
# 3     NATIVE  43562  5.658314

# Reference source frequencies
source_summary_temp <- pts_temp %>%
  count(Source_ID, name = "n") %>%
  mutate(percent = 100 * n / sum(n)) %>%
  arrange(desc(n))

print(source_summary_temp)

#                  Source_ID      n     percent
# 1             AAFC_CI_2020 344964 44.80773527
# 2             AAFC_CI_2025 290924 37.78842307
# 3     AAFC_LUTS_Woody_2020  69632  9.04457341
# 4             AAFC_CI_2023  18077  2.34804046
# 5            OpenWater_pts   9136  1.18668461
# 6  AAFC_ACI_DU_Wetlands_Pr   7283  0.94599650
# 7       AAFC_PFRA_CP_Ortho   5479  0.71167305
# 8      AAFC_ACI_Field_2023   5213  0.67712203
# 9                 CFGA_NGI   4315  0.56047987
# 10          ACI_field_2024   3813  0.49527456
# 11          CFGA_UnknownYr   2245  0.29160540
# 12          AAFC_FieldData   2117  0.27497935
# 13   AAFC_BAREpts_Prairies   2080  0.27017338
# 14           SK_PLI_Native   2072  0.26913425
# 15              ORTHO_2025    877  0.11391445
# 16            AAFC_CI_2022    533  0.06923193
# 17     AAFC_ACI_Field_2025    455  0.05910043
# 18              ORTHO_2023    439  0.05702217
# 19          CFGA_Woody_pts    222  0.02883581

# Reference class composition by source
class_by_source_temp <- pts_temp %>%
  count(Source_ID, LC_Class_N, name = "n") %>%
  group_by(Source_ID) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

print(class_by_source_temp, n = Inf)

#   Source_ID               LC_Class_N      n percent
# 1 AAFC_ACI_DU_Wetlands_Pr OTHER        7283 100    
# 2 AAFC_ACI_Field_2023     OTHER        5213 100    
# 3 AAFC_ACI_Field_2025     NATIVE         69  15.2  
# 4 AAFC_ACI_Field_2025     OTHER         100  22.0  
# 5 AAFC_ACI_Field_2025     TAME          286  62.9  
# 6 AAFC_BAREpts_Prairies   OTHER        2080 100    
# 7 AAFC_CI_2020            NATIVE       1271   0.368
# 8 AAFC_CI_2020            OTHER      321046  93.1  
# 9 AAFC_CI_2020            TAME        22647   6.57 
# 10 AAFC_CI_2022            NATIVE        254  47.7  
# 11 AAFC_CI_2022            OTHER         279  52.3  
# 12 AAFC_CI_2023            NATIVE      18077 100    
# 13 AAFC_CI_2025            NATIVE      10587   3.64 
# 14 AAFC_CI_2025            OTHER      252067  86.6  
# 15 AAFC_CI_2025            TAME        28270   9.72 
# 16 AAFC_FieldData          NATIVE       2117 100    
# 17 AAFC_LUTS_Woody_2020    OTHER       69632 100    
# 18 AAFC_PFRA_CP_Ortho      NATIVE       5479 100    
# 19 ACI_field_2024          NATIVE        156   4.09 
# 20 ACI_field_2024          TAME         3657  95.9  
# 21 CFGA_NGI                NATIVE       3075  71.3  
# 22 CFGA_NGI                OTHER        1240  28.7  
# 23 CFGA_UnknownYr          NATIVE        148   6.59 
# 24 CFGA_UnknownYr          OTHER          62   2.76 
# 25 CFGA_UnknownYr          TAME         2035  90.6  
# 26 CFGA_Woody_pts          OTHER         222 100    
# 27 ORTHO_2023              NATIVE        115  26.2  
# 28 ORTHO_2023              OTHER         324  73.8  
# 29 ORTHO_2025              NATIVE        142  16.2  
# 30 ORTHO_2025              OTHER         420  47.9  
# 31 ORTHO_2025              TAME          315  35.9  
# 32 OpenWater_pts           OTHER        9136 100    
# 33 SK_PLI_Native           NATIVE       2072 100 

# Reference points by collection year
year_summary_temp <- pts_temp %>%
  count(Year_Colle, name = "n") %>%
  arrange(Year_Colle)

print(year_summary_temp)

# original (bad):
#   Year_Colle      n
# 1       2020 414609
# 2       2022   8038
# 3       2023  23729
# 4       2024   5885
# 5       2025 297722
# 6       9999  19893

# revised:
#   Year_Colle      n
# 1       2020 414609
# 2       2022   7759
# 3       2023  25846
# 4       2024   5885
# 5       2025 296858
# 6       9999  18919

# Reference class composition by year
class_by_year_temp <- pts_temp %>%
  count(Year_Colle, LC_Class_N, name = "n") %>%
  group_by(Year_Colle) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

print(class_by_year_temp)

# original (bad):
#   Year_Colle LC_Class_N      n percent
# 1       2020 NATIVE       1271   0.307
# 2       2020 OTHER      390678  94.2  
# 3       2020 TAME        22660   5.47 
# 4       2022 NATIVE        254   3.16 
# 5       2022 OTHER        7784  96.8  
# 6       2023 NATIVE      18192  76.7  
# 7       2023 OTHER        5537  23.3  
# 8       2024 NATIVE       2228  37.9  
# 9       2024 TAME         3657  62.1  
# 10       2025 NATIVE      16277   5.47 
# 11       2025 OTHER      252587  84.8  
# 12       2025 TAME        28858   9.69 
# 13       9999 NATIVE       5340  26.8  
# 14       9999 OTHER       12518  62.9  
# 15       9999 TAME         2035  10.2 

# revised:
#   Year_Colle LC_Class_N      n percent
# 1       2020 NATIVE       1271   0.307
# 2       2020 OTHER      390678  94.2  
# 3       2020 TAME        22660   5.47 
# 4       2022 NATIVE        254   3.27 
# 5       2022 OTHER        7505  96.7  
# 6       2023 NATIVE      20309  78.6  
# 7       2023 OTHER        5537  21.4  
# 8       2024 NATIVE       2228  37.9  
# 9       2024 TAME         3657  62.1  
# 10       2025 NATIVE      16135   5.44 
# 11       2025 OTHER      252167  84.9  
# 12       2025 TAME        28556   9.62 
# 13       9999 NATIVE       3365  17.8  
# 14       9999 OTHER       13217  69.9  
# 15       9999 TAME         2337  12.4  

# Plot class distribution
p1 <- ggplot(class_summary_temp,
             aes(x = reorder(LC_Class_N, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(x = "Reference class", y = "Number of points",
       title = "Reference class distribution") +
  theme_minimal()

print(p1)

# Plot source distribution
p2 <- ggplot(source_summary_temp,
             aes(x = reorder(Source_ID, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(x = "Reference source", y = "Number of points",
       title = "Reference points by source") +
  theme_minimal()

print(p2)

# Plot class composition by source
p3 <- ggplot(class_by_source_temp,
             aes(x = Source_ID, y = percent, fill = LC_Class_N)) +
  geom_col() +
  coord_flip() +
  labs(x = "Reference source", y = "Percentage of points",
       fill = "Reference class",
       title = "Reference class composition by source") +
  theme_minimal()

print(p3)

# Plot collection years
p4 <- ggplot(year_summary_temp,
             aes(x = factor(Year_Colle), y = n)) +
  geom_col(fill = "steelblue") +
  labs(x = "Collection year", y = "Number of points",
       title = "Reference points by collection year") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p4)

# ============================================================
# 2. RASTER COVERAGE
# ============================================================

# Overall raster coverage
raster_coverage_temp <- raster_long_temp %>%
  group_by(raster_type, raster) %>%
  summarise(n_total = n(),
            n_valid = sum(!is.na(raster_value)),
            n_missing = sum(is.na(raster_value)),
            percent_coverage = 100 * n_valid / n_total,
            .groups = "drop") %>%
  arrange(raster_type, desc(percent_coverage))

print(raster_coverage_temp, n = Inf)

#   raster_type raster                                         n_total n_valid n_missing percent_coverage
# 1 Binary      dw_reproj_algn_masked_binary                    769876  769876         0         100     
# 2 Binary      esri_reproj_algn_masked_binary                  769876  769876         0         100     
# 3 Binary      nalcms_reproj_algn_binary_noshrub_masked        769876  769875         1         100.0   
# 4 Binary      luts30_reproj_algn_binary_masked_croplandasta~  769876  769873         3         100.0   
# 5 Binary      glc_reproj_algn_binary_noshrub_masked           769876  769844        32         100.0   
# 6 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshr~  769876  769830        46         100.0   
# 7 Binary      cfga_ngi_merged_reproj_algn_binary              769876  714740     55136          92.8   
# 8 Binary      pudl_reclass_reproj_algn_binary_noshrub         769876  693936     75940          90.1   
# 9 Binary      cgr_reproj_algn_binary_masked                   769876  602068    167808          78.2   
# 10 Binary      sk_pli_merged_reproj_algn_binary_noshrub        769876  346540    423336          45.0   
# 11 Binary      hfi_reproj_algn_binary_gte2015                  769876    1002    768874           0.130 
# 12 Binary      gcc_reproj_algn_binary                          769876     373    769503           0.0484
# 13 Triclass    luts10_reproj_algn_natvtam_masked_croplandast~  769876  769874         2         100.0   
# 14 Triclass    luts30_reproj_algn_natvtam_masked_croplandast~  769876  769873         3         100.0   
# 15 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_nosh~  769876  769830        46         100.0   
# 16 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_nosh~  769876  769492       384         100.0   
# 17 Triclass    eccc_reclass_reproj_algn_natvtam_masked         769876  752188     17688          97.7   
# 18 Triclass    gpw_reproj_algn_natvtam_noshrub_masked          769876  723758     46118          94.0   
# 19 Triclass    cnvc_algn_mask_natvtam_Dec2026                  769876  695812     74064          90.4   
# 20 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub        769876  693936     75940          90.1   
# 21 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good        769876  606200    163676          78.7   
# 22 Triclass    cgr_reproj_algn_natvtam_masked                  769876  602068    167808          78.2   
# 23 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub       769876  346540    423336          45.0   
# 24 Triclass    pglc_reproj_algn_natvtam                        769876  344100    425776          44.7   
# 25 Triclass    mb_mgi_reproj_algn_natvtam_noshrub              769876  124930    644946          16.2   
# 26 Triclass    plvi_reproj_algn_natvtam_gte2015                769876   21668    748208           2.81

# Raster coverage by reference class
coverage_by_class_temp <- raster_long_temp %>%
  group_by(raster_type, raster, LC_Class_N) %>%
  summarise(n_total = n(),
            n_valid = sum(!is.na(raster_value)),
            percent_coverage = 100 * n_valid / n_total,
            .groups = "drop")

print(coverage_by_class_temp, n = Inf)

# Raster coverage by reference source
coverage_by_source_temp <- raster_long_temp %>%
  group_by(raster_type, raster, Source_ID) %>%
  summarise(n_total = n(),
            n_valid = sum(!is.na(raster_value)),
            percent_coverage = 100 * n_valid / n_total,
            .groups = "drop")

print(coverage_by_source_temp, n = Inf)


# Plot overall raster coverage
p5 <- ggplot(raster_coverage_temp,
             aes(x = reorder(raster, percent_coverage),
                 y = percent_coverage, fill = raster_type)) +
  geom_col() +
  coord_flip() +
  labs(x = "Raster", y = "Reference points with valid values (%)",
       fill = "Raster type",
       title = "Raster coverage at reference locations") +
  theme_minimal()

print(p5)

# Plot coverage by reference class
p6 <- ggplot(coverage_by_class_temp,
             aes(x = raster, y = LC_Class_N, fill = percent_coverage)) +
  geom_tile() +
  facet_grid(~raster_type, scales = "free_x", space = "free_x") +
  scale_fill_viridis_c(limits = c(0, 100)) +
  labs(x = "Raster", y = "Reference class",
       fill = "Coverage (%)",
       title = "Raster coverage by reference class") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

print(p6)

# ============================================================
# 3. RASTER CLASSIFICATION DISTRIBUTIONS
# ============================================================

# Frequency of each raster value
raster_class_summary_temp <- raster_long_temp %>%
  filter(!is.na(raster_value)) %>%
  count(raster_type, raster, raster_value, name = "n") %>%
  group_by(raster) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

print(raster_class_summary_temp, n = Inf)

#   raster_type raster                                           raster_value      n percent
# 1 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshrub             0 672305  87.3  
# 2 Binary      aafc_aci_2025_merged_reproj_algn_binary_noshrub             1  97525  12.7  
# 3 Binary      cfga_ngi_merged_reproj_algn_binary                          0 568667  79.6  
# 4 Binary      cfga_ngi_merged_reproj_algn_binary                          1 146073  20.4  
# 5 Binary      cgr_reproj_algn_binary_masked                               0 515454  85.6  
# 6 Binary      cgr_reproj_algn_binary_masked                               1  86614  14.4  
# 7 Binary      dw_reproj_algn_masked_binary                                0 659964  85.7  
# 8 Binary      dw_reproj_algn_masked_binary                                1 109912  14.3  
# 9 Binary      esri_reproj_algn_masked_binary                              0 649798  84.4  
# 10 Binary      esri_reproj_algn_masked_binary                              1 120078  15.6  
# 11 Binary      gcc_reproj_algn_binary                                      0      1   0.268
# 12 Binary      gcc_reproj_algn_binary                                      1    372  99.7  
# 13 Binary      glc_reproj_algn_binary_noshrub_masked                       0 682445  88.6  
# 14 Binary      glc_reproj_algn_binary_noshrub_masked                       1  87399  11.4  
# 15 Binary      hfi_reproj_algn_binary_gte2015                              1   1002 100    
# 16 Binary      luts30_reproj_algn_binary_masked_croplandastame             0 634355  82.4  
# 17 Binary      luts30_reproj_algn_binary_masked_croplandastame             1 135518  17.6  
# 18 Binary      nalcms_reproj_algn_binary_noshrub_masked                    0 707116  91.8  
# 19 Binary      nalcms_reproj_algn_binary_noshrub_masked                    1  62759   8.15 
# 20 Binary      pudl_reclass_reproj_algn_binary_noshrub                     0 649088  93.5  
# 21 Binary      pudl_reclass_reproj_algn_binary_noshrub                     1  44848   6.46 
# 22 Binary      sk_pli_merged_reproj_algn_binary_noshrub                    0 291793  84.2  
# 23 Binary      sk_pli_merged_reproj_algn_binary_noshrub                    1  54747  15.8  
# 24 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub            0 671428  87.3  
# 25 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub            1  41444   5.39 
# 26 Triclass    aafc_aci_2024_merged_reproj_algn_natvtam_noshrub            2  56620   7.36 
# 27 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub            0 672305  87.3  
# 28 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub            1  38976   5.06 
# 29 Triclass    aafc_aci_2025_merged_reproj_algn_natvtam_noshrub            2  58549   7.61 
# 30 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good                    0 460132  75.9  
# 31 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good                    1  83845  13.8  
# 32 Triclass    cfga_ngi_merged_reproj_algn_natvtam_good                    2  62223  10.3  
# 33 Triclass    cgr_reproj_algn_natvtam_masked                              0 515454  85.6  
# 34 Triclass    cgr_reproj_algn_natvtam_masked                              1  10990   1.83 
# 35 Triclass    cgr_reproj_algn_natvtam_masked                              2  75624  12.6  
# 36 Triclass    cnvc_algn_mask_natvtam_Dec2026                              0 525536  75.5  
# 37 Triclass    cnvc_algn_mask_natvtam_Dec2026                              1 117135  16.8  
# 38 Triclass    cnvc_algn_mask_natvtam_Dec2026                              2  53141   7.64 
# 39 Triclass    eccc_reclass_reproj_algn_natvtam_masked                     0 656979  87.3  
# 40 Triclass    eccc_reclass_reproj_algn_natvtam_masked                     1  57467   7.64 
# 41 Triclass    eccc_reclass_reproj_algn_natvtam_masked                     2  37742   5.02 
# 42 Triclass    gpw_reproj_algn_natvtam_noshrub_masked                      0 599166  82.8  
# 43 Triclass    gpw_reproj_algn_natvtam_noshrub_masked                      1  40250   5.56 
# 44 Triclass    gpw_reproj_algn_natvtam_noshrub_masked                      2  84342  11.7  
# 45 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame            0 637842  82.9  
# 46 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame            1  86195  11.2  
# 47 Triclass    luts10_reproj_algn_natvtam_masked_croplandastame            2  45837   5.95 
# 48 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame            0 634355  82.4  
# 49 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame            1  87529  11.4  
# 50 Triclass    luts30_reproj_algn_natvtam_masked_croplandastame            2  47989   6.23 
# 51 Triclass    mb_mgi_reproj_algn_natvtam_noshrub                          0 114297  91.5  
# 52 Triclass    mb_mgi_reproj_algn_natvtam_noshrub                          1   6356   5.09 
# 53 Triclass    mb_mgi_reproj_algn_natvtam_noshrub                          2   4277   3.42 
# 54 Triclass    pglc_reproj_algn_natvtam                                    0 280351  81.5  
# 55 Triclass    pglc_reproj_algn_natvtam                                    1  34666  10.1  
# 56 Triclass    pglc_reproj_algn_natvtam                                    2  29083   8.45 
# 57 Triclass    plvi_reproj_algn_natvtam_gte2015                            0  19369  89.4  
# 58 Triclass    plvi_reproj_algn_natvtam_gte2015                            1   2015   9.30 
# 59 Triclass    plvi_reproj_algn_natvtam_gte2015                            2    284   1.31 
# 60 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub                    0 649088  93.5  
# 61 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub                    1   9547   1.38 
# 62 Triclass    pudl_reclass_reproj_algn_natvtam_noshrub                    2  35301   5.09 
# 63 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub                   0 291793  84.2  
# 64 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub                   1  22251   6.42 
# 65 Triclass    sk_pli_merged_reproj_algn_natvtam_noshrub                   2  32496   9.38  

# Number of distinct classes in each raster
raster_unique_values_temp <- raster_long_temp %>%
  group_by(raster_type, raster) %>%
  summarise(n_unique = n_distinct(raster_value, na.rm = TRUE),
            values = paste(sort(unique(na.omit(raster_value))),
                           collapse = ", "),
            .groups = "drop")

print(raster_unique_values_temp, n = Inf)

# Plot raster class distributions
p7 <- ggplot(raster_class_summary_temp,
             aes(x = factor(raster_value), y = percent,
                 fill = factor(raster_value))) +
  geom_col() +
  facet_wrap(~raster, scales = "free_x") +
  labs(x = "Raster class code", y = "Percentage of valid points",
       fill = "Raster value",
       title = "Distribution of raster classifications") +
  theme_minimal()

print(p7)

# ============================================================
# 4. REFERENCE-RASTER RELATIONSHIPS
# ============================================================

# Cross-tabulation of reference class and raster class
class_raster_summary_temp <- raster_long_temp %>%
  filter(!is.na(raster_value), !is.na(LC_Class_N)) %>%
  count(raster_type, raster, LC_Class_N, raster_value, name = "n") %>%
  group_by(raster, LC_Class_N) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

print(class_raster_summary_temp, n = Inf)

# Plot raster classifications within each reference class
p8 <- ggplot(class_raster_summary_temp,
             aes(x = LC_Class_N, y = percent,
                 fill = factor(raster_value))) +
  geom_col() +
  facet_wrap(~raster) +
  labs(x = "Reference class", y = "Percentage of valid points",
       fill = "Raster class",
       title = "Raster classifications by reference class") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p8)

# Reference class composition within each raster class
raster_reference_summary_temp <- raster_long_temp %>%
  filter(!is.na(raster_value), !is.na(LC_Class_N)) %>%
  count(raster_type, raster, raster_value, LC_Class_N, name = "n") %>%
  group_by(raster, raster_value) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

# Plot reference composition of raster classes
p9 <- ggplot(raster_reference_summary_temp,
             aes(x = factor(raster_value), y = percent,
                 fill = LC_Class_N)) +
  geom_col() +
  facet_wrap(~raster, scales = "free_x") +
  labs(x = "Raster class", y = "Reference class composition (%)",
       fill = "Reference class",
       title = "Reference composition within raster classes") +
  theme_minimal()

print(p9)

# ============================================================
# 5. SPATIAL COVERAGE BY ANALYTICAL UNIT
# ============================================================

au_cols <- names(pts)[50:51]

# Summarize points within each analytical unit
au_long_temp <- pts_temp %>%
  select(all_of(ref_cols), all_of(au_cols)) %>%
  pivot_longer(all_of(au_cols),
               names_to = "au_type", values_to = "au_id")

# Number of points per analytical unit
au_summary_temp <- au_long_temp %>%
  filter(!is.na(au_id)) %>%
  count(au_type, au_id, name = "n_points") %>%
  arrange(au_type, desc(n_points))

print(au_summary_temp, n = Inf)

# Summary of reference point availability across analytical units
au_stats_temp <- au_summary_temp %>%
  group_by(au_type) %>%
  summarise(n_units = n(),
            total_points = sum(n_points),
            min_points = min(n_points),
            median_points = median(n_points),
            mean_points = mean(n_points),
            max_points = max(n_points),
            .groups = "drop")

print(au_stats_temp)

#   au_type                         n_units total_points min_points median_points mean_points max_points
# 1 ccsuid                              723       769876          1           845       1065.      11824
# 2 ecodistricts_clean_rast_Oct2026     304       769871          1          1204       2532.      21098

# Identify analytical units with only one point
au_summary_temp %>%
  filter(n_points == 1) %>%
  arrange(au_type, au_id)

#   au_type                           au_id n_points
# 1 ccsuid                          3501005        1
# 2 ccsuid                          3523017        1
# 3 ccsuid                          3525005        1
# 4 ccsuid                          3526028        1
# 5 ccsuid                          3532045        1
# 6 ccsuid                          3537028        1
# 7 ccsuid                          3548094        1
# 8 ccsuid                          3549019        1
# 9 ccsuid                          3549096        1
# 10 ccsuid                          3551017        1
# 11 ccsuid                          3551027        1
# 12 ccsuid                          5933060        1
# 13 ccsuid                          5933070        1
# 14 ccsuid                          5937022        1
# 15 ccsuid                          5955023        1
# 16 ecodistricts_clean_rast_Oct2026     374        1
# 17 ecodistricts_clean_rast_Oct2026     402        1
# 18 ecodistricts_clean_rast_Oct2026     584        1

# Reference class composition by analytical unit
au_class_summary_temp <- au_long_temp %>%
  filter(!is.na(au_id)) %>%
  count(au_type, au_id, LC_Class_N, name = "n") %>%
  group_by(au_type, au_id) %>%
  mutate(percent = 100 * n / sum(n)) %>%
  ungroup()

# Number of distinct reference classes per analytical unit
au_class_diversity_temp <- au_long_temp %>%
  filter(!is.na(au_id)) %>%
  group_by(au_type, au_id) %>%
  summarise(n_points = n(),
            n_classes = n_distinct(LC_Class_N, na.rm = TRUE),
            .groups = "drop")

print(au_class_diversity_temp, n = 30)

# Plot distribution of reference point counts across analytical units
p10 <- ggplot(au_summary_temp, aes(x = n_points)) +
  geom_histogram(bins = 40, fill = "steelblue", color = "white") +
  facet_wrap(~au_type, scales = "free") +
  labs(x = "Reference points per analytical unit",
       y = "Number of analytical units",
       title = "Distribution of reference sampling across analytical units") +
  theme_minimal()

print(p10)

# Plot number of reference classes represented per analytical unit
p11 <- ggplot(au_class_diversity_temp, aes(x = factor(n_classes))) +
  geom_bar(fill = "steelblue") +
  facet_wrap(~au_type, scales = "free_y") +
  labs(x = "Number of reference classes represented",
       y = "Number of analytical units",
       title = "Reference class diversity across analytical units") +
  theme_minimal()

print(p11)

# ============================================================
# 6. EXPORT SUMMARY TABLES
# ============================================================

summary_tables_temp <- list(
  reference_classes = class_summary_temp,
  reference_sources = source_summary_temp,
  classes_by_source = class_by_source_temp,
  reference_years = year_summary_temp,
  classes_by_year = class_by_year_temp,
  raster_coverage = raster_coverage_temp,
  coverage_by_class = coverage_by_class_temp,
  coverage_by_source = coverage_by_source_temp,
  raster_class_distribution = raster_class_summary_temp,
  raster_unique_values = raster_unique_values_temp,
  reference_raster_relationships = class_raster_summary_temp,
  raster_reference_composition = raster_reference_summary_temp,
  analytical_unit_counts = au_summary_temp,
  analytical_unit_stats = au_stats_temp,
  analytical_unit_classes = au_class_summary_temp,
  analytical_unit_class_diversity = au_class_diversity_temp
)

out_dir <- file.path(pt_dir, "EDA_output_tempscope")
iwalk(summary_tables_temp, ~write_csv(.x, file.path(out_dir, paste0(.y, ".csv"))))

# ============================================================
# 7. EXPORT FIGURES
# ============================================================

plots_temp <- list(
  reference_classes = p1,
  reference_sources = p2,
  classes_by_source = p3,
  collection_years = p4,
  raster_coverage = p5,
  coverage_by_class = p6,
  raster_class_distribution = p7,
  raster_by_reference_class = p8,
  reference_by_raster_class = p9,
  analytical_unit_counts = p10,
  analytical_unit_class_diversity = p11
)

iwalk(plots_temp, ~ggsave(file.path(out_dir, paste0(.y, ".png")),
                     plot = .x, width = 12, height = 8, dpi = 300))

cat("EDA complete. Results saved to:", out_dir, "\n")

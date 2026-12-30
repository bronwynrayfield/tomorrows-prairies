
#############################################################################
##        PREPROCESSING: SPATIAL AGREEMENT (BINARY AND TRICLASS)           ##
#############################################################################

##----------------------- Alison Long - Dec 2026 -------------------------

# STEP 7: Clean ecodistricts in v3 of crop insurance-derived groundtruth point
#         datasets from AAFC.

# ----------------------------
# 1) Setup
# ----------------------------

# load packages
library(readxl)
library(readr)
library(tidyverse)

# ----------------------------
# 2) File paths 
# ----------------------------

points_path <- "R:/CanadianGrasslands/WG_Classification/processed/groundtruthed_data_points/new_dataset_from_EL_Dec2026/point_raster_extract_v3.csv"
#nt_points_excel_path <- "R:/CanadianGrasslands/WG_Classification/processed/groundtruthed_data_points/ci_derived/point_raster_extract_v2_native_v_tame_withaci2025.xlsx"
#metadata_csv_path <- "R:/CanadianGrasslands/WG_Classification/github/tomorrows-prairies/processeddatasets/Grass/metadata_full_extent_binary_pli_sep_noplow.csv"

out_dir     <- "R:/CanadianGrasslands/WG_Classification/processed/groundtruthed_data_points/new_dataset_from_EL_Dec2026"
ccs_dir     <- "R:/CanadianGrasslands/processeddatasets/boundaries/census-consolidated-subdivisions"
ecodist_dir <- "R:/CanadianGrasslands/processeddatasets/boundaries/national-ecological-framework-for-canada"

ccs        <- read.csv(file.path(ccs_dir, "ccs_aligned_class_sa_rast_lookup_Dec2026_BAD.csv"))
ccs_lookup <- read.csv(file.path(ccs_dir, "ccs_lookup_table_percentoverlap_Dec2026_BAD.csv"))

ecodist_lookup <- read_excel(file.path (ecodist_dir, "ecodistricts_clean_aligned_Oct2026_classSA_ExportTable1_TableToExcel.xlsx"))

# ----------------------------
# 3) Load points and normalize basic fields
# ----------------------------
points <- read.csv(points_path)

names(points)
str(points)
unique(points$LC_Class_N)
unique(points$Source_ID)

# add point ID column
points <- points %>%
  mutate(Point_ID = row_number())

# Rename columns
points2 <- points %>%
  rename(
    Pt_ID_O    = Point_ID,
    Sorc_ID  = Source_ID,
    Yer_Cll  = Year_Colle,
    LC_Cl_O  = LC_Class_O,
    LC_Cl_N  = LC_Class_N,
    Ecds_ID  = ecodistricts_clean_rast_Oct2026)
    #CCS_ID   = ccs_aligned_class_sa_rast)
    #Provinc  = PROV,
    #Ecrgn_n  = ecoreg,
    # aci2024  = aafc_aci_merged_reproj_algn_binary_noshrub,
    # aci2025  = aafc_aci_2025_merged_reproj_algn_binary_noshrub,
    # luts10   = luts10_reproj_algn_binary_masked,
    # luts30   = luts30_reproj_algn_binary_masked,
    # cec      = nalcms_reproj_algn_binary_noshrub_masked,
    # ngi      = cfga_ngi_merged_reproj_algn_binary,
    # cgr      = cgr_reproj_algn_binary_masked, 
    # eccc     = eccc_reclass_reproj_algn_binary_masked,
    # esa      = esa_reproj_algn_binary_noshrub_masked,
    # glc      = glc_reproj_algn_binary_noshrub_masked,
    # cnvc     = cnvc_algn_binary_masked,
    # lcc      = lcc_reproj_algn_binary_noshrub_masked,
    # pudl     = pudl_reclass_reproj_algn_binary_noshrub, 
    # pli_ap   = sk_pli_ap_reproj_algn_binary_noshrub,
    # pli_cu   = sk_pli_cu_reproj_algn_binary_noshrub,
    # pli_mg   = sk_pli_mg_reproj_algn_binary_noshrub,
    # pli_mm   = sk_pli_mm_reproj_algn_binary_noshrub,
    # lcr      = lcr_reproj_algn_binary_masked,
    # gpw      = gpw_reproj_algn_binary_noshrub_masked,
    # plvi     = plvi_reproj_algn_binary_gte2015,
    # hfi      = hfi_reproj_algn_binary_gte2015,
    # gcc      = gcc_reproj_algn_binary,
    # dw       = dw_reproj_algn_masked_binary,
    # esri     = esri_reproj_algn_masked_binary,
    # mgi      = mb_mgi_reproj_algn_binary_noshrub,
    # pglc     = pglc_reproj_algn_binary,
    # plow     = plow_reproj_algn_intact_masked)

str(points2)

# points where ecodistrict is NA
points2 %>%
  filter(is.na(Ecds_ID)) %>%
  select(1:4, (ncol(.)-2):ncol(.)) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

#   Sorc_ID             Yer_Cll LC_Cl_O LC_Cl_N ccs_aligned_class_sa_rast Ecds_ID Pt_ID_O
# 1 AAFC_ACI_Field_2023    2023 CROP    OTHER                         165      NA    8903
# 2 AAFC_ACI_Field_2023    2023 CROP    OTHER                         165      NA    8904
# 3 AAFC_ACI_Field_2023    2023 CROP    OTHER                         165      NA    8905
# 4 AAFC_ACI_Field_2023    2023 CROP    OTHER                         165      NA    8907
# 5 AAFC_ACI_Field_2023    2023 CROP    OTHER                         165      NA    8908

# points where CCS is NA - outside of temperate scope or along southern border
points2 %>%
  filter(is.na(ccs_aligned_class_sa_rast)) %>%
  select(1:4, (ncol(.)-2):ncol(.)) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

#   Sorc_ID                 Yer_Cll LC_Cl_O LC_Cl_N ccs_aligned_class_sa_rast Ecds_ID Pt_ID_O
# 1 ACI_field_2024             2024 TAME    TAME                           NA     541    1121
# 2 ACI_field_2024             2024 TAME    TAME                           NA     543    1284
# 3 ACI_field_2024             2024 TAME    TAME                           NA     543    1285
# 4 ACI_field_2024             2024 TAME    TAME                           NA     425    2033
# 5 ACI_field_2024             2024 TAME    TAME                           NA     425    2034
# 6 ACI_field_2024             2024 TAME    TAME                           NA     425    2035
# 7 ACI_field_2024             2024 TAME    TAME                           NA     425    2036
# 8 ACI_field_2024             2024 TAME    TAME                           NA     425    2037
# 9 ACI_field_2024             2024 TAME    TAME                           NA     425    2038
# 10 ACI_field_2024             2024 TAME    TAME                           NA     425    2039
# 11 ACI_field_2024             2024 TAME    TAME                           NA     425    2040
# 12 ACI_field_2024             2024 TAME    TAME                           NA     425    2041
# 13 ACI_field_2024             2024 TAME    TAME                           NA     425    2042
# 14 ACI_field_2024             2024 TAME    TAME                           NA     425    2043
# 15 ACI_field_2024             2024 TAME    TAME                           NA     425    2044
# 16 ACI_field_2024             2024 TAME    TAME                           NA     425    2045
# 17 ACI_field_2024             2024 TAME    TAME                           NA     425    2046
# 18 ACI_field_2024             2024 TAME    TAME                           NA     425    2047
# 19 ACI_field_2024             2024 TAME    TAME                           NA     425    2048
# 20 ACI_field_2024             2024 TAME    TAME                           NA     425    2049
# 21 ACI_field_2024             2024 TAME    TAME                           NA     425    2050
# 22 ACI_field_2024             2024 TAME    TAME                           NA     425    2051
# 23 ACI_field_2024             2024 TAME    TAME                           NA     425    2052
# 24 ACI_field_2024             2024 TAME    TAME                           NA     381    2307
# 25 ACI_field_2024             2024 TAME    TAME                           NA     381    2308
# 26 ACI_field_2024             2024 TAME    TAME                           NA     381    2309
# 27 ACI_field_2024             2024 TAME    TAME                           NA     381    2310
# 28 ACI_field_2024             2024 TAME    TAME                           NA     381    2311
# 29 ACI_field_2024             2024 TAME    TAME                           NA     381    2312
# 30 ACI_field_2024             2024 TAME    TAME                           NA     381    2319
# 31 ACI_field_2024             2024 TAME    TAME                           NA     381    2321
# 32 ACI_field_2024             2024 TAME    TAME                           NA     381    2322
# 33 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     959    4198
# 34 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     959    4296
# 35 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     959    4297
# 36 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     956    4564
# 37 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     956    4660
# 38 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     959    4703
# 39 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     959    4806
# 40 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     959    4807
# 41 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     956    4852
# 42 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     956    5047
# 43 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     959    5097
# 44 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     959    5098
# 45 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     959    5099
# 46 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     956    5235
# 47 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     959    5385
# 48 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     959    5386
# 49 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     541    6003
# 50 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     543    6982
# 51 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     381    7043
# 52 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     381    7045
# 53 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     381    7046
# 54 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     381    7047
# 55 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     381    7049
# 56 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     381    7050
# 57 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     381    7101
# 58 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     543    8762
# 59 AAFC_ACI_Field_2023        2023 CROP    OTHER                          NA     381    8796
# 60 AAFC_LUTS_Woody_2020       2020 WOODY   OTHER                          NA     855  193533
# 61 AAFC_ACI_DU_Wetlands_Pr    2022 WETLAND OTHER                          NA     855  269878
# 62 CFGA_UnknownYr             9999 NATIVE  NATIVE                         NA     796  299897
# 63 AAFC_CI_2020               2020 CROP    OTHER                          NA     765  560720
# 64 AAFC_CI_2020               2020 CROP    OTHER                          NA     765  560721
# 65 AAFC_CI_2020               2020 TAME    TAME                           NA     835  626593
# 66 AAFC_CI_2025               2025 CROP    OTHER                          NA     765  660730

# filter out rows where CCS or ecodistrict ID is NA
points3 <- points2 %>%
  filter(!is.na(ccs_aligned_class_sa_rast) & !is.na(Ecds_ID))

# ----------------------------
# 4) Correct CCSUID via lookup
# ----------------------------

# load CCS lookup file
str(ccs)

# Add CCSUID to points using the CCS lookup table
points4 <- points3 %>%
  left_join(ccs %>% select(ID, CCSUID),
            by = c("ccs_aligned_class_sa_rast" = "ID"),
            relationship = "many-to-one") %>%
  rename(CCS_ID = CCSUID)

# Check for unmatched IDs - 0
points4 %>%
  filter(!is.na(ccs_aligned_class_sa_rast), is.na(CCS_ID)) %>%
  count(ccs_aligned_class_sa_rast)

# ----------------------------
# 5) Add CARs and provinces via lookup
# ----------------------------

str(ccs_lookup)
str(points3)

# check that CCSUID is unique
ccs_lookup %>%
  count(CCSUID) %>%
  filter(n > 1)

# join
points5 <- points4 %>%
  left_join(
    ccs_lookup %>% select(CCSUID, CAR_ID = CARUID, prov_ID = PRUID),
    by = c("CCS_ID" = "CCSUID")
  )

# check for unmatched IDs 
points5 %>%
  filter(is.na(CAR_ID) | is.na(prov_ID)) %>%
  count(CCS_ID, sort = TRUE)

points5 %>%
  filter(is.na(CAR_ID) | is.na(prov_ID)) %>%
  count(ccs_aligned_class_sa_rast, sort = TRUE) %>%
  as_tibble() %>%
  print(n = Inf)

# print rows where CCS ID is NA 
points5 %>%
  filter(is.na(CAR_ID) | is.na(prov_ID)) %>%
  select(1:4, (ncol(.)-5):ncol(.)) %>%
  as_tibble() %>%
  print(n = Inf, width = Inf)

points5 <- points5 %>%
  rename(ccs = ccs_aligned_class_sa_rast)

# ----------------------------
# 6) Add ecoregions and ecoprovinces via lookup
# ----------------------------

str(ecodist_lookup)

# check that ecodistrict ID is unique
ecodist_lookup %>%
  count(ECODISTRICT_ID) %>%
  filter(n > 1)

# join
points6 <- points5 %>%
  left_join(
    ecodist_lookup %>% select(ECODISTRICT_ID, ecoreg_ID = ECOREGION_ID, 
                              ecoprov_ID = ECOPROVINCE_ID, ecozon_ID = ECOZONE_ID),
    by = c("Ecds_ID" = "ECODISTRICT_ID")
  )

# ----------------------------
# 7) Check hierarchical nesting
# ----------------------------
# Get mapping (one row per ecodistrict)
ecodist_to_regions <- points6 %>%
  distinct(Ecds_ID, ecoreg_ID)

# Check whether an ecodistrict belongs to multiple ecoregions
ecodist_to_regions %>%
  count(Ecds_ID) %>%
  filter(n > 1)

points6 %>%
  distinct(Ecds_ID, ecoreg_ID) %>%
  filter(Ecds_ID %in%
           (points6 %>%
              distinct(Ecds_ID, ecoreg_ID) %>%
              count(Ecds_ID) %>%
              filter(n > 1) %>%
              pull(Ecds_ID)))

# Get mapping (one row per ecodistrict)
ecodist_to_ecoprov <- points6 %>%
  distinct(Ecds_ID, ecoprov_ID)

# Check whether an ecodistrict belongs to multiple ecoprovinces
ecodist_to_ecoprov %>%
  count(Ecds_ID) %>%
  filter(n > 1)

# Get mapping (one row per ecodistrict)
ecodist_to_ecozon <- points6 %>%
  distinct(Ecds_ID, ecozon_ID)

# Check whether an ecodistrict belongs to multiple ecozones
ecodist_to_ecozon %>%
  count(Ecds_ID) %>%
  filter(n > 1)

# Get mapping (one row per ccs)
ccs_to_car <- points6 %>%
  distinct(CCS_ID, CAR_ID)

# Check whether a ccs belongs to multiple car
ccs_to_car %>%
  count(CCS_ID) %>%
  filter(n > 1)

# Get mapping (one row per ccs)
ccs_to_prov <- points6 %>%
  distinct(CCS_ID, prov_ID)

# Check whether a ccs belongs to multiple provinces
ccs_to_prov %>%
  count(CCS_ID) %>%
  filter(n > 1)

# ----------------------------
# 8) Split into binary and triclass
# ----------------------------

pts.bin <- points6 %>%
  select(1:4, contains("binary"), (ncol(.)-8):ncol(.))

pts.nt <- points6 %>%
  select(1:4, contains("natvtam"), (ncol(.)-8):ncol(.))

# ----------------------------
# 9) Standardize raster names
# ----------------------------

names(pts.bin)

# Rename columns
pts.bin <- pts.bin %>%
  rename(
    aci2024  = aafc_aci_2024_merged_reproj_algn_binary_noshrub,
    aci2025  = aafc_aci_2025_merged_reproj_algn_binary_noshrub,
    luts10   = luts10_reproj_algn_binary_masked_croplandastame,
    luts30   = luts30_reproj_algn_binary_masked_croplandastame,
    cec      = nalcms_reproj_algn_binary_noshrub_masked,
    ngi      = cfga_ngi_merged_reproj_algn_binary,
    cgr      = cgr_reproj_algn_binary_masked,
    eccc     = eccc_reclass_reproj_algn_binary_masked,
    esa      = esa_reproj_algn_binary_noshrub_masked,
    glc      = glc_reproj_algn_binary_noshrub_masked,
    cnvc     = cnvc_algn_mask_binary_Dec2026,
    lcc      = lcc_reproj_algn_binary_noshrub_masked,
    pudl     = pudl_reclass_reproj_algn_binary_noshrub,
    pli_ap   = sk_pli_ap_reproj_algn_binary_noshrub,
    pli_cu   = sk_pli_cu_reproj_algn_binary_noshrub,
    pli_mg   = sk_pli_mg_reproj_algn_binary_noshrub,
    pli_mm   = sk_pli_mm_reproj_algn_binary_noshrub,
    lcr      = lcr_reproj_algn_binary_masked,
    gpw      = gpw_reproj_algn_binary_noshrub_masked,
    plvi     = plvi_reproj_algn_binary_gte2015,
    hfi      = hfi_reproj_algn_binary_gte2015,
    gcc      = gcc_reproj_algn_binary,
    dw       = dw_reproj_algn_masked_binary,
    esri     = esri_reproj_algn_masked_binary,
    mgi      = mb_mgi_reproj_algn_binary_noshrub,
    pglc     = pglc_reproj_algn_binary)
    #plow     = plow_reproj_algn_intact_masked)

names(pts.bin)

names(pts.nt)

pts.nt <- pts.nt %>%
  rename(
    aci2024  = aafc_aci_2024_merged_reproj_algn_natvtam_noshrub,
    aci2025  = aafc_aci_2025_merged_reproj_algn_natvtam_noshrub,
    luts10   = luts10_reproj_algn_natvtam_masked_croplandastame,
    luts30   = luts30_reproj_algn_natvtam_masked_croplandastame,
    ngi      = cfga_ngi_merged_reproj_algn_natvtam_good,
    cgr      = cgr_reproj_algn_natvtam_masked, 
    eccc     = eccc_reclass_reproj_algn_natvtam_masked,
    cnvc     = cnvc_algn_mask_natvtam_Dec2026,
    pudl     = pudl_reclass_reproj_algn_natvtam_noshrub, 
    pli_ap   = sk_pli_ap_reproj_algn_natvtam_noshrub,
    pli_cu   = sk_pli_cu_reproj_algn_natvtam_noshrub,
    pli_mg   = sk_pli_mg_reproj_algn_natvtam_noshrub,
    pli_mm   = sk_pli_mm_reproj_algn_natvtam_noshrub,
    gpw      = gpw_reproj_algn_natvtam_noshrub_masked,
    plvi     = plvi_reproj_algn_natvtam_gte2015,
    #hfi      = hfi_reproj_algn_binary_gte2015,
    mgi      = mb_mgi_reproj_algn_natvtam_noshrub,
    pglc     = pglc_reproj_algn_natvtam)

names(pts.nt)
  
# ----------------------------
# 10) Export
# ----------------------------

# export
writexl::write_xlsx(pts.bin, file.path(out_dir, "point_raster_extract_v3_grass_v_nongrass_clean.xlsx"))

# export
writexl::write_xlsx(pts.nt, file.path(out_dir, "point_raster_extract_v3_native_v_tame_clean.xlsx"))

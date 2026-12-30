
###################################################################################
##                 PREPROCESSING: GROUND-TRUTHED DATA POINTS                     ##
###################################################################################

##----------------------- Alison Long - June 2026 -------------------------

# STEP 7: Clean groundtruthed point datasets from AAFC, CFGA, and DUC. Code modified 
#         from Sam Yeo's.

# Tomorrows Prairies table summaries - Groundtruth Data

# load packages
library(dplyr)
library(sf)
library(tools)
library(readxl)

# set directories
pt_dir   <- ("R:/CanadianGrasslands/existingdatasets/Grassland/groundtruth_points")
proc_dir <- ("R:/CanadianGrasslands/processeddatasets")

############################# load data ####################################

# supplemental points
gdb_path1 <- file.path(pt_dir, "from_HPH_MAFB/SK_points/Final_QC_SK_TP_202509/Final_QC_SK_TP_202509.gdb")
layers1   <- st_layers(gdb_path1)

gdb_path2 <- file.path(pt_dir, "from_HPH_MAFB/SK_points/Final_NotQC_SK_TP_20261109.gdb")
layers2   <- st_layers(gdb_path2)

gdb_path3 <- file.path(pt_dir, "from_HPH_MAFB/BC_2026/BC_Grassl_Inv_QC_ToGA_20261209.gdb")
layers3   <- st_layers(gdb_path3)



# these should be included in Emily's datasets
# gdb_path3     <- file.path(pt_dir, "groundtruth_points/from_HPH_MAFB/BC_ON_points/")
# layers3 <- st_layers(gdb_path3)

AB_pts_ngi_file <- file.path(pt_dir, "from_HPH_MAFB/AB_points/2026_NGI_data from AB Gov compact.xlsx")
AB_pts_ngi <- read_excel(AB_pts_ngi_file)
head(AB_pts_ngi)
glimpse(AB_pts_ngi)

PP_pts_duc <- st_read(file.path(pt_dir, "from_DUC/DUC_Prairie_UplandProjects_ValidationPointsV2/DUC_Prairie_UplandProjects_ValidationPointsV2.shp"))
BC_pts_duc <- st_read(file.path(pt_dir, "from_DUC/ON_BC_Wetland_and_Upland_ValidationPoints/DUC_BC_UplandProjects_ValidationPoints.shp"))
ON_pts_duc <- st_read(file.path(pt_dir, "from_DUC/ON_BC_Wetland_and_Upland_ValidationPoints/DUC_ON_UplandProjects_ValidationPoints.shp"))

# main shps
gt_points    <- st_read(file.path(pt_dir, "from_EL/grasslandPoints_2025_forNU.shp"))
tp_studyarea <- st_read(file.path(proc_dir, "studyarea/modelling_study_area_aligned_cnvc_Jan2026.shp"))
ecoP         <- st_read(file.path(proc_dir, "boundaries/national-ecological-framework-for-canada/Ecoprovinces/ecoprovinces_clean_aligned_classSA.shp"))
ecoR         <- st_read(file.path(proc_dir, "boundaries/national-ecological-framework-for-canada/Ecoregions/ecoregions_clean_aligned_classSA.shp"))
ecoD         <- st_read(file.path(proc_dir, "boundaries/national-ecological-framework-for-canada/Ecodistricts/ecodistricts_clean_aligned_Oct2026.shp"))
ccs          <- st_read(file.path(proc_dir, "boundaries/census-consolidated-subdivisions/CCS_2021.shp"))
car          <- st_read(file.path(proc_dir, "boundaries/census-agricultural-regions/CAR_2021.shp"))

# load provinces
base <- "https://services.arcgis.com/wjcPoefzjpzCgffS/arcgis/rest/services/Provinces_and_Territories_of_Canada/FeatureServer/0/query"
query_url <- paste0(base,"?where=1%3D1", "&outFields=*", "&f=geojson") 
provinces <- read_sf(query_url)

###################### clean data #######################

# clean up province names
unique(provinces$Name_EN)
provinces$Name_EN[provinces$Name_EN == "Québec"] <- "Quebec"
unique(provinces$Name_EN)

# clean up class names
unique(gt_points$LC_Class_O)
gt_points$LC_Class_O <- toTitleCase(tolower(gt_points$LC_Class_O))
gt_points$LC_Class_O[gt_points$LC_Class_O == "Clover - Red Clover"] <- "Clover - Red"
gt_points$LC_Class_O[gt_points$LC_Class_O == "Grass"] <- "Grassland"
gt_points$LC_Class_O[gt_points$LC_Class_O == "Pasture - Unimproved"] <- "Unimproved Pasture"
unique(gt_points$LC_Class_O)

#------------------- data from NGI -------------------------#

# clean up BC data
BC_pts_ngi <- st_read(gdb_path3, layer = "survey", quiet = TRUE) %>%
  rename(LC_Class_O = landcover_type) %>%
  mutate(Source_ID = "BC_Grassl_Inv_QC_ToGA_20261209", Year_Colle  = 2026, Notes_Text = NA, External_F = NA)
glimpse(BC_pts_ngi)

BC_pts_ngi <- BC_pts_ngi %>%
  mutate(
    LC_Class_N = case_when(
      LC_Class_O == "Tame"   ~ "TAME",
      LC_Class_O == "Native" ~ "NATIVE",
      LC_Class_O == "Mixed" ~ "MIXED",
      LC_Class_O == "Shrubs" ~ "WOODY"
      #TRUE ~ LC_Class_N   # keep existing values otherwise
    )
  )

unique(BC_pts_ngi$LC_Class_N)
unique(gt_points$LC_Class_N)

# clean up AB data

# Convert Alberta points to sf and match CRS of existing points
AB_pts_ngi <- AB_pts_ngi %>%
  filter(!is.na(LONGITUDE), !is.na(LATITUDE)) %>%
  st_as_sf(coords = c("LONGITUDE", "LATITUDE"), crs = 4326) %>%
  st_transform(st_crs(gt_points))

st_crs(AB_pts_ngi)           # Should match gt_points
st_geometry_type(AB_pts_ngi) # Should be POINT
nrow(AB_pts_ngi)            # Should be 210 if all coordinates are valid
plot(st_geometry(AB_pts_ngi))
head(AB_pts_ngi)

AB_pts_ngi <- AB_pts_ngi %>%
  rename(LC_Class_O = `category NGI`) %>%
  mutate(Source_ID = "2026_NGI_data_from_AB_Gov_compact", Year_Colle  = 2026, Notes_Text = NA, External_F = NA)

AB_pts_ngi <- AB_pts_ngi %>%
  mutate(
    LC_Class_N = case_when(
      LC_Class_O == "Tame"   ~ "TAME",
      LC_Class_O == "Native" ~ "NATIVE",
      LC_Class_O == "Mixed" ~ "MIXED",
      LC_Class_O == "Shrubs" ~ "WOODY",
      LC_Class_O == "Forest" ~ "WOODY"
      #TRUE ~ LC_Class_N   # keep existing values otherwise
    )
  )

unique(AB_pts_ngi$LC_Class_N)
unique(gt_points$LC_Class_N)

# clean up SK data
SK_pts_ngi1 <- st_read(gdb_path1, layer = "survey", quiet = TRUE) %>%
  rename(LC_Class_O = lc_type, Date_Added = date) %>%
  mutate(Source_ID = "Final_QC_SK_TP_202509", Year_Colle  = 2025, Notes_Text = NA, External_F = NA)
colnames(SK_pts_ngi1)

SK_pts_ngi1 <- SK_pts_ngi1 %>%
  mutate(
    LC_Class_N = case_when(
      LC_Class_O == "Tame"   ~ "TAME",
      LC_Class_O == "Native" ~ "NATIVE",
      LC_Class_O == "Mixed" ~ "MIXED",
      LC_Class_O == "Shrubs" ~ "WOODY"
      #TRUE ~ LC_Class_N   # keep existing values otherwise
    )
  )

unique(SK_pts_ng1i$LC_Class_N)
unique(gt_points$LC_Class_N)

SK_pts_ngi2 <- st_read(gdb_path2, layer = "survey", quiet = TRUE) %>%
  rename(LC_Class_O = lc_type, Date_Added = date) %>%
  mutate(Source_ID = "Final_NotQC_SK_TP_20261109", Year_Colle  = 2026, Notes_Text = NA, External_F = NA)
colnames(SK_pts_ngi2)

SK_pts_ngi2 <- SK_pts_ngi2 %>%
  mutate(
    LC_Class_N = case_when(
      LC_Class_O == "Tame"   ~ "TAME",
      LC_Class_O == "Native" ~ "NATIVE",
      LC_Class_O == "Mixed" ~ "MIXED",
      LC_Class_O == "Shrubs" ~ "WOODY"
      #TRUE ~ LC_Class_N   # keep existing values otherwise
    )
  )

unique(SK_pts_ng2i$LC_Class_N)
unique(gt_points$LC_Class_N)

#------------------- data from DUC -------------------------#

# clean up BC data
glimpse(BC_pts_duc)

BC_pts_duc <- BC_pts_duc %>%
  rename(LC_Class_O = CoverType_, Date_Added = OriginalCo) %>%
  mutate(Source_ID = "DUC_BC_UplandProjects_ValidationPoints", Notes_Text = NA, External_F = NA)

BC_pts_duc <- BC_pts_duc %>%
  mutate(
    LC_Class_N = case_when(
      LC_Class_O == "Tame Grass/Forage"   ~ "TAME",
      LC_Class_O == "Native Non-wooded" ~ "NATIVE",
      #TRUE ~ LC_Class_N   # keep existing values otherwise
    )
  )

unique(BC_pts_duc$LC_Class_N)
unique(gt_points$LC_Class_N)

# clean up ON data
glimpse(ON_pts_duc)

ON_pts_duc <- ON_pts_duc %>%
  rename(LC_Class_O = CoverType_, Date_Added = OriginalCo) %>%
  mutate(Source_ID = "DUC_ON_UplandProjects_ValidationPoints", Notes_Text = NA, External_F = NA)

ON_pts_duc <- ON_pts_duc %>%
  mutate(
    LC_Class_N = case_when(
      LC_Class_O == "Tame Grass/Forage"   ~ "TAME",
      LC_Class_O == "Native Non-wooded" ~ "NATIVE",
      #TRUE ~ LC_Class_N   # keep existing values otherwise
    )
  )

unique(ON_pts_duc$LC_Class_N)
unique(gt_points$LC_Class_N)

# clean up Prairies data

glimpse(PP_pts_duc)

# summarize
PP_pts_duc_summary <- PP_pts_duc %>%
  st_drop_geometry() %>%
  count(Initiative, CoverType, name = "n") %>%
  arrange(Initiative, desc(n))

#         Initiative           CoverType     n
# 1   Restore Upland   Native Non-wooded 77924
# 2   Restore Upland   Tame Grass/Forage 18811
# 3   Restore Upland                <NA>    29
# 4   Restore Upland      Forest / Shrub     1
# 5   Restore Upland             Wetland     1
# 6   Retain Upland    Native Non-wooded 51833
# 7   Retain Upland    Tame Grass/Forage 20460
# 8   Retain Upland                 <NA>    26
# 9   Retain Upland              Wetland    16
# 10  Retain Upland  Barren/un-vegetated     1

# rename and add columns
PP_pts_duc <- PP_pts_duc %>%
  rename(LC_Class_O = CoverType, Date_Added = Completion) %>%
  mutate(Source_ID = "DUC_Prairie_UplandProjects_ValidationPointsV2", Notes_Text = NA, External_F = NA)

# filter out 55 points without a landcover type
PP_pts_duc <- PP_pts_duc %>%
  filter(!is.na(LC_Class_O))

# clean landcover types
PP_pts_duc <- PP_pts_duc %>%
  mutate(
    LC_Class_N = case_when(
      LC_Class_O == "Tame Grass/Forage"   ~ "TAME",
      LC_Class_O == "Native Non-wooded" ~ "NATIVE",
      LC_Class_O == "Wetland" ~ "WETLAND",
      LC_Class_O == "Barren/un-vegetated" ~ "BARE",
      LC_Class_O == "Forest / Shrub" ~ "WOODY",
      #TRUE ~ LC_Class_N   # keep existing values otherwise
    )
  )

unique(PP_pts_duc$LC_Class_N)
unique(gt_points$LC_Class_N)

################# MERGE DATASETS #####################

# Store all point datasets in a list
# pts_list <- list(gt_points, 
#                  SK_pts_ngi1, SK_pts_ngi2, AB_pts_ngi, BC_pts_ngi,
#                  BC_pts_duc, ON_pts_duc, PP_pts_duc)

# only use points not in Emily's new dataset
pts_list <- list(SK_pts_ngi2, AB_pts_ngi, BC_pts_ngi,
                 BC_pts_duc, ON_pts_duc, PP_pts_duc)

# Ensure all datasets have the same CRS
pts_list <- lapply(pts_list, st_transform, crs = st_crs(gt_points))

# Identify attribute columns shared by all four datasets (excluding geometry)
keep_cols <- Reduce(intersect, lapply(pts_list, function(x) names(st_drop_geometry(x))))

# Standardize geometry column names and retain shared attributes
pts_list <- lapply(pts_list, function(x) {
  x <- st_sf(st_drop_geometry(x)[keep_cols], geometry = st_geometry(x))
  st_geometry(x) <- "geometry"
  x
})

# Combine all four datasets
gt_points_all <- bind_rows(pts_list)

# Summarize classifications
count_all <- gt_points_all %>%
  count(LC_Class_O, LC_Class_N, name = "count")

View(count_all)

# verify the merge

# Compare number of points before and after merging
sapply(pts_list, nrow)
nrow(gt_points_all)

# Check resulting geometry and CRS
st_geometry_type(gt_points_all) %>% table()
st_crs(gt_points_all)

# Check classification counts by source
gt_points_all %>%
  count(Source_ID, LC_Class_N) %>%
  View()

# check for duplicate points with same coordinates

# Identify points with identical geometries
dup <- st_equals(gt_points_all)

# Flag points sharing geometry with at least one other point
gt_points_all$duplicate <- lengths(dup) > 1

# Count duplicate points
table(gt_points_all$duplicate)

# View all points with duplicate geometries
dup_pts <- gt_points_all %>% filter(duplicate) # 14,362 duplicates

# Count unique locations with duplicate points
sum(duplicated(st_geometry(dup_pts)), na.rm = TRUE) # 7,982 extra records

# Count distinct locations represented by duplicate records
nrow(dup_pts) - sum(duplicated(st_geometry(dup_pts))) # 6,380 distinct locations with duplicates

# Count duplicate points by source
gt_points_all %>%
  st_drop_geometry() %>%
  group_by(Source_ID) %>%
  summarise(
    total_points = n(),
    duplicate_points = sum(duplicate, na.rm = TRUE),
    pct_duplicate = round(100 * duplicate_points / total_points, 1)
  ) %>%
  arrange(desc(duplicate_points))

# Summarize duplicate locations by combination of sources
dup_pts %>%
  mutate(location_id = as.character(st_geometry(.))) %>%
  st_drop_geometry() %>%
  group_by(location_id) %>%
  summarise(
    n_points = n(),
    n_sources = n_distinct(Source_ID),
    sources = paste(sort(unique(Source_ID)), collapse = " | ")
  ) %>%
  count(sources, n_sources, name = "n_locations") %>%
  arrange(desc(n_locations))

#   sources                                                  n_sources n_locations
# 1 ABMI_HFI | ABMI_THF                                              2        4560
# 2 AAFC_Field_2019 | AB_2015_2019_2021_EL | ABfield_2019_EL         3        1601
# 3 AB_2015_2019_2021_EL | ABfield_2019_EL                           2         100
# 4 PLI_SKMoE                                                        1          55
# 5 2026_NGI_data_from_AB_Gov_compact                                1          21
# 6 GBIF                                                             1          18
# 7 CFGA_NGI                                                         1          15
# 8 BC_Grassl_Inv_QC_ToGA_20261209                                   1           9
# 9 AB_2015_2019_2021_EL                                             1           1

# Identify duplicate locations with conflicting classifications across sources
conflicting_pts <- gt_points_all %>%
  mutate(location_id = as.character(st_geometry(.))) %>%
  group_by(location_id) %>%
  filter(n_distinct(Source_ID) > 1,
         n_distinct(LC_Class_N, na.rm = TRUE) > 1) %>%
  ungroup()

# Summarize conflicting locations
conflict_summary <- conflicting_pts %>%
  st_drop_geometry() %>%
  group_by(location_id) %>%
  summarise(
    n_points = n(),
    n_sources = n_distinct(Source_ID),
    sources = paste(sort(unique(Source_ID)), collapse = " | "),
    classes = paste(sort(unique(LC_Class_N[!is.na(LC_Class_N)])), collapse = " | ")
  ) %>%
  arrange(desc(n_sources))

# Count locations with conflicting classifications
nrow(conflict_summary)

# Extract coordinates and export duplicate points to CSV
dup_pts_csv <- dup_pts %>%
  st_transform(4326) %>%
  mutate(LONGITUDE = st_coordinates(.)[, 1],
         LATITUDE = st_coordinates(.)[, 2]) %>%
  st_drop_geometry()

write.csv(dup_pts_csv, file.path(pt_dir, "duplicate_points_Dec2026.csv"), row.names = FALSE)

# Remove duplicate points, prioritizing preferred sources
gt_points_all_clean <- gt_points_all %>%
  mutate(
    priority = case_when(
      Source_ID == "ABMI_HFI" ~ 1,
      Source_ID == "AB_2015_2019_2021_EL" ~ 2,
      TRUE ~ 3
    ),
    geom_id = as.character(st_geometry(.))
  ) %>%
  arrange(priority) %>%
  distinct(geom_id, .keep_all = TRUE) %>%
  select(-priority, -geom_id, -any_of("duplicate"))

# Compare number of points before and after
nrow(gt_points_all)
nrow(gt_points_all_clean)
nrow(gt_points_all) - nrow(gt_points_all_clean)

# Confirm no duplicate geometries remain
sum(lengths(st_equals(gt_points_all_clean)) > 1)

# Summarize retained points by source
gt_points_all_clean %>%
  st_drop_geometry() %>%
  count(Source_ID, sort = TRUE)

#                            Source_ID      n
# 1                           ABMI_HFI 126744
# 2                           ABMI_THF  23429
# 3                         PFRA_Ortho  10656
# 4                          PLI_SKMoE  10479
# 5                           CFGA_NGI   7230
# 6                     ACI_field_2024   5279
# 7                        BC_ACI_2025   5102
# 8     BC_Grassl_Inv_QC_ToGA_20261209   3003
# 9               AB_2015_2019_2021_EL   2222
# 10                              GBIF    727
# 11             Final_QC_SK_TP_202509    465
# 12            MB_2015_NativeModified    326
# 13 2026_NGI_data_from_AB_Gov_compact    189
# 14                 Zaposocki_AB_2019    139
# 15                         AAFC_2021    137
# 16                   AAFC_Field_2019    100


# ################# MERGE DATASETS #####################
# 
# # Identify geometry column names (e.g., "geometry", "Shape", etc.)
# geo_gt <- attr(gt_points, "sf_column")
# geo_sk <- attr(SK_pts_ngi, "sf_column")
# 
# # Keep only columns that exist in BOTH (matching attributes), drop geometry from the list
# keep_cols <- intersect(names(gt_points), names(SK_pts_ngi))
# keep_cols <- setdiff(keep_cols, c(geo_gt, geo_sk))
# 
# # Ensure both are sf (just in case)
# stopifnot(inherits(gt_points, "sf"), inherits(SK_pts_ngi, "sf"))
# 
# # Ensure CRS matches
# if (st_crs(SK_pts_ngi) != st_crs(gt_points)) {
#   SK_pts_ngi <- st_transform(SK_pts_ngi, st_crs(gt_points))
# }
# 
# # Select matching attrs + geometry via tidyselect any_of() and everything() guard
# gt_points <- bind_rows(
#   gt_points %>% select(any_of(keep_cols), all_of(geo_gt)),
#   SK_pts_ngi    %>% select(any_of(keep_cols), all_of(geo_sk)) %>% st_set_geometry(geo_gt)
# )
# 
# count <- gt_points %>% group_by(LC_Class_O, LC_Class_N) %>% count(LC_Class_O, name = "count") ; View(count)

###################### intersect with study area ########################## 

# transform CRS
if (st_crs(gt_points_all_clean) != st_crs(tp_studyarea)) {  gt_points_all_clean <- st_transform(gt_points_all_clean, st_crs(tp_studyarea))}

# intersect
hits_mat <- st_intersects(gt_points_all_clean, tp_studyarea, sparse = F)
inside <- rowSums(hits_mat) > 0
gt_points_all_clean$tp_studyarea <- as.integer(inside)  # creates 1/0

# Count points
inside_n  <- sum(gt_points_all_clean$tp_studyarea == 1, na.rm = TRUE) ; print(inside_n)
outside_n <- sum(gt_points_all_clean$tp_studyarea == 0, na.rm = TRUE) ; print(outside_n)
paste0(round(inside_n/(outside_n + inside_n) * 100, 2), '% are inside the TP Study Area')

# verif
pts_out <- gt_points_all_clean[gt_points_all_clean$tp_studyarea == 0, ]
bb <- st_bbox(pts_out)
zoom_factor <- 0.8 # smaller = closer
x_range <- (bb$xmax - bb$xmin) * zoom_factor / 2
y_range <- (bb$ymax - bb$ymin) * zoom_factor / 2
xmid <- (bb$xmax + bb$xmin) / 2
ymid <- (bb$ymax + bb$ymin) / 2

plot(st_geometry(gt_points_all_clean[gt_points_all_clean$tp_studyarea == 0, ]), pch = 20, col = "#2FFF99", cex = 0.9, 
     main = "Ground-truth Points vs TP Study Area", add = F, 
     xlim = c(xmid - x_range, xmid + x_range),
     ylim = c(ymid - y_range, ymid + y_range))
plot(st_geometry(gt_points_all_clean[gt_points_all_clean$tp_studyarea == 1, ]), pch = 20, col = "#2C7BB6", cex = 0.9, add = T)
plot(st_geometry(tp_studyarea), col = NA, border = "gray40", lwd = 1.5, add = T)

# Add legend on the right side
legend("right",
       legend = c(
         paste0("Inside (", inside_n, ")"), 
         paste0("Outside (", outside_n, ")")),
       col = c("#2C7BB6", "#2FFF99"), pch = 20, pt.cex = 1.0, bty = "n", inset = c(0, 0))


####################### intersect with provinces ###########################

if (st_crs(gt_points_all_clean) != st_crs(provinces)) {  gt_points_all_clean <- st_transform(gt_points_all_clean, st_crs(provinces))}
# if (st_crs(gt_points_all_clean) != st_crs(provinces)) {  provinces <- st_transform(provinces, st_crs(gt_points_all_clean))}

# intersect
gt_points_all_clean <- st_join(
  gt_points_all_clean,
  provinces[, c("Name_EN")],   # keep only the province name column + geometry
  join = st_intersects
)

names(gt_points_all_clean)[names(gt_points_all_clean) == "Name_EN"] <- "Province"
sum(is.na(gt_points_all_clean$Province)) # 28 points are NA...

# verify
bb <- st_bbox(gt_points_all_clean)
plot(st_geometry(provinces),
     col = NA, border = "gray50",
     xlim = c(bb["xmin"], bb["xmax"]),
     ylim = c(bb["ymin"], bb["ymax"]),
     main = "Groundtruth Points by Province")

# Unique colors for provinces
prov_names <- unique(gt_points_all_clean$Province)
prov_colors <- rainbow(sum(!is.na(prov_names)))
names(prov_colors) <- prov_names[!is.na(prov_names)]

# Plot points colored by province
plot(st_geometry(gt_points_all_clean[!is.na(gt_points_all_clean$Province), ]),
     col = prov_colors[gt_points_all_clean$Province[!is.na(gt_points_all_clean$Province)]],
     pch = 20, cex = 0.8, add = TRUE)
# Add in the NA vals
plot(st_geometry(gt_points_all_clean[is.na(gt_points_all_clean$Province), ]),
     col = "black",
     pch = 4, cex = 1.0, lwd = 1.2, add = TRUE)

# # Legend
# legend("topleft", legend = names(prov_colors), col = prov_colors, pch = 20, cex = 0.8, bty = "n")
# legend("topleft", legend = c(names(prov_colors), "NA"), col = c(prov_colors, "black"), pch = c(rep(20, length(prov_colors)), 4), pt.cex = 0.9, bty = "n")
count <- gt_points_all_clean %>% group_by(LC_Class_O, LC_Class_N, Province) %>% count(LC_Class_O, name = "count") ; View(count)

################# intersect with ecoprovinces, ecoregions, and ecodistricts ##################
head(ecoP)
head(ecoR)
head(ecoD)

# intersect with ecoP, ecoR, and ecoD
if (st_crs(gt_points_all_clean) != st_crs(ecoP)) {  
  ecoP <- st_transform(ecoP, st_crs(gt_points_all_clean))}
if (st_crs(gt_points_all_clean) != st_crs(ecoR)) {  
  ecoR <- st_transform(ecoR, st_crs(gt_points_all_clean))}
if (st_crs(gt_points_all_clean) != st_crs(ecoD)) {  
  ecoD <- st_transform(ecoD, st_crs(gt_points_all_clean))}

# intersect both ecoregion and region_nam to df
ecoP_sel <- ecoP[, c("ECOPROVINCE_ID", "ECOPROVINCE_NAME_EN")]
gt_points_all_clean <- st_join(gt_points_all_clean,
                               ecoP_sel,
                               join = st_intersects)

ecoR_sel <- ecoR[, c("ECOREGION_", "ECOREGION1")]
gt_points_all_clean <- st_join(gt_points_all_clean,
                     ecoR_sel,
                     join = st_intersects)

ecoD_sel <- ecoD[, "ECODISTRIC"]
gt_points_all_clean <- st_join(gt_points_all_clean,
                     ecoD_sel,
                     join = st_intersects)

# Rename to requested column name
names(gt_points_all_clean)[names(gt_points_all_clean) == "ECOREGION_"] <- "Ecoregion_ID"
names(gt_points_all_clean)[names(gt_points_all_clean) == "ECOREGION1"] <- "Ecoregion_name"
names(gt_points_all_clean)[names(gt_points_all_clean) == "ECODISTRIC"] <- "Ecodistrict_ID"

# NA vals
unique(gt_points_all_clean$Ecoprov_name)
sum(is.na(gt_points_all_clean$Ecoprov_name))

unique(gt_points_all_clean$Ecoregion_name)
sum(is.na(gt_points_all_clean$Ecoregion_name)) # 6 NA vals

unique(gt_points_all_clean$Ecodistrict_ID)
sum(is.na(gt_points_all_clean$Ecodistrict_ID))

# Draw ecoregions
bb <- st_bbox(gt_points_all_clean)
plot(st_geometry(ecoR),
     col = NA, border = "gray50",
     xlim = c(bb["xmin"], bb["xmax"]),
     ylim = c(bb["ymin"], bb["ymax"]),
     main = "Ground-truth Points by Ecoregion")

# Define a color per ecoregion
ecoreg_levels <- sort(unique(gt_points_all_clean$Ecoregion_name))
ecoreg_palette <- setNames(rainbow(length(ecoreg_levels)), ecoreg_levels)

# Add points, colored by ecoregion
plot(st_geometry(gt_points_all_clean),
     col = ecoreg_palette[gt_points_all_clean$Ecoregion_name],
     pch = 20, cex = 0.8, add = TRUE)

count <- gt_points_all_clean %>% group_by(Ecoregion_name) %>% 
  count(Ecoregion_name, name = "count") %>% 
  mutate(pct_total = round(100 * count / sum(count), 2)) %>%
  st_drop_geometry()
View(count)

########################## intersect with CAR and CCS #############################

head(car)
head(ccs)

# intersect with CAR and CCS
if (st_crs(gt_points_all_clean) != st_crs(car)) {  
  car <- st_transform(car, st_crs(gt_points_all_clean))}
if (st_crs(gt_points_all_clean) != st_crs(ccs)) {  
  ccs <- st_transform(ccs, st_crs(gt_points_all_clean))}

# intersect both CAR ID and CAR name to df
car_sel <- car[, c("CARUID", "DGUID", "CARENAME")]
gt_points_all_clean <- st_join(gt_points_all_clean,
                     car_sel,
                     join = st_intersects)

ccs_sel <- ccs[, c("ccsUID", "DGUID", "CCSNAME")]
gt_points_all_clean <- st_join(gt_points_all_clean,
                     ccs_sel,
                     join = st_intersects)

# Rename to requested column name
names(gt_points_all_clean)[names(gt_points_all_clean) == "CARENAME"] <- "CAR_name"
names(gt_points_all_clean)[names(gt_points_all_clean) == "CCSNAME"]  <- "CCS_name"

# NA vals
unique(gt_points_all_clean$CAR_name)
sum(is.na(gt_points_all_clean$CAR_name)) 

unique(gt_points_all_clean$CcS_name)
sum(is.na(gt_points_all_clean$CCS_name))

# Draw CARs
bb <- st_bbox(gt_points_all_clean)
plot(st_geometry(car),
     col = NA, border = "gray50",
     xlim = c(bb["xmin"], bb["xmax"]),
     ylim = c(bb["ymin"], bb["ymax"]),
     main = "Ground-truth Points by CAR")

# Define a color per CAR
car_levels <- sort(unique(gt_points_all_clean$CAR_name))
car_palette <- setNames(rainbow(length(car_levels)), car_levels)

# Add points, colored by CAR
plot(st_geometry(gt_points_all_clean),
     col = car_palette[gt_points_all_clean$CAR_name],
     pch = 20, cex = 0.8, add = TRUE)

count <- gt_points_all_clean %>% group_by(CAR_name) %>% 
  count(CAR_name, name = "count") %>% 
  mutate(pct_total = round(100 * count / sum(count), 2)) %>%
  st_drop_geometry()
View(count)

##################### add lat and long fields ######################

# Add and populate latitude and longitude columns
coords <- gt_points_all_clean %>%
  st_transform(4326) %>%
  st_coordinates()

gt_points_all_clean <- gt_points_all_clean %>%
  mutate(
    LONGITUDE = coords[, "X"],
    LATITUDE = coords[, "Y"]
  )

# verify
gt_points_all_clean %>%
  st_drop_geometry() %>%
  select(Source_ID, LONGITUDE, LATITUDE) %>%
  head()

########################### export #############################

# write shapefile
st_write(
  gt_points_all_clean,
  "./processeddatasets/groundtruth_data/gt_points_compiled_clean_Dec2026.shp",
  delete_dsn = T    # overwrite if it already exists
)

# Extract coordinates and export to CSV
gt_pts_csv <- gt_points_all_clean %>%
  st_transform(4326) %>%
  mutate(LONGITUDE = st_coordinates(.)[, 1],
         LATITUDE = st_coordinates(.)[, 2]) %>%
  st_drop_geometry()

write.csv(gt_pts_csv, file.path(pt_dir, "gt_points_compiled_clean_Dec2026.csv"), row.names = FALSE)

###############################
# summarise data into tables 

# summarise by - LC_Class_Cl, LC_Class_O,	Province
dat_summary <- gt_points_all_clean %>%
  st_drop_geometry(dat_summary) %>%
  group_by(Province, LC_Class_N, LC_Class_O) %>% 
  summarise(count = n(), .groups = "drop")
dat_summary$perc = round(dat_summary$count/sum(dat_summary$count)*100, 2)

# summarise by - LC_Class_Cl,	Province
dat_summary <- gt_points_all_clean %>%
  st_drop_geometry(dat_summary) %>%
  group_by(Province, LC_Class_N) %>% 
  summarise(count = n(), .groups = "drop")
dat_summary$perc = round(dat_summary$count/sum(dat_summary$count)*100, 2)

# summarise by - EcoR,	Province
dat_summary <- gt_points_all_clean %>%
  st_drop_geometry(dat_summary) %>%
  group_by(Province, Ecoregion_name) %>% 
  summarise(count = n(), .groups = "drop")
dat_summary$perc = round(dat_summary$count/sum(dat_summary$count)*100, 2)

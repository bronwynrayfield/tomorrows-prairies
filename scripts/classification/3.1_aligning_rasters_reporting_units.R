
###################################################################################
##               PREPROCESSING: ALIGNING RASTERS TO REFERENCE                    ##
###################################################################################

##----------------------- Alison Long - January 2026 -------------------------

# step 3: align all grassland layers to classification study area file from step 1
#         to prep for analysis

# load packages
library(terra)
library(sf)
library(tidyverse)

# Set the temporary directory to a drive with sufficient space
terraOptions(tempdir = "R:/CanadianGrasslands/WG_classification/scratch")

################### DIRECTORIES ###################

# study area
sa_dir <- "R:/CanadianGrasslands/processeddatasets/studyarea"

# grasslands
raw_data_dir  <- "R:/CanadianGrasslands/existingdatasets/Boundaries"
proc_nefc_dir <- "R:/CanadianGrasslands/processeddatasets/boundaries/national-ecological-framework-for-canada"
proc_data_dir <- "R:/CanadianGrasslands/processeddatasets/boundaries"

# file directories
ecodist_root <- file.path(proc_nefc_dir, "Ecodistricts")
ecoreg_root  <- file.path(proc_nefc_dir, "Ecoregions")
ecoprov_root <- file.path(proc_nefc_dir, "Ecoprovinces")
qs_root      <- file.path(proc_data_dir, "quarter-sections")
ccs_root     <- file.path(proc_data_dir, "census-consolidated-subdivisions")
car_root     <- file.path(proc_data_dir, "census-agricultural-regions")

################### FILES ###################

# Study Area
sa_file <- file.path(sa_dir, "class_study_area_aligned_cnvc_Dec2025.tif")
pe_file <- file.path(sa_dir, "modelling_study_area_aligned_cnvc_Jan2026.tif")

# ecodistrict shapefile
ecodist_file <- file.path(ecodist_root, "ecodistricts_clean_aligned_Oct2026.shp")

# ecoregion shapefile
ecoreg_file <- file.path(ecoreg_root, "ecoregions_clean_classSA_Oct2026.shp")

# ecoprovince shapefile
ecoprov_file <- file.path(ecoprov_root, "ecoprovince_clean_classSA_Oct2026.shp")

# CCS shapefile
#ccs_file <- file.path(ccs_root, "CCS_2021_aligned_class_sa.shp")
ccs_file <- file.path(ccs_root, "lccs000b21a_e_classSA.shp")

# CAR shapefile
car_file <- file.path(car_root, "lcar000b21a_e_classSA.shp")

#------ use study area file as snap raster ------#

# Load study area raster
sa <- rast(sa_file)

# print raster details 
origin(sa)
sa

plot(sa)

pe <- rast(pe_file)
pe
plot(pe)
origin(pe)

################### ALIGN SHAPEFILES ###################

#------ ECODISTRICTS ------#
ecodist_vect <- vect(ecodist_file)
plot(ecodist_vect)
ecodist_vect

# Reproject ecodistrict shapefile to match reference raster CRS
ecodist_vect_proj <- project(ecodist_vect, sa)
ecodist_vect_proj
plot(ecodist_vect_proj)

# Export aligned shapefile
writeVector(ecodist_vect_proj, file.path(ecodist_root, "ecodistricts_clean_reproj.shp"))

#------ ECOREGIONS ------#
ecoreg_vect <- vect(ecoreg_file)
plot(ecoreg_vect)
ecoreg_vect

# Reproject ecoregrict shapefile to match reference raster CRS
ecoreg_vect_proj <- project(ecoreg_vect, sa)
ecoreg_vect_proj
plot(ecoreg_vect_proj)

# Export aligned shapefile
writeVector(ecoreg_vect_proj, file.path(ecoreg_root, "ecoregions_clean_aligned_classSA.shp"))

#------ ECOPROVINCES ------#
ecoprov_vect <- vect(ecoprov_file)
plot(ecoprov_vect)
ecoprov_vect

# Reproject ecoprovince shapefile to match reference raster CRS
ecoprov_vect_proj <- project(ecoprov_vect, sa)
ecoprov_vect_proj
plot(ecoprov_vect_proj)

# Export aligned shapefile
writeVector(ecoprov_vect_proj, file.path(ecoprov_root, "ecoprovinces_clean_aligned_classSA.shp"))

#------ CCS ------#
ccs_vect <- vect(ccs_file)
plot(ccs_vect)
ccs_vect

# class       : SpatVector
# geometry    : polygons
# dimensions  : 908, 8  (geometries, attributes)
# extent      : 3690783, 7580952, 659305, 3539989  (xmin, xmax, ymin, ymax)
# source      : lccs000b21a_e_classSA.shp
# coord. ref. : NAD83 / Statistics Canada Lambert (EPSG:3347)
# names       :  CCSUID            DGUID           CCSNAME LANDAREA PRUID num_parts Shape_Leng  Shape_Area
# type        :   <chr>            <chr>             <chr>    <num> <chr>     <num>      <num>       <num>
# values      : 2471015 2021S05022471015 Saint-TÃ©lesphore  78.5762    24         1    29012.7 1.07715e+07
#               2471115 2021S05022471115   Sainte-Justine~  84.5866    24         1    1648.63      128309
#               2476008 2021S05022476008   Saint-AndrÃ©-d~  97.6893    24         7    1185.03     76895.1

# Reproject CCS shapefile to match reference raster CRS
ccs_vect_proj <- project(ccs_vect, sa)
ccs_vect_proj
plot(ccs_vect_proj)

# class       : SpatVector
# geometry    : polygons
# dimensions  : 908, 8  (geometries, attributes)
# extent      : -2320811, 1585686, 271563.3, 2866404  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# names       :  CCSUID            DGUID           CCSNAME LANDAREA PRUID num_parts Shape_Leng  Shape_Area
# type        :   <chr>            <chr>             <chr>    <num> <chr>     <num>      <num>       <num>
# values      : 2471015 2021S05022471015 Saint-TÃ©lesphore  78.5762    24         1    29012.7 1.07715e+07
#               2471115 2021S05022471115   Sainte-Justine~  84.5866    24         1    1648.63      128309
#               2476008 2021S05022476008   Saint-AndrÃ©-d~  97.6893    24         7    1185.03     76895.1

# Export aligned shapefile
writeVector(ccs_vect_proj, file.path(ccs_root, "ccs_reproj_classSA.shp"))

#------ CAR ------#
car_vect <- vect(car_file)
plot(car_vect)
car_vect

# class       : SpatVector
# geometry    : polygons
# dimensions  : 47, 9  (geometries, attributes)
# extent      : 3690783, 7580952, 659305, 3539989  (xmin, xmax, ymin, ymax)
# source      : lcar000b21a_e_classSA.shp
# coord. ref. : NAD83 / Statistics Canada Lambert (EPSG:3347)
# names       : CARUID         DGUID        CARENAME        CARFNAME LANDAREA PRUID num_parts Shape_Leng  Shape_Area
# type        :  <chr>         <chr>           <chr>           <chr>    <num> <chr>     <num>      <num>       <num>
# values      :   2408 2021S05012408       Outaouais       Outaouais  30457.5    24         1     448160 2.27489e+08
#                 2409 2021S05012409     Laurentides     Laurentides  20557.4    24        47    64054.9  3.5877e+07
#                 2410 2021S05012410 Abitibi-TÃ©mis~ Abitibi-TÃ©mis~   764632    24     10534

# Reproject CCS shapefile to match reference raster CRS
car_vect_proj <- project(car_vect, sa)
car_vect_proj
plot(car_vect_proj)

# class       : SpatVector
# geometry    : polygons
# dimensions  : 47, 9  (geometries, attributes)
# extent      : -2320811, 1585686, 271563.3, 2866404  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# names       : CARUID         DGUID        CARENAME        CARFNAME LANDAREA PRUID num_parts Shape_Leng  Shape_Area
# type        :  <chr>         <chr>           <chr>           <chr>    <num> <chr>     <num>      <num>       <num>
# values      :   2408 2021S05012408       Outaouais       Outaouais  30457.5    24         1     448160 2.27489e+08
#                 2409 2021S05012409     Laurentides     Laurentides  20557.4    24        47    64054.9  3.5877e+07
#                 2410 2021S05012410 Abitibi-TÃ©mis~ Abitibi-TÃ©mis~   764632    24     10534 

# Export aligned shapefile
writeVector(car_vect_proj, file.path(car_root, "car_reproj_classSA.shp"))

################### ALIGN RASTERS ###################

#------ Rasterize ECODISTRICT file using CNVC raster as template ------#
ecodist_rast <- rasterize(ecodist_vect_proj, sa, 
                          field = "ECODISTRIC", 
                          touches = TRUE) # ensures that any cell touched by the polygon is included

# print raster details 
origin(ecodist_rast)
ecodist_rast
plot(ecodist_rast)

# Make categorical
ecodist_rast <- as.factor(ecodist_rast)
plot(ecodist_rast)

# Save the raster as 8-bit unsigned integer
ecodist_out_path <- file.path(proc_data_dir, "Ecodistricts/ecodistricts_clean_rast.tif")
writeRaster(ecodist_rast, ecodist_out_path, datatype = "INT2U", 
            gdal = c("COMPRESS=LZW", "TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256"),
            NAflag = 65535,
            overwrite = TRUE)

#------ Rasterize ECOREGION file using CNVC raster as template ------#
ecoreg_rast <- rasterize(ecoreg_vect_proj, sa, 
                          field = "ECOREGION_", 
                          touches = TRUE) # ensures that any cell touched by the polygon is included

# print raster details 
origin(ecoreg_rast)
ecoreg_rast
plot(ecoreg_rast)

# Make categorical
ecoreg_rast <- as.factor(ecoreg_rast)
plot(ecoreg_rast)

# Save the raster as 8-bit unsigned integer
ecoreg_out_path <- file.path(proc_data_dir, "Ecoregions/ecoregions_clean_aligned_classSA_rast.tif")
writeRaster(ecoreg_rast, ecoreg_out_path, datatype = "INT1U", 
            gdal = c("COMPRESS=LZW", "TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256"),
            NAflag = 255,
            overwrite = TRUE)

#------ Rasterize ECOPROVINCE file using CNVC raster as template ------#

# Convert ecoprovince codes to integers (decimals won't be preserved in raster)
ecoprov_vect_proj$ECOPROV_INT <- round(ecoprov_vect_proj$ECOPROVINC * 10)
ecoprov_vect_proj

# Now rasterize
ecoprov_rast <- rasterize(ecoprov_vect_proj, sa, 
                         field = "ECOPROV_INT", 
                         touches = TRUE) # ensures that any cell touched by the polygon is included

# print raster details 
origin(ecoprov_rast)
ecoprov_rast
plot(ecoprov_rast)

# Make categorical
ecoprov_rast <- as.factor(ecoprov_rast)
plot(ecoprov_rast)

# Save the raster as 8-bit unsigned integer
ecoprov_out_path <- file.path(proc_data_dir, "Ecoprovinces/ecoprovinces_clean_aligned_classSA_rast.tif")
writeRaster(ecoprov_rast, ecoprov_out_path, datatype = "INT1U", 
            gdal = c("COMPRESS=LZW", "TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256"),
            #NAflag = 255,
            overwrite = TRUE)

#----------- Rasterize CCS file using CNVC raster as template ----------------#
ccs_rast <- rasterize(ccs_vect_proj, sa, 
                          field = "CCSUID", 
                          touches = TRUE) # ensures that any cell touched by the polygon is included

# print raster details 
origin(ccs_rast) # 6.696121 -2.550334
ccs_rast
plot(ccs_rast)

# class       : SpatRaster
# size        : 86539, 130223, 1  (nrow, ncol, nlyr)
# resolution  : 30, 30  (x, y)
# extent      : -2321003, 1585687, 270327.4, 2866497  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# source      : spat_c34811f212c_49992_o8up7yuDdJ6XHBX.tif
# varname     : class_study_area_aligned_cnvc_Dec2025
# categories  : CCSUID
# name        : CCSUID
# min value   : 2471015
# max value   : 6205033

# Make categorical
#ccs_rast <- as.factor(ccs_rast)
#plot(ccs_rast)

# export a lookup table for future analyses
ccs_lookup <- levels(ccs_rast)[[1]]

write_csv(ccs_lookup, file.path(ccs_root, "ccs_aligned_class_sa_rast_lookup_Dec2026.csv"))

# Save the raster as unsigned integer
ccs_out_path <- file.path(ccs_root, "ccs_aligned_class_sa_rast.tif")
writeRaster(ccs_rast, ccs_out_path, datatype = "INT2U", 
            gdal = c("COMPRESS=LZW", "TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256"),
            NAflag = 65535,
            overwrite = TRUE)

# crop and mask to modelling study area
ccs_crop <- crop(ccs_rast, pe)
ccs_mask <- mask(ccs_crop, pe)

ccs_mask
plot(ccs_mask)
origin(ccs_mask)

# Save the raster as unsigned integer
ccs_out_path <- file.path(ccs_root, "ccs_aligned_mod_sa_rast.tif")
writeRaster(ccs_mask, ccs_out_path, datatype = "INT2U", 
            gdal = c("COMPRESS=LZW", "TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256"),
            NAflag = 65535,
            overwrite = TRUE)

#----------- Rasterize CAR file using CNVC raster as template ----------------#
car_rast <- rasterize(car_vect_proj, sa, 
                      field = "CARUID", 
                      touches = TRUE) # ensures that any cell touched by the polygon is included

# print raster details 
origin(car_rast) # 6.696121 -2.550334
car_rast
plot(car_rast)

# class       : SpatRaster
# size        : 86539, 130223, 1  (nrow, ncol, nlyr)
# resolution  : 30, 30  (x, y)
# extent      : -2321003, 1585687, 270327.4, 2866497  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# source      : spat_c34813be4765_49992_zxzxx9jyyx6UnnI.tif
# varname     : class_study_area_aligned_cnvc_Dec2025
# categories  : CARUID
# name        : CARUID
# min value   :   2408
# max value   :   6201

# Make categorical
#car_rast <- as.factor(car_rast)
#plot(car_rast)

# Save the raster as unsigned integer
car_out_path <- file.path(car_root, "car_aligned_class_sa_rast.tif")
writeRaster(car_rast, car_out_path, datatype = "INT2U", 
            gdal = c("COMPRESS=LZW", "TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256"),
            NAflag = 65535,
            overwrite = TRUE)

# crop and mask to modelling study area
car_crop <- crop(car_rast, pe)
car_mask <- mask(car_crop, pe)

car_mask
plot(car_mask)
origin(car_mask)

# Save the raster as unsigned integer
car_out_path <- file.path(car_root, "car_aligned_mod_sa_rast.tif")
writeRaster(car_mask, car_out_path, datatype = "INT2U", 
            gdal = c("COMPRESS=LZW", "TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256"),
            NAflag = 65535,
            overwrite = TRUE)

#--------------- generate quarter section-level raster ---------------#

## V1: aggregate without cropping
sa_810 <- aggregate(sa, fact = 27, fun = sum)

uid_810 <- init(sa_810, fun = "cell")

# verify alignment 
res(sa) # 30 x 30
res(sa_810) # 810 x 810

ext(sa)     # -2321003.3038788857, 1585686.6961211143, 270327.44966590032, 2866497.4496659003 (xmin, xmax, ymin, ymax)
ext(sa_810) # -2321003.3038788857, 1586436.6961211143, 269637.44966590032, 2866497.4496659003 (xmin, xmax, ymin, ymax)

origin(sa)     # 6.696121 -2.550334
origin(sa_810) # -353.30388  -92.55033

# reference raster does not divide evenly by 27:
# rows: 86,539  = 3,205 × 27 + 14
# cols: 130,223 = 4,823 × 27 + 10
# last row and column of aggregated cells formed from partial blocks 
# rather than the full 729 pixels

# check that 810m grid is still perfectly nested within the 30m grid
# exact integers = coarse grid boundaries fall exactly on the 30 m grid
(origin(sa_810)[1] - origin(sa)[1]) / 30 # -12
(origin(sa_810)[2] - origin(sa)[2]) / 30 # -3

# terra expanded the coarse grid outward to complete the last aggregation block:
((xmin(sa_810) - xmin(sa)) / 30) # 0 = extents are identical after cropping
((ymin(sa_810) - ymin(sa)) / 30) # -23
((xmax(sa_810) - xmax(sa)) / 30) # 25
((ymax(sa_810) - ymax(sa)) / 30) # 0

# Last row and column of 810 m cells contain:
# - fewer than 729 source cells
# - padded area outside the original raster extent
# - potentially different support area than interior cells

## V2: cropping sa to multiple of 27 before aggregating
nrow_new <- floor(nrow(sa)/27) * 27
ncol_new <- floor(ncol(sa)/27) * 27

sa_crop <- crop(
  sa,
  ext(
    xmin(sa),
    xmin(sa) + ncol_new * 30,
    ymin(sa),
    ymin(sa) + nrow_new * 30))

sa_crop
# class       : SpatRaster
# size        : 86535, 130221, 1  (nrow, ncol, nlyr)
# resolution  : 30, 30  (x, y)
# extent      : -2321003, 1585627, 270327.4, 2866377  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# source      : spat_3f5cc3b1f7cf7_259532_o8up7yuDdJ6XHBX.tif
# varname     : class_study_area_aligned_cnvc_Dec2025
# name        : layer
# min value   :     1
# max value   :     1

origin(sa_crop) # 6.696121 -2.550334
ext(sa_crop) # -2321003.3038788857, 1585626.6961211143, 270327.44966590032, 2866377.4496659003 (xmin, xmax, ymin, ymax)

id30 <- init(sa_crop, "cell")
id810 <- aggregate(id30, fact = 27, fun = min)

id810
# class       : SpatRaster
# size        : 3205, 4823, 1  (nrow, ncol, nlyr)
# resolution  : 810, 810  (x, y)
# extent      : -2321003, 1585627, 270327.4, 2866377  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# source(s)   : memory
# name        :        cell
# min value   :           1
# max value   : 11265288192

res(id810) # 810 810
ext(id810) # -2321003.3038788857, 1585626.6961211143, 270327.44966590032, 2866377.4496659003 (xmin, xmax, ymin, ymax)
origin(id810) # -353.3039 -212.5503

plot(id810)

# check that 810m grid is still perfectly nested within the 30m grid
(origin(id810)[1] - origin(sa_crop)[1]) / 30 # -12
(origin(id810)[2] - origin(sa_crop)[2]) / 30 # -7

((xmin(id810) - xmin(sa_crop)) / 30) # 0 = extents are identical after cropping
((ymin(id810) - ymin(sa_crop)) / 30)
((xmax(id810) - xmax(sa_crop)) / 30)
((ymax(id810) - ymax(sa_crop)) / 30)

## V3: keep study area mask - retain only cells where all 729 pixels are within study area

# Count valid 30 m cells per 810 m block
valid_count <- aggregate(!is.na(sa_crop), fact = 27, fun = sum)

# Create unique 810 m IDs
id810_2 <- aggregate(init(sa_crop, "cell"), fact = 27, fun = min)

# Retain only blocks with all 729 cells present
id810_full <- ifel(valid_count == 729, id810_2, NA)

# create sequential IDs for every 810 m cell
id810_small <- init(valid_count, "cell")

# keep only fully valid cells
id810_fin <- ifel(valid_count == 729, id810_small, NA)

plot(id810_full)
plot(id810_fin)

id810_fin
# class       : SpatRaster
# size        : 3205, 4823, 1  (nrow, ncol, nlyr)
# resolution  : 810, 810  (x, y)
# extent      : -2321003, 1585627, 270327.4, 2866377  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# source(s)   : memory
# name        :    layer
# min value   :     4825
# max value   : 15452225

id810_full
# class       : SpatRaster
# size        : 3205, 4823, 1  (nrow, ncol, nlyr)
# resolution  : 810, 810  (x, y)
# extent      : -2321003, 1585627, 270327.4, 2866377  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# source(s)   : memory
# name        :       layer
# min value   :     3515995
# max value   : 11261754368

res(id810_fin) # 810 810
ext(id810_fin) # -2321003.3038788857, 1585626.6961211143, 270327.44966590032, 2866377.4496659003 (xmin, xmax, ymin, ymax)
origin(id810_fin) # -353.3039 -212.5503

# check whether original sa and new version align on origin
# exact integers = coarse grid boundaries fall exactly on the 30 m grid
(origin(id810_fin)[1] - origin(sa)[1]) / 30 # -12
(origin(id810_fin)[2] - origin(sa)[2]) / 30 # -7

# 0 = extents are identical after cropping
((xmin(id810_fin) - xmin(sa)) / 30) # 0
((ymin(id810_fin) - ymin(sa)) / 30) # 0
((xmax(id810_fin) - xmax(sa)) / 30) # -2 (lost 2 columns when cropping 130223 -> 130221)
((ymax(id810_fin) - ymax(sa)) / 30) # -4 (lost 4 rows when cropping 86539 -> 86535)

# check alignment another way
xy <- xyFromCell(id810_fin, 1)
cellFromXY(sa, xy) # 2213805 - center of first 810m cell falls inside a valid 30m cell of sa

cells <- sample(ncell(id810_fin), 1000)
xy <- xyFromCell(id810_fin, cells)
sa_cells <- cellFromXY(sa, xy)
all(!is.na(sa_cells)) # TRUE - every sampled 810m cell center landed on a valid cell in sa

# Save the raster as 32-bit signed integer integer
qs_out_path <- file.path(qs_root, "quarter_section_810m_aligned_class_sa_rast.tif")
writeRaster(id810_fin, qs_out_path, datatype = "INT4S", 
            gdal = c("COMPRESS=LZW", "TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256"),
            NAflag = -2147483648,
            overwrite = TRUE)

############################################################
############################################################

###### Check for mismatches in ecological unit nesting ######

# This is a metadata validation, not a spatial validation of boundary alignment

# Read shapefile
#nef <- st_read("R:/CanadianGrasslands/processeddatasets/boundaries/national-ecological-framework-for-canada/Ecodistricts/archive/ecodistricts_clean_Jun2026.shp")
#nef <- st_read("R:/CanadianGrasslands/processeddatasets/boundaries/national-ecological-framework-for-canada/Ecodistricts/ecodistricts_clean_class_sa.shp")
nef <- st_read("R:/CanadianGrasslands/processeddatasets/boundaries/national-ecological-framework-for-canada/Ecodistricts/ecodistricts_clean_aligned_Oct2026.shp")

# Drop geometry for checks
df <- st_drop_geometry(nef)

str(df)

# Rename fields
df <- df %>%
  rename(
    ecodist = ECODISTRIC,
    ecoreg  = ECOREGION_,
    ecozone = ECOZONE_ID,
    ecoprov = ECOPROVINC
  )

# Address decimals in ecoprov
#ecoprov_vect_proj$ECOPROV_INT <- round(ecoprov_vect_proj$ECOPROVINC * 10)
df <- df %>% mutate(
    ecoprov = round(ecoprov, 1)
  )

# Use categorical version for logic
df <- df %>%
  mutate(ecoprov_cat = sprintf("%.1f", ecoprov))

# -------------------------------
# 1. Build expected lookup tables
# -------------------------------

# Expected mapping: ecodist -> ecoreg
lookup_ecodist <- df %>%
  count(ecodist, ecoreg) %>%
  group_by(ecodist) %>%
  slice_max(n, with_ties = FALSE) %>%
  ungroup() %>%
  select(ecodist, expected_ecoreg = ecoreg)

# Expected mapping: ecoreg -> ecoprov
lookup_ecoreg <- df %>%
  count(ecoreg, ecoprov_cat) %>%
  group_by(ecoreg) %>%
  slice_max(n, with_ties = FALSE) %>%
  ungroup() %>%
  select(ecoreg, expected_ecoprov = ecoprov_cat)

# Expected mapping: ecoprov -> ecozone
lookup_ecoprov <- df %>%
  count(ecoprov_cat, ecozone) %>%
  group_by(ecoprov_cat) %>%
  slice_max(n, with_ties = FALSE) %>%
  ungroup() %>%
  select(ecoprov_cat, expected_ecozone = ecozone)

# -----------------------------------------
# 2. Join expected hierarchy back to dataset
# -----------------------------------------

df_check <- df %>%
  left_join(lookup_ecodist, by = "ecodist") %>%
  left_join(lookup_ecoreg, by = "ecoreg") %>%
  left_join(lookup_ecoprov, by = "ecoprov_cat")

# -----------------------------------------
# 3. Flag violations
# -----------------------------------------

df_check <- df_check %>%
  left_join(
    lookup_ecoreg %>%
      rename(expected_ecoreg_to_ecoprov = expected_ecoprov),
    by = c("expected_ecoreg" = "ecoreg")
  ) %>%
  left_join(
    lookup_ecoprov %>%
      rename(expected_ecoprov_to_ecozone = expected_ecozone),
    by = c("expected_ecoprov" = "ecoprov_cat")
  ) 

df_check <- df_check %>%
  mutate(
    # direct mismatches
    ecodist_mismatch = ecoreg != expected_ecoreg,
    ecoreg_mismatch  = ecoprov_cat != expected_ecoprov,
    ecoprov_mismatch = ecozone != expected_ecozone,
    
    # propagated hierarchy violations (cleaner + safer)
    ecodist_to_ecoprov_violation =
      ecoprov_cat != expected_ecoreg_to_ecoprov,
    
    ecodist_to_ecozone_violation =
      ecozone != expected_ecoprov_to_ecozone,
    
    any_violation =
      ecodist_mismatch |
      ecoreg_mismatch |
      ecoprov_mismatch |
      ecodist_to_ecoprov_violation |
      ecodist_to_ecozone_violation
  )

# -----------------------------------------
# 4. Extract problematic features
# -----------------------------------------

violations <- nef %>%
  slice(which(df_check$any_violation))

# Save results
st_write(violations, file.path(proc_data_dir, "nef_hierarchy_violations_Oct2026.shp"), delete_layer = TRUE)

# -----------------------------------------
# 5. Summary output
# -----------------------------------------

summary <- df_check %>%
  summarise(
    total = n(),
    violations = sum(any_violation),
    pct = 100 * violations / total
  )

print(summary)

# Optional: breakdown by type
colSums(df_check %>%
          select(ecodist_mismatch,
                 ecoreg_mismatch,
                 ecoprov_mismatch,
                 ecodist_to_ecoprov_violation,
                 ecodist_to_ecozone_violation))

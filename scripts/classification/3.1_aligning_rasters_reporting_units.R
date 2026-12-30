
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
#ccs_file <- file.path(ccs_root, "lccs000b21a_e_classSA.shp")
# run for both:
ccs_file <- file.path(ccs_root, "lccs000b21a_e_5prov.shp")
ccs_file <- file.path(ccs_root, "lccs000b21a_e_tempscope.shp")

# CAR shapefile
#car_file <- file.path(car_root, "lcar000b21a_e_classSA.shp")
# run for both:
car_file <- file.path(car_root, "lcar000b21a_e_5prov.shp")
car_file <- file.path(car_root, "lcar000b21a_e_tempscope.shp")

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

# FOR 5 PROVINCES:
# class       : SpatVector
# geometry    : polygons
# dimensions  : 879, 8  (geometries, attributes)
# extent      : 3689321, 7581711, 659305, 3539818  (xmin, xmax, ymin, ymax)
# source      : lccs000b21a_e_5prov.shp
# coord. ref. : NAD83 / Statistics Canada Lambert (EPSG:3347)
# names       :  CCSUID            DGUID         CCSNAME LANDAREA PRUID num_parts Shape_Leng  Shape_Area
# type        :   <chr>            <chr>           <chr>    <num> <chr>     <num>      <num>       <num>
# values      : 3501005 2021S05023501005 South Glengarry  616.826    35        53     198341 6.40642e+08
#               3501011 2021S05023501011  South Stormont  509.216    35        50     210179 5.29477e+08
#               3501020 2021S05023501020    South Dundas  521.542    35        30     154406 5.42376e+08

# FOR TEMPERATE SCOPE:
# class       : SpatVector
# geometry    : polygons
# dimensions  : 816, 8  (geometries, attributes)
# extent      : 3742309, 7581711, 659305, 3539818  (xmin, xmax, ymin, ymax)
# source      : lccs000b21a_e_tempscope.shp
# coord. ref. : NAD83 / Statistics Canada Lambert (EPSG:3347)
# names       :  CCSUID            DGUID         CCSNAME LANDAREA PRUID num_parts Shape_Leng  Shape_Area
# type        :   <chr>            <chr>           <chr>    <num> <chr>     <num>      <num>       <num>
# values      : 3501005 2021S05023501005 South Glengarry  616.826    35        53     198341 6.40642e+08
#               3501011 2021S05023501011  South Stormont  509.216    35        50     210179 5.29477e+08
#               3501020 2021S05023501020    South Dundas  521.542    35        30     154406 5.42376e+08

# Reproject CCS shapefile to match reference raster CRS
ccs_vect_proj <- project(ccs_vect, sa)
ccs_vect_proj
plot(ccs_vect_proj)

# FOR 5 PROVINCES:
# class       : SpatVector
# geometry    : polygons
# dimensions  : 879, 8  (geometries, attributes)
# extent      : -2320580, 1586368, 271563.3, 2866290  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# names       :  CCSUID            DGUID         CCSNAME LANDAREA PRUID num_parts Shape_Leng  Shape_Area
# type        :   <chr>            <chr>           <chr>    <num> <chr>     <num>      <num>       <num>
# values      : 3501005 2021S05023501005 South Glengarry  616.826    35        53     198341 6.40642e+08
#               3501011 2021S05023501011  South Stormont  509.216    35        50     210179 5.29477e+08
#               3501020 2021S05023501020    South Dundas  521.542    35        30     154406 5.42376e+08

# FOR TEMPERATE SCOPE:
# class       : SpatVector
# geometry    : polygons
# dimensions  : 816, 8  (geometries, attributes)
# extent      : -2320580, 1586368, 271563.3, 2866290  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# names       :  CCSUID            DGUID         CCSNAME LANDAREA PRUID num_parts Shape_Leng  Shape_Area
# type        :   <chr>            <chr>           <chr>    <num> <chr>     <num>      <num>       <num>
# values      : 3501005 2021S05023501005 South Glengarry  616.826    35        53     198341 6.40642e+08
#               3501011 2021S05023501011  South Stormont  509.216    35        50     210179 5.29477e+08
#               3501020 2021S05023501020    South Dundas  521.542    35        30     154406 5.42376e+08

# Export aligned shapefile
writeVector(ccs_vect_proj, file.path(ccs_root, "ccs_reproj_tempscope.shp"))

#------ CAR ------#
car_vect <- vect(car_file)
plot(car_vect)
car_vect

# FOR 5 PROVINCES:
# class       : SpatVector
# geometry    : polygons
# dimensions  : 40, 9  (geometries, attributes)
# extent      : 3689321, 7581711, 659305, 3539818  (xmin, xmax, ymin, ymax)
# source      : lcar000b21a_e_5prov.shp
# coord. ref. : NAD83 / Statistics Canada Lambert (EPSG:3347)
# names       : CARUID         DGUID        CARENAME        CARFNAME LANDAREA PRUID num_parts  Shape_Leng  Shape_Area
# type        :  <chr>         <chr>           <chr>           <chr>    <num> <chr>     <num>       <num>       <num>
# values      :   3501 2021S05013501 Southern Ontar~ RÃ©gion du Sud~  21492.2    35      1717 2.99777e+06 2.29304e+10
#                 3502 2021S05013502 Western Ontari~ RÃ©gion de l'O~    26745    35       943 2.13032e+06 2.87087e+10
#                 3503 2021S05013503 Central Ontari~ RÃ©gion du Cen~  37659.8    35     12892  7.2327e+06 4.31215e+10

# FOR TEMPERATE SCOPE:
# class       : SpatVector
# geometry    : polygons
# dimensions  : 39, 9  (geometries, attributes)
# extent      : 3689321, 7581711, 659305, 3539818  (xmin, xmax, ymin, ymax)
# source      : lcar000b21a_e_tempscope.shp
# coord. ref. : NAD83 / Statistics Canada Lambert (EPSG:3347)
# names       : CARUID         DGUID        CARENAME        CARFNAME LANDAREA PRUID num_parts  Shape_Leng  Shape_Area
# type        :  <chr>         <chr>           <chr>           <chr>    <num> <chr>     <num>       <num>       <num>
# values      :   3501 2021S05013501 Southern Ontar~ RÃ©gion du Sud~  21492.2    35      1717 2.99777e+06 2.29304e+10
#                 3502 2021S05013502 Western Ontari~ RÃ©gion de l'O~    26745    35       943 2.13032e+06 2.87087e+10
#                 3503 2021S05013503 Central Ontari~ RÃ©gion du Cen~  37659.8    35     12892  7.2327e+06 4.31215e+10

# Reproject CCS shapefile to match reference raster CRS
car_vect_proj <- project(car_vect, sa)
car_vect_proj
plot(car_vect_proj)

# FOR 5 PROVINCES:
# class       : SpatVector
# geometry    : polygons
# dimensions  : 40, 9  (geometries, attributes)
# extent      : -2320580, 1586368, 271563.3, 2866290  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# names       : CARUID         DGUID        CARENAME        CARFNAME LANDAREA PRUID num_parts  Shape_Leng  Shape_Area
# type        :  <chr>         <chr>           <chr>           <chr>    <num> <chr>     <num>       <num>       <num>
# values      :   3501 2021S05013501 Southern Ontar~ RÃ©gion du Sud~  21492.2    35      1717 2.99777e+06 2.29304e+10
#                 3502 2021S05013502 Western Ontari~ RÃ©gion de l'O~    26745    35       943 2.13032e+06 2.87087e+10
#                 3503 2021S05013503 Central Ontari~ RÃ©gion du Cen~  37659.8    35     12892  7.2327e+06 4.31215e+10 

# FOR TEMPERATE SCOPE:
# class       : SpatVector
# geometry    : polygons
# dimensions  : 39, 9  (geometries, attributes)
# extent      : -2320580, 1586368, 271563.3, 2866290  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# names       : CARUID         DGUID        CARENAME        CARFNAME LANDAREA PRUID num_parts  Shape_Leng  Shape_Area
# type        :  <chr>         <chr>           <chr>           <chr>    <num> <chr>     <num>       <num>       <num>
# values      :   3501 2021S05013501 Southern Ontar~ RÃ©gion du Sud~  21492.2    35      1717 2.99777e+06 2.29304e+10
#                 3502 2021S05013502 Western Ontari~ RÃ©gion de l'O~    26745    35       943 2.13032e+06 2.87087e+10
#                 3503 2021S05013503 Central Ontari~ RÃ©gion du Cen~  37659.8    35     12892  7.2327e+06 4.31215e+10
                
# Export aligned shapefile
writeVector(car_vect_proj, file.path(car_root, "car_reproj_tempscope.shp"))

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

# FOR 5 PROVINCES:
# class       : SpatRaster
# size        : 86539, 130223, 1  (nrow, ncol, nlyr)
# resolution  : 30, 30  (x, y)
# extent      : -2321003, 1585687, 270327.4, 2866497  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# source      : spat_52f029cf51aa_21232_o8up7yuDdJ6XHBX.tif
# varname     : class_study_area_aligned_cnvc_Dec2025
# categories  : CCSUID
# name        :  CCSUID
# min value   : 3501005
# max value   : 5959007

# FOR TEMPERATE SCOPE: 
# class       : SpatRaster
# size        : 86539, 130223, 1  (nrow, ncol, nlyr)
# resolution  : 30, 30  (x, y)
# extent      : -2321003, 1585687, 270327.4, 2866497  (xmin, xmax, ymin, ymax)
# coord. ref. : North_America_Albers_Equal_Area_Conic (ESRI:102008)
# source      : spat_52f037197d6_21232_USRUenhvkoHhg0e.tif
# varname     : class_study_area_aligned_cnvc_Dec2025
# categories  : CCSUID
# name        :  CCSUID
# min value   : 3501005
# max value   : 5957022

# Make categorical
#ccs_rast <- as.factor(ccs_rast)
#plot(ccs_rast)

# export a lookup table for future analyses
ccs_lookup <- levels(ccs_rast)[[1]]

write_csv(ccs_lookup, file.path(ccs_root, "ccs_aligned_tempscope_rast_lookup_Dec2026.csv"))

# Save the raster as unsigned integer
ccs_out_path <- file.path(ccs_root, "ccs_aligned_tempscope_rast.tif")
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
# source      : spat_52f06d999_21232_DvggOkjkTOQeAAI.tif
# varname     : class_study_area_aligned_cnvc_Dec2025
# categories  : CARUID
# name        : CARUID
# min value   :   3501
# max value   :   5908

# Make categorical
#car_rast <- as.factor(car_rast)
#plot(car_rast)

# Save the raster as unsigned integer
car_out_path <- file.path(car_root, "car_aligned_tempscope_rast.tif")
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
# Uses count() and slice_max() to identify the most frequently occurring parent 
#    for each ecological unit

# Read shapefile
#nef <- st_read("R:/CanadianGrasslands/processeddatasets/boundaries/national-ecological-framework-for-canada/Ecodistricts/archive/ecodistricts_clean_Jun2026.shp")
#nef <- st_read("R:/CanadianGrasslands/processeddatasets/boundaries/national-ecological-framework-for-canada/Ecodistricts/ecodistricts_clean_class_sa.shp")
nef <- st_read("R:/CanadianGrasslands/processeddatasets/boundaries/national-ecological-framework-for-canada/Ecodistricts/ecodistricts_class_study_area_Oct2026.shp")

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
st_write(violations, file.path(proc_data_dir, "nef_hierarchy_violations_Oct2026_classSA.shp"), delete_layer = TRUE)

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

#####################################################################
#####################################################################

# Check for hierarchy violations for CCS/CAR/provinces

# The code below tests three conditions:
#    - Containment: Every child polygon is entirely contained within exactly one parent polygon.
#    - Boundary alignment: No child polygon crosses a parent boundary.
#    - Coverage: The combined child polygons cover the same geographic area as their parents, 
#                without gaps or overlaps.

# load province shapefile
prov_file <- "R:/CanadianGrasslands/existingdatasets/Boundaries/census-provinces-2021/lpr_000b21a_e.shp"
prov <- vect(prov_file)

# Convert to sf and use a common CRS
CCS <- st_as_sf(ccs_vect_proj)
CAR <- st_transform(st_as_sf(car_vect_proj), st_crs(CCS))
prov <- st_transform(st_as_sf(prov), st_crs(CCS))

# Check geometry validity
sapply(list(CCS = CCS, CAR = CAR, prov = prov), function(x) all(st_is_valid(x)))

# Count invalid geometries in each layer
sapply(list(CCS = CCS, CAR = CAR, prov = prov), function(x) sum(!st_is_valid(x)))

# Identify invalid polygons
invalid_ccs <- CCS[!st_is_valid(CCS), ]

# Plot the first invalid polygon
plot(st_geometry(invalid_ccs[1, ]), col = "lightblue", border = "red")

# Identify reasons for invalidity
CCS %>% mutate(validity = st_is_valid(geometry, reason = TRUE)) %>%
  st_drop_geometry() %>% count(validity)

#                                                     validity   n
# 1 Ring Self-intersection[-265351.582077401 1243244.17378703]   1
# 2 Ring Self-intersection[-425199.481807293 1257887.94376629]   1
# 3 Ring Self-intersection[-500299.833335829 1423373.38230306]   1
# 4 Ring Self-intersection[-683654.978616255 1557619.94062223]   1
# 5  Ring Self-intersection[1187134.82947501 690833.081372408]   1
# 6  Ring Self-intersection[1193351.32284451 665355.799687393]   1
# 7                                             Valid Geometry 873

CAR %>% mutate(validity = st_is_valid(geometry, reason = TRUE)) %>%
  st_drop_geometry() %>% count(validity)

#                                                    validity  n
# 1 Ring Self-intersection[1187134.82947501 690833.081372408]  1
# 2 Ring Self-intersection[1193351.32284451 665355.799687393]  1
# 3                                            Valid Geometry 38

prov %>% mutate(validity = st_is_valid(geometry, reason = TRUE)) %>%
  st_drop_geometry() %>% count(validity)

#                                                    validity  n
# 1  Ring Self-intersection[1193351.32276502 665355.79972051]  1
# 2 Ring Self-intersection[1247634.73740741 3580027.43866322]  1
# 3                                            Valid Geometry 11

# Repair invalid geometries
CCS <- st_make_valid(CCS)
CAR <- st_make_valid(CAR)
prov <- st_make_valid(prov)

# Verify repairs
sapply(list(CCS = CCS, CAR = CAR, prov = prov), function(x) all(st_is_valid(x)))

# define function to check hierarchy
check_hierarchy <- function(child, parent, tolerance = 10) { # coverage tolerance = 10 m2
  # Require a projected CRS with metre units
  stopifnot(!st_is_longlat(child), st_crs(child) == st_crs(parent))
  
  # Identify parent polygons that completely cover each child
  matches <- st_covered_by(child, parent)
  n_parents <- lengths(matches)
  
  # Identify children that intersect multiple parents
  intersections <- st_intersects(child, parent)
  n_intersections <- lengths(intersections)
  
  # Compare combined geographic coverage
  child_union <- st_union(st_geometry(child))
  parent_union <- st_union(st_geometry(parent))

  # Calculate total area of gaps and excess coverage
  missing_area <- sum(st_area(st_difference(parent_union, child_union)))
  extra_area <- sum(st_area(st_difference(child_union, parent_union)))
  
  # Check overlapping polygons within each layer
  child_overlap <- st_overlaps(child)
  parent_overlap <- st_overlaps(parent)
  
  # Summarize results
  summary <- tibble(
    test = c("Children contained in exactly one parent",
             "Children intersecting multiple parents",
             "Missing coverage (m2)",
             "Extra coverage (m2)",
             "Overlapping child features",
             "Overlapping parent features"),
    value = c(sum(n_parents == 1),
              sum(n_intersections > 1),
              as.numeric(missing_area),
              as.numeric(extra_area),
              sum(lengths(child_overlap) > 0),
              sum(lengths(parent_overlap) > 0)),
    expected = c(nrow(child), 0, 0, 0, 0, 0)
  )
  
  list(
    summary = summary %>% mutate(pass = abs(value - expected) <=
                                   if_else(str_detect(test, "coverage"), tolerance, 0)),
    child_violations = child %>%
      mutate(n_parents = n_parents, n_intersections = n_intersections) %>%
      filter(n_parents != 1 | n_intersections > 1),
    parent_matches = matches
  )
}

# Check both hierarchy levels

# CCS should nest within CAR
ccs_car <- check_hierarchy(CCS, CAR)

# CAR should nest within provinces
car_prov <- check_hierarchy(CAR, prov)

# View results
ccs_car$summary
car_prov$summary

# Inspect problematic features
ccs_car$child_violations
car_prov$child_violations

# Identify which hierarchy rules fail

# Combined summary
bind_rows(
  ccs_car$summary %>% mutate(hierarchy = "CCS --> CAR"),
  car_prov$summary %>% mutate(hierarchy = "CAR --> prov")
) %>%
  select(hierarchy, everything())

# with or without repairing invalid geometries (1 or 10 m2 tolerance):
#   hierarchy    test                                       value expected pass 
# 1 CCS --> CAR  Children contained in exactly one parent     879      879 TRUE
# 2 CCS --> CAR  Children intersecting multiple parents       411        0 FALSE
# 3 CCS --> CAR  Missing coverage (m2)                          0        0 TRUE
# 4 CCS --> CAR  Extra coverage (m2)                            0        0 TRUE
# 5 CCS --> CAR  Overlapping child features               2   e 0        0 FALSE # T after repair
# 6 CCS --> CAR  Overlapping parent features              0              0 TRUE 
# 7 CAR --> prov Children contained in exactly one parent 4   e 0       40 FALSE
# 8 CAR --> prov Children intersecting multiple parents   2.6 e 1        0 FALSE
# 9 CAR --> prov Missing coverage (m2)                    5.97e12        0 FALSE
# 10 CAR --> prov Extra coverage (m2)                      0              0 TRUE
# 11 CAR --> prov Overlapping child features               0              0 TRUE 
# 12 CAR --> prov Overlapping parent features              0              0 TRUE

# plot only CCS polygons that are not completely contained within exactly one CAR
ccs_violations <- ccs_car$child_violations %>%
  filter(n_parents != 1)

ggplot() +
  geom_sf(data = CAR, fill = NA, color = "grey60") +
  geom_sf(data = ccs_violations, fill = "red", color = "red", alpha = 0.5) +
  geom_sf_text(data = ccs_violations, aes(label = CCSUID), size = 3, check_overlap = TRUE) +
  theme_minimal() +
  labs(title = "CCS polygons violating CAR containment")

# create a lookup table showing which CAR and province contain each CCS

# Identify containing CAR and province for each CCS
car_matches <- st_covered_by(CCS, CAR)
prov_matches <- st_covered_by(CCS, prov)

# Create lookup table
ccs_lookup <- CCS %>%
  st_drop_geometry() %>%
  mutate(
    CAR_row = sapply(car_matches, function(x) if (length(x) == 1) x else NA_integer_),
    prov_row = sapply(prov_matches, function(x) if (length(x) == 1) x else NA_integer_),
    n_CAR = lengths(car_matches),
    n_prov = lengths(prov_matches)
  ) %>%
  mutate(
    CARUID = CAR$CARUID[CAR_row],
    PRUID = prov$PRUID[prov_row]
  ) %>%
  select(CCSUID, CARUID, PRUID, n_CAR, n_prov)

# View table
View(ccs_lookup)

# CCS polygons not contained within exactly one CAR or province
ccs_lookup %>%
  filter(n_CAR != 1 | n_prov != 1)

# Number of CCS polygons per CAR and province
ccs_lookup %>%
  count(PRUID, CARUID, name = "n_CCS") %>%
  arrange(PRUID, CARUID)

# try another way:

# Function to identify parent with greatest area overlap
get_parent_overlap <- function(child, parent, parent_id) {
  overlaps <- st_intersection(
    child %>% mutate(child_row = row_number()) %>% select(child_row),
    parent %>% select(all_of(parent_id))
  )
  
  overlaps %>%
    mutate(overlap_area = as.numeric(st_area(geometry))) %>%
    st_drop_geometry() %>%
    group_by(child_row) %>%
    slice_max(overlap_area, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(child_row, all_of(parent_id), overlap_area)
}

# Calculate best-matching CAR and province
car_overlap <- get_parent_overlap(CCS, CAR, "CARUID")
prov_overlap <- get_parent_overlap(CCS, prov, "PRUID")

# Create lookup table with overlap percentages
ccs_lookup_overlap <- CCS %>%
  mutate(child_row = row_number(),
         CCS_area = as.numeric(st_area(geometry))) %>%
  st_drop_geometry() %>%
  select(child_row, CCSUID, CCS_area) %>%
  left_join(car_overlap, by = "child_row") %>%
  rename(CAR_overlap_area = overlap_area) %>%
  left_join(prov_overlap, by = "child_row") %>%
  rename(prov_overlap_area = overlap_area) %>%
  mutate(
    pct_CAR = 100 * CAR_overlap_area / CCS_area,
    pct_prov = 100 * prov_overlap_area / CCS_area
  ) %>%
  select(CCSUID, CARUID, PRUID, pct_CAR, pct_prov)

# Examine polygons with imperfect overlap
ccs_lookup_overlap %>%
  filter(pct_CAR < 99.999 | pct_prov < 99.999)

# export to csv
write.csv(ccs_lookup_overlap, file.path(ccs_root, "ccs_lookup_table_percentoverlap_Dec2026.csv"))

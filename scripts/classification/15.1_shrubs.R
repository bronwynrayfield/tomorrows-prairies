
###################################################################################
##               ANALYSIS: ASSESSING SHRUB AGREEMENT AND AGREA                   ##
###################################################################################

##----------------------- Alison Long - Nov 2026 -------------------------

# STEP 15: Calculate pixelwise counts of shrub class and

# excluding datasets that have a shrub class but are non-independent:
#    - excluded CEC NALCMS (included NRCan LCC)
#    - excluded ACI 2024 (included ACI 2025)

# load packages
library(readxl)
library(terra)
library(sf)
library(tidyverse)

# if running on SageMaker
library(paws)

################## SETUP FOR RUNNING ON NIMBUS #################

# Set the temporary directory to a drive with sufficient space
terraOptions(tempdir = "R:/CanadianGrasslands/WG_classification/scratch")

####--- DIRECTORIES ---####

# pilot area
pa_dir <- "R:/CanadianGrasslands/processeddatasets/pilotarea"

# study area
sa_dir <- "R:/CanadianGrasslands/processeddatasets/studyarea"

# processed data
proc_data_dir <- "R:/CanadianGrasslands/WG_Classification/processed"

####--- Files ---####
# Pilot Area
pa_file <- file.path(pa_dir, "pilot_area_aligned_cnvc_Jan2026.tif")

# Study Area
sa_file <- file.path(sa_dir, "class_study_area_aligned_cnvc_Dec2025.tif")

# file paths and metadata
metadata_file <- file.path(proc_data_dir, "metadata_shrub_classes.xlsx")

# load 
metadata <- read_excel(metadata_file)

#----------- Load data
head(metadata)

# Check required columns exist
stopifnot(all(c("raster_name", "nimbus_file_path") %in% names(metadata)))

# Create named vector of raster paths (Nimbus)
raster_paths <- setNames(
  metadata$nimbus_file_path,
  metadata$raster_name)

# Load all rasters into a named list
rasters <- lapply(raster_paths, rast)

# List loaded raster names
names(rasters)

# create raster stack
raster_stack <- rast(metadata$nimbus_file_path)

# Apply layer names from metadata
names(raster_stack) <- metadata$raster_name

#----------- Check that all rasters have identical geometry
# Use the first raster as the reference
ref <- rasters[[1]]

alignment_check <- tibble(
  raster = names(rasters),
  aligned = sapply(
    rasters,
    function(x) compareGeom(
      ref,
      x,
      crs = TRUE,
      ext = TRUE,
      rowcol = TRUE,
      res = TRUE,
      stopOnError = FALSE
    )
  )
)

alignment_check

########################### SETUP FOR RUNNING ON SAGEMAKER #############################

# temporary directory
tmp_root <- file.path(Sys.getenv("HOME"), "r_tmp3")
local_dir    <- file.path(tmp_root, "data")
dir.create(local_dir, recursive = TRUE)

# Set terra options
terraOptions(
  tempdir = file.path(tmp_root, "terra"),
  memfrac = 0.8, 
  progress = 1)

# Force a fresh run instead of silently re-using old scratch outputs
FORCE_REBUILD <- TRUE

####--- DIRECTORIES ---####

# processed data
proc_data_dir <- "s3://sagemaker-gst-stage.sharing/alison-long/tomorrows-prairies/processed"

####--- Files ---####

# file paths and metadata
metadata_file <- file.path(proc_data_dir, "metadata/metadata_shrub_classes.xlsx")

# s3 <- paws.storage::s3()
# 
# obj <- s3$get_object(
#   Bucket = "sagemaker-gst-stage.sharing",
#   Key = "alison-long/tomorrows-prairies/processed/metadata/metadata_shrub_classes.xlsx"
# )
# 
# writeBin(
#   obj$Body,
#   "/tmp/metadata_shrub_classes.xlsx"
# )
# 
# metadata <- read_excel("/tmp/metadata_shrub_classes.xlsx")

## ---- Reusable helper function for reading rasters ---- ##
s3 <- paws.storage::s3()

read_s3_raster <- function(s3_file_path) {
  
  s3_uri <- sub("^s3://", "", s3_file_path)
  
  bucket <- sub("/.*", "", s3_uri)
  key <- sub("^[^/]*/", "", s3_uri)
  
  tmp_file <- tempfile(fileext = ".tif")
  
  obj <- s3$get_object(
    Bucket = bucket,
    Key = key
  )
  
  writeBin(obj$Body, tmp_file)
  
  terra::rast(tmp_file)
}


# reusable function to upload files
upload_file_s3 <- function(local_file, s3_path) {
  
  s3_uri <- sub("^s3://", "", s3_path)
  
  bucket <- sub("/.*", "", s3_uri)
  key    <- sub("^[^/]*/", "", s3_uri)
  
  raw_data <- readBin(
    local_file,
    what = "raw",
    n = file.info(local_file)$size
  )
  
  s3$put_object(
    Bucket = bucket,
    Key = key,
    Body = raw_data
  )
}

# reusable function to upload rasters
upload_raster_to_s3 <- function(
    r,
    bucket,
    key,
    datatype = "INT1U"
) {
  
  tmp_file <- tempfile(fileext = ".tif")
  
  writeRaster(
    r,
    tmp_file,
    overwrite = TRUE,
    wopt = list(
      datatype = datatype,
      gdal = c(
        "COMPRESS=ZSTD",
        "TILED=YES",
        "BIGTIFF=YES"
      )
    )
  )
  
  file_size <- file.info(tmp_file)$size
  
  raw_file <- readBin(
    tmp_file,
    what = "raw",
    n = file_size
  )
  
  s3 <- paws.storage::s3()
  
  s3$put_object(
    Bucket = bucket,
    Key = key,
    Body = raw_file
  )
  
  invisible(
    paste0("s3://", bucket, "/", key)
  )
}

## ---- Load metadata ---- ##
#log_msg("Reading metadata from: ", metadata_file)

s3_uri <- sub("^s3://", "", metadata_file)

bucket <- sub("/.*", "", s3_uri)
key <- sub("^[^/]*/", "", s3_uri)

s3 <- paws.storage::s3()

obj <- s3$get_object(Bucket = bucket, Key = key)

writeBin(obj$Body, "/tmp/metadata_shrub_classes.xlsx")

metadata <- read_excel("/tmp/metadata_shrub_classes.xlsx")

rfiles_s3 <- setNames(metadata$s3_file_path, metadata$raster_name)

stopifnot(!anyDuplicated(metadata$raster_name))

#log_msg("Metadata rows loaded: ", nrow(metadata))

## ---- Download rasters locally ---- ##
message("Downloading rasters locally...")
#log_msg("Downloading rasters locally")

download_files <- function(files_named) {
  
  if (length(files_named) == 0)
    return(setNames(character(0), character(0)))
  
  sapply(names(files_named), function(nm) {
    
    #log_msg("Processing raster: ", nm)
    #log_msg("S3 path: ", files_named[[nm]])
    
    crop_file <- file.path(local_dir, paste0(nm, ".tif"))
    
    if (!file.exists(crop_file) || FORCE_REBUILD) {
      
      # download and read raster from S3
      r <- read_s3_raster(files_named[[nm]])
      
      # crop + mask to pilot
      #r <- crop(r, pilot)
      #r <- mask(r, pilot)
      
      writeRaster(
        r,
        crop_file,
        overwrite = TRUE,
        wopt = list(
          gdal = c(
            "COMPRESS=ZSTD",
            "TILED=YES",
            "BIGTIFF=YES"
          )
        )
      )
      
      rm(r)
      gc()
    }
    
    crop_file
    
  }, USE.NAMES = TRUE)
  
}

rfiles_local <- download_files(rfiles_s3)

#log_msg("All rasters downloaded locally")

## ---- Confirm raster alignment ---- ##
message("Checking alignment...")
#log_msg("Checking raster alignment")

template <- rast(rfiles_local[[1]])

aligned_ok <- all(sapply(rfiles_local, function(f) {
  r <- rast(f)
  compareGeom(r, template, stopOnError = FALSE)
}))

if (!aligned_ok) {
  stop("Rasters are NOT perfectly aligned. You must align them.")
}

message("Rasters confirmed aligned — skipping resampling")
#log_msg("Rasters confirmed aligned — skipping resampling")

## ---- Build raster stack ---- ##
#log_msg("Building raster stack")

raster_stack <- rast(rfiles_local)
n_rasters <- nlyr(raster_stack)

names(raster_stack) <- names(rfiles_local)
ras_names <- names(raster_stack)

str(rfiles_local)
rasters <- lapply(rfiles_local, rast)

##################### PRESENCE AND ABSENCE COUNTS ####################

#------------- plot rasters
# reduce resolution for plotting
plot(raster_stack)

#plot(aggregate(raster_stack, fact = 200), nc = 3)

#------ confirm raster values
bind_rows(
  lapply(names(rasters), function(nm) {
    freq(rasters[[nm]]) |>
      as.data.frame() |>
      mutate(raster = nm)
  }))

#    layer value      count        raster
# 1      1     0 2662915935 aci2025_shrub
# 2      1     1   88136783 aci2025_shrub
# 3      1     0  692094934    pudl_shrub
# 4      1     1   20456239    pudl_shrub
# 5      1     0 4121891739     lcc_shrub
# 6      1     1  309979779     lcc_shrub
# 7      1     0 4168449603     esa_shrub
# 8      1     1  264149618     esa_shrub
# 9      1     0  260734390     pli_shrub
# 10     1     1    6369889     pli_shrub
# 11     1     0   22102272    plvi_shrub
# 12     1     1    1134714    plvi_shrub
# 13     1     0  120628498     mgi_shrub
# 14     1     1   14920433     mgi_shrub

#-------- pixelwise presence counts

# Count number of rasters with value == 1 at each pixel
# presence_count <- app(
#   raster_stack,
#   fun = function(x) sum(x == 1, na.rm = TRUE))

presence_count <- sum(raster_stack, na.rm = TRUE)

# Plot
plot(presence_count,
     main = "Number of datasets indicating shrub presence")

# Number of datasets indicating shrub presence (with NA handling)
presence_count <- app(
  raster_stack,
  fun = function(x) {
    if (all(is.na(x))) NA else sum(x, na.rm = TRUE)})

# Number of datasets indicating shrub absence
absence_count <- app(
  raster_stack,
  fun = function(x) {
    if (all(is.na(x))) NA else sum(x == 0, na.rm = TRUE)})

# Number of datasets with coverage
coverage_count <- app(
  raster_stack,
  fun = function(x) {
    if (all(is.na(x))) NA else sum(!is.na(x))})

# Plot
plot(coverage_count,
     main = "Number of datasets with coverage")

# check that all are equal
all.equal(
  values(coverage_count),
  values(presence_count) + values(absence_count))

#----- calculate proportions

presence_prop <- presence_count / coverage_count
absence_prop  <- absence_count / coverage_count

# Plot
plot(presence_prop,
     main = "Proportion of datasets indicating shrub presence")

## ---- Save outputs to s3 ---- ##

upload_raster_to_s3(
  presence_count,
  bucket = "sagemaker-gst-stage.sharing",
  key = "alison-long/tomorrows-prairies/results/shrub_analysis/presence_count.tif")

upload_raster_to_s3(
  absence_count,
  bucket = "sagemaker-gst-stage.sharing",
  key = "alison-long/tomorrows-prairies/results/shrub_analysis/absence_count.tif")

upload_raster_to_s3(
  coverage_count,
  bucket = "sagemaker-gst-stage.sharing",
  key = "alison-long/tomorrows-prairies/results/shrub_analysis/coverage_count.tif")

upload_raster_to_s3(
  presence_prop,
  bucket = "sagemaker-gst-stage.sharing",
  key = "alison-long/tomorrows-prairies/results/shrub_analysis/presence_prop_simple.tif")



###################################################################################
##           SUMMARY: SPATIAL AGREEMENT (BINARY GRASS VS NON-GRASS)              ##
###################################################################################

##----------------------- Alison Long - December 2026 -------------------------

# STEP 6: Summarize pairwise spatial agreement metrics that assess similarities and 
#         differences among existing grassland datasets. Aggregate CCS and ecodistricts
#         to report coarser summary data.

## ---- Load libraries ---- ##
library(tidyverse)
library(readxl)

## ---- Set directories ---- ##

# Set directories
results_dir <- file.path("R:/CanadianGrasslands/WG_Classification/results/spatial_agreement_analysis/outputs_binary_pairwise")

# Results file
results_file <- file.path(results_dir, "results_binary_ecodistrict_CCS_tempscope_18Dec2026/pairwise_binary_spatial_agreement_ecodist_CCS_18Dec2026.csv")

# CCS/CAR file
cens_file <- file.path("R:/CanadianGrasslands/processeddatasets/boundaries/census-consolidated-subdivisions/ccs_lookup_table_percentoverlap_Dec2026.xlsx")

# NEFC file
nefc_file <- file.path("R:/CanadianGrasslands/processeddatasets/boundaries/national-ecological-framework-for-canada/ecodistricts_clean_aligned_Oct2026_classSA_ExportTable1_TableToExcel.xlsx")

## ---- Load data ---- ##

# Load results file
pairwise_long <- read.csv(results_file)

cens <- read_xlsx(cens_file)
nefc <- read_xlsx(nefc_file)

#---------- define function to calculate agreement metrics ----------#
# reproduces the metric definitions in previous script, including treatment of zero denominators

# Calculate agreement metrics from aggregated confusion-matrix counts
calc_metrics <- function(df) {
  df %>%
    mutate(
      across(c(n11, n10, n01, n00), as.double),
      N = n11 + n10 + n01 + n00,
      d_jaccard = case_when(
        N == 0 ~ NA_real_,
        n11 + n10 + n01 == 0 ~ 0,
        TRUE ~ 1 - n11 / (n11 + n10 + n01)
      ),
      d_sorensen = case_when(
        N == 0 ~ NA_real_,
        2*n11 + n10 + n01 == 0 ~ 0,
        TRUE ~ 1 - 2*n11 / (2*n11 + n10 + n01)
      ),
      f1 = case_when(
        N == 0 | 2*n11 + n10 + n01 == 0 ~ NA_real_,
        TRUE ~ 2*n11 / (2*n11 + n10 + n01)
      ),
      po = if_else(N > 0, (n11 + n00) / N, NA_real_),
      pe = if_else(N > 0,
                   ((n11 + n10)*(n11 + n01) + (n01 + n00)*(n10 + n00)) / N^2,
                   NA_real_
      ),
      kappa = if_else(!is.na(pe) & abs(1 - pe) > 1e-12,
                      (po - pe) / (1 - pe), NA_real_),
      denom_mcc = sqrt((n11+n10)*(n11+n01)*(n00+n10)*(n00+n01)),
      mcc = if_else(denom_mcc > 0,
                    (n11*n00 - n10*n01) / denom_mcc, NA_real_)
    ) %>%
    select(-po, -pe, -denom_mcc)
}

#--------- define function to aggregate counts by hierarchy ------------#
# joins the child-level results to the lookup table, sums counts for each parent region and raster pair, and recalculates the metrics
aggregate_hierarchy <- function(pairwise_long, lookup, child_type, child_id, parent_id, parent_type) {
  
  # Standardize lookup IDs as character
  lookup_clean <- lookup %>%
    st_drop_geometry_if_present() %>%
    transmute(
      child_id = as.character(.data[[child_id]]),
      parent_id = as.character(.data[[parent_id]])
    )
  
  # Check for missing IDs and duplicate child mappings
  if (anyNA(lookup_clean$child_id) || anyNA(lookup_clean$parent_id))
    stop("Missing child or parent IDs in lookup: ", parent_type)
  
  if (anyDuplicated(lookup_clean$child_id))
    stop("Duplicate child IDs in lookup: ", parent_type)
  
  # Extract child-level results
  child_data <- pairwise_long %>%
    filter(region_type == child_type) %>%
    mutate(region_id = as.character(region_id))
  
  if (nrow(child_data) == 0)
    stop("No results found for region_type: ", child_type)
  
  # Check lookup coverage
  missing_ids <- setdiff(unique(child_data$region_id), lookup_clean$child_id)
  
  if (length(missing_ids) > 0)
    stop("Missing lookup IDs for ", parent_type, ": ",
         paste(head(missing_ids, 20), collapse = ", "))
  
  # Aggregate confusion-matrix counts
  child_data %>%
    left_join(lookup_clean, by = c("region_id" = "child_id")) %>%
    group_by(parent_id, raster_i, raster_j) %>%
    summarise(
      across(c(n11, n10, n01, n00), sum),
      .groups = "drop"
    ) %>%
    mutate(
      region_type = parent_type,
      region_id = parent_id
    ) %>%
    select(region_type, region_id, raster_i, raster_j, n11, n10, n01, n00) %>%
    calc_metrics() %>%
    select(region_type, region_id, raster_i, raster_j,
           n11, n10, n01, n00, d_jaccard, d_sorensen, kappa, f1, mcc, N)
}

# Helper to remove geometry if a lookup happens to be an sf object
st_drop_geometry_if_present <- function(x) {
  if (inherits(x, "sf")) sf::st_drop_geometry(x) else x
}

#------------ aggregate CCS into CAR and provinces -------------#

# CCS -> CAR
car_results <- aggregate_hierarchy(
  pairwise_long, cens,
  child_type = "ccs",
  child_id = "CCSUID",
  parent_id = "CARUID",
  parent_type = "car"
)

# CCS -> province
prov_results <- aggregate_hierarchy(
  pairwise_long, cens,
  child_type = "ccs",
  child_id = "CCSUID",
  parent_id = "PRUID",
  parent_type = "province"
)

#---------- aggregate ecodistricts into NEFC hierarchy -------------#

# Ecodistrict -> ecoregion
ecoregion_results <- aggregate_hierarchy(
  pairwise_long, nefc,
  child_type = "ecodistrict",
  child_id = "ECODISTRICT_ID",
  parent_id = "ECOREGION_ID",
  parent_type = "ecoregion"
)

# Ecodistrict -> ecoprovince
ecoprov_results <- aggregate_hierarchy(
  pairwise_long, nefc,
  child_type = "ecodistrict",
  child_id = "ECODISTRICT_ID",
  parent_id = "ECOPROVINCE_ID",
  parent_type = "ecoprovince"
)

# Ecodistrict -> ecozone
ecozone_results <- aggregate_hierarchy(
  pairwise_long, nefc,
  child_type = "ecodistrict",
  child_id = "ECODISTRICT_ID",
  parent_id = "ECOZONE_ID",
  parent_type = "ecozone"
)

#-------- combine all levels into one table ----------#

pairwise_all <- bind_rows(
  pairwise_long,
  car_results,
  prov_results,
  ecoregion_results,
  ecoprov_results,
  ecozone_results
)

# Summarize output
pairwise_all %>%
  group_by(region_type) %>%
  summarise(
    n_regions = n_distinct(region_id),
    n_comparisons = n(),
    .groups = "drop"
  )

#   region_type n_regions n_comparisons
# 1 car                47         12972
# 2 ccs               908        250608
# 3 ecodistrict       534        147384
# 4 ecoprovince        27          7452
# 5 ecoregion          81         22356
# 6 ecozone            11          3036
# 7 global              1           276
# 8 province            9          2484

#------------ validate aggregated counts -------------#

# Summarize counts by spatial level and raster pair
count_summary <- pairwise_all %>%
  group_by(region_type, raster_i, raster_j) %>%
  summarise(across(c(n11, n10, n01, n00), sum), .groups = "drop")

# Function to compare two spatial levels
compare_levels <- function(child_type, parent_type) {
  child <- count_summary %>%
    filter(region_type == child_type) %>%
    select(-region_type)
  
  parent <- count_summary %>%
    filter(region_type == parent_type) %>%
    select(-region_type)
  
  child %>%
    inner_join(parent, by = c("raster_i", "raster_j"),
               suffix = c("_child", "_parent")) %>%
    transmute(
      raster_i, raster_j,
      diff_n11 = n11_parent - n11_child,
      diff_n10 = n10_parent - n10_child,
      diff_n01 = n01_parent - n01_child,
      diff_n00 = n00_parent - n00_child
    )
}

# Census hierarchy
compare_levels("ccs", "car")
compare_levels("ccs", "province")

# Ecological hierarchy
compare_levels("ecodistrict", "ecoregion")
compare_levels("ecodistrict", "ecoprovince")
compare_levels("ecodistrict", "ecozone")

#------------ export combined results -----------#

# Save locally
write.csv(pairwise_all, file.path(results_dir, "pairwise_binary_spatial_agreement_aggregated_tempscope_21Dec2026.csv"))


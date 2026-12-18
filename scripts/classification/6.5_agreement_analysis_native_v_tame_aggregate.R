
###################################################################################
##         SUMMARY: SPATIAL AGREEMENT (NATIVE VS TAME VS NON-GRASS)              ##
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
results_dir <- file.path("R:/CanadianGrasslands/WG_Classification/results/spatial_agreement_analysis/outputs_nattam_pairwise")

# Results file
results_file <- file.path(results_dir, "results_nattam_ecodistrict_CCS_pilot_16Oct2026/pairwise_nattam_spatial_agreement_ecodist_CCS_16Oct2026.csv")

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
library(dplyr)
library(tidyr)

# Calculate multiclass metrics from nine confusion-matrix counts
calc_metrics_nt <- function(df) {
  
  count_cols <- c("c00", "c01", "c02", "c10", "c11", "c12", "c20", "c21", "c22")
  
  df %>%
    mutate(
      # Convert counts to double precision to prevent integer overflow
      across(all_of(count_cols), as.double),
      
      # Marginal totals
      row0 = c00 + c01 + c02,
      row1 = c10 + c11 + c12,
      row2 = c20 + c21 + c22,
      col0 = c00 + c10 + c20,
      col1 = c01 + c11 + c21,
      col2 = c02 + c12 + c22,
      N = row0 + row1 + row2,
      
      # Overall accuracy
      accuracy = if_else(N > 0, (c00 + c11 + c22) / N, NA_real_),
      
      # Cohen's multiclass kappa
      pe = if_else(N > 0,
                   (row0*col0 + row1*col1 + row2*col2) / N^2,
                   NA_real_
      ),
      kappa = if_else(!is.na(pe) & abs(1 - pe) > 1e-12,
                      (accuracy - pe) / (1 - pe), NA_real_),
      
      # Class-specific Jaccard
      jaccard_class0 = if_else(row0 + col0 - c00 > 0,
                               c00 / (row0 + col0 - c00), NA_real_),
      jaccard_class1 = if_else(row1 + col1 - c11 > 0,
                               c11 / (row1 + col1 - c11), NA_real_),
      jaccard_class2 = if_else(row2 + col2 - c22 > 0,
                               c22 / (row2 + col2 - c22), NA_real_),
      
      # Class-specific F1
      f1_class0 = if_else(row0 + col0 > 0,
                          2*c00 / (row0 + col0), NA_real_),
      f1_class1 = if_else(row1 + col1 > 0,
                          2*c11 / (row1 + col1), NA_real_),
      f1_class2 = if_else(row2 + col2 > 0,
                          2*c22 / (row2 + col2), NA_real_),
      
      # Multiclass MCC
      mcc_num = N*(c00 + c11 + c22) -
        (row0*col0 + row1*col1 + row2*col2),
      mcc_denom = sqrt(
        (N^2 - (row0^2 + row1^2 + row2^2)) *
          (N^2 - (col0^2 + col1^2 + col2^2))
      ),
      mcc_multi = if_else(mcc_denom > 0,
                          mcc_num / mcc_denom, NA_real_)
    ) %>%
    rowwise() %>%
    mutate(
      # Macro averages exclude undefined classes
      jaccard_macro = {
        x <- c_across(c(jaccard_class0, jaccard_class1, jaccard_class2))
        if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
      },
      f1_macro = {
        x <- c_across(c(f1_class0, f1_class1, f1_class2))
        if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
      }
    ) %>%
    ungroup() %>%
    select(-pe, -mcc_num, -mcc_denom)
}

#--------- define function to aggregate counts by hierarchy ------------#
# joins the child-level results to the lookup table, sums counts for each parent region and raster pair, and recalculates the metrics

aggregate_hierarchy_nt <- function(data, lookup, child_type, child_id, parent_id, parent_type) {
  
  count_cols <- c("c00", "c01", "c02", "c10", "c11", "c12", "c20", "c21", "c22")
  
  # Remove geometry if lookup is an sf object
  if (inherits(lookup, "sf")) lookup <- sf::st_drop_geometry(lookup)
  
  # Prepare lookup
  lookup_clean <- lookup %>%
    transmute(
      child_id = as.character(.data[[child_id]]),
      parent_id = as.character(.data[[parent_id]])
    )
  
  # Validate lookup integrity
  if (anyNA(lookup_clean$child_id) || anyNA(lookup_clean$parent_id))
    stop("Missing IDs in lookup for ", parent_type)
  
  if (anyDuplicated(lookup_clean$child_id))
    stop("Duplicate child IDs in lookup for ", parent_type)
  
  # Extract child-level results
  child_data <- data %>%
    filter(region_type == child_type) %>%
    mutate(region_id = as.character(region_id))
  
  if (nrow(child_data) == 0)
    stop("No results found for ", child_type)
  
  # Verify all child IDs have a parent
  missing_ids <- setdiff(unique(child_data$region_id), lookup_clean$child_id)
  
  if (length(missing_ids) > 0)
    stop("Missing lookup IDs for ", parent_type, ": ",
         paste(head(missing_ids, 20), collapse = ", "))
  
  # Aggregate confusion-matrix counts and recalculate metrics
  child_data %>%
    left_join(lookup_clean, by = c("region_id" = "child_id")) %>%
    group_by(parent_id, raster_i, raster_j) %>%
    summarise(across(all_of(count_cols), ~ sum(as.double(.x))), .groups = "drop") %>%
    mutate(region_type = parent_type, region_id = parent_id) %>%
    select(region_type, region_id, raster_i, raster_j, all_of(count_cols)) %>%
    calc_multiclass_metrics() %>%
    select(
      region_type, region_id, raster_i, raster_j,
      all_of(count_cols),
      row0, row1, row2, col0, col1, col2,
      kappa, accuracy, jaccard_macro,
      jaccard_class0, jaccard_class1, jaccard_class2,
      f1_macro, f1_class0, f1_class1, f1_class2,
      mcc_multi, N
    )
}

# Helper to remove geometry if a lookup happens to be an sf object
st_drop_geometry_if_present <- function(x) {
  if (inherits(x, "sf")) sf::st_drop_geometry(x) else x
}

#------------ aggregate CCS into CAR and provinces -------------#

# CCS -> CAR
car_results <- aggregate_hierarchy_nt(
  pairwise_long, cens,
  child_type = "ccs",
  child_id = "CCSUID",
  parent_id = "CARUID",
  parent_type = "car"
)

# CCS -> province
prov_results <- aggregate_hierarchy_nt(
  pairwise_long, cens,
  child_type = "ccs",
  child_id = "CCSUID",
  parent_id = "PRUID",
  parent_type = "province"
)

#---------- aggregate ecodistricts into NEFC hierarchy -------------#

# Ecodistrict -> ecoregion
ecoregion_results <- aggregate_hierarchy_nt(
  pairwise_long, nefc,
  child_type = "ecodistrict",
  child_id = "ECODISTRICT_ID",
  parent_id = "ECOREGION_ID",
  parent_type = "ecoregion"
)

# Ecodistrict -> ecoprovince
ecoprov_results <- aggregate_hierarchy_nt(
  pairwise_long, nefc,
  child_type = "ecodistrict",
  child_id = "ECODISTRICT_ID",
  parent_id = "ECOPROVINCE_ID",
  parent_type = "ecoprovince"
)

# Ecodistrict -> ecozone
ecozone_results <- aggregate_hierarchy_nt(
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

#------------ validate aggregated counts -------------#

# Define confusion-matrix columns
count_cols <- c("c00", "c01", "c02", "c10", "c11", "c12", "c20", "c21", "c22")

# Summarize counts across all regions within each spatial level
count_summary <- pairwise_all %>%
  group_by(region_type, raster_i, raster_j) %>%
  summarise(across(all_of(count_cols), sum), .groups = "drop")

# Compare child and parent totals
compare_levels <- function(child_type, parent_type) {
  
  child <- count_summary %>%
    filter(region_type == child_type) %>%
    select(-region_type)
  
  parent <- count_summary %>%
    filter(region_type == parent_type) %>%
    select(-region_type)
  
  differences <- child %>%
    inner_join(parent, by = c("raster_i", "raster_j"),
               suffix = c("_child", "_parent"))
  
  # Calculate differences for all nine confusion-matrix cells
  for (col in count_cols) {
    differences[[paste0("diff_", col)]] <-
      differences[[paste0(col, "_parent")]] -
      differences[[paste0(col, "_child")]]
  }
  
  differences %>%
    select(raster_i, raster_j, starts_with("diff_"))
}

# Validate census hierarchy
ccs_car_check <- compare_levels("ccs", "car")
ccs_prov_check <- compare_levels("ccs", "province")

# Validate ecological hierarchy
eco_region_check <- compare_levels("ecodistrict", "ecoregion")
eco_prov_check <- compare_levels("ecodistrict", "ecoprovince")
eco_zone_check <- compare_levels("ecodistrict", "ecozone")

# Check that all differences are zero
checks <- list(
  ccs_car = ccs_car_check,
  ccs_prov = ccs_prov_check,
  eco_region = eco_region_check,
  eco_prov = eco_prov_check,
  eco_zone = eco_zone_check
)

sapply(checks, function(x) {
  all(as.matrix(select(x, starts_with("diff_"))) == 0)
})

# Validate count totals and metric ranges
pairwise_all %>%
  summarise(
    n_negative_counts = sum(if_any(all_of(count_cols), ~ .x < 0)),
    n_N_mismatch = sum(N != row0 + row1 + row2),
    n_accuracy_invalid = sum(accuracy < 0 | accuracy > 1, na.rm = TRUE),
    n_jaccard_invalid = sum(jaccard_macro < 0 | jaccard_macro > 1, na.rm = TRUE),
    n_f1_invalid = sum(f1_macro < 0 | f1_macro > 1, na.rm = TRUE),
    n_kappa_invalid = sum(kappa < -1 | kappa > 1, na.rm = TRUE),
    n_mcc_invalid = sum(mcc_multi < -1 | mcc_multi > 1, na.rm = TRUE)
  )

#------------ export combined results -----------#

write.csv(pairwise_all, file.path(results_dir, "pairwise_natvtam_spatial_agreement_aggregated_pilot_18Dec2026.csv"))

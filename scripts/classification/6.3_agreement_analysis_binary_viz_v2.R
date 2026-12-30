# ============================================================
# BINARY GRASSLAND SPATIAL AGREEMENT: VISUALIZATION
# ============================================================

# ---- 1. Packages ----
library(tidyverse)
library(sf)
library(terra)
library(ggrepel)
library(patchwork)
library(viridis)
library(scales)
library(readxl)

# ---- 2. Configuration ----

# Local directories
project_dir <- "R:/CanadianGrasslands"
results_dir <- file.path(project_dir, "WG_Classification/results/spatial_agreement_analysis/outputs_binary_pairwise/results_binary_ecodistrict_CCS_tempscope_18Dec2026")
fig_dir <- file.path(results_dir, "figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

# Pairwise agreement results
results_file <- file.path(results_dir, "pairwise_binary_spatial_agreement_ecodist_CCS_18Dec2026.csv")

# Polygon boundaries
ecodist_file <- file.path(project_dir, "processeddatasets/boundaries/national-ecological-framework-for-canada/Ecodistricts/ecodistricts_class_study_area_Oct2026.shp")
ccs_file <- file.path(project_dir, "processeddatasets/boundaries/census-consolidated-subdivisions/ccs_reproj_classSA.shp")

# Fields in polygon attributes matching pairwise_long$region_id
ecodist_id_col <- "ECODISTRICT_ID"
ccs_id_col <- "CCSUID"

# Optional dataset metadata
# Expected columns:
# raster, classification_method, vegetation_concept, data_source
metadata_file <- file.path(project_dir, "WG_Classification/metadata/metadata_for_pcoa_21Dec2026_draft.xlsx")

# Optional directory containing input binary rasters
raster_dir <- file.path(project_dir, "rasters/binary")

# Set TRUE if local input rasters are available
make_raster_figures <- TRUE

# Plot settings
plot_dpi <- 300
base_size <- 11
map_crs <- 3347  # NAD83 / Statistics Canada Lambert

theme_set(
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold"),
      plot.subtitle = element_text(color = "grey35"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
)

save_fig <- function(name, plot, width = 10, height = 7) {
  ggsave(file.path(fig_dir, paste0(name, ".png")),
         plot, width = width, height = height,
         dpi = plot_dpi, bg = "white")
}

# ---- 3. Load and validate results ----

pairwise_long <- read_csv(results_file, show_col_types = FALSE)

required_cols <- c(
  "region_type", "region_id", "raster_i", "raster_j",
  "n11", "n10", "n01", "n00", "N"
)

stopifnot(all(required_cols %in% names(pairwise_long)))

pairwise_long <- pairwise_long %>%
  mutate(
    region_type = as.character(region_type),
    region_id = as.character(region_id),
    across(c(n11, n10, n01, n00, N), as.numeric)
  )

# Recalculate metrics consistently from confusion-matrix counts
pairwise_long <- pairwise_long %>%
  mutate(
    union_grass = n11 + n10 + n01,
    d_jaccard = if_else(union_grass > 0,
                        1 - n11 / union_grass, NA_real_),
    similarity = 1 - d_jaccard,
    d_sorensen = if_else(2*n11 + n10 + n01 > 0,
                         1 - 2*n11/(2*n11 + n10 + n01), NA_real_),
    grass_prevalence = if_else(N > 0,
                               (2*n11 + n10 + n01)/(2*N), NA_real_),
    prevalence_difference = if_else(N > 0,
                                    abs(n10 - n01)/N, NA_real_),
    both_absent = N > 0 & union_grass == 0,
    valid_comparison = !is.na(similarity)
  )

# Check counts and unique region-pair combinations
stopifnot(
  all(pairwise_long$n11 >= 0, na.rm = TRUE),
  all(pairwise_long$n10 >= 0, na.rm = TRUE),
  all(pairwise_long$n01 >= 0, na.rm = TRUE),
  all(pairwise_long$n00 >= 0, na.rm = TRUE),
  all(abs(pairwise_long$N -
            rowSums(pairwise_long[c("n11", "n10", "n01", "n00")])) < 1e-6,
      na.rm = TRUE)
)

pairwise_long <- pairwise_long %>%
  mutate(pair = paste(raster_i, raster_j, sep = " vs "))

if (anyDuplicated(pairwise_long[c("region_type", "region_id", "pair")])) {
  stop("Duplicate region/dataset-pair combinations detected.")
}

# ---- 4. Load metadata ----

ras_names <- sort(unique(c(pairwise_long$raster_i,
                           pairwise_long$raster_j)))

if (file.exists(metadata_file)) {
  metadata <- read_xlsx(metadata_file)
  stopifnot("raster" %in% names(metadata))
  stopifnot(!anyDuplicated(metadata$raster))
} else {
  metadata <- tibble(raster = ras_names)
}

names(metadata)

for (nm in c("source_simp", "producing_org", "training", "class_approach_simp",
             "mapping_extent", "spat_res", "temp_res", "year_circa", "veg_concept",
             "shrub_approach")) {
  if (!nm %in% names(metadata)) metadata[[nm]] <- "Unknown"
}

metadata <- metadata %>%
  mutate(across(c(source_simp, producing_org, training, class_approach_simp, 
                  mapping_extent, spat_res, temp_res, year_circa, veg_concept,
                  shrub_approach),
                ~ replace_na(as.character(.x), "Unknown")))

# ---- 5. Load boundaries ----

ecodist <- st_read(ecodist_file, quiet = TRUE) %>%
  mutate(region_id = as.character(.data[[ecodist_id_col]])) %>%
  st_transform(map_crs)

ccs <- st_read(ccs_file, quiet = TRUE) %>%
  mutate(region_id = as.character(.data[[ccs_id_col]])) %>%
  st_transform(map_crs)

stopifnot(!anyDuplicated(ecodist$region_id))
stopifnot(!anyDuplicated(ccs$region_id))

# ============================================================
# FIGURE 1: FACETED INPUT RASTERS
# ============================================================

if (make_raster_figures) {
  
  raster_files <- file.path(raster_dir, paste0(ras_names, ".tif"))
  names(raster_files) <- ras_names
  
  if (!all(file.exists(raster_files))) {
    stop("Missing input rasters: ",
         paste(names(raster_files)[!file.exists(raster_files)],
               collapse = ", "))
  }
  
  # Aggregate for plotting only, preserving categorical values
  raster_plot_data <- purrr::imap_dfr(raster_files, function(f, nm) {
    r <- rast(f)
    r <- aggregate(r, fact = 20, fun = "modal", na.rm = TRUE)
    as_tibble(as.data.frame(r, xy = TRUE, na.rm = TRUE)) %>%
      rename(value = 3) %>%
      mutate(raster = nm)
  })
  
  raster_plot_data <- raster_plot_data %>%
    mutate(value = factor(value, levels = c(0, 1),
                          labels = c("Non-grass", "Grassland")))
  
  p1 <- ggplot(raster_plot_data, aes(x, y, fill = value)) +
    geom_raster() +
    facet_wrap(~ raster, ncol = 4) +
    scale_fill_manual(values = c("Non-grass" = "grey90",
                                 "Grassland" = "#26734D"),
                      na.value = "white") +
    coord_equal() +
    labs(title = "Input grassland classification datasets",
         fill = NULL) +
    theme_void() +
    theme(
      strip.text = element_text(face = "bold", size = 8),
      legend.position = "bottom",
      plot.title = element_text(face = "bold")
    )
  
  save_fig("Figure_1_Input_rasters", p1, 16,
           ceiling(length(ras_names)/4) * 3)
}

# ============================================================
# FIGURE 2: NATIONAL PAIRWISE AGREEMENT HEATMAP
# ============================================================

global <- pairwise_long %>%
  filter(region_type == "global")

# Construct symmetric similarity matrix
sim_mat <- matrix(NA_real_, length(ras_names), length(ras_names),
                  dimnames = list(ras_names, ras_names))

diag(sim_mat) <- 1

for (k in seq_len(nrow(global))) {
  i <- global$raster_i[k]
  j <- global$raster_j[k]
  sim_mat[i, j] <- global$similarity[k]
  sim_mat[j, i] <- global$similarity[k]
}

# Clustering requires a complete distance matrix.
# Undefined pairs are excluded from clustering only if none exist.
if (anyNA(sim_mat)) {
  warning("Undefined national Jaccard similarities: using alphabetical order.")
  raster_order <- ras_names
} else {
  hc <- hclust(as.dist(1 - sim_mat), method = "average")
  raster_order <- hc$labels[hc$order]
}

heatmap_df <- as_tibble(as.table(sim_mat)) %>%
  rename(raster_i = Var1, raster_j = Var2, similarity = n) %>%
  mutate(
    raster_i = factor(raster_i, levels = raster_order),
    raster_j = factor(raster_j, levels = rev(raster_order))
  )

p2 <- ggplot(heatmap_df, aes(raster_i, raster_j, fill = similarity)) +
  geom_tile(color = "white", linewidth = 0.3) +
  coord_equal() +
  scale_fill_viridis_c(
    option = "viridis", limits = c(0, 1),
    na.value = "grey85", name = "Jaccard\nsimilarity"
  ) +
  labs(
    title = "National pairwise grassland classification similarity",
    subtitle = "Jaccard similarity; datasets ordered by average-linkage clustering",
    x = NULL, y = NULL
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )

save_fig("Figure_2_National_similarity_heatmap", p2, 11, 9)

# ============================================================
# FIGURE 3: NATIONAL PCoA
# ============================================================

# PCoA requires complete pairwise distances
if (anyNA(sim_mat)) {
  warning("Skipping PCoA: national distance matrix contains undefined pairs.")
} else {
  
  dist_mat <- as.dist(1 - sim_mat)
  
  # Lingoes correction accommodates non-Euclidean distances
  pcoa <- cmdscale(dist_mat, k = 2, eig = TRUE, add = TRUE)
  
  positive_eig <- pcoa$eig[pcoa$eig > 0]
  axis_pct <- 100 * pcoa$eig[1:2] / sum(positive_eig)
  
  ord <- as_tibble(pcoa$points, rownames = "raster") %>%
    rename(PCoA1 = V1, PCoA2 = V2) %>%
    left_join(metadata, by = "raster")
  
  # Figure 3A: Classification methodology
  p3a <- ggplot(ord, aes(PCoA1, PCoA2,
                         color = classification_method)) +
    geom_point(size = 3.5) +
    geom_text_repel(aes(label = raster), size = 3,
                    max.overlaps = Inf) +
    coord_equal() +
    labs(
      title = "Dataset similarity by classification methodology",
      x = sprintf("PCoA 1 (%.1f%%)", axis_pct[1]),
      y = sprintf("PCoA 2 (%.1f%%)", axis_pct[2]),
      color = "Classification method"
    )
  
  save_fig("Figure_3A_PCoA_methodology", p3a, 11, 8)
  
  # Figure 3B: Vegetation concept
  p3b <- ggplot(ord, aes(PCoA1, PCoA2,
                         color = vegetation_concept)) +
    geom_point(size = 3.5) +
    geom_text_repel(aes(label = raster), size = 3,
                    max.overlaps = Inf) +
    coord_equal() +
    labs(
      title = "Dataset similarity by vegetation concept",
      x = sprintf("PCoA 1 (%.1f%%)", axis_pct[1]),
      y = sprintf("PCoA 2 (%.1f%%)", axis_pct[2]),
      color = "Vegetation concept"
    )
  
  save_fig("Figure_3B_PCoA_vegetation", p3b, 11, 8)
  
  # Figure 3C: Data source
  p3c <- ggplot(ord, aes(PCoA1, PCoA2,
                         color = data_source)) +
    geom_point(size = 3.5) +
    geom_text_repel(aes(label = raster), size = 3,
                    max.overlaps = Inf) +
    coord_equal() +
    labs(
      title = "Dataset similarity by input data source",
      x = sprintf("PCoA 1 (%.1f%%)", axis_pct[1]),
      y = sprintf("PCoA 2 (%.1f%%)", axis_pct[2]),
      color = "Data source"
    )
  
  save_fig("Figure_3C_PCoA_data_source", p3c, 11, 8)
  
  write_csv(ord, file.path(results_dir, "PCoA_coordinates.csv"))
}

# ============================================================
# FIGURE 4: SPATIAL DISTRIBUTION OF REGIONAL AGREEMENT
# ============================================================

# Summarize agreement by region
regional_summary <- pairwise_long %>%
  filter(region_type %in% c("ecodistrict", "ccs")) %>%
  group_by(region_type, region_id) %>%
  summarise(
    median_similarity = if (all(is.na(similarity))) NA_real_
    else median(similarity, na.rm = TRUE),
    mean_similarity = if (all(is.na(similarity))) NA_real_
    else mean(similarity, na.rm = TRUE),
    sd_similarity = if (sum(!is.na(similarity)) < 2) NA_real_
    else sd(similarity, na.rm = TRUE),
    n_valid_pairs = sum(valid_comparison),
    n_both_absent = sum(both_absent, na.rm = TRUE),
    n_pairs = n(),
    mean_grass_prevalence = if (all(is.na(grass_prevalence))) NA_real_
    else mean(grass_prevalence, na.rm = TRUE),
    mean_prevalence_difference = if (all(is.na(prevalence_difference))) NA_real_
    else mean(prevalence_difference, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(valid_pair_fraction = n_valid_pairs / n_pairs)

eco_map <- ecodist %>%
  left_join(filter(regional_summary, region_type == "ecodistrict"),
            by = "region_id")

ccs_map <- ccs %>%
  left_join(filter(regional_summary, region_type == "ccs"),
            by = "region_id")

# Ecodistrict agreement
p4a <- ggplot(eco_map) +
  geom_sf(aes(fill = median_similarity), color = NA) +
  scale_fill_viridis_c(
    limits = c(0, 1), na.value = "grey85",
    name = "Median Jaccard\nsimilarity"
  ) +
  labs(
    title = "Grassland dataset agreement by ecodistrict",
    subtitle = "Median similarity across valid dataset pairs"
  ) +
  theme_void() +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "bottom")

save_fig("Figure_4A_Ecodistrict_agreement", p4a, 12, 8)

# CCS agreement
p4b <- ggplot(ccs_map) +
  geom_sf(aes(fill = median_similarity), color = NA) +
  scale_fill_viridis_c(
    limits = c(0, 1), na.value = "grey85",
    name = "Median Jaccard\nsimilarity"
  ) +
  labs(
    title = "Grassland dataset agreement by CCS",
    subtitle = "Median similarity across valid dataset pairs"
  ) +
  theme_void() +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "bottom")

save_fig("Figure_4B_CCS_agreement", p4b, 12, 8)

# Diagnostic map: proportion of valid comparisons
p4c <- ggplot(eco_map) +
  geom_sf(aes(fill = valid_pair_fraction), color = NA) +
  scale_fill_viridis_c(
    limits = c(0, 1), na.value = "grey85",
    name = "Fraction of\nvalid pairs"
  ) +
  labs(
    title = "Availability of pairwise agreement estimates",
    subtitle = "Ecodistrict-level comparisons with defined Jaccard similarity"
  ) +
  theme_void() +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "bottom")

save_fig("Figure_4C_Ecodistrict_valid_pairs", p4c, 12, 8)

# ============================================================
# FIGURE 5: REGIONAL AGREEMENT DISTRIBUTIONS
# ============================================================

# Ecodistrict-level distributions for each dataset pair
eco_pairs <- pairwise_long %>%
  filter(region_type == "ecodistrict", !is.na(similarity))

# Order pairs by median similarity
pair_order <- eco_pairs %>%
  group_by(pair) %>%
  summarise(med = median(similarity), .groups = "drop") %>%
  arrange(med) %>%
  pull(pair)

eco_pairs <- eco_pairs %>%
  mutate(pair = factor(pair, levels = pair_order))

p5a <- ggplot(eco_pairs, aes(pair, similarity)) +
  geom_boxplot(fill = "#5DA5A8", outlier.alpha = 0.2) +
  coord_flip() +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Geographic variability in dataset agreement",
    subtitle = "Distribution of Jaccard similarity across ecodistricts",
    x = NULL, y = "Jaccard similarity"
  )

save_fig("Figure_5A_Regional_agreement_distributions",
         p5a, 12, max(8, length(pair_order) * 0.25))

# Dataset-level summary: similarity to all other datasets
dataset_agreement <- global %>%
  select(raster_i, raster_j, similarity) %>%
  pivot_longer(c(raster_i, raster_j),
               names_to = "position", values_to = "raster") %>%
  group_by(raster) %>%
  summarise(
    median_similarity = median(similarity, na.rm = TRUE),
    mean_similarity = mean(similarity, na.rm = TRUE),
    n_valid = sum(!is.na(similarity)),
    .groups = "drop"
  )

p5b <- dataset_agreement %>%
  mutate(raster = fct_reorder(raster, median_similarity)) %>%
  ggplot(aes(raster, median_similarity)) +
  geom_col(fill = "#26734D") +
  coord_flip() +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Overall similarity of individual datasets",
    subtitle = "Median national Jaccard similarity to all other datasets",
    x = NULL, y = "Median Jaccard similarity"
  )

save_fig("Figure_5B_Dataset_level_agreement", p5b, 10, 7)

# ============================================================
# FIGURE 6: AGREEMENT AND GRASSLAND PREVALENCE
# ============================================================

# Note: prevalence is derived from pairwise overlapping valid pixels.
# It is a pair-averaged regional estimate, not a single raster-wide
# grassland prevalence estimate.

regional_plot <- regional_summary %>%
  filter(!is.na(median_similarity),
         !is.na(mean_grass_prevalence))

p6a <- ggplot(regional_plot,
              aes(mean_grass_prevalence, median_similarity,
                  color = region_type)) +
  geom_point(alpha = 0.45, size = 1.6) +
  geom_smooth(method = "loess", se = TRUE) +
  facet_wrap(~ region_type) +
  scale_x_continuous(labels = percent_format()) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Grassland prevalence and classification agreement",
    subtitle = "Each point represents an ecodistrict or CCS",
    x = "Mean grassland prevalence across dataset pairs",
    y = "Median Jaccard similarity",
    color = "Region type"
  ) +
  theme(legend.position = "none")

save_fig("Figure_6A_Agreement_vs_prevalence", p6a, 12, 6)

# Difference in estimated grassland prevalence between datasets
p6b <- ggplot(regional_plot,
              aes(mean_prevalence_difference, median_similarity,
                  color = region_type)) +
  geom_point(alpha = 0.45, size = 1.6) +
  geom_smooth(method = "loess", se = TRUE) +
  facet_wrap(~ region_type) +
  scale_x_continuous(labels = percent_format()) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Differences in grassland prevalence and agreement",
    x = "Mean absolute difference in grassland prevalence",
    y = "Median Jaccard similarity",
    color = "Region type"
  ) +
  theme(legend.position = "none")

save_fig("Figure_6B_Agreement_vs_prevalence_difference", p6b, 12, 6)

# ============================================================
# FIGURE 7: CONFUSION-MATRIX COMPOSITION
# ============================================================

# Select three pairs representing low, intermediate, and high
# national Jaccard similarity
selected_pairs <- global %>%
  filter(!is.na(similarity)) %>%
  arrange(similarity) %>%
  slice(unique(c(1, ceiling(n()/2), n()))) %>%
  pull(pair)

confusion_df <- pairwise_long %>%
  filter(region_type == "ecodistrict", pair %in% selected_pairs, N > 0) %>%
  select(region_id, pair, n11, n10, n01, n00, N) %>%
  pivot_longer(c(n11, n10, n01, n00),
               names_to = "category", values_to = "count") %>%
  mutate(
    category = factor(
      category, levels = c("n11", "n10", "n01", "n00"),
      labels = c("Both grassland", "Only dataset 1",
                 "Only dataset 2", "Both non-grass")
    ),
    proportion = count / N
  )

# Aggregate counts across ecodistricts for each selected pair
confusion_summary <- confusion_df %>%
  group_by(pair, category) %>%
  summarise(count = sum(count), .groups = "drop") %>%
  group_by(pair) %>%
  mutate(proportion = count / sum(count)) %>%
  ungroup()

p7 <- ggplot(confusion_summary,
             aes(pair, proportion, fill = category)) +
  geom_col(width = 0.7) +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(
    values = c(
      "Both grassland" = "#26734D",
      "Only dataset 1" = "#E69F00",
      "Only dataset 2" = "#56B4E9",
      "Both non-grass" = "grey80"
    )
  ) +
  labs(
    title = "Composition of pairwise grassland classifications",
    subtitle = "Selected dataset pairs spanning the national similarity gradient",
    x = NULL, y = "Proportion of jointly valid pixels",
    fill = NULL
  ) +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

save_fig("Figure_7_Confusion_matrix_composition", p7, 11, 7)

# ============================================================
# FIGURE 8: SPATIAL DISAGREEMENT MAPS
# ============================================================

if (make_raster_figures) {
  
  # Selected pairs from Figure 7
  disagreement_maps <- purrr::map2(
    global$raster_i[match(selected_pairs, global$pair)],
    global$raster_j[match(selected_pairs, global$pair)],
    function(r1_name, r2_name) {
      
      r1 <- rast(raster_files[[r1_name]])
      r2 <- rast(raster_files[[r2_name]])
      
      if (!compareGeom(r1, r2, stopOnError = FALSE)) {
        stop("Rasters not aligned: ", r1_name, " and ", r2_name)
      }
      
      # Four-class comparison; NA remains NA
      # 0 = both non-grass
      # 1 = only dataset 1 grassland
      # 2 = only dataset 2 grassland
      # 3 = both grassland
      disagreement <- ifel(
        is.na(r1) | is.na(r2), NA,
        ifel(r1 == 0 & r2 == 0, 0,
             ifel(r1 == 1 & r2 == 0, 1,
                  ifel(r1 == 0 & r2 == 1, 2, 3)))
      )
      
      disagreement <- aggregate(
        disagreement, fact = 20, fun = "modal", na.rm = TRUE
      )
      
      as_tibble(as.data.frame(disagreement, xy = TRUE,
                              na.rm = TRUE)) %>%
        rename(value = 3) %>%
        mutate(pair = paste(r1_name, r2_name, sep = " vs "))
    }
  )
  
  disagreement_df <- bind_rows(disagreement_maps) %>%
    mutate(
      category = factor(
        value, levels = 0:3,
        labels = c("Both non-grass", "Only dataset 1",
                   "Only dataset 2", "Both grassland")
      )
    )
  
  p8 <- ggplot(disagreement_df,
               aes(x, y, fill = category)) +
    geom_raster() +
    facet_wrap(~ pair, ncol = 1) +
    coord_equal() +
    scale_fill_manual(
      values = c(
        "Both non-grass" = "grey90",
        "Only dataset 1" = "#E69F00",
        "Only dataset 2" = "#56B4E9",
        "Both grassland" = "#26734D"
      ),
      na.value = "white"
    ) +
    labs(
      title = "Spatial patterns of grassland classification disagreement",
      fill = NULL
    ) +
    theme_void() +
    theme(
      strip.text = element_text(face = "bold"),
      legend.position = "bottom",
      plot.title = element_text(face = "bold")
    )
  
  save_fig("Figure_8_Spatial_disagreement_maps", p8, 13, 12)
}

# ============================================================
# EXPORT SUMMARY TABLES
# ============================================================

write_csv(regional_summary,
          file.path(results_dir, "regional_agreement_summary.csv"))

write_csv(dataset_agreement,
          file.path(results_dir, "dataset_agreement_summary.csv"))

write_csv(confusion_summary,
          file.path(results_dir, "selected_pair_confusion_summary.csv"))

message("Visualization workflow completed.")
message("Figures saved to: ", fig_dir)

########################################################################
########################################################################

# ============================================================
# BINARY GRASSLAND AGREEMENT: MULTISCALE VISUALIZATIONS
# ============================================================

library(tidyverse)
library(sf)
library(terra)
library(ggrepel)
library(patchwork)
library(scales)

# ---- 1. Paths and settings ----

results_dir <- "R:/CanadianGrasslands/WG_Classification/results/spatial_agreement_analysis/outputs_binary_pairwise"
results_file <- file.path(results_dir, "pairwise_binary_spatial_agreement_aggregated_pilot_18Dec2026.csv")
fig_dir <- file.path(results_dir, "figures_multiscale")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

# Optional dataset metadata: raster, classification_method,
# vegetation_concept, data_source, shrub_treatment
metadata_file <- "R:/CanadianGrasslands/WG_Classification/metadata/dataset_metadata.csv"

# Optional polygon layers. Set paths to existing local files.
# Each layer must contain the corresponding region identifier.
boundary_files <- c(
  ecozone = "R:/CanadianGrasslands/boundaries/ecozones.shp",
  ecoprovince = "R:/CanadianGrasslands/boundaries/ecoprovinces.shp",
  ecoregion = "R:/CanadianGrasslands/boundaries/ecoregions.shp",
  ecodistrict = "R:/CanadianGrasslands/boundaries/ecodistricts.shp",
  province = "R:/CanadianGrasslands/boundaries/provinces.shp",
  car = "R:/CanadianGrasslands/boundaries/cars.shp",
  ccs = "R:/CanadianGrasslands/boundaries/ccs.shp"
)

boundary_id_cols <- c(
  ecozone = "ECOZONE_ID",
  ecoprovince = "ECOPROVINCE_ID",
  ecoregion = "ECOREGION_ID",
  ecodistrict = "ECODISTRICT_ID",
  province = "PRUID",
  car = "CARUID",
  ccs = "CCSUID"
)

# These are reporting-unit hierarchies, not raster resolutions.
eco_levels <- c("ecodistrict", "ecoregion", "ecoprovince", "ecozone")
admin_levels <- c("ccs", "car", "province")
all_levels <- c(eco_levels, admin_levels)

level_labels <- c(
  ecodistrict = "Ecodistrict", ecoregion = "Ecoregion",
  ecoprovince = "Ecoprovince", ecozone = "Ecozone",
  ccs = "CCS", car = "CAR", province = "Province",
  global = "National"
)

theme_set(theme_minimal(base_size = 11) +
            theme(plot.title = element_text(face = "bold"),
                  plot.subtitle = element_text(color = "grey35"),
                  panel.grid.minor = element_blank(),
                  legend.position = "bottom"))

save_fig <- function(name, p, width = 11, height = 7) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), p,
         width = width, height = height, dpi = 300, bg = "white")
}

safe_median <- function(x) if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE)
safe_mean <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)

# ---- 2. Load results and recalculate metrics ----

pairwise_all <- read_csv(results_file, show_col_types = FALSE) %>%
  mutate(
    region_type = as.character(region_type),
    region_id = as.character(region_id),
    raster_i = as.character(raster_i),
    raster_j = as.character(raster_j),
    across(c(n11, n10, n01, n00), as.double)
  ) %>%
  mutate(
    N = n11 + n10 + n01 + n00,
    union_grass = n11 + n10 + n01,
    similarity = if_else(union_grass > 0, n11 / union_grass, NA_real_),
    d_jaccard = 1 - similarity,
    both_absent = N > 0 & union_grass == 0,
    no_overlap = N == 0,
    prevalence_i = if_else(N > 0, (n11 + n10) / N, NA_real_),
    prevalence_j = if_else(N > 0, (n11 + n01) / N, NA_real_),
    mean_prevalence = (prevalence_i + prevalence_j) / 2,
    prevalence_difference = abs(prevalence_i - prevalence_j),
    pair = paste(raster_i, raster_j, sep = " vs "),
    hierarchy = case_when(
      region_type %in% eco_levels ~ "Ecological",
      region_type %in% admin_levels ~ "Administrative",
      TRUE ~ "National"
    ),
    level = factor(region_type, levels = c(eco_levels, admin_levels, "global"),
                   labels = level_labels[c(eco_levels, admin_levels, "global")])
  )

required <- c("global", eco_levels, admin_levels)
missing_levels <- setdiff(required, unique(pairwise_all$region_type))
if (length(missing_levels)) stop("Missing region types: ", paste(missing_levels, collapse = ", "))

if (anyDuplicated(pairwise_all[c("region_type", "region_id", "raster_i", "raster_j")])) {
  stop("Duplicate region/dataset-pair combinations.")
}

if (any(pairwise_all$N < 0, na.rm = TRUE)) stop("Negative counts detected.")

ras_names <- sort(unique(c(pairwise_all$raster_i, pairwise_all$raster_j)))
n_datasets <- length(ras_names)
expected_pairs <- choose(n_datasets, 2)

# ---- 3. Regional summaries ----

regional_summary <- pairwise_all %>%
  filter(region_type %in% all_levels) %>%
  group_by(hierarchy, region_type, region_id) %>%
  summarise(
    median_similarity = safe_median(similarity),
    mean_similarity = safe_mean(similarity),
    mean_prevalence = safe_mean(mean_prevalence),
    mean_prevalence_difference = safe_mean(prevalence_difference),
    n_valid_pairs = sum(!is.na(similarity)),
    n_both_absent = sum(both_absent, na.rm = TRUE),
    n_no_overlap = sum(no_overlap, na.rm = TRUE),
    n_pairs = n(),
    .groups = "drop"
  ) %>%
  mutate(
    valid_pair_fraction = n_valid_pairs / n_pairs,
    level = factor(region_type, levels = c(eco_levels, admin_levels),
                   labels = level_labels[c(eco_levels, admin_levels)])
  )

write_csv(regional_summary, file.path(results_dir, "multiscale_regional_summary.csv"))

# ============================================================
# FIGURE 1: AGREEMENT DISTRIBUTIONS ACROSS REPORTING SCALES
# ============================================================

# Each observation is one region/dataset-pair comparison.
# This describes heterogeneity, not a pooled national agreement.

scale_data <- pairwise_all %>%
  filter(region_type %in% all_levels, !is.na(similarity)) %>%
  mutate(
    level_order = case_when(
      hierarchy == "Ecological" ~ match(region_type, eco_levels),
      hierarchy == "Administrative" ~ match(region_type, admin_levels)
    ),
    level_label = factor(
      region_type, levels = c(eco_levels, admin_levels),
      labels = level_labels[c(eco_levels, admin_levels)]
    )
  )

p1 <- ggplot(scale_data, aes(level_label, similarity)) +
  geom_boxplot(fill = "#5DA5A8", outlier.alpha = 0.12, width = 0.7) +
  facet_wrap(~ hierarchy, scales = "free_x") +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Grassland classification agreement across reporting scales",
    subtitle = "Distributions of valid region-by-dataset-pair comparisons",
    x = "Reporting unit", y = "Jaccard similarity"
  ) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

save_fig("Figure_1_Agreement_across_scales", p1, 12, 7)

# A complementary plot gives each region equal weight after
# summarizing its dataset pairs.

p1b <- regional_summary %>%
  filter(!is.na(median_similarity)) %>%
  ggplot(aes(level, median_similarity)) +
  geom_boxplot(fill = "#80B1D3", outlier.alpha = 0.15) +
  facet_wrap(~ hierarchy, scales = "free_x") +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Regional median agreement across reporting scales",
    subtitle = "Each observation represents one geographic unit",
    x = "Reporting unit", y = "Median Jaccard similarity"
  ) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

save_fig("Figure_1B_Regional_medians_across_scales", p1b, 12, 7)

# ============================================================
# FIGURE 2: DATASET-PAIR AGREEMENT TRAJECTORIES
# ============================================================

# A descriptive median of regional similarities for each pair.
# This is not equivalent to recalculating Jaccard from pooled counts.

pair_scale_summary <- pairwise_all %>%
  filter(region_type %in% all_levels) %>%
  group_by(hierarchy, region_type, raster_i, raster_j, pair) %>%
  summarise(
    median_similarity = safe_median(similarity),
    n_valid_regions = sum(!is.na(similarity)),
    n_regions = n(),
    .groups = "drop"
  ) %>%
  mutate(
    level = factor(region_type, levels = c(eco_levels, admin_levels),
                   labels = level_labels[c(eco_levels, admin_levels)])
  )

p2 <- ggplot(pair_scale_summary,
             aes(level, median_similarity, group = pair)) +
  geom_line(alpha = 0.25, color = "grey40") +
  geom_point(alpha = 0.45, size = 1.2, color = "#26734D") +
  facet_wrap(~ hierarchy, scales = "free_x") +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Dataset-pair similarity across reporting scales",
    subtitle = "Each line represents one dataset pair; values are medians across regions",
    x = "Reporting unit", y = "Median Jaccard similarity"
  ) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

save_fig("Figure_2_Dataset_pair_trajectories", p2, 12, 7)

# Selected pairs spanning low, intermediate, and high
# national similarity provide a less crowded version.

global <- pairwise_all %>%
  filter(region_type == "global", !is.na(similarity)) %>%
  arrange(similarity)

selected_pairs <- global %>%
  slice(unique(c(1, ceiling(n()/2), n()))) %>%
  pull(pair)

p2b <- pair_scale_summary %>%
  filter(pair %in% selected_pairs) %>%
  ggplot(aes(level, median_similarity, color = pair, group = pair)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  facet_wrap(~ hierarchy, scales = "free_x") +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Scale sensitivity of selected dataset pairs",
    subtitle = "Pairs selected from low, intermediate, and high national similarity",
    x = "Reporting unit", y = "Median Jaccard similarity",
    color = "Dataset pair"
  ) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

save_fig("Figure_2B_Selected_pair_trajectories", p2b, 12, 7)

# ============================================================
# FIGURE 3: DATASET-SPECIFIC AGREEMENT ACROSS SCALES
# ============================================================

# For each dataset, summarize its agreement with every other
# dataset across all regions at each geographic level.

dataset_scale <- pairwise_all %>%
  filter(region_type %in% all_levels) %>%
  select(hierarchy, region_type, region_id, raster_i, raster_j, similarity) %>%
  pivot_longer(c(raster_i, raster_j),
               names_to = "position", values_to = "raster") %>%
  group_by(hierarchy, region_type, raster) %>%
  summarise(
    median_similarity = safe_median(similarity),
    n_valid = sum(!is.na(similarity)),
    .groups = "drop"
  ) %>%
  mutate(
    level = factor(region_type, levels = c(eco_levels, admin_levels),
                   labels = level_labels[c(eco_levels, admin_levels)])
  )

p3 <- ggplot(dataset_scale, aes(level, raster, fill = median_similarity)) +
  geom_tile(color = "white", linewidth = 0.3) +
  facet_wrap(~ hierarchy, scales = "free_x") +
  scale_fill_viridis_c(limits = c(0, 1), na.value = "grey85",
                       name = "Median\nsimilarity") +
  labs(
    title = "Dataset-specific similarity across reporting scales",
    subtitle = "Median similarity with all other datasets across regions",
    x = "Reporting unit", y = "Dataset"
  ) +
  theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 35, hjust = 1))

save_fig("Figure_3_Dataset_scale_heatmap", p3, 13, 9)

write_csv(dataset_scale, file.path(results_dir, "dataset_scale_summary.csv"))

# ============================================================
# FIGURE 4: REGIONAL AGREEMENT MAPS
# ============================================================

# Load local boundaries. All seven files must exist.
missing_boundaries <- boundary_files[!file.exists(boundary_files)]
if (length(missing_boundaries)) {
  warning("Skipping maps; missing boundary files: ",
          paste(names(missing_boundaries), collapse = ", "))
} else {
  
  boundaries <- imap(boundary_files, function(f, nm) {
    x <- st_read(f, quiet = TRUE) %>%
      mutate(region_id = as.character(.data[[boundary_id_cols[[nm]]]])) %>%
      st_transform(3347)
    
    if (anyDuplicated(x$region_id)) {
      x <- x %>%
        group_by(region_id) %>%
        summarise(.groups = "drop")
    }
    
    x %>% mutate(region_type = nm)
  })
  
  map_data <- imap(boundaries, function(x, nm) {
    x %>%
      left_join(
        regional_summary %>%
          filter(region_type == nm) %>%
          st_drop_geometry_if_needed(),
        by = c("region_type", "region_id")
      )
  })
  
  # Individual maps with identical color scales
  for (nm in names(map_data)) {
    p <- ggplot(map_data[[nm]]) +
      geom_sf(aes(fill = median_similarity), color = NA) +
      scale_fill_viridis_c(limits = c(0, 1),
                           na.value = "grey85",
                           name = "Median Jaccard\nsimilarity") +
      labs(title = paste("Grassland agreement:", level_labels[[nm]]),
           subtitle = "Median across valid dataset pairs") +
      theme_void() +
      theme(plot.title = element_text(face = "bold"),
            legend.position = "bottom")
    
    save_fig(paste0("Figure_4_Map_", nm), p, 11, 8)
  }
  
  # Four-level comparison for the main manuscript
  selected_levels <- c("ecozone", "ecodistrict", "province", "ccs")
  
  selected_maps <- map_data[selected_levels]
  
  map_panels <- imap(selected_maps, function(x, nm) {
    ggplot(x) +
      geom_sf(aes(fill = median_similarity), color = NA) +
      coord_sf(datum = NA) +
      scale_fill_viridis_c(limits = c(0, 1), na.value = "grey85") +
      labs(title = level_labels[[nm]]) +
      theme_void() +
      theme(plot.title = element_text(face = "bold"),
            legend.position = "bottom")
  })
  
  p4 <- wrap_plots(map_panels, ncol = 2, guides = "collect") +
    plot_annotation(
      title = "Geographic variation in grassland classification agreement",
      subtitle = "Ecological and administrative reporting units"
    )
  
  save_fig("Figure_4_Multiscale_agreement_maps", p4, 14, 10)
  
  # Diagnostic maps: proportion of defined comparisons
  for (nm in names(map_data)) {
    p <- ggplot(map_data[[nm]]) +
      geom_sf(aes(fill = valid_pair_fraction), color = NA) +
      scale_fill_viridis_c(limits = c(0, 1),
                           na.value = "grey85",
                           name = "Fraction of\nvalid pairs") +
      labs(title = paste("Valid comparisons:", level_labels[[nm]])) +
      theme_void() +
      theme(plot.title = element_text(face = "bold"),
            legend.position = "bottom")
    
    save_fig(paste0("Figure_4_Valid_pairs_", nm), p, 11, 8)
  }
}

# Helper is defined here for reuse outside this script if needed.
st_drop_geometry_if_needed <- function(x) {
  if (inherits(x, "sf")) st_drop_geometry(x) else x
}

# ============================================================
# FIGURE 5: AGREEMENT VERSUS GRASSLAND PREVALENCE
# ============================================================

# Plot selected scales to avoid excessive panel density.
prevalence_levels <- c("ecodistrict", "ecoregion", "ccs", "car")

prevalence_data <- regional_summary %>%
  filter(region_type %in% prevalence_levels,
         !is.na(median_similarity),
         !is.na(mean_prevalence))

p5 <- ggplot(prevalence_data,
             aes(mean_prevalence, median_similarity)) +
  geom_point(alpha = 0.35, size = 1.3, color = "#26734D") +
  geom_smooth(method = "loess", se = TRUE, color = "#1B4D3E") +
  facet_wrap(~ level, scales = "free_x", ncol = 2) +
  scale_x_continuous(labels = percent_format()) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Grassland prevalence and dataset agreement across scales",
    subtitle = "Regional median Jaccard similarity",
    x = "Mean pairwise grassland prevalence",
    y = "Median Jaccard similarity"
  )

save_fig("Figure_5_Agreement_vs_prevalence_multiscale", p5, 12, 9)

# Agreement versus differences in mapped grassland prevalence
p5b <- prevalence_data %>%
  filter(!is.na(mean_prevalence_difference)) %>%
  ggplot(aes(mean_prevalence_difference, median_similarity)) +
  geom_point(alpha = 0.35, size = 1.3, color = "#D55E00") +
  geom_smooth(method = "loess", se = TRUE, color = "#A34700") +
  facet_wrap(~ level, scales = "free_x", ncol = 2) +
  scale_x_continuous(labels = percent_format()) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Differences in grassland prevalence and agreement",
    x = "Mean absolute difference in pairwise grassland prevalence",
    y = "Median Jaccard similarity"
  )

save_fig("Figure_5B_Agreement_vs_prevalence_difference", p5b, 12, 9)

# ============================================================
# FIGURE 6: ECOLOGICAL VERSUS ADMINISTRATIVE HIERARCHIES
# ============================================================

# This is descriptive, not a controlled comparison of boundary types.
# N varies by dataset pair and region.

comparison_data <- pairwise_all %>%
  filter(region_type %in% all_levels,
         !is.na(similarity), N > 0) %>%
  mutate(
    log_N = log10(N),
    level = factor(region_type, levels = c(eco_levels, admin_levels),
                   labels = level_labels[c(eco_levels, admin_levels)])
  )

p6 <- ggplot(comparison_data,
             aes(log_N, similarity, color = hierarchy)) +
  geom_point(alpha = 0.15, size = 0.7) +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"),
              se = FALSE, linewidth = 0.8) +
  facet_wrap(~ level, scales = "free_x", ncol = 4) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Agreement in relation to reporting-unit sample size",
    subtitle = "N is the number of jointly valid raster cells for each dataset pair",
    x = expression(log[10] * "(jointly valid cells)"),
    y = "Jaccard similarity",
    color = "Hierarchy"
  )

save_fig("Figure_6_Hierarchy_comparison", p6, 15, 8)

# ============================================================
# EXPORT SUPPORTING TABLES
# ============================================================

write_csv(pair_scale_summary,
          file.path(results_dir, "dataset_pair_scale_summary.csv"))

write_csv(
  pairwise_all %>%
    count(region_type, hierarchy, name = "n_comparisons"),
  file.path(results_dir, "comparison_counts_by_level.csv")
)

message("All available figures completed.")
message("Output directory: ", fig_dir)
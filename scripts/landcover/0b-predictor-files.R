# Named vector of predictor layer paths and labels

predictor_files <- c(
  # climate
  prtot      = tagged_path("./processeddatasets", climate_filepath, prtot_hist_filename, "modelling-extent"),
  tn_mean    = tagged_path("./processeddatasets", climate_filepath, tn_mean_hist_filename, "modelling-extent"),
  tx_mean    = tagged_path("./processeddatasets", climate_filepath, tx_mean_hist_filename, "modelling-extent"),
  gddgrow_5  = tagged_path("./processeddatasets", climate_filepath, gddgrow_5_hist_filename, "modelling-extent"),
  nrcdd      = tagged_path("./processeddatasets", climate_filepath, nr_cdd_hist_filename, "modelling-extent"),
  
  # soil
  oc           = tagged_path("./processeddatasets", soil_filepath, oc_filename, "modelling-extent"),
  bd           = tagged_path("./processeddatasets", soil_filepath, bd_filename, "modelling-extent"),
  clay         = tagged_path("./processeddatasets", soil_filepath, clay_filename, "modelling-extent"),
#  sand         = tagged_path("./processeddatasets", soil_filepath, sand_filename, "modelling-extent"), # removed because sand, silt, clay sum to 1
#  silt         = tagged_path("./processeddatasets", soil_filepath, silt_filename, "modelling-extent"),
  ph           = tagged_path("./processeddatasets", soil_filepath, ph_filename, "modelling-extent"),
  drainage     = tagged_path("./processeddatasets", dss_filepath, dss_drainage_filename, "modelling-extent"),
#  watertbl     = tagged_path("./processeddatasets", dss_filepath, dss_watertbl_filename, "modelling-extent"), # removed because invariant in Saskatchewan
  kp0          = tagged_path("./processeddatasets", dss_filepath, dss_kp0_filename, "modelling-extent"),
  kp33         = tagged_path("./processeddatasets", dss_filepath, dss_kp33_filename, "modelling-extent"),
  kp1500       = tagged_path("./processeddatasets", dss_filepath, dss_kp1500_filename, "modelling-extent"),
  ldepth       = tagged_path("./processeddatasets", dss_filepath, dss_ldepth_filename, "modelling-extent"),
#  ldepth_max   = tagged_path("./processeddatasets", dss_filepath, dss_ldepth_max_filename, "modelling-extent"), # removed because zero everywhere
  psssm_mean   = tagged_path("./processeddatasets", psssm_filepath, psssm_mean_filename, "modelling-extent"),
  psssm_sd     = tagged_path("./processeddatasets", psssm_filepath, psssm_sd_filename, "modelling-extent"),
#  tsm_planting = tagged_path("./processeddatasets", tsm_filepath, tsm_planting_filename, "modelling-extent"), # removed because of spatial and temporal misalignment with fitting and prediction
#  tsm_growing  = tagged_path("./processeddatasets", tsm_filepath, tsm_growing_filename, "modelling-extent"),
  
  # topography
  elev      = tagged_path("./processeddatasets", dem_filepath, dem_filename, "modelling-extent"),
  tri       = tagged_path("./processeddatasets", dem_filepath, tri_filename, "modelling-extent"),
  tpi       = tagged_path("./processeddatasets", dem_filepath, tpi_filename, "modelling-extent"),
  srr       = tagged_path("./processeddatasets", dem_filepath, srr_filename, "modelling-extent"),
  northness = tagged_path("./processeddatasets", dem_filepath, northness_filename, "modelling-extent"),
  eastness  = tagged_path("./processeddatasets", dem_filepath, eastness_filename, "modelling-extent"),
  slope     = tagged_path("./processeddatasets", dss_filepath, dss_slope_filename, "modelling-extent"),
  
  # landscape context
  unprot_grs = tagged_path("./processeddatasets", paste(aafc_filepath,"proportion_3210m", sep="/"), "unprot_grass_prop_3210m_2010", "modelling-extent"),
  tame       = tagged_path("./processeddatasets", paste(aafc_filepath,"proportion_3210m", sep="/"), "tame_prop_3210m_2010", "modelling-extent"),
  crop       = tagged_path("./processeddatasets", paste(aafc_filepath,"proportion_3210m", sep="/"), "crop_prop_3210m_2010", "modelling-extent"),
  settl      = tagged_path("./processeddatasets", paste(aafc_filepath,"proportion_3210m", sep="/"), "dev_prop_3210m_2010", "modelling-extent"),
  fors       = tagged_path("./processeddatasets", paste(aafc_filepath,"proportion_3210m", sep="/"), "fors_prop_3210m", "modelling-extent"),
  native     = tagged_path("./processeddatasets", paste(aafc_filepath,"proportion_3210m", sep="/"), "native_prop_3210m_2010", "modelling-extent"), 
#  other      = tagged_path("./processeddatasets", paste(aafc_filepath,"proportion_3210m", sep="/"), "other_prop_3210m", "modelling-extent"), # removed because 6 of the 7 proportions sum to 1

  # socio-economic
  net_return       = tagged_path("./processeddatasets", canfax_filepath, "canfax_nt_b_25_2005-2009", "modelling-extent"),
  dist_to_elevator = tagged_path("./processeddatasets", grain_elevator2010_filepath, "dist_to_elevator", "modelling-extent"),
  dist_to_road     = tagged_path("./processeddatasets", road_filepath, "dist_to_road", "modelling-extent"),
  dist_to_rail     = tagged_path("./processeddatasets", rail_filepath, "dist_to_rail", "modelling-extent"),
  # d_irig     = tagged_path("./processeddatasets", ..., "modelling-extent"),
  dist_to_popctr   = tagged_path("./processeddatasets", popctr_filepath, "dist_to_popctr2011", "modelling-extent"),
  dist_to_regctr   = tagged_path("./processeddatasets", popctr_filepath, "dist_to_regctr2011", "modelling-extent"),
  pop_density      = tagged_path("./processeddatasets", popdens_filepath, "pop_density2011", "modelling-extent")

  # extra predictors
#  grs_origin = tagged_path("./processeddatasets", aafc_filepath, "grassland_origin_2010", "modelling-extent"),  # removed because running separate models for native and tame
#  ecoregion = tagged_path("./processeddatasets", ecoregions_filepath, paste0(tools::file_path_sans_ext(ecoregions_filename), ".tif"), "modelling-extent") # removed because captured by climate variables and using ecodistricts for cross validation
)

# display names + units for figure panels - verify units before submission
predictor_labels <- c(
  prtot        = "Total precipitation (mm)",
  tn_mean      = "Mean daily min. temperature (\u00B0C)",
  tx_mean      = "Mean daily max. temperature (\u00B0C)",
  gddgrow_5    = "Growing degree days > 5\u00B0C",
  nrcdd        = "Consecutive dry days (days)",
  oc           = "Soil organic carbon (g/kg)",
  bd           = "Bulk density (kg/dm\u00B3)",
  clay         = "Clay (%)",
#  sand         = "Sand (%)",
#  silt         = "Silt (%)",
  ph           = "Soil pH",
  drainage     = "Drainage class",
#  watertbl     = "Water table depth (cm)",
  kp0          = "Water retention, 0 kPa (%)",
  kp33         = "Water retention, 33 kPa (%)",
  kp1500       = "Water retention, 1500 kPa (%)",
  ldepth       = "Lower horizon depth (cm)",
#  ldepth_max   = "Total soil depth (cm)",
  psssm_mean   = "Sat. surface soil moisture anomaly, mean (%)",
  psssm_sd     = "Sat. surface soil moisture anomaly, SD (%)",
#  tsm_planting = "Total soil moisture, planting (mm)",
#  tsm_growing  = "Total soil moisture, growing (mm)",
  elev         = "Elevation (m)",
  tri          = "Terrain ruggedness index (m)",
  tpi          = "Topographic position index (m)",
  srr          = "Surface relief ratio",
  northness    = "Northness",
  eastness     = "Eastness",
  slope        = "Slope (%)",
  
  # landscape context - fractions of a 3210 m window
  unprot_grs   = "Unprotected grassland (proportion)",
  native       = "Native grassland (proportion)",
  tame         = "Tame grassland (proportion)",
  crop         = "Annual cropland (proportion)",
  settl        = "Settlement, log(1 + % of 3.2 km window)",
  fors         = "Forest (proportion)",
#  other        = "Other land cover (proportion)",
  
  # socio-economic
  net_return   = "Net returns of cropping (CAD)",
  dist_to_elevator   = "Distance to grain elevator (km)",
  dist_to_road       = "Distance to road (km)",
  dist_to_rail       = "Distance to railway (km)",
  dist_to_popctr     = "Distance to population centre (km)",
  dist_to_regctr     = "Distance to regional centre (km)",
  pop_density        = "Population density (persons/km\u00B2)"

  # extra
#  grs_origin   = "Grassland origin",
#  ecoregion    = "Ecoregion"
)

# Monotone transforms, applied wherever predictors are read: 7c (sample) and 9/9b
# (rasters). RF splits are invariant to them; they keep the GLM's linear terms from
# being driven by a few extreme cells (pop_density max ~52 SD above the mean, which
# gave it a negative GLM coefficient for both settlement transitions against an
# RF rank of 3rd-5th).
# Skewness, 6a training-population sample: pop_density 36.7, settl 7.7, dist_to_road 2.7.
# Transformed where skew is high AND the predictor carries weight (settl is the largest
# GLM coefficient for both settlement transitions). ldepth (5.1) has negative values;
# fors, slope, kp0, tri (2.6-3.3) rank low in both models, so left raw.
# crop, tame, unprot_grs: logged for shape, not skew. Their effect on native->annual is
# steep near zero, then levels off (depth-1 boosted trees). 10-fold ecodistrict CV Brier,
# linear vs logged: native->annual 0.1403 vs 0.1329, native->tame 0.1670 vs 0.1626,
# tame->annual 0.1964 vs 0.1947; other transitions within 0.0004.
# log1p(100 * x) = log(x + 0.01) + log(100): same shape as the form tested, and 0 stays 0.
predictor_transforms <- list(pop_density  = log1p,
                             dist_to_road = log1p,
                             settl        = \(x) log1p(100 * x),
                             crop         = \(x) log1p(100 * x),
                             tame         = \(x) log1p(100 * x),
                             unprot_grs         = \(x) log1p(100 * x))
apply_transforms <- function(x) {
  for (v in intersect(names(predictor_transforms), names(x)))
    x[[v]] <- predictor_transforms[[v]](x[[v]])
  x
}

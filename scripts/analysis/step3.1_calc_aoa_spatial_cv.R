#!/usr/bin/env Rscript
# Script: step3.1_calc_aoa_spatial_cv.R
# Objective: Calculate daily AOA and dissimilarity rasters from the spatial cross-validation models.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-04-06
# Last updated: 2026-12-22
# Inputs: Cross-validation trainDI objects plus daily predictor rasters.
# Outputs: Daily NetCDF files in /datasets/work/d61-af-soilmoisture/work/model_averaging/5_sm_aoa/<model>/spatial_cv/.
# Usage: Rscript scripts/analysis/step3.1_calc_aoa_spatial_cv.R <rf|xgb>
# Dependencies: R packages CAST, caret, ncdf4, terra, foreach, doParallel

# Reference only: the paths below point to CSIRO internal storage, where this step of
# Yu et al. (2025, IEEE TGRS) was run, so the script does not run elsewhere as written.

library(CAST)
library(caret)
library(ncdf4)
library(terra)
library(foreach)
library(doParallel)

# The model, rf or xgb, is the only command-line argument.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1 || !args[[1]] %in% c("rf", "xgb")) {
  stop("Usage: Rscript scripts/analysis/step3.1_calc_aoa_spatial_cv.R <rf|xgb>")
}

# The chosen model, the input folders for the static layers, the fused LST, albedo and NDVI, the
# monthly CMRSET ET and the bilinear ANUClimate layers, the folder of the trainDI objects, and the
# output folder for this model and the spatial cross-validation design.
model_name   <- args[[1]]
static_root  <- "/datasets/work/d61-af-soilmoisture/work/model_averaging/0_static_layers"
fusion_root  <- "/datasets/work/d61-af-soilmoisture/work/model_averaging/1_downscaled_data"
et_root      <- "/datasets/work/d61-af-soilmoisture/work/model_averaging/CMRSET_ET"
climate_root <- "/datasets/work/d61-af-soilmoisture/work/model_averaging/ANUClim_yanco/bilinear"
model_root   <- "/datasets/work/d61-af-soilmoisture/work/model_averaging/3_model_fitting/caret"
output_root  <- file.path(
  "/datasets/work/d61-af-soilmoisture/work/model_averaging/5_sm_aoa",
  model_name,
  "spatial_cv"
)

# AOA period (every day from 2016 to 2021, the prediction period) and the predictor names in the
# order used for training.
dates_of_interest <- seq(as.Date("2016-01-01"), as.Date("2021-12-31"), by = "day")
predictor_names   <- c(
  "dem", "awc", "clay", "silt", "sand",
  "lst_100m", "albedo_100m", "ndvi_100m", "et_100m",
  "tavg", "vpd", "srad", "rain"
)

# Register 24 worker processes as the foreach back end so that the dates are processed in
# parallel. The workers are stopped at the end of the script.
worker_cluster <- parallel::makePSOCKcluster(24L)
doParallel::registerDoParallel(worker_cluster)

dir.create(output_root, recursive = TRUE, showWarnings = FALSE)

# Stack the 13 predictors of one date in the training order and give them the training names,
# because aoa() matches the layers to the variables of the trainDI object by name. ET is monthly,
# so every day reads the layer of its month.
build_predictor_stack <- function(date_value) {
  predictor_stack <- c(
    rast(file.path(static_root, "100m", "dem_100m.tif")),
    rast(file.path(static_root, "100m", "awc_100m.tif")),
    rast(file.path(static_root, "100m", "clay_100m.tif")),
    rast(file.path(static_root, "100m", "silt_100m.tif")),
    rast(file.path(static_root, "100m", "sand_100m.tif")),
    rast(file.path(fusion_root, "lst", paste0("ubESTARFM_LST_daytime_", format(date_value, "%Y%m%d"), ".tif"))),
    rast(file.path(fusion_root, "albedo", paste0("ESTARFM_albedo_NBAR_cloudrm_", format(date_value, "%Y%m%d"), ".tif"))),
    rast(file.path(fusion_root, "ndvi", paste0("ESTARFM_NDVI_NBAR_cloudrm_", format(date_value, "%Y%m%d"), ".tif"))),
    rast(file.path(et_root, paste0("CMRSET_Landsat_ET_", format(date_value, "%Y_%m_01"), ".tif"))),
    rast(file.path(climate_root, "tavg", paste0("ANUClimate_v2-0_tavg_daily_", format(date_value, "%Y%m%d"), ".tif"))),
    rast(file.path(climate_root, "vpd", paste0("ANUClimate_v2-0_vpd_daily_", format(date_value, "%Y%m%d"), ".tif"))),
    rast(file.path(climate_root, "srad", paste0("ANUClimate_v2-0_srad_daily_", format(date_value, "%Y%m%d"), ".tif"))),
    rast(file.path(climate_root, "rain", paste0("ANUClimate_v2-0_rain_daily_", format(date_value, "%Y%m%d"), ".tif")))
  )

  names(predictor_stack) <- predictor_names
  predictor_stack
}

# trainDI object of the spatial cross-validation model from step2.1. It stores the training data
# with their scaling parameters, the importance weights and the DI threshold, so aoa() reuses
# them for every date without recomputing them.
train_di <- readRDS(file.path(model_root, paste0(model_name, "_tdi_caret_4fold_spatial_cv.rds")))

# For each date, CAST::aoa() computes the dissimilarity index (DI) of every cell, that is, its
# importance-weighted distance in predictor space to the nearest training row divided by the mean
# distance between training rows, and the AOA, which is 1 where the DI does not exceed the
# trainDI threshold and 0 elsewhere. Both layers go to one NetCDF file per day, DI first and AOA
# second. The list that foreach returns is assigned so that Rscript does not print it: printing
# the rasters returned by the workers fails with an invalid external pointer and would stop the
# script before the workers are stopped.
aoa_results <- foreach::foreach(
  date_index = seq_along(dates_of_interest),
  .packages  = c("CAST", "caret", "ncdf4", "terra")
) %dopar% {
  date_value <- dates_of_interest[date_index]
  message("Processing date: ", format(date_value, "%Y%m%d"))

  predictor_stack <- build_predictor_stack(date_value)
  sm_aoa          <- CAST::aoa(newdata = predictor_stack, trainDI = train_di)
  sm_aoa_stack    <- c(sm_aoa$DI, sm_aoa$AOA)

  writeCDF(
    sm_aoa_stack,
    filename  = file.path(output_root, paste0("sm_aoa_", model_name, "_", format(date_value, "%Y%m%d"), ".nc")),
    varname   = "aoa_metrics",
    longname  = "Dissimilarity index and Area of Applicability",
    overwrite = TRUE
  )
}

# Stop the worker processes now that every date is written.
parallel::stopCluster(worker_cluster)

#!/usr/bin/env Rscript
# Script: step2.1_model_caret_cr_cluster.R
# Objective: Fit random forest and XGBoost soil-moisture models with the archived cross-cluster validation setup.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-04-06
# Last updated: 2026-12-22
# Inputs: Cleaned OzNet predictor tables and site cluster assignments.
# Outputs: Caret model objects and CAST trainDI objects in /datasets/work/d61-af-soilmoisture/work/model_averaging/3_model_fitting/caret/.
# Usage: Rscript scripts/analysis/step2.1_model_caret_cr_cluster.R
# Dependencies: R packages caret, CAST, randomForest, xgboost, doParallel

# Reference only: the paths below point to CSIRO internal storage, where this step of
# Yu et al. (2025, IEEE TGRS) was run, so the script does not run elsewhere as written.

library(caret)
library(CAST)
library(randomForest)
library(xgboost)
library(doParallel)

# Site table (site name, coordinates, spatial cross-validation fold in the iteration column, and
# cluster A, B or NA), folder of the cleaned daily OzNet tables, and output folder for the models.
site_info_file    <- "/datasets/work/d61-af-soilmoisture/work/model_averaging/0_code/oznet_studysites.csv"
cleaned_data_root <- "/datasets/work/d61-af-soilmoisture/work/model_averaging/2_cleaned_data"
output_root       <- "/datasets/work/d61-af-soilmoisture/work/model_averaging/3_model_fitting/caret"

# Training period (2016-2019) and the 13 predictors: five static layers (elevation, available
# water capacity, clay, silt and sand), the downscaled 100 m LST, albedo and NDVI, the CMRSET ET,
# and four ANUClimate variables (average air temperature, vapour pressure deficit, shortwave
# radiation and rain).
study_start     <- as.Date("2016-01-01")
study_end       <- as.Date("2019-12-31")
predictor_names <- c(
  "dem", "awc", "clay", "silt", "sand",
  "lst_100m", "albedo_100m", "ndvi_100m", "et_100m",
  "tavg", "vpd", "srad", "rain"
)

# Register 40 worker processes as the foreach back end so that caret evaluates the resamples in
# parallel (allowParallel = TRUE below). The workers are stopped at the end of the script.
worker_cluster <- parallel::makePSOCKcluster(40L)
doParallel::registerDoParallel(worker_cluster)

dir.create(output_root, recursive = TRUE, showWarnings = FALSE)

# Read the cleaned table of one site, keep the rows of the training period and label every row
# with the cluster of the site (A, B, or NA for the four sites outside both clusters).
load_site_training_data <- function(site_index, site_info, data_root) {
  site_name <- site_info$sitename[site_index]
  site_file <- file.path(data_root, paste0("OzNet_", site_name, "_cleaned_data.csv"))
  site_df   <- read.csv(site_file)

  in_period       <- as.Date(site_df$time) >= study_start & as.Date(site_df$time) <= study_end
  site_df         <- site_df[in_period, , drop = FALSE]
  site_df$cluster <- site_info$cluster[site_index]

  site_df
}

# Fit one model with the given resampling index, save it, and derive and save its training
# dissimilarity index (trainDI) for the AOA step (step3.1).
fit_and_save_model <- function(caret_method, model_label, predictors_train, response_train, cv_index) {
  # Fix the random seed so that the fit can be repeated.
  set.seed(13)
  # caret tunes the model over its default grid, scores each setting by the RMSE on the held-out
  # rows of every resample in cv_index, and refits the final model on all rows with the best
  # setting. importance = TRUE makes random forest compute permutation importance.
  fitted_model <- caret::train(
    x          = predictors_train,
    y          = response_train,
    method     = caret_method,
    importance = TRUE,
    trControl  = caret::trainControl(
      method        = "cv",
      index         = cv_index,
      allowParallel = TRUE
    )
  )

  saveRDS(
    fitted_model,
    file = file.path(output_root, paste0(model_label, "_model_caret_cross_cluster.rds"))
  )

  # trainDI() standardises the predictors, weights them by the variable importance of the fitted
  # model, and computes for each training row its distance to the nearest training row outside
  # its own held-out cluster, divided by the mean distance between training rows. The
  # outlier-removed maximum of these values (third quartile plus 1.5 times the interquartile
  # range) becomes the AOA threshold (Meyer and Pebesma, 2021).
  train_di <- CAST::trainDI(fitted_model)
  print(train_di)
  saveRDS(
    train_di,
    file = file.path(output_root, paste0(model_label, "_tdi_caret_cross_cluster.rds"))
  )
}

# Read and stack the training rows of all 28 sites.
site_info       <- read.csv(site_info_file)
training_tables <- vector("list", nrow(site_info))

for (site_index in seq_len(nrow(site_info))) {
  training_tables[[site_index]] <- load_site_training_data(site_index, site_info, cleaned_data_root)
}

whole_df_train <- do.call(rbind, training_tables)

# Remove NDVI outliers: rows where the fused 100 m NDVI and the 500 m MODIS NDVI differ by more
# than 0.4.
ndvi_outliers <- which(abs(whole_df_train$ndvi_100m - whole_df_train$ndvi_500m) > 0.4)
if (length(ndvi_outliers) > 0) {
  whole_df_train <- whole_df_train[-ndvi_outliers, , drop = FALSE]
}

# Drop every row with a missing value. The four sites outside clusters A and B carry an NA
# cluster label, so this also removes their rows, and the cross-cluster models use the 24 sites
# of the two clusters only.
whole_df_train <- stats::na.omit(whole_df_train)

# Leave-cluster-out resampling, used because the OzNet sites are spatially clustered: each list
# element holds the training rows of one resample. The element for cluster A trains on cluster B
# and validates on cluster A, and the element for cluster B does the reverse.
cluster_ids         <- sort(unique(stats::na.omit(whole_df_train$cluster)))
spatial_cluster_idx <- lapply(
  cluster_ids,
  function(cluster_id) {
    which(whole_df_train$cluster != cluster_id)
  }
)

# Response (in situ soil moisture, m3/m3) and predictor table.
response_train   <- whole_df_train[["insitu_sm"]]
predictors_train <- whole_df_train[, predictor_names, drop = FALSE]

# Fit and save random forest (rf) and XGBoost (xgbTree) with the same resampling. caret refits
# each saved model on both clusters with the tuning chosen by leave-cluster-out validation, and
# step2.2 applies these models to the cluster subregions.
fit_and_save_model("rf", "rf", predictors_train, response_train, spatial_cluster_idx)
fit_and_save_model("xgbTree", "xgb", predictors_train, response_train, spatial_cluster_idx)

# Stop the worker processes now that both models are fitted.
parallel::stopCluster(worker_cluster)

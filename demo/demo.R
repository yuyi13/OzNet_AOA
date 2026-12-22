#!/usr/bin/env Rscript
# Script: demo.R
# Objective: Train an XGBoost soil-moisture model on the bundled OzNet data, map its dissimilarity index (DI) and area of applicability (AOA) for one day, and compare the result with the 2025 reference run.
# Author: Yi Yu (with assistance from Claude)
# Created: 2025-04-27
# Last updated: 2026-12-21
# Inputs: ancillary/OzNet_study_sites.csv, ancillary/OzNet_cleaned_data/, ancillary/var_static/, ancillary/var_dynamic/ and demo/reference/expected_summary.csv.
# Outputs: demo/outputs/ with the trained model and trainDI objects (RDS), aoa_summary.csv and fig_aoa_demo.jpg.
# Usage: Rscript demo/demo.R
# Dependencies: R packages terra, caret, CAST, xgboost, plyr (used by caret for xgbTree), RColorBrewer

# Stop early with one clear message when a package is missing. The demo does
# not install anything itself, so it never changes the user's R library.
required_packages <- c("terra", "caret", "CAST", "xgboost", "plyr", "RColorBrewer")
missing_packages  <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]

if (length(missing_packages) > 0) {
  stop(
    "Missing R packages: ", paste(missing_packages, collapse = ", "), "\n",
    "Install them with: install.packages(c(\"", paste(missing_packages, collapse = "\", \""), "\"))"
  )
}

suppressPackageStartupMessages({
  library(terra)
  library(caret)
  library(CAST)
})

# Locate the repository root from the path of this script, so that the demo
# runs from any working directory.
script_args <- commandArgs(trailingOnly = FALSE)
script_file <- sub("^--file=", "", grep("^--file=", script_args, value = TRUE)[1])
repo_root   <- normalizePath(file.path(dirname(script_file), ".."), mustWork = TRUE)

path_to_oznet   <- file.path(repo_root, "ancillary", "OzNet_cleaned_data")
path_to_static  <- file.path(repo_root, "ancillary", "var_static")
path_to_dynamic <- file.path(repo_root, "ancillary", "var_dynamic")
reference_path  <- file.path(repo_root, "demo", "reference", "expected_summary.csv")
out_path        <- file.path(repo_root, "demo", "outputs")

# Generated files go to demo/outputs/, which Git ignores, so a run never
# changes a tracked file.
dir.create(out_path, recursive = TRUE, showWarnings = FALSE)

# Gather the training data: the cleaned daily tables of the 28 OzNet stations
# for the cross-validation period of the paper (2016-2019). Each site keeps the
# fold number (column iteration) of the fourfold spatial cross-validation.
study_dates <- seq(as.Date("2016-01-01"), as.Date("2019-12-31"), by = "day")
oznet_valid <- read.csv(file.path(repo_root, "ancillary", "OzNet_study_sites.csv"))

training_tables <- vector("list", nrow(oznet_valid))

for (site_index in seq_len(nrow(oznet_valid))) {
  site_name       <- oznet_valid$sitename[site_index]
  single_df_train <- read.csv(
    file.path(path_to_oznet, paste0("OzNet_", site_name, "_cleaned_data.csv"))
  )

  in_period <- as.Date(single_df_train$time) >= study_dates[1] &
    as.Date(single_df_train$time) <= study_dates[length(study_dates)]

  single_df_train               <- single_df_train[in_period, , drop = FALSE]
  single_df_train$fold          <- oznet_valid$iteration[site_index]
  training_tables[[site_index]] <- single_df_train
}

whole_df_train <- do.call(rbind, training_tables)

# Remove days on which the downscaled NDVI departs from MODIS NDVI by more than
# 0.4, a sign of a failed fusion, then drop incomplete rows.
huge_ndvi_diff <- which(abs(whole_df_train$ndvi_100m - whole_df_train$ndvi_500m) > 0.4)
if (length(huge_ndvi_diff) > 0) {
  whole_df_train <- whole_df_train[-huge_ndvi_diff, , drop = FALSE]
}
whole_df_train <- na.omit(whole_df_train)

# Build the fourfold spatial cross-validation: each fold trains on the sites of
# the other three folds, so a model is always tested on unseen locations.
spatial_cv_idx <- vector("list", 4)
for (fold_index in seq_len(4)) {
  spatial_cv_idx[[fold_index]] <- which(whole_df_train$fold != fold_index)
}

predictor_names <- c(
  "dem", "awc", "clay", "silt", "sand",
  "lst_100m", "albedo_100m", "ndvi_100m", "et_100m",
  "tavg", "vpd", "srad", "rain"
)
response_train   <- whole_df_train[["insitu_sm"]]
predictors_train <- whole_df_train[, predictor_names, drop = FALSE]

# Train the XGBoost model with caret, as in the paper, with a fixed seed. The
# 2025 version also passed importance = TRUE, which XGBoost ignores (version 3
# warns about it once per fit), so it is left out.
message("Training the XGBoost model with a fourfold spatial cross-validation (about two minutes) ...")
set.seed(13)
xgb_model <- caret::train(
  x         = predictors_train,
  y         = response_train,
  method    = "xgbTree",
  trControl = trainControl(method = "cv", index = spatial_cv_idx)
)

saveRDS(xgb_model, file = file.path(out_path, "xgb_model_caret_4fold_spatial_cv.rds"))

# Compute the dissimilarity index of the training data (trainDI). Its threshold
# separates prediction locations similar enough to the training data (inside
# the AOA) from those that are not.
xgb_tdi <- trainDI(xgb_model, verbose = FALSE)
saveRDS(xgb_tdi, file = file.path(out_path, "xgb_tdi_caret_4fold_spatial_cv.rds"))

# Stack the 13 predictor rasters of 5 February 2016 in the order of the model.
static_files <- c(
  "DEM_100m_resampled.tif",
  "AWC_100m_resampled.tif",
  "CLY_100m_resampled.tif",
  "SLT_100m_resampled.tif",
  "SND_100m_resampled.tif"
)
dynamic_files <- c(
  "ubESTARFM_LST_cloudrm_20160205.tif",
  "ESTARFM_albedo_NBAR_cloudrm_20160205.tif",
  "ESTARFM_NDVI_NBAR_cloudrm_20160205.tif",
  "CMRSET_Landsat_ET_2016_02_01.tif",
  "ANUClimate_v2-0_tavg_daily_20160205.tif",
  "ANUClimate_v2-0_vpd_daily_20160205.tif",
  "ANUClimate_v2-0_srad_daily_20160205.tif",
  "ANUClimate_v2-0_rain_daily_20160205.tif"
)
pred_stk <- rast(c(
  file.path(path_to_static, static_files),
  file.path(path_to_dynamic, dynamic_files)
))
names(pred_stk) <- predictor_names

# Predict soil moisture and derive the DI and AOA of every 100 m cell.
message("Predicting soil moisture and computing the DI and AOA (about a minute) ...")
pred_sm    <- terra::predict(pred_stk, model = xgb_model, na.rm = TRUE)
aoa_metric <- aoa(newdata = pred_stk, trainDI = xgb_tdi, verbose = FALSE)

di_values  <- values(aoa_metric$DI, mat = FALSE)
aoa_values <- values(aoa_metric$AOA, mat = FALSE)

# Summarise the run with the same definitions as the 2025 reference: the AOA
# share counts the cells inside the AOA against all cells of the map.
run_summary <- data.frame(
  metric = c("aoa_threshold", "aoa_area_percent", "di_min", "di_max"),
  value  = c(
    xgb_tdi$threshold,
    sum(aoa_values == 1, na.rm = TRUE) / length(aoa_values) * 100,
    min(di_values, na.rm = TRUE),
    max(di_values, na.rm = TRUE)
  )
)
write.csv(run_summary, file.path(out_path, "aoa_summary.csv"), row.names = FALSE)

# Compare with the 2025 reference run. Package versions change the trained
# model slightly, so small differences are expected; large ones suggest a
# problem with the inputs or the environment.
reference          <- read.csv(reference_path)
comparison         <- merge(reference[, c("metric", "reference_2025")], run_summary, by = "metric", sort = FALSE)
comparison$diff_pc <- round((comparison$value - comparison$reference_2025) / comparison$reference_2025 * 100, 1)

cat("\nComparison with the 2025 reference run (demo/reference/expected_summary.csv):\n")
print(format(comparison, digits = 4), row.names = FALSE)
cat("\nPredictor weights of this run:\n")
print(round(unlist(xgb_tdi$weight), 4))

# Draw the soil-moisture prediction, the DI (clipped to 0-5 for display) and
# the AOA, with the two OzNet clusters as boxes.
sm_di <- clamp(aoa_metric$DI, lower = 0, upper = 5)

sm_colours <- colorRampPalette(
  c("white", "peru", "orange", "yellow", "forestgreen", "deepskyblue", "navy", "black")
)
spectral_ramp <- colorRampPalette(RColorBrewer::brewer.pal(11, "Spectral"))

draw_cluster_boxes <- function() {
  rect(146.06, -34.77, 146.16, -34.67, lwd = 3)
  rect(146.25, -35.02, 146.35, -34.92, lwd = 3)
}

draw_demo_figure <- function() {
  layout(cbind(1, 2, 3))
  par(mar = c(0.5, 0.5, 4, 0.5))

  image(pred_sm, zlim = c(0, 0.5), col = sm_colours(64), axes = FALSE, xlab = NA, ylab = NA, maxcell = ncell(pred_sm))
  draw_cluster_boxes()
  mtext("SM prediction", side = 3, cex = 2)

  image(sm_di, zlim = c(0, 5), col = spectral_ramp(64), axes = FALSE, xlab = NA, ylab = NA, maxcell = ncell(sm_di))
  draw_cluster_boxes()
  mtext("DI", side = 3, cex = 2)
  legend("topleft", legend = paste0("Threshold = ", round(xgb_tdi$threshold, 2)), cex = 2.5, bty = "n")

  image(aoa_metric$AOA, col = c("transparent", "grey"), axes = FALSE, xlab = NA, ylab = NA, maxcell = ncell(aoa_metric$AOA))
  draw_cluster_boxes()
  mtext("AOA", side = 3, cex = 2)
  legend("topleft", legend = paste0("Area = ", round(run_summary$value[2], 1), "%"), cex = 2.5, bty = "n")
}

# Write the figure; on.exit() closes the device even if drawing fails.
save_demo_figure <- function(path) {
  jpeg(path, width = 1150, height = 450)
  on.exit(dev.off(), add = TRUE)
  draw_demo_figure()
}

save_demo_figure(file.path(out_path, "fig_aoa_demo.jpg"))
message("Outputs written to ", out_path)

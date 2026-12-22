#!/usr/bin/env Rscript
# Script: step1.2_data_fusion_ndvi.R
# Objective: Fuse MODIS and Landsat NDVI scenes with ESTARFM, run as the baseline method of the ubESTARFM implementation, to create daily 100 m NDVI predictors for the OzNet experiments.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-04-06
# Last updated: 2026-12-22
# Inputs: Masked MODIS NDVI rasters, masked and interpolated Landsat NDVI rasters, plus the external ubESTARFM implementation.
# Outputs: Fused daily NDVI rasters in /datasets/work/d61-af-soilmoisture/work/model_averaging/1_downscaled_data/ndvi/.
# Usage: Rscript scripts/analysis/step1.2_data_fusion_ndvi.R
# Dependencies: R packages raster, foreach, doParallel (ubESTARFM() fuses its patches with foreach() and %dopar%); external ubESTARFM.R script

# Reference only: the paths below point to CSIRO internal storage, where this step of
# Yu et al. (2025, IEEE TGRS) was run, so the script does not run elsewhere as written.

library(raster)
library(foreach)
library(doParallel)

# The script sourced 0_algorithm/ubESTARFM.R from a CSIRO checkout of
# https://github.com/yuyi13/ubESTARFM. That file no longer exists on the main branch of the
# repository, and it is preserved at tag v2.0.0:
# https://raw.githubusercontent.com/yuyi13/ubESTARFM/v2.0.0/0_algorithm/ubESTARFM.R
# ubESTARFM() fuses each scene in patches with foreach() and %dopar% but loads no packages and
# registers no parallel back end itself, so this script attaches foreach and doParallel and
# registers the workers before the fusion loop.
ubestarfm_script <- "/datasets/work/d61-af-soilmoisture/work/users/yu/git_repo/ubESTARFM/0_algorithm/ubESTARFM.R"
source(ubestarfm_script)

# Return TRUE for each path whose file exists and is larger than min_size bytes.
has_min_size <- function(paths, min_size) {
  info <- file.info(paths)
  !is.na(info$size) & info$size > min_size
}

# MODIS product (MCD43A4 nadir BRDF-adjusted reflectance), predictor and fusion method. The
# baseline method runs the original ESTARFM inside ubESTARFM() without the local bias
# correction; the paper fuses albedo and NDVI with ESTARFM and LST with the bias-corrected
# ubESTARFM.
product_name <- "MCD43A4"
index_name   <- "ndvi"
method_name  <- "baseline"

# Number of worker processes for the patch-wise fusion; the 2023 runs used 25 workers.
n_workers <- 25L

# Input folders: cloud-masked MODIS and Landsat NDVI scenes (0_*_masked) and their interpolated
# versions (1_*_interp). The fusion below reads the masked MODIS, masked Landsat and
# interpolated Landsat folders; modis_interp_root is not used.
modis_root <- file.path(
  "/datasets/work/d61-af-soilmoisture/work/model_averaging/datafusion_yanco",
  paste0("0_modis_", index_name, "_masked")
)
modis_interp_root <- file.path(
  "/datasets/work/d61-af-soilmoisture/work/model_averaging/datafusion_yanco",
  paste0("1_modis_", index_name, "_interp")
)
landsat_root <- file.path(
  "/datasets/work/d61-af-soilmoisture/work/model_averaging/datafusion_yanco",
  paste0("0_landsat_", index_name, "_masked")
)
landsat_interp_root <- file.path(
  "/datasets/work/d61-af-soilmoisture/work/model_averaging/datafusion_yanco",
  paste0("1_landsat_", index_name, "_interp")
)
# Output folder for the fused NDVI, and a temporary folder for the fused patches that
# ubESTARFM() merges into each output file.
output_root <- file.path(
  "/datasets/work/d61-af-soilmoisture/work/model_averaging/1_downscaled_data",
  index_name
)
tmp_root <- file.path(
  "/datasets/work/d61-af-soilmoisture/work/tmp",
  index_name,
  "bias_correct"
)

dir.create(output_root, recursive = TRUE, showWarnings = FALSE)
dir.create(tmp_root, recursive = TRUE, showWarnings = FALSE)

# Candidate training dates every 16 days, the interval of the 16-day Landsat 8 product, from
# January 2021 to December 2022. This window covers 2021 and 2022 only, while the later steps
# read fused NDVI for every day from 2016 to 2021.
dates_of_interest <- seq(as.Date("2021-01-01"), as.Date("2022-12-31"), by = "16 days")

# Screen out cloudy scenes by file size. Cloud-removed pixels are stored as missing values, and
# scenes with more missing pixels are stored in smaller files, so file size serves as a quick
# proxy for clear-sky coverage. A date is kept for training only when its masked Landsat scene is
# larger than 3e6 bytes (3 MB) and the masked MODIS scene of the same date is larger than 1e6
# bytes (1 MB).
candidate_landsat <- file.path(
  landsat_root,
  format(dates_of_interest, "Landsat_NDVI_NBAR_cloudrm_%Y%m%d.tif")
)
valid_index <- which(has_min_size(candidate_landsat, min_size = 3e6))

candidate_modis <- file.path(
  modis_root,
  format(dates_of_interest[valid_index], "MCD43A4_NDVI_NBAR_cloudrm_%Y%m%d.tif")
)
valid_index <- valid_index[has_min_size(candidate_modis, min_size = 1e6)]

# Training pairs on the retained dates: interpolated Landsat scenes (fine resolution) and masked
# MODIS scenes (coarse resolution).
valid_dates   <- dates_of_interest[valid_index]
train_landsat <- file.path(
  landsat_interp_root,
  format(valid_dates, "Landsat_NDVI_NBAR_cloudrm_%Y%m%d.tif")
)
train_modis <- file.path(
  modis_root,
  format(valid_dates, "MCD43A4_NDVI_NBAR_cloudrm_%Y%m%d.tif")
)

# Prediction inputs: every masked MODIS NDVI scene in the folder, with the date read from the
# file name. Each output file takes the MODIS file name with MCD43A4 replaced by ESTARFM.
pred_modis <- list.files(
  modis_root,
  pattern    = "^MCD43A4_NDVI_NBAR_cloudrm_\\d{8}\\.tif$",
  full.names = TRUE
)
pred_dates <- as.Date(
  sub(".*_(\\d{8})\\.tif$", "\\1", basename(pred_modis)),
  format = "%Y%m%d"
)
output_files <- file.path(output_root, sub(product_name, "ESTARFM", basename(pred_modis)))

# Register n_workers worker processes as the foreach back end, so that ubESTARFM() fuses the
# patches of each scene in parallel.
worker_cluster <- parallel::makePSOCKcluster(n_workers)
doParallel::registerDoParallel(worker_cluster)

# Fuse each MODIS scene with the two training pairs that bracket its date: the pairs on
# valid_dates[pair_index] and valid_dates[pair_index + 1] serve every MODIS date from the first
# of these dates up to the day before the second. MODIS dates before the first retained training
# date, or on or after the last one, are not fused.
for (pair_index in seq_len(length(train_landsat) - 1)) {
  train_window <- valid_dates[pair_index:(pair_index + 1)]
  pred_index   <- which(pred_dates >= train_window[1] & pred_dates < train_window[2])

  for (pred_position in pred_index) {
    # w = 25 is the half-width of the search window, which spans 51 x 51 fine pixels around each
    # target pixel. ubESTARFM() revises fused values at or beyond DN_min and DN_max (0 and 1 for
    # NDVI), and patch_long = 200 splits each scene into patches of 200 x 200 pixels, which it
    # fuses as separate foreach tasks. tmp_path ends with a slash because ubESTARFM() appends the
    # patch file names to it with paste0().
    ubESTARFM(
      w           = 25,
      DN_min      = 0,
      DN_max      = 1,
      patch_long  = 200,
      tmp_path    = file.path(tmp_root, ""),
      out_path    = output_files[pred_position],
      method      = method_name,
      rst_fine1   = raster(train_landsat[pair_index]),
      rst_fine2   = raster(train_landsat[pair_index + 1]),
      rst_coarse1 = raster(train_modis[pair_index]),
      rst_coarse2 = raster(train_modis[pair_index + 1]),
      rst_coarse0 = raster(pred_modis[pred_position])
    )
  }
}

# Stop the worker processes now that every scene is fused.
parallel::stopCluster(worker_cluster)

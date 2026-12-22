#!/usr/bin/env Rscript
# Script: step1.2_data_fusion_lst.R
# Objective: Fuse MODIS and Landsat LST scenes with ubESTARFM to create daily 100 m LST predictors for the OzNet experiments.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-04-06
# Last updated: 2026-12-22
# Inputs: Masked and interpolated MODIS/Landsat LST rasters plus the external ubESTARFM implementation.
# Outputs: Fused daily LST rasters in /datasets/work/d61-af-soilmoisture/work/model_averaging/1_downscaled_data/lst/.
# Usage: Rscript scripts/analysis/step1.2_data_fusion_lst.R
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

# Input folders from the earlier LST project for Yanco: MODIS Terra daytime LST (MOD11A1) scenes
# and their interpolated versions, and cloud-masked Landsat LST scenes and their interpolated
# versions. The output folder receives the fused LST, and the temporary folder holds the fused
# patches that ubESTARFM() merges into each output file.
modis_root          <- "/datasets/work/d61-af-soilmoisture/work/lst_project/0_terra_data/Yanco"
modis_interp_root   <- "/datasets/work/d61-af-soilmoisture/work/lst_project/1_terra_interp/Yanco"
landsat_root        <- "/datasets/work/d61-af-soilmoisture/work/lst_project/0_landsat_masked/Yanco"
landsat_interp_root <- "/datasets/work/d61-af-soilmoisture/work/lst_project/1_landsat_interp/Yanco"
output_root         <- "/datasets/work/d61-af-soilmoisture/work/model_averaging/1_downscaled_data/lst"
tmp_root            <- "/datasets/work/d61-af-soilmoisture/work/tmp/lst/bias_correct"

dir.create(output_root, recursive = TRUE, showWarnings = FALSE)
dir.create(tmp_root, recursive = TRUE, showWarnings = FALSE)

# The zero bias method runs ubESTARFM, which removes the mean difference between the similar
# fine and coarse pixels of each search window from the fine pixels (a local bias correction);
# the paper uses it for LST. Candidate training dates fall every 16 days, the interval of the
# 16-day Landsat 8 product, from January 2021 to December 2022. This window covers 2021 and 2022
# only, while the later steps read fused LST for every day from 2016 to 2021.
method_name       <- "zero bias"
dates_of_interest <- seq(as.Date("2021-01-01"), as.Date("2022-12-31"), by = "16 days")

# Number of worker processes for the patch-wise fusion; the 2023 runs used 25 workers.
n_workers <- 25L

# Screen out cloudy scenes by file size. Cloud-affected pixels are stored as missing values, and
# scenes with more missing pixels are stored in smaller files, so file size serves as a quick
# proxy for clear-sky coverage. A date is kept for training only when its masked Landsat scene is
# larger than 2.5e6 bytes (2.5 MB) and the MODIS scene of the same date is larger than 1e6 bytes
# (1 MB).
candidate_landsat <- file.path(
  landsat_root,
  format(dates_of_interest, "Landsat_LST_cloudrm_%Y%m%d.tif")
)
valid_index <- which(has_min_size(candidate_landsat, min_size = 2.5e6))

candidate_modis <- file.path(
  modis_root,
  format(dates_of_interest[valid_index], "MOD11A1_LST_daytime_%Y%m%d.tif")
)
valid_index <- valid_index[has_min_size(candidate_modis, min_size = 1e6)]

# Training pairs on the retained dates: interpolated Landsat scenes (fine resolution) and
# interpolated MODIS scenes (coarse resolution).
valid_dates   <- dates_of_interest[valid_index]
train_landsat <- file.path(
  landsat_interp_root,
  format(valid_dates, "Landsat_LST_cloudrm_%Y%m%d.tif")
)
train_modis <- file.path(
  modis_interp_root,
  format(valid_dates, "MOD11A1_LST_daytime_%Y%m%d.tif")
)

# Prediction inputs: every interpolated MODIS LST scene in the folder, with the date read from
# the file name. Each output file takes the MODIS file name with the MOD11A1 prefix replaced by
# ubESTARFM.
pred_modis <- list.files(
  modis_interp_root,
  pattern    = "^MOD11A1_LST_daytime_\\d{8}\\.tif$",
  full.names = TRUE
)
pred_dates <- as.Date(
  sub(".*_(\\d{8})\\.tif$", "\\1", basename(pred_modis)),
  format = "%Y%m%d"
)
output_files <- file.path(
  output_root,
  sub("^MOD11A1_", "ubESTARFM_", basename(pred_modis))
)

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
    # target pixel. ubESTARFM() revises fused values at or beyond DN_min and DN_max (250 K and
    # 350 K for LST), and patch_long = 200 splits each scene into patches of 200 x 200 pixels,
    # which it fuses as separate foreach tasks. tmp_path ends with a slash because ubESTARFM()
    # appends the patch file names to it with paste0().
    ubESTARFM(
      w           = 25,
      DN_min      = 250,
      DN_max      = 350,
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

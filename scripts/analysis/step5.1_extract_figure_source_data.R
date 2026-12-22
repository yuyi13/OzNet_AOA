#!/usr/bin/env Rscript
# Script: step5.1_extract_figure_source_data.R
# Objective: Extract the compact source data of the scripted figures of Yu et al. (2025) from the processing store into scripts/figures/source_data/.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-21
# Last updated: 2026-12-21
# Inputs: The processing store named by OZNET_AOA_DATA_ROOT (default: the CSIRO store). Fig. 18 also reads the FAO GMIA v5 irrigation map named by OZNET_AOA_GMIA_PATH (default: <store>/external/gmia_v5_aei_pct.asc).
# Outputs: scripts/figures/source_data/fig*.{csv,tif,geojson}, or the folder named by OZNET_AOA_SOURCE_DATA_DIR.
# Usage: OZNET_AOA_DATA_ROOT=<store> Rscript scripts/analysis/step5.1_extract_figure_source_data.R [fig03 fig04 ... fig18]
# Dependencies: R packages terra, raster (display sampling of Fig. 5), caret, randomForest and xgboost (Figs. 8, 13 and 14), CAST (trainDI objects), utils, stats

# Reference only: the processing store is not public. The step was run on
# 21 December 2026, and its outputs are the files in scripts/figures/source_data/. Each figure has its
# own extraction function below; helper functions carry the figure prefix.

# ----------------------------------------------------------------------------
# Figure source data: Fig. 03
# ----------------------------------------------------------------------------

# Function: extract_fig03
# Objective: Write the 10% random sample of the training dissimilarity index (DI) of the RF model of the fourfold spatial CV, with the jittered x positions of its dots, for Fig. 3.
# Reads: 3_model_fitting/caret/rf_tdi_caret_4fold_spatial_cv.rds
# Writes: fig03_aoa_illustration_di_sample.csv

extract_fig03 <- function(data_root, out_dir) {
  # The CAST trainDI object holds the DI of every training record, computed
  # with the spatial CV folds (distance to the nearest record of other folds).
  train_di  <- readRDS(file.path(data_root, "3_model_fitting", "caret", "rf_tdi_caret_4fold_spatial_cv.rds"))
  di_values <- train_di$trainDI

  # Repeat the random draws of the original plotting code (0_aoa_illustration.R)
  # in the same order: set.seed(13), a 10% sample of the DI, then the jitter of
  # the dots left of the violin. The random state of the caller is restored.
  old_seed <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit({
    if (is.null(old_seed)) {
      rm(".Random.seed", envir = globalenv())
    } else {
      assign(".Random.seed", old_seed, envir = globalenv())
    }
  }, add = TRUE)

  set.seed(13)
  di_sample <- sample(di_values, length(di_values) * 0.1)
  x_jitter  <- jitter(rep(1, length(di_sample)) - 0.2, amount = 0.1)

  sample_df <- data.frame(
    di       = di_sample,
    x_jitter = x_jitter
  )

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out_path <- file.path(out_dir, "fig03_aoa_illustration_di_sample.csv")
  utils::write.csv(sample_df, out_path, row.names = FALSE, quote = FALSE)
  message(
    "Wrote ", out_path, " (", nrow(sample_df), " of ", length(di_values), " training records; ",
    "threshold of the full trainDI object: ", round(unname(train_di$threshold), 4), ")"
  )

  invisible(out_path)
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 04
# ----------------------------------------------------------------------------

# Function: extract_fig04
# Objective: Write the list of Landsat-MODIS pair dates that trained the albedo fusion, which Fig. 4 excludes from the comparison of MODIS and downscaled predictors.
# Reads: external/fusion_albedo_training_dates_from_file_sizes.csv; when that table is missing,
#        the file sizes of datafusion_yanco/0_landsat_albedo_masked/Landsat_albedo_NBAR_LiangMethod_cloudrm_<YYYYMMDD>.tif
#        and datafusion_yanco/0_modis_albedo_masked/MCD43A4_albedo_NBAR_cloudrm_<YYYYMMDD>.tif instead
# Writes: fig04_fusion_training_dates.csv
#
# The station records that Fig. 4 compares are the cleaned station tables
# already bundled in ancillary/OzNet_cleaned_data/ (identical to the archive's
# 2_cleaned_data/), so the training-date list is the only source data needed.

# Derive the training dates from the archived file sizes with the rule of the
# original fusion script (0_code/1_data_fusion_alb.R): a 16-day date trained the
# fusion when its Landsat albedo file exceeds 3e6 bytes (enough clear pixels) and
# its MODIS albedo file exceeds 1e6 bytes.
fig04_dates_from_file_sizes <- function(data_root) {
  pair_dates  <- seq(as.Date("2015-01-01"), as.Date("2022-12-31"), by = 16)
  date_labels <- format(pair_dates, "%Y%m%d")

  landsat_files <- file.path(
    data_root, "datafusion_yanco", "0_landsat_albedo_masked",
    paste0("Landsat_albedo_NBAR_LiangMethod_cloudrm_", date_labels, ".tif")
  )
  modis_files <- file.path(
    data_root, "datafusion_yanco", "0_modis_albedo_masked",
    paste0("MCD43A4_albedo_NBAR_cloudrm_", date_labels, ".tif")
  )

  # file.size() returns NA for a missing file; a missing file never trained the fusion.
  landsat_bytes <- file.size(landsat_files)
  modis_bytes   <- file.size(modis_files)
  is_training   <- !is.na(landsat_bytes) & landsat_bytes > 3e6 &
    !is.na(modis_bytes) & modis_bytes > 1e6

  data.frame(
    date            = format(pair_dates, "%Y-%m-%d"),
    landsat_bytes   = landsat_bytes,
    modis_bytes     = modis_bytes,
    fusion_training = is_training
  )
}

extract_fig04 <- function(data_root, out_dir) {
  size_table  <- file.path(data_root, "external", "fusion_albedo_training_dates_from_file_sizes.csv")
  landsat_dir <- file.path(data_root, "datafusion_yanco", "0_landsat_albedo_masked")

  # Prefer the table of file sizes recorded from the archive; fall back to the
  # archived fusion inputs themselves when the table is not available.
  if (file.exists(size_table)) {
    training_df <- utils::read.csv(size_table)
    training_df <- training_df[, c("date", "landsat_bytes", "modis_bytes", "fusion_training")]
  } else if (dir.exists(landsat_dir)) {
    training_df <- fig04_dates_from_file_sizes(data_root)
  } else {
    stop("Neither ", size_table, " nor ", landsat_dir, " exists; cannot derive the fusion training dates.")
  }

  training_df$fusion_training <- as.logical(training_df$fusion_training)

  if (anyNA(training_df$fusion_training) || sum(training_df$fusion_training) == 0) {
    stop("The fusion training flags are missing or all FALSE; check the inputs of extract_fig04().")
  }

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out_file <- file.path(out_dir, "fig04_fusion_training_dates.csv")
  utils::write.csv(training_df, out_file, row.names = FALSE)

  invisible(out_file)
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 05
# ----------------------------------------------------------------------------

# Function: extract_fig05
# Objective: Write the MODIS and downscaled albedo, NDVI and LST maps of 2 April 2017 that Fig. 5 draws, as the regular sample of the study area that the published panels show and as the full-resolution zoom window over cluster B.
# Reads: datafusion_yanco/0_modis_albedo_masked/MCD43A4_albedo_NBAR_cloudrm_20170402.tif
#        datafusion_yanco/0_modis_ndvi_masked/MCD43A4_NDVI_NBAR_cloudrm_20170402.tif
#        datafusion_yanco/0_modis_lst_masked/MOD11A1_LST_daytime_20170402.tif
#        1_downscaled_data/albedo/ESTARFM_albedo_NBAR_cloudrm_20170402.tif
#        1_downscaled_data/NDVI/ESTARFM_NDVI_NBAR_cloudrm_20170402.tif
#        1_downscaled_data/LST/ubESTARFM_LST_daytime_20170402.tif
# Writes: fig05_<variable>_20170402_study_area.tif and fig05_<variable>_20170402_cluster_b.tif
#         for <variable> = albedo, ndvi, lst; two layers each, "modis" and "downscaled";
#         unclamped float32 values, losslessly compressed

# Read one archived map and crop it to the study area (146.00-147.00 E,
# 34.30-35.30 S); the archived maps already cover exactly this extent, so the
# crop is a safeguard.
fig05_read_map <- function(path, study_extent) {
  if (!file.exists(path)) {
    stop("Missing archive file: ", path)
  }

  terra::crop(terra::rast(path), study_extent, snap = "near")
}

# Take the regular sample of a map that the image() method of the raster
# package drew for the published full-extent panels (raster::sampleRegular()
# with its default maxpixels = 500000): the rows and columns nearest to the
# centres of equal intervals, 707 x 707 cells of a 1000 x 1000 map, over the
# same extent. The values of the sampled cells are unchanged.
fig05_regular_sample <- function(map_layer, max_cells = 500000) {
  n_rows <- terra::nrow(map_layer)
  n_cols <- terra::ncol(map_layer)

  if (n_rows * n_cols <= max_cells) {
    return(map_layer)
  }

  step       <- sqrt(n_rows * n_cols / max_cells)
  n_rows_out <- max(1, floor(n_rows / step))
  n_cols_out <- max(1, floor(n_cols / step))

  sample_rows <- unique(round(n_rows / n_rows_out * seq_len(n_rows_out) - 0.5 * n_rows / n_rows_out))
  sample_cols <- unique(round(n_cols / n_cols_out * seq_len(n_cols_out) - 0.5 * n_cols / n_cols_out))
  sample_rows <- sample_rows[sample_rows > 0]
  sample_cols <- sample_cols[sample_cols > 0]

  value_matrix <- terra::as.matrix(map_layer, wide = TRUE)[sample_rows, sample_cols, drop = FALSE]

  sampled_map <- terra::rast(
    nrows = length(sample_rows),
    ncols = length(sample_cols),
    ext   = terra::ext(map_layer),
    crs   = terra::crs(map_layer)
  )
  # terra fills cell values row by row, from the north-west corner.
  terra::values(sampled_map) <- as.vector(t(value_matrix))
  names(sampled_map)         <- names(map_layer)

  sampled_map
}

# Write a two-layer map losslessly (DEFLATE with the floating-point predictor):
# rounding to 16-bit integers (0.0001 for albedo and NDVI, 0.01 K for LST)
# moved 0.1-0.8% of the downscaled cells into a neighbouring colour of the
# 64-colour ramps in a test, so the archived float32 values are kept.
fig05_write_pair <- function(map_pair, out_file) {
  terra::writeRaster(
    map_pair,
    out_file,
    overwrite = TRUE,
    datatype  = "FLT4S",
    gdal      = c("COMPRESS=DEFLATE", "PREDICTOR=3", "ZLEVEL=9", "INTERLEAVE=BAND")
  )

  out_file
}

extract_fig05 <- function(data_root, out_dir) {
  example_date <- "20170402"
  study_extent <- terra::ext(146, 147, -35.3, -34.3)
  zoom_extent  <- terra::ext(146.25, 146.35, -35.02, -34.92)

  map_files <- data.frame(
    variable   = c("albedo", "ndvi", "lst"),
    modis      = c(
      file.path("datafusion_yanco", "0_modis_albedo_masked", paste0("MCD43A4_albedo_NBAR_cloudrm_", example_date, ".tif")),
      file.path("datafusion_yanco", "0_modis_ndvi_masked", paste0("MCD43A4_NDVI_NBAR_cloudrm_", example_date, ".tif")),
      file.path("datafusion_yanco", "0_modis_lst_masked", paste0("MOD11A1_LST_daytime_", example_date, ".tif"))
    ),
    downscaled = c(
      file.path("1_downscaled_data", "albedo", paste0("ESTARFM_albedo_NBAR_cloudrm_", example_date, ".tif")),
      file.path("1_downscaled_data", "NDVI", paste0("ESTARFM_NDVI_NBAR_cloudrm_", example_date, ".tif")),
      file.path("1_downscaled_data", "LST", paste0("ubESTARFM_LST_daytime_", example_date, ".tif"))
    )
  )

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out_files <- character(0)

  for (map_index in seq_len(nrow(map_files))) {
    modis_map      <- fig05_read_map(file.path(data_root, map_files$modis[map_index]), study_extent)
    downscaled_map <- fig05_read_map(file.path(data_root, map_files$downscaled[map_index]), study_extent)

    # Both layers must share the 100 m grid, because the figure draws them with
    # the same extent and the same zoom window.
    terra::compareGeom(modis_map, downscaled_map, stopOnError = TRUE)

    map_pair        <- c(modis_map, downscaled_map)
    names(map_pair) <- c("modis", "downscaled")

    sampled_pair <- c(fig05_regular_sample(map_pair[["modis"]]), fig05_regular_sample(map_pair[["downscaled"]]))
    zoomed_pair  <- terra::crop(map_pair, zoom_extent, snap = "near")

    file_stem <- file.path(out_dir, paste0("fig05_", map_files$variable[map_index], "_", example_date))
    out_files <- c(
      out_files,
      fig05_write_pair(sampled_pair, paste0(file_stem, "_study_area.tif")),
      fig05_write_pair(zoomed_pair, paste0(file_stem, "_cluster_b.tif"))
    )
  }

  invisible(out_files)
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 06
# ----------------------------------------------------------------------------

# Function: extract_fig06
# Objective: Write the observed and fitted soil moisture of the fourfold spatial CV of RF and XGB (2016-2019), from which Fig. 6 computes its site metrics.
# Reads: 3_model_fitting/validation/rf_validation_iteration_{1,2,3,4}.csv, 3_model_fitting/validation/xgb_validation_iteration_{1,2,3,4}.csv
# Writes: fig06_validation_spatial_cv.csv

# Read the RF and XGB validation tables of one CV fold and join them; both
# tables hold the same held-out records in the same order, which is checked
# here so that the two fitted columns can share one observed column.
fig06_read_fold <- function(validation_dir, fold_id) {
  rf_df  <- utils::read.csv(file.path(validation_dir, paste0("rf_validation_iteration_", fold_id, ".csv")))
  xgb_df <- utils::read.csv(file.path(validation_dir, paste0("xgb_validation_iteration_", fold_id, ".csv")))

  if (!identical(rf_df$value_true, xgb_df$value_true) || !identical(rf_df$sitename, xgb_df$sitename)) {
    stop("RF and XGB validation records differ in fold ", fold_id)
  }

  data.frame(
    fold          = fold_id,
    site          = rf_df$sitename,
    observed_sm   = rf_df$value_true,
    rf_fitted_sm  = rf_df$value_fitted,
    xgb_fitted_sm = xgb_df$value_fitted
  )
}

extract_fig06 <- function(data_root, out_dir) {
  validation_dir <- file.path(data_root, "3_model_fitting", "validation")
  fold_ids       <- seq_len(4)

  # Preallocate one table per fold, then stack them in fold order.
  fold_tables <- vector("list", length(fold_ids))
  for (fold_index in seq_along(fold_ids)) {
    fold_tables[[fold_index]] <- fig06_read_fold(validation_dir, fold_ids[fold_index])
  }
  validation_df <- do.call(rbind, fold_tables)

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out_path <- file.path(out_dir, "fig06_validation_spatial_cv.csv")
  utils::write.csv(validation_df, out_path, row.names = FALSE, quote = FALSE)
  message("Wrote ", out_path, " (", nrow(validation_df), " rows)")

  invisible(out_path)
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 07
# ----------------------------------------------------------------------------

# Function: extract_fig07
# Objective: Write the observed and fitted soil moisture of the cross-cluster (CC) validation of RF and XGB (2016-2019), from which Fig. 7 computes its site metrics.
# Reads: 3_model_fitting/validation/rf_validation_cluster_{A,B,A+B}.csv, 3_model_fitting/validation/xgb_validation_cluster_{A,B,A+B}.csv
# Writes: fig07_validation_cross_cluster.csv

# Read the RF and XGB validation tables of one held-out group and join them;
# both tables hold the same records in the same order, which is checked here.
fig07_read_group <- function(validation_dir, file_suffix, test_group) {
  rf_df  <- utils::read.csv(file.path(validation_dir, paste0("rf_validation_cluster_", file_suffix, ".csv")))
  xgb_df <- utils::read.csv(file.path(validation_dir, paste0("xgb_validation_cluster_", file_suffix, ".csv")))

  if (!identical(rf_df$value_true, xgb_df$value_true) || !identical(rf_df$sitename, xgb_df$sitename)) {
    stop("RF and XGB validation records differ for cluster file ", file_suffix)
  }

  data.frame(
    test_group    = test_group,
    site          = rf_df$sitename,
    observed_sm   = rf_df$value_true,
    rf_fitted_sm  = rf_df$value_fitted,
    xgb_fitted_sm = xgb_df$value_fitted
  )
}

extract_fig07 <- function(data_root, out_dir) {
  validation_dir <- file.path(data_root, "3_model_fitting", "validation")

  # Sites in cluster A were predicted by models trained in cluster B and vice
  # versa; the four sites outside both clusters were predicted by models
  # trained on clusters A and B together (file suffix A+B).
  group_info <- data.frame(
    file_suffix = c("A", "B", "A+B"),
    test_group  = c("cluster_A", "cluster_B", "remaining_sites")
  )

  group_tables <- vector("list", nrow(group_info))
  for (group_index in seq_len(nrow(group_info))) {
    group_tables[[group_index]] <- fig07_read_group(
      validation_dir = validation_dir,
      file_suffix    = group_info$file_suffix[group_index],
      test_group     = group_info$test_group[group_index]
    )
  }
  validation_df <- do.call(rbind, group_tables)

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out_path <- file.path(out_dir, "fig07_validation_cross_cluster.csv")
  utils::write.csv(validation_df, out_path, row.names = FALSE, quote = FALSE)
  message("Wrote ", out_path, " (", nrow(validation_df), " rows)")

  invisible(out_path)
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 08
# ----------------------------------------------------------------------------

# Function: extract_fig08
# Objective: Write the SHAP values and feature values of the six most important predictors of RF and XGB (training records 2016-2019) for all sites, cluster A and cluster B, for Fig. 8.
# Reads: 0_code/oznet_studysites.csv, 2_cleaned_data/OzNet_<site>_cleaned_data.csv (28 sites),
#        3_model_fitting/final_model/xgb_model_final.rds, 3_model_fitting/trained_models/xgb_model_cluster_A.rds,
#        3_model_fitting/trained_models/xgb_model_cluster_B.rds, 3_model_fitting/shap/shap_rf_cv.rds
# Writes: fig08_shap_values.csv, fig08_shap_feature_values.csv, fig08_shap_importance.csv
#
# Provenance of the panels:
# - XGB, panels (d)-(f): TreeSHAP values of the archived XGB models that the
#   original plotting code (0_code/3_shapviz.R) explained. Panel (d) explains the
#   final all-site model on all training records. Panels (e) and (f) explain
#   trained_models/xgb_model_cluster_A.rds on the cluster A records and
#   xgb_model_cluster_B.rds on the cluster B records; following
#   0_code/3_model_cross_val.R these models were trained on the other cluster
#   (cluster A model = trained on cluster B). These values reproduce the
#   predictor order and the shapes of the published panels; the restored
#   cluster models also reproduce the archived CC predictions exactly.
# - RF, panels (a)-(c): the published RF panels came from H2O random forests
#   that 3_shapviz.R trained for the plot and never saved. The archived Kernel
#   SHAP values of the RF model of the fourfold spatial CV (shap_rf_cv.rds,
#   from 0_code/3_shap_kernel.R) are used instead, for all training records and
#   for the records of the cluster A and cluster B sites. They are not the
#   published RF values, and their predictor order differs.

# Read the training records of 2016-2019 of all sites as in 3_shapviz.R and
# 3_shap_kernel.R: drop records whose 100 m and 500 m NDVI differ by more than
# 0.4, then records with any missing value.
fig08_read_training_records <- function(data_root, site_names) {
  site_tables <- vector("list", length(site_names))

  for (site_index in seq_along(site_names)) {
    site_table <- utils::read.csv(file.path(
      data_root, "2_cleaned_data", paste0("OzNet_", site_names[site_index], "_cleaned_data.csv")
    ))
    record_dates <- as.Date(site_table$time)
    site_table   <- site_table[record_dates >= as.Date("2016-01-01") & record_dates <= as.Date("2019-12-31"), ]

    site_table$site           <- rep(site_names[site_index], nrow(site_table))
    site_tables[[site_index]] <- site_table
  }

  records       <- do.call(rbind, site_tables)
  ndvi_outliers <- which(abs(records$ndvi_100m - records$ndvi_500m) > 0.4)

  if (length(ndvi_outliers) > 0) {
    records <- records[-ndvi_outliers, ]
  }

  records           <- stats::na.omit(records)
  rownames(records) <- NULL
  records
}

# Rebuild an archived XGBoost booster: the boosters were serialised with an
# older XGBoost and are restored from their raw buffer for xgboost 3.x.
fig08_restore_xgb <- function(model_path) {
  old_model <- readRDS(model_path)
  xgb_ns    <- getNamespace("xgboost")
  booster   <- .Call(get("XGBoosterCreate_R", envir = xgb_ns), list())

  .Call(
    get("XGBoosterUnserializeFromBuffer_R", envir = xgb_ns),
    xgboost:::xgb.get.handle(booster),
    old_model$raw
  )

  list(booster = booster, feature_names = old_model$feature_names)
}

# TreeSHAP values of one archived XGB model for the given predictor table, as
# computed by shapviz::shapviz() for an xgb.Booster (predcontrib = TRUE). The
# check confirms that SHAP values plus intercept add up to the prediction.
fig08_xgb_shap <- function(model_path, predictors) {
  restored  <- fig08_restore_xgb(model_path)
  x_matrix  <- data.matrix(predictors[, restored$feature_names])
  contrib   <- stats::predict(restored$booster, newdata = x_matrix, predcontrib = TRUE)
  predicted <- stats::predict(restored$booster, newdata = x_matrix)

  if (max(abs(rowSums(contrib) - predicted)) > 1e-5) {
    stop("SHAP values do not add up to the predictions of ", model_path)
  }

  contrib[, restored$feature_names, drop = FALSE]
}

extract_fig08 <- function(data_root, out_dir) {
  # Check every model input first and stop with a clear message when one is
  # missing, because the later steps would fail with an unclear error.
  model_files <- file.path(data_root, "3_model_fitting", c(
    "final_model/xgb_model_final.rds",
    "trained_models/xgb_model_cluster_A.rds",
    "trained_models/xgb_model_cluster_B.rds",
    "shap/shap_rf_cv.rds"
  ))
  missing_files <- model_files[!file.exists(model_files)]
  if (length(missing_files) > 0) {
    stop("Missing archive files for Fig. 8: ", paste(missing_files, collapse = ", "))
  }

  model_dir <- file.path(data_root, "3_model_fitting")
  site_df   <- utils::read.csv(file.path(data_root, "0_code", "oznet_studysites.csv"))
  records   <- fig08_read_training_records(data_root, site_df$sitename)

  feature_names  <- c("dem", "awc", "clay", "silt", "sand", "lst_100m", "albedo_100m", "ndvi_100m",
                      "et_100m", "tavg", "vpd", "srad", "rain")
  record_cluster <- site_df$cluster[match(records$site, site_df$sitename)]
  record_cluster[is.na(record_cluster)] <- "none"

  # The archived XGBoost boosters print a compatibility notice when restored;
  # silence it while they are in use.
  old_config <- xgboost::xgb.get.config()
  xgboost::xgb.set.config(verbosity = 0)
  on.exit(xgboost::xgb.set.config(verbosity = old_config$verbosity), add = TRUE)

  # Kernel SHAP values of the RF spatial-CV model; their records must be the
  # training records rebuilt above, in the same order.
  rf_kernel_shap <- readRDS(file.path(model_dir, "shap", "shap_rf_cv.rds"))
  if (!isTRUE(all.equal(unname(rf_kernel_shap$X), unname(data.matrix(records[, colnames(rf_kernel_shap$X)]))))) {
    stop("The records of shap_rf_cv.rds differ from the rebuilt training records")
  }
  rf_shap <- rf_kernel_shap$S[, feature_names]

  panel_info <- data.frame(
    panel       = c("a", "b", "c", "d", "e", "f"),
    model       = rep(c("RF", "XGB"), each = 3),
    sites       = rep(c("all", "cluster_A", "cluster_B"), times = 2),
    shap_source = c(
      rep("3_model_fitting/shap/shap_rf_cv.rds", 3),
      "3_model_fitting/final_model/xgb_model_final.rds",
      "3_model_fitting/trained_models/xgb_model_cluster_A.rds",
      "3_model_fitting/trained_models/xgb_model_cluster_B.rds"
    )
  )

  # SHAP values and importance of every panel; the six features with the
  # largest mean absolute SHAP value of a panel are kept for plotting.
  panel_shap       <- vector("list", nrow(panel_info))
  panel_importance <- vector("list", nrow(panel_info))

  for (panel_index in seq_len(nrow(panel_info))) {
    panel_sites <- panel_info$sites[panel_index]
    record_ids  <- if (panel_sites == "all") {
      seq_len(nrow(records))
    } else {
      which(record_cluster == sub("cluster_", "", panel_sites))
    }

    shap_mat <- if (panel_info$model[panel_index] == "RF") {
      rf_shap[record_ids, , drop = FALSE]
    } else {
      fig08_xgb_shap(file.path(data_root, panel_info$shap_source[panel_index]), records[record_ids, feature_names])
    }

    importance <- sort(colMeans(abs(shap_mat)), decreasing = TRUE)
    panel_importance[[panel_index]] <- data.frame(
      panel         = panel_info$panel[panel_index],
      model         = panel_info$model[panel_index],
      sites         = panel_sites,
      feature       = names(importance),
      mean_abs_shap = signif(unname(importance), 6),
      rank          = seq_along(importance)
    )
    panel_shap[[panel_index]] <- list(record_ids = record_ids, shap = shap_mat[, names(importance)[seq_len(6)], drop = FALSE])
  }

  # Wide table of SHAP values (m3/m3) with one column per plotted feature; a
  # feature outside the top six of a panel is left empty for that panel.
  plotted_features <- intersect(feature_names, unique(unlist(lapply(panel_shap, function(item) colnames(item$shap)))))
  shap_tables      <- vector("list", nrow(panel_info))

  for (panel_index in seq_len(nrow(panel_info))) {
    item        <- panel_shap[[panel_index]]
    shap_values <- matrix(NA_real_, nrow = length(item$record_ids), ncol = length(plotted_features),
                          dimnames = list(NULL, plotted_features))
    shap_values[, colnames(item$shap)] <- round(item$shap, 5)

    shap_tables[[panel_index]] <- data.frame(
      panel     = panel_info$panel[panel_index],
      model     = panel_info$model[panel_index],
      sites     = panel_info$sites[panel_index],
      record_id = item$record_ids,
      shap_values
    )
  }

  shap_df <- do.call(rbind, shap_tables)

  # Feature values of every training record in their original units, keyed by
  # record_id, for the colour scale of the plot.
  feature_df <- data.frame(
    record_id = seq_len(nrow(records)),
    site      = records$site,
    cluster   = record_cluster,
    date      = records$time,
    records[, plotted_features]
  )

  importance_df <- do.call(rbind, panel_importance)
  importance_df$shap_source <- panel_info$shap_source[match(importance_df$panel, panel_info$panel)]

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out_paths <- file.path(out_dir, c("fig08_shap_values.csv", "fig08_shap_feature_values.csv", "fig08_shap_importance.csv"))
  utils::write.csv(shap_df, out_paths[1], row.names = FALSE, quote = FALSE, na = "")
  utils::write.csv(feature_df, out_paths[2], row.names = FALSE, quote = FALSE)
  utils::write.csv(importance_df, out_paths[3], row.names = FALSE, quote = FALSE)
  message("Wrote ", paste(out_paths, collapse = ", "))

  invisible(out_paths)
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 10
# ----------------------------------------------------------------------------

# Function: extract_fig10
# Objective: Write the median DI maps, the AOA maps, the DI thresholds and the AOA area percentages of the study area shown in Fig. 10.
# Reads: 6_aoa_metrics/study_area/di_median_{rf,xgb}_{spatial_cv,cr_cluster}.tif
#        6_aoa_metrics/study_area/aoa_major_{rf,xgb}_{spatial_cv,cr_cluster}.tif
#        3_model_fitting/caret/{rf,xgb}_tdi_caret_{4fold_spatial_cv,cross_cluster}.rds
# Writes: fig10_di_median_study_area.tif (four layers: rf_cv, rf_cc, xgb_cv, xgb_cc)
#         fig10_aoa_study_area.tif (the same four layers)
#         fig10_di_thresholds_and_aoa_area.csv

# Colour scale of the DI maps: 64 colours over DI 0-5, with three integer
# steps per colour, so that every stored cell keeps its plotted colour.
fig10_di_scale <- function() {
  list(n_colours = 64, n_steps = 3, zmax = 5)
}

# Colour class (0-63) that graphics::image() gives a value when zlim and col
# are set and breaks are not; values outside zlim get NA (not drawn).
fig10_image_class <- function(values, zmax, n_colours) {
  colour_class <- floor((n_colours - 1e-05) * values / zmax + 1e-07)
  colour_class[colour_class < 0 | colour_class >= n_colours] <- NA
  colour_class
}

# Encode median DI as integer codes 1-192. DI is clipped to 0-5, as the
# original plotting code did; each cell is assigned to its image() colour
# class and to one of three equal steps within that class. Decoding with
# DI = (code - 0.5) * 5 / 192 returns a value inside the same colour class.
fig10_encode_di <- function(di_values) {
  scale_info   <- fig10_di_scale()
  di_values    <- pmin(pmax(di_values, 0), scale_info$zmax)
  colour_class <- fig10_image_class(di_values, scale_info$zmax, scale_info$n_colours)

  # The clipped maximum (DI = 5) belongs to the top colour class.
  colour_class[!is.na(di_values) & is.na(colour_class)] <- scale_info$n_colours - 1

  step_in_class <- floor((di_values / scale_info$zmax * scale_info$n_colours - colour_class) * scale_info$n_steps)
  step_in_class <- pmin(pmax(step_in_class, 0), scale_info$n_steps - 1)

  colour_class * scale_info$n_steps + step_in_class + 1
}

# Write integer codes as a compressed GeoTIFF whose scale and offset decode
# them as value = (code - 0.5) * step. terra divides by the scale and
# truncates when it writes integers, so the values passed are
# (code - 0.25) * step, which store exactly the code. The raw codes are read
# back and compared with the intended codes. PHOTOMETRIC=MINISBLACK keeps
# GDAL from tagging three- or four-band byte files as RGB(A) images.
fig10_write_codes <- function(code_stack, file_path, step, datatype, na_flag) {
  terra::writeRaster(
    (code_stack - 0.25) * step,
    filename  = file_path,
    datatype  = datatype,
    NAflag    = na_flag,
    scale     = step,
    offset    = -0.5 * step,
    gdal      = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=9", "INTERLEAVE=BAND", "PHOTOMETRIC=MINISBLACK"),
    overwrite = TRUE
  )

  raw_stack <- terra::rast(file_path)
  terra::scoff(raw_stack) <- NULL
  raw_codes      <- terra::values(raw_stack, mat = FALSE)
  intended_codes <- terra::values(code_stack, mat = FALSE)
  if (!identical(is.na(raw_codes), is.na(intended_codes)) || any(raw_codes != intended_codes, na.rm = TRUE)) {
    stop("Stored codes differ from the intended codes in ", file_path)
  }

  invisible(file_path)
}

extract_fig10 <- function(data_root, out_dir) {
  aoa_dir   <- file.path(data_root, "6_aoa_metrics", "study_area")
  caret_dir <- file.path(data_root, "3_model_fitting", "caret")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  # Model and validation design in the panel order of Fig. 10.
  design <- data.frame(
    layer            = c("rf_cv", "rf_cc", "xgb_cv", "xgb_cc"),
    model            = c("RF", "RF", "XGB", "XGB"),
    validation       = c("CV", "CC", "CV", "CC"),
    model_file       = c("rf", "rf", "xgb", "xgb"),
    caret_suffix     = c("4fold_spatial_cv", "cross_cluster", "4fold_spatial_cv", "cross_cluster"),
    aoa_suffix       = c("spatial_cv", "cr_cluster", "spatial_cv", "cr_cluster"),
    stringsAsFactors = FALSE
  )

  scale_info   <- fig10_di_scale()
  di_step      <- scale_info$zmax / (scale_info$n_colours * scale_info$n_steps)
  n_layers     <- nrow(design)
  di_layers    <- vector("list", n_layers)
  aoa_layers   <- vector("list", n_layers)
  summary_rows <- vector("list", n_layers)

  for (layer_index in seq_len(n_layers)) {
    model_file <- design$model_file[layer_index]
    aoa_suffix <- design$aoa_suffix[layer_index]

    di_raster      <- terra::rast(file.path(aoa_dir, paste0("di_median_", model_file, "_", aoa_suffix, ".tif")))
    aoa_raster     <- terra::rast(file.path(aoa_dir, paste0("aoa_major_", model_file, "_", aoa_suffix, ".tif")))
    threshold_info <- readRDS(file.path(caret_dir, paste0(model_file, "_tdi_caret_", design$caret_suffix[layer_index], ".rds")))

    # AOA area as in the original code: cells inside the AOA as a percentage
    # of all cells of the region, no-data cells included in the denominator.
    aoa_values <- terra::values(aoa_raster, mat = FALSE)
    aoa_cells  <- sum(aoa_values == 1, na.rm = TRUE)

    summary_rows[[layer_index]] <- data.frame(
      layer            = design$layer[layer_index],
      model            = design$model[layer_index],
      validation       = design$validation[layer_index],
      di_threshold     = threshold_info$threshold,
      aoa_cells        = aoa_cells,
      no_data_cells    = sum(is.na(aoa_values)),
      total_cells      = length(aoa_values),
      aoa_area_percent = aoa_cells / length(aoa_values) * 100,
      stringsAsFactors = FALSE
    )

    # Encode DI and check that every decoded value keeps its colour class.
    di_values      <- terra::values(di_raster, mat = FALSE)
    di_codes       <- fig10_encode_di(di_values)
    original_class <- fig10_image_class(pmin(pmax(di_values, 0), scale_info$zmax), scale_info$zmax, scale_info$n_colours)
    decoded_class  <- fig10_image_class((di_codes - 0.5) * di_step, scale_info$zmax, scale_info$n_colours)
    original_class[!is.na(di_values) & is.na(original_class)] <- scale_info$n_colours - 1
    if (!identical(original_class, decoded_class)) {
      stop("Encoded DI changes the colour class of some cells: ", design$layer[layer_index])
    }

    di_layer                  <- terra::rast(di_raster)
    terra::values(di_layer)   <- di_codes
    di_layers[[layer_index]]  <- di_layer
    aoa_layers[[layer_index]] <- aoa_raster
  }

  di_stack         <- terra::rast(di_layers)
  aoa_stack        <- terra::rast(aoa_layers)
  names(di_stack)  <- design$layer
  names(aoa_stack) <- design$layer

  fig10_write_codes(
    di_stack,
    file.path(out_dir, "fig10_di_median_study_area.tif"),
    step     = di_step,
    datatype = "INT1U",
    na_flag  = 255
  )
  # AOA layers (1 inside, 0 outside) with the archive values, as bytes.
  terra::writeRaster(
    aoa_stack,
    filename  = file.path(out_dir, "fig10_aoa_study_area.tif"),
    datatype  = "INT1U",
    NAflag    = 255,
    gdal      = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=9", "INTERLEAVE=BAND", "PHOTOMETRIC=MINISBLACK"),
    overwrite = TRUE
  )

  summary_table <- do.call(rbind, summary_rows)
  rownames(summary_table) <- NULL
  utils::write.csv(summary_table, file.path(out_dir, "fig10_di_thresholds_and_aoa_area.csv"), row.names = FALSE)

  invisible(summary_table)
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 11
# ----------------------------------------------------------------------------

# Function: extract_fig11
# Objective: Write the predicted SM maps of RF and XGB on 1 Feb 2017 and 1 Aug 2017 for the study area and the two cluster windows, and the 1 km AOA layers outlined in Fig. 11.
# Reads: 4_upscaled_sm/study_area/global/{rf,xgb}/Upscaled_SM_{rf,xgb}_daily_100m_{20170201,20170801}.tif
#        4_upscaled_sm/study_area/clusterA/{rf,xgb}/Upscaled_SM_{rf,xgb}_daily_100m_cluster_A_{20170201,20170801}.tif
#        4_upscaled_sm/study_area/clusterB/{rf,xgb}/Upscaled_SM_{rf,xgb}_daily_100m_cluster_B_{20170201,20170801}.tif
#        6_aoa_metrics/study_area/aoa_major_{rf,xgb}_spatial_cv.tif
# Writes: fig11_sm_study_area.tif (four layers: rf_cv_20170201, xgb_cv_20170201, rf_cv_20170801, xgb_cv_20170801)
#         fig11_sm_cluster_a.tif and fig11_sm_cluster_b.tif (eight layers each: {rf,xgb}_{cv,cc}_{20170201,20170801})
#         fig11_aoa_1km.tif (two layers: rf_cv, xgb_cv)

# Colour scale of the SM maps: 64 colours over 0-0.5 m3/m3, with eight
# integer steps per colour (2^-10 m3/m3), so that every stored cell keeps
# its plotted colour.
fig11_sm_scale <- function() {
  list(n_colours = 64, n_steps = 8, zmax = 0.5)
}

# Colour class (0-63) that graphics::image() gives a value when zlim and col
# are set and breaks are not; values outside zlim get NA (not drawn).
fig11_image_class <- function(values, zmax, n_colours) {
  colour_class <- floor((n_colours - 1e-05) * values / zmax + 1e-07)
  colour_class[colour_class < 0 | colour_class >= n_colours] <- NA
  colour_class
}

# Encode SM as integer codes. A cell drawn by image() is assigned to its
# colour class and to one of eight equal steps within that class; a cell
# above 0.5 m3/m3 (left blank by image()) keeps a code above the colour
# range. Decoding with SM = (code - 0.5) * 2^-10 returns a value inside the
# same colour class, or above 0.5 m3/m3 for the blank cells.
fig11_encode_sm <- function(sm_values) {
  scale_info <- fig11_sm_scale()
  sm_step    <- scale_info$zmax / (scale_info$n_colours * scale_info$n_steps)

  if (any(sm_values < 0, na.rm = TRUE)) {
    stop("Negative SM values cannot be stored as unsigned codes.")
  }

  colour_class  <- fig11_image_class(sm_values, scale_info$zmax, scale_info$n_colours)
  step_in_class <- floor((sm_values / scale_info$zmax * scale_info$n_colours - colour_class) * scale_info$n_steps)
  step_in_class <- pmin(pmax(step_in_class, 0), scale_info$n_steps - 1)
  sm_codes      <- colour_class * scale_info$n_steps + step_in_class + 1

  above_range           <- !is.na(sm_values) & is.na(colour_class)
  sm_codes[above_range] <- floor(sm_values[above_range] / sm_step) + 1

  sm_codes
}

# Write integer codes as a compressed GeoTIFF whose scale and offset decode
# them as value = (code - 0.5) * step. terra divides by the scale and
# truncates when it writes integers, so the values passed are
# (code - 0.25) * step, which store exactly the code. The raw codes are read
# back and compared with the intended codes. PHOTOMETRIC=MINISBLACK keeps
# GDAL from tagging three- or four-band byte files as RGB(A) images.
fig11_write_codes <- function(code_stack, file_path, step, datatype, na_flag) {
  terra::writeRaster(
    (code_stack - 0.25) * step,
    filename  = file_path,
    datatype  = datatype,
    NAflag    = na_flag,
    scale     = step,
    offset    = -0.5 * step,
    gdal      = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=9", "INTERLEAVE=BAND", "PHOTOMETRIC=MINISBLACK"),
    overwrite = TRUE
  )

  raw_stack <- terra::rast(file_path)
  terra::scoff(raw_stack) <- NULL
  raw_codes      <- terra::values(raw_stack, mat = FALSE)
  intended_codes <- terra::values(code_stack, mat = FALSE)
  if (!identical(is.na(raw_codes), is.na(intended_codes)) || any(raw_codes != intended_codes, na.rm = TRUE)) {
    stop("Stored codes differ from the intended codes in ", file_path)
  }

  invisible(file_path)
}

# Replace the values of an SM layer by their codes and check that every
# decoded value keeps the colour class (or the blank state) of the original.
fig11_code_layer <- function(sm_layer) {
  scale_info <- fig11_sm_scale()
  sm_step    <- scale_info$zmax / (scale_info$n_colours * scale_info$n_steps)
  sm_values  <- terra::values(sm_layer, mat = FALSE)
  sm_codes   <- fig11_encode_sm(sm_values)

  original_class <- fig11_image_class(sm_values, scale_info$zmax, scale_info$n_colours)
  decoded_class  <- fig11_image_class((sm_codes - 0.5) * sm_step, scale_info$zmax, scale_info$n_colours)
  if (!identical(original_class, decoded_class)) {
    stop("Encoded SM changes the colour class of some cells.")
  }

  code_layer <- terra::rast(sm_layer)
  terra::values(code_layer) <- sm_codes
  code_layer
}

extract_fig11 <- function(data_root, out_dir) {
  sm_dir  <- file.path(data_root, "4_upscaled_sm", "study_area")
  aoa_dir <- file.path(data_root, "6_aoa_metrics", "study_area")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  plot_dates  <- c("20170201", "20170801")
  model_files <- c("rf", "xgb")

  # Cluster windows of the zoomed panels. Cluster A maps of the CC models
  # extend further north and are cropped to the cluster box, as in the
  # original code; the CV (study area) maps are cropped to the same windows.
  cluster_a_extent <- terra::ext(146.06, 146.16, -34.77, -34.67)
  cluster_b_extent <- terra::ext(146.25, 146.35, -35.02, -34.92)

  n_study_layers   <- length(plot_dates) * length(model_files)
  study_layers     <- vector("list", n_study_layers)
  study_names      <- character(n_study_layers)
  cluster_a_layers <- vector("list", 2 * n_study_layers)
  cluster_b_layers <- vector("list", 2 * n_study_layers)
  cluster_names    <- character(2 * n_study_layers)

  layer_index <- 0
  for (plot_date in plot_dates) {
    for (model_file in model_files) {
      layer_index <- layer_index + 1

      sm_global    <- terra::rast(file.path(sm_dir, "global", model_file, paste0("Upscaled_SM_", model_file, "_daily_100m_", plot_date, ".tif")))
      sm_cluster_a <- terra::rast(file.path(sm_dir, "clusterA", model_file, paste0("Upscaled_SM_", model_file, "_daily_100m_cluster_A_", plot_date, ".tif")))
      sm_cluster_b <- terra::rast(file.path(sm_dir, "clusterB", model_file, paste0("Upscaled_SM_", model_file, "_daily_100m_cluster_B_", plot_date, ".tif")))

      sm_cluster_a <- terra::crop(sm_cluster_a, cluster_a_extent, snap = "near")
      sm_cluster_b <- terra::crop(sm_cluster_b, cluster_b_extent, snap = "near")

      study_layers[[layer_index]] <- fig11_code_layer(sm_global)
      study_names[layer_index]    <- paste0(model_file, "_cv_", plot_date)

      # Two layers per model and date in each cluster file: CV, then CC.
      cv_index <- 2 * layer_index - 1
      cc_index <- 2 * layer_index

      cluster_a_layers[[cv_index]] <- fig11_code_layer(terra::crop(sm_global, sm_cluster_a, snap = "near"))
      cluster_a_layers[[cc_index]] <- fig11_code_layer(sm_cluster_a)
      cluster_b_layers[[cv_index]] <- fig11_code_layer(terra::crop(sm_global, sm_cluster_b, snap = "near"))
      cluster_b_layers[[cc_index]] <- fig11_code_layer(sm_cluster_b)
      cluster_names[cv_index]      <- paste0(model_file, "_cv_", plot_date)
      cluster_names[cc_index]      <- paste0(model_file, "_cc_", plot_date)
    }
  }

  study_stack            <- terra::rast(study_layers)
  cluster_a_stack        <- terra::rast(cluster_a_layers)
  cluster_b_stack        <- terra::rast(cluster_b_layers)
  names(study_stack)     <- study_names
  names(cluster_a_stack) <- cluster_names
  names(cluster_b_stack) <- cluster_names

  scale_info <- fig11_sm_scale()
  sm_step    <- scale_info$zmax / (scale_info$n_colours * scale_info$n_steps)
  fig11_write_codes(study_stack, file.path(out_dir, "fig11_sm_study_area.tif"), step = sm_step, datatype = "INT2U", na_flag = 65535)
  fig11_write_codes(cluster_a_stack, file.path(out_dir, "fig11_sm_cluster_a.tif"), step = sm_step, datatype = "INT2U", na_flag = 65535)
  fig11_write_codes(cluster_b_stack, file.path(out_dir, "fig11_sm_cluster_b.tif"), step = sm_step, datatype = "INT2U", na_flag = 65535)

  # AOA of the CV models aggregated to 1 km (maximum, so a 1 km cell is
  # inside the AOA when any 100 m cell is), as in the original code; the
  # figure script outlines these cells.
  aoa_layers <- vector("list", length(model_files))
  for (model_index in seq_along(model_files)) {
    aoa_raster                <- terra::rast(file.path(aoa_dir, paste0("aoa_major_", model_files[model_index], "_spatial_cv.tif")))
    aoa_layers[[model_index]] <- terra::aggregate(aoa_raster, fact = 10, fun = "max", na.rm = TRUE)
  }
  aoa_stack        <- terra::rast(aoa_layers)
  names(aoa_stack) <- paste0(model_files, "_cv")
  terra::writeRaster(
    aoa_stack,
    filename  = file.path(out_dir, "fig11_aoa_1km.tif"),
    datatype  = "INT1U",
    NAflag    = 255,
    gdal      = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=9", "INTERLEAVE=BAND", "PHOTOMETRIC=MINISBLACK"),
    overwrite = TRUE
  )

  invisible(list(study_area = study_names, clusters = cluster_names, aoa = names(aoa_stack)))
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 12
# ----------------------------------------------------------------------------

# Function: extract_fig12
# Objective: Write the interpolated HDAS soil moisture and the RF and XGB predictions (CV and CC models) of the four HDAS dates of Fig. 12 on the 100 m HDAS grid.
# Reads: HDAS_Yanco/hdas_spatial_stack.nc
#        7_evaluations/hdas_metrics.csv (rows 2, 3, 10 and 11 give the four dates)
#        4_upscaled_sm/study_area/global/{rf,xgb}/Upscaled_SM_{rf,xgb}_daily_100m_{20191002,20191004,20210308,20210310}.tif
#        4_upscaled_sm/study_area/clusterA/{rf,xgb}/Upscaled_SM_{rf,xgb}_daily_100m_cluster_A_{20191002,20191004,20210308,20210310}.tif
# Writes: fig12_hdas_and_predicted_sm.tif (20 Float32 layers, 40 x 30 cells of 0.001 degree)

# Read one upscaled soil moisture map and crop it to the HDAS grid, so that
# every layer of the output shares the 40 x 30 cells of the HDAS footprint.
fig12_read_prediction <- function(data_root, region, model, date_value, hdas_grid) {
  date_tag    <- format(date_value, "%Y%m%d")
  file_suffix <- ifelse(region == "clusterA", "_cluster_A_", "_")
  file_name   <- paste0("Upscaled_SM_", model, "_daily_100m", file_suffix, date_tag, ".tif")
  file_path   <- file.path(data_root, "4_upscaled_sm", "study_area", region, model, file_name)

  if (!file.exists(file_path)) {
    stop("Missing upscaled soil moisture map: ", file_path)
  }

  prediction <- terra::crop(terra::rast(file_path), terra::ext(hdas_grid))

  # The prediction grids and the HDAS grid share the 0.001 degree lattice, so
  # the crop must return exactly the HDAS cells; stop if it does not.
  if (!all(dim(prediction)[1:2] == dim(hdas_grid)[1:2])) {
    stop("Cropped prediction does not match the HDAS grid: ", file_path)
  }

  terra::ext(prediction) <- terra::ext(hdas_grid)
  terra::crs(prediction) <- terra::crs(hdas_grid)
  prediction
}

extract_fig12 <- function(data_root, out_dir) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  # The four dates of Fig. 12 are rows 2, 3, 10 and 11 of the HDAS metrics
  # table, as in the original plotting code (2 and 4 October 2019 in the
  # cross-validation period, 8 and 10 March 2021 in the test period).
  metrics_df <- utils::read.csv(file.path(data_root, "7_evaluations", "hdas_metrics.csv"))
  hdas_rows  <- c(2, 3, 10, 11)
  hdas_dates <- as.Date(metrics_df$date[hdas_rows])

  hdas_stack             <- terra::rast(file.path(data_root, "HDAS_Yanco", "hdas_spatial_stack.nc"))
  terra::crs(hdas_stack) <- "EPSG:4326"

  # The HDAS layers are in the same order as the metrics table; check the
  # dates so that a reordered stack cannot pair a map with the wrong date.
  stack_dates <- as.Date(terra::time(hdas_stack))[hdas_rows]
  if (!identical(stack_dates, hdas_dates)) {
    stop("HDAS layer dates do not match rows 2, 3, 10 and 11 of hdas_metrics.csv")
  }

  layer_sources <- c("hdas", "rf_cv", "rf_cc", "xgb_cv", "xgb_cc")
  layer_list    <- vector("list", length(hdas_rows) * length(layer_sources))
  layer_names   <- character(length(layer_list))
  layer_index   <- 0L

  for (date_index in seq_along(hdas_rows)) {
    date_value              <- hdas_dates[date_index]
    hdas_layer              <- hdas_stack[[hdas_rows[date_index]]]
    terra::time(hdas_layer) <- NULL

    # CV maps come from the models trained with the fourfold spatial CV over
    # the whole network (global folder); CC maps from the cross-cluster
    # models, which were predicted over cluster A only.
    date_layers <- list(
      hdas   = hdas_layer,
      rf_cv  = fig12_read_prediction(data_root, "global", "rf", date_value, hdas_layer),
      rf_cc  = fig12_read_prediction(data_root, "clusterA", "rf", date_value, hdas_layer),
      xgb_cv = fig12_read_prediction(data_root, "global", "xgb", date_value, hdas_layer),
      xgb_cc = fig12_read_prediction(data_root, "clusterA", "xgb", date_value, hdas_layer)
    )

    for (source_name in layer_sources) {
      layer_index               <- layer_index + 1L
      layer_list[[layer_index]] <- date_layers[[source_name]]
      layer_names[layer_index]  <- paste0(source_name, "_", format(date_value, "%Y%m%d"))
    }
  }

  output_stack               <- terra::rast(layer_list)
  names(output_stack)        <- layer_names
  terra::units(output_stack) <- "m3/m3"

  output_path <- file.path(out_dir, "fig12_hdas_and_predicted_sm.tif")
  terra::writeRaster(
    output_stack,
    output_path,
    overwrite = TRUE,
    datatype  = "FLT4S",
    gdal      = c("COMPRESS=DEFLATE", "PREDICTOR=3", "ZLEVEL=9")
  )

  invisible(output_path)
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 13 and Fig. 14
# ----------------------------------------------------------------------------

# Function: extract_fig13_fig14
# Objective: Predict daily soil moisture at the CosmOz and OzFlux sites with the four caret models (RF and XGB, CV and CC) once, convert the predictions and the in situ records to wetness, and write the table shared by Figs. 13 and 14.
# Reads: 2_extracted_timeseries/CosmOz_Yanco_extracted_data.csv
#        2_extracted_timeseries/OzFlux_Yanco_extracted_data.csv
#        3_model_fitting/caret/rf_model_caret_4fold_spatial_cv.rds
#        3_model_fitting/caret/rf_model_caret_cross_cluster.rds
#        3_model_fitting/caret/xgb_model_caret_4fold_spatial_cv.rds
#        3_model_fitting/caret/xgb_model_caret_cross_cluster.rds
# Writes: fig13_fig14_cosmoz_ozflux_wetness.csv (one row per site and day, 2016-01-01 to 2021-12-31)

# Rebuild an XGBoost booster from the raw bytes kept in a caret model. The
# archived boosters were saved with an older XGBoost and fail in XGBoost 3.x
# with "'xgb.Booster' object is corrupted"; unserialising the raw buffer into
# a fresh booster restores them (checked against the archived XGB maps).
fig13_fig14_restore_xgb <- function(caret_model) {
  xgb_namespace <- getNamespace("xgboost")
  booster       <- .Call(get("XGBoosterCreate_R", envir = xgb_namespace), list())

  .Call(
    get("XGBoosterUnserializeFromBuffer_R", envir = xgb_namespace),
    xgboost:::xgb.get.handle(booster),
    caret_model$finalModel$raw
  )

  booster
}

# Rescale a vector to [0, 1] with its own minimum and maximum (the wetness
# used by the original plotting code).
fig13_fig14_min_max <- function(x) {
  (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}

# Predict soil moisture (m3/m3) for the predictor rows with one caret model.
fig13_fig14_predict <- function(caret_model, predictors) {
  predictor_matrix <- predictors[, caret_model$finalModel$xNames]

  if (caret_model$method == "xgbTree") {
    booster <- fig13_fig14_restore_xgb(caret_model)
    return(as.numeric(stats::predict(booster, as.matrix(predictor_matrix))))
  }

  as.numeric(stats::predict(caret_model, newdata = predictor_matrix))
}

extract_fig13_fig14 <- function(data_root, out_dir) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  # caret dispatches the RF predictions to randomForest, and the XGB boosters
  # need xgboost; load the three namespaces explicitly because the merged
  # extraction script attaches no packages.
  for (package_name in c("caret", "randomForest", "xgboost")) {
    if (!requireNamespace(package_name, quietly = TRUE)) {
      stop("Package ", package_name, " is required to predict the Fig. 13 and Fig. 14 time series")
    }
  }

  model_dir   <- file.path(data_root, "3_model_fitting", "caret")
  model_files <- c(
    rf_cv  = "rf_model_caret_4fold_spatial_cv.rds",
    rf_cc  = "rf_model_caret_cross_cluster.rds",
    xgb_cv = "xgb_model_caret_4fold_spatial_cv.rds",
    xgb_cc = "xgb_model_caret_cross_cluster.rds"
  )
  model_list <- lapply(model_files, function(file_name) readRDS(file.path(model_dir, file_name)))

  network_names <- c("CosmOz", "OzFlux")
  network_list  <- vector("list", length(network_names))

  for (network_index in seq_along(network_names)) {
    network_name <- network_names[network_index]
    csv_path     <- file.path(data_root, "2_extracted_timeseries", paste0(network_name, "_Yanco_extracted_data.csv"))
    sm_df        <- utils::read.csv(csv_path)

    # The CosmOz record is used as archived, as in the original plotting code
    # (its values already lie on a 0-1 wetness-like scale, with a few values
    # outside it); the OzFlux record is volumetric and is rescaled to wetness
    # with the minimum and maximum of its whole 2016-2021 record.
    if (network_name == "OzFlux") {
      sm_df$insitu_sm <- fig13_fig14_min_max(sm_df$insitu_sm)
    }

    # The original plotting code replaced the gappy LST columns by the
    # interpolated LST before selecting complete rows; the 100 m interpolated
    # LST is the LST layer used for the upscaled maps.
    sm_df$lst_1km  <- sm_df$lst_interp_1km
    sm_df$lst_100m <- sm_df$lst_interp_100m

    # Predictions are made only for rows that are complete in every column
    # (including the in situ value), and each prediction series is rescaled
    # to wetness over these rows, as in the original plotting code.
    complete_rows <- stats::complete.cases(sm_df)
    predictors    <- sm_df[complete_rows, ]

    network_df <- data.frame(
      date           = sm_df$time,
      network        = network_name,
      rain_mm        = sm_df$rain,
      insitu_wetness = sm_df$insitu_sm
    )

    for (model_name in names(model_list)) {
      predicted_sm  <- rep(NA_real_, nrow(sm_df))
      predicted_wet <- rep(NA_real_, nrow(sm_df))
      model_sm      <- fig13_fig14_predict(model_list[[model_name]], predictors)

      predicted_sm[complete_rows]  <- model_sm
      predicted_wet[complete_rows] <- fig13_fig14_min_max(model_sm)

      network_df[[paste0(model_name, "_sm")]]      <- round(predicted_sm, 5)
      network_df[[paste0(model_name, "_wetness")]] <- round(predicted_wet, 5)
    }

    # In situ wetness outside [0, 1] is removed after the prediction step, as
    # in the original plotting code; it affects the plotted line and metrics.
    out_of_range <- !is.na(network_df$insitu_wetness) &
      (network_df$insitu_wetness < 0 | network_df$insitu_wetness > 1)
    network_df$insitu_wetness[out_of_range] <- NA
    network_df$insitu_wetness               <- round(network_df$insitu_wetness, 5)

    network_list[[network_index]] <- network_df
  }

  output_df   <- do.call(rbind, network_list)
  output_path <- file.path(out_dir, "fig13_fig14_cosmoz_ozflux_wetness.csv")
  utils::write.csv(output_df, output_path, row.names = FALSE, quote = FALSE, na = "")

  invisible(output_path)
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 15
# ----------------------------------------------------------------------------

# Function: extract_fig15
# Objective: Write the pixel-wise bias, ubRMSE and R of the RF and XGB soil moisture against SMAP L2 (0.1 degree; CV and test periods) for the study area and the two cluster boxes, and the 1 km AOA outlines of the CV models.
# Reads: 7_evaluations/smap_pixelwise/metrics_{rf,xgb}_{cross-validation,test_period}_10km.nc
#        6_aoa_metrics/study_area/aoa_major_{rf,xgb}_spatial_cv.tif
# Writes: fig15_smap_metrics_study_area_10km.tif (12 Float32 layers, 10 x 10 cells of 0.1 degree)
#         fig15_smap_metrics_cluster_a_1km.tif (12 Float32 layers, 10 x 10 cells of 0.01 degree)
#         fig15_smap_metrics_cluster_b_1km.tif (12 Float32 layers, 10 x 10 cells of 0.01 degree)
#         fig15_aoa_outline_cv_1km.geojson (one multipolygon per model)

# Read the three metric layers (bias, ubRMSE, R) of one model and period and
# name them model_period_metric, for example rf_cv_period_bias.
fig15_read_metrics <- function(data_root, model, period_file, period_tag) {
  file_path <- file.path(
    data_root, "7_evaluations", "smap_pixelwise",
    paste0("metrics_", model, "_", period_file, "_10km.nc")
  )

  metrics             <- terra::rast(file_path)
  terra::crs(metrics) <- "EPSG:4326"
  names(metrics)      <- paste(model, period_tag, c("bias", "ubrmse", "r"), sep = "_")
  metrics
}

# Outline the 1 km AOA of one model as in the original plotting code: cells
# outside the AOA become NA, the 100 m AOA is aggregated to 1 km with the
# maximum (a 1 km cell is in the AOA when any of its 100 m cells is), and the
# AOA cells are dissolved into one multipolygon.
fig15_aoa_outline <- function(aoa_path, model) {
  aoa_100m                <- terra::rast(aoa_path)
  aoa_100m[aoa_100m == 0] <- NA
  aoa_1km                 <- terra::aggregate(aoa_100m, fact = 10, fun = "max", na.rm = TRUE)
  aoa_outline             <- terra::as.polygons(aoa_1km, aggregate = TRUE, na.rm = TRUE)
  aoa_outline$model       <- model
  terra::crs(aoa_outline) <- "EPSG:4326"
  aoa_outline[, "model"]
}

extract_fig15 <- function(data_root, out_dir) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  gdal_options <- c("COMPRESS=DEFLATE", "PREDICTOR=3", "ZLEVEL=9")

  # Metric stack of the study area: RF then XGB, CV period then test period,
  # bias, ubRMSE and R; the 0.1 degree grid is written unchanged.
  metric_list <- list(
    fig15_read_metrics(data_root, "rf", "cross-validation", "cv_period"),
    fig15_read_metrics(data_root, "rf", "test_period", "test_period"),
    fig15_read_metrics(data_root, "xgb", "cross-validation", "cv_period"),
    fig15_read_metrics(data_root, "xgb", "test_period", "test_period")
  )
  metrics_10km <- terra::rast(metric_list)

  terra::writeRaster(
    metrics_10km,
    file.path(out_dir, "fig15_smap_metrics_study_area_10km.tif"),
    overwrite = TRUE,
    datatype  = "FLT4S",
    gdal      = gdal_options
  )

  # The original plotting code resampled the 0.1 degree metrics to 0.01 degree
  # with the nearest neighbour before cropping the cluster boxes, so that the
  # box edges (which cut through 0.1 degree cells) and the cluster medians are
  # resolved at 0.01 degree. The grids are aligned, so disaggregation by 10 is
  # the same nearest-neighbour copy.
  metrics_1km   <- terra::disagg(metrics_10km, fact = 10)
  cluster_boxes <- list(
    cluster_a = terra::ext(146.06, 146.16, -34.77, -34.67),
    cluster_b = terra::ext(146.25, 146.35, -35.02, -34.92)
  )

  for (cluster_name in names(cluster_boxes)) {
    cluster_metrics <- terra::crop(metrics_1km, cluster_boxes[[cluster_name]], snap = "near")

    if (!all(dim(cluster_metrics)[1:2] == c(10, 10))) {
      stop("The ", cluster_name, " crop does not have 10 x 10 cells of 0.01 degree")
    }

    terra::writeRaster(
      cluster_metrics,
      file.path(out_dir, paste0("fig15_smap_metrics_", cluster_name, "_1km.tif")),
      overwrite = TRUE,
      datatype  = "FLT4S",
      gdal      = gdal_options
    )
  }

  # AOA outlines of the two CV models, drawn as hatched polygons on the
  # study-area panels.
  aoa_dir     <- file.path(data_root, "6_aoa_metrics", "study_area")
  aoa_outline <- rbind(
    fig15_aoa_outline(file.path(aoa_dir, "aoa_major_rf_spatial_cv.tif"), "rf"),
    fig15_aoa_outline(file.path(aoa_dir, "aoa_major_xgb_spatial_cv.tif"), "xgb")
  )

  terra::writeVector(
    aoa_outline,
    file.path(out_dir, "fig15_aoa_outline_cv_1km.geojson"),
    filetype  = "GeoJSON",
    overwrite = TRUE,
    options   = "COORDINATE_PRECISION=4"
  )

  invisible(out_dir)
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 16
# ----------------------------------------------------------------------------

# Function: extract_fig16
# Objective: Write the median DI maps, the AOA maps, the DI thresholds and the AOA area percentages of the extended area (144.50-147.50 E, 33.00-36.00 S, 2019) shown in Fig. 16.
# Reads: 6_aoa_metrics/expanded/di_median_{rf,xgb}_{spatial_cv,cross_cluster}.tif
#        6_aoa_metrics/expanded/aoa_major_{rf,xgb}_{spatial_cv,cross_cluster}.tif
#        3_model_fitting/caret/{rf,xgb}_tdi_caret_{4fold_spatial_cv,cross_cluster}.rds
# Writes: fig16_di_median_extended_area.tif (four layers: rf_cv, rf_cc, xgb_cv, xgb_cc)
#         fig16_aoa_extended_area.tif (the same four layers)
#         fig16_di_thresholds_and_aoa_area.csv

# Colour scale of the DI maps: 64 colours over DI 0-5, with three integer
# steps per colour, so that every stored cell keeps its plotted colour.
fig16_di_scale <- function() {
  list(n_colours = 64, n_steps = 3, zmax = 5)
}

# Colour class (0-63) that graphics::image() gives a value when zlim and col
# are set and breaks are not; values outside zlim get NA (not drawn).
fig16_image_class <- function(values, zmax, n_colours) {
  colour_class <- floor((n_colours - 1e-05) * values / zmax + 1e-07)
  colour_class[colour_class < 0 | colour_class >= n_colours] <- NA
  colour_class
}

# Encode median DI as integer codes 1-192. DI is clipped to 0-5, as the
# original plotting code did; each cell is assigned to its image() colour
# class and to one of three equal steps within that class. Decoding with
# DI = (code - 0.5) * 5 / 192 returns a value inside the same colour class.
fig16_encode_di <- function(di_values) {
  scale_info   <- fig16_di_scale()
  di_values    <- pmin(pmax(di_values, 0), scale_info$zmax)
  colour_class <- fig16_image_class(di_values, scale_info$zmax, scale_info$n_colours)

  # The clipped maximum (DI = 5) belongs to the top colour class.
  colour_class[!is.na(di_values) & is.na(colour_class)] <- scale_info$n_colours - 1

  step_in_class <- floor((di_values / scale_info$zmax * scale_info$n_colours - colour_class) * scale_info$n_steps)
  step_in_class <- pmin(pmax(step_in_class, 0), scale_info$n_steps - 1)

  colour_class * scale_info$n_steps + step_in_class + 1
}

# Write integer codes as a compressed GeoTIFF whose scale and offset decode
# them as value = (code - 0.5) * step. terra divides by the scale and
# truncates when it writes integers, so the values passed are
# (code - 0.25) * step, which store exactly the code. The raw codes are read
# back and compared with the intended codes. PHOTOMETRIC=MINISBLACK keeps
# GDAL from tagging three- or four-band byte files as RGB(A) images.
fig16_write_codes <- function(code_stack, file_path, step, datatype, na_flag) {
  terra::writeRaster(
    (code_stack - 0.25) * step,
    filename  = file_path,
    datatype  = datatype,
    NAflag    = na_flag,
    scale     = step,
    offset    = -0.5 * step,
    gdal      = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=9", "INTERLEAVE=BAND", "PHOTOMETRIC=MINISBLACK"),
    overwrite = TRUE
  )

  raw_stack <- terra::rast(file_path)
  terra::scoff(raw_stack) <- NULL
  raw_codes      <- terra::values(raw_stack, mat = FALSE)
  intended_codes <- terra::values(code_stack, mat = FALSE)
  if (!identical(is.na(raw_codes), is.na(intended_codes)) || any(raw_codes != intended_codes, na.rm = TRUE)) {
    stop("Stored codes differ from the intended codes in ", file_path)
  }

  invisible(file_path)
}

extract_fig16 <- function(data_root, out_dir) {
  aoa_dir   <- file.path(data_root, "6_aoa_metrics", "expanded")
  caret_dir <- file.path(data_root, "3_model_fitting", "caret")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  # Model and validation design in the panel order of Fig. 16.
  design <- data.frame(
    layer            = c("rf_cv", "rf_cc", "xgb_cv", "xgb_cc"),
    model            = c("RF", "RF", "XGB", "XGB"),
    validation       = c("CV", "CC", "CV", "CC"),
    model_file       = c("rf", "rf", "xgb", "xgb"),
    caret_suffix     = c("4fold_spatial_cv", "cross_cluster", "4fold_spatial_cv", "cross_cluster"),
    aoa_suffix       = c("spatial_cv", "cross_cluster", "spatial_cv", "cross_cluster"),
    stringsAsFactors = FALSE
  )

  scale_info   <- fig16_di_scale()
  di_step      <- scale_info$zmax / (scale_info$n_colours * scale_info$n_steps)
  n_layers     <- nrow(design)
  di_layers    <- vector("list", n_layers)
  aoa_layers   <- vector("list", n_layers)
  summary_rows <- vector("list", n_layers)

  for (layer_index in seq_len(n_layers)) {
    model_file <- design$model_file[layer_index]
    aoa_suffix <- design$aoa_suffix[layer_index]

    di_raster      <- terra::rast(file.path(aoa_dir, paste0("di_median_", model_file, "_", aoa_suffix, ".tif")))
    aoa_raster     <- terra::rast(file.path(aoa_dir, paste0("aoa_major_", model_file, "_", aoa_suffix, ".tif")))
    threshold_info <- readRDS(file.path(caret_dir, paste0(model_file, "_tdi_caret_", design$caret_suffix[layer_index], ".rds")))

    # AOA area as in the original code: cells inside the AOA as a percentage
    # of all cells of the region, no-data cells included in the denominator.
    aoa_values <- terra::values(aoa_raster, mat = FALSE)
    aoa_cells  <- sum(aoa_values == 1, na.rm = TRUE)

    summary_rows[[layer_index]] <- data.frame(
      layer            = design$layer[layer_index],
      model            = design$model[layer_index],
      validation       = design$validation[layer_index],
      di_threshold     = threshold_info$threshold,
      aoa_cells        = aoa_cells,
      no_data_cells    = sum(is.na(aoa_values)),
      total_cells      = length(aoa_values),
      aoa_area_percent = aoa_cells / length(aoa_values) * 100,
      stringsAsFactors = FALSE
    )

    # Encode DI and check that every decoded value keeps its colour class.
    di_values      <- terra::values(di_raster, mat = FALSE)
    di_codes       <- fig16_encode_di(di_values)
    original_class <- fig16_image_class(pmin(pmax(di_values, 0), scale_info$zmax), scale_info$zmax, scale_info$n_colours)
    decoded_class  <- fig16_image_class((di_codes - 0.5) * di_step, scale_info$zmax, scale_info$n_colours)
    original_class[!is.na(di_values) & is.na(original_class)] <- scale_info$n_colours - 1
    if (!identical(original_class, decoded_class)) {
      stop("Encoded DI changes the colour class of some cells: ", design$layer[layer_index])
    }

    di_layer                  <- terra::rast(di_raster)
    terra::values(di_layer)   <- di_codes
    di_layers[[layer_index]]  <- di_layer
    aoa_layers[[layer_index]] <- aoa_raster
  }

  di_stack         <- terra::rast(di_layers)
  aoa_stack        <- terra::rast(aoa_layers)
  names(di_stack)  <- design$layer
  names(aoa_stack) <- design$layer

  fig16_write_codes(
    di_stack,
    file.path(out_dir, "fig16_di_median_extended_area.tif"),
    step     = di_step,
    datatype = "INT1U",
    na_flag  = 255
  )
  # AOA layers (1 inside, 0 outside) with the archive values, as bytes.
  terra::writeRaster(
    aoa_stack,
    filename  = file.path(out_dir, "fig16_aoa_extended_area.tif"),
    datatype  = "INT1U",
    NAflag    = 255,
    gdal      = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=9", "INTERLEAVE=BAND", "PHOTOMETRIC=MINISBLACK"),
    overwrite = TRUE
  )

  summary_table <- do.call(rbind, summary_rows)
  rownames(summary_table) <- NULL
  utils::write.csv(summary_table, file.path(out_dir, "fig16_di_thresholds_and_aoa_area.csv"), row.names = FALSE)

  invisible(summary_table)
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 17
# ----------------------------------------------------------------------------

# Function: extract_fig17
# Objective: Write the pixel-wise bias, ubRMSE and R of the RF and XGB soil moisture against SMAP L2 (0.1 degree, 2019) over the extended area and the 1 km AOA outlines of the CV models there.
# Reads: 7_evaluations/expanded/smap_pixelwise/{rf,xgb}_metrics_2019_10km.nc
#        6_aoa_metrics/expanded/aoa_major_{rf,xgb}_spatial_cv.tif
# Writes: fig17_smap_metrics_extended_area_10km.tif (6 Float32 layers, 30 x 30 cells of 0.1 degree)
#         fig17_aoa_outline_cv_extended_area_1km.geojson (one multipolygon per model)

# Outline the 1 km AOA of one model as in the original plotting code: cells
# outside the AOA become NA, the 100 m AOA is aggregated to 1 km with the
# maximum (a 1 km cell is in the AOA when any of its 100 m cells is), and the
# AOA cells are dissolved into one multipolygon.
fig17_aoa_outline <- function(aoa_path, model) {
  aoa_100m                <- terra::rast(aoa_path)
  aoa_100m[aoa_100m == 0] <- NA
  aoa_1km                 <- terra::aggregate(aoa_100m, fact = 10, fun = "max", na.rm = TRUE)
  aoa_outline             <- terra::as.polygons(aoa_1km, aggregate = TRUE, na.rm = TRUE)
  aoa_outline$model       <- model
  terra::crs(aoa_outline) <- "EPSG:4326"
  aoa_outline[, "model"]
}

extract_fig17 <- function(data_root, out_dir) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  model_names <- c("rf", "xgb")
  metric_list <- vector("list", length(model_names))

  # Metric layers of the extended area in the order RF then XGB, each with
  # bias, ubRMSE and R; the 0.1 degree grid is written unchanged.
  for (model_index in seq_along(model_names)) {
    model_name <- model_names[model_index]
    file_path  <- file.path(
      data_root, "7_evaluations", "expanded", "smap_pixelwise",
      paste0(model_name, "_metrics_2019_10km.nc")
    )

    metrics                    <- terra::rast(file_path)
    terra::crs(metrics)        <- "EPSG:4326"
    names(metrics)             <- paste(model_name, c("bias", "ubrmse", "r"), sep = "_")
    metric_list[[model_index]] <- metrics
  }

  terra::writeRaster(
    terra::rast(metric_list),
    file.path(out_dir, "fig17_smap_metrics_extended_area_10km.tif"),
    overwrite = TRUE,
    datatype  = "FLT4S",
    gdal      = c("COMPRESS=DEFLATE", "PREDICTOR=3", "ZLEVEL=9")
  )

  # AOA outlines of the two CV models over the extended area, drawn as
  # hatched polygons on every panel.
  aoa_dir     <- file.path(data_root, "6_aoa_metrics", "expanded")
  aoa_outline <- rbind(
    fig17_aoa_outline(file.path(aoa_dir, "aoa_major_rf_spatial_cv.tif"), "rf"),
    fig17_aoa_outline(file.path(aoa_dir, "aoa_major_xgb_spatial_cv.tif"), "xgb")
  )

  terra::writeVector(
    aoa_outline,
    file.path(out_dir, "fig17_aoa_outline_cv_extended_area_1km.geojson"),
    filetype  = "GeoJSON",
    overwrite = TRUE,
    options   = "COORDINATE_PRECISION=4"
  )

  invisible(out_dir)
}

# ----------------------------------------------------------------------------
# Figure source data: Fig. 18
# ----------------------------------------------------------------------------

# Function: extract_fig18
# Objective: Write the distributions of normalised DEM, normalised AWC, clay, sand and the area equipped for irrigation within and outside the AOA of the RF model (CV) in the study area, shown as violins in Fig. 18.
# Reads: 0_static_layers/100m/{dem,awc,clay,sand}_100m.tif
#        6_aoa_metrics/study_area/aoa_major_rf_spatial_cv.tif
#        OZNET_AOA_GMIA_PATH or external/gmia_v5_aei_pct.asc (FAO GMIA v5, area equipped for irrigation, percent of cell area)
# Writes: fig18_static_covariates_binned.csv (cell counts per 0.001 value bin)
#         fig18_static_covariates_summary.csv (cell counts and exact medians)

# Normalise a layer to 0-1 with its minimum and maximum over the study area,
# as the original code did for the DEM and AWC.
fig18_normalise <- function(layer_values) {
  value_range <- range(layer_values, na.rm = TRUE)
  (layer_values - value_range[1]) / (value_range[2] - value_range[1])
}

# Count the cells of each 0.001-wide value bin (bin centres at multiples of
# 0.001); the figure script rebuilds the violins from these counts.
fig18_bin_values <- function(covariate_values, aoa_group, covariate) {
  bin_centres <- round(covariate_values, 3)
  bin_counts  <- table(bin_centres)

  data.frame(
    aoa_group        = aoa_group,
    covariate        = covariate,
    value            = as.numeric(names(bin_counts)),
    n_cells          = as.integer(bin_counts),
    stringsAsFactors = FALSE
  )
}

extract_fig18 <- function(data_root, out_dir) {
  static_dir <- file.path(data_root, "0_static_layers", "100m")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  dem_layer <- terra::rast(file.path(static_dir, "dem_100m.tif"))

  # Covariates on the 100 m grid of the study area; DEM and AWC are
  # normalised to 0-1, clay and sand are used as stored (0-1).
  covariates <- list(
    dem_norm = fig18_normalise(terra::values(dem_layer, mat = FALSE)),
    awc_norm = fig18_normalise(terra::values(terra::rast(file.path(static_dir, "awc_100m.tif")), mat = FALSE)),
    clay     = terra::values(terra::rast(file.path(static_dir, "clay_100m.tif")), mat = FALSE),
    sand     = terra::values(terra::rast(file.path(static_dir, "sand_100m.tif")), mat = FALSE)
  )

  # Irrigation map (about 9 km cells) taken to the 100 m grid by nearest
  # neighbour and converted from percent to a fraction; cells without
  # irrigation are excluded (set to NA), as in the original code.
  irrigation_raster <- terra::rast(Sys.getenv("OZNET_AOA_GMIA_PATH", unset = file.path(data_root, "external", "gmia_v5_aei_pct.asc")))
  terra::crs(irrigation_raster) <- "+proj=longlat +datum=WGS84 +no_defs"
  irrigation_values <- terra::values(terra::resample(irrigation_raster, dem_layer, method = "near"), mat = FALSE) * 0.01
  irrigation_values[irrigation_values == 0] <- NA
  covariates$irrigation_area <- irrigation_values

  # AOA of the RF model (CV) aggregated to 1 km (maximum) and returned to the
  # 100 m grid, as in the original code. The original split used
  # terra::mask(maskvalues = 0) for "within" and maskvalues = 1 for
  # "outside", which keeps the cells of 1 km blocks without AOA data
  # (water bodies) in both groups; the same rule is applied here so that the
  # published sample numbers are reproduced.
  aoa_raster <- terra::rast(file.path(data_root, "6_aoa_metrics", "study_area", "aoa_major_rf_spatial_cv.tif"))
  aoa_1km    <- terra::aggregate(aoa_raster, fact = 10, fun = "max", na.rm = TRUE)
  aoa_values <- terra::values(terra::resample(aoa_1km, dem_layer, method = "near"), mat = FALSE)

  group_cells <- list(
    within  = is.na(aoa_values) | aoa_values != 0,
    outside = is.na(aoa_values) | aoa_values != 1
  )

  n_rows       <- length(group_cells) * length(covariates)
  binned_rows  <- vector("list", n_rows)
  summary_rows <- vector("list", n_rows)
  row_index    <- 0

  for (aoa_group in names(group_cells)) {
    for (covariate in names(covariates)) {
      row_index    <- row_index + 1
      group_values <- covariates[[covariate]][group_cells[[aoa_group]]]
      group_values <- group_values[!is.na(group_values)]

      binned_rows[[row_index]]  <- fig18_bin_values(group_values, aoa_group, covariate)
      summary_rows[[row_index]] <- data.frame(
        aoa_group        = aoa_group,
        covariate        = covariate,
        n_cells          = length(group_values),
        median           = stats::median(group_values),
        minimum          = min(group_values),
        maximum          = max(group_values),
        stringsAsFactors = FALSE
      )
    }
  }

  binned_table  <- do.call(rbind, binned_rows)
  summary_table <- do.call(rbind, summary_rows)
  rownames(binned_table)  <- NULL
  rownames(summary_table) <- NULL

  utils::write.csv(binned_table, file.path(out_dir, "fig18_static_covariates_binned.csv"), row.names = FALSE)
  utils::write.csv(summary_table, file.path(out_dir, "fig18_static_covariates_summary.csv"), row.names = FALSE)

  invisible(summary_table)
}

# ----------------------------------------------------------------------------
# Main
# ----------------------------------------------------------------------------

# Extraction functions in figure order; Figs. 13 and 14 share one table.
EXTRACTIONS <- list(
  fig03       = extract_fig03,
  fig04       = extract_fig04,
  fig05       = extract_fig05,
  fig06       = extract_fig06,
  fig07       = extract_fig07,
  fig08       = extract_fig08,
  fig10       = extract_fig10,
  fig11       = extract_fig11,
  fig12       = extract_fig12,
  fig13_fig14 = extract_fig13_fig14,
  fig15       = extract_fig15,
  fig16       = extract_fig16,
  fig17       = extract_fig17,
  fig18       = extract_fig18
)

# Run the requested extractions (all when none is named) and write their files
# into scripts/figures/source_data/ unless OZNET_AOA_SOURCE_DATA_DIR says otherwise.
main <- function() {
  data_root   <- Sys.getenv("OZNET_AOA_DATA_ROOT", unset = "/datasets/work/d61-af-soilmoisture/work/model_averaging")
  script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
  default_out <- file.path(dirname(normalizePath(script_file)), "..", "figures", "source_data")
  out_dir     <- Sys.getenv("OZNET_AOA_SOURCE_DATA_DIR", unset = default_out)
  requested   <- commandArgs(trailingOnly = TRUE)

  if (length(requested) == 0) {
    requested <- names(EXTRACTIONS)
  }
  unknown <- setdiff(requested, names(EXTRACTIONS))
  if (length(unknown) > 0) {
    stop("Unknown extraction(s): ", paste(unknown, collapse = ", "), ". Choose from: ", paste(names(EXTRACTIONS), collapse = ", "))
  }
  if (!dir.exists(data_root)) {
    stop("Processing store not found: ", data_root, ". Set OZNET_AOA_DATA_ROOT.")
  }

  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  for (extraction_name in requested) {
    message("== ", extraction_name)
    EXTRACTIONS[[extraction_name]](data_root, out_dir)
  }
}

main()

#!/usr/bin/env Rscript
# Script: fig09_predictor_correlation_matrix.R
# Objective: Reproduce Fig. 9 of Yu et al. (2025): Spearman correlation matrix of the 13 predictor variables in the training records of the OzNet stations from 2016 to 2019.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-21
# Last updated: 2026-12-21
# Inputs: ancillary/OzNet_study_sites.csv; ancillary/OzNet_cleaned_data/OzNet_<site>_cleaned_data.csv
# Outputs: scripts/figures/outputs/fig09_predictor_correlation_matrix.png
# Usage: Rscript scripts/figures/fig09_predictor_correlation_matrix.R
# Dependencies: R packages corrplot
# Plotting adapted from the original analysis code: 0_code/3_cor_matrix.R (processing archive).

script_args <- commandArgs(trailingOnly = FALSE)
script_file <- sub("^--file=", "", grep("^--file=", script_args, value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Training period of the soil moisture models, the NDVI outlier rule, and the
# two stations left out of training because of their poor cross-validation
# performance, all as in the original analysis.
STUDY_START    <- as.Date("2016-01-01")
STUDY_END      <- as.Date("2019-12-31")
NDVI_GAP_MAX   <- 0.4
EXCLUDED_SITES <- c("ya7a", "ya7d")

# Text size of the original figure (1200 x 1200 pixels at 72 dpi) and colour of
# the frames and notes added when the figure was assembled for the paper.
TEXT_CEX       <- 2.5
NOTE_CEX       <- 2.68
ANNOTATION_RED <- "#DC1212"

# The 13 predictors in the order of the published matrix: five static soil and
# terrain layers, then the eight dynamic remote sensing and climate layers.
# Labels starting with "$" are parsed by corrplot as plotmath, which gives the
# subscripts of T_avg and S_rad.
predictor_columns <- c(
  "dem", "awc", "clay", "silt", "sand",
  "lst_100m", "albedo_100m", "ndvi_100m", "et_100m",
  "tavg", "vpd", "srad", "rain"
)
predictor_labels <- c(
  "DEM", "AWC", "Clay", "Silt", "Sand",
  "LST", "Albedo", "NDVI", "ET",
  "$T[avg]", "VPD", "$S[rad]", "Rain"
)
n_static <- 5

# Read the cleaned station tables bundled in ancillary/ and keep the records of
# the training period.
read_station_tables <- function(site_names) {
  site_tables <- vector("list", length(site_names))

  for (site_index in seq_along(site_names)) {
    site_file <- ancillary_path(
      "OzNet_cleaned_data",
      paste0("OzNet_", site_names[site_index], "_cleaned_data.csv")
    )
    site_df    <- read.csv(site_file)
    site_dates <- as.Date(site_df$time)

    site_tables[[site_index]] <- site_df[site_dates >= STUDY_START & site_dates <= STUDY_END, ]
  }

  do.call(rbind, site_tables)
}

oznet_sites <- read_oznet_sites()
oznet_sites <- oznet_sites[!(oznet_sites$sitename %in% EXCLUDED_SITES), ]
station_df  <- read_station_tables(oznet_sites$sitename)

# Remove records whose 100 m and 500 m NDVI differ by more than 0.4; records
# with a missing difference stay here and leave with the other incomplete
# records below, as in the original analysis.
ndvi_gap   <- abs(station_df$ndvi_100m - station_df$ndvi_500m)
station_df <- station_df[is.na(ndvi_gap) | ndvi_gap <= NDVI_GAP_MAX, ]
station_df <- station_df[stats::complete.cases(station_df), ]

predictor_df <- station_df[, predictor_columns]
cor_matrix   <- stats::cor(predictor_df, method = "spearman")

dimnames(cor_matrix) <- list(predictor_labels, predictor_labels)

message("Spearman correlations from ", nrow(predictor_df), " complete records at ", nrow(oznet_sites), " stations")

# Draw the lower triangle with corrplot (circles sized and coloured by the
# coefficient, colour bar at the bottom), then frame the static block and the
# dynamic block in red and name the variation each block carries.
draw_figure <- function() {
  corrplot::corrplot(
    cor_matrix,
    type   = "lower",
    tl.col = "black",
    tl.cex = TEXT_CEX,
    cl.cex = TEXT_CEX
  )

  # corrplot draws the cell of row i and column j centred at x = j and
  # y = n - i + 1, so the blocks have edges on half-integer coordinates.
  n_var     <- nrow(cor_matrix)
  split_at  <- n_static + 0.5
  clay_y    <- n_var - match("Clay", predictor_labels) + 1
  et_tavg_y <- n_var - match("ET", predictor_labels) + 0.5

  rect(
    xleft   = c(0.5, split_at),
    ybottom = c(n_var - n_static + 0.5, 0.5),
    xright  = c(split_at, n_var + 0.5),
    ytop    = c(n_var + 0.5, n_var - n_static + 0.5),
    border  = ANNOTATION_RED,
    lwd     = 3.5,
    xpd     = TRUE
  )

  # Note on the static block, pointing right at the level of the Clay row, and
  # note on the dynamic block, pointing left into the empty lower-left cells
  # from the boundary between the ET and T_avg rows.
  arrows(
    x0     = c(split_at, split_at),
    y0     = c(clay_y, et_tavg_y),
    x1     = c(split_at + 1, split_at - 1),
    y1     = c(clay_y, et_tavg_y),
    length = 0.15,
    col    = ANNOTATION_RED,
    lwd    = 3.5,
    xpd    = TRUE
  )
  text(
    x      = c(split_at + 1.2, 1.05),
    y      = c(clay_y, et_tavg_y),
    labels = c("Spatial variations", "Spatiotemporal\nvariations"),
    adj    = c(0, 0.5),
    col    = ANNOTATION_RED,
    cex    = NOTE_CEX,
    xpd    = TRUE
  )
}

save_png(
  "fig09_predictor_correlation_matrix.png",
  width  = 1060,
  height = 1200,
  draw   = draw_figure
)

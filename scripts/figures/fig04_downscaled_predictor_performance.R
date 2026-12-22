#!/usr/bin/env Rscript
# Script: fig04_downscaled_predictor_performance.R
# Objective: Reproduce Fig. 4 of Yu et al. (2025): binned density scatterplots of MODIS against downscaled albedo, NDVI and LST at the OzNet stations from 2016 to 2019, excluding the training dates of the spatiotemporal fusion.
# Author: Yi Yu (with assistance from Codex and Claude)
# Created: 2026-04-06
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig04_fusion_training_dates.csv; ancillary/OzNet_study_sites.csv; ancillary/OzNet_cleaned_data/OzNet_<site>_cleaned_data.csv
# Outputs: scripts/figures/outputs/fig04_downscaled_predictor_performance.png
# Usage: Rscript scripts/figures/fig04_downscaled_predictor_performance.R
# Dependencies: R packages grDevices, graphics and stats (base R), KernSmooth (recommended package used by densCols())
# Plotting adapted from the original analysis code: 0_code/9_figures_compare.R (processing archive).

script_args <- commandArgs(trailingOnly = FALSE)
script_file <- sub("^--file=", "", grep("^--file=", script_args, value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Comparison period (the training period of the soil moisture models) and the
# NDVI outlier rule of the original analysis.
STUDY_START  <- as.Date("2016-01-01")
STUDY_END    <- as.Date("2019-12-31")
NDVI_GAP_MAX <- 0.4

# Size of the published figure in pixels. The published panels are the original
# drawing (72 dpi, text at cex 2.2) enlarged 1.417 times, so drawing at 102 dpi
# gives the published proportions of text, points and panels.
FIGURE_WIDTH  <- 2920
FIGURE_HEIGHT <- 831
FIGURE_RES    <- 102
TEXT_CEX      <- 2.2

# The axis titles and the colour-bar title were added when the figure was
# assembled for the paper, at about 1.2 times the size of the tick labels.
TITLE_CEX <- 2.57

# Colour ramp of the density plots (TemperatureRamp of the original graphics
# setup), recovered from the archived figures: its 10-colour version gives the
# colour-bar swatches of the archived Fig. 4 and its 64-colour version every
# colour of the LST panels of the archived Fig. 5.
temperature_ramp <- grDevices::colorRampPalette(
  c("white", "darkblue", "darkblue", "blue", "cyan", "yellow", "orange", "red", "darkred")
)

# Read the cleaned station tables bundled in ancillary/ and keep the records of
# the comparison period.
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

# Colour each point by the local density of points, binned by densCols(): the
# grey level of a black-to-white ramp gives a density rank from 1 to 256, which
# indexes the 256 colours of the temperature ramp.
density_colours <- function(x_values, y_values) {
  grey_colours <- grDevices::densCols(
    x_values,
    y_values,
    colramp = grDevices::colorRampPalette(c("black", "white"))
  )
  density_rank <- grDevices::col2rgb(grey_colours)[1, ] + 1L

  list(rank = density_rank, colour = temperature_ramp(256)[density_rank])
}

# Label the ten colour swatches with evenly spaced values of the binned kernel
# density of the min-max normalised data (128 bins), as in the published colour
# bars. grDevices:::.smoothScatterCalcDensity() is the binning that densCols()
# and smoothScatter() use internally, so the labels match the original code.
normalised_density_labels <- function(x_values, y_values, n_swatches = 10) {
  x_scaled <- (x_values - min(x_values)) / (max(x_values) - min(x_values))
  y_scaled <- (y_values - min(y_values)) / (max(y_values) - min(y_values))

  density_map    <- grDevices:::.smoothScatterCalcDensity(cbind(x_scaled, y_scaled), nbin = 128)
  density_values <- as.numeric(density_map$fhat)
  density_values <- density_values[density_values > 0]

  signif(seq(0, max(density_values), length.out = n_swatches), 2)
}

# Draw one density scatterplot with its 1:1 line, sample size and agreement
# statistics (bias and ubRMSE of downscaled minus MODIS, Pearson R).
draw_density_panel <- function(panel, x_values, y_values) {
  point_density <- density_colours(x_values, y_values)
  draw_order    <- order(point_density$rank)
  axis_limits   <- c(panel$axis_min, panel$axis_max)

  # Plot the densest points last, so that they stay visible on top.
  plot(
    x_values[draw_order],
    y_values[draw_order],
    pch  = 19,
    col  = point_density$colour[draw_order],
    xlim = axis_limits,
    ylim = axis_limits,
    xlab = "",
    ylab = ""
  )
  abline(a = 0, b = 1)

  legend(
    "topleft",
    legend = paste0("(", panel$tag, ") ", panel$name, " (Sample number: ", length(x_values), ")"),
    bty    = "n"
  )

  differences <- y_values - x_values
  legend(
    "bottomright",
    legend = c(
      paste0("Bias = ", round(mean(differences), 2)),
      paste0("ubRMSE = ", round(stats::sd(differences), 2)),
      paste0("R = ", round(stats::cor(y_values, x_values), 2))
    ),
    bty    = "n"
  )

  mtext(panel$x_label, side = 1, line = 2.35, cex = TITLE_CEX)
}

# Draw the ten-swatch colour bar beside a scatterplot: swatches from 1 to 11 on
# the vertical axis, as in the original code, and labels centred at x = 2.5.
draw_density_key <- function(labels) {
  plot(
    NA,
    xlim = c(0, 4),
    ylim = c(0, 11),
    xaxs = "i",
    type = "n",
    ann  = FALSE,
    axes = FALSE
  )
  rect(0, seq_along(labels), 1, seq_along(labels) + 1, col = temperature_ramp(length(labels)))
  text(2.5, seq_along(labels) + 0.5, labels)
}

oznet_sites    <- read_oznet_sites()
training_table <- read.csv(source_data_path("fig04_fusion_training_dates.csv"))
training_dates <- as.Date(training_table$date[training_table$fusion_training])
station_df     <- read_station_tables(oznet_sites$sitename)

# Remove records whose 100 m and 500 m NDVI differ by more than 0.4 (the outlier
# rule of the original analysis); records with a missing difference stay here
# and leave with the other incomplete records below.
ndvi_gap   <- abs(station_df$ndvi_100m - station_df$ndvi_500m)
station_df <- station_df[is.na(ndvi_gap) | ndvi_gap <= NDVI_GAP_MAX, ]

# Exclude the dates of the Landsat-MODIS pairs that trained the albedo fusion
# (used for all three predictors, as in the original analysis), so that the
# comparison tests the fusion on dates it was not fitted to, and keep complete
# records only, which gives the published sample of 14118 records.
station_df <- station_df[!(as.Date(station_df$time) %in% training_dates), ]
station_df <- station_df[stats::complete.cases(station_df), ]

panel_specs <- data.frame(
  tag        = c("a", "b", "c"),
  name       = c("Albedo", "NDVI", "LST"),
  modis      = c("albedo_500m", "ndvi_500m", "lst_1km"),
  downscaled = c("albedo_100m", "ndvi_100m", "lst_100m"),
  axis_min   = c(0, 0, 270),
  axis_max   = c(0.4, 1, 330),
  x_label    = c("MODIS albedo", "MODIS NDVI", "MODIS LST (K)")
)

# Pixel layout of the published figure: widths of the scatterplot and colour-bar
# cells, and the left margins that place the three plot boxes at 143, 1082 and
# 2018 pixels from the left edge.
cell_widths  <- c(863, 140, 798, 140, 793, 186)
scatter_left <- c(143, 79, 77)

draw_figure <- function() {
  layout(matrix(seq_along(cell_widths), nrow = 1), widths = cell_widths)

  for (panel_index in seq_len(nrow(panel_specs))) {
    panel    <- panel_specs[panel_index, ]
    x_values <- station_df[[panel$modis]]
    y_values <- station_df[[panel$downscaled]]

    par(mai = c(152, scatter_left[panel_index], 9, 0) / FIGURE_RES, cex = TEXT_CEX)
    draw_density_panel(panel, x_values, y_values)

    if (panel_index == 1) {
      mtext("Downscaled values (unitless or K)", side = 2, line = 2.15, cex = TITLE_CEX)
    }

    # The last colour bar keeps a right margin for the title of all three bars.
    key_right <- ifelse(panel_index == nrow(panel_specs), 51, 5)
    par(mai = c(61, 11, 9, key_right) / FIGURE_RES, cex = TEXT_CEX)
    draw_density_key(normalised_density_labels(x_values, y_values))
  }

  mtext("Normalised binning density", side = 4, line = 0.05, at = 6, cex = TITLE_CEX)
}

save_png(
  "fig04_downscaled_predictor_performance.png",
  width  = FIGURE_WIDTH,
  height = FIGURE_HEIGHT,
  res    = FIGURE_RES,
  draw   = draw_figure
)

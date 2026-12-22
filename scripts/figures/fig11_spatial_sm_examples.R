#!/usr/bin/env Rscript
# Script: fig11_spatial_sm_examples.R
# Objective: Reproduce Fig. 11 of Yu et al. (2025): soil moisture predicted by RF and XGB on 1 Feb 2017 (austral summer) and 1 Aug 2017 (austral winter) for the study area (CV models, with the AOA outlined) and for clusters A and B (CV and CC models).
# Author: Yi Yu (with assistance from Codex and Claude)
# Created: 2026-04-06
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig11_sm_study_area.tif, fig11_sm_cluster_a.tif, fig11_sm_cluster_b.tif, fig11_aoa_1km.tif
# Outputs: scripts/figures/outputs/fig11_spatial_sm_examples.png
# Usage: Rscript scripts/figures/fig11_spatial_sm_examples.R
# Dependencies: R packages terra
# Plotting adapted from the original analysis code: 0_code/9_figures_additional_rf.R (processing archive).

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Geometry in pixels. The 4 x 5 map grid keeps the 400-pixel panels of the
# original PNG (2000 x 1600 pixels at 72 dpi), so that the original text
# sizes and line widths apply unchanged; the strips hold the column titles,
# row labels, date labels and colour bar that were added for the paper.
PANEL_SIZE   <- 400
LEFT_STRIP   <- 46
RIGHT_STRIP  <- 52
TOP_STRIP    <- 46
BOTTOM_STRIP <- 128

# Text sizes relative to the base size set by layout() (cex = 0.66 for a
# layout with three or more columns): the panel letters of the original
# code and the text added for the paper.
PANEL_TEXT_CEX <- 5
STRIP_TEXT_CEX <- 5.3

# SM colour scale of the original code: the SMcolours ramp of its graphics
# helper (64 colours over 0-0.5 m3/m3), recovered from the colours of the
# original PNG; values above 0.5 m3/m3 are left blank, as image() does.
SM_COLOURS <- grDevices::colorRampPalette(
  c("white", "peru", "orange", "yellow", "forestgreen", "deepskyblue", "navy", "black")
)(64)
SM_ZLIM <- c(0, 0.5)

# Draw one raster layer with graphics::image(), as raster::image() did in
# the original code: at most 500,000 regularly sampled cells, drawn as one
# raster image that fills the panel, with the panel frame and no axes.
draw_layer <- function(layer, ...) {
  sampled   <- terra::spatSample(layer, size = 500000, method = "regular", as.raster = TRUE, warn = FALSE)
  row_order <- rev(seq_len(nrow(sampled)))

  image(
    x         = terra::xFromCol(sampled, seq_len(ncol(sampled))),
    y         = terra::yFromRow(sampled, row_order),
    z         = t(terra::as.matrix(sampled, wide = TRUE)[row_order, , drop = FALSE]),
    useRaster = TRUE,
    xaxt      = "n",
    yaxt      = "n",
    xlab      = NA,
    ylab      = NA,
    ...
  )
}

# SM panel with its letter in the top-left corner, as in the original code.
plot_sm_panel <- function(sm_layer, panel_letter) {
  draw_layer(sm_layer, zlim = SM_ZLIM, col = SM_COLOURS)
  legend("topleft", legend = paste0("(", panel_letter, ")"), cex = PANEL_TEXT_CEX, bty = "n")
}

# Study-area panel: SM map, cluster boxes, panel letter, and the outline of
# the 1 km AOA cells of the CV model (borders between AOA and non-AOA cells,
# around cells without data and along the map edge), as in the original code.
# The layer is read into memory first: terra 1.8 polygonises the first band
# of a multi-layer file when given another layer of that file.
plot_study_area_panel <- function(sm_layer, aoa_layer, panel_letter) {
  draw_layer(sm_layer, zlim = SM_ZLIM, col = SM_COLOURS)
  draw_cluster_boxes(lwd = 3)
  legend("topleft", legend = paste0("(", panel_letter, ")"), cex = PANEL_TEXT_CEX, bty = "n")
  aoa_outline <- terra::as.polygons(terra::toMemory(aoa_layer), na.rm = TRUE)
  terra::plot(aoa_outline, col = NA, border = "black", lwd = 2.5, add = TRUE)
}

# Open a strip plot whose coordinates are pixels from its top-left corner.
open_strip <- function(width, height) {
  par(mar = c(0, 0, 0, 0))
  plot.new()
  plot.window(xlim = c(0, width), ylim = c(height, 0), xaxs = "i", yaxs = "i")
}

# Column titles centred above the five map columns.
draw_column_titles <- function(titles) {
  open_strip(5 * PANEL_SIZE, TOP_STRIP)
  text(PANEL_SIZE * (seq_along(titles) - 0.5), TOP_STRIP / 2, labels = titles, cex = STRIP_TEXT_CEX)
}

# Model labels centred on the four map rows, reading upwards.
draw_row_labels <- function(labels) {
  open_strip(LEFT_STRIP, 4 * PANEL_SIZE)
  text(LEFT_STRIP / 2 - 3, PANEL_SIZE * (seq_along(labels) - 0.5), labels = labels, srt = 90, cex = STRIP_TEXT_CEX)
}

# Date labels on the right, each centred on its two map rows, reading upwards.
draw_date_labels <- function(labels) {
  open_strip(RIGHT_STRIP, 4 * PANEL_SIZE)
  text(RIGHT_STRIP / 2 + 1, 2 * PANEL_SIZE * (seq_along(labels) - 0.5), labels = labels, srt = 90, cex = STRIP_TEXT_CEX)
}

# Colour bar drawn as fields::image.plot() draws its legend: the colours are
# centred on equally spaced values from zlim[1] to zlim[2], so the strip
# extends half a colour beyond both limits; outline, tick marks and labels
# below, and the unit to the right.
draw_colour_bar <- function() {
  open_strip(5 * PANEL_SIZE, BOTTOM_STRIP)

  zero_x     <- 35
  max_x      <- 1626
  n_colours  <- length(SM_COLOURS)
  half_step  <- (max_x - zero_x) / (n_colours - 1) / 2
  centres_x  <- seq(zero_x, max_x, length.out = n_colours)
  bar_top    <- 9
  bar_bottom <- 50

  rect(centres_x - half_step, bar_top, centres_x + half_step, bar_bottom, col = SM_COLOURS, border = NA)
  rect(zero_x - half_step, bar_top, max_x + half_step, bar_bottom, border = "black", lwd = 3)

  tick_values <- seq(SM_ZLIM[1], SM_ZLIM[2], by = 0.1)
  tick_x      <- zero_x + (tick_values - SM_ZLIM[1]) / diff(SM_ZLIM) * (max_x - zero_x)
  segments(tick_x, bar_bottom, tick_x, bar_bottom + 18, lwd = 5, lend = "butt")
  text(tick_x, 102, labels = format(tick_values, nsmall = 1), cex = STRIP_TEXT_CEX)

  text(max_x + half_step + 22, (bar_top + bar_bottom) / 2, labels = expression("(m"^3 * "/m"^3 * ")"), adj = c(0, 0.5), cex = STRIP_TEXT_CEX)
}

sm_study_area <- terra::rast(source_data_path("fig11_sm_study_area.tif"))
sm_cluster_a  <- terra::rast(source_data_path("fig11_sm_cluster_a.tif"))
sm_cluster_b  <- terra::rast(source_data_path("fig11_sm_cluster_b.tif"))
aoa_1km       <- terra::rast(source_data_path("fig11_aoa_1km.tif"))

# Rows of the published figure: RF and XGB on 1 Feb 2017, then on 1 Aug 2017.
panel_rows <- data.frame(
  model            = c("rf", "xgb", "rf", "xgb"),
  plot_date        = c("20170201", "20170201", "20170801", "20170801"),
  stringsAsFactors = FALSE
)

draw_figure <- function() {
  n_columns     <- 5
  map_cells     <- matrix(4 + seq_len(nrow(panel_rows) * n_columns), nrow = nrow(panel_rows), byrow = TRUE)
  layout_matrix <- rbind(
    c(0, rep(1, n_columns), 0),
    cbind(2, map_cells, 3),
    c(0, rep(4, n_columns), 0)
  )
  layout(
    layout_matrix,
    widths  = c(LEFT_STRIP, rep(PANEL_SIZE, n_columns), RIGHT_STRIP),
    heights = c(TOP_STRIP, rep(PANEL_SIZE, nrow(panel_rows)), BOTTOM_STRIP)
  )

  draw_column_titles(c("Study area", "Cluster A (CV)", "Cluster A (CC)", "Cluster B (CV)", "Cluster B (CC)"))
  draw_row_labels(c("RF", "XGB", "RF", "XGB"))
  draw_date_labels(c("01 Feb 2017 (austral summer)", "01 Aug 2017 (austral winter)"))
  draw_colour_bar()

  par(mar = c(0.5, 0.5, 0.5, 0.5))
  for (row_index in seq_len(nrow(panel_rows))) {
    model      <- panel_rows$model[row_index]
    cv_layer   <- paste0(model, "_cv_", panel_rows$plot_date[row_index])
    cc_layer   <- paste0(model, "_cc_", panel_rows$plot_date[row_index])
    row_letter <- letters[(row_index - 1) * n_columns + seq_len(n_columns)]

    plot_study_area_panel(sm_study_area[[cv_layer]], aoa_1km[[paste0(model, "_cv")]], row_letter[1])
    plot_sm_panel(sm_cluster_a[[cv_layer]], row_letter[2])
    plot_sm_panel(sm_cluster_a[[cc_layer]], row_letter[3])
    plot_sm_panel(sm_cluster_b[[cv_layer]], row_letter[4])
    plot_sm_panel(sm_cluster_b[[cc_layer]], row_letter[5])
  }
}

save_png(
  "fig11_spatial_sm_examples.png",
  width  = LEFT_STRIP + 5 * PANEL_SIZE + RIGHT_STRIP,
  height = TOP_STRIP + 4 * PANEL_SIZE + BOTTOM_STRIP,
  draw   = draw_figure
)

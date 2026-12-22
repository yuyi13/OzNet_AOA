#!/usr/bin/env Rscript
# Script: fig16_di_and_aoa_maps_extended_area.R
# Objective: Reproduce Fig. 16 of Yu et al. (2025): maps of the median DI (2019, values above 5 drawn as 5) and of the AOA of the extended area (144.50-147.50 E, 33.00-36.00 S) for RF and XGB based on the fourfold spatial CV and the cross-cluster (CC) design, with the DI thresholds, the AOA areas, the study area and the clusters.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-21
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig16_di_median_extended_area.tif, fig16_aoa_extended_area.tif, fig16_di_thresholds_and_aoa_area.csv
# Outputs: scripts/figures/outputs/fig16_di_and_aoa_maps_extended_area.png
# Usage: Rscript scripts/figures/fig16_di_and_aoa_maps_extended_area.R
# Dependencies: R packages terra, RColorBrewer
# Plotting adapted from the original analysis code: 0_code/add_experiments/5_fig_aoa.R (processing archive).

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Geometry in pixels. The 2 x 4 map grid keeps the 400-pixel panels of the
# original PNG (1600 x 800 pixels at 72 dpi), so that the original text
# sizes and line widths apply unchanged; the strips hold the column titles,
# row labels and legend row that were added in PowerPoint for the paper.
PANEL_SIZE   <- 400
LEFT_STRIP   <- 27
TOP_STRIP    <- 30
BOTTOM_STRIP <- 54

# Text sizes relative to the base size set by layout() (cex = 0.66 for a
# layout with three or more columns): the panel text of the original code
# and the text added for the paper.
PANEL_TEXT_CEX <- 4
STRIP_TEXT_CEX <- 3.75

# Colour scales of the original code: Spectral ramp of 64 colours over DI
# 0-5, and grey for the cells inside the AOA.
DI_COLOURS <- grDevices::colorRampPalette(RColorBrewer::brewer.pal(11, "Spectral"))(64)
DI_ZLIM    <- c(0, 5)
AOA_GREY   <- "grey"

# Study area (146.00-147.00 E, 34.30-35.30 S), drawn as a dashed box.
STUDY_AREA <- c(xmin = 146, xmax = 147, ymin = -35.3, ymax = -34.3)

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

# Draw the dashed study-area box and the two cluster boxes.
draw_area_boxes <- function() {
  rect(STUDY_AREA["xmin"], STUDY_AREA["ymin"], STUDY_AREA["xmax"], STUDY_AREA["ymax"], lty = "dashed", lwd = 3)
  draw_cluster_boxes(lwd = 3)
}

# Write the panel text in the top-left corner, as the original code did.
add_panel_text <- function(panel_text) {
  legend("topleft", legend = panel_text, cex = PANEL_TEXT_CEX, bty = "n")
}

# Median DI panel with the area boxes and the DI threshold.
plot_di_panel <- function(di_layer, di_threshold, panel_letter) {
  draw_layer(di_layer, zlim = DI_ZLIM, col = DI_COLOURS)
  draw_area_boxes()
  add_panel_text(paste0("(", panel_letter, ") Threshold = ", format(round(di_threshold, 2), nsmall = 2)))
}

# AOA panel (grey inside the AOA) with the area boxes and the AOA area.
plot_aoa_panel <- function(aoa_layer, aoa_percent, panel_letter) {
  draw_layer(aoa_layer, col = c("transparent", AOA_GREY))
  draw_area_boxes()
  add_panel_text(paste0("(", panel_letter, ") Area = ", format(round(aoa_percent, 1), nsmall = 1), "%"))
}

# Open a strip plot whose coordinates are pixels from its top-left corner.
open_strip <- function(width, height) {
  par(mar = c(0, 0, 0, 0))
  plot.new()
  plot.window(xlim = c(0, width), ylim = c(height, 0), xaxs = "i", yaxs = "i")
}

# Column titles centred above the four map columns.
draw_column_titles <- function(titles) {
  open_strip(4 * PANEL_SIZE, TOP_STRIP)
  text(PANEL_SIZE * (seq_along(titles) - 0.5), TOP_STRIP / 2, labels = titles, cex = STRIP_TEXT_CEX)
}

# Row labels centred on the two map rows, reading upwards.
draw_row_labels <- function(labels) {
  open_strip(LEFT_STRIP, 2 * PANEL_SIZE)
  text(LEFT_STRIP / 2, PANEL_SIZE * (seq_along(labels) - 0.5), labels = labels, srt = 90, cex = STRIP_TEXT_CEX)
}

# Horizontal colour bar drawn as fields::image.plot() draws its legend: the
# colours are centred on equally spaced values from zlim[1] (at limit_x[1])
# to zlim[2] (at limit_x[2]), so the strip extends half a colour beyond both
# limits; outline, tick marks and labels below.
draw_colour_bar <- function(limit_x, y_range, colours, zlim, ticks) {
  n_colours <- length(colours)
  half_step <- diff(limit_x) / (n_colours - 1) / 2
  centres_x <- seq(limit_x[1], limit_x[2], length.out = n_colours)
  rect(centres_x - half_step, y_range[1], centres_x + half_step, y_range[2], col = colours, border = NA)
  rect(limit_x[1] - half_step, y_range[1], limit_x[2] + half_step, y_range[2], border = "black", lwd = 1)

  tick_x <- limit_x[1] + (ticks - zlim[1]) / diff(zlim) * diff(limit_x)
  segments(tick_x, y_range[2], tick_x, y_range[2] + 5)
  text(tick_x, y_range[2] + 23, labels = ticks, cex = STRIP_TEXT_CEX * 0.96)
}

# Legend row: DI colour bar below the first column, then the AOA symbol, the
# cluster box and the dashed study-area box, at the positions of the
# published figure (x in pixels of the map grid, y from the top).
draw_legend_row <- function() {
  open_strip(4 * PANEL_SIZE, BOTTOM_STRIP)
  text_y <- 14

  text(4, text_y, labels = "DI", adj = c(0, 0.5), cex = STRIP_TEXT_CEX)
  draw_colour_bar(c(51.5, 386.5), c(6, 18), DI_COLOURS, DI_ZLIM, seq(0, 5, by = 1))

  rect(414, 4.5, 430, 22.5, col = AOA_GREY, border = NA)
  text(461, text_y, labels = "AOA", adj = c(0, 0.5), cex = STRIP_TEXT_CEX)

  rect(590, 2, 615, 26.5, border = "black", lwd = 3)
  text(645, text_y, labels = "Cluster", adj = c(0, 0.5), cex = STRIP_TEXT_CEX)

  rect(803, 2, 827, 26.5, border = "black", lty = "dashed", lwd = 3)
  text(857, text_y, labels = "Study area", adj = c(0, 0.5), cex = STRIP_TEXT_CEX)
}

di_stack      <- terra::rast(source_data_path("fig16_di_median_extended_area.tif"))
aoa_stack     <- terra::rast(source_data_path("fig16_aoa_extended_area.tif"))
summary_table <- read.csv(source_data_path("fig16_di_thresholds_and_aoa_area.csv"), stringsAsFactors = FALSE)

# Panel order of the published figure: RF in the top row and XGB in the
# bottom row, each with DI and AOA based on CV, then on CC.
layer_order <- c("rf_cv", "rf_cc", "xgb_cv", "xgb_cc")

draw_figure <- function() {
  layout_matrix <- rbind(
    c(0, 1, 1, 1, 1),
    c(2, 4, 5, 6, 7),
    c(2, 8, 9, 10, 11),
    c(0, 3, 3, 3, 3)
  )
  layout(
    layout_matrix,
    widths  = c(LEFT_STRIP, rep(PANEL_SIZE, 4)),
    heights = c(TOP_STRIP, PANEL_SIZE, PANEL_SIZE, BOTTOM_STRIP)
  )

  draw_column_titles(c("DI (CV)", "AOA (CV)", "DI (CC)", "AOA (CC)"))
  draw_row_labels(c("RF", "XGB"))
  draw_legend_row()

  par(mar = c(0.5, 0.5, 0.5, 0.5))
  for (layer_index in seq_along(layer_order)) {
    layer_name  <- layer_order[layer_index]
    layer_stats <- summary_table[summary_table$layer == layer_name, ]

    plot_di_panel(di_stack[[layer_name]], layer_stats$di_threshold, letters[2 * layer_index - 1])
    plot_aoa_panel(aoa_stack[[layer_name]], layer_stats$aoa_area_percent, letters[2 * layer_index])
  }
}

save_png(
  "fig16_di_and_aoa_maps_extended_area.png",
  width  = LEFT_STRIP + 4 * PANEL_SIZE,
  height = TOP_STRIP + 2 * PANEL_SIZE + BOTTOM_STRIP,
  draw   = draw_figure
)

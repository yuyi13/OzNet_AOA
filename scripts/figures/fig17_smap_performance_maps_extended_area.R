#!/usr/bin/env Rscript
# Script: fig17_smap_performance_maps_extended_area.R
# Objective: Reproduce Fig. 17 of Yu et al. (2025): maps of the bias, ubRMSE and R of the RF and XGB soil moisture against SMAP L2 at 0.1 degree over the extended area in 2019, with the AOA of the CV models hatched and the study area and clusters outlined.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-21
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig17_smap_metrics_extended_area_10km.tif, fig17_aoa_outline_cv_extended_area_1km.geojson
# Outputs: scripts/figures/outputs/fig17_smap_performance_maps_extended_area.png
# Usage: Rscript scripts/figures/fig17_smap_performance_maps_extended_area.R
# Dependencies: R packages terra, pals
# Plotting adapted from the original analysis code: 0_code/add_experiments/5_fig_smap_comparison.R (processing archive).

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Device and grid geometry in pixels. The 2 x 3 map grid keeps the 400 pixel
# panels of the original 1200 x 800 PNG, so that the original text sizes,
# line widths and hatch density apply unchanged; the strips hold the row
# labels and colour bars that were added in PowerPoint for the paper.
PANEL_SIZE    <- 400
LEFT_STRIP    <- 40
BOTTOM_STRIP  <- 80
DEVICE_WIDTH  <- LEFT_STRIP + 3 * PANEL_SIZE
DEVICE_HEIGHT <- 2 * PANEL_SIZE + BOTTOM_STRIP

# Original base text size: layout() with three columns sets cex = 0.66.
BASE_CEX <- 0.66

# Colour scales and limits of the original plotting code (pals::coolwarm,
# the SMcolours ramp of the original graphics helper, pals::viridis); values
# beyond the limits are drawn in the end colours.
METRIC_SCALES <- list(
  bias   = list(zlim = c(-0.08, 0.08), colours = pals::coolwarm(64)),
  ubrmse = list(zlim = c(0, 0.15), colours = grDevices::colorRampPalette(
    c("white", "peru", "orange", "yellow", "forestgreen", "deepskyblue", "navy", "black")
  )(64)),
  r      = list(zlim = c(0, 1), colours = pals::viridis(64))
)

# Place the next plot in a box given in device pixels from the top-left
# corner of the figure. The base text size is set first because the margins
# are given in lines of text, whose height scales with it.
set_region <- function(left, right, top, bottom, mar = c(0, 0, 0, 0), cex = 1) {
  par(cex = cex)
  par(
    fig = c(left / DEVICE_WIDTH, right / DEVICE_WIDTH, 1 - bottom / DEVICE_HEIGHT, 1 - top / DEVICE_HEIGHT),
    mar = mar,
    new = TRUE
  )
}

# Draw a text label in a box given in device pixels; cex is absolute here.
draw_label <- function(text, left, right, top, bottom, srt = 0, cex = 2.75) {
  set_region(left, right, top, bottom)
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i")
  text(0.5, 0.5, labels = text, srt = srt, cex = cex, xpd = NA)
}

# Clamp a metric to its colour-bar limits, as the original code did before
# plotting and before computing the printed median.
clamp_metric <- function(values, metric) {
  zlim                     <- METRIC_SCALES[[metric]]$zlim
  values[values < zlim[1]] <- zlim[1]
  values[values > zlim[2]] <- zlim[2]
  values
}

# Draw one metric map with the study area (dashed), the cluster boxes, the
# hatched AOA and the panel letter with the median above the panel. The grid
# fills the panel (no aspect correction), as raster::image() did originally.
draw_metric_panel <- function(metric_layer, metric, panel_letter, aoa_outline) {
  metric_values <- clamp_metric(terra::values(metric_layer, mat = FALSE), metric)
  metric_matrix <- matrix(metric_values, nrow = terra::nrow(metric_layer), byrow = TRUE)
  x_centres     <- terra::xFromCol(metric_layer, seq_len(terra::ncol(metric_layer)))
  y_centres     <- terra::yFromRow(metric_layer, rev(seq_len(terra::nrow(metric_layer))))

  graphics::image(
    x         = x_centres,
    y         = y_centres,
    z         = t(metric_matrix[rev(seq_len(nrow(metric_matrix))), , drop = FALSE]),
    zlim      = METRIC_SCALES[[metric]]$zlim,
    col       = METRIC_SCALES[[metric]]$colours,
    useRaster = TRUE,
    xaxt      = "n",
    yaxt      = "n",
    xlab      = "",
    ylab      = ""
  )

  rect(146, -35.3, 147, -34.3, lwd = 3, lty = "dashed")
  draw_cluster_boxes(lwd = 3)

  median_value <- round(stats::median(metric_values, na.rm = TRUE), 2)
  mtext(paste0("(", panel_letter, ") Median: ", median_value), side = 3, cex = 2.5)

  terra::plot(aoa_outline, add = TRUE, lwd = 1.5, density = 5, angle = 45, lty = 2)
}

# Draw one horizontal colour bar with its title, ticks and labels in a box
# given in device pixels; text sizes are absolute here. The bar spans y from
# 0 to 1, so text offsets are given in bar heights.
draw_colour_bar <- function(metric, title, tick_at, tick_labels, left, right, top, bottom) {
  colours <- METRIC_SCALES[[metric]]$colours
  zlim    <- METRIC_SCALES[[metric]]$zlim
  breaks  <- seq(zlim[1], zlim[2], length.out = length(colours) + 1)

  set_region(left, right, top, bottom)
  plot.new()
  plot.window(xlim = zlim, ylim = c(0, 1), xaxs = "i", yaxs = "i")
  rect(breaks[-length(breaks)], 0, breaks[-1], 1, col = colours, border = NA)
  box(lwd = 1, col = "grey40")
  axis(1, at = tick_at, labels = FALSE, tcl = -0.2, lwd = 0, lwd.ticks = 1)

  # Labels are written one by one with text(), because axis() would drop
  # labels that it judges too close together.
  labelled <- tick_labels != ""
  text(tick_at[labelled], -1.1, labels = tick_labels[labelled], adj = c(0.5, 1), cex = 1.8, xpd = NA)
  text(mean(zlim), 1.9, labels = title, adj = c(0.5, 0), cex = 2.3, xpd = NA)
}

extended_metrics <- terra::rast(source_data_path("fig17_smap_metrics_extended_area_10km.tif"))
aoa_outlines     <- terra::vect(source_data_path("fig17_aoa_outline_cv_extended_area_1km.geojson"))

model_names  <- c("rf", "xgb")
model_labels <- c("RF", "XGB")
metric_names <- c("bias", "ubrmse", "r")

draw_figure <- function() {
  plot.new()

  for (model_index in seq_along(model_names)) {
    model   <- model_names[model_index]
    row_top <- (model_index - 1) * PANEL_SIZE

    draw_label(model_labels[model_index], 0, LEFT_STRIP, row_top, row_top + PANEL_SIZE, srt = 90)

    for (metric_index in seq_along(metric_names)) {
      metric      <- metric_names[metric_index]
      column_left <- LEFT_STRIP + (metric_index - 1) * PANEL_SIZE

      set_region(
        column_left, column_left + PANEL_SIZE, row_top, row_top + PANEL_SIZE,
        mar = c(0.5, 0.5, 3, 0.5),
        cex = BASE_CEX
      )
      draw_metric_panel(
        extended_metrics[[paste(model, metric, sep = "_")]],
        metric,
        letters[(model_index - 1) * 3 + metric_index],
        aoa_outlines[aoa_outlines$model == model, ]
      )
    }
  }

  # Colour bars below the grid, centred under each column. The R title gets
  # the height of the unit labels (vphantom) so that the titles share one
  # baseline.
  bar_top     <- 2 * PANEL_SIZE + 43
  bar_bottom  <- bar_top + 8
  bar_width   <- 287
  bar_centres <- LEFT_STRIP + (c(1, 3, 5) / 2) * PANEL_SIZE
  bar_titles  <- list(
    expression("Bias (m"^3 * "/m"^3 * ")"),
    expression("ubRMSE (m"^3 * "/m"^3 * ")"),
    expression(vphantom("(m"^3) * "R")
  )
  bar_ticks   <- list(seq(-0.08, 0.08, length.out = 7), seq(0, 0.15, by = 0.03), seq(0, 1, by = 0.2))
  bar_labels  <- list(
    c("-0.08", "", "", "0", "", "", "0.08"),
    c("0", "0.03", "0.06", "0.09", "0.12", "0.15"),
    c("0", "0.2", "0.4", "0.6", "0.8", "1.0")
  )

  for (bar_index in seq_along(metric_names)) {
    draw_colour_bar(
      metric_names[bar_index],
      bar_titles[[bar_index]],
      bar_ticks[[bar_index]],
      bar_labels[[bar_index]],
      bar_centres[bar_index] - bar_width / 2,
      bar_centres[bar_index] + bar_width / 2,
      bar_top,
      bar_bottom
    )
  }
}

save_png(
  "fig17_smap_performance_maps_extended_area.png",
  width  = DEVICE_WIDTH,
  height = DEVICE_HEIGHT,
  draw   = draw_figure
)

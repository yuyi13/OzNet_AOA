#!/usr/bin/env Rscript
# Script: fig15_smap_performance_maps.R
# Objective: Reproduce Fig. 15 of Yu et al. (2025): maps of the bias, ubRMSE and R of the RF and XGB soil moisture against SMAP L2 at 0.1 degree over the study area and clusters A and B, for the cross-validation (2016-2019) and test (2020-2021) periods, with the AOA of the CV models hatched.
# Author: Yi Yu (with assistance from Codex and Claude)
# Created: 2026-04-06
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig15_smap_metrics_study_area_10km.tif, fig15_smap_metrics_cluster_a_1km.tif, fig15_smap_metrics_cluster_b_1km.tif, fig15_aoa_outline_cv_1km.geojson
# Outputs: scripts/figures/outputs/fig15_smap_performance_maps.png
# Usage: Rscript scripts/figures/fig15_smap_performance_maps.R
# Dependencies: R packages terra, pals
# Plotting adapted from the original analysis code: 0_code/9_figures_additional_rf.R (processing archive).

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Device and grid geometry in pixels. The 6 x 6 map grid keeps the 400 pixel
# panels of the original PNG, so that the original text sizes, line widths
# and hatch density apply unchanged; the strips around it hold the labels and
# colour bars that were added in PowerPoint for the paper.
PANEL_SIZE    <- 400
LEFT_STRIP    <- 64
RIGHT_STRIP   <- 64
TOP_STRIP     <- 64
BOTTOM_STRIP  <- 156
DEVICE_WIDTH  <- LEFT_STRIP + 6 * PANEL_SIZE + RIGHT_STRIP
DEVICE_HEIGHT <- TOP_STRIP + 6 * PANEL_SIZE + BOTTOM_STRIP

# Original base text size: layout() with more than two rows sets cex = 0.66.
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

# Draw a text label in a box given in device pixels (column titles, row
# labels and period labels); cex is absolute here.
draw_label <- function(text, left, right, top, bottom, srt = 0, cex = 4.6) {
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

# Draw one metric map with its panel letter and median. The grid fills the
# panel (no aspect correction), as raster::image() did in the original code.
draw_metric_panel <- function(metric_layer, metric, panel_letter, aoa_outline = NULL) {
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

  # The study-area panels carry the cluster boxes and the hatched AOA.
  if (!is.null(aoa_outline)) {
    draw_cluster_boxes(lwd = 3)
  }

  median_value <- round(stats::median(metric_values, na.rm = TRUE), 2)
  legend(
    "topleft",
    legend = paste0("(", panel_letter, ") Median: ", median_value),
    cex    = 4.8,
    bty    = "n"
  )

  if (!is.null(aoa_outline)) {
    terra::plot(aoa_outline, add = TRUE, lwd = 1.5, density = 5, angle = 45, lty = 2)
  }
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
  axis(1, at = tick_at, labels = FALSE, tcl = -0.35, lwd = 0, lwd.ticks = 1.5)

  # Labels are written one by one with text(), because axis() would drop
  # labels that it judges too close together.
  labelled <- tick_labels != ""
  text(tick_at[labelled], -1.1, labels = tick_labels[labelled], adj = c(0.5, 1), cex = 3.5, xpd = NA)
  text(mean(zlim), 1.9, labels = title, adj = c(0.5, 0), cex = 4.6, xpd = NA)
}

study_metrics   <- terra::rast(source_data_path("fig15_smap_metrics_study_area_10km.tif"))
cluster_metrics <- list(
  cluster_a = terra::rast(source_data_path("fig15_smap_metrics_cluster_a_1km.tif")),
  cluster_b = terra::rast(source_data_path("fig15_smap_metrics_cluster_b_1km.tif"))
)
aoa_outlines <- terra::vect(source_data_path("fig15_aoa_outline_cv_1km.geojson"))

panel_letters <- c(letters, paste0("a", letters[seq_len(10)]))
period_tags   <- c("cv_period", "test_period")
region_names  <- c("study_area", "cluster_a", "cluster_b")
region_labels <- c("Study area", "Cluster A", "Cluster B")
column_models <- rep(c("rf", "xgb"), each = 3)
column_metric <- rep(c("bias", "ubrmse", "r"), times = 2)
column_titles <- c("Bias (RF)", "ubRMSE (RF)", "R (RF)", "Bias (XGB)", "ubRMSE (XGB)", "R (XGB)")
period_labels <- c("Cross-validation period (2016-2019)", "Test period (2020-2021)")

draw_figure <- function() {
  plot.new()

  # Column titles above the grid.
  for (column_index in seq_along(column_titles)) {
    column_left <- LEFT_STRIP + (column_index - 1) * PANEL_SIZE
    draw_label(column_titles[column_index], column_left, column_left + PANEL_SIZE, 0, TOP_STRIP)
  }

  for (period_index in seq_along(period_tags)) {
    # Period label to the right of its three rows.
    period_top <- TOP_STRIP + (period_index - 1) * 3 * PANEL_SIZE
    draw_label(
      period_labels[period_index],
      DEVICE_WIDTH - RIGHT_STRIP, DEVICE_WIDTH, period_top, period_top + 3 * PANEL_SIZE,
      srt = 90
    )

    for (region_index in seq_along(region_names)) {
      row_index <- (period_index - 1) * 3 + region_index
      row_top   <- TOP_STRIP + (row_index - 1) * PANEL_SIZE

      draw_label(region_labels[region_index], 0, LEFT_STRIP, row_top, row_top + PANEL_SIZE, srt = 90)

      for (column_index in seq_along(column_titles)) {
        model       <- column_models[column_index]
        metric      <- column_metric[column_index]
        layer_name  <- paste(model, period_tags[period_index], metric, sep = "_")
        column_left <- LEFT_STRIP + (column_index - 1) * PANEL_SIZE
        letter      <- panel_letters[(row_index - 1) * 6 + column_index]

        set_region(
          column_left, column_left + PANEL_SIZE, row_top, row_top + PANEL_SIZE,
          mar = rep(0.5, 4),
          cex = BASE_CEX
        )

        if (region_names[region_index] == "study_area") {
          draw_metric_panel(
            study_metrics[[layer_name]],
            metric,
            letter,
            aoa_outline = aoa_outlines[aoa_outlines$model == model, ]
          )
        } else {
          draw_metric_panel(cluster_metrics[[region_names[region_index]]][[layer_name]], metric, letter)
        }
      }
    }
  }

  # Colour bars below the grid, centred under each pair of columns. The R
  # title gets the height of the unit labels (vphantom) so that the three
  # titles share one baseline.
  bar_top     <- TOP_STRIP + 6 * PANEL_SIZE + 87
  bar_bottom  <- bar_top + 16
  bar_width   <- 570
  bar_centres <- LEFT_STRIP + c(1, 3, 5) * PANEL_SIZE
  bar_metrics <- c("bias", "ubrmse", "r")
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

  for (bar_index in seq_along(bar_metrics)) {
    draw_colour_bar(
      bar_metrics[bar_index],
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
  "fig15_smap_performance_maps.png",
  width  = DEVICE_WIDTH,
  height = DEVICE_HEIGHT,
  draw   = draw_figure
)

#!/usr/bin/env Rscript
# Script: fig05_downscaled_predictor_examples.R
# Objective: Reproduce Fig. 5 of Yu et al. (2025): MODIS and downscaled albedo, NDVI and LST over the study area on 2 April 2017, with zoomed windows of cluster B.
# Author: Yi Yu (with assistance from Codex and Claude)
# Created: 2026-04-06
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig05_{albedo,ndvi,lst}_20170402_study_area.tif and fig05_{albedo,ndvi,lst}_20170402_cluster_b.tif
# Outputs: scripts/figures/outputs/fig05_downscaled_predictor_examples.png
# Usage: Rscript scripts/figures/fig05_downscaled_predictor_examples.R
# Dependencies: R packages terra, pals
# Plotting adapted from the original analysis code: 0_code/9_figures_compare.R (processing archive).

script_args <- commandArgs(trailingOnly = FALSE)
script_file <- sub("^--file=", "", grep("^--file=", script_args, value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Layout in pixels (png() draws 72 pixels per inch when res is not set): the
# panels of the original drawing (1800 x 2400 pixels, text at cex 2.2) plus the
# strip of row labels on the left and the colour bars at the bottom that were
# added when the figure was assembled for the paper.
PANEL_SIZE      <- 600
LABEL_WIDTH     <- 59
KEY_HEIGHT      <- 156
PIXELS_PER_INCH <- 72
TEXT_CEX        <- 2.2
LABEL_CEX       <- 4.65
KEY_TICK_CEX    <- 4.3

# Study area and zoom window over OzNet cluster B (longitude and latitude),
# used to draw the window and its leader lines on the full-extent panels.
STUDY_EXTENT <- c(xmin = 146, xmax = 147, ymin = -35.3, ymax = -34.3)
ZOOM_EXTENT  <- c(xmin = 146.25, xmax = 146.35, ymin = -35.02, ymax = -34.92)

# Colour ramp of the LST maps (TemperatureRamp of the original graphics setup),
# recovered from the colours of the archived figure.
temperature_ramp <- grDevices::colorRampPalette(
  c("white", "darkblue", "darkblue", "blue", "cyan", "yellow", "orange", "red", "darkred")
)

# One entry per predictor (figure column): stem of the source files, colour
# limits, 64-colour palette, the ticks and labels of its colour bar, and the
# left and right insets of the bar (pixels) that place it as in the published
# figure.
predictor_specs <- list(
  list(
    file_stem = "fig05_albedo_20170402",
    title     = "Albedo",
    limits    = c(0, 0.3),
    palette   = pals::coolwarm(64),
    tick_at   = seq(0, 0.3, by = 0.05),
    label_at  = seq(0, 0.3, by = 0.1),
    labels    = c("0", "0.1", "0.2", "0.3"),
    bar_inset = c(8, 24)
  ),
  list(
    file_stem = "fig05_ndvi_20170402",
    title     = "NDVI",
    limits    = c(0, 1),
    palette   = rev(pals::ocean.haline(64)),
    tick_at   = seq(0, 1, by = 0.2),
    label_at  = seq(0, 1, by = 0.2),
    labels    = c("0", "0.2", "0.4", "0.6", "0.8", "1.0"),
    bar_inset = c(22, 19)
  ),
  list(
    file_stem = "fig05_lst_20170402",
    title     = "LST (K)",
    limits    = c(290, 310),
    palette   = temperature_ramp(64),
    tick_at   = seq(290, 310, by = 5),
    label_at  = seq(290, 310, by = 10),
    labels    = c("290", "300", "310"),
    bar_inset = c(17, 19)
  )
)

# Convert one map layer into the x, y and z arguments of image(): cell centres
# in increasing order and values with rows running from south to north.
map_to_image <- function(map_layer) {
  value_matrix <- terra::as.matrix(map_layer, wide = TRUE)

  list(
    x = terra::xFromCol(map_layer, seq_len(terra::ncol(map_layer))),
    y = rev(terra::yFromRow(map_layer, seq_len(terra::nrow(map_layer)))),
    z = t(value_matrix[rev(seq_len(nrow(value_matrix))), ])
  )
}

# Draw one map panel. Values outside the colour limits are set to the limits,
# as in the original code, so that they take the end colours instead of
# disappearing; cells without data stay white.
draw_map_panel <- function(map_layer, spec, tag, show_window) {
  map_layer <- terra::clamp(map_layer, lower = spec$limits[1], upper = spec$limits[2], values = TRUE)
  map_image <- map_to_image(map_layer)

  image(
    map_image$x,
    map_image$y,
    map_image$z,
    zlim      = spec$limits,
    col       = spec$palette,
    xaxt      = "n",
    yaxt      = "n",
    xlab      = "",
    ylab      = "",
    useRaster = TRUE
  )
  legend("topleft", legend = paste0("(", tag, ")"), cex = 2, bty = "n")

  # Mark the zoom window and connect it to the lower corners of the panel,
  # which lead the eye to the zoomed panel below.
  if (show_window) {
    rect(
      xleft   = ZOOM_EXTENT["xmin"],
      ybottom = ZOOM_EXTENT["ymin"],
      xright  = ZOOM_EXTENT["xmax"],
      ytop    = ZOOM_EXTENT["ymax"],
      border  = "black",
      lwd     = 6
    )
    segments(
      x0  = STUDY_EXTENT[c("xmin", "xmax")],
      y0  = STUDY_EXTENT["ymin"],
      x1  = ZOOM_EXTENT[c("xmin", "xmax")],
      y1  = ZOOM_EXTENT["ymin"],
      lty = 2,
      lwd = 6
    )
  }
}

# Draw a horizontal colour bar with its title above and tick labels below.
draw_colour_bar <- function(spec) {
  breaks <- seq(spec$limits[1], spec$limits[2], length.out = length(spec$palette) + 1)

  plot.new()
  plot.window(xlim = spec$limits, ylim = c(0, 1), xaxs = "i", yaxs = "i")
  rect(breaks[-length(breaks)], 0, breaks[-1], 1, col = spec$palette, border = NA)
  box()

  axis(1, at = spec$tick_at, labels = FALSE, tcl = -0.3)

  # Centre the inner labels on their ticks and pull the end labels slightly
  # inward, as in the published figure, so that the labels of neighbouring
  # bars do not run into each other.
  n_labels  <- length(spec$labels)
  label_adj <- c(0.2, rep(0.5, n_labels - 2), 0.8)

  for (label_index in seq_len(n_labels)) {
    axis(
      1,
      at       = spec$label_at[label_index],
      labels   = spec$labels[label_index],
      tick     = FALSE,
      hadj     = label_adj[label_index],
      mgp      = c(0, 1.1, 0),
      cex.axis = KEY_TICK_CEX / TEXT_CEX
    )
  }

  mtext(spec$title, side = 3, line = 0.3, cex = LABEL_CEX)
}

# Rows of the figure: MODIS maps, their zoomed windows, the downscaled maps and
# their zoomed windows; columns: albedo, NDVI and LST. The study-area files hold
# the regular sample of 707 x 707 cells that the published panels show; the
# cluster B files hold the zoom window at the full 0.001-degree resolution.
panel_rows <- data.frame(
  layer     = c("modis", "modis", "downscaled", "downscaled"),
  extent    = c("study_area", "cluster_b", "study_area", "cluster_b"),
  row_label = c("MODIS", "Zoomed", "Downscaled", "Zoomed")
)

predictor_maps <- vector("list", length(predictor_specs))

for (spec_index in seq_along(predictor_specs)) {
  file_stem <- predictor_specs[[spec_index]]$file_stem

  predictor_maps[[spec_index]] <- list(
    study_area = terra::rast(source_data_path(paste0(file_stem, "_study_area.tif"))),
    cluster_b  = terra::rast(source_data_path(paste0(file_stem, "_cluster_b.tif")))
  )
}

figure_width  <- LABEL_WIDTH + 3 * PANEL_SIZE
figure_height <- 4 * PANEL_SIZE + KEY_HEIGHT

draw_figure <- function() {
  par(omi = c(0, LABEL_WIDTH, 0, 0) / PIXELS_PER_INCH)
  layout(
    rbind(matrix(seq_len(12), nrow = 4, byrow = TRUE), 13:15),
    heights = c(rep(PANEL_SIZE, 4), KEY_HEIGHT)
  )

  for (row_index in seq_len(nrow(panel_rows))) {
    for (spec_index in seq_along(predictor_specs)) {
      map_extent <- panel_rows$extent[row_index]
      map_layer  <- predictor_maps[[spec_index]][[map_extent]][[panel_rows$layer[row_index]]]

      par(mar = c(0.2, 0.2, 0.2, 0.2), cex = TEXT_CEX)
      draw_map_panel(
        map_layer   = map_layer,
        spec        = predictor_specs[[spec_index]],
        tag         = letters[(row_index - 1) * 3 + spec_index],
        show_window = map_extent == "study_area"
      )
    }
  }

  # Colour bars below the panels, inset from the panel edges.
  for (spec_index in seq_along(predictor_specs)) {
    bar_inset <- predictor_specs[[spec_index]]$bar_inset
    par(mai = c(74, bar_inset[1], 58, bar_inset[2]) / PIXELS_PER_INCH, cex = TEXT_CEX)
    draw_colour_bar(predictor_specs[[spec_index]])
  }

  # Row labels in the left strip, centred on each row of panels.
  row_centres <- 1 - (seq_len(nrow(panel_rows)) - 0.5) * PANEL_SIZE / figure_height
  mtext(panel_rows$row_label, side = 2, outer = TRUE, at = row_centres, line = 0.05, cex = LABEL_CEX)
}

save_png(
  "fig05_downscaled_predictor_examples.png",
  width  = figure_width,
  height = figure_height,
  draw   = draw_figure
)

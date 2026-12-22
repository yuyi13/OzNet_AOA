#!/usr/bin/env Rscript
# Script: fig03_aoa_illustration.R
# Objective: Reproduce Fig. 3 of Yu et al. (2025): the binary determination of the AOA from the training dissimilarity index (DI) of the RF model of the fourfold spatial CV.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-21
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig03_aoa_illustration_di_sample.csv
# Outputs: scripts/figures/outputs/fig03_aoa_illustration.png
# Usage: Rscript scripts/figures/fig03_aoa_illustration.R
# Dependencies: R packages vioplot
# Plotting adapted from the original analysis code: 0_code/0_aoa_illustration.R (processing archive).

script_args <- commandArgs(trailingOnly = FALSE)
script_file <- sub("^--file=", "", grep("^--file=", script_args, value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# The annotations of the published figure (braces, AOA labels and the arrow)
# were added in PowerPoint; they are placed here on the pixel grid of the
# published figure (783 x 828 px) and converted to plot coordinates.
LAYOUT_WIDTH  <- 783
LAYOUT_HEIGHT <- 828

layout_x <- function(x_px) {
  grconvertX(x_px / LAYOUT_WIDTH, from = "ndc", to = "user")
}

layout_y <- function(y_px) {
  grconvertY(1 - y_px / LAYOUT_HEIGHT, from = "ndc", to = "user")
}

# Inverse of layout_y(), used to find the layout position of a DI value.
user_to_layout_y <- function(y_user) {
  (1 - grconvertY(y_user, from = "user", to = "ndc")) * LAYOUT_HEIGHT
}

# Draw a right curly brace from y_top to y_bottom (layout pixels, measured
# downwards) with its arm ends at x_left, its stem at x_left + x_radius and its
# tip at x_left + 2 * x_radius. Like the PowerPoint shape, it is built from four
# flattened quarter ellipses (vertical radius y_radius); lines() joins them
# with the two straight stems.
draw_right_brace <- function(x_left, y_top, y_bottom, x_radius, y_radius, ...) {
  y_middle <- (y_top + y_bottom) / 2
  angles   <- seq(0, pi / 2, length.out = 30)
  x_tip    <- x_left + 2 * x_radius

  brace_x <- c(
    x_left + x_radius * sin(angles),
    x_tip - x_radius * cos(angles),
    x_tip - x_radius * sin(angles),
    x_left + x_radius * cos(angles)
  )
  brace_y <- c(
    y_top + y_radius * (1 - cos(angles)),
    y_middle - y_radius * (1 - sin(angles)),
    y_middle + y_radius * (1 - cos(angles)),
    y_bottom - y_radius * (1 - sin(angles))
  )

  lines(layout_x(brace_x), layout_y(brace_y), xpd = NA, ...)
}

di_df <- read.csv(source_data_path("fig03_aoa_illustration_di_sample.csv"))

# AOA threshold as drawn in the original code: the upper whisker limit of the
# boxplot of the DI sample (Q3 + 1.5 IQR), 0.64 in the published figure.
di_threshold <- unname(stats::quantile(di_df$di, 0.75) + 1.5 * stats::IQR(di_df$di))

# NEJM red at 70% opacity (ggsci::pal_nejm(alpha = 0.7), colour 1) for the
# violin and the dots; PowerPoint blue for the added annotations.
violin_colour     <- grDevices::adjustcolor(NEJM_COLOURS[["red"]], alpha.f = 0.7)
annotation_colour <- "#4472C4"

draw_figure <- function() {
  # Plot frame at the position of the published figure (x 109.5-551.5 px and
  # y 3-768 px from the top); the original plot was 400 x 600 px at 72 dpi,
  # enlarged 1.41 times in the published figure.
  frame_px <- c(109.5, 551.5, LAYOUT_HEIGHT - 768, LAYOUT_HEIGHT - 3)
  par(plt = frame_px / c(LAYOUT_WIDTH, LAYOUT_WIDTH, LAYOUT_HEIGHT, LAYOUT_HEIGHT))

  plot(NA, xlim = c(0.5, 1.5), ylim = c(0, 1), xlab = NA, ylab = NA, xaxt = "n", cex.axis = 2)

  # Half violin on the right, jittered dots on the left and a slim boxplot
  # without outliers in the middle, as in the original rain-cloud plot.
  vioplot::vioplot(di_df$di, at = 1, side = "right", add = TRUE, col = violin_colour)
  points(di_df$x_jitter, di_df$di, pch = 19, cex = 0.8, col = violin_colour)
  boxplot(
    di_df$di,
    outline = FALSE,
    add     = TRUE,
    axes    = FALSE,
    boxwex  = 0.2,
    col     = grDevices::adjustcolor("white", alpha.f = 0.3)
  )

  # Dashed lines at the AOA threshold and at DI = 0.
  abline(h = c(di_threshold, 0), lwd = 3.5, lty = "dashed")

  # Axis title and the annotations of the published figure: one brace above
  # the threshold (AOA = 0) and one between the threshold and DI = 0 (AOA = 1).
  mtext("DI", side = 2, line = 3.1, cex = 2.8, at = 0.52)

  threshold_px <- user_to_layout_y(di_threshold)
  zero_px      <- user_to_layout_y(0)

  brace_tops    <- c(4, threshold_px)
  brace_bottoms <- c(threshold_px, zero_px)
  for (brace_index in seq_along(brace_tops)) {
    draw_right_brace(
      x_left   = 557,
      y_top    = brace_tops[brace_index],
      y_bottom = brace_bottoms[brace_index],
      x_radius = 24,
      y_radius = 11,
      lwd      = 2.5
    )
  }

  label_df <- data.frame(
    x_px  = c(618, 618, 610, 610),
    y_px  = c((4 + threshold_px) / 2, (threshold_px + zero_px) / 2, threshold_px - 22, threshold_px + 24),
    label = c("AOA = 0", "AOA = 1", "DI = Q3 +", "1.5 \u00d7 IQR")
  )
  text(
    x      = layout_x(label_df$x_px),
    y      = layout_y(label_df$y_px),
    labels = label_df$label,
    adj    = c(0, 0.5),
    cex    = 2.3,
    col    = annotation_colour,
    xpd    = NA
  )

  arrows(
    x0     = layout_x(287),
    y0     = layout_y(zero_px + 2),
    x1     = layout_x(357),
    y1     = layout_y(782),
    length = 0.09,
    lwd    = 2.5,
    col    = annotation_colour,
    xpd    = NA
  )
  text(
    x      = layout_x(343.5),
    y      = layout_y(803),
    labels = "No dissimilarity (DI = 0)",
    cex    = 2.3,
    col    = annotation_colour,
    xpd    = NA
  )
}

# Twice the published pixel size; 203 dpi is 72 dpi times 1.41 times 2, which
# keeps the original point sizes and cex values in proportion.
save_png(
  "fig03_aoa_illustration.png",
  width  = 2 * LAYOUT_WIDTH,
  height = 2 * LAYOUT_HEIGHT,
  res    = 203,
  draw   = draw_figure
)

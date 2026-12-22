#!/usr/bin/env Rscript
# Script: fig12_hdas_comparison.R
# Objective: Reproduce Fig. 12 of Yu et al. (2025): interpolated HDAS soil moisture at 100 m and the RF and XGB predictions of the CV and CC models on 2 and 4 October 2019 and 8 and 10 March 2021, with the HDAS footprint and scatterplots of predicted against HDAS soil moisture (fits and sample sizes).
# Author: Yi Yu (with assistance from Codex and Claude)
# Created: 2026-04-06
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig12_hdas_and_predicted_sm.tif
# Outputs: scripts/figures/outputs/fig12_hdas_comparison.png
# Usage: Rscript scripts/figures/fig12_hdas_comparison.R
# Dependencies: R packages terra
# Plotting adapted from the original analysis code: 0_code/9_figures_additional_rf.R and 0_code/archive/9_figures_additional_xgb.R (processing archive).

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Device and grid geometry in pixels. The 4 x 7 panel grid keeps the 600
# pixel panels of the two original 2400 x 2400 PNGs (RF and XGB), so that the
# original text sizes, symbol sizes and line widths apply unchanged; the
# strips around it hold the labels and the colour bar added in PowerPoint.
PANEL_SIZE    <- 600
LEFT_STRIP    <- 55
RIGHT_STRIP   <- 60
TOP_STRIP     <- 55
BOTTOM_STRIP  <- 145
DEVICE_WIDTH  <- LEFT_STRIP + 7 * PANEL_SIZE + RIGHT_STRIP
DEVICE_HEIGHT <- TOP_STRIP + 4 * PANEL_SIZE + BOTTOM_STRIP

# Original base text size (layout() with four rows sets cex = 0.66) and the
# original panel margins in lines.
BASE_CEX    <- 0.66
PANEL_MAR   <- c(0.5, 3, 2, 2)
LINE_PIXELS <- BASE_CEX * 0.2 * 72

# SMcolours ramp of the original graphics helper, on 0-0.5 m3/m3.
SM_COLOURS <- grDevices::colorRampPalette(
  c("white", "peru", "orange", "yellow", "forestgreen", "deepskyblue", "navy", "black")
)(64)
SM_LIMITS  <- c(0, 0.5)

# NEJM colours with 70% opacity, as in the original code: red and blue for
# RF (CV, CC), purple and slate for XGB (CV, CC).
SCATTER_COLOURS <- list(
  rf  = grDevices::adjustcolor(NEJM_COLOURS[c("red", "blue")], alpha.f = 0.7),
  xgb = grDevices::adjustcolor(NEJM_COLOURS[c("purple", "slate")], alpha.f = 0.7)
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

# Place the next panel of the grid (row and column counted from 1). Panels
# of the last row extend into the bottom strip, with a wider bottom margin,
# so that the x-axis labels of the scatterplots stay inside the figure
# region while the plot region keeps the size of the other rows.
set_panel <- function(row_index, column_index, last_row = FALSE) {
  panel_left <- LEFT_STRIP + (column_index - 1) * PANEL_SIZE
  panel_top  <- TOP_STRIP + (row_index - 1) * PANEL_SIZE
  extra      <- ifelse(last_row, BOTTOM_STRIP, 0)
  panel_mar  <- PANEL_MAR + c(extra / LINE_PIXELS, 0, 0, 0)

  set_region(
    panel_left, panel_left + PANEL_SIZE, panel_top, panel_top + PANEL_SIZE + extra,
    mar = panel_mar,
    cex = BASE_CEX
  )
}

# Draw a text label in a box given in device pixels; cex is absolute here.
draw_label <- function(text, left, right, top, bottom, srt = 0, cex = 4.9) {
  set_region(left, right, top, bottom)
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i")
  text(0.5, 0.5, labels = text, srt = srt, cex = cex, xpd = NA)
}

# Draw a soil moisture map with its geographic aspect (terra::image() in the
# original code), optionally with the HDAS footprint outlined.
draw_sm_map <- function(sm_layer, footprint = NULL) {
  terra::image(sm_layer, col = SM_COLOURS, zlim = SM_LIMITS, xaxt = "n", yaxt = "n", xlab = "", ylab = "")

  if (!is.null(footprint)) {
    terra::plot(footprint, add = TRUE, lwd = 8)
  }
}

# Format a fitted line as printed on the figure, for example y = 0.3x + 0.1.
format_fit <- function(fit) {
  paste0("y = ", round(stats::coef(fit)[2], 2), "x + ", round(stats::coef(fit)[1], 2))
}

# Draw the scatterplot of the CV (squares) and CC (circles) predictions
# against HDAS soil moisture, with the 1:1 line, the least-squares fits over
# the HDAS range and the sample size. As in the original code, cells where
# the CV prediction differs from HDAS by more than 0.25 m3/m3 are dropped.
draw_scatter <- function(hdas_values, cv_values, cc_values, colours, last_row) {
  pair_df   <- data.frame(hdas = hdas_values, cv = cv_values, cc = cc_values)
  drop_rows <- which(abs(pair_df$cv - pair_df$hdas) > 0.25)

  if (length(drop_rows) > 0) {
    pair_df <- pair_df[-drop_rows, ]
  }

  pair_df <- stats::na.omit(pair_df)
  fits    <- list(cv = stats::lm(cv ~ hdas, data = pair_df), cc = stats::lm(cc ~ hdas, data = pair_df))
  x_range <- range(pair_df$hdas)

  plot(
    pair_df$hdas, pair_df$cv,
    col      = colours[1],
    pch      = 15,
    cex      = 4,
    xlim     = SM_LIMITS,
    ylim     = SM_LIMITS,
    xaxt     = "n",
    cex.axis = 5,
    xlab     = "",
    ylab     = ""
  )
  abline(a = 0, b = 1, lty = "dashed")
  points(pair_df$hdas, pair_df$cc, col = colours[2], pch = 16, cex = 4)

  # Fitted lines drawn over the HDAS range only (plotrix::ablineclip() in
  # the original code).
  for (fit_index in seq_along(fits)) {
    fit_coef <- stats::coef(fits[[fit_index]])
    segments(
      x_range[1], fit_coef[1] + fit_coef[2] * x_range[1],
      x_range[2], fit_coef[1] + fit_coef[2] * x_range[2],
      col = colours[fit_index],
      lwd = 6,
      lty = 2
    )
  }

  # Three single-line legends at fixed positions, as in the original code.
  legend_text <- c(
    paste0("CV: ", format_fit(fits$cv)),
    paste0("CC: ", format_fit(fits$cc)),
    paste0("N = ", nrow(pair_df))
  )
  legend(x = -0.03, y = 0.52, legend = legend_text[1], pch = 15, col = colours[1], bty = "n", cex = 4.5)
  legend(x = -0.03, y = 0.48, legend = legend_text[2], pch = 16, col = colours[2], bty = "n", cex = 4.5)
  legend(x = -0.03, y = 0.44, legend = legend_text[3], bty = "n", cex = 4.5)

  # The paper labels the x axis under the last row only, without ticks; the
  # labels are set a little below the axis (mgp) so that the large digits
  # clear the frame.
  if (last_row) {
    axis(
      1,
      at       = seq(0, 0.5, by = 0.1),
      labels   = format(seq(0, 0.5, by = 0.1), nsmall = 1),
      tick     = FALSE,
      cex.axis = 5,
      mgp      = c(3, 3.1, 0)
    )
  }
}

# Draw the horizontal soil moisture colour bar with its labels and unit. As
# in the fields::image.plot() legend of the paper, each of the 64 colours is
# centred on one of 64 equally spaced values from 0 to 0.5, so the strip
# extends half a colour step beyond both limits.
draw_colour_bar <- function(left, right, top, bottom) {
  midpoints <- seq(SM_LIMITS[1], SM_LIMITS[2], length.out = length(SM_COLOURS))
  half_step <- (midpoints[2] - midpoints[1]) / 2
  bar_range <- SM_LIMITS + c(-half_step, half_step)

  set_region(left, right, top, bottom)
  plot.new()
  plot.window(xlim = bar_range, ylim = c(0, 1), xaxs = "i", yaxs = "i")
  rect(midpoints - half_step, 0, midpoints + half_step, 1, col = SM_COLOURS, border = NA)
  box(lwd = 2)

  tick_at <- seq(0, 0.5, by = 0.1)
  axis(1, at = tick_at, labels = FALSE, tcl = -0.4, lwd = 0, lwd.ticks = 2)
  text(tick_at, -0.55, labels = format(tick_at, nsmall = 1), adj = c(0.5, 1), cex = 4.8, xpd = NA)
  text(0.5 + 0.025, -0.55, labels = "(m\u00b3/m\u00b3)", adj = c(0, 1), cex = 4.8, xpd = NA)
}

sm_stack     <- terra::rast(source_data_path("fig12_hdas_and_predicted_sm.tif"))
date_tags    <- sub("^hdas_", "", grep("^hdas_", names(sm_stack), value = TRUE))
date_values  <- as.Date(date_tags, format = "%Y%m%d")
column_names <- c("HDAS SM", "RF (CV)", "RF (CC)", "RF vs HDAS", "XGB (CV)", "XGB (CC)", "XGB vs HDAS")
model_names  <- c("rf", "xgb")

# Row labels such as "02 Oct 2019", with English month names whatever the
# locale of the session.
date_labels <- paste(
  format(date_values, "%d"),
  month.abb[as.integer(format(date_values, "%m"))],
  format(date_values, "%Y")
)

draw_figure <- function() {
  plot.new()

  for (column_index in seq_along(column_names)) {
    column_left <- LEFT_STRIP + (column_index - 1) * PANEL_SIZE
    draw_label(column_names[column_index], column_left, column_left + PANEL_SIZE, 0, TOP_STRIP)
  }

  period_names <- c("Cross-validation period", "Test period")
  for (period_index in seq_along(period_names)) {
    period_top <- TOP_STRIP + (period_index - 1) * 2 * PANEL_SIZE
    draw_label(
      period_names[period_index],
      DEVICE_WIDTH - RIGHT_STRIP, DEVICE_WIDTH, period_top, period_top + 2 * PANEL_SIZE,
      srt = 90
    )
  }

  for (row_index in seq_along(date_tags)) {
    date_tag <- date_tags[row_index]
    last_row <- row_index == length(date_tags)
    row_top  <- TOP_STRIP + (row_index - 1) * PANEL_SIZE

    draw_label(date_labels[row_index], 0, LEFT_STRIP, row_top, row_top + PANEL_SIZE, srt = 90)

    hdas_layer <- sm_stack[[paste0("hdas_", date_tag)]]

    # HDAS footprint: the cells with HDAS soil moisture, dissolved into one
    # outline with its holes (terra::as.polygons() of the HDAS layer in the
    # original code). The published panels also show a few internal edges
    # inside the footprint, which the dissolve of current terra versions does
    # not produce.
    footprint <- terra::as.polygons(terra::ifel(is.na(hdas_layer), NA, 1), aggregate = TRUE)

    set_panel(row_index, 1, last_row)
    draw_sm_map(hdas_layer)

    # Columns 2-4 hold the RF maps and scatterplot, columns 5-7 the XGB ones.
    for (model_index in seq_along(model_names)) {
      model        <- model_names[model_index]
      first_column <- 2 + (model_index - 1) * 3
      cv_layer     <- sm_stack[[paste0(model, "_cv_", date_tag)]]
      cc_layer     <- sm_stack[[paste0(model, "_cc_", date_tag)]]

      set_panel(row_index, first_column, last_row)
      draw_sm_map(cv_layer, footprint)
      set_panel(row_index, first_column + 1, last_row)
      draw_sm_map(cc_layer, footprint)
      set_panel(row_index, first_column + 2, last_row)
      draw_scatter(
        terra::values(hdas_layer, mat = FALSE),
        terra::values(cv_layer, mat = FALSE),
        terra::values(cc_layer, mat = FALSE),
        SCATTER_COLOURS[[model]],
        last_row
      )
    }
  }

  # Colour bar under the first three columns.
  bar_top <- TOP_STRIP + 4 * PANEL_SIZE + 13
  draw_colour_bar(38, 1734, bar_top, bar_top + 45)
}

save_png(
  "fig12_hdas_comparison.png",
  width  = DEVICE_WIDTH,
  height = DEVICE_HEIGHT,
  draw   = draw_figure
)

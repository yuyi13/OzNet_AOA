#!/usr/bin/env Rscript
# Script: fig13_time_series_cv_period.R
# Objective: Reproduce Fig. 13 of Yu et al. (2025): daily wetness predicted by the RF and XGB models (CV and CC) against the CosmOz and OzFlux records with rainfall in the cross-validation period (2016-2019), with the bias, ubRMSE and R of each prediction.
# Author: Yi Yu (with assistance from Codex and Claude)
# Created: 2026-04-06
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig13_fig14_cosmoz_ozflux_wetness.csv
# Outputs: scripts/figures/outputs/fig13_time_series_cv_period.png
# Usage: Rscript scripts/figures/fig13_time_series_cv_period.R
# Dependencies: base R
# Plotting adapted from the original analysis code: 0_code/9_figures_additional_rf.R (processing archive).

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Period shown in this figure.
PERIOD_START <- as.Date("2016-01-01")
PERIOD_END   <- as.Date("2019-12-31")
OUTPUT_NAME  <- "fig13_time_series_cv_period.png"

# Device geometry in pixels. The four 4000 x 800 panels keep the size of the
# original PNG, so that the original text sizes and line widths apply
# unchanged; the strips hold the axis titles added in PowerPoint.
PANEL_WIDTH   <- 4000
PANEL_HEIGHT  <- 800
LEFT_STRIP    <- 80
RIGHT_STRIP   <- 96
BOTTOM_STRIP  <- 60
DEVICE_WIDTH  <- LEFT_STRIP + PANEL_WIDTH + RIGHT_STRIP
DEVICE_HEIGHT <- 4 * PANEL_HEIGHT + BOTTOM_STRIP

# NEJM colours with 80% opacity, as in the original code: red and orange for
# RF (CV, CC), purple and yellow for XGB (CV, CC).
LINE_COLOURS <- list(
  rf  = grDevices::adjustcolor(NEJM_COLOURS[c("red", "orange")], alpha.f = 0.8),
  xgb = grDevices::adjustcolor(NEJM_COLOURS[c("purple", "yellow")], alpha.f = 0.8)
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
draw_label <- function(text, left, right, top, bottom, srt = 0, cex = 5.9) {
  set_region(left, right, top, bottom)
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i")
  text(0.5, 0.5, labels = text, srt = srt, cex = cex, xpd = NA)
}

# Bias, ubRMSE and R of one wetness prediction against the in situ wetness,
# formatted as printed on the figure.
format_metrics <- function(predicted, observed) {
  difference <- predicted - observed
  paste0(
    "Bias = ", round(mean(difference), 2),
    ", ubRMSE = ", round(stats::sd(difference), 2),
    ", R = ", round(stats::cor(predicted, observed), 2)
  )
}

# Draw one panel: rainfall bars on the right axis, the CV and CC wetness of
# one model and the in situ wetness on the left axis, the panel label and the
# metrics. Metrics use the days on which every series of the site exists, as
# in the original code.
draw_panel <- function(site_df, model, panel_label, show_key) {
  time_values <- as.POSIXct(site_df$date, tz = "UTC")
  rain_values <- site_df$rain_mm
  cv_column   <- paste0(model, "_cv_wetness")
  cc_column   <- paste0(model, "_cc_wetness")
  colours     <- LINE_COLOURS[[model]]

  # Days without rain are left out of the bar chart.
  rain_values[rain_values == 0] <- NA
  plot(
    time_values, rain_values,
    type = "h",
    axes = FALSE,
    col  = "lightgrey",
    lwd  = 6,
    xlab = "",
    ylab = ""
  )
  axis(4, at = pretty(range(rain_values, na.rm = TRUE)), cex.axis = 2.5)

  par(new = TRUE)
  plot(
    time_values, site_df[[cv_column]],
    type = "l",
    col  = colours[1],
    lwd  = 6,
    ylim = c(0, 1.1),
    xaxt = "n",
    yaxt = "n",
    xlab = "",
    ylab = ""
  )
  lines(time_values, site_df[[cc_column]], col = colours[2], lwd = 6)
  lines(time_values, site_df$insitu_wetness, lwd = 6)

  # Yearly ticks labelled with the year, as in the paper (recent R versions
  # would choose half-yearly ticks for the two-year test period).
  year_starts <- seq(
    as.POSIXct(paste0(format(PERIOD_START, "%Y"), "-01-01"), tz = "UTC"),
    as.POSIXct(paste0(as.integer(format(PERIOD_END, "%Y")) + 1, "-01-01"), tz = "UTC"),
    by = "year"
  )
  axis.POSIXct(1, at = year_starts, format = "%Y", cex.axis = 2.5)

  # Ticks every 0.2 with labels every 0.4: the original axis dropped every
  # other label because they overlapped at this text size.
  axis(2, at = seq(0, 1, by = 0.2), labels = FALSE)
  axis(
    2,
    at       = seq(0, 0.8, by = 0.4),
    labels   = format(seq(0, 0.8, by = 0.4), nsmall = 1),
    tick     = FALSE,
    cex.axis = 2.5
  )

  legend("topleft", legend = panel_label, bty = "n", cex = 2.5)

  metric_columns <- c("insitu_wetness", "rf_cv_wetness", "rf_cc_wetness", "xgb_cv_wetness", "xgb_cc_wetness")
  metric_df      <- site_df[stats::complete.cases(site_df[, metric_columns]), ]
  legend(
    "top",
    legend = c(
      paste0("Cross-validation: ", format_metrics(metric_df[[cv_column]], metric_df$insitu_wetness)),
      paste0("Cross-cluster: ", format_metrics(metric_df[[cc_column]], metric_df$insitu_wetness))
    ),
    pch    = 15,
    col    = colours,
    bty    = "n",
    cex    = 2.5
  )

  # Key to the in situ line and the rainfall bars (last panel only).
  if (show_key) {
    legend(
      "topright",
      legend     = c("In-situ", "Rainfall"),
      pch        = 15,
      col        = c("black", "lightgrey"),
      bty        = "n",
      cex        = 2.5,
      horiz      = TRUE,
      text.width = c(strwidth("In-situ", cex = 2.5) * 1.6, strwidth("Rainfall", cex = 2.5))
    )
  }
}

# Daily series of both sites, restricted to the period of this figure.
series_df <- utils::read.csv(source_data_path("fig13_fig14_cosmoz_ozflux_wetness.csv"))
in_period <- as.Date(series_df$date) >= PERIOD_START & as.Date(series_df$date) <= PERIOD_END
series_df <- series_df[in_period, ]

panel_specs <- data.frame(
  network = c("CosmOz", "CosmOz", "OzFlux", "OzFlux"),
  model   = c("rf", "xgb", "rf", "xgb"),
  label   = c("(a) CosmOz (RF)", "(b) CosmOz (XGB)", "(c) OzFlux (RF)", "(d) OzFlux (XGB)")
)

draw_figure <- function() {
  plot.new()

  for (panel_index in seq_len(nrow(panel_specs))) {
    panel_top <- (panel_index - 1) * PANEL_HEIGHT
    site_df   <- series_df[series_df$network == panel_specs$network[panel_index], ]

    # Original panel margins and base text size (par(cex = 2)).
    set_region(
      LEFT_STRIP, LEFT_STRIP + PANEL_WIDTH, panel_top, panel_top + PANEL_HEIGHT,
      mar = c(2.5, 3, 0.5, 2.5),
      cex = 2
    )
    draw_panel(
      site_df,
      panel_specs$model[panel_index],
      panel_specs$label[panel_index],
      show_key = panel_index == nrow(panel_specs)
    )
  }

  # Axis titles shared by the four panels.
  draw_label("Normalised SM", 0, LEFT_STRIP, 0, 4 * PANEL_HEIGHT, srt = 90)
  draw_label("Rainfall (mm)", DEVICE_WIDTH - RIGHT_STRIP, DEVICE_WIDTH, 0, 4 * PANEL_HEIGHT, srt = 90)
  draw_label("Time", LEFT_STRIP, LEFT_STRIP + PANEL_WIDTH, 4 * PANEL_HEIGHT, DEVICE_HEIGHT)
}

save_png(OUTPUT_NAME, width = DEVICE_WIDTH, height = DEVICE_HEIGHT, draw = draw_figure)

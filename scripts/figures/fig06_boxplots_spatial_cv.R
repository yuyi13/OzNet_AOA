#!/usr/bin/env Rscript
# Script: fig06_boxplots_spatial_cv.R
# Objective: Reproduce Fig. 6 of Yu et al. (2025): boxplots of the site bias, ubRMSE and R of the fourfold spatial CV of RF and XGB (2016-2019).
# Author: Yi Yu (with assistance from Codex and Claude)
# Created: 2026-04-06
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig06_validation_spatial_cv.csv
# Outputs: scripts/figures/outputs/fig06_boxplots_spatial_cv.png
# Usage: Rscript scripts/figures/fig06_boxplots_spatial_cv.R
# Dependencies: base R
# Plotting adapted from the original analysis code: 0_code/9_figures_additional_rf.R (processing archive).

script_args <- commandArgs(trailingOnly = FALSE)
script_file <- sub("^--file=", "", grep("^--file=", script_args, value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Compute the three site metrics of the paper from the held-out records of one
# site: bias and ubRMSE are the mean and the standard deviation of the error
# (fitted minus observed), and R is the Pearson correlation.
compute_site_metrics <- function(observed, fitted) {
  keep   <- stats::complete.cases(observed, fitted)
  errors <- fitted[keep] - observed[keep]

  c(
    bias   = mean(errors),
    ubrmse = stats::sd(errors),
    r      = stats::cor(fitted[keep], observed[keep])
  )
}

# Return one row of metrics per site for the fitted column of one model; each
# site belongs to exactly one CV fold, so its records are its held-out fold.
collect_site_metrics <- function(validation_df, fitted_column) {
  site_names <- unique(validation_df$site)
  metric_mat <- matrix(
    NA_real_,
    nrow     = length(site_names),
    ncol     = 3,
    dimnames = list(site_names, c("bias", "ubrmse", "r"))
  )

  for (site_index in seq_along(site_names)) {
    site_rows                <- validation_df$site == site_names[site_index]
    metric_mat[site_index, ] <- compute_site_metrics(
      observed = validation_df$observed_sm[site_rows],
      fitted   = validation_df[[fitted_column]][site_rows]
    )
  }

  metric_mat
}

# Draw one boxplot panel in the style of the original plotting code: boxes and
# site dots in the 70% NEJM colours, a dashed zero line for bias and the
# medians (rounded to two decimals) printed at the lower axis limit.
draw_metric_panel <- function(metric_df, y_limits, panel_title, panel_tag, box_colours, zero_line = FALSE) {
  boxplot(metric_df, col = box_colours, xaxt = "n", ylim = y_limits, cex.axis = 3.5)

  if (zero_line) {
    abline(h = 0, lty = "dashed")
  }

  stripchart(metric_df, vertical = TRUE, add = TRUE, pch = 19, cex = 3.5, col = box_colours)

  # format() pads the medians of one panel to a common width, which gives the
  # published "Median:  0.00" beside "Median: -0.01".
  median_values <- vapply(metric_df, stats::median, numeric(1), na.rm = TRUE)
  median_labels <- paste0("Median: ", format(round(median_values, 2), nsmall = 2))
  text(seq_along(median_values), y_limits[1], labels = median_labels, cex = 3)

  # Title with units above the panel, model names below it and the panel tag
  # in the upper left corner, as added to the published figure.
  plot_limits <- par("usr")
  mtext(panel_title, side = 3, line = 0.45, cex = 2.25)
  mtext(colnames(metric_df), side = 1, at = seq_along(median_values), line = 2.35, cex = 2.4)
  text(
    x      = plot_limits[1] + 0.065 * diff(plot_limits[1:2]),
    y      = plot_limits[4] - 0.045 * diff(plot_limits[3:4]),
    labels = paste0("(", panel_tag, ")"),
    adj    = c(0, 0.5),
    cex    = 3.85
  )
}

validation_df <- read.csv(source_data_path("fig06_validation_spatial_cv.csv"))

rf_metrics  <- collect_site_metrics(validation_df, "rf_fitted_sm")
xgb_metrics <- collect_site_metrics(validation_df, "xgb_fitted_sm")

# RF in NEJM red and XGB in NEJM purple, both at 70% opacity as in the
# original code (ggsci::pal_nejm(alpha = 0.7), colours 1 and 5).
model_colours <- grDevices::adjustcolor(NEJM_COLOURS[c("red", "purple")], alpha.f = 0.7)

# One panel per metric, with the axis limits of the published figure; the unit
# uses the superscript-three character (U+00B3), as in the published titles.
panel_specs <- list(
  list(
    metric    = "bias",
    y_limits  = c(-0.1, 0.1),
    tag       = "a",
    zero_line = TRUE,
    title     = "Bias (m\u00b3/m\u00b3)"
  ),
  list(
    metric    = "ubrmse",
    y_limits  = c(0, 0.15),
    tag       = "b",
    zero_line = FALSE,
    title     = "ubRMSE (m\u00b3/m\u00b3)"
  ),
  list(
    metric    = "r",
    y_limits  = c(0.3, 1),
    tag       = "c",
    zero_line = FALSE,
    title     = "R"
  )
)

# The published panels are the original 1200 x 600 px plot enlarged 1.766
# times; a resolution of 127 dpi keeps the original point sizes and cex values.
draw_figure <- function() {
  layout(matrix(seq_len(3), nrow = 1))
  par(mai = c(55, 61, 55, 27.7) / 127)

  for (panel in panel_specs) {
    metric_df <- data.frame(
      RF  = rf_metrics[, panel$metric],
      XGB = xgb_metrics[, panel$metric]
    )
    draw_metric_panel(
      metric_df   = metric_df,
      y_limits    = panel$y_limits,
      panel_title = panel$title,
      panel_tag   = panel$tag,
      box_colours = model_colours,
      zero_line   = panel$zero_line
    )
  }
}

# Write the figure at the published pixel size.
save_png(
  "fig06_boxplots_spatial_cv.png",
  width  = 2084,
  height = 1102,
  res    = 127,
  draw   = draw_figure
)

#!/usr/bin/env Rscript
# Script: fig07_boxplots_cross_cluster_validation.R
# Objective: Reproduce Fig. 7 of Yu et al. (2025): boxplots of the site bias, ubRMSE and R of the cross-cluster (CC) validation of RF and XGB (2016-2019).
# Author: Yi Yu (with assistance from Codex and Claude)
# Created: 2026-04-06
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig07_validation_cross_cluster.csv
# Outputs: scripts/figures/outputs/fig07_boxplots_cross_cluster_validation.png
# Usage: Rscript scripts/figures/fig07_boxplots_cross_cluster_validation.R
# Dependencies: base R
# Plotting adapted from the original analysis code: 0_code/9_figures_additional_rf.R and 0_code/archive/9_figures_additional_xgb.R (processing archive).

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

# Return one row of metrics per site, with its test group, for the fitted
# column of one model.
collect_site_metrics <- function(validation_df, fitted_column) {
  site_names <- unique(validation_df$site)
  metric_df  <- data.frame(
    site       = site_names,
    test_group = validation_df$test_group[match(site_names, validation_df$site)],
    bias       = NA_real_,
    ubrmse     = NA_real_,
    r          = NA_real_
  )

  for (site_index in seq_along(site_names)) {
    site_rows <- validation_df$site == site_names[site_index]
    metric_df[site_index, c("bias", "ubrmse", "r")] <- compute_site_metrics(
      observed = validation_df$observed_sm[site_rows],
      fitted   = validation_df[[fitted_column]][site_rows]
    )
  }

  metric_df
}

# Draw one boxplot panel in the style of the original plotting code: boxes and
# site dots in the 70% NEJM colours, a dashed zero line for bias and the
# medians (rounded to two decimals) printed at the lower axis limit.
draw_metric_panel <- function(metric_values, y_limits, panel_tag, box_colours, zero_line = FALSE) {
  boxplot(metric_values, col = box_colours, xaxt = "n", ylim = y_limits, cex.axis = 3.5)

  if (zero_line) {
    abline(h = 0, lty = "dashed")
  }

  stripchart(metric_values, vertical = TRUE, add = TRUE, pch = 19, cex = 3.5, col = box_colours)

  # format() pads the medians of one panel to a common width, which gives the
  # published "Median:  0.05" beside "Median: -0.02".
  median_values <- vapply(metric_values, stats::median, numeric(1), na.rm = TRUE)
  median_labels <- paste0("Median: ", format(round(median_values, 2), nsmall = 2))
  text(seq_along(median_values), y_limits[1], labels = median_labels, cex = 3)

  plot_limits <- par("usr")
  text(
    x      = plot_limits[1] + 0.066 * diff(plot_limits[1:2]),
    y      = plot_limits[4] - 0.072 * diff(plot_limits[3:4]),
    labels = paste0("(", panel_tag, ")"),
    adj    = c(0, 0.5),
    cex    = 4.6
  )
}

validation_df <- read.csv(source_data_path("fig07_validation_cross_cluster.csv"))

model_metrics <- list(
  RF  = collect_site_metrics(validation_df, "rf_fitted_sm"),
  XGB = collect_site_metrics(validation_df, "xgb_fitted_sm")
)

# The original plotting code set one cluster A correlation to NA in each model
# (RF: cor_df$clusterA[9], site ya7b; XGB: cor_df$clusterA[8], site ya7a), and
# the published panels (c) and (f) show these exclusions: no RF dot at R = 0.50
# and an XGB cluster A median of 0.70 instead of 0.69. Bias and ubRMSE keep all
# sites. Set this list to NULL to plot the correlations of all sites.
excluded_r_sites <- list(RF = "ya7b", XGB = "ya7a")

# Group order and box colours of the published figure: RF in NEJM blue,
# orange and green, XGB in NEJM slate, yellow and pink, all at 70% opacity
# (ggsci::pal_nejm(alpha = 0.7), colours 2 to 4 and 6 to 8).
group_order   <- c("cluster_A", "cluster_B", "remaining_sites")
model_colours <- list(
  RF  = grDevices::adjustcolor(NEJM_COLOURS[c("blue", "orange", "green")], alpha.f = 0.7),
  XGB = grDevices::adjustcolor(NEJM_COLOURS[c("slate", "yellow", "pink")], alpha.f = 0.7)
)

# One column per metric, with the axis limits of the published figure; the unit
# uses the superscript-three character (U+00B3), as in the published titles.
metric_specs <- data.frame(
  metric    = c("bias", "ubrmse", "r"),
  title     = c("Bias (m\u00b3/m\u00b3)", "ubRMSE (m\u00b3/m\u00b3)", "R"),
  y_min     = c(-0.1, 0.03, 0.3),
  y_max     = c(0.15, 0.15, 0.85),
  zero_line = c(TRUE, FALSE, FALSE)
)

# Split the site values of one metric into the three test groups, dropping the
# correlations excluded in the published figure.
split_metric <- function(metric_df, metric_name, model_name) {
  values <- metric_df[[metric_name]]

  if (metric_name == "r" && !is.null(excluded_r_sites[[model_name]])) {
    values[metric_df$site %in% excluded_r_sites[[model_name]]] <- NA
  }

  split(values, factor(metric_df$test_group, levels = group_order))
}

# The published rows are the original 1650 x 600 px plots enlarged 1.252
# times; a resolution of 90 dpi keeps the original point sizes and cex values.
# Outer margins hold the column titles, the row names and the group names.
draw_figure <- function() {
  layout(matrix(seq_len(6), nrow = 2, byrow = TRUE))
  par(
    mai = c(24.4, 47, 23.2, 17) / 90,
    omi = c(52.6, 39, 25.8, 0) / 90
  )

  panel_tags <- matrix(letters[seq_len(6)], nrow = 2, byrow = TRUE, dimnames = list(names(model_metrics), NULL))

  for (model_name in names(model_metrics)) {
    for (metric_index in seq_len(nrow(metric_specs))) {
      draw_metric_panel(
        metric_values = split_metric(model_metrics[[model_name]], metric_specs$metric[metric_index], model_name),
        y_limits      = c(metric_specs$y_min[metric_index], metric_specs$y_max[metric_index]),
        panel_tag     = panel_tags[model_name, metric_index],
        box_colours   = model_colours[[model_name]],
        zero_line     = metric_specs$zero_line[metric_index]
      )

      # Column titles above the RF row, model names left of the first column
      # and group names below the XGB row, as added to the published figure.
      # These labels reach into the outer margins, so clipping is switched
      # off for them only (the site dots stay clipped to the panels).
      old_par <- par(xpd = NA)
      if (model_name == "RF") {
        mtext(metric_specs$title[metric_index], side = 3, line = 0.85, cex = 2.75)
      }
      if (metric_index == 1) {
        mtext(model_name, side = 2, line = 3.7, cex = 3)
      }
      if (model_name == "XGB") {
        mtext(c("Cluster A", "Cluster B", "Remaining"), side = 1, at = seq_len(3), line = 1.7, cex = 2.2)
        mtext("4 sites", side = 1, at = 3, line = 5.1, cex = 2.2)
      }
      par(old_par)
    }
  }
}

# Write the figure at the published pixel size.
save_png(
  "fig07_boxplots_cross_cluster_validation.png",
  width  = 2083,
  height = 1580,
  res    = 90,
  draw   = draw_figure
)

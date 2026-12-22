#!/usr/bin/env Rscript
# Script: fig08_shap_violin_plots.R
# Objective: Reproduce Fig. 8 of Yu et al. (2025): violin (beeswarm) plots of the SHAP values of the six most important predictors of RF and XGB (2016-2019) for all sites, cluster A and cluster B.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-21
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig08_shap_values.csv, scripts/figures/source_data/fig08_shap_feature_values.csv, scripts/figures/source_data/fig08_shap_importance.csv
# Outputs: scripts/figures/outputs/fig08_shap_violin_plots.png
# Usage: Rscript scripts/figures/fig08_shap_violin_plots.R
# Dependencies: R packages shapviz, ggplot2, patchwork, viridisLite
# Plotting adapted from the original analysis code: 0_code/3_shapviz.R (processing archive).
#
# Note on the RF row: the published RF panels came from H2O random forests that
# 0_code/3_shapviz.R trained for the plot and never saved. Panels (a)-(c) here
# show the archived Kernel SHAP values of the RF model of the fourfold spatial
# CV (one model for all sites, shown for all records and for the records of the
# cluster A and B sites), so their predictor order differs from the published
# panels. The XGB panels (d)-(f) reproduce the published values.

script_args <- commandArgs(trailingOnly = FALSE)
script_file <- sub("^--file=", "", grep("^--file=", script_args, value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Predictor names of the published figure, as plotmath (S_rad with subscript).
FEATURE_LABELS <- c(
  albedo_100m = "Albedo",
  vpd         = "VPD",
  ndvi_100m   = "NDVI",
  et_100m     = "ET",
  lst_100m    = "LST",
  dem         = "DEM",
  srad        = "S[rad]",
  tavg        = "T[avg]",
  rain        = "Rain",
  silt        = "Silt",
  clay        = "Clay",
  sand        = "Sand",
  awc         = "AWC"
)

# Colour scale of shapviz::sv_importance(): feature values scaled to 0-1 within
# each panel and drawn with the inferno palette from 0.25 (low, purple) to 0.85
# (high, yellow).
INFERNO_BEGIN <- 0.25
INFERNO_END   <- 0.85

shap_df       <- read.csv(source_data_path("fig08_shap_values.csv"))
feature_df    <- read.csv(source_data_path("fig08_shap_feature_values.csv"))
importance_df <- read.csv(source_data_path("fig08_shap_importance.csv"))

# Column titles over the upper row and row titles left of the first column;
# NA leaves no title (and no space for one).
panel_info <- data.frame(
  panel     = c("a", "b", "c", "d", "e", "f"),
  title     = c("All sites", "Cluster A", "Cluster B", NA, NA, NA),
  row_title = c("Top 6 predictors (RF)", NA, NA, "Top 6 predictors (XGB)", NA, NA),
  x_title   = c(NA, NA, NA, NA, "Contribution", NA),
  top_row   = rep(c(TRUE, FALSE), each = 3),
  column    = rep(seq_len(3), times = 2)
)

shap_columns <- setdiff(names(shap_df), c("panel", "model", "sites", "record_id"))

# Return NULL for a missing title, so that ggplot2 reserves no space for it.
title_or_null <- function(title_text) {
  if (is.na(title_text)) {
    return(NULL)
  }
  title_text
}

# Build one beeswarm panel with shapviz, as in the original code
# (sv_importance(kind = "beeswarm", max_display = 6), x limited to -0.1-0.2),
# with the titles, labels and panel tag of the published figure.
build_panel <- function(panel_row) {
  panel_id <- panel_info$panel[panel_row]
  panel_df <- shap_df[shap_df$panel == panel_id, ]

  # The six plotted features of the panel are the non-empty SHAP columns.
  feature_cols   <- shap_columns[colSums(!is.na(panel_df[shap_columns])) > 0]
  shap_mat       <- as.matrix(panel_df[feature_cols])
  feature_values <- feature_df[match(panel_df$record_id, feature_df$record_id), feature_cols]

  # The order by mean absolute SHAP value must agree with the importance
  # ranking of the extraction step (computed before rounding).
  plot_order     <- names(sort(colMeans(abs(shap_mat)), decreasing = TRUE))
  expected_order <- importance_df$feature[importance_df$panel == panel_id][seq_len(6)]
  stopifnot(identical(plot_order, expected_order))

  # Panels of the last column leave no gap before the colour key.
  right_margin <- ifelse(panel_info$column[panel_row] == 3, 2, 44)

  shap_object <- shapviz::shapviz(shap_mat, X = feature_values)
  panel_plot  <- shapviz::sv_importance(
    shap_object,
    kind            = "beeswarm",
    max_display     = 6,
    viridis_args    = list(begin = INFERNO_BEGIN, end = INFERNO_END, option = "inferno"),
    color_bar_title = NULL
  )

  panel_plot <- panel_plot +
    ggplot2::coord_cartesian(xlim = c(-0.1, 0.2)) +
    ggplot2::scale_y_discrete(labels = function(breaks) parse(text = FEATURE_LABELS[breaks])) +
    ggplot2::annotate(
      "text",
      x     = -0.097,
      y     = 6.31,
      label = paste0("(", panel_id, ")"),
      hjust = 0,
      size  = 30 / ggplot2::.pt
    ) +
    ggplot2::labs(
      title = title_or_null(panel_info$title[panel_row]),
      x     = title_or_null(panel_info$x_title[panel_row]),
      y     = title_or_null(panel_info$row_title[panel_row])
    ) +
    ggplot2::theme(
      plot.title      = ggplot2::element_text(size = 29, hjust = 0.5, margin = ggplot2::margin(b = 6)),
      axis.text.y     = ggplot2::element_text(size = 26, colour = "black"),
      axis.text.x     = ggplot2::element_text(size = 25),
      axis.title.y    = ggplot2::element_text(size = 30, margin = ggplot2::margin(r = 14)),
      axis.title.x    = ggplot2::element_text(size = 30, margin = ggplot2::margin(t = 8)),
      legend.position = "none",
      plot.margin     = ggplot2::margin(t = 2, r = right_margin, b = 2, l = 22)
    )

  # Only the lower row carries x-axis tick labels, so that the two rows almost
  # touch, as in the published figure.
  if (panel_info$top_row[panel_row]) {
    panel_plot <- panel_plot +
      ggplot2::theme(
        axis.text.x         = ggplot2::element_blank(),
        axis.ticks.x        = ggplot2::element_blank(),
        axis.ticks.length.x = grid::unit(0, "pt")
      )
  }

  panel_plot
}

# Colour key at the right of the figure, at the size and position of the
# published key: the inferno ramp of the panels with low feature values
# (purple) at the bottom and high values (yellow) at the top. The published key,
# added in PowerPoint, marks purple as High and yellow as Low, which reverses
# the colours that shapviz draws (high VPD, for example, is yellow and lowers
# the predicted soil moisture); this key follows the drawn colours.
build_colour_key <- function() {
  key_df <- data.frame(
    y          = seq(0.275, 0.728, length.out = 256),
    fill_value = seq(0, 1, length.out = 256)
  )

  ggplot2::ggplot(key_df) +
    ggplot2::geom_tile(
      ggplot2::aes(x = 0, y = y, fill = fill_value),
      width  = 0.32,
      height = diff(key_df$y[1:2]) * 1.01
    ) +
    ggplot2::scale_fill_gradientn(
      colours = viridisLite::inferno(256, begin = INFERNO_BEGIN, end = INFERNO_END),
      guide   = "none"
    ) +
    ggplot2::annotate("text", x = 0, y = 0.755, label = "High", size = 25 / ggplot2::.pt) +
    ggplot2::annotate("text", x = 0, y = 0.248, label = "Low", size = 25 / ggplot2::.pt) +
    ggplot2::annotate("text", x = 0.55, y = 0.517, label = "Feature value", angle = 90, size = 30 / ggplot2::.pt) +
    ggplot2::scale_x_continuous(limits = c(-0.6, 0.8), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::theme_void()
}

panel_plots <- vector("list", nrow(panel_info))
for (panel_row in seq_len(nrow(panel_info))) {
  panel_plots[[panel_row]] <- build_panel(panel_row)
}
names(panel_plots) <- LETTERS[seq_along(panel_plots)]

figure_plot <- patchwork::wrap_plots(
  c(panel_plots, list(G = build_colour_key())),
  design  = "ABCG\nDEFG",
  widths  = c(1, 1, 1, 0.168)
)

draw_figure <- function() {
  print(figure_plot)
}

# Write the figure; sizes are in pixels at 72 dpi.
save_png(
  "fig08_shap_violin_plots.png",
  width  = 1962,
  height = 1256,
  draw   = draw_figure
)

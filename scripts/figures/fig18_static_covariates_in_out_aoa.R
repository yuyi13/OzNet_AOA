#!/usr/bin/env Rscript
# Script: fig18_static_covariates_in_out_aoa.R
# Objective: Reproduce Fig. 18 of Yu et al. (2025): violin plots of the normalised DEM, normalised AWC, clay, sand and the area equipped for irrigation (a) within and (b) outside the AOA of the RF model (CV) in the study area, with the medians in red.
# Author: Yi Yu (with assistance from Codex and Claude)
# Created: 2026-04-06
# Last updated: 2026-12-21
# Inputs: scripts/figures/source_data/fig18_static_covariates_binned.csv, fig18_static_covariates_summary.csv
# Outputs: scripts/figures/outputs/fig18_static_covariates_in_out_aoa.png
# Usage: Rscript scripts/figures/fig18_static_covariates_in_out_aoa.R
# Dependencies: R packages vioplot (with sm)
# Plotting adapted from the original analysis code: 0_code/9_figures_static_in_out_aoa.R (processing archive).

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Geometry in pixels. The two panels keep the original PNG (1400 x 600
# pixels at 72 dpi), so that the original text sizes apply unchanged; thin
# outer strips make room for the titles and the two-line label that were
# added for the paper.
FIGURE_WIDTH  <- 1400
FIGURE_HEIGHT <- 600
TOP_STRIP     <- 4
BOTTOM_STRIP  <- 8

# Text size of the titles and covariate labels added for the paper.
LABEL_CEX <- 2.3

# Violin colours of the original code: pals::coolwarm(6)[2] within the AOA
# and pals::coolwarm(6)[5] outside the AOA.
VIOLIN_COLOURS <- c(within = "#7B9DF7", outside = "#ED8467")

# Covariates in the order of the violins.
COVARIATES <- c("dem_norm", "awc_norm", "clay", "sand", "irrigation_area")

binned_table  <- read.csv(source_data_path("fig18_static_covariates_binned.csv"), stringsAsFactors = FALSE)
summary_table <- read.csv(source_data_path("fig18_static_covariates_summary.csv"), stringsAsFactors = FALSE)

# Rebuild the cell values of one covariate and AOA group from the counts of
# the 0.001-wide value bins (the violins are drawn from these values).
rebuild_values <- function(aoa_group, covariate) {
  bin_rows <- binned_table[binned_table$aoa_group == aoa_group & binned_table$covariate == covariate, ]
  rep(bin_rows$value, bin_rows$n_cells)
}

# Vertical position in user coordinates of a row of pixels counted from the
# top of the figure.
pixel_row_to_user <- function(pixel_row) {
  grconvertY(1 - pixel_row / (TOP_STRIP + FIGURE_HEIGHT + BOTTOM_STRIP), from = "ndc", to = "user")
}

# Covariate labels centred below the violins on the baselines of the
# published figure (pixel rows 575 and 607), with "norm" as a subscript and
# the irrigation label on two lines. Text is aligned on its bottom edge,
# which for the subscripted labels is the bottom of the subscript.
draw_covariate_labels <- function() {
  baseline        <- pixel_row_to_user(575)
  second_baseline <- pixel_row_to_user(607)
  subscript_base  <- pixel_row_to_user(581)

  text(1, subscript_base, labels = expression(DEM[norm]), adj = c(0.5, 0), cex = LABEL_CEX, xpd = NA)
  text(2, subscript_base, labels = expression(AWC[norm]), adj = c(0.5, 0), cex = LABEL_CEX, xpd = NA)
  text(c(3, 4, 5), baseline, labels = c("Clay", "Sand", "Irrigation"), adj = c(0.5, 0), cex = LABEL_CEX, xpd = NA)
  text(5, second_baseline, labels = "area", adj = c(0.5, 0), cex = LABEL_CEX, xpd = NA)
}

# One panel: violins of the five covariates, sample number, medians as red
# points and red labels, as in the original code; title and covariate
# labels as added for the paper.
plot_violin_panel <- function(aoa_group, panel_letter, title_text) {
  group_values <- lapply(COVARIATES, function(covariate) {
    rebuild_values(aoa_group, covariate)
  })
  group_stats <- summary_table[summary_table$aoa_group == aoa_group, ]
  medians     <- group_stats$median[match(COVARIATES, group_stats$covariate)]
  n_cells     <- group_stats$n_cells[group_stats$covariate == "dem_norm"]

  vioplot::vioplot(
    group_values,
    col      = VIOLIN_COLOURS[[aoa_group]],
    xaxt     = "n",
    cex.axis = 3,
    ylim     = c(-0.1, 1),
    names    = c("DEM", "AWC", "Clay", "Sand", "Irrigation area (%)")
  )

  legend(
    "topleft",
    legend = paste0("(", panel_letter, ") Sample number = ", formatC(n_cells, format = "d", big.mark = ",")),
    cex    = 2,
    bty    = "n"
  )
  points(seq_along(medians), medians, col = "red", pch = 19, cex = 2)
  text(seq_along(medians), -0.1, labels = format(round(medians, 2), nsmall = 2), col = "red", cex = 2.3)

  mtext(title_text, side = 3, line = 0.5, cex = LABEL_CEX)
  draw_covariate_labels()
}

draw_figure <- function() {
  par(omi = c(BOTTOM_STRIP, 0, TOP_STRIP, 0) / 72)
  layout(cbind(1, 2))
  par(mar = c(4, 3, 2, 2))

  plot_violin_panel("within", "a", "Within AOA")
  plot_violin_panel("outside", "b", "Outside AOA")
}

save_png(
  "fig18_static_covariates_in_out_aoa.png",
  width  = FIGURE_WIDTH,
  height = TOP_STRIP + FIGURE_HEIGHT + BOTTOM_STRIP,
  draw   = draw_figure
)

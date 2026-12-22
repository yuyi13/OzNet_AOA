#!/usr/bin/env Rscript
# Script: figure_utils.R
# Objective: Provide the shared paths, colours and PNG wrapper used by every OzNet_AOA figure script.
# Author: Yi Yu (with assistance from Codex and Claude)
# Created: 2026-04-06
# Last updated: 2026-12-21
# Inputs: None; the figure scripts source this file and read their own inputs from scripts/figures/source_data/.
# Outputs: Helper functions only; figures are written by save_png() into scripts/figures/outputs/.
# Usage: source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), "figure_utils.R"))
# Dependencies: base R

# Locate the folder of the running figure script, so that every path works
# whatever the working directory of the caller.
get_script_dir <- function() {
  args     <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)

  if (length(file_arg) == 0) {
    stop("Run the figure scripts with Rscript, for example: Rscript scripts/figures/fig06_boxplots_spatial_cv.R")
  }

  dirname(normalizePath(sub("^--file=", "", file_arg[1]), winslash = "/", mustWork = TRUE))
}

# Return the repository root, two levels above scripts/figures/.
get_repo_root <- function() {
  normalizePath(file.path(get_script_dir(), "..", ".."), winslash = "/", mustWork = TRUE)
}

# Return the path of a source data file and stop early with a clear message
# when it is missing, because a missing input is the most likely failure.
source_data_path <- function(...) {
  path <- file.path(get_script_dir(), "source_data", ...)

  if (!file.exists(path)) {
    stop("Missing source data file: ", path)
  }

  path
}

# Return the path of a bundled input in ancillary/ (station tables, site list,
# example rasters), checked in the same way as the source data.
ancillary_path <- function(...) {
  path <- file.path(get_repo_root(), "ancillary", ...)

  if (!file.exists(path)) {
    stop("Missing ancillary file: ", path)
  }

  path
}

# Return the output path of a figure; outputs/ is ignored by Git, so running a
# script never changes a tracked file.
output_path <- function(file_name) {
  output_dir <- file.path(get_script_dir(), "outputs")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  file.path(output_dir, file_name)
}

# Open a PNG device, run the drawing function and always close the device,
# even when drawing fails. Cairo is used where R has it, because it writes the
# exact sRGB colours of the palettes (the default Quartz device on macOS
# converts them to a display colour profile). Arial is the font of every
# figure; on Linux, fontconfig substitutes a metric-compatible font.
save_png <- function(file_name, width, height, draw, pointsize = 12, res = NA, family = "Arial") {
  path        <- output_path(file_name)
  bitmap_type <- ifelse(isTRUE(capabilities("cairo")), "cairo", getOption("bitmapType"))

  grDevices::png(
    filename  = path,
    width     = width,
    height    = height,
    pointsize = pointsize,
    res       = res,
    family    = family,
    type      = bitmap_type
  )
  on.exit(grDevices::dev.off(), add = TRUE)

  draw()
  message("Wrote ", path)
  invisible(path)
}

# NEJM palette (ggsci), the colour set of the published figures and of RECAP.
NEJM_COLOURS <- c(
  red    = "#BC3C29",
  blue   = "#0072B5",
  orange = "#E18727",
  green  = "#20854E",
  purple = "#7876B1",
  slate  = "#6F99AD",
  yellow = "#FFDC91",
  pink   = "#EE4C97"
)

# Extents (longitude and latitude) of the two OzNet clusters drawn as boxes on
# the maps of the study area.
CLUSTER_EXTENTS <- data.frame(
  cluster = c("A", "B"),
  xmin    = c(146.06, 146.25),
  xmax    = c(146.16, 146.35),
  ymin    = c(-34.77, -35.02),
  ymax    = c(-34.67, -34.92)
)

# Draw the two cluster boxes on the current map panel.
draw_cluster_boxes <- function(border = "black", lwd = 2) {
  for (box_index in seq_len(nrow(CLUSTER_EXTENTS))) {
    rect(
      xleft   = CLUSTER_EXTENTS$xmin[box_index],
      ybottom = CLUSTER_EXTENTS$ymin[box_index],
      xright  = CLUSTER_EXTENTS$xmax[box_index],
      ytop    = CLUSTER_EXTENTS$ymax[box_index],
      border  = border,
      lwd     = lwd
    )
  }
}

# Read the OzNet site list bundled in ancillary/.
read_oznet_sites <- function() {
  read.csv(ancillary_path("OzNet_study_sites.csv"))
}

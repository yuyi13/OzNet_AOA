#!/usr/bin/env Rscript
# Script: step1.1_process_CMRSET_ET.R
# Objective: Project monthly CMRSET Landsat ET tiles to the 100 m OzNet study grid used in the experiments.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-04-06
# Last updated: 2026-12-22
# Inputs: Monthly CMRSET Landsat ET (version 2.2) rasters on CSIRO internal storage under /datasets/work/d61-af-soilmoisture/work/TERN_Landscape_Grids/.
# Outputs: Monthly ET rasters in /datasets/work/d61-af-soilmoisture/work/model_averaging/CMRSET_ET/.
# Usage: Rscript scripts/analysis/step1.1_process_CMRSET_ET.R
# Dependencies: R packages ncdf4, terra

# Reference only: the paths below point to CSIRO internal storage, where this step of
# Yu et al. (2025, IEEE TGRS) was run, so the script does not run elsewhere as written.

library(ncdf4)
library(terra)

# Every grid in this workflow uses geographic coordinates on the WGS84 datum.
proj_latlon <- "+proj=longlat +datum=WGS84"

# Folder of the CMRSET Landsat actual evapotranspiration (ETa) product, version 2.2, as
# distributed by TERN, and output folder for the 100 m monthly ET layers.
cmrset_root <- "/datasets/work/d61-af-soilmoisture/work/TERN_Landscape_Grids/CMRSET_Landsat_ET_v2.2/data.tern.org.au/landscapes/aet/v2_2"
output_root <- "/datasets/work/d61-af-soilmoisture/work/model_averaging/CMRSET_ET"

dir.create(output_root, recursive = TRUE, showWarnings = FALSE)

# Target grid: the 100 km by 100 km study area around Yanco (146.0-147.0 degrees E,
# 34.3-35.3 degrees S) at 0.001 degree, about 100 m, the grid shared by all predictors.
template_100m <- rast(
  xmin       = 146,
  xmax       = 147,
  ymin       = -35.3,
  ymax       = -34.3,
  resolution = 0.001,
  crs        = proj_latlon
)

# The archived workflow used a short monthly ET example period (March to May 2020). The later
# steps read monthly ET for every month from 2016 to 2021, which this period does not cover.
dates_of_interest <- seq(as.Date("2020-03-01"), as.Date("2020-05-01"), by = "month")

for (date_index in seq_along(dates_of_interest)) {
  # Index the vector so that date_value keeps the Date class; a for loop over a Date vector
  # yields plain numbers, which format() cannot read as dates.
  date_value <- dates_of_interest[date_index]

  # CMRSET files are organised by year and month, and each month is read from one tile of the
  # product, identified by the suffix 0000087552-0000131328 in the file name.
  input_file <- file.path(
    cmrset_root,
    format(date_value, "%Y"),
    format(date_value, "%Y_%m_01"),
    format(date_value, "CMRSET_LANDSAT_V2_2_%Y_%m_01_ETa_0000087552-0000131328.cog.tif")
  )

  # Resample the 30 m ET to the 100 m grid by nearest neighbour, so that each 100 m cell takes
  # the value of the 30 m pixel nearest its centre.
  et_raster <- rast(input_file)
  et_100m   <- project(et_raster, template_100m, method = "near")

  # Write one GeoTIFF per month, named by the first day of the month.
  writeRaster(
    et_100m,
    filename  = file.path(
      output_root,
      format(date_value, "CMRSET_Landsat_ET_%Y_%m_01.tif")
    ),
    overwrite = TRUE
  )
}

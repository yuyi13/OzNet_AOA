#!/usr/bin/env Rscript
# Script: step1.1_process_ANUClimate.R
# Objective: Resample daily ANUClimate forcing layers to the 100 m OzNet study grid using nearest-neighbour and bilinear interpolation.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-04-06
# Last updated: 2026-12-22
# Inputs: Monthly ANUClimate NetCDF files for tavg, vpd, srad, and rain.
# Outputs: Daily GeoTIFF layers in /datasets/work/d61-af-soilmoisture/work/model_averaging/ANUClim_yanco/.
# Usage: Rscript scripts/analysis/step1.1_process_ANUClimate.R
# Dependencies: R packages ncdf4, terra

# Reference only: the paths below point to CSIRO internal storage, where this step of
# Yu et al. (2025, IEEE TGRS) was run, so the script does not run elsewhere as written.

library(ncdf4)
library(terra)

# Every grid in this workflow uses geographic coordinates on the WGS84 datum.
proj_latlon <- "+proj=longlat +datum=WGS84"

# Folder of the ANUClimate version 2.0 monthly NetCDF files, and output folder for the daily
# 100 m layers.
anuclimate_root <- "/datasets/work/d61-af-soilmoisture/work/ANUClimate"
output_root     <- "/datasets/work/d61-af-soilmoisture/work/model_averaging/ANUClim_yanco"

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

# The four climate predictors (average air temperature, vapour pressure deficit, incoming
# shortwave radiation and precipitation) and the two resampling methods, nearest neighbour (ngb)
# and bilinear interpolation.
variables <- c("tavg", "vpd", "srad", "rain")
methods   <- c(ngb = "near", bilinear = "bilinear")

# Create one output folder per method and variable, for example ngb/tavg and bilinear/rain.
for (method_name in names(methods)) {
  for (variable_name in variables) {
    dir.create(
      file.path(output_root, method_name, variable_name),
      recursive    = TRUE,
      showWarnings = FALSE
    )
  }
}

# ANUClimate stores the daily values of each month in one file, so the processing loops over the
# months from January 2016 to December 2021 and then over the days of each month.
month_period <- seq(as.Date("2016-01-01"), as.Date("2021-12-01"), by = "month")
all_dates    <- seq(as.Date("2016-01-01"), as.Date("2021-12-31"), by = "day")

for (month_index in seq_along(month_period)) {
  # Index the vector so that month_date keeps the Date class; a for loop over a Date vector
  # yields plain numbers, which format() cannot read as dates.
  month_date <- month_period[month_index]

  # Select the days that belong to the current month.
  day_index <- which(format(all_dates, "%Y%m") == format(month_date, "%Y%m"))
  day_dates <- all_dates[day_index]

  # Read the monthly file of each variable; each file holds one layer per day of the month.
  monthly_stacks <- lapply(
    variables,
    function(variable_name) {
      rast(
        file.path(
          anuclimate_root,
          variable_name,
          format(month_date, "%Y"),
          format(
            month_date,
            paste0("ANUClimate_v2-0_", variable_name, "_daily_%Y%m.nc")
          )
        )
      )
    }
  )
  names(monthly_stacks) <- variables

  for (day_position in seq_along(day_dates)) {
    day_date <- day_dates[day_position]

    for (variable_name in variables) {
      # Layer day_position of the monthly stack holds day day_position of the month.
      day_layer <- monthly_stacks[[variable_name]][[day_position]]

      # Resample the 0.01 degree (about 1 km) layer to the 100 m grid with each method and write
      # one GeoTIFF per day. The prediction and AOA steps (step2.2 and step3.1) read the bilinear
      # layers.
      for (method_name in names(methods)) {
        resampled_layer <- project(
          day_layer,
          template_100m,
          method = methods[[method_name]]
        )

        writeRaster(
          resampled_layer,
          filename  = file.path(
            output_root,
            method_name,
            variable_name,
            format(
              day_date,
              paste0("ANUClimate_v2-0_", variable_name, "_daily_%Y%m%d.tif")
            )
          ),
          overwrite = TRUE
        )
      }
    }
  }
}

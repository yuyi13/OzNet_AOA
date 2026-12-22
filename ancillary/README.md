# Bundled inputs

These files are the inputs of the [demo](../demo/) and of the scripted figures that use station data. They are small extracts of the products used in the paper; the full products are listed in the [README](../README.md#data-and-archives).

| Path | Content | Source |
|---|---|---|
| `OzNet_study_sites.csv` | The 28 OzNet stations: name, latitude, longitude, fold of the fourfold spatial cross-validation (`iteration`, 1–4) and cluster (`A`, `B` or empty) | OzNet Hydrological Monitoring Network |
| `OzNet_cleaned_data/OzNet_<site>_cleaned_data.csv` | Daily table per station, 1 January 2016 to 31 December 2021 (61,376 rows in all): cleaned in situ SM and the predictor values at the station | See the columns below |
| `var_static/*_100m_resampled.tif` | Static predictors on the 100 m study-area grid (1000 × 1000 cells, 146.00–147.00° E, 34.30–35.30° S): DEM, AWC, clay, silt and sand | Geoscience Australia DEM-S; TERN Soil and Landscape Grid of Australia |
| `var_dynamic/*20160205.tif`, `CMRSET_Landsat_ET_2016_02_01.tif` | Dynamic predictors for 5 February 2016 on the same grid: downscaled LST (ubESTARFM), albedo and NDVI (ESTARFM), CMRSET evapotranspiration (February 2016) and ANUClimate 2.0 daily climate | NASA MODIS and USGS Landsat (fused by the authors); TERN CMRSET Landsat ET; ANUClimate 2.0 (NCI) |

## Columns of the station tables

| Column | Meaning | Unit |
|---|---|---|
| `time` | Date | YYYY-MM-DD |
| `lat`, `lon` | Station position | degrees |
| `insitu_sm` | Cleaned near-surface soil moisture | m³ m⁻³ |
| `dem` | Elevation | m |
| `awc` | Available water capacity, 0–5 cm | as provided by TERN |
| `clay`, `silt`, `sand` | Particle-size fractions, 0–5 cm | fraction |
| `lst_1km`, `lst_100m` | Daytime land surface temperature: MODIS and downscaled | K |
| `albedo_500m`, `albedo_100m` | Albedo: MODIS and downscaled | – |
| `ndvi_500m`, `ndvi_100m` | NDVI: MODIS and downscaled | – |
| `et_100m` | CMRSET actual evapotranspiration | mm d⁻¹ |
| `tavg` | Mean air temperature | °C |
| `vpd` | Vapour pressure deficit | hPa |
| `srad` | Solar radiation | MJ m⁻² d⁻¹ |
| `rain` | Precipitation | mm d⁻¹ |
| `lst_interp_1km`, `lst_interp_100m` | LST with gaps filled by temporal interpolation | K |

Columns with the suffix `_500m` or `_1km` hold the MODIS value of the pixel that contains the station, and `_100m` the downscaled value. Missing values are empty cells.

## Licences

Each source keeps its own licence and attribution terms; please follow the provider's terms when you reuse these extracts. The derived station tables and the fused rasters were produced by the authors of the article.

# Analysis scripts

**Status: Reference-only.** These scripts record the processing behind Yu et al. (2025). They read raw MODIS, Landsat, ANUClimate, CMRSET and TERN products and intermediate files that are not public, so they cannot run elsewhere. Read them as the method; run the [demo](../../demo/) and the [figure scripts](../figures/) to reproduce results.

The scripts keep the original paths of the project's processing store, written below as `<store>`. Scripts that share a step number are parallel variants of one step.

| Step | Script | What it does | Writes to |
|---|---|---|---|
| 1.1 | `step1.1_process_ANUClimate.R` | Resamples daily ANUClimate temperature, vapour pressure deficit, radiation and rainfall to the 100 m grid | `<store>/ANUClim_yanco/` |
| 1.1 | `step1.1_process_CMRSET_ET.R` | Projects monthly CMRSET Landsat evapotranspiration to the 100 m grid | `<store>/CMRSET_ET/` |
| 1.1 | `step1.1_project_static.R` | Projects DEM-S and the SLGA soil layers (AWC, clay, silt, sand) to the 1 km and 100 m grids | `<store>/0_static_layers/` |
| 1.2 | `step1.2_data_fusion_alb.R` | Fuses MODIS and Landsat albedo to daily 100 m with ESTARFM (the baseline method of the ubESTARFM code) | `<store>/1_downscaled_data/albedo/` |
| 1.2 | `step1.2_data_fusion_lst.R` | Fuses MODIS and Landsat LST to daily 100 m with ubESTARFM (bias-corrected) | `<store>/1_downscaled_data/lst/` |
| 1.2 | `step1.2_data_fusion_ndvi.R` | Fuses MODIS and Landsat NDVI to daily 100 m with ESTARFM (the baseline method of the ubESTARFM code) | `<store>/1_downscaled_data/ndvi/` |
| 2.1 | `step2.1_model_caret_spatial_cv.R` | Trains RF and XGB under the fourfold spatial cross-validation (CV) and computes their training DI | `<store>/3_model_fitting/caret/` |
| 2.1 | `step2.1_model_caret_cr_cluster.R` | Trains RF and XGB under the cross-cluster (CC) design and computes their training DI | `<store>/3_model_fitting/caret/` |
| 2.2 | `step2.2_model_prediction.R` | Predicts daily 100 m SM for the study area and the two cluster windows | `<store>/4_upscaled_sm/` |
| 3.1 | `step3.1_calc_aoa_spatial_cv.R` | Computes the daily DI and AOA of the CV models | `<store>/5_sm_aoa/<model>/spatial_cv/` |
| 3.1 | `step3.1_calc_aoa_cr_cluster.R` | Computes the daily DI and AOA of the CC models | `<store>/5_sm_aoa/<model>/cr_cluster/` |
| 3.2 | `step3.2_aoa_metrics.R` | Summarises the daily outputs as median DI and majority AOA maps | `<store>/6_aoa_metrics/` |
| 4.1 | `step4.1_eval_cosmoz_ozflux.R` | Evaluates the CV and CC models against CosmOz and OzFlux SM | `<store>/7_evaluations/cosmoz_ozflux/` |
| 4.2 | `step4.2_compare_against_hdas.R` | Compares the daily maps with the HDAS field campaigns of 2019 and 2021 | `<store>/7_evaluations/hdas_comparison/` |
| 4.3 | `step4.3_compare_to_smap_10km.R` | Aggregates the daily maps to 10 km and compares them with SMAP L2 | `<store>/7_evaluations/smap_pixelwise/` |
| 5.1 | `step5.1_extract_figure_source_data.R` | Extracts the source data of the scripted figures from the store | [`scripts/figures/source_data/`](../figures/source_data/) |

## External code

The fusion scripts (step 1.2) source `0_algorithm/ubESTARFM.R` from a CSIRO checkout of [ubESTARFM](https://github.com/yuyi13/ubESTARFM). That file is no longer on the main branch of ubESTARFM; it is preserved at tag [`v2.0.0`](https://github.com/yuyi13/ubESTARFM/tree/v2.0.0/0_algorithm).

## Notes on the scripts

The scripts were tidied from the original 2023–2024 code. In December 2026 six faults were fixed: date loops, unloaded parallel packages, a temporary folder path, cluster clean-up, layer stacking and usage messages. Rerunning the fixed scripts for the RF models on 1 February 2017 reproduced the archived SM maps cell for cell and the archived DI and AOA on a test window, and the NDVI fusion was reproduced on a full patch.

A few choices differ from the description in the paper and are kept as they were in the original processing:

- At prediction time the climate layers are the bilinear versions, whereas the paper describes nearest-neighbour resampling for all predictors.
- Training uses the cloud-masked fused LST and prediction the gap-filled one.
- `step4.1_eval_cosmoz_ozflux.R` evaluates 2016–2020 and 1 January to 13 September 2021, whereas Figs. 13 and 14 use 2016–2019 and 2020–2021.
- Table III of the paper used a rasterised version of the HDAS data; `step4.2_compare_against_hdas.R` compares at the measurement points.
- The cluster A window of the prediction script extends to 34.62° S, whereas the paper gives 34.67–34.77° S.

## Step 5.1 and the figure source data

`step5.1_extract_figure_source_data.R` reads the processing store (its location is set with the environment variable `OZNET_AOA_DATA_ROOT`) and writes the compact files that the figure scripts plot. It was run on 21 December 2026. Two points matter for anyone repeating it:

- The archived XGBoost models were saved with XGBoost 1.x. XGBoost 3 cannot predict with them after `readRDS()`, so the script restores each booster through XGBoost's internal unserialise routine. The restored boosters reproduce the archived prediction maps and every metric printed in Figs. 13 and 14.
- Fig. 18 also needs the FAO Global Map of Irrigation Areas, version 5 (`gmia_v5_aei_pct.asc`), read from `<store>/external/` or the path in `OZNET_AOA_GMIA_PATH`.

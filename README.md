<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/assets/recap/readme-banner-dark.svg">
    <img alt="OzNet_AOA · Area of applicability for upscaled OzNet soil moisture" src="docs/assets/recap/readme-banner-light.svg" width="100%">
  </picture>
</p>

<p align="center">
  <a href="https://github.com/yuyi13"><img alt="RECAP: Reproduction" src="docs/assets/recap/recap-reproduction.svg"></a>
  <a href="https://doi.org/10.1109/TGRS.2025.3565818"><img alt="Article: IEEE TGRS 2025" src="https://img.shields.io/badge/article-IEEE%20TGRS%202025-00629B"></a>
  <a href="https://doi.org/10.1109/IGARSS53475.2024.10642763"><img alt="Conference paper: IGARSS 2024" src="https://img.shields.io/badge/conference-IGARSS%202024-00629B"></a>
  <a href="https://doi.org/10.25919/dhxv-nz94"><img alt="Data: CSIRO Data Access Portal" src="https://img.shields.io/badge/data-CSIRO%20DAP-00A9CE"></a>
  <a href="https://doi.org/10.5281/zenodo.15290777"><img alt="Code archive: Zenodo" src="https://img.shields.io/badge/code%20archive-Zenodo-1682D4"></a>
  <a href="LICENSE"><img alt="Licence: MIT" src="https://img.shields.io/badge/licence-MIT-yellow"></a>
</p>

# Spatial soil moisture prediction from in situ data upscaled to Landsat footprint: Assessing area of applicability of machine learning models

This repository accompanies Yu et al. (2025) in *IEEE Transactions on Geoscience and Remote Sensing*. The study upscales near-surface soil moisture (SM) from 28 OzNet stations in the Yanco agricultural region of New South Wales to daily 100 m grids with random forest (RF) and XGBoost (XGB) models, and it maps where each model remains applicable with the area of applicability (AOA) of Meyer and Pebesma (2021). The repository holds a runnable AOA demonstration, the files that reproduce all 19 figures of the paper, and the reference scripts of the full processing workflow.

## Scientific background

Satellite SM retrievals and station measurements differ in support, so point-to-pixel comparisons need care. Data-driven upscaling of station SM allows statistically sound comparisons, yet the spatial extent within which an upscaling model keeps its cross-validated accuracy is rarely quantified (Crow et al., 2012). The AOA (Meyer and Pebesma, 2021) delineates that extent. It compares the predictor values of every prediction location with those of the training data through a dissimilarity index (DI), weighted by variable importance, and places locations whose DI falls below a threshold (the upper whisker of the training DI, Q3 + 1.5 IQR) inside the AOA.

The study area is the Yanco agricultural region (146.00–147.00° E, 34.30–35.30° S; 100 km × 100 km) in the Murrumbidgee catchment, with the hot, dry summers and cool, moist winters typical of agricultural southeastern Australia. The AOA analysis is extended to a 300 km × 300 km region (144.50–147.50° E, 33.00–36.00° S) to test the reach of the trained models.

<p align="center">
  <img src="docs/assets/figures/fig_study_area.jpg" width="750" alt="Study area (Fig. 1)">
  <br><em>Study area (Fig. 1).</em>
</p>

## Repository map

| Folder | What it holds | Status |
|---|---|---|
| [`demo/`](demo/) | AOA of an XGBoost model trained on the bundled data, checked against the 2025 reference run | Runnable |
| [`scripts/figures/`](scripts/figures/) | One file per paper figure: 16 R scripts with their source data, and three PowerPoint sources | Runnable |
| [`scripts/analysis/`](scripts/analysis/) | The processing workflow of the paper in five stages | Reference-only |
| [`ancillary/`](ancillary/) | Demo inputs: 28 OzNet station tables and 13 predictor rasters for 5 February 2016 | Data |
| [`docs/`](docs/) | README images, RECAP assets and the path changes of December 2026 | Documentation |

*Runnable* means that the command completes with the files in this repository. *Reference-only* scripts record the published processing; they need inputs that are not public.

## Quick start

Clone the repository and run the demo:

```bash
git clone https://github.com/yuyi13/OzNet_AOA.git
cd OzNet_AOA
Rscript demo/demo.R
```

The demo needs R (4.3 or later) with the packages `terra`, `caret`, `CAST`, `xgboost`, `plyr` and `RColorBrewer`, and takes about two minutes. It trains an XGBoost model with a fourfold spatial cross-validation on the 28 station tables (2016–2019), computes the DI of the training data and its threshold, and maps the DI and the AOA for 5 February 2016. Cells whose DI lies below the threshold are inside the AOA:

<p align="center">
  <img src="docs/assets/figures/fig03_aoa_illustration.png" width="420" alt="Binary determination of the AOA from the DI (Fig. 3)">
  <br><em>Binary determination of the AOA from the DI (Fig. 3).</em>
</p>

The demo writes its outputs to `demo/outputs/` and ends by comparing the run with the 2025 reference:

| Metric | 2025 reference | Run of December 2026 (R 4.5.2, `xgboost` 3.2.1, `caret` 7.1.0, `CAST` 1.1.2) |
|---|---|---|
| AOA threshold (DI) | 0.345 | 0.352 |
| Share of the map inside the AOA | 37.8% | 39.6% |
| DI range | 0.002–12.05 | 0.002–11.23 |

The model is retrained on every run, so its variable importance, and with it the DI, moves slightly with package versions.

<p align="center">
  <img src="docs/assets/figures/fig_aoa_demo.jpg" width="750" alt="Demo output: SM prediction, DI and AOA on 5 February 2016">
  <br><em>Demo output: predicted SM, DI and AOA on 5 February 2016; the boxes mark the two OzNet clusters.</em>
</p>

## Reproduce the figures

```bash
Rscript scripts/figures/fig10_di_and_aoa_maps.R           # one figure
for f in scripts/figures/fig[0-9]*.R; do Rscript "$f"; done    # every scripted figure
```

Each script reads only `scripts/figures/source_data/` and `ancillary/`, and writes `scripts/figures/outputs/figNN_<name>.png`. Figures 1, 2 and 19 were arranged in PowerPoint, and their editable sources are the `.pptx` files. [`scripts/figures/README.md`](scripts/figures/README.md) lists the packages of each script, and [`scripts/figures/source_data/README.md`](scripts/figures/source_data/README.md) describes every data file.

| Fig. | What it shows | File in `scripts/figures/` |
|---|---|---|
| 1 | Study area: land cover, true-colour image, cropland, DEM and the two clusters | `fig01_study_area.pptx` |
| 2 | Experimental design | `fig02_experimental_design.pptx` |
| 3 | Binary determination of the AOA (RF, fourfold CV) | `fig03_aoa_illustration.R` |
| 4 | MODIS against downscaled albedo, NDVI and LST at the stations | `fig04_downscaled_predictor_performance.R` |
| 5 | MODIS and downscaled predictors on 2 April 2017 | `fig05_downscaled_predictor_examples.R` |
| 6 | Fourfold spatial CV of RF and XGB | `fig06_boxplots_spatial_cv.R` |
| 7 | Cross-cluster validation of RF and XGB | `fig07_boxplots_cross_cluster_validation.R` |
| 8 | SHAP values of the six most important predictors | `fig08_shap_violin_plots.R` |
| 9 | Spearman correlation of the 13 predictors | `fig09_predictor_correlation_matrix.R` |
| 10 | Median DI and AOA, study area | `fig10_di_and_aoa_maps.R` |
| 11 | Predicted SM on 1 February and 1 August 2017 | `fig11_spatial_sm_examples.R` |
| 12 | Predictions against the HDAS field campaigns | `fig12_hdas_comparison.R` |
| 13 | Time series against CosmOz and OzFlux, 2016–2019 | `fig13_time_series_cv_period.R` |
| 14 | Time series against CosmOz and OzFlux, 2020–2021 | `fig14_time_series_test_period.R` |
| 15 | Performance against SMAP L2, study area | `fig15_smap_performance_maps.R` |
| 16 | Median DI and AOA, extended region (2019) | `fig16_di_and_aoa_maps_extended_area.R` |
| 17 | Performance against SMAP L2, extended region (2019) | `fig17_smap_performance_maps_extended_area.R` |
| 18 | Static covariates within and outside the AOA | `fig18_static_covariates_in_out_aoa.R` |
| 19 | Extended region: land cover, cropland and DEM | `fig19_extended_area.pptx` |

## Workflow

<p align="center">
  <img src="docs/assets/figures/fig02_experimental_design.png" width="750" alt="Experimental design (Fig. 2)">
  <br><em>Experimental design (Fig. 2).</em>
</p>

| Stage | Scripts in `scripts/analysis/` | What it does |
|---|---|---|
| 1 Predictors | `step1.1_*`, `step1.2_*` | Process ANUClimate climate, CMRSET evapotranspiration and static soil and terrain layers; fuse MODIS with Landsat albedo and NDVI (ESTARFM) and LST (ubESTARFM) to 100 m |
| 2 Models | `step2.1_*`, `step2.2_*` | Train RF and XGB under a fourfold spatial cross-validation (CV) and a cross-cluster (CC) design; predict daily 100 m SM |
| 3 AOA | `step3.1_*`, `step3.2_*` | Compute the daily DI and AOA of each model and their summary maps |
| 4 Evaluation | `step4.1_*` to `step4.3_*` | Compare predictions with CosmOz and OzFlux SM, HDAS field campaigns and SMAP L2 |
| 5 Figure data | `step5.1_extract_figure_source_data.R` | Extract the source data of the scripted figures from the processing archive (not public) |

The stage guide, with the inputs and outputs of every script, is in [`scripts/analysis/README.md`](scripts/analysis/README.md).

## Data and archives

| Item | Where | Licence | Status |
|---|---|---|---|
| Demo inputs | [`ancillary/`](ancillary/) | Providers' licences, see [`ancillary/README.md`](ancillary/README.md) | In this repository |
| Figure source data | [`scripts/figures/source_data/`](scripts/figures/source_data/) | MIT, with the code | In this repository |
| Daily 100 m SM predictions, Yanco, 2016–2021 | CSIRO Data Access Portal, [doi:10.25919/dhxv-nz94](https://doi.org/10.25919/dhxv-nz94) | CC BY 4.0 | Archive of record |
| Code | Zenodo, [doi:10.5281/zenodo.15290777](https://doi.org/10.5281/zenodo.15290777) | MIT | All versions; the DOI resolves to the latest |

## Citation

### Journal article

Please cite the article when you use this repository:

> Y. Yu, B. P. Malone, L. J. Renzullo, C. A. Burton, S. Tian, R. D. Searle, T. F. A. Bishop and J. P. Walker, "Spatial soil moisture prediction from in situ data upscaled to Landsat footprint: Assessing area of applicability of machine learning models," *IEEE Transactions on Geoscience and Remote Sensing*, vol. 63, pp. 1–19, 2025, doi: [10.1109/TGRS.2025.3565818](https://doi.org/10.1109/TGRS.2025.3565818).

```bibtex
@article{Yu2025_OzNet_AOA,
  author  = {Yi Yu and Brendan P. Malone and Luigi J. Renzullo and Chad A. Burton and Siyuan Tian and Ross D. Searle and Thomas F. A. Bishop and Jeffrey P. Walker},
  title   = {Spatial Soil Moisture Prediction From In Situ Data Upscaled to Landsat Footprint: Assessing Area of Applicability of Machine Learning Models},
  journal = {IEEE Transactions on Geoscience and Remote Sensing},
  volume  = {63},
  pages   = {1--19},
  year    = {2025},
  doi     = {10.1109/TGRS.2025.3565818}
}
```

### Conference paper

The upscaling approach was first presented at IGARSS 2024:

> Y. Yu, B. P. Malone and L. J. Renzullo, "Empirical upscaling of point-scale soil moisture measurements for spatial evaluation of model simulations and satellite retrievals," in *IGARSS 2024 – 2024 IEEE International Geoscience and Remote Sensing Symposium*, Athens, Greece, 2024, pp. 11496–11501, doi: [10.1109/IGARSS53475.2024.10642763](https://doi.org/10.1109/IGARSS53475.2024.10642763).

```bibtex
@inproceedings{Yu2024_IGARSS,
  author    = {Yi Yu and Brendan P. Malone and Luigi J. Renzullo},
  title     = {Empirical Upscaling of Point-Scale Soil Moisture Measurements for Spatial Evaluation of Model Simulations and Satellite Retrievals},
  booktitle = {IGARSS 2024 - 2024 IEEE International Geoscience and Remote Sensing Symposium},
  address   = {Athens, Greece},
  pages     = {11496--11501},
  year      = {2024},
  doi       = {10.1109/IGARSS53475.2024.10642763}
}
```

## References

- Crow, W. T., Berg, A. A., Cosh, M. H., Loew, A., Mohanty, B. P., Panciera, R., de Rosnay, P., Ryu, D. and Walker, J. P., 2012. Upscaling sparse ground-based soil moisture observations for the validation of coarse-resolution satellite soil moisture products. *Reviews of Geophysics*, *50*(2). https://doi.org/10.1029/2011RG000372
- Meyer, H. and Pebesma, E., 2021. Predicting into unknown space? Estimating the area of applicability of spatial prediction models. *Methods in Ecology and Evolution*, *12*(9), 1620–1633. https://doi.org/10.1111/2041-210X.13650

## Licence

The code and the figure source data are released under the [MIT licence](LICENSE). The article and its figures are published under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The bundled inputs in `ancillary/` keep the licences of their providers.

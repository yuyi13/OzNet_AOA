# Figure scripts

**Status: Runnable.** One file per figure of Yu et al. (2025). Each R script reads only [`source_data/`](source_data/) and, for the station tables, [`ancillary/`](../../ancillary/); it writes `outputs/figNN_<name>.png`, which Git ignores. No script needs the processing archive or a network connection.

```bash
Rscript scripts/figures/fig10_di_and_aoa_maps.R           # one figure
for f in scripts/figures/fig[0-9]*.R; do Rscript "$f"; done    # every scripted figure
```

The scripts need R (4.3 or later) and the packages listed below; each finishes in under five seconds. `figure_utils.R` holds the shared paths, the NEJM colours and `save_png()`, which draws every figure with the Cairo device (exact sRGB colours) in Arial.

| Fig. | File | Packages | Note |
|---|---|---|---|
| 1 | `fig01_study_area.pptx` | – | Editable PowerPoint source |
| 2 | `fig02_experimental_design.pptx` | – | Editable PowerPoint source |
| 3 | `fig03_aoa_illustration.R` | `vioplot` | The PowerPoint annotations are drawn in R |
| 4 | `fig04_downscaled_predictor_performance.R` | base R (`KernSmooth`) | Station records from `ancillary/` |
| 5 | `fig05_downscaled_predictor_examples.R` | `terra`, `pals` | |
| 6 | `fig06_boxplots_spatial_cv.R` | base R | Site metrics computed from the held-out records |
| 7 | `fig07_boxplots_cross_cluster_validation.R` | base R | One cluster A correlation per model is left out, as in the original code |
| 8 | `fig08_shap_violin_plots.R` | `shapviz`, `ggplot2`, `patchwork`, `viridisLite` | The RF row uses the archived Kernel SHAP values (see below) |
| 9 | `fig09_predictor_correlation_matrix.R` | `corrplot` | Computed from the station records in `ancillary/` |
| 10 | `fig10_di_and_aoa_maps.R` | `terra`, `RColorBrewer` | |
| 11 | `fig11_spatial_sm_examples.R` | `terra` | |
| 12 | `fig12_hdas_comparison.R` | `terra` | |
| 13 | `fig13_time_series_cv_period.R` | base R | |
| 14 | `fig14_time_series_test_period.R` | base R | |
| 15 | `fig15_smap_performance_maps.R` | `terra`, `pals` | |
| 16 | `fig16_di_and_aoa_maps_extended_area.R` | `terra`, `RColorBrewer` | |
| 17 | `fig17_smap_performance_maps_extended_area.R` | `terra`, `pals` | |
| 18 | `fig18_static_covariates_in_out_aoa.R` | `vioplot` | |
| 19 | `fig19_extended_area.pptx` | – | Editable PowerPoint source |

## How the figures compare with the published versions

The scripts were rebuilt in December 2026 from the original plotting code of 2023–2024 and checked side by side against the figures of the article.

- Every number printed in the figures equals the published value: DI thresholds, AOA areas, medians, fitted lines, sample sizes and metrics.
- Text is set in Arial; the original R figures used Roboto. Labels that were placed by hand in PowerPoint are centred here, so a few sit a little apart from their published positions.
- **Fig. 8.** The RF row uses the archived Kernel SHAP values of the RF model; each panel shows the same six predictors as the published figure, in a slightly different order. The colour key reads high at yellow, the colour scale that the data follow.

## Source data

[`source_data/`](source_data/) holds the 33 files that the scripts plot (31 MB). They were extracted from the processing archive by [`scripts/analysis/step5.1_extract_figure_source_data.R`](../analysis/step5.1_extract_figure_source_data.R), which regenerates every file byte for byte; [`source_data/README.md`](source_data/README.md) describes each file, its units and any rounding.

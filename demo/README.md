# AOA demonstration

**Status: Runnable.** The demo trains an XGBoost soil moisture model on the bundled OzNet data, maps its dissimilarity index (DI) and area of applicability (AOA) for 5 February 2016, and compares the result with the run of 2025.

```bash
Rscript demo/demo.R
```

Run the command from any folder; the script finds the repository from its own path. It needs R 4.3 or later with `terra`, `caret`, `CAST`, `xgboost`, `plyr` and `RColorBrewer`; when one is missing it stops and prints the `install.packages()` call, and it installs nothing by itself. It reads only [`ancillary/`](../ancillary/) and needs no network.

## What it does

1. Reads the 28 station tables for 2016–2019 and removes days on which downscaled and MODIS NDVI differ by more than 0.4.
2. Trains an XGBoost model with caret under the fourfold spatial cross-validation of the paper (folds from `ancillary/OzNet_study_sites.csv`, seed 13).
3. Computes the training DI and its threshold with CAST (`trainDI`).
4. Predicts SM on the 13 predictor rasters of 5 February 2016 and maps the DI and AOA (`aoa`).
5. Writes the outputs and prints the comparison with [`reference/expected_summary.csv`](reference/expected_summary.csv).

## Outputs (`demo/outputs/`, ignored by Git)

| File | Content |
|---|---|
| `xgb_model_caret_4fold_spatial_cv.rds` | Trained caret model |
| `xgb_tdi_caret_4fold_spatial_cv.rds` | Training DI (CAST `trainDI` object) |
| `aoa_summary.csv` | AOA threshold, share of the map inside the AOA, DI range |
| `fig_aoa_demo.jpg` | Predicted SM, DI and AOA |

## Reference (`demo/reference/`)

| File | Content |
|---|---|
| `expected_summary.csv` | Numbers of the 2025 run, the yardstick of the comparison |
| `xgb_tdi_caret_4fold_spatial_cv.rds` | Training DI of the 2025 run; with the bundled rasters it reproduces `expected_summary.csv` exactly |
| `xgb_model_caret_4fold_spatial_cv.rds` | Model of the 2025 run, saved with XGBoost 1.x; XGBoost 3 cannot load it through `readRDS()`, so it is kept as a record only |

## Expected result

| Metric | 2025 reference | Run of December 2026 (R 4.5.2, xgboost 3.2.1, caret 7.1.0, CAST 1.1.2) |
|---|---|---|
| AOA threshold (DI) | 0.345 | 0.352 |
| Share of the map inside the AOA | 37.8% | 39.6% |
| DI range | 0.002–12.05 | 0.002–11.23 |

The run of December 2026 took 1 min 47 s on an Apple silicon Mac. The model is retrained each time, so variable importance, and with it the DI, changes slightly between package versions; differences of a few per cent in the threshold and the AOA share are expected.

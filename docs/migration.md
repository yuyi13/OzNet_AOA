# Path changes of December 2026

In December 2026 the repository moved to the RECAP layout for Reproduction repositories: unnumbered top-level folders, one runnable file per paper figure, and generated files kept out of Git. The code archived on Zenodo as version 0.0.1 (27 April 2025) keeps the old layout; links to `https://github.com/yuyi13/OzNet_AOA/tree/0.0.1` still work.

| Before | Now | Note |
|---|---|---|
| `0_ancillary/` | `ancillary/` | Content unchanged; a README now describes the files |
| `1_aoa_demo/demo.R` | `demo/demo.R` | Writes to `demo/outputs/`, installs nothing, compares with the 2025 run |
| `1_aoa_demo/*.rds` | `demo/reference/*.rds` | Kept as the record of the 2025 run |
| – | `demo/reference/expected_summary.csv` | Numbers of the 2025 run |
| `2_experimental_scripts/N.M_<name>.R` | `scripts/analysis/stepN.M_<name>.R` | Headers and explanatory comments added, six faults fixed (see `scripts/analysis/README.md`) |
| – | `scripts/analysis/step5.1_extract_figure_source_data.R` | Extracts the figure source data from the processing archive |
| `3_figure_scripts/N_<name>.R` | `scripts/figures/figNN_<name>.R` | Figure number with two digits; rebuilt from the original plotting code to match the published figures; read only `scripts/figures/source_data/` and `ancillary/` |
| – | `scripts/figures/fig03_*.R`, `fig08_*.R`, `fig09_*.R`, `fig16_*.R`, `fig17_*.R` | Figures that had no script |
| – | `scripts/figures/fig01_*.pptx`, `fig02_*.pptx`, `fig19_*.pptx` | Editable sources of the figures arranged in PowerPoint |
| `3_figure_scripts/generated/` | `scripts/figures/outputs/` | Ignored by Git |
| `figures/` | `docs/assets/figures/` | Images shown in the README |
| – | `docs/assets/recap/` | RECAP banner and category shield |

Figure numbers follow the published article. The figure that the earlier README called "Fig. A1" (the extended area) is Fig. 19 of the article.

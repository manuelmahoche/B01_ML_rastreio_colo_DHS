# Never having been screened for cervical cancer in 13 sub-Saharan African countries: prediction models

Code and aggregated results. No DHS microdata and no individual-level derived data are included.

## Folders
- `R/`: configuration, functions, main analysis (01-18) and additional analyses (`R/revisao/`)
- `data-raw/`: instructions to obtain the DHS files (not redistributed)
- `data/externos/`: female population by age group (UN WPP 2024)
- `output/main_analysis/`: workbook with the aggregated results of the main analysis
- `output/revisao/`: aggregated results of the additional analyses (CSV, in the format of the supplementary tables, and figures)

## How to run
1. Obtain the DHS files (see `data-raw/README.md`).
2. In R, from the project root: `renv::restore()` and then `source("run_all.R")`.
3. Times of each step are written to `output/logs/run_times.csv`; versions and hardware to `output/`.

On an Apple M3 computer with 8 GB of memory a full run takes about 8.5 hours; the longest step is multiple imputation
(see `output/revisao/T11_run_times.csv`).
Fits are cached in `output/modelos/cache/`, so an interrupted run resumes where it stopped. The cache and `data/derivados/`
contain individual-level data and must not be shared.

## Additional analyses
| Script | Analysis |
|---|---|
| r01, r10 | re-run of the main validation, training-only cluster variables, nested cross-validation, exclusion of DR Congo |
| r03 | differences between models (cluster bootstrap) |
| r04 | reference models |
| r06 | local updating in a new country |
| r07 | learning curves |
| r08, r08c | stability of Boruta decisions (run `r08_estabilidade.R` with `R8_PARTE=boruta`) |
| r09 | equity measures |
| r11, r11b | multiple imputation; contribution of Kenya (health insurance not collected) |
| r12 | final models and their hyperparameters |
| r15 | models without previous HIV testing and without the predictors of contact with health services |
| r13, r14 | SHAP importance in all women with the calibrated weight, its stability across folds and bootstrap samples; Figure 4 |

Seeds: the project seed (20261022) defines the cross-validation folds, drawn with the L'Ecuyer-CMRG generator in the additional analyses; 2025 is used
for the new resampling.
`renv.lock` records the environment of the additional analyses (R 4.6.2). The main analysis was run with R 4.6.0
(see `output/revisao/T11_package_versions.csv`).

## Provenance of the code
Scripts of the main analysis were restored from the project's version history. `R/09b_boruta_selecao.R` and
`R/10c_parcimonioso_boruta.R` were rewritten. The rewritten 10c reproduced the reported estimates to within 0.000001
(confidence limits to within 0.0004). In the rewritten 09b, the LightGBM decisions agreed for all 23 predictors in the
tested versions, but importance values differ from the reported ones; in the random-forest cross-check 21 of 23
decisions agreed in the version tested. The reported values are those in `output/main_analysis/`.
The full pipeline has not been run end to end from this folder. The script that draws the English version of the
figures (`14_figuras_en.R`) is not included.

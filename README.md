[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24865420.svg)](https://doi.org/10.5281/zenodo.24865420)

# Never having been screened for cervical cancer in 13 sub-Saharan African countries: prediction models

Analysis code and the workbook of main results for: *Predicting never-screening for cervical cancer in sub-Saharan Africa: development and cross-country validation of machine learning models using Demographic and Health Surveys data* (Mahoche M, Xavier SP, Houvessou GM, Waldman EA, Chiavegatto Filho ADP).

No DHS microdata and no individual-level derived data are included.

## Contents
- `R/`: configuration, main analysis (01-18) and `99_versions.R`
- `R/funcoes/`: functions used by the scripts
- `R/revisao/`: additional analyses (see table below)
- `run_all.R`: runs all steps in order, each in a separate R process
- `renv.lock`: package versions
- `output/main_analysis/07_resultados_rastreio_colo.xlsx`: aggregated results of the main analysis (the values reported in the article)

Folders `data/` and `output/` (other than the workbook) are created when the code is run.

## Data
The DHS Program does not allow redistribution of its microdata. Register at https://dhsprogram.com/data/ and request the Standard DHS datasets of Burkina Faso 2021, Cote d'Ivoire 2021, DR Congo 2023-24, Ghana 2022, Kenya 2022, Lesotho 2023-24, Malawi 2024, Mali 2023-24, Mozambique 2022-23, Nigeria 2023-24, Senegal 2023, Tanzania 2022 and Zambia 2024 (individual recode, IR; HIV test results, AR, for DR Congo and Zambia).

Convert each recode to Parquet, keeping the original variable names and value labels, and place the files in `data-raw/Parquet_DHS/IR/` and `data-raw/Parquet_DHS/AR/` (or set the environment variable `P07_DIR_PARQUET`). `R/01_inventario.R` lists the files read and checks eligibility.

Female population by age group (UN World Population Prospects 2024) is downloaded by `R/03a_populacao_wpp.R`.

## How to run
In R, from the project root: `renv::restore()` and then `source("run_all.R")`. Run times are written to `output/logs/run_times.csv`; package versions and hardware to `output/revisao/`.

On an Apple M3 computer with 8 GB of memory a full run takes about 8.5 hours; the longest step is multiple imputation. Fits are cached in `output/modelos/cache/`, so an interrupted run resumes where it stopped. The cache and `data/derivados/` contain individual-level data and must not be shared.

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

Seeds: the project seed (20261022) defines the cross-validation folds, drawn with the L'Ecuyer-CMRG generator in the additional analyses; 2025 is used for the new resampling. `renv.lock` records the environment of the additional analyses (R 4.6.2). The main analysis was run with R 4.6.0.

## Provenance of the code
Scripts of the main analysis were restored from the project's version history. `R/09b_boruta_selecao.R` and `R/10c_parcimonioso_boruta.R` were rewritten. The rewritten 10c reproduced the reported estimates to within 0.000001 (confidence limits to within 0.0004). In the rewritten 09b, the LightGBM decisions agreed for all 23 predictors in the tested versions, but importance values differ from the reported ones; in the random-forest cross-check 21 of 23 decisions agreed in the version tested. The reported values are those in `output/main_analysis/`. The full pipeline has not been run end to end from this repository. The script that draws the English version of the figures (`14_figuras_en.R`) is not included.

## Licence
MIT License (see `LICENSE`).

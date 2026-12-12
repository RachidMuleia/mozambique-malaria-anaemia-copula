# Joint spatial model of malaria and moderate-to-severe anaemia in Mozambique

R code for the manuscript *Joint spatial modeling of malaria and moderate-to-severe anaemia among children under five in Mozambique using a bivariate copula approach*.

The DHS microdata and the GPS file are not part of this repository. Download the 2022–23 Mozambique DHS from [dhsprogram.com](https://dhsprogram.com): the children's recode (`MZKR81FL.SAV`), the household recode (`MZHR81FL.SAV`), the household member recode (`MZPR81FL.SAV`), and the geographic file (`MZGE81FL.shp`). Copy `config.example.R` to `config.R` and set those paths there. `config.R` is not committed.

The analysis uses R 4.4.1 and the packages loaded in `run_analysis.R` (`rio`, `haven`, `survey`, `dplyr`, `GJRM`, `sf`, `ggplot2`, `patchwork`). From this directory, run:

```bash
Rscript run_analysis.R
```

Tables and figures are written to `output/`, which is not committed. The copula fits take several hours. Set `RUN_MAPS <- FALSE` in `config.R` to skip the maps.

## Scripts

`COPULA_BIVARIATE_ANALYSIS.R` is the original analysis script. It reads the survey files from local paths, builds the analysis data, fits the bivariate copula models, and writes the tables and figures.

`run_analysis.R` runs the steps below in order and saves the results in `output/`.

`config.example.R` lists the file paths and the options the pipeline expects. Copy it to `config.R` before running.

`R/helpers.R` holds the functions shared by the other scripts: the survey design, Kendall's tau for the Frank copula, and the table formatting.

`R/01_prepare_data.R` reads the DHS recodes and the GPS file and builds the child-level analysis data.

`R/02_descriptive.R` computes the weighted prevalence tables, the cross-tabulation of the two outcomes, and the age quartiles.

`R/03_select_covariates.R` screens covariates with survey-weighted logistic regressions and keeps those below the 25% level.

`R/04_fit_models.R` fits the bivariate copula models, compares copula families by AIC and BIC, and writes the odds ratios, smooth-term tests, and dependence parameter for the Frank model.

`R/05_figures.R` draws the age-effect figure from the Frank model and the maps of malaria probability, anaemia probability, joint probability, and Kendall's tau.

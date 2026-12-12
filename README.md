# Joint spatial model of malaria and moderate-to-severe anaemia in Mozambique

R code for the manuscript *Joint spatial modeling of malaria and moderate-to-severe anaemia among children under five in Mozambique using a bivariate copula approach*.

The script reproduces the survey-weighted descriptive tables, the copula comparison, the Frank copula model used for inference, the age-effect figure, and the maps of marginal probability, joint probability, and Kendall's tau.

## What is reproduced

The published analysis has two samples.

- The descriptive tables use the 3,362 children aged 6–59 months with a malaria test and a haemoglobin measurement. Prevalence is survey-weighted. Counts are unweighted. Tests are Rao–Scott chi-square tests, with the enumeration area as the primary sampling unit and `V022` (province by urban/rural) as the stratum.
- The regression uses the complete cases of that sample. Both outcomes have logit margins. The predictor for each outcome has the covariates retained from a weighted logistic screen at the 25% level, smooth functions of the child's age and the mother's age, a spatial thin-plate spline, and an enumeration-area random effect. Sampling weights enter the likelihood. Standard errors are the model-based standard errors from `gjrm`. Household ownership of a mosquito net is kept on the malaria margin. Six copulas are compared, and the Frank copula is reported. For that model the manuscript gives a Kendall's tau of 0.62.

The maps use a second Frank model. The cluster intercept is omitted, because it cannot be predicted at locations that were not sampled clusters, and the Frank dependence parameter is allowed to vary smoothly over longitude and latitude.

## Data

The microdata and the GPS file are distributed by the DHS Program and are not included in this repository. Request the 2022–23 Mozambique DHS (children's recode `MZKR81`, household recode `MZHR81`, household member recode `MZPR81`, and the geographic dataset `MZGE81`) from [dhsprogram.com](https://dhsprogram.com).

```r
file.copy("config.example.R", "config.R")
```

Then edit `config.R`. The boundary shapefile is only used to draw the maps. If `BOUNDARY_SHP` does not point to a file, the script downloads the Natural Earth 1:50m outline of Mozambique. That changes the coastline drawn in the figure, not the fitted model.

## Setup

The manuscript used R 4.4.1. The fit also needs the packages loaded by `run_analysis.R`:

```r
install.packages(c(
  "rio", "haven", "survey", "dplyr", "GJRM", "sf", "ggplot2", "patchwork"
))
```

## Run

From this directory:

```bash
Rscript run_analysis.R
```

Fitting the six copulas, and the additional model used for the maps, takes several hours. Set `RUN_MAPS <- FALSE` in `config.R` to write the tables and the age-effect figure without the maps.

Tables and figures are written to `output/`. That directory is not committed. Do not commit the DHS files.

| File | Manuscript item |
| --- | --- |
| `table_prevalence_overall.csv` | Prevalence of 32.5%, 9.6%, and 7.6% |
| `table_outcome_crosstab.csv` | Cross-tabulation of the two outcomes |
| `table_outcome_association.csv` | Chi-square test and the uncorrected Kendall tau |
| `table_prevalence_by_covariate.csv` | Prevalence by covariate |
| `table_copula_selection.csv` | AIC and BIC by copula |
| `table_odds_ratios.csv` | Odds ratios and confidence intervals |
| `table_smooth_terms.csv` | Effective degrees of freedom and smooth-term tests |
| `table_dependence.csv` | Frank theta and Kendall's tau |
| `figure_smooth_effects.pdf` | Age effects |
| `figure_probability_maps.pdf` | Probability and dependence maps |

## Notes on the coded variables

`NUMBER_CHILD_FIVE` is the number of children under five in the household, split at 3 (`V137 < 3` and `V137 >= 3`). The descriptive table uses that split. In the regression table of the manuscript the same coefficient is labelled as a split at 5.

`stunted` and `underweight` use the cut written in the analysis (`HW70 < -2` and `HW72 < -2`). In the SPSS recode, `HW70` and `HW72` are z-scores stored in hundredths, and 9998 marks a flagged measurement. The published stunting row is the result of this cut. It is not the WHO cut of a z-score below −2, which would be `HW70 < -200` after excluding the flagged codes.

The value 335.56 printed beside the outcome cross-tabulation is the unweighted Pearson chi-square with Yates's continuity correction. `table_outcome_association.csv` contains that statistic and the Rao–Scott tests. The median ages in the covariate table are the unweighted quartiles, 31 [18–45] months for the child and 27 [22–34] years for the mother.

The spatial smooth uses the default thin-plate basis. Its effective degrees of freedom in the published table are about 24.6, so the basis is not limited to the 10 functions mentioned in the methods text.


# Digital Health Inequalities in Europe

## Associated Research Article

**Absolute and relative inequalities in the diffusion of digital health services: testing the inverse equity hypothesis in European countries**

## Author

Hilal Gurbet Metin, PhD  
Istanbul Nisantasi University, Türkiye

## Overview

This repository contains R scripts developed to investigate absolute and relative inequalities in the diffusion of digital health services across European countries.

The study examines whether socioeconomic and age-related inequalities change as digital health services become more widely adopted, with particular attention to the inverse equity hypothesis.

## Data Source

- Provider: Eurostat
- Dataset: isoc_ci_ac_i
- Study period: 2003–2025
- Geographical coverage: 38 European countries, including Türkiye
- Data structure: Unbalanced country-year panel

[Eurostat Data Browser](https://ec.europa.eu/eurostat/databrowser/view/isoc_ci_ac_i/default/table?lang=en)

## Digital Health Indicators

| Indicator | Eurostat code |
|---|---|
| Seeking health information online | I_IHIF |
| Making medical appointments online | I_IUMAPP |
| Accessing personal health records online | I_IUAPR |

## Dimensions of Inequality

- Educational attainment
- Household income
- Age

Absolute inequalities are measured using percentage-point differences, while relative inequalities are measured using log odds ratios.

## Statistical Methods

- Descriptive and comparative analysis
- Two-way fixed-effects regression
- Quadratic regression specifications
- Country-clustered standard errors
- Joint Wald tests
- Lind–Mehlum U-shape tests
- Wild cluster bootstrap with 999 replications
- Constant odds ratio analytical benchmarks
- Sensitivity analyses
- Leave-one-country-out prediction models

## Repository Structure

| File | Description |
|---|---|
| 01_revision_analysis.R | Preliminary revision analyses, relative inequality models, marginal effects and age-related predictions |
| 02_independent_validation.R | Independent data retrieval, data validation, robustness analyses, analytical benchmarks and graphical outputs |
| README.md | Research documentation |

## Software Requirements

The scripts were developed using R and RStudio.

Required R packages:

- eurostat
- dplyr
- tidyr
- readr
- stringr
- fixest
- ggplot2

Install the required packages using:

```r
install.packages(c(
  "eurostat", "dplyr", "tidyr",
  "readr", "stringr", "fixest", "ggplot2"
))
```

## Running the Analysis

Open the repository as an RStudio project and run:

```r
source("02_independent_validation.R")
```

The independent validation script retrieves data directly from Eurostat and generates analytical outputs in the `cikti/C/` directory.

The preliminary revision script requires a previously generated input file:

`cikti/03_esitsizlik_olculeri.csv`

This input is not currently included in the repository.

## Reproducibility

The independent validation script uses fixed Eurostat indicator codes and a predefined random seed.

Eurostat data may be revised over time. Consequently, analyses using newly downloaded data may differ from the original manuscript results.

The complete replication package is currently under preparation and validation.

## Data Availability and Ethics

The research uses publicly available, aggregated secondary data from Eurostat. No individual-level patient records or identifiable personal data are used.

## Citation

Citation information and a persistent Zenodo DOI will be added following the release of the validated replication package.

## License

A software license will be specified before public release.

## Repository Status

Under development — manuscript-associated research code.


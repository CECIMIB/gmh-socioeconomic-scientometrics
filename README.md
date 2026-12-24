# Socioeconomic Development and Knowledge Generation in Global Mental Health

Analytical pipeline and visualization code for the longitudinal ecological study:

> Visconti-Lopez FJ, Bendezu-Quispe G, Hernández-Páez DA, Obando-Eljadue D, Barceló-Martinez E, Picón-Jaimes YA, Lozada-Martinez ID. **Socioeconomic development and knowledge generation in global mental health**.

Developed in collaboration with the **Center for Scientific Consulting and Meta-Research in Biomedical Sciences**.

---

## Overview

This repository provides the R scripts used to process consolidated bibliographic metadata, link annual publication series with 60 country-level contextual indicators across World Bank income groups, and execute all primary and sensitivity analyses reported in the manuscript:

1. **Stratified longitudinal regressions** across four World Bank income groups (high-income, upper-middle-income, lower-middle-income, and low-income countries) over available indicator-specific observation windows.
2. **Exploratory random-effects meta-analyses** (`metafor`, restricted maximum likelihood [REML], k = 4) summarizing unstandardized slopes across income strata.
3. **Exploratory univariate random-effects meta-regressions** examining contextual and bibliometric moderators of between-group heterogeneity, with Benjamini-Hochberg false discovery rate (FDR) adjustment across analytical stages.
4. **Temporal trend sensitivity analyses** comparing unadjusted models against linear calendar-year adjustment, quadratic calendar-year adjustment, log-linear trend specifications, annualized first differences, and Newey-West heteroskedasticity- and autocorrelation-consistent (HAC) standard errors.
5. **Population-adjusted sensitivity analyses** re-estimating all primary, pooled, and time-adjusted specifications using annual publication rates per 1,000,000 inhabitants derived from official World Bank income-group population totals (1960-2023).

---

## Repository Structure

```text
.
├── 01_data_preparation.R       # Bibliographic filtering, 3-step deduplication, indicator linkage, and annual aggregation
├── 02_statistical_analysis.R   # Primary regressions, REML syntheses, meta-regressions, temporal and population-rate models
├── 03_figures.R                # Publication-ready main figures (Figures 1-3) and supplementary figures (S1-S4) at 300 dpi
├── CITATION.cff                # Citation metadata (Citation File Format 1.2.0)
├── .zenodo.json                # Zenodo archival metadata (authors, affiliations, ORCIDs, license)
├── LICENSE                     # MIT License for source code
└── .gitignore                  # Excludes local environment files and proprietary raw exports
```

---

## System Requirements

* **R** version `>= 4.4.0`
* Required CRAN packages:

```r
install.packages(c(
  "dplyr", "readr", "readxl", "stringr", "tidyr", "purrr",
  "httr", "jsonlite", "wbstats", "metafor", "sandwich",
  "lmtest", "openxlsx", "ggplot2", "patchwork", "ggrepel", "scales"
))
```

---

## Data Availability and FAIR Compliance

* **Public contextual indicators:** All 60 macro-level socioeconomic, health, inequality, and governance indicators are publicly accessible from the World Bank World Development Indicators, World Health Organization Global Health Observatory, United Nations Development Programme, United Nations World Population Prospects, Institute for Health Metrics and Evaluation (Global Burden of Disease), Varieties of Democracy (V-Dem), and Our World in Data. Complete operational definitions, measurement scales, aggregation methods, and effective temporal windows are documented in **Supplementary Material 2** of the article.
* **Bibliographic records:** Raw article-level bibliographic exports are subject to database provider licensing terms (Scopus/Elsevier) and cannot be redistributed publicly in this repository. Complete search strategies and retrieval counts across all five searched databases are provided in **Supplementary Material 1 (Table S1)**, allowing independent query replication.
* **Aggregated analytical outputs:** Complete model outputs, aggregated income-group-by-year panels (`Income_Year_EDE_Dataset`), and sensitivity estimates are openly available in **Supplementary Materials 3-7** accompanying the published article (and in `output/` when aggregated `.rds` objects are included).

---

## Reproducing the Analyses

1. Clone or download this repository and set the repository root as your working directory in R.
2. If running from raw bibliographic exports and local indicator files placed in `data/`, execute:

```r
source("01_data_preparation.R")
```

3. To estimate all statistical models and generate formatted Excel tables (`Main_Tables_1_and_2.xlsx` and `Supplementary_Material_3` through `Supplementary_Material_7` in `output/`):

```r
source("02_statistical_analysis.R")
```

4. To render all main figures (`Figure_1_PRISMA`, `Figure_2_Main_Associations`, `Figure_3_MetaRegressions`) and supplementary figures (`Supplementary_Figure_S1` through `S4`) in 300 dpi `.png` and LZW-compressed `.tif` formats in `output/figures/`:

```r
source("03_figures.R")
```

---

## License

* **Source code (`*.R`):** Licensed under the [MIT License](LICENSE).
* **Documentation and aggregated summary tables:** Licensed under [Creative Commons Attribution 4.0 International (CC BY 4.0)](https://creativecommons.org/licenses/by/4.0/).
# Investigating Health Disparities Across Pennsylvania

STAT 380 — Final Project

## Project Overview

This project uses exploratory data analysis, regression, and prediction to examine health behaviors, preventive healthcare utilization, healthcare access, and geographic health disparities across Pennsylvania census tracts.

## Data Source

- CDC PLACES Census Tract Data, 2024 release: https://data.cdc.gov/d/ai6z-tcin
- U.S. Census Bureau 2020 cartographic boundaries (downloaded using the tigris package).
- The analysis uses model-based crude prevalence estimates, not individual-level observations.

## How to Reproduce the Analysis

1. Install R, RStudio, and Quarto. For PDF output, install a LaTeX distribution if needed.
2. Place the project QMD file and this README in the same folder.
3. Install the required R packages by running the following in the R console:

```r
packages <- c("tidyverse", "sf", "tigris", "httr2",
              "broom", "sandwich", "lmtest", "spdep",
              "scales", "patchwork", "knitr")
install.packages(setdiff(packages, rownames(installed.packages())))
```

4. Restart R and open `Investigating Health Disparities Across Pennsylvania.qmd` in RStudio.
5. Click **Render** to generate the report, running all code in order.

An internet connection is required for the initial data and boundary downloads. The QMD creates the required output folders automatically.

## Project Files and Outputs

- `Investigating Health Disparities Across Pennsylvania.qmd` — report, analysis code, tables, and figures.
- `data/raw/` — cached CDC data (keep the original cached CSV for reproducibility).
- `tables/` — generated analytical results, wrangling log, and R session information.

The analysis uses a fixed random seed of 380. Generated results should be reviewed after rendering from a clean R session.

## Limitations

The data are geographically aggregated and observational. Results describe associations and predictive performance, not causal relationships.

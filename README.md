# Geography of Noise — Los Angeles

Spatial regression analysis of noise complaint patterns across Los Angeles County census tracts, using Moran's I, LISA cluster mapping, and OLS/SLM/SEM model comparison to identify socioeconomic predictors of noise burden.

## Problem

Noise complaints in Los Angeles are not randomly distributed. This analysis asks: are noise complaint rates spatially clustered, and if so, what socioeconomic variables explain that clustering after accounting for spatial autocorrelation?

## What it does

1. Joins 311 noise complaint records to 2023 ACS tract-level socioeconomic variables (income, poverty rate, renter share, housing density, age distribution, education).
2. Computes a noise complaint rate per 10,000 residents per tract.
3. Builds a queen-contiguity spatial weights matrix.
4. Runs **Global Moran's I** to confirm spatial autocorrelation.
5. Runs **LISA** (Local Indicators of Spatial Association) to map high-high and low-low clusters.
6. Fits three regression models and compares by AIC:
   - OLS (non-spatial baseline)
   - Spatial Lag Model (SLM) — accounts for spillover effects
   - Spatial Error Model (SEM) — accounts for spatially correlated errors
7. Exports coefficient tables, AIC comparison, and diagnostic plots.

## Tech stack

- R: `sf`, `spdep`, `spatialreg`, `dplyr`, `ggplot2`, `tmap`, `tigris`
- Data: MyLA311 Service Request Data (public), ACS 5-Year Estimates (Census Bureau), TIGER/Line tract boundaries via `tigris`

## Files

| File | Description |
|---|---|
| `LASoundComplains.R` | Full analysis: data loading, spatial join, Moran's I, LISA, OLS/SLM/SEM |

## Data

All source data is publicly available:
- **MyLA311** noise complaint records — [data.lacity.org](https://data.lacity.org)
- **ACS 5-Year Estimates** (B01003, B19013, B25003, B25024, S1701, S1501, B01001) — Census Bureau
- **TIGER/Line tracts** — fetched automatically via the `tigris` R package

Update the `base_dir` path at the top of the script to point to your local data folder.

## Run

```r
# Install dependencies once
install.packages(c("sf","dplyr","readr","readxl","ggplot2",
                   "tmap","spdep","spatialreg","lubridate","tigris"))

source("LASoundComplains.R")
```

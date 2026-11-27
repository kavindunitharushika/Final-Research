# Exchange Rate Volatility and Sectoral Exports in Sri Lanka

This repository contains the R code developed for the research project on exchange-rate volatility and its relationship with Sri Lanka's sectoral export performance.

## Repository contents

### Preliminary analysis
- `01_descriptive_analysis.R` – descriptive analysis and plots for sectoral exports.
- `02_deseasonalization.R` – seasonal-pattern checks and seasonal-adjustment preparation.

### Volatility modelling
- `01_stationarity_and_descriptive_analysis.R` – descriptive statistics and stationarity-related analysis.
- `02_garch_models.R` – exchange-rate return analysis and GARCH-family model estimation.
- `03_ar1_igarch_model.R` – AR(1)-IGARCH(1,1) model analysis.
- `04_return_sensitivity_analysis.R` – sensitivity analysis for exchange-rate returns.
- `05_volatility_sensitivity_analysis.R` – sensitivity analysis and comparison of volatility estimates.

## Software and R packages

The scripts use R and packages including:

- `tseries`
- `FinTS`
- `rugarch`
- `moments`
- `urca`
- `ggplot2`
- `tidyr`
- `seasonal`
- `sandwich`

Install any missing packages in R using `install.packages("package_name")`.

## Data      

The original CSV datasets are not included in this repository. Place the required CSV files in the `data/` folder, or update the file paths in the scripts to match your local data location.

Some scripts also read intermediate CSV files produced by earlier steps. Run the relevant preparation scripts first and check that the expected files exist.

**Important:** Only upload datasets if you have permission to share them publicly. The `.gitignore` file excludes CSV files in `data/` by default.

## Reproducibility note

The personal Windows file paths in the supplied scripts have been changed to relative paths beginning with `data/`. The statistical code has otherwise been preserved as supplied. Check each script's required input files before running it.

## Research progress

This repository currently covers preliminary data analysis and exchange-rate volatility modelling. The remaining sector-wise ARDL analysis, cross-sector comparison, and Export Vulnerability Index (EVI) can be added as those parts are completed.

# BLS CPI Inflation Analysis

R analysis and Shiny tooling for examining U.S. Consumer Price Index data from
the Bureau of Labor Statistics.

## Run locally

```sh
Rscript install.R
Rscript -e 'shiny::runApp("app.R", host = "127.0.0.1", port = 3838)'
```

The app downloads live CPI observations and metadata from BLS. A working
internet connection is required for each refresh.

## Reproduce the analysis

Run `0_run_analysis.R` from the repository root. It downloads and formats the
current CPI data, loads shared chart helpers, and writes graphics into
`graphics/`.

- `scripts/01_download_cpi_data.R` contains BLS ingestion and weight joins.
- `scripts/02_graphic_scripts.R` contains calculation and plotting helpers.
- `app.R` contains the interactive distribution ridgeline explorer.

## Methodology

- Most calculations use seasonally adjusted CPI series.
- Annualized values compound monthly or multi-month changes over 12 months.
- The Shiny distribution plot uses the Cleveland Fed median-CPI component set
  and trims by relative component weight.
- Component weights prefer BLS `cu.aspect` I1 data, with R1 and equal-weight
  fallbacks for unavailable weight data.

## Binder

mybinder.org
[![Binder](https://mybinder.org/badge_logo.svg)](https://mybinder.org/v2/gh/denicomc/BLS-CPI-Inflation-Analysis/HEAD)

gesis.mybinder.org
[![Binder](https://gesis.mybinder.org/badge_logo.svg)](https://gesis.mybinder.org/v2/gh/denicomc/BLS-CPI-Inflation-Analysis/HEAD?urlpath=/doc/tree/https://github.com/denicomc/BLS-CPI-Inflation-Analysis/blob/main/app.R)

# Material deprivation in Zimbabwe

Open `Material_Deprivation.Rproj` in RStudio (R 4.6.1) and run `source("main.R")`.

This source-only project reproduces the analysis of Afrobarometer Zimbabwe Round 10 (2024). The latest supplied run completed and all four model specifications passed the revised numerical checks. The original strict absolute covariance comparison remains flagged for the broader threshold; independent final-iterate covariance and marginal standard-error checks pass. No original PSU/stratum crosswalk was available.

The project does not distribute survey records. It reconstructs the sample using the official release, checking 1,079 respondents, 74 district identifiers and the sample fingerprint. If automatic acquisition fails, download the official file and place it in `data/raw/R10.sav` or `data/raw/R10.csv`. Set `download_missing_data <- FALSE` to use local files.

Official data: https://www.afrobarometer.org/survey-resource/zimbabwe-round-10-data-2024/

Data policy: https://www.afrobarometer.org/data/data-usage-and-access-policy/

Outputs are generated under `outputs/run_.../`, including tables, SVG figures, diagnostics and sensitivity checks. Inspect `diagnostics/run_status.txt`, `diagnostics/package_check_summary.csv`, and `diagnostics/verified_design_status.txt`. The project may install packages on first use. `show_tables`, `show_details`, `show_plots`, `use_duckdb`, `use_packages` and `save_lockfile` control execution and display.

The primary estimator retains household-adjusted survey weights and district-clustered covariance.
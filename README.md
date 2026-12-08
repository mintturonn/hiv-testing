# HIV testing coverage in the United States, 2000–2025

Code and data for a Bayesian cohort model of HIV testing coverage in the United States, by sex,
sexual behavior among men (MSW, MSM), age and HIV testing need. The model is written in Stan and
run from R with rstan.


## How to run
Open `hiv-testing.Rproj` and source `run_all.R`.
- `refit <- TRUE` fits the three frequent-tester scenarios (main, H1, H2): 4 chains × 4,000
  iterations (2,000 warm-up), several hours per scenario.
- `refit <- FALSE` makes figures and tables from fits already saved in the project folder.

Fits (`fit_test_model_recent_*.RDS`) and outputs (`output*/`) are written to the project folder
and are not kept in the repository.

R packages: here, rstan, posterior, tidyverse, readxl, reshape2, scales
(tidycensus only if the cached ACS files in `data/` are removed).



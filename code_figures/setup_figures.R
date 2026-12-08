## setup_figures.R -- shared setup for all figure/table scripts
## Sourced by run_figures.R. Needs, from the calibration session (base_model_sex-temp.R):
##   fit_test_model, fit_years, data_test, report_year, and calibration data objects
##   (d_brfss_f/m, d_nhbs_msm, d_popsize_f/m, testvol_*, age_groups).
## If run standalone, fit_test_model and fit_years are read from disk.

library(here)
library(dplyr)
library(tidyr)
library(readr)
library(tibble)
library(stringr)
library(ggplot2)
library(scales)
library(rstan)
library(tidycensus)

source(here("code/acs_fun.R"))
source(here("code/figure_specs.R"))
source(here("code/table_fun.R"))

if (!exists("fit_test_model")) fit_test_model <- readRDS(here("fit_test_model_recent_main.RDS"))
if (!exists("fit_years"))      fit_years      <- readRDS(here("fit_years.RDS"))
if (!exists("report_year"))    report_year    <- 2025
stopifnot(length(fit_years) == fit_test_model@par_dims$pr_tested[3], report_year %in% fit_years)

pops3 <- c("Women", "MSW", "MSM")
ages7 <- c("15-24", "25-34", "35-44", "45-54", "55-64", "65-74", "75+")
yr_lab <- as.character(report_year)

## ---- Output locations: ONE place to (re)number figures -------------------
# out_root / csv_root can be set before sourcing (e.g. "output_flex" for a sensitivity run)
if (!exists("out_root")) out_root <- "output"
if (!exists("csv_root")) csv_root <- "output_csv"
for (d in c("main", "supp", "checks")) dir.create(here(out_root, d), showWarnings = FALSE, recursive = TRUE)
dir.create(here(csv_root), showWarnings = FALSE, recursive = TRUE)

fig_files <- c(
  # Main manuscript (figure file)
  fig1A  = "main/fig1A_ever_tested_trend.png",
  fig1B  = "main/fig1B_tested12m_higher_need_trend.png",
  fig2A  = "main/fig2A_ever_tested_higher_need.png",
  fig2B  = "main/fig2B_ever_tested_lower_need.png",
  fig3A  = "main/fig3A_tested12m_higher_need.png",
  fig3B  = "main/fig3B_tested12m_lower_need.png",
  fig4A  = "main/fig4A_reason_prep.png",
  fig4B  = "main/fig4B_reason_pregnancy.png",
  fig4C  = "main/fig4C_reason_selftest.png",
  # Supplement: calibration and comparison to data
  figS6A  = "supp/figS6A_calib_12m_msw_women.png",
  figS6B  = "supp/figS6B_calib_12m_men_brfss.png",
  figS7   = "supp/figS7_calib_12m_msm_nhbs.png",
  figS8   = "supp/figS8_calib_36m_brfss.png",
  figS9   = "supp/figS9_calib_ever_tested_by_need.png",
  figS10A = "supp/figS10A_ever_tested_msw_women.png",
  figS10B = "supp/figS10B_ever_tested_men_brfss.png",
  figS11  = "supp/figS11_test_volume.png",
  # Supplement: parameters
  figS12  = "supp/figS12_initial_ever_tested.png",
  figS13A = "supp/figS13A_first_test_prob_higher_need.png",
  figS13B = "supp/figS13B_first_test_prob_lower_need.png",
  figS14A = "supp/figS14A_subsequent_testing_gt12m_higher_need.png",
  figS14B = "supp/figS14B_subsequent_testing_gt12m_lower_need.png",
  figS14C = "supp/figS14C_recent_state_testing_probability.png",
  # Supplement: additional results
  figS15  = "supp/figS15_subsequent_testing_event_share.png",
  # Checks (not in the paper)
  check_pop        = "checks/check_population.png",
  check_12m_all    = "checks/check_tested12m_all_trend.png",
  check_12m_lower  = "checks/check_tested12m_lower_need_trend.png"
)
fig_path <- function(key) {
  if (!key %in% names(fig_files)) stop("Unknown figure key: ", key)
  here(out_root, fig_files[[key]])
}
csv_path <- function(name) here(csv_root, paste0(name, "_", yr_lab, ".csv"))

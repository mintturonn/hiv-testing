
library(here)

##
## refit = TRUE # fit the Stan model for the three frequent-tester scenarios
refit = FALSE # make figures and tables from fits saved in the project folder.
####             
##
## 

scen_names <- c("main", "H1", "H2")

if (refit) {
  # each run: data -> Stan fit -> figures/tables in output_recent_<scenario>/ and output_csv_recent_<scenario>/
  for (scenario in 1:3) source(here("stan_model/base_model_sex-recent.R"))
} else {
  # data setup only: run the driver up to compiling the model
  driver <- parse(here("stan_model/base_model_sex-recent.R"))
  for (expr in driver) {
    if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
        identical(expr[[2]], as.name("test_model"))) break
    eval(expr, envir = .GlobalEnv)
  }
  fit_years   <- readRDS(here("fit_years.RDS"))
  report_year <- 2025
  for (sc in 1:3) {
    data_test$scenario <- sc
    fit_test_model <- readRDS(here(paste0("fit_test_model_recent_", scen_names[sc], ".RDS")))
    out_root <- paste0("output_recent_", scen_names[sc])
    csv_root <- paste0("output_csv_recent_", scen_names[sc])
    source(here("code_figures/run_figures.R"))
    rm(fit_test_model); gc()
  }
}

# figures and tables comparing the three scenarios
refresh_scenario_summaries <- TRUE
source(here("code_figures/scenario_main_figures.R"))
source(here("code_figures/scenario_comparison.R"))
source(here("code_figures/p_recent_summary.R"))

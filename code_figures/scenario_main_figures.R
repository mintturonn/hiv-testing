## scenario_main_figures.R -- Figures 2 and 3 with the three assumptions about frequent testers side by side
## Frequent testers: people tested in the past 12 months who are more likely than others to be tested again
## within the next year. Assumptions: vary by need (main analysis) | only in higher need | equal across need.
## Run after the three scenario fits exist (fit_test_model_recent_main/H1/H2.RDS). The fits are read one at a
## time (about 1.5 GB each); the small summary table is saved so the figures can be redrawn without the fits.
## Outputs: output_csv_scenarios/scenario_need_summaries_<year>.csv
##          output_scenarios/fig2A_scen_ever_higher_need.png, fig2B_scen_ever_lower_need.png,
##          output_scenarios/fig3A_scen_tested12m_higher_need.png, fig3B_scen_tested12m_lower_need.png

library(here)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(ggplot2)
library(rstan)
source(here("code/figure_specs.R"))
source(here("code/table_fun.R"))            # fit_summary()
source(here("code_figures/scenario_bar.R")) # scenario_bar_plot()

if (!exists("report_year")) report_year <- 2025
fit_years <- readRDS(here("fit_years.RDS"))
pops3 <- c("Women", "MSW", "MSM")
scens <- c(main = "Vary by need (main analysis)", H1 = "Only in higher need", H2 = "Equal across need")
pars  <- c("pr_tested_r2", "pr_tested_r1", "pr_rec_tested_r2", "pr_rec_tested_r1")

dir.create(here("output_scenarios"), showWarnings = FALSE)
dir.create(here("output_csv_scenarios"), showWarnings = FALSE)
summ_file <- here("output_csv_scenarios", paste0("scenario_need_summaries_", report_year, ".csv"))

fit_files <- here(paste0("fit_test_model_recent_", names(scens), ".RDS"))
stopifnot(all(file.exists(fit_files)))
cache_stale <- !file.exists(summ_file) ||
  any(file.info(fit_files)$mtime > file.info(summ_file)$mtime)
if (cache_stale || isTRUE(get0("refresh_scenario_summaries"))) {
  summ <- bind_rows(lapply(names(scens), function(sc) {
    message("Reading fit: ", sc)
    fit <- readRDS(here(paste0("fit_test_model_recent_", sc, ".RDS")))
    out <- bind_rows(lapply(pars, function(p)
      fit_summary(fit, p, pops3, fit_years) %>%
        filter(t == report_year) %>%
        transmute(scenario = sc, parameter = p, population, age, X2.5., X50., X97.5.)))
    rm(fit); gc()
    out
  }))
  write_csv(summ, summ_file)
} else {
  summ <- read_csv(summ_file, show_col_types = FALSE)
}

plot_par <- function(p) {
  summ %>%
    filter(parameter == p) %>%
    mutate(scenario = factor(scens[scenario], levels = scens)) %>%
    scenario_bar_plot()
}
save_scen <- function(p, file) ggsave(here("output_scenarios", file), p, width = 25, height = 11, units = "cm", dpi = 300, bg = "white")

save_scen(plot_par("pr_tested_r2"),     "fig2A_scen_ever_higher_need.png")
save_scen(plot_par("pr_tested_r1"),     "fig2B_scen_ever_lower_need.png")
save_scen(plot_par("pr_rec_tested_r2"), "fig3A_scen_tested12m_higher_need.png")
save_scen(plot_par("pr_rec_tested_r1"), "fig3B_scen_tested12m_lower_need.png")
message("Scenario versions of Figures 2-3 written to output_scenarios/")

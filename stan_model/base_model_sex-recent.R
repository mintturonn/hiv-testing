## RECENT-TESTING MODEL: flexible model + time since last test (persistence of testing)
## model = stan_model/base_model_sex_risk_recent.stan
## Set the scenario before sourcing (default 1):
##   0 = no persistence (reproduces the flexible model; for checking)
##   1 = main: persistence estimated separately for higher and lower need
##   2 = H1: persistence only in the higher-need group
##   3 = H2: same persistence in both need groups
if (!exists("scenario")) scenario <- 1
scen_name <- c("none", "main", "H1", "H2")[scenario + 1]

library(here)
library(rstan)
library(readxl)
library(reshape2)
library(posterior)
library(tidyverse)
library(scales)

#  rm(list = ls())
#  .rs.restartR()

yrs0 <- 2000:2025
timespan <- length(yrs0)
tstep = 0.5
timestep <- timespan*(1/tstep) + 1
yrs <- seq(yrs0[1], tail(yrs0, 1) + 1, by=tstep)
year_idx <- c(1L, rep(seq_len(timespan), each=1/tstep))
age_groups <- 7
nhanes_risk_year <- 2009 # pooled NHANES cycles 2003-04 to 2015-16; fieldwork mid-point ~1 Jan 2010 = end of model year 2009
gen_groups <- 3

source(here("code/calibration_data.R"))
source(here("code/calibration_data_2.R"))

tlength <- seq(1 + 1/tstep, timestep, by=1/tstep)
tlength_3yr <- tlength[3:timespan]
n_years <- length(tested_f[1,]) 


init_fun <- function() { list(
  beta_scr_a = array(rbeta(4*3, 20, 100), dim = c(4, gen_groups)),
  age_slope  = rnorm(3, -0.7, 0.1),
  p_recent   = matrix(rbeta(6, 70, 30), 3, 2),
  gamma_rr2_w = rgamma(1,9000,9000),
  gamma_rr3_w = rgamma(1,9000,9000),
  gamma_rr4_w = rgamma(1,9000,9000),
  gamma_rr5_w = rgamma(1,9000,9000),
  gamma_rr2_msw = rgamma(1,9000,9000),
  gamma_rr3_msw = rgamma(1,9000,9000),
  gamma_rr4_msw =  rgamma(1,9000,9000),
  gamma_rr5_msw =  rgamma(1,9000,9000),
  gamma_rr2_msm = rgamma(1,9000,9000),
  gamma_rr3_msm =  rgamma(1,9000,9000),
  gamma_rr4_msm =  rgamma(1,9000,9000),
  gamma_rr5_msm = rgamma(1,9000,9000),
  rr_rep_a = array(rgamma(4*3, 150,100), dim = c(4, gen_groups)),
  rr2020 = rbeta(3,500,100) ) }




aging = c(1/10, 1/10, 1/10, 1/10, 1/10, 1/10) # c(0, 0, 0, 0, 0, 0) #
# data for Stan
data_test <- list( n0 = n0, bp0 = b0, ag = age_groups, d=2, r=2, s=gen_groups, gamma = 1, 
                  aging = aging, timespan = timespan, timestep = timestep, year_idx=year_idx, tstep = tstep, popgr=popgr, 
                  # yrs= c(rep(1999:2024, each=2)), yrs0= c(1999:2024), tlength=tlength, tlength_3yr=tlength_3yr,
                  yrs=yrs, yrs0=yrs0, tlength=tlength, tlength_3yr=tlength_3yr,
                  risk_pr = risk_pr, risk_ageout=risk_ageout, d_denom = d_denom,  d_denom2 = d_denom2, d_denom3 = d_denom3,
                  beta_testcov = c(15,10), #c(3.3, 2.6),
                  d_tested_f_r1=d_tested_f_r1, d_tested_f_r2 = d_tested_f_r2,  d_tested_m_r1=d_tested_m_r1, d_tested_m_r2 = d_tested_m_r2,
                   d_testvol = c(testvol_2019,testvol_2020,testvol_2021), mort=mort,
                  d_tested_f = tested_f, d_tested_m = tested_m, d_tested_msm = tested_msm,
                  d_tested_f2 = tested_f2, d_tested_m2 = tested_m2, d_tested_msm2 = tested_msm2,
                  d_tested_f3 = tested_f3,  d_tested_men3 = tested_m3,
                  d_tested_recent_f2 = tested_recent_f2, d_tested_recent_m2 = tested_recent_m2, 
                  d_tested_recent_msm2 = tested_recent_msm2, d_tested_recent_msm = tested_recent_msm,
                  d_tested_recent_f3 = tested_recent12m_f3,  d_tested_recent_men3 = tested_recent12m_m3,
                  d_tested_36m_f3 = tested_recent36m_f3,  d_tested_36m_men3 = tested_recent36m_m3,
                  log_rr_f  = c(0.89, 1.19, 1.02, 1.23, 1.22),
                  log_rr_m = c(1.25, 1.61, 1.42, 1.55, 1.79),
                  dv = match(seq(2000, 2016, by=2), yrs0), # NHANES
                  dmsmv = match(c(2008,2011,2014,2017,2021), yrs0), # NHBS
                  # NHANES higher/lower-need ever-tested: pooled across survey cycles -> mid-point year
                  idx_nhanes_risk = match(nhanes_risk_year, yrs0),
                  dm=match(2011:2019, yrs0),
                  scenario = scenario ) 


# quick end-to-end test first: set niter <- 300; warmup_iter <- 200 (results not for reporting)
niter <- 4000
warmup_iter <- 2000

test_model <- stan_model(here("stan_model/base_model_sex_risk_recent.stan"))

set.seed(121314)   # initial values (init_fun) use R's random numbers; fixes them so reruns match
fit_test_model <- sampling(
  test_model,
  data = data_test,
  iter = niter,
  warmup = warmup_iter,
  chains = 4,
  cores = 4,
  init = init_fun,
  control = list(adapt_delta = 0.99),
  seed = 121314
)

# fit_df <- as.data.frame(fit_test_model)  # not used downstream; very large (all transformed parameters)

# convergence check for the estimated parameters
print(fit_test_model, pars = c("beta_scr_a", "age_slope", "gamma_rr2_w", "gamma_rr5_w", "gamma_rr2_msw", "gamma_rr5_msw", "gamma_rr2_msm", "gamma_rr5_msm", "rr_rep_a", "rr_lr_w", "rr_lr_msw", "rr_lr_msm", "rr_lr2_w", "rr_lr2_msw", "rr_lr2_msm", "p_recent", "rr2020", "bp0_rr"))

saveRDS(fit_test_model, file = here(paste0("fit_test_model_recent_", scen_name, ".RDS")))
fit_years <- data_test$yrs0               # 2000:2025; use for all figure/table year labels
saveRDS(fit_years, file = here("fit_years.RDS"))

#### FIGURES AND TABLES (use fit_test_model, fit_years, data_test from this session)
report_year <- 2025
out_root <- paste0("output_recent_", scen_name); csv_root <- paste0("output_csv_recent_", scen_name)
source(here("code_figures/run_figures.R"))

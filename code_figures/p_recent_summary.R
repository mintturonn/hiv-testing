## p_recent_summary.R -- posterior summaries of p_recent for the three frequent-tester assumptions
##
## p_recent: annual probability of being tested among people tested in the past 12 months,
## by population (women, MSW, MSM) and need group. Constant across ages and calendar years.
## Prints median and 95% interval for the p_recent values each run actually uses, and the ratio of
## posterior SD to prior SD (Beta(2,2), SD 0.224): near 1 = data add little; well below 1 = informed.
## Reads the three fits one at a time. Run from the project folder:
##   source(here::here("code_figures/p_recent_summary.R"))
## Output: output_csv_scenarios/p_recent_summary.csv

library(here)
library(rstan)

grp  <- c("Women", "MSW", "MSM")
runs <- data.frame(file  = c("fit_test_model_recent_main.RDS", "fit_test_model_recent_H1.RDS", "fit_test_model_recent_H2.RDS"),
                   label = c("Vary by need (main)", "Only in higher need", "Equal across need"),
                   scen  = 1:3)
prior_sd <- sqrt(2 * 2 / ((2 + 2)^2 * (2 + 2 + 1)))   # Beta(2,2)

res <- do.call(rbind, lapply(seq_len(nrow(runs)), function(j) {
  message("Reading ", runs$file[j])
  fit <- readRDS(here(runs$file[j]))
  pr  <- rstan::extract(fit, pars = "p_recent")$p_recent   # draws x 3 populations x 2 need groups
  rm(fit); gc()
  # columns used by each run (p_rec_eff in the Stan code): main = lower (1) and higher (2);
  # only in higher need = column 2; equal across need = column 2 applied to both groups.
  # Unused columns only sample the prior and are not reported.
  cols <- if (runs$scen[j] == 1) 1:2 else 2
  need <- if (runs$scen[j] == 1) c("Lower need", "Higher need") else
          if (runs$scen[j] == 2) c(NA, "Higher need") else c(NA, "Both need groups")
  do.call(rbind, lapply(1:3, function(k) do.call(rbind, lapply(cols, function(c) {
    x <- pr[, k, c]
    data.frame(Assumption = runs$label[j], Population = grp[k], Need = need[c],
               Median = round(median(x), 2),
               Lower95 = round(unname(quantile(x, 0.025)), 2),
               Upper95 = round(unname(quantile(x, 0.975)), 2),
               SD_ratio_to_prior = round(sd(x) / prior_sd, 2))
  }))))
}))
rownames(res) <- NULL
print(res)
dir.create(here("output_csv_scenarios"), showWarnings = FALSE)
write.csv(res, here("output_csv_scenarios", "p_recent_summary.csv"), row.names = FALSE)
message("Saved output_csv_scenarios/p_recent_summary.csv")

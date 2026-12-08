## supp_results.R -- Figure S15 and Tables S8-S9 (numbers of people), total people tested
## Requires setup_figures.R.

pop_rep <- get_acs_pop(report_year)   # ACS population, report year
# higher-need proportions: same values used in the model
risk_pr_mat <- if (exists("data_test")) as.matrix(data_test$risk_pr) else as.matrix(risk_pr)
data.frame(risk_pr_mat) %>%
  setNames(pops3) %>%
  mutate(age = ages7) %>%
  pivot_longer(all_of(pops3), names_to = "population", values_to = "risk") -> risk_pr_long
# recompute here (supp_calibration_figures.R reuses some of the same object names for other outputs)
smr_12m_all <- fit_summary(fit_test_model, "pr_rec_tested", pops3, fit_years)
smr_12m_r2  <- fit_summary(fit_test_model, "pr_rec_tested_r2", pops3, fit_years)

#############################################################################
# Repeat testing (Fig S15): share of testing events that are repeat tests
smr_rep <- as.data.frame(summary(fit_test_model, pars = "prop_retest", probs = c(0.025, 0.5, 0.975))$summary)
idx <- strcapture("^.*\\[([0-9]+),([0-9]+),([0-9]+),([0-9]+)\\]$", rownames(smr_rep),
                  list(ag = integer(), s = integer(), c = integer(), y = integer()))
smr_rep$age <- ages7[idx$ag]
smr_rep$population <- pops3[idx$s]
smr_rep$hiv_test <- c("lower", "higher")[idx$c]
smr_rep$t <- fit_years[idx$y]
colnames(smr_rep) <- make.names(colnames(smr_rep))

smr_rep %>%
  filter(t == report_year) %>%
  ggplot(aes(x = factor(t), y = X50., colour = hiv_test, fill = hiv_test)) +
  geom_pointrange(aes(ymin = X2.5., ymax = X97.5.), position = position_dodge(width = 0.3)) +
  facet_grid(~ population + age) +
  scale_x_discrete(breaks = yr_lab, labels = yr_lab) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  labs(y = "Subsequent testing events\nas a percentage of all testing events", x = "Year",
       colour = "HIV testing need", fill = "HIV testing need") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        legend.position = "bottom") -> p_rep
ggsave(fig_path("figS15"), p_rep, width = 30, height = 10, units = "cm", bg = "white")

#############################################################################
# TOTALS (people), propagated over posterior draws
draws_at_year <- function(parameter, smr) {
  posterior::as_draws_df(fit_test_model, variable = parameter) %>%
    as_tibble() %>%
    mutate(.draw = row_number()) %>%
    select(.draw, starts_with(paste0(parameter, "["))) %>%
    pivot_longer(-.draw, names_to = "param", values_to = "pr_rec") %>%
    left_join(smr %>% select(param, age, population, t), by = "param") %>%
    filter(t == report_year) %>%
    left_join(pop_rep %>% select(age, population, pop), by = c("age", "population")) %>%
    left_join(risk_pr_long, by = c("age", "population"))
}

totals_table <- function(dl, value_fun) {
  dl <- dl %>% mutate(v = value_fun(pr_rec, risk, pop))
  overall <- dl %>% group_by(.draw) %>% summarize(total_test = sum(v), .groups = "drop") %>%
    summ_draws() %>% select(-mean) %>% to_millions_sig_chr(sig = 2) %>%
    mutate(Section = "Overall", Population = NA_character_, Age = NA_character_)
  by_pop <- dl %>% group_by(.draw, population) %>% summarize(total_test = sum(v), .groups = "drop") %>%
    summ_draws(population) %>% select(-mean) %>% to_millions_sig_chr(sig = 2) %>%
    rename(Population = population) %>% mutate(Section = "By population", Age = NA_character_)
  by_pop_age <- dl %>% group_by(.draw, population, age) %>% summarize(total_test = sum(v), .groups = "drop") %>%
    summ_draws(population, age) %>% select(-mean) %>% to_millions_sig_chr(sig = 2) %>%
    rename(Population = population, Age = age) %>% mutate(Section = "By population and age")
  bind_rows(overall, by_pop, by_pop_age) %>%
    select(Section, Population, Age, `Median (millions)`, `LL 2.5% (millions)`, `UL 97.5% (millions)`) %>%
    arrange(Population, Age)
}

# Higher-need people tested (Table S8) and not tested (Table S9)
dl_r2 <- draws_at_year("pr_rec_tested_r2", smr_12m_r2)
stopifnot(!anyNA(dl_r2$pop), !anyNA(dl_r2$risk))
supp_tested_hr     <- totals_table(dl_r2, function(p, r, n) p * r * n)
supp_not_tested_hr <- totals_table(dl_r2, function(p, r, n) (1 - p) * r * n)
write_csv(supp_tested_hr,     csv_path("tableS8_higher_need_tested_millions"))
write_csv(supp_not_tested_hr, csv_path("tableS9_higher_need_not_tested_millions"))

# All people tested in the report year (abstract: "~X million people tested")
dl_all <- draws_at_year("pr_rec_tested", smr_12m_all)
supp_tested_all <- totals_table(dl_all, function(p, r, n) p * n)
write_csv(supp_tested_all, csv_path("total_people_tested_millions"))

print(supp_tested_all %>% filter(Section != "By population and age"))
print(supp_not_tested_hr %>% filter(Section != "By population and age"))

#############################################################################

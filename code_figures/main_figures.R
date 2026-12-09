## main_figures.R -- manuscript Figures 1-4 (figure file) and Tables S6-S7 (percent)
##   Fig 1A ever tested trend; Fig 1B tested in past 12 months (higher need) trend
##   Fig 2A/B ever tested in report year, higher/lower need
##   Fig 3A/B tested in past 12 months in report year, higher/lower need
##   Fig 4A/B/C share of people tested due to PrEP / pregnancy / self-test (latest data years)
## Requires setup_figures.R.

#############################################################################
# FIGURE 1: trends 2000-report_year
x_rng <- range(fit_years)

# higher-need proportions: same values used in the model (also used in supp_results.R)
risk_pr_mat <- if (exists("data_test")) as.matrix(data_test$risk_pr) else as.matrix(risk_pr)
data.frame(risk_pr_mat) %>%
  setNames(pops3) %>%
  mutate(age = ages7) %>%
  pivot_longer(all_of(pops3), names_to = "population", values_to = "risk") -> risk_pr_long

trend_plot <- function(df) {
  df %>%
    ggplot(aes(x = t)) +
    geom_ribbon(aes(ymin = X2.5., ymax = X97.5.), alpha = 0.35) +
    geom_line(aes(y = X50.), linewidth = 0.5) +
    facet_grid(population ~ age) +
    scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
    geom_vline(xintercept = 2024.5, linetype = "dashed", colour = "grey60") +   # end of calibration data
    scale_x_continuous(breaks = seq(2000, 2025, by = 5)) +
    coord_cartesian(xlim = x_rng) +
    labs(x = "Year", y = "Proportion") + mytheme3 +
    theme(legend.position = "none", axis.text.x = element_text(size = 8, angle = 90, hjust = 1, vjust = 0.5), panel.spacing.x = unit(0.4, "cm"))
}

################################
# Ever tested: Fig 1A, Table S6
smr_pred <- fit_summary(fit_test_model, "pr_tested", pops3, fit_years)
p_ever_tested2 <- trend_plot(smr_pred)
ggsave(fig_path("fig1A"), p_ever_tested2, width = 28, height = 12, units = "cm", bg = "white")
pred_table_perc(data = smr_pred, year = report_year, filename = paste0("tableS6_ever_tested_", yr_lab, ".csv"))

################################
# Tested in past 12 months, all
smr_testrisk_all <- fit_summary(fit_test_model, "pr_rec_tested", pops3, fit_years)
p_rec_tested_all <- trend_plot(smr_testrisk_all)
ggsave(fig_path("check_12m_all"), p_rec_tested_all, width = 20, height = 10, units = "cm", bg = "white")
pred_table_perc(data = smr_testrisk_all, year = report_year, filename = paste0("tested12m_all_", yr_lab, ".csv"))

# Higher testing need: Fig 1B, Table S7
smr_testrisk_r2 <- fit_summary(fit_test_model, "pr_rec_tested_r2", pops3, fit_years)
p_rec_tested_r2 <- trend_plot(smr_testrisk_r2)
ggsave(fig_path("fig1B"), p_rec_tested_r2, width = 28, height = 12, units = "cm", bg = "white")
pred_table_perc(data = smr_testrisk_r2, year = report_year, filename = paste0("tableS7_tested12m_higher_need_", yr_lab, ".csv"))

# Lower testing need (not saved; for checking)
smr_testrisk_r1 <- fit_summary(fit_test_model, "pr_rec_tested_r1", pops3, fit_years)
p_rec_tested_r1 <- trend_plot(smr_testrisk_r1)
ggsave(fig_path("check_12m_lower"), p_rec_tested_r1, width = 20, height = 10, units = "cm", bg = "white")


#############################################################################
# FIGURES 2 and 3: report year, by testing need (A higher, B lower), population and age
bar_plot <- function(parameter) {
  fit_summary(fit_test_model, parameter, pops3, fit_years) %>%
    filter(t == report_year) %>%
    mutate(population = factor(population, levels = c("MSM", "MSW", "Women"))) %>%
    ggplot() +
    geom_col(aes(x = age, y = 100, fill = "Not tested"), width = 0.7, alpha = 0.5) +
    geom_col(aes(x = age, y = 100 * X50., fill = "Tested"), width = 0.7, alpha = 0.5) +
    geom_errorbar(aes(x = age, ymin = 100 * X2.5., ymax = 100 * X97.5.), width = 0.1) +
    facet_wrap(~population, ncol = 3) +
    coord_cartesian(ylim = c(0, 100)) +
    labs(x = "Age group", y = "Percent") +
    scale_fill_manual(values = c("Not tested" = "steelblue3", "Tested" = "navy")) +
    mytheme3 +
    theme(legend.position = "bottom",
          axis.text.x = element_text(angle = 45, size = 9, hjust = 1, vjust = 1.5),
          panel.spacing = unit(0.5, "cm"),
          axis.text.y = element_text(hjust = 1)) +
    guides(fill = guide_legend(title = NULL))
}

save_bar <- function(p, key) ggsave(fig_path(key), p, width = 25, height = 10, units = "cm", bg = "white")

# Figure 2: ever tested; A = higher need (r2), B = lower need (r1)
save_bar(bar_plot("pr_tested_r2"), "fig2A")
save_bar(bar_plot("pr_tested_r1"), "fig2B")

# Figure 3: tested in past 12 months (people); A = higher need, B = lower need
save_bar(bar_plot("pr_rec_tested_r2"), "fig3A")
save_bar(bar_plot("pr_rec_tested_r1"), "fig3B")


#############################################################################
# FIGURE 4: reasons for testing
# (pregnancy upper bound 100% coverage, lower 80% [Table S5]; births/PrEP 2022; self-test 2023)
pop22 <- get_acs_agegroups(2022)
pop23 <- get_acs_agegroups(2023)


################################################
# Pregnancy (2022 births)
prg_cov_ll <- 0.80   # lower: 80% of pregnant people tested (Table S5)
prg_cov_ul <- 1.00   # upper: all pregnant people tested (Table S5)

read.csv(here("data/prg_data_ests.csv")) %>%
  filter(year == 2022) %>%
  select(age, births) %>%
  left_join(pop22[pop22$population == "Women", ], by = c("age")) -> preg_2022

smr_testrisk_all %>%
  filter(t == 2022 & population == "Women") %>%
  left_join(preg_2022, by = c("age")) %>%
  arrange(age) %>%
  mutate(tested_lo = pop * X2.5.,          # fewest people tested
         tested_hi = pop * X97.5.,         # most people tested
         testll_pr = prg_cov_ll * births / tested_hi,
         testul_pr = prg_cov_ul * births / tested_lo,
         range_label = paste0(round(100 * testll_pr, 1), "–", round(100 * testul_pr, 1), "%")) %>%
  filter(!is.na(births)) -> prg_tab
print(prg_tab %>% select(age, births, testll_pr, testul_pr))

prg_tab %>%
  ggplot() +
  geom_errorbar(aes(x = age, ymin = testll_pr, ymax = testul_pr), linewidth = 2, width = 0.1, color = "darkorange") +
  geom_text(aes(x = age, y = testul_pr + 0.05, label = range_label),
            vjust = 0.3, hjust = 0.3, size = 4, show.legend = FALSE, color = "darkorange") +
  labs(x = "", y = "") +
  scale_y_continuous(labels = scales::percent_format()) +
  mytheme2.5 -> plot_prg
ggsave(fig_path("fig4B"), plot_prg, width = 15, height = 13, units = "cm", bg = "white")

################################################
# PrEP (2022): 70-89% of PrEP users tested at least once in a year (revised after co-author comment)
prep_cov_ll <- 0.70   # lower: 70% of PrEP users tested
prep_cov_ul <- 0.89   # upper: 89% of PrEP users tested
read.csv(here("data/PrEP-2022.csv"), skip = 7) %>%
  filter(Sex != "Male") %>%
  mutate(age = if_else(Age.Group == "13-24", "15-24", Age.Group),
         population = Sex,
         cases = as.numeric(gsub(",", "", Cases))) %>%
  select(age, population, cases) %>%
  left_join(pop22, by = c("age", "population")) -> prep_2022

smr_testrisk_all %>%
  filter(t == 2022) %>%
  left_join(prep_2022, by = c("age", "population")) %>%
  arrange(population, age) %>%
  mutate(test_ll = pop * X2.5.,
         test_ul = pop * X97.5.,
         testll_pr = prep_cov_ll * cases / test_ul,   # fewest PrEP users tested / most people tested (97.5th pct)
         testul_pr = prep_cov_ul * cases / test_ll,   # most PrEP users tested / fewest people tested (2.5th pct)
         range_label = paste0(round(100 * testll_pr, 1), "–", round(100 * testul_pr, 1), "%")) %>%
  filter(!is.na(cases)) -> prep_tab
print(prep_tab %>% select(population, age, cases, testll_pr, testul_pr))

prep_tab %>%
  ggplot() +
  geom_errorbar(aes(x = age, ymin = testll_pr, ymax = testul_pr, color = population), linewidth = 2, width = 0.1) +
  geom_text(aes(x = age, y = testul_pr + 0.01, label = range_label, color = population),
            vjust = 0.3, hjust = 0.5, size = 4, show.legend = FALSE) +
  scale_x_discrete(expand = expansion(add = 0.8)) +
  scale_color_manual(values = c("#009999", "#800080", "darkorange")) +
  scale_y_continuous(labels = scales::percent_format()) +
  facet_wrap(~population, ncol = 3) +
  labs(x = "", y = "") +
  mytheme2.5 + theme(legend.position = "none") -> plot_prep
ggsave(fig_path("fig4A"), plot_prep, width = 30, height = 13, units = "cm", bg = "white")

################################################
# Self-test (2023): 175,488 people received a self-test
smr_testrisk_all %>%
  filter(t == 2023) %>%
  left_join(pop23, by = c("age", "population")) %>%
  mutate(testll = pop * X2.5., test = pop * X50., testul = pop * X97.5.) -> all_test

data.frame(testul_pr = 175488 / sum(all_test$testll),
           testll_pr = 175488 / sum(all_test$testul)) %>%
  mutate(range_label = paste0(round(100 * testll_pr, 1), "–", round(100 * testul_pr, 1), "%")) -> st_tab
print(st_tab)

st_tab %>%
  ggplot() +
  geom_errorbar(aes(x = "", ymin = testll_pr, ymax = testul_pr), linewidth = 2, width = 0.1) +
  geom_text(aes(x = "", y = testul_pr + 0.005, label = range_label),
            vjust = 0.3, hjust = 0.3, size = 5, show.legend = FALSE) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 0.02)) +
  labs(x = "", y = "") +
  mytheme2.5 + theme(legend.position = "none") -> plot_st
ggsave(fig_path("fig4C"), plot_st, width = 10, height = 13, units = "cm", bg = "white")

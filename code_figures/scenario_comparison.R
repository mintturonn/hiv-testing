## scenario_comparison.R -- compare the three assumptions about the increased testing probability after a
## recent HIV test (beta^R; supplement section 5.1): estimated by testing-need group (main analysis),
## only in higher need (H1), or equal across need groups (H2).
## Reads the CSV tables written by run_figures.R for each run (no fits are loaded):
##   output_csv_recent_main/, output_csv_recent_H1/, output_csv_recent_H2/
## Outputs: output_scenarios/figS16_scenarios_tested12m.png,
##          output_csv_scenarios/tableS10_scenarios_totals_2025.csv
## (The earlier comparison with the previous model structure is in archive/code_figures/.)

library(here)
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)

yr_lab <- "2025"
pops3  <- c("Women", "MSW", "MSM")
ages7  <- c("15-24", "25-34", "35-44", "45-54", "55-64", "65-74", "75+")

runs <- tibble::tribble(
  ~run,      ~dir,                      ~label,
  "main",    "output_csv_recent_main",  "Vary by need (main analysis)",
  "H1",      "output_csv_recent_H1",    "Only in higher need",
  "H2",      "output_csv_recent_H2",    "Equal across need"
)
scen_runs   <- c("main", "H1", "H2")
scen_labels <- runs$label[match(scen_runs, runs$run)]
scen_cols   <- setNames(c("navy", "#D55E00", "#009E73"), scen_labels)   # same colours as scenario_bar.R

dir.create(here("output_scenarios"), showWarnings = FALSE)
dir.create(here("output_csv_scenarios"), showWarnings = FALSE)

pct <- function(x) as.numeric(sub("%", "", x)) / 100

read_pct_table <- function(file, measure) {
  bind_rows(lapply(seq_len(nrow(runs)), function(i) {
    read_csv(here(runs$dir[i], paste0(file, "_", yr_lab, ".csv")), show_col_types = FALSE) %>%
      transmute(run = runs$run[i], label = runs$label[i], measure = measure,
                Population, Age, med = pct(Median), lo = pct(`2.5% UI`), hi = pct(`97.5% UI`))
  }))
}

read_millions <- function(file, measure) {
  bind_rows(lapply(seq_len(nrow(runs)), function(i) {
    read_csv(here(runs$dir[i], paste0(file, "_", yr_lab, ".csv")), show_col_types = FALSE,
             col_types = cols(.default = col_character())) %>%
      filter(Section != "By population and age") %>%
      transmute(run = runs$run[i], label = runs$label[i], measure = measure,
                Population = ifelse(is.na(Population), "Overall", Population),
                med = as.numeric(`Median (millions)`), lo = as.numeric(`LL 2.5% (millions)`),
                hi = as.numeric(`UL 97.5% (millions)`))
  }))
}

pcts <- bind_rows(
  read_pct_table("tableS6_ever_tested",              "Ever tested"),
  read_pct_table("tested12m_all",                    "Tested in past 12 months, all"),
  read_pct_table("tableS7_tested12m_higher_need",    "Tested in past 12 months, higher testing need")
)
tots <- bind_rows(
  read_millions("total_people_tested_millions",            "People tested in past 12 months (millions)"),
  read_millions("tableS8_higher_need_tested_millions",     "Higher-need people tested (millions)"),
  read_millions("tableS9_higher_need_not_tested_millions", "Higher-need people not tested (millions)")
)

## ---- Figure S16: tested in past 12 months by scenario, 2025 -------------------------------
fig_dat <- pcts %>%
  filter(run %in% scen_runs, measure != "Ever tested") %>%
  mutate(label = factor(label, levels = scen_labels),
         Population = factor(Population, levels = pops3),
         Age = factor(Age, levels = ages7),
         measure = factor(measure, levels = c("Tested in past 12 months, all",
                                              "Tested in past 12 months, higher testing need"),
                          labels = c("A) Whole population", "B) Higher testing need")))

p_scen <- ggplot(fig_dat, aes(x = Age, y = med, ymin = lo, ymax = hi, colour = label)) +
  geom_pointrange(position = position_dodge(width = 0.7), size = 0.25, linewidth = 0.5) +
  facet_grid(measure ~ Population, switch = "y") +
  scale_x_discrete() +
  scale_colour_manual(values = scen_cols) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  labs(x = "Age group", y = "Tested in the past 12 months", colour = "Scenarios") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        strip.placement = "outside", strip.text = element_text(face = "bold", hjust = 0),
        axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "bottom",
        panel.spacing.y = unit(0.8, "cm"), axis.title.y = element_text(size = 10))
ggsave(here("output_scenarios", "figS16_scenarios_tested12m.png"), p_scen,
       width = 22, height = 15, units = "cm", dpi = 300, bg = "white")

## ---- Table S10: totals by scenario ---------------------------------------------------------
fmt <- function(m, l, h) sprintf("%s (%s–%s)", signif(m, 2), signif(l, 2), signif(h, 2))
tab_s10 <- tots %>%
  filter(run %in% scen_runs) %>%
  mutate(value = fmt(med, lo, hi), label = factor(label, levels = scen_labels),
         measure = factor(measure, levels = unique(tots$measure)),
         Population = factor(Population, levels = c(pops3, "Overall"))) %>%
  arrange(measure, Population) %>%
  select(measure, Population, label, value) %>%
  pivot_wider(names_from = label, values_from = value)
write_csv(tab_s10, here("output_csv_scenarios", paste0("tableS10_scenarios_totals_", yr_lab, ".csv")))

message("Scenario comparison written to output_scenarios/ and output_csv_scenarios/")

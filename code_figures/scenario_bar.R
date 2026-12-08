## scenario_bar_plot(): Figure 2/3 style with the three assumptions about frequent testers side by side.
## df columns: scenario (factor, main analysis first), population, age, X2.5., X50., X97.5.
## Each bar: light tint = not tested, darker shade of the same colour = tested.
scen_fill  <- c("#3E5A8A", "#B8743A", "#4F8A6B")   # muted navy, orange, green (tested)
scen_light <- c("#C9D3E4", "#EEDBC8", "#CFE2D6")   # lighter tints of the same colours (not tested)
scenario_bar_plot <- function(df, legend_title = "Scenarios") {
  lv <- levels(df$scenario)
  df <- df %>% mutate(population = factor(population, levels = c("MSM", "MSW", "Women")),
                      bg = factor(paste(scenario, "(not tested)"), levels = paste(lv, "(not tested)")))
  dodge <- position_dodge(width = 0.8)
  vals <- c(setNames(scen_fill[seq_along(lv)], lv), setNames(scen_light[seq_along(lv)], paste(lv, "(not tested)")))
  ggplot(df, aes(x = age, group = scenario)) +
    geom_col(aes(y = 100, fill = bg), width = 0.75, position = dodge) +
    geom_col(aes(y = 100 * X50., fill = scenario), width = 0.75, position = dodge) +
    geom_errorbar(aes(ymin = 100 * X2.5., ymax = 100 * X97.5.), width = 0.15, linewidth = 0.35,
                  colour = "grey20", position = dodge) +
    facet_wrap(~population, ncol = 3) +
    coord_cartesian(ylim = c(0, 100)) +
    scale_y_continuous(breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%")) +
    scale_fill_manual(values = vals, breaks = lv, name = legend_title) +
    labs(x = "Age group", y = NULL, caption = NULL) +
    mytheme3 +
    theme(legend.position = "bottom", legend.title = element_text(size = 9),
          axis.text.x = element_text(angle = 45, size = 9, hjust = 1, vjust = 1.5),
          panel.spacing = unit(0.5, "cm"), axis.text.y = element_text(hjust = 1))
}

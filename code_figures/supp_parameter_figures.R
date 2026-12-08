## supp_parameter_figures.R -- Supplement Figures S12-S14 (prior vs posterior)
##   S12 initial ever-tested coverage by need (from bp0_rr)
##   S13A/B annual probability of first-time testing, higher/lower need
##   S14A/B annual probability of repeat testing, higher/lower need
## Based on prior_post_bp0.R and prior_post_screen_betas.R. Requires setup_figures.R and data_test.

#############################################################################
# FIGURE S12
# Use the current model parameterization.
# bp0 is observed aggregate ever-tested coverage. The estimated parameter
# bp0_rr is the low-risk/high-risk coverage ratio.
# Derive high-need coverage from aggregate coverage, risk_pr, and bp0_rr.

library(dplyr)
library(ggplot2)
library(here)

age_groups0 <- c("15-24", "25-34", "35-44", "45-54", "55-64", "65-74", "75+")
pop_groups <- c("Women", "MSW", "MSM")

# This script expects the same data_test and fit_test_model objects used for sampling.
bp0_obs <- as.matrix(data_test$bp0)
risk_pr_obs <- as.matrix(data_test$risk_pr)

# Stan constrains bp0_rr so the implied high-need coverage is <= 1 in every age group.
bp0_rr_min <- vapply(seq_along(pop_groups), function(g) {
  max(c(0, (bp0_obs[,g] - risk_pr_obs[,g]) / (1 - risk_pr_obs[,g])))
}, numeric(1))

# Draw from the truncated Beta(14,6) prior used by Stan.
n_prior_draws <- 10000
prior_rr_draws <- sapply(seq_along(pop_groups), function(g) {
  cdf_lower <- pbeta(bp0_rr_min[g], shape1=14, shape2=6)
  qbeta(runif(n_prior_draws, min=cdf_lower, max=1), shape1=14, shape2=6)
})
colnames(prior_rr_draws) <- pop_groups

# Extract posterior draws of the current population-specific ratio parameter.
posterior_rr_draws <- as.matrix(rstan::extract(fit_test_model, pars="bp0_rr")$bp0_rr)
colnames(posterior_rr_draws) <- pop_groups

# For aggregate coverage p, high-need share r, and low/high ratio k:
# high-need coverage = p / (r + (1-r)k).
make_coverage_draws <- function(rr_draws, source_label) {
  idx <- expand.grid(
    draw = seq_len(nrow(rr_draws)),
    age_idx = seq_along(age_groups0),
    pop_idx = seq_along(pop_groups)
  )
  idx$value <- bp0_obs[cbind(idx$age_idx, idx$pop_idx)] /
    (risk_pr_obs[cbind(idx$age_idx, idx$pop_idx)] +
       (1-risk_pr_obs[cbind(idx$age_idx, idx$pop_idx)]) *
       rr_draws[cbind(idx$draw, idx$pop_idx)])
  idx$Age <- age_groups0[idx$age_idx]
  idx$Population <- pop_groups[idx$pop_idx]
  idx$type <- source_label
  # ADDED: lower-need coverage = k * higher-need coverage (Figure S12 shows both)
  low <- idx
  low$value <- idx$value * rr_draws[cbind(idx$draw, idx$pop_idx)]
  idx$Need <- "Higher testing need"; low$Need <- "Lower testing need"
  bind_rows(idx, low)
}

# Derive initial high-need coverage for prior and posterior draws.
prior_long <- make_coverage_draws(prior_rr_draws, "Prior")
posterior_long <- make_coverage_draws(posterior_rr_draws, "Posterior")

summary_df <- bind_rows(prior_long, posterior_long) %>%
  group_by(Population, Age, Need, type) %>%
  summarize(
    lower = quantile(value, 0.025),
    median = median(value),
    upper = quantile(value, 0.975),
    .groups = "drop"
  ) %>%
  mutate(
    Age = factor(Age, levels=rev(age_groups0)),
    Population = factor(Population, levels=pop_groups),
    label = sprintf("%.3f [%.3f, %.3f]", median, lower, upper)
  )

ggplot(summary_df, aes(x=median, xmin=lower, xmax=upper, y=Age, color=type)) +
  geom_pointrange(position=position_dodge(width=0.2), size=0.4) +
  geom_text(aes(label=label, x=0),
            position=position_dodge(width=0.6), size=3, hjust=0) +
  facet_grid(Need ~ Population) +
  labs(
    title="Initial ever-tested coverage (start of 2000) by testing need",
    x="Proportion ever tested at model start",
    y="Age group",
    color="Distribution"
  ) +
  scale_color_manual(values=c(Prior="#009E73", Posterior="#D55E00")) +
  theme_minimal() +
  coord_cartesian(xlim=c(0, 1)) -> bp0_plot

ggsave(
  filename=fig_path("figS12"),
  plot=bp0_plot,
  width=30,
  height=20,
  units="cm",
  bg="white"
)


#############################################################################
# FIGURES S13-S14

library(here)
library(dplyr)
library(tidyr)
library(ggplot2)

n_prior_draws <- 50
pop_groups <- c("Women", "MSW", "MSM")
age_levels <- c("15-24", "25-34", "35-44", "45-54", "55-64", "65-74", "75+")
ag <- length(age_levels)
risk_levels <- c("LR", "HR")
# Model states start in 2000 and extend through projected 2025.
yrs0 <- 2000:2025
nyears <- length(yrs0)

# Calculate the annual HR rate using the current Stan knot structure.
# 2000-2004: baseline; 2009, 2014, 2019 and 2025 are successive logit-multiplied anchors.
# 2020 applies the COVID multiplier to the 2019 rate; 2021-2025 interpolates linearly to the 2025 anchor.
logit_mult <- function(multiplier, probability) {
  plogis(qlogis(probability) + log(multiplier))
}

current_hr_rate <- function(years, beta_scr, gamma_rr2, gamma_rr3,
                            gamma_rr4, gamma_rr5, rr2020) {
  beta_hr1 <- beta_scr
  beta_hr2 <- logit_mult(gamma_rr2, beta_hr1) # 2009 anchor
  beta_hr3 <- logit_mult(gamma_rr3, beta_hr2) # 2014 anchor
  beta_hr4 <- logit_mult(gamma_rr4, beta_hr3) # 2019 anchor
  beta_hr5 <- logit_mult(gamma_rr5, beta_hr4) # 2025 anchor
  beta_2019 <- beta_hr4
  beta_2020 <- beta_2019 * rr2020

  vapply(years, function(year) {
    if (year <= 2004) {
      beta_scr
    } else if (year <= 2009) {
      beta_hr1 + (beta_hr2 - beta_hr1) * (year - 2004) / (2009 - 2004)
    } else if (year <= 2014) {
      beta_hr2 + (beta_hr3 - beta_hr2) * (year - 2009) / (2014 - 2009)
    } else if (year <= 2019) {
      beta_hr3 + (beta_hr4 - beta_hr3) * (year - 2014) / (2019 - 2014)
    } else if (year == 2020) {
      beta_2020
    } else {
      beta_2020 + (beta_hr5 - beta_2020) * (year - 2020) / (2025 - 2020)
    }
  }, numeric(1))
}

# Form first-test and repeat-test rates as in Stan.
# The LR rate is rr_lr times the HR rate; repeat testing uses a logit multiplier
# in HR and the same LR-to-HR ratio for the repeat rate.
make_rate_rows <- function(draw, age, group, beta_scr, gamma_rr2, gamma_rr3,
                           gamma_rr4, gamma_rr5, rr2020, rr_lr, rr_rep, rr_lr2 = rr_lr,
                           years, source) {
  beta_hr <- current_hr_rate(years, beta_scr, gamma_rr2, gamma_rr3,
                             gamma_rr4, gamma_rr5, rr2020)
  beta2_hr <- logit_mult(rr_rep, beta_hr)
  # Stan applies the 2020 COVID multiplier directly to the 2019 repeat rate.
  idx_2019 <- match(2019, years)
  idx_2020 <- match(2020, years)
  beta2_hr[idx_2020] <- beta2_hr[idx_2019] * rr2020
  beta_lr <- rr_lr * beta_hr
  beta2_lr <- rr_lr2 * beta2_hr

  bind_rows(
    data.frame(draw=draw, Age=age, Group=group, Risk="LR", Year=years,
               beta=beta_lr, beta2=beta2_lr),
    data.frame(draw=draw, Age=age, Group=group, Risk="HR", Year=years,
               beta=beta_hr, beta2=beta2_hr)
  ) %>% mutate(source=source)
}

# Draw from the exact beta_scr priors used in Stan.
prior_beta_scr <- array(NA_real_, dim=c(n_prior_draws, ag, 3))
for (i in seq_len(n_prior_draws)) {
  for (a in seq_len(ag)) {
    for (g in seq_len(3)) {
      if (a <= 4 && g <= 2) {
        prior_beta_scr[i,a,g] <- rbeta(1, 1, 5)
      } else if (a <= 4 && g == 3) {
        prior_beta_scr[i,a,g] <- rbeta(1, 2, 6)
      } else if (a == 5 && g <= 2) {
        prior_beta_scr[i,a,g] <- rbeta(1, 1, 10)
      } else if (a == 5 && g == 3) {
        prior_beta_scr[i,a,g] <- rbeta(1, 2, 5)
      } else if (g <= 2) {
        prior_beta_scr[i,a,g] <- rbeta(1, 1, 10)
      } else {
        prior_beta_scr[i,a,g] <- rbeta(1, 1, 6)
      }
    }
  }
}

# Use the Stan priors for the logit multipliers and COVID multiplier.
# flexible sensitivity model: separate repeat-testing need ratio, pooled 45+ repeat multiplier, wider priors
is_flex <- "rr_lr2_w" %in% fit_test_model@model_pars
g_shape <- if (is_flex) 5 else 20
prior_gamma <- lapply(2:5, function(x) matrix(rgamma(n_prior_draws*3, g_shape, g_shape),
                                              nrow=n_prior_draws, ncol=3))
prior_rr2020 <- matrix(rbeta(n_prior_draws*3, 40, 10), nrow=n_prior_draws, ncol=3)
prior_rr_lr  <- if (is_flex) matrix(rbeta(n_prior_draws*3, 2, 2), nrow=n_prior_draws, ncol=3) else
                matrix(rbeta(n_prior_draws*3, 60, 20), nrow=n_prior_draws, ncol=3)
prior_rr_lr2 <- if (is_flex) matrix(rbeta(n_prior_draws*3, 2, 2), nrow=n_prior_draws, ncol=3) else prior_rr_lr

# Stan uses age-specific repeat multipliers: Gamma(20,5) in ages 15-44,
# and Gamma(3,1) in ages 45+.
prior_rr_rep <- array(NA_real_, dim=c(n_prior_draws, ag, 3))
for (i in seq_len(n_prior_draws)) {
  for (a in seq_len(ag)) {
    prior_rr_rep[i,a,] <- if (is_flex) { if (a <= 4) rgamma(3, 2, 0.5) else prior_rr_rep[i,4,] } else
                          if (a <= 3) rgamma(3, 20, 5) else rgamma(3, 3, 1)
  }
}

# flexible model: ages 55+ follow a logit slope from 45-54
if (is_flex) {
  prior_slope <- matrix(rnorm(n_prior_draws*3, -0.7, 0.5), nrow=n_prior_draws, ncol=3)
  for (i in seq_len(n_prior_draws)) for (g in 1:3) for (a in 5:ag)
    prior_beta_scr[i,a,g] <- plogis(qlogis(prior_beta_scr[i,4,g]) + prior_slope[i,g]*(a-4))
}
prior_list <- vector("list", n_prior_draws*ag*3)
row_id <- 0L
for (i in seq_len(n_prior_draws)) {
  for (a in seq_len(ag)) {
    for (g in seq_len(3)) {
      row_id <- row_id + 1L
      prior_list[[row_id]] <- make_rate_rows(
        draw=i, age=age_levels[a], group=pop_groups[g],
        beta_scr=prior_beta_scr[i,a,g],
        gamma_rr2=prior_gamma[[1]][i,g], gamma_rr3=prior_gamma[[2]][i,g],
        gamma_rr4=prior_gamma[[3]][i,g], gamma_rr5=prior_gamma[[4]][i,g],
        rr2020=prior_rr2020[i,g], rr_lr=prior_rr_lr[i,g], rr_lr2=prior_rr_lr2[i,g],
        rr_rep=prior_rr_rep[i,a,g], years=yrs0, source="Prior")
    }
  }
}
prior_df <- bind_rows(prior_list)
prior_df$draw <- as.factor(prior_df$draw)
prior_df$Age <- factor(prior_df$Age, levels=age_levels)

params_needed <- c(
  "beta_scr",
  "gamma_rr2_w", "gamma_rr3_w", "gamma_rr4_w", "gamma_rr5_w",
  "gamma_rr2_msw", "gamma_rr3_msw", "gamma_rr4_msw", "gamma_rr5_msw",
  "gamma_rr2_msm", "gamma_rr3_msm", "gamma_rr4_msm", "gamma_rr5_msm",
  "rr_lr_w", "rr_lr_msw", "rr_lr_msm", "rr_rep", "rr2020",
  if (is_flex) c("rr_lr2_w", "rr_lr2_msw", "rr_lr2_msm"))

post <- rstan::extract(fit_test_model, pars=params_needed)
n_post_draws <- dim(post$beta_scr)[1]
# ADDED: plot a random subset of posterior draws (all 4000 is slow and unreadable)
set.seed(2026)
post_draws <- sort(sample(n_post_draws, min(200, n_post_draws)))
pop_groups <- c("Women", "MSW", "MSM")
age_levels <- c("15-24", "25-34", "35-44", "45-54", "55-64", "65-74", "75+")
# 2025 is the projected final model year.
yrs0 <- 2000:2025

posterior_list <- vector("list", length(post_draws)*length(age_levels)*length(pop_groups))
row_id <- 0L
for (i in post_draws) {
  for (a in seq_along(age_levels)) {
    for (g in seq_along(pop_groups)) {
      if (g == 1) {
        gamma <- c(post$gamma_rr2_w[i], post$gamma_rr3_w[i],
                   post$gamma_rr4_w[i], post$gamma_rr5_w[i])
        rr_lr <- post$rr_lr_w[i]
        rr_lr2 <- if (is_flex) post$rr_lr2_w[i] else rr_lr
      } else if (g == 2) {
        gamma <- c(post$gamma_rr2_msw[i], post$gamma_rr3_msw[i],
                   post$gamma_rr4_msw[i], post$gamma_rr5_msw[i])
        rr_lr <- post$rr_lr_msw[i]
        rr_lr2 <- if (is_flex) post$rr_lr2_msw[i] else rr_lr
      } else {
        gamma <- c(post$gamma_rr2_msm[i], post$gamma_rr3_msm[i],
                   post$gamma_rr4_msm[i], post$gamma_rr5_msm[i])
        rr_lr <- post$rr_lr_msm[i]
        rr_lr2 <- if (is_flex) post$rr_lr2_msm[i] else rr_lr
      }
      row_id <- row_id + 1L
      posterior_list[[row_id]] <- make_rate_rows(
        draw=i, age=age_levels[a], group=pop_groups[g],
        beta_scr=post$beta_scr[i,a,g],
        gamma_rr2=gamma[1], gamma_rr3=gamma[2],
        gamma_rr4=gamma[3], gamma_rr5=gamma[4],
        rr2020=post$rr2020[i,g], rr_lr=rr_lr, rr_lr2=rr_lr2,
        rr_rep=post$rr_rep[i,a,g], years=yrs0, source="Posterior")
    }
  }
}
posterior_df <- bind_rows(posterior_list)
posterior_df$draw <- as.factor(posterior_df$draw)
posterior_df$aes_color <- as.character(posterior_df$Group)
posterior_df$Age <- factor(posterior_df$Age, levels=age_levels)

#### PLOTS

plot_df <- bind_rows(prior_df, posterior_df)

# Beta
plot_df %>%
  filter(Risk == "HR") %>%
ggplot(aes(x=Year, y=beta, group=interaction(draw, source), color=source)) +
  geom_line(size=0.3, alpha=0.5) +
  facet_wrap(~Group+Age, ncol=7) +
  scale_color_manual(values = c("Posterior" = "steelblue3", "Prior" = "grey70")) +
  labs(y = "Annual probability of first-time testing",
        color = "Distribution") +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank(), 
        legend.position = "right",
        axis.text.x = element_text(angle = 90)) +
  coord_cartesian(ylim = c(0, 1)) -> betas_hr_plot

plot_df %>%
  filter(Risk == "LR") %>%
  ggplot(aes(x=Year, y=beta, group=interaction(draw, source), color=source)) +
  geom_line(size=0.3, alpha=0.2) +
  facet_wrap(~Group+Age, ncol=7) +
  scale_color_manual(values = c("Posterior" = "steelblue4", "Prior" = "grey70")) +
  labs(y = "Annual probability of first-time testing",
       color = "Distribution") +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank(), 
        legend.position = "right",
        axis.text.x = element_text(angle = 90)) +
  coord_cartesian(ylim = c(0, 1)) -> betas_lr_plot
  
ggsave(
  filename = fig_path("figS13A"),
  plot = betas_hr_plot,
  width = 30,# 15,
  height = 20,
  units = "cm",
  bg = "white"
)

ggsave(
  filename = fig_path("figS13B"),
  plot = betas_lr_plot,
  width = 30,# 15,
  height = 20,
  units = "cm",
  bg = "white"
)

# Beta2


plot_df %>%
  filter(Risk == "HR") %>%
  ggplot(aes(x=Year, y=beta2, group=interaction(draw, source), color=source)) +
  geom_line(size=0.3, alpha=0.5) +
  facet_wrap(~Group+Age, ncol=7) +
  scale_color_manual(values = c("Posterior" = "steelblue3", "Prior" = "grey70")) +
  labs(y = "Annual probability of subsequent testing\n(last test >12 months ago)",
       color = "Distribution") +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank(), 
        legend.position = "right",
        axis.text.x = element_text(angle = 90)) +
  coord_cartesian(ylim = c(0, 1)) -> betas_hr_plot

plot_df %>%
  filter(Risk == "LR") %>%
  # Plot beta2, the repeat-testing rate.
  ggplot(aes(x=Year, y=beta2, group=interaction(draw, source), color=source)) +
  geom_line(size=0.3, alpha=0.5) +
  facet_wrap(~Group+Age, ncol=7) +
  scale_color_manual(values = c("Posterior" = "steelblue3", "Prior" = "grey80")) +
  labs(y = "Annual probability of subsequent testing\n(last test >12 months ago)",
       color = "Distribution") +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank(), 
        legend.position = "right",
        axis.text.x = element_text(angle = 90)) +
  coord_cartesian(ylim = c(0, 1)) -> betas_lr_plot

ggsave(
  filename = fig_path("figS14A"),
  plot = betas_hr_plot,
  width = 30,# 15,
  height = 20,
  units = "cm",
  bg = "white"
)

ggsave(
  filename = fig_path("figS14B"),
  plot = betas_lr_plot,
  width = 30,# 15,
  height = 20,
  units = "cm",
  bg = "white"
)



# ---- Fig S14C: frequent testers, annual probability of being tested (p_recent) (time-since-last-test model only) ----
if ("p_recent" %in% fit_test_model@model_pars) {
  p_rec <- rstan::extract(fit_test_model, pars = "p_recent")$p_recent  # draws x 3 x 2
  grp_lab  <- c("Women", "MSW", "MSM")
  # columns of p_recent actually used by the model run (see p_rec_eff in the Stan code):
  # main analysis uses both; "only in higher need" and "equal across need" use column 2 only
  # (column 1 is then unused and its posterior is just the prior, so it is not plotted)
  scen <- if (exists("data_test") && !is.null(data_test$scenario)) data_test$scenario else 1
  if (scen == 1) {
    cols <- 1:2; need_lab <- c("Lower need", "Higher need")
  } else if (scen == 2) {
    cols <- 2;   need_lab <- c(NA, "Higher need")
  } else {
    cols <- 2;   need_lab <- c(NA, "Both need groups")
  }
  post_df <- do.call(rbind, lapply(1:3, function(k) do.call(rbind, lapply(cols, function(c)
    data.frame(Group = grp_lab[k], Need = need_lab[c], value = p_rec[, k, c],
               Distribution = "Posterior")))))
  prior_df <- do.call(rbind, lapply(1:3, function(k) do.call(rbind, lapply(cols, function(c)
    data.frame(Group = grp_lab[k], Need = need_lab[c], value = rbeta(4000, 2, 2),
               Distribution = "Prior: Beta(2,2)")))))
  rec_df <- rbind(prior_df, post_df)
  rec_df$Group <- factor(rec_df$Group, levels = grp_lab)
  rec_df$Need  <- factor(rec_df$Need, levels = rev(na.omit(need_lab)))   # higher need on top
  ggplot(rec_df, aes(x = value, fill = Distribution)) +
    geom_density(alpha = 0.6, colour = NA) +
    facet_grid(Need ~ Group) +
    scale_fill_manual(values = c("Posterior" = "steelblue3", "Prior: Beta(2,2)" = "grey80")) +
    scale_x_continuous(breaks = c(0, 0.25, 0.5, 0.75, 1), labels = c("0", "0.25", "0.5", "0.75", "1")) +
    labs(x = "Annual probability of being tested, among people tested in the past 12 months",
         y = "Density", fill = NULL) +
    coord_cartesian(xlim = c(0, 1)) +
    theme_minimal(base_size = 14) +
    theme(panel.grid = element_blank(), panel.spacing.x = unit(1.2, "lines")) -> p_recent_plot
  ggsave(filename = fig_path("figS14C"), plot = p_recent_plot,
         width = 24, height = 14, units = "cm", bg = "white")
}

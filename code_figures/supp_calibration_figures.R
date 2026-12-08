## supp_calibration_figures.R -- Supplement Figures S6-S11 (calibration and comparison to data)
##   S6A/B past 12 months (MSW+women; men BRFSS), S7 MSM NHBS, S8 past 36 months BRFSS,
##   S9 ever tested by need, S10A/B ever tested vs NHANES/NSFG/BRFSS, S11 test volume; check: population
## Based on calibration_figures_26-09-26.R. Requires setup_figures.R and the calibration data objects.

library(here)
library(dplyr)
library(tidyr)
library(ggplot2)
library(rstan)


# If running directly after sampling, use: fit_years <- data_test$yrs0
# Load the fit and its calendar years if not already in the session
if (!exists("fit_test_model")) fit_test_model <- readRDS(here("fit_test_model_recent_main.RDS"))
if (!exists("fit_years"))      fit_years      <- readRDS(here("fit_years.RDS"))
# guard: year labels must match the Stan time dimension (26 years, 2000-2025)
stopifnot(length(fit_years) == fit_test_model@par_dims$pr_tested[3])
# needs calibration data objects (d_brfss_f/m, d_nhbs_msm, d_popsize_f/m, testvol_*, age_groups)
stopifnot(exists("d_brfss_f"), exists("d_nhbs_msm"), exists("d_popsize_f"))
plot_age <- c("15-24", "25-34", "35-44", "45-54", "55-64", "65-74", "75+")
plot_population <- c("Women", "MSW", "MSM")
plot_population_sex <- c("Women", "Men")

# Read age, population and year from Stan parameter names.
calibration_summary <- function(parameter, populations, years) {
  out <- as.data.frame(summary(
    fit_test_model, pars = parameter, probs = c(0.025, 0.5, 0.975))$summary)
  index <- strcapture(
    "^.*\\[([0-9]+),([0-9]+),([0-9]+)\\]$", rownames(out),
    list(age = integer(), population = integer(), year = integer()))
  out$age <- plot_age[index$age]
  out$population <- populations[index$population]
  out$t <- years[index$year]
  colnames(out) <- make.names(colnames(out))
  out
}

# Projection marked on time-series plots; 2024 remains a fitted year.
projection_layers <- list(
  geom_vline(xintercept = 2024.5, linetype = "dashed", colour = "grey60"),
  labs(caption = "Dashed line: no calibration data after 2024; ribbons show 95% credible intervals."))

#
# age_string <- c(rep("15-24",timespan*gen_groups), rep("25-34",timespan*gen_groups), rep("35-44", timespan*gen_groups), rep("45-54",timespan*gen_groups),
#   rep("55-64",timespan*gen_groups), rep("65-74",timespan*gen_groups), rep("75+",timespan*gen_groups))
#
# age_string2 <- c(rep("15-24",timespan*gen_groups), rep("25-34",timespan*gen_groups), rep("35-44", timespan*gen_groups), rep("45-54",timespan*gen_groups),
#                 rep("55+",timespan*gen_groups))
#
# age_string02 <- c(rep("15-24",timestep*gen_groups), rep("25-34",timestep*gen_groups), rep("35-44", timestep*gen_groups), rep("45-54",timestep*gen_groups),
#                  rep("55+",timestep*gen_groups))
#
# age_string3 <- c(rep("15-24",timespan*(gen_groups-1)), rep("25-34",timespan*(gen_groups-1)), rep("35-44", timespan*(gen_groups-1)), rep("45-54",timespan*(gen_groups-1)),
#                 rep("55-64",timespan*(gen_groups-1)), rep("65-74",timespan*(gen_groups-1)), rep("75+",timespan*(gen_groups-1)))
#
# age_string4 <- c(rep("15-24",timespan*(gen_groups-1)), rep("25-34",timespan*(gen_groups-1)), rep("35-44", timespan*(gen_groups-1)), rep("45-54",timespan*(gen_groups-1)),
#                  rep("55+",timespan*(gen_groups-1)))
#
# age_string5 <- c(rep("15-24",gen_groups), rep("25-34", gen_groups), rep("35-44",gen_groups), rep("45-54",gen_groups),
#                  rep("55-64",gen_groups), rep("65-74",gen_groups), rep("75+",gen_groups))
#
# age_string6 <- c(rep("15-24",(timespan-2)*(gen_groups-1)), rep("25-34",(timespan-2)*(gen_groups-1)), rep("35-44", (timespan-2)*(gen_groups-1)), rep("45-54",(timespan-2)*(gen_groups-1)),
#                  rep("55-64",(timespan-2)*(gen_groups-1)), rep("65-74",(timespan-2)*(gen_groups-1)), rep("75+",(timespan-2)*(gen_groups-1)))
#
#
#
# pop_string <- rep( rep(c("Women", "MSW", "MSM"), each=timespan), age_groups)
# pop_string2 <- rep( rep(c("women", "MSW", "MSM"), each=timespan), age_groups-2)
# pop_string02 <- rep( rep(c("women", "MSW", "MSM"), each=timestep), age_groups-2)
# pop_string3 <- rep( rep(c("women", "men"), each=timespan), age_groups)
# pop_string4 <- rep( rep(c("women", "men"), each=timespan), age_groups-2)
# pop_string5 <-  rep(c("Women", "MSW", "MSM"), age_groups)
#
# pop_string6 <-  rep( rep(c("Women", "Men" ), each=timespan), age_groups)
# pop_string7 <-  rep( rep(c("Women", "Men" ), each=timespan-2), age_groups)
#
# year_string <- rep(1999:2024, gen_groups*age_groups )
# year_string2 <-rep(1999:2024, gen_groups*(age_groups-2))
# year_string02 <-rep(1999:2024, gen_groups*(age_groups-2))
# year_string3 <-rep(1999:2024, (gen_groups-1)*age_groups)
# year_string4 <-rep(1999:2024, (gen_groups-1)*(age_groups-2))
#
# year_string5 <- rep(1999:2024, 2*age_groups )
# year_string6 <- rep(2001:2024, 2*age_groups )
#

################################

read.csv( here("data/tab_hiv_women_age.csv"),  stringsAsFactors = FALSE) %>%
  rename(t=interview_year,
         age=age1) -> nsfg_women_ever 

read.csv( here("data/tab_hiv12m_women_age.csv"),  stringsAsFactors = FALSE) %>%
  rename(t=interview_year,
         age=age1) -> nsfg_women_12m 

read.csv( here("data/tab_hiv_men_age.csv"),  stringsAsFactors = FALSE) %>%
  rename(t=interview_year,
         age=age1) %>%
  filter(msm12m == 0) %>%
  select(-msm12m) -> nsfg_msw_ever

# ADDED: NSFG past-12-month MSW data (used in the recent-testing figure; was undefined)
read.csv( here("data/tab_hiv12m_men_age.csv"),  stringsAsFactors = FALSE) %>%
  rename(t=interview_year,
         age=age1) %>%
  filter(msm12m == 0) %>%
  select(-msm12m) -> nsfg_msw_12m

read.csv(here("data/tab_nhanes_hiv_ever_age.csv"), stringsAsFactors = FALSE) %>%
  rename(t = year,
         age = age3) %>%
  # Map NHANES 18-24 to model age 15-24
  mutate(age = ifelse(age == "18-24", "15-24", age)) %>%
  filter(sexorient != "msm") %>%
  mutate(population = ifelse(sexorient == "msw", "MSW",
                             ifelse(sexorient == "women", "Women", NA))) -> nhns_ever

read.csv(here("data/tab_nhanes_hiv_ever_risk_age.csv"), stringsAsFactors = FALSE) %>%
  rename(age = age3) %>%
  # Map NHANES 18-24 to model age 15-24
  mutate(age = ifelse(age == "18-24", "15-24", age)) %>%
  mutate(population = ifelse(sex == "msw", "MSW",
                             ifelse(sex == "women", "Women", NA)),
         # Pooled NHANES estimate plotted at the year used in the Stan likelihood
         t = if (exists("nhanes_risk_year")) nhanes_risk_year else 2009) %>%
  pivot_longer(
    cols = c(hivtest_prep_0:ci_u_prep_1),
    names_to = c(".value", "prep"),
    names_pattern = "(hivtest_prep|ci_l_prep|ci_u_prep)_([01])"
  ) %>%
  mutate(Testing_group = ifelse(prep == 1,
                                "Higher testing need",
                                "Lower testing need")) -> nhns_risk_ever_hr

################################

## EVER TESTED -- the output is organized as [i,k,y] [age, orsex, year]
                              
# nsfg_df <- data.frame( t = rep(rep(c(2012, 2014, 2016, 2018), each=3),2),
#                          data_nsfg = c(as.vector(tested_f2), as.vector(tested_m2) ),  
#                          age = rep(rep(c("15-24", "25-34", "35-44"),4),2) ,
#                          population = rep( c("Women", "MSW"), each= length(as.vector(tested_f2))))
# 
# nhanes_df <- data.frame( t = rep(rep(c(2000, 2002, 2004, 2006, 2008, 2010, 2012, 2014, 2016), each=7),2),
#                          data_nhns = c(as.vector(tested_f), as.vector(tested_m) ),  
#                          age = rep(rep(c("15-24", "25-34", "35-44", 
#                                          "45-54", "55-64", "65-74", "75+"),9),2) ,
#                          population = rep( c("Women", "MSW"), each= length(as.vector(tested_f))))

rbind(d_brfss_f, d_brfss_m)  %>%
  select(yr, agegrp, sextxt, value_ever, se_ever) %>%
  rename(t=yr ) %>%
  mutate( population = ifelse(sextxt=="Female", "Women", "Men"),
          age = ifelse(agegrp=="18-24", "15-24", agegrp )) -> brfss_ever

smr_pred <- calibration_summary("pr_tested", plot_population, fit_years)

#  smr_pred %>% filter(t==2024) %>% arrange(population, age)

smr_pred %>% 
  filter(population != "MSM") %>% 
  left_join(rbind(nsfg_women_ever,nsfg_msw_ever), by = c("t", "population", "age"))  %>%
  left_join( nhns_ever , by = c("t", "population", "age"))  %>%
  left_join(brfss_ever, by = c("t", "population", "age"))  %>%
ggplot( mapping = aes(x = t)) +
  geom_ribbon(aes(ymin = X2.5., ymax = X97.5., fill=population), alpha = 0.35) +
  geom_line(mapping = aes(x = t, y = X50.), color="gray40", show.legend = FALSE) + 
  geom_pointrange(mapping = aes(y = hivtest, ymin=ci_l.y,  ymax=ci_u.y, color="NHANES"), shape=1, size=0.5) +
  geom_pointrange(mapping = aes(y = ever_hiv,  ymin=ci_l.x,   ymax=ci_u.x, color="NSFG"), shape=1, size=0.5) +
  geom_pointrange(mapping = aes(y = value_ever, ymin=value_ever-1.96*se_ever, ymax=value_ever+1.96*se_ever, color="BRFSS"), shape=1, size=0.5) +
  scale_color_manual(name="Data", values=c("NHANES"="steelblue","NSFG"="violet","BRFSS"="gray20","MSM"="red","MSW"="darkorange", "Women"="blue")) +
  scale_fill_manual(name="Population", values=c("MSM"="red","MSW"="darkorange", "Women"="blue")) +
  facet_wrap(~population+age, ncol = age_groups) +
  labs(x = "Year", y = "Proportion ever tested") + theme_minimal() +
  theme(legend.position = "right",
        axis.text.x=element_text(angle=45, size = 8),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank()) +
  projection_layers + coord_cartesian(xlim = range(fit_years), ylim = c(0, 1)) -> p_ever_tested

ggsave(
  filename = fig_path("figS10A"),
  plot = p_ever_tested,
  width = 35,# 15,
  height = 20,
  units = "cm",
  bg = "white"
)

## EVER TESTED -- BRFSS by sex and age

smr_pred2 <- calibration_summary("pr_tested2", plot_population_sex, fit_years)

smr_pred2 %>%
  filter(population == "Men") %>% 
  left_join(brfss_ever, by=c("age", "population", "t")) %>%
  ggplot( mapping = aes(x = t)) +
  geom_ribbon(aes(ymin = X2.5., ymax = X97.5., fill=population), alpha = 0.35) +
  geom_line(mapping = aes(x = t, y = X50.), color="gray40") + 
  geom_pointrange(mapping = aes(y = value_ever, ymin=value_ever-1.96*se_ever, ymax=value_ever+1.96*se_ever,  color="BRFSS"), shape=1, size=0.3) +
  scale_color_manual(name="Data", values=c("BRFSS"="gray20")) +
  scale_fill_manual(name="Population", values=c("Men"="red")) +
  facet_wrap(~population+age, ncol = age_groups) +
  labs(x = "Year", y = "Proportion ever tested") + theme_minimal() +
  theme(legend.position = "right",
        axis.text.x=element_text(angle=45, size = 8),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank() ) +
  projection_layers + coord_cartesian(xlim = range(fit_years), ylim = c(0, 1)) -> p_ever_tested_men

ggsave(
  filename = fig_path("figS10B"),
  plot = p_ever_tested_men,
  width = 25,#
  height = 8,
  units = "cm",
  bg = "white"
)

################################

## EVER TESTED, by RISK GROUP -- the output is organized as [i,k,y] [age, orsex, year]

d_nhbs_msm %>%
  rename(t=Year) %>%
  # Show the five NHBS years used in calibration.
  filter(t %in% c(2008, 2011, 2014, 2017, 2021)) %>%
  mutate(    age = case_when(
              Age == "18-24" ~ "15-24",
              Age == "25-29" ~ "25-34",
              Age == "30-39" ~ "35-44",
              Age == "40-49" ~ "45-54",
              Age == "50+"   ~ "55-64",
              TRUE           ~ Age     ),
         population="MSM",
         `Testing_group` = "Higher testing need") -> nhbs_msm_all

smr_testrisk_r1 <- calibration_summary("pr_tested_r1", plot_population, fit_years)
smr_testrisk_r1$`Testing_group` <- "Lower testing need"

smr_testrisk_r2 <- calibration_summary("pr_tested_r2", plot_population, fit_years)
smr_testrisk_r2$`Testing_group` <- "Higher testing need"

rbind(smr_testrisk_r1, smr_testrisk_r2) %>%
  left_join(nhbs_msm_all, by = c("t", "population", "age", "Testing_group") )  %>%
  left_join(nhns_risk_ever_hr, by = c("t", "population", "age", "Testing_group") )  %>%
  ggplot( mapping = aes(x = t)) +
    geom_ribbon(aes(ymin = X2.5., ymax = X97.5., fill=`Testing_group`), alpha = 0.35) +
     geom_line(mapping = aes(x = t, y = X50., color=`Testing_group`)) + 
  geom_pointrange( aes(y = hivtest_prep, ymin = ci_l_prep,  ymax = ci_u_prep, color = "NHANES", shape = Testing_group),size = 0.5) +
  geom_pointrange( aes(y = p_ever, ymin = p_ever - 1.96*se_ever, ymax = p_ever + 1.96*se_ever, color = "NHBS",shape = Testing_group),size = 0.5) +
  scale_color_manual(name="Source", values=c("NHANES"="steelblue","NHBS"="mediumpurple","Higher testing need"="red","Lower testing need"="darkorange")) +
  scale_fill_manual(name="Source", values=c("Higher testing need"="red","Lower testing need"="darkorange")) +
  scale_shape_manual(name="Source",  values=c("Higher testing need"=16,"Lower testing need"= 17)) +
    facet_wrap(~population+age, ncol = age_groups) +
    labs(x = "Year", y = "Proportion ever tested") + theme_minimal() +
    theme(legend.position = "right",
          axis.text.x=element_text(angle=45, size = 8),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank() ) +
    projection_layers + coord_cartesian(xlim = range(fit_years), ylim = c(0, 1))  -> p_tested_risk

ggsave(
  filename = fig_path("figS9"),
  plot = p_tested_risk,
  width = 35,# 15,
  height = 20,
  units = "cm",
  bg = "white"
)

#################################
## RECENTLY TESTED --

rbind(d_brfss_f, d_brfss_m)  %>%
  select(yr, agegrp, sextxt, value_hiv12m, se_hiv12m) %>%
  rename(t=yr ) %>%
  mutate( population = ifelse(sextxt=="Female", "Women", "Men"),
          age = ifelse(agegrp=="18-24", "15-24", agegrp )) -> brfss_12m

smr_recpred <- calibration_summary("pr_rec_tested", plot_population, fit_years)

 smr_recpred %>% 
   filter(population != "MSM") %>% 
   left_join(rbind(nsfg_women_12m,nsfg_msw_12m), by = c("t", "population", "age"))  %>%
   left_join(brfss_12m, by = c("t", "population", "age"))  %>%
   ggplot( mapping = aes(x = t)) +
   geom_ribbon(aes(ymin = X2.5., ymax = X97.5., fill=population), alpha = 0.35) +
   geom_line(mapping = aes(x = t, y = X50.), color="gray40", show.legend = FALSE) + 
   geom_pointrange(mapping = aes(y = hiv_12m,  ymin=ci_l,   ymax=ci_u, color="NSFG"), size=0.2) +
   geom_pointrange(mapping = aes(y = value_hiv12m, ymin=value_hiv12m-1.96*se_hiv12m, ymax=value_hiv12m+1.96*se_hiv12m, color="BRFSS"), size=0.2) +
   scale_color_manual(name="Data", values=c("NSFG"="violet","BRFSS"="gray20","MSW"="darkorange", "Women"="blue")) +
   scale_fill_manual(name="Population", values=c("MSW"="darkorange", "Women"="blue")) +
   facet_wrap(~population+age, ncol = age_groups) +
   labs(x = "Year", y = "Proportion tested in past 12 months") + theme_minimal() +
   theme(legend.position = "right",
         axis.text.x=element_text(angle=45, size = 8),
         panel.grid.minor = element_blank(),
         panel.grid.major.x = element_blank()) +
   projection_layers + coord_cartesian(xlim = range(fit_years), ylim = c(0, 0.5)) -> p_rect
 
 ggsave(
   filename = fig_path("figS6A"),
   plot = p_rect,
   width = 20,# 15,
   height = 13,
   units = "cm",
   bg = "white"
 )
 
 #######################
 
 ## 12m tested -- BRFSS by sex and age
 
#
smr_pred12 <- calibration_summary("pr_rec_tested2", plot_population_sex, fit_years)
 
 smr_pred12 %>%
   filter(population == "Men") %>%
   left_join(brfss_12m, by=c("age", "population", "t")) %>%
   ggplot( mapping = aes(x = t)) +
   geom_ribbon(aes(ymin = X2.5., ymax = X97.5., fill=population), alpha = 0.35) +
   geom_line(mapping = aes(x = t, y = X50.), color="gray40") + 
   geom_pointrange(mapping = aes(y = value_hiv12m, ymin=value_hiv12m-1.96*se_hiv12m, ymax=value_hiv12m+1.96*se_hiv12m, color="BRFSS"), size=0.2, alpha=0.5) +
   scale_color_manual(name="Data", values=c("BRFSS"="gray20")) +
   scale_fill_manual(name="Population", values=c("Men"="red")) +
   facet_wrap(~population+age, ncol = age_groups) +
   labs(x = "Year", y = "Proportion tested in past 12 months") + theme_minimal() +
   theme(legend.position = "right",
         axis.text.x=element_text(angle=45, size = 8),
         panel.grid.minor = element_blank(),
         panel.grid.major.x = element_blank()) + 
   projection_layers + coord_cartesian(xlim = range(fit_years), ylim = c(0, 1)) -> p_12m_tested
 
 ggsave(
   filename = fig_path("figS6B"),
   plot = p_12m_tested,
   width = 25,#
   height = 8,
   units = "cm",
   bg = "white"
 )
 #######################
 
 #### MSM NHBS

smr_recpred_2 <- calibration_summary("pr_rec_tested_r2", plot_population, fit_years)

 smr_recpred_2 %>%
   filter(population == "MSM") %>%
   left_join(nhbs_msm_all, by = c("t", "population", "age")) %>%
   ggplot(aes(x = t)) +
   geom_ribbon(aes(ymin = X2.5., ymax = X97.5., fill=population), alpha = 0.35) +
   geom_line(mapping = aes(x = t, y = X50.), color="gray40") + 
   geom_pointrange( aes(y = p_12m, ymin = p_12m - 1.96*se_12m, ymax = p_12m + 1.96*se_12m, color = "NHBS",shape = Testing_group),size = 0.5) +
   scale_color_manual(name="Source", values=c("NHBS"="mediumpurple")) +
   scale_fill_manual(name="Population", values=c("MSM"="darkorange")) +
   facet_wrap(~population+age, ncol = age_groups) +
   labs(x = "Year", y = "Proportion tested in past 12 months") + theme_minimal() +
   theme(legend.position = "right",
         axis.text.x=element_text(angle=45, size = 8),
         panel.grid.minor = element_blank(),
         panel.grid.major.x = element_blank() ) +
   projection_layers + coord_cartesian(xlim = range(fit_years), ylim = c(0, 1)) -> p_rect_msm
 
 ggsave(
   filename = fig_path("figS7"),
   plot = p_rect_msm,
   width = 25,# 15,
   height = 8,
   units = "cm",
   bg = "white"
 )

 #######################
 
 ## 36m tested -- BRFSS by sex and age
 
 rbind(d_brfss_f, d_brfss_m)  %>%
   select(yr, agegrp, sextxt, value_hiv36m, se_hiv36m) %>%
   rename(t=yr ) %>%
   mutate( population = ifelse(sextxt=="Female", "Women", "Men"),
           age = ifelse(agegrp=="18-24", "15-24", agegrp )) -> brfss_36m

# 36-month outputs begin in 2002.
smr_pred36 <- calibration_summary("pr_rec36m_tested", plot_population_sex, fit_years[-c(1, 2)])
 
 smr_pred36 %>%
   left_join(brfss_36m, by=c("age", "population", "t")) %>%
   ggplot( mapping = aes(x = t)) +
   geom_ribbon(aes(ymin = X2.5., ymax = X97.5., fill=population), alpha = 0.35) +
   geom_line(mapping = aes(x = t, y = X50.), color="gray40") + 
   geom_pointrange(mapping = aes(y = value_hiv36m, ymin=value_hiv36m-1.96*se_hiv36m, ymax=value_hiv36m+1.96*se_hiv36m, color="BRFSS"), size=0.2, alpha=0.5) +
   scale_color_manual(name="Data", values=c("BRFSS"="gray20")) +
   scale_fill_manual(name="Population", values=c("Men"="red", "Women"="blue")) +
   facet_wrap(~population+age, ncol = age_groups) +
   labs(x = "Year", y = "Proportion tested in past 36 months") + theme_minimal() +
   theme(legend.position = "right",
         axis.text.x=element_text(angle=45, size = 8),
         panel.grid.minor = element_blank(),
         panel.grid.major.x = element_blank()) +
  projection_layers + coord_cartesian(xlim = range(fit_years[-c(1, 2)]), ylim = c(0, 1)) -> p_36m_tested
 
 ggsave(
   filename = fig_path("figS8"),
   plot = p_36m_tested,
   width = 20,# 15,
   height = 13,
   units = "cm",
   bg = "white"
 )
 
################################
# POPULATION SIZE

#

pop_df <- data.frame( t = rep(rep(d_popsize_f[1,], each=7),3),
                       data = c(as.vector(d_popsize_f[2:8,]), 0.95*as.vector(d_popsize_m[2:8,]), 0.05*as.vector(d_popsize_m[2:8,])) ,  
                       age = rep(c("15-24", "25-34", "35-44", "45-54", "55-64", "65-74", "75+"), length(d_popsize_f[1,])*3) ,
                       pop = rep( c("Women", "MSW", "MSM"), each=length(as.vector(d_popsize_f[2:8,]))) )

smr_pop <- calibration_summary("Ntot", plot_population, fit_years) %>%
  rename(pop = population)

smr_pop %>%
  left_join(pop_df, by = c("t", "pop", "age") )  %>%
    ggplot( mapping = aes(x = t)) +
      geom_ribbon(aes(ymin = X2.5., ymax = X97.5., fill=pop), alpha = 0.35) +
      geom_line(mapping = aes(x = t, y = X50., color=pop)) + 
      geom_point(mapping = aes(y = data), size = 1, shape = 21, color = "black") +
      facet_wrap(~pop+age, ncol = 7, scales = "free") + # 
      labs(x = "Year", y = "Population size", color = "Population", fill = "Population") + theme_minimal() +
      theme(legend.position = "bottom",
            axis.text.x=element_text(angle=45, size = 8),
            panel.grid.minor = element_blank(),
            panel.grid.major.x = element_blank()) +
      projection_layers + coord_cartesian(xlim = range(fit_years), ylim = c(0, NA)) -> p_pop

ggsave(
  filename = fig_path("check_pop"),
  plot = p_pop,
  width = 25,
  height = 13,
  units = "cm",
  bg = "white"
)

#######################

## TESTING VOLUME
# Event counts for external comparison; not a person-based coverage outcome.
smr_vols <- cbind( as.data.frame( summary(
  fit_test_model, pars = "testvol_est", probs = c(0.025, 0.5, 0.975))$summary ) ,  
  t= c(2019, 2020, 2021))
colnames(smr_vols) <- make.names(colnames(smr_vols)) # to remove % in the col names

smr_vols %>%
  ggplot() + 
  geom_pointrange(aes(x=t, y=X50., ymin = X2.5., ymax = X97.5.), color = "red") +
  geom_point(aes(x=c(2019, 2020, 2021), y=c(testvol_2019, testvol_2020, testvol_2021)), color = "black", size=3, shape=21) +
  labs(x = "", y = "Number of testing events") + theme_minimal() + ylim(c(0,NA)) +   # explanation is in the figure caption (supplement)
  theme(legend.position = "none",
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank()) +
  scale_x_continuous(limits = c(2018, 2022), breaks = c(2019, 2020, 2021)) -> p_testvol

ggsave(
  filename = fig_path("figS11"),
  plot = p_testvol,
  width = 13,
  height = 12,
  units = "cm",
  bg = "white"
)

##

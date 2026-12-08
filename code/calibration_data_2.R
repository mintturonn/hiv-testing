# # adult population 18-64 in 2020
# # based on NHANES PrEP estimates
# risk_pr <- matrix(0, age_groups,gen_groups)
# risk_pr[,1] <- c(0.29, 0.15, 0.11, 0.07, 0.07, 0.01, 0.005)
# risk_pr[,2] <- c(0.34, 0.19, 0.11, 0.09, 0.06, 0.03, 0.015)
# risk_pr[,3] <- c(0.35, 0.35, 0.35, 0.18, 0.18, 0.09, 0.045)

# https://www.cdc.gov/mmwr/volumes/71/wr/mm7148a1.htm#T1_down



d_denom_obs <- 1000
d_denom <- 20 # 100
d_denom2 <- 20
d_denom3 <-  20
d_divide <- d_denom_obs/d_denom
d_divide2 <- d_denom_obs/d_denom2
d_divide3 <- d_denom_obs/d_denom3

# nsfg data

nsfg_women_ever <- read.csv( here("data/tab_hiv_women_age.csv"),  stringsAsFactors = FALSE)
nsfg_women_12m <- read.csv( here("data/tab_hiv12m_women_age.csv"),  stringsAsFactors = FALSE)

nsfg_men_ever <- read.csv( here("data/tab_hiv_men_age.csv"),  stringsAsFactors = FALSE)
nsfg_men_12m <- read.csv( here("data/tab_hiv12m_men_age.csv"),  stringsAsFactors = FALSE)

nsfg_women_ever %>%
  select(age1, interview_year, ever_hiv) %>%
  pivot_wider(
    names_from  = interview_year,
    values_from = ever_hiv) %>%
  column_to_rownames("age1") %>%
  as.matrix() %>%
  {round(. * d_denom_obs, 0)} %>%
  unname() -> tested_f2

nsfg_men_ever %>%
  filter(msm12m == 0) %>%
  select(age1, interview_year, ever_hiv) %>%
  pivot_wider(
    names_from  = interview_year,
    values_from = ever_hiv) %>%
  column_to_rownames("age1") %>%
  as.matrix() %>%
  {round(. * d_denom_obs, 0)} %>%
  unname() -> tested_m2

nsfg_men_ever %>%
  filter(msm12m == 1) %>%
  select(age1, interview_year, ever_hiv) %>%
  pivot_wider(
    names_from  = interview_year,
    values_from = ever_hiv) %>%
  column_to_rownames("age1") %>%
  as.matrix() %>%
  {round(. * d_denom_obs, 0)} %>%
  unname() -> tested_msm2

nsfg_women_12m %>%
  select(age1, interview_year, hiv_12m) %>%
  pivot_wider(
    names_from  = interview_year,
    values_from = hiv_12m) %>%
  column_to_rownames("age1") %>%
  as.matrix() %>%
  {round(. * d_denom_obs, 0)} %>%
  unname()  -> tested_recent_f2 

nsfg_men_12m %>%
  filter(msm12m == 0) %>%
  select(age1, interview_year, hiv_12m) %>%
  pivot_wider(
    names_from  = interview_year,
    values_from = hiv_12m) %>%
  column_to_rownames("age1") %>%
  as.matrix() %>%
  {round(. * d_denom_obs, 0)} %>%
  unname()  -> tested_recent_m2 

nsfg_men_12m %>%
  filter(msm12m == 1) %>%
  select(age1, interview_year, hiv_12m) %>%
  pivot_wider(
    names_from  = interview_year,
    values_from = hiv_12m) %>%
  column_to_rownames("age1") %>%
  as.matrix() %>%
  {round(. * d_denom_obs, 0)} %>%
  unname() -> tested_recent_msm2 

# nhanes data
nhanes_ever <- read.csv( here("data/tab_nhanes_hiv_ever_age.csv"),  stringsAsFactors = FALSE)
nhanes_msm_ever <- read.csv( here("data/tab_nhanes_hiv_ever_msm.csv"),  stringsAsFactors = FALSE)
nhanes_risk <- read.csv( here("data/tab_nhanes_hiv_ever_risk_age.csv"),  stringsAsFactors = FALSE)

nhanes_ever %>%
  filter(sexorient == "women") %>%
  select(age3, year, hivtest) %>%
  pivot_wider(
    names_from  = year,
    values_from = hivtest) %>%
  column_to_rownames("age3") %>%
  as.matrix() %>%
  {round(. * d_denom_obs, 0)} %>%
  unname() -> tested_f

nhanes_ever %>%
  filter(sexorient == "msw") %>%
  select(age3, year, hivtest) %>%
  pivot_wider(
    names_from  = year,
    values_from = hivtest) %>%
  column_to_rownames("age3") %>%
  as.matrix() %>%
  {round(. * d_denom_obs, 0)} %>%
  unname() -> tested_m

nhanes_risk %>%
  filter(sex == "women") %>%
  select(age3,  hivtest_prep_0)  %>%
  column_to_rownames("age3") %>%
  as.matrix() %>%
  {round(. * d_denom_obs, 0)} %>%
  unname() -> tested_f_r1

nhanes_risk %>%
  filter(sex == "women") %>%
  select(age3,  hivtest_prep_1)  %>%
  column_to_rownames("age3") %>%
  as.matrix() %>%
  {round(. * d_denom_obs, 0)} %>%
  unname() -> tested_f_r2

nhanes_risk %>%
  filter(sex == "msw") %>%
  select(age3,  hivtest_prep_0)  %>%
  column_to_rownames("age3") %>%
  as.matrix() %>%
  {round(. * d_denom_obs, 0)} %>%
  unname() -> tested_m_r1

nhanes_risk %>%
  filter(sex == "msw") %>%
  select(age3,  hivtest_prep_1)  %>%
  column_to_rownames("age3") %>%
  as.matrix() %>%
  {round(. * d_denom_obs, 0)} %>%
  unname() -> tested_m_r2

# initiate population ever tested in 2000 (use nhanes)

b0 <- matrix(NA, age_groups, gen_groups) 

nhanes_ever %>%
  filter(year==2000) %>%
  select(sexorient, age3, hivtest) %>%
  arrange(sexorient, age3, hivtest) -> temp0

b0[,1] <- temp0$hivtest[temp0$sexorient=="women"]
b0[,2] <- temp0$hivtest[temp0$sexorient=="msw"]
b0[1:5,3] <- nhanes_msm_ever$hivtest
b0[1:5,3] <- nhanes_msm_ever$hivtest
b0[6:7,3] <- nhanes_msm_ever$hivtest[5]/2 # assume half of older men ever tested


testvol_2019 <- 2101633 + 2523317 + 2572963 + 2451303
testvol_2020 <- 2471614 + 1682578 + 2325554 + 2274593
testvol_2021 <- 2346191 + 2646562 + 2643539 + 2453114



n0 <- matrix(NA, age_groups, 3)

n0[,1] <-  d_popsize_f[2:8,1] 
n0[,2] <-  0.95*d_popsize_m[2:8,1]
n0[,3] <-  0.05*d_popsize_m[2:8,1]


risk_pr <- matrix(0, age_groups,gen_groups)
risk_pr[,1] <- c(0.29, 0.15, 0.11, 0.07, 0.07, 0.01, 0.0001)
risk_pr[,2] <- c(0.34, 0.19, 0.11, 0.09, 0.06, 0.03, 0.015)
risk_pr[,3] <- c(0.35, 0.35, 0.35, 0.18, 0.09, 0.045, 0.02)

risk_ageout <- matrix(0, age_groups-1,gen_groups)
risk_ageout[,1] <- 1-risk_pr[2:7,1]/risk_pr[1:6,1]
risk_ageout[,2] <- 1-risk_pr[2:7,2]/risk_pr[1:6,2]
risk_ageout[,3] <- 1-risk_pr[2:7,3]/risk_pr[1:6,3]

mort <- matrix(NA, 4,3)
mort[,3] <- c(0.003, 0.004, 0.043, 0.08) # msm
mort[,2] <- c(0.003, 0.004, 0.043, 0.08) # msw
mort[,1] <- c(0.003, 0.004, 0.023, 0.08) # women

popgr <- c(1.5, 1.8, 1.8)

# tested_f <- tested_m <-  matrix(NA, age_groups, 9) 
tested_msm <- matrix(NA, age_groups-2, 5)

# 2000, 2002, 2004, 2006, 2008, 2010, 2012, 2014, 2016
# tested_f[1,] <- c(506, 420, 333, 422, 380, 388, 359, 284, 345)  # ever tested_f
# tested_f[2,] <- c(642, 600, 612, 645, 650, 558, 532, 530, 596) # ever tested_f
# tested_f[3,] <- c(494, 478, 548, 578, 547, 604, 588, 571, 591)  # ever tested_f
# tested_f[4,] <- c(317, 259, 312, 426, 402, 428, 422, 433, 434) # ever tested_f
# tested_f[5,] <- c(225, 170, 222, 204, 240, 294, 258, 235, 313)
# tested_f[6,] <- c(133, 144, 75, 120, 162, 135, 139, 156, 158)
# tested_f[7,] <- c(105, 70, 46, 31, 98, 85, 78, 80,81)
# 
# tested_m[1,] <- c(243, 212, 240, 247, 320, 221, 208, 210, 203)  # ever tested
# tested_m[2,] <- c(453, 485, 427, 370, 461, 445, 372, 368, 354) # ever tested
# tested_m[3,] <- c(500, 473, 490, 452, 501, 462, 468, 481, 444)  # ever tested
# tested_m[4,] <- c(395, 321, 310, 375, 351, 440, 398, 400, 374) # ever tested
# tested_m[5,] <- c(288, 268, 228, 305, 387, 326, 403, 324, 315)
# tested_m[6,] <- c(183, 202, 205, 168, 274, 220, 292, 216, 203)
# tested_m[7,] <- c(154 ,144, 118, 158, 181, 115, 133, 115, 94)

read_excel(here("data/nhbs-test-data.xlsx")) -> d_nhbs_msm
# nhbs: 2008, 2011, 2014, 2017, 2021
tested_msm[1,] <- d_nhbs_msm$n_ever[d_nhbs_msm$Age=="18-24"][2:6]  # ever tested
tested_msm[2,] <- d_nhbs_msm$n_ever[d_nhbs_msm$Age=="25-29"][2:6] # ever tested
tested_msm[3,] <- d_nhbs_msm$n_ever[d_nhbs_msm$Age=="30-39"][2:6]   # ever tested
tested_msm[4,] <- d_nhbs_msm$n_ever[d_nhbs_msm$Age=="40-49"][2:6]
tested_msm[5,] <- d_nhbs_msm$n_ever[d_nhbs_msm$Age=="50+"][2:6]

tested_m <- round(tested_m/d_divide3 )
tested_f <- round(tested_f/d_divide3 )
tested_msm <- round(tested_msm/d_divide3 )

# # 
d_tested_f_r1 <- c(398,558, 599, 428,341)
d_tested_f_r2 <- c(351,668, 610, 533,421)
d_tested_m_r1 <- c(209, 356, 454, 383, 317)
d_tested_m_r2 <- c(262, 569, 645, 599, 564)
# 
# 
d_tested_m_r1 <- round(d_tested_m_r1/d_divide2 )
d_tested_m_r2 <- round(d_tested_m_r2/d_divide2 )
d_tested_f_r1 <- round(d_tested_f_r1/d_divide2 )
d_tested_f_r2 <- round(d_tested_f_r2/d_divide2 )

tested_recent_msm <-  matrix(NA, 5, 5) 

tested_recent_msm[1,] <- d_nhbs_msm$n_12m[d_nhbs_msm$Age=="18-24"][2:6]  
tested_recent_msm[2,] <- d_nhbs_msm$n_12m[d_nhbs_msm$Age=="25-29"][2:6] 
tested_recent_msm[3,] <- d_nhbs_msm$n_12m[d_nhbs_msm$Age=="30-39"][2:6]   
tested_recent_msm[4,] <- d_nhbs_msm$n_12m[d_nhbs_msm$Age=="40-49"][2:6]
tested_recent_msm[5,] <- d_nhbs_msm$n_12m[d_nhbs_msm$Age=="50+"][2:6]



tested_recent_msm <- round(tested_recent_msm/d_divide2 )

# BRFSS
read_excel(here("data/brfss-test-data.xlsx"), sheet="male") %>%
  arrange(agegrp, yr) -> d_brfss_m
read_excel(here("data/brfss-test-data.xlsx"), sheet="female") %>%
  arrange(agegrp, yr) -> d_brfss_f

tested_m3 <- matrix(d_brfss_m$est_num_ever, age_groups, length(unique(d_brfss_m$yr)), byrow = T )
tested_f3 <- matrix(d_brfss_f$est_num_ever, age_groups, length(unique(d_brfss_m$yr)),  byrow = T )

tested_recent12m_m3 <- matrix(d_brfss_m$est_num_hiv12m, age_groups, length(unique(d_brfss_m$yr)), byrow = T )
tested_recent12m_f3 <- matrix(d_brfss_f$est_num_hiv12m, age_groups, length(unique(d_brfss_m$yr)),  byrow = T )

tested_recent36m_m3 <- matrix(d_brfss_m$est_num_hiv36m, age_groups, length(unique(d_brfss_m$yr)),  byrow = T )
tested_recent36m_f3 <- matrix(d_brfss_f$est_num_hiv36m, age_groups, length(unique(d_brfss_m$yr)),  byrow = T )


tested_m3 <- round(tested_m3/d_divide3 )
tested_f3 <- round(tested_f3/d_divide3 )
tested_recent12m_m3 <- round(tested_recent12m_m3/d_divide )
tested_recent12m_f3 <- round(tested_recent12m_f3/d_divide )
tested_recent36m_m3 <- round(tested_recent36m_m3/d_divide )
tested_recent36m_f3 <- round(tested_recent36m_f3/d_divide )

tested_m2 <- round(tested_m2/d_divide3 )
tested_f2 <- round(tested_f2/d_divide3 )
tested_msm2 <- round(tested_msm2/d_divide3 )

tested_recent_m2 <- round(tested_recent_m2/d_divide2 )
tested_recent_f2 <- round(tested_recent_f2/d_divide2 )
tested_recent_msm2 <- round(tested_recent_msm2/d_divide2 )







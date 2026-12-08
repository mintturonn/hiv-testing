## calibration_data.R -- population by sex and age, 2000-2023 (AtlasPlus); used for initial population and Figure S2

read.csv(here("data/AtlasPlusTableData_population_2000_2022.csv"), skip=7)  %>%
  mutate(year = ifelse(Year == "2020 (COVID-19 Pandemic)", 2020, as.numeric(Year))) %>%
  mutate(age = ifelse(Age.Group == "14-May", "5-14", Age.Group)) %>%
  mutate(cases = as.numeric(gsub(",", "", Cases))) %>%
  mutate(rate= as.numeric(gsub(",", "",  `Rate.per.100000`))) %>%
  mutate(population= as.numeric(gsub(",", "",  `Population`))) %>%
  select(Sex, age, year, population) %>%
  arrange(Sex, year, age) %>%
  pivot_wider(names_from = age, values_from =population)  -> data_popsize_all0

d_popsize_f <- t(data_popsize_all0[data_popsize_all0$Sex=="Female",c(2,4,5,6,7,9,10)])
d_popsize_f <- cbind(d_popsize_f, d_popsize_f[,23]) # 2023 assumed the same as 2022
d_popsize_f <- rbind(d_popsize_f ,d_popsize_f[7,]) # extrapolate to 
d_popsize_f[c(7,8),] <- d_popsize_f[c(7,8),] /2

d_popsize_m <- t(data_popsize_all0[data_popsize_all0$Sex=="Male",c(2,4,5,6,7,9,10)])
d_popsize_m <- cbind(d_popsize_m, d_popsize_m[,23]) # 2023 assumed the same as 2022
d_popsize_m <- rbind(d_popsize_m ,d_popsize_m[7,])
d_popsize_m[c(7,8),] <- d_popsize_m[c(7,8),] /2

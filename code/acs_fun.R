
get_acs_agegroups <- function(year) {
  # Reuse the public population inputs so figure regeneration can run offline.
  cache_path <- here::here("data", paste0("acs_agegroups_", year, ".RDS"))
  if (file.exists(cache_path)) return(readRDS(cache_path))
  
  acs <- get_acs(
    geography = "us",
    table = "B01001",
    year = year,
    survey = "acs1",
    output = "tidy"
  )
  
  vars <- load_variables(year, "acs1", cache = TRUE)
  
  acs <- acs %>%
    left_join(vars %>% select(name, label),
              by = c("variable" = "name")) %>%
    mutate(year = year)
  
acs %>%
 separate(label,
          into = c("estimate_text", "total", "sex", "age0"),
          sep = "!!",
           fill = "right") %>%     
 mutate(sex = str_replace(sex, ":", ""),
        age0 = str_trim(age0)) %>%
  filter(sex %in% c("Male", "Female"),!is.na(age0)) %>%
 mutate(age_start = case_when(
        str_detect(age0, "^Under") ~ 0,
        str_detect(age0, "years") ~ as.numeric(str_extract(age0, "^[0-9]+")),
        age0 == "85 years and over" ~ 85 )) %>%
 filter(age_start >= 15) %>%
 mutate(age = case_when(
        age_start >= 15 & age_start <= 24 ~ "15-24",
        age_start >= 25 & age_start <= 34 ~ "25-34",
        age_start >= 35 & age_start <= 44 ~ "35-44",
        age_start >= 45 & age_start <= 54 ~ "45-54",
        age_start >= 55 & age_start <= 64 ~ "55-64",
        age_start >= 65 & age_start <= 74 ~ "65-74",
        age_start >= 75  ~ "75+")) %>%
    group_by(year, age, sex) %>%
    summarise(pop = sum(estimate), .groups = "drop") -> acs1

acs1[acs1$sex=="Male",] %>%
  mutate(pop = pop*0.05,
         population = "MSM") -> acs1_msm

acs1[acs1$sex=="Male",] %>%
  mutate(pop = pop*0.95,
         population = "MSW") -> acs1_msw
  
acs1[acs1$sex=="Female",] %>%
  mutate(population = "Women") %>%
  bind_rows(acs1_msm, acs1_msw) -> acs_final

  attr(acs_final, "source_year") <- year
  saveRDS(acs_final, cache_path)
  return(acs_final)
  
  
}

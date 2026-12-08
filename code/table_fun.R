


pred_table_perc <- function(data, year = 2024, filename = NULL) {
  
  data %>%
    filter(t == year) %>%
    select(age, population, X2.5., X50., X97.5.) %>%
    mutate(
      Median   = sprintf("%.1f%%", X50.   * 100),
      Lower_UI = sprintf("%.1f%%", X2.5.   * 100),
      Upper_UI = sprintf("%.1f%%", X97.5.   * 100),
    ) %>%
    select(age, population, Median, Lower_UI, Upper_UI) %>%
    arrange(desc(population), age) -> res
  
  names(res) <- c("Age", "Population", "Median", "2.5% UI", "97.5% UI")

  if (!is.null(filename)) {
    write.csv( res, here(if (exists("csv_root")) csv_root else "output_csv", filename), row.names = FALSE)

  }
  
  return(res)
}

summ_draws <- function(df, ...) {
  df %>%
    group_by(...) %>%
    summarize(
      mean   = mean(total_test),
      median = median(total_test),
      ll     = quantile(total_test, 0.025),
      ul     = quantile(total_test, 0.975),
      .groups = "drop"
    )
}

to_millions_sig <- function(tbl, sig = 2) {
  tbl %>%
    mutate(across(c(median, ll, ul), ~ signif(.x / 1e6, digits = sig))) %>%
    rename(
      `Median (millions)` = median,
      `LL 2.5% (millions)` = ll,
      `UL 97.5% (millions)` = ul
    )
}

to_millions_sig_chr <- function(tbl, sig = 2) {
  fmt <- function(x) formatC(x / 1e6, format = "fg", digits = sig)
  
  tbl %>%
    mutate(across(c(median, ll, ul), fmt)) %>%
    rename(
      `Median (millions)` = median,
      `LL 2.5% (millions)` = ll,
      `UL 97.5% (millions)` = ul
    )
}
# ADDED 2026-10-09: label Stan output by index (age, population, year) using fit_years,
# so results never depend on positional label vectors.
fit_summary <- function(fit, parameter, populations, years,
                        ages = c("15-24","25-34","35-44","45-54","55-64","65-74","75+")) {
  out <- as.data.frame(summary(fit, pars = parameter, probs = c(0.025, 0.5, 0.975))$summary)
  index <- strcapture("^.*\\[([0-9]+),([0-9]+),([0-9]+)\\]$", rownames(out),
                      list(age = integer(), population = integer(), year = integer()))
  out$age <- ages[index$age]
  out$population <- populations[index$population]
  out$t <- years[index$year]
  out$param <- rownames(out)
  colnames(out) <- make.names(colnames(out))
  out
}

# ACS population by age group for `year`. If the variable labels for that year are not yet
# available in tidycensus (e.g. a newly released ACS year), table B01001 labels from the
# previous year are used (B01001 is unchanged between years). Falls back to the previous
# year's population only if the data themselves are unavailable.
get_acs_pop <- function(year) {
  out <- tryCatch(get_acs_agegroups(year), error = function(e) NULL)
  if (!is.null(out)) return(out)
  out <- tryCatch({
    acs  <- get_acs(geography = "us", table = "B01001", year = year, survey = "acs1", output = "tidy")
    vars <- load_variables(year - 1, "acs1", cache = TRUE)
    acs %>%
      left_join(vars %>% select(name, label), by = c("variable" = "name")) %>%
      separate(label, into = c("estimate_text", "total", "sex", "age0"), sep = "!!", fill = "right") %>%
      mutate(sex = str_replace(sex, ":", ""), age0 = str_trim(age0)) %>%
      filter(sex %in% c("Male", "Female"), !is.na(age0)) %>%
      mutate(age_start = case_when(str_detect(age0, "^Under") ~ 0,
                                   str_detect(age0, "years") ~ as.numeric(str_extract(age0, "^[0-9]+")))) %>%
      filter(age_start >= 15) %>%
      mutate(age = case_when(age_start <= 24 ~ "15-24", age_start <= 34 ~ "25-34", age_start <= 44 ~ "35-44",
                             age_start <= 54 ~ "45-54", age_start <= 64 ~ "55-64", age_start <= 74 ~ "65-74",
                             TRUE ~ "75+"),
             year = year) %>%
      group_by(year, age, sex) %>% summarise(pop = sum(estimate), .groups = "drop") -> acs1
    bind_rows(acs1 %>% filter(sex == "Female") %>% mutate(population = "Women"),
              acs1 %>% filter(sex == "Male") %>% mutate(pop = pop * 0.05, population = "MSM"),
              acs1 %>% filter(sex == "Male") %>% mutate(pop = pop * 0.95, population = "MSW"))
  }, error = function(e) NULL)
  if (!is.null(out)) {
    attr(out, "source_year") <- year
    saveRDS(out, here::here("data", paste0("acs_agegroups_", year, ".RDS")))
    message(sprintf("ACS %s population used (with %s variable labels)", year, year - 1))
    return(out)
  }
  warning(sprintf("ACS %s not available; using ACS %s population", year, year - 1))
  out <- get_acs_agegroups(year - 1)
  attr(out, "source_year") <- year - 1
  out$year <- year
  saveRDS(out, here::here("data", paste0("acs_agegroups_", year, ".RDS")))
  out
}

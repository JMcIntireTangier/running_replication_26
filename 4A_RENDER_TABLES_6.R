# 4A RENDER_TABLES

# Get tidy output with confidence intervals
# WP female 
# 

# Create a flextable function

func_format_flextable <- function(ft) {
  ft %>%
    line_spacing(space = 0.9, part = "all") %>%
    padding(padding.top = 3, padding.bottom = 0, part = "all") %>%
    set_table_properties(layout = "autofit", width = 1)
}

df_F_WP_1987_put_yr_ix <- tidy(reg_F_WP_1987_2023_ix, conf.int = TRUE) %>%
  # Get only the year coefficient row
  filter(term == "year_count") %>%
  # Get median of dependent variable
  mutate(
    gender = "F", est_name = "1987_2023",
    type_row = func_yr("delta 1987 - 2023"),
    elapsed_years = flx_last_year - 1987,
    median_time = median(df_F_WP_1987_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (elapsed_years * estimate) / median_time,
    est_lo = (elapsed_years * conf.low) / median_time,
    est_hi = (elapsed_years * conf.high) / median_time) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_F_WP_1987_put_AQI_ix <- tidy(reg_F_WP_1987_2023_ix, conf.int = TRUE) %>%
  # Get only the AQI daily coefficient row
  filter(term == "AQI_daily_on_race_day") %>%
  # Get median of dependent variable
  mutate(
    gender = "F", est_name = "1987_2023",
    type_row = "Daily AQI",
    median_time = median(df_F_WP_1987_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)


df_F_WP_1987_put_gr_ix <- tidy(reg_F_WP_1987_2023_ix, conf.int = TRUE) %>%
  # Get only the grade 12 coefficient row
  filter(term == "grade12") %>%
  # Get median of dependent variable
  mutate(
    gender = "F", est_name = "1987_2023",
    type_row = "grade 12 - grade 9",
    median_time = median(df_F_WP_1987_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_F_WP_1987_put_div_ix <- tidy(reg_F_WP_1987_2023_ix, conf.int = TRUE) %>%
  # Get only the division 5 coefficient row
  filter(term == "divisionD5") %>%
  # Get median of dependent variable
  mutate(
    gender = "F", est_name = "1987_2023",
    type_row = "Large-small school",
    median_time = median(df_F_WP_1987_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

# Get tidy output with confidence intervals
# now do MALE

df_M_WP_1987_put_yr_ix <- tidy(reg_M_WP_1987_2023_ix, conf.int = TRUE) %>%
  # Get only the year coefficient row
  filter(term == "year_count") %>%
  # Get median of dependent variable
  mutate(
    gender = "M", est_name = "1987_2023",
    type_row = func_yr("delta 1987 - 2023"),
    elapsed_years = flx_last_year - 1987,
    median_time = median(df_M_WP_1987_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (elapsed_years * estimate) / median_time,
    est_lo = (elapsed_years * conf.low) / median_time,
    est_hi = (elapsed_years * conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_M_WP_1987_put_AQI_ix <- tidy(reg_M_WP_1987_2023_ix, conf.int = TRUE) %>%
  # Get only the AQI daily coefficient row
  filter(term == "AQI_daily_on_race_day") %>%
  # Get median of dependent variable
  mutate(
    gender = "M", est_name = "1987_2023",
    type_row = "Daily AQI",
    median_time = median(df_M_WP_1987_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

# Get tidy output with confidence intervals
df_M_WP_1987_put_gr_ix <- tidy(reg_M_WP_1987_2023_ix, conf.int = TRUE) %>%
  # Get only the grade 12 coefficient row
  filter(term == "grade12") %>%
  # Get median of dependent variable
  mutate(
    gender = "M", est_name = "1987_2023",
    type_row = "grade 12 - grade 9",
    median_time = median(df_M_WP_1987_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_M_WP_1987_put_div_ix <- tidy(reg_M_WP_1987_2023_ix, conf.int = TRUE) %>%
  # Get only the division 5 coefficient row
  filter(term == "divisionD5") %>%
  # Get median of dependent variable
  mutate(
    gender = "M", est_name = "1987_2023",
    type_row = "Large-small school",
    median_time = median(df_M_WP_1987_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

# now do 2000 - 2023
# now do F

df_F_WP_2000_put_yr_ix <- tidy(reg_F_WP_2000_2023_ix, conf.int = TRUE) %>%
  # Get only the year coefficient row
  filter(term == "year_count") %>%
  # Get median of dependent variable
  mutate(
    gender = "F", est_name = "2000_2023",
    type_row = func_yr("delta 2000 - 2023"),
    elapsed_years = flx_last_year - 2000,
    median_time = median(df_F_WP_2000_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (elapsed_years * estimate) / median_time,
    est_lo = (elapsed_years * conf.low) / median_time,
    est_hi = (elapsed_years * conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_F_WP_2000_put_ozone_ix <- tidy(reg_F_WP_2000_2023_ix, conf.int = TRUE) %>%
  # Get only the ozone coefficient row
  filter(term == "ozone_racetime") %>%
  # Get median of dependent variable
  mutate(
    gender = "F", est_name = "2000_2023",
    type_row = "Ozone effect",
    median_time = median(df_F_WP_2000_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_F_WP_2000_put_temper_ix <- tidy(reg_F_WP_2000_2023_ix, conf.int = TRUE) %>%
  # Get only the temperature coefficient row
  filter(term == "temper_racetime") %>%
  # Get median of dependent variable
  mutate(
    gender = "F", est_name = "2000_2023",
    type_row = "Temperature effect",
    median_time = median(df_F_WP_2000_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_F_WP_2000_put_PM25_ix <- tidy(reg_F_WP_2000_2023_ix, conf.int = TRUE) %>%
  # Get only the PM2.5 coefficient row
  filter(term == "PM25_daily_on_race_day") %>%
  # Get median of dependent variable
  mutate(
    gender = "F", est_name = "2000_2023",
    type_row = "PM25 effect",
    median_time = median(df_F_WP_2000_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)


df_F_WP_2000_put_gr_ix <- tidy(reg_F_WP_2000_2023_ix, conf.int = TRUE) %>%
  # Get only the grade 12 coefficient row
  filter(term == "grade12") %>%
  # Get median of dependent variable
  mutate(
    gender = "F", est_name = "2000_2023",
    type_row = "grade 12 - grade 9",
    median_time = median(df_F_WP_2000_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_F_WP_2000_put_div_ix <- tidy(reg_F_WP_2000_2023_ix, conf.int = TRUE) %>%
  # Get only the divison 5 coefficient row
  filter(term == "divisionD5") %>%
  # Get median of dependent variable
  mutate(
    gender = "F", est_name = "2000_2023",
    type_row = "Large-small school",
    median_time = median(df_F_WP_2000_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

#males
df_M_WP_2000_put_yr_ix <- tidy(reg_M_WP_2000_2023_ix, conf.int = TRUE) %>%
  # Get only the year coefficient row
  filter(term == "year_count") %>%
  # Get median of dependent variable
  mutate(
    gender = "M", est_name = "2000_2023",
    type_row = func_yr("delta 2000 - 2023"),
    elapsed_years = flx_last_year - 2000,
    median_time = median(df_M_WP_2000_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (elapsed_years * estimate) / median_time,
    est_lo = (elapsed_years * conf.low) / median_time,
    est_hi = (elapsed_years * conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_M_WP_2000_put_ozone_ix <- tidy(reg_M_WP_2000_2023_ix, conf.int = TRUE) %>%
  # Get only the ozone coefficient row
  filter(term == "ozone_racetime") %>%
  # Get median of dependent variable
  mutate(
    gender = "M", est_name = "2000_2023",
    type_row = "Ozone effect",
    median_time = median(df_M_WP_2000_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_M_WP_2000_put_temper_ix <- tidy(reg_M_WP_2000_2023_ix, conf.int = TRUE) %>%
  # Get only the temperature coefficient row
  filter(term == "temper_racetime") %>%
  # Get median of dependent variable
  mutate(
    gender = "M", est_name = "2000_2023",
    type_row = "Temperature effect",
    median_time = median(df_M_WP_2000_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_M_WP_2000_put_PM25_ix <- tidy(reg_M_WP_2000_2023_ix, conf.int = TRUE) %>%
  # Get only the PM2.5 coefficient row
  filter(term == "PM25_daily_on_race_day") %>%
  # Get median of dependent variable
  mutate(
    gender = "M", est_name = "2000_2023",
    type_row = "PM25 effect",
    median_time = median(df_M_WP_2000_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

# Get tidy output with confidence intervals
df_M_WP_2000_put_gr_ix <- tidy(reg_M_WP_2000_2023_ix, conf.int = TRUE) %>%
  # Get only the grade 12 coefficient row
  filter(term == "grade12") %>%
  # Get median of dependent variable
  mutate(
    gender = "M", est_name = "2000_2023",
    type_row = "grade 12 - grade 9",
    median_time = median(df_M_WP_2000_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_M_WP_2000_put_div_ix <- tidy(reg_M_WP_2000_2023_ix, conf.int = TRUE) %>%
  # Get only the divison 5 coefficient row
  filter(term == "divisionD5") %>%
  # Get median of dependent variable
  mutate(
    gender = "M", est_name = "2000_2023",
    type_row = "Large-small school",
    median_time = median(df_M_WP_2000_2023$finish_time_seconds),
    # Normalize estimates and CIs by median
    est = (estimate) / median_time,
    est_lo = (conf.low) / median_time,
    est_hi = (conf.high) / median_time
  ) %>%
  select(gender, est_name, type_row, term, est, est_lo, est_hi)

df_bar_WP_ix <- rbind(
  df_F_WP_1987_put_yr_ix,
  df_F_WP_1987_put_AQI_ix,
  df_F_WP_1987_put_gr_ix,
  df_F_WP_1987_put_div_ix,
  
  df_M_WP_1987_put_yr_ix,
  df_M_WP_1987_put_AQI_ix,
  df_M_WP_1987_put_gr_ix,
  df_M_WP_1987_put_div_ix,
  
  df_F_WP_2000_put_yr_ix,
  df_F_WP_2000_put_ozone_ix,
  df_F_WP_2000_put_temper_ix,
  df_F_WP_2000_put_PM25_ix,
  df_F_WP_2000_put_gr_ix,
  df_F_WP_2000_put_div_ix,
  
  df_M_WP_2000_put_yr_ix,
  df_M_WP_2000_put_ozone_ix,
  df_M_WP_2000_put_temper_ix,
  df_M_WP_2000_put_PM25_ix,
  df_M_WP_2000_put_gr_ix,
  df_M_WP_2000_put_div_ix)

df_bar_WP_ix <- df_bar_WP_ix %>%
  pivot_longer(est:est_hi,
               names_to = "estimate",
               values_to = "value")

df_bar_WP_ix <- df_bar_WP_ix %>% mutate(est_name = factor(est_name),
  term = factor(term),
  estimate = factor(estimate))

df_bar_WP_1987_2023_ix <- df_bar_WP_ix %>%
  filter(est_name == "1987_2023")

df_bar_WP_1987_2023_ix <- df_bar_WP_1987_2023_ix %>%
  mutate(type_row = fct_relevel(type_row,
    func_yr("delta 1987 - 2023"),
  "Daily AQI",
  "grade 12 - grade 9",
  "Large-small school"))

df_bar_WP_2000_2023_ix <- df_bar_WP_ix %>%
  filter(est_name == "2000_2023")

df_bar_WP_2000_2023_ix <- df_bar_WP_2000_2023_ix %>%
  mutate(type_row = fct_relevel(type_row,
    func_yr("delta 2000 - 2023"),
    "Ozone effect",
    "Temperature effect",
    "grade 12 - grade 9",
    "Large-small school"))


# ===== MAKE TABLES AND LIST THEM

list_table_1 <- list(
  `Female all divisions without interactions` = reg_F_WP_1987_2023_noix,
  `Female all divisions with interactions`   = reg_F_WP_1987_2023_ix,
  `Male all divisions without interactions` = reg_M_WP_1987_2023_noix,
  `Male all divisions with interactions`   = reg_M_WP_1987_2023_ix)

summary_table_1 <- modelsummary(
  list_table_1,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik",
  coef_rename = c("year_count" = "Year",
                  
                  "AQI_daily_on_race_day" = "Daily AQI",
                  
                  "grade10" = "Grade 10",
                  "grade11" = "Grade 11",
                  "grade12" = "Grade 12",
                  
                  "divisionD2" = "Division 2",
                  "divisionD3" = "Division 3",
                  "divisionD4" = "Division 4",
                  "divisionD5" = "Division 5",
                  
                  "year_count:grade10" = "Year x Grade 10",
                  "year_count:grade11" = "Year x Grade 11",
                  "year_count:grade12" = "Year x Grade 12",
                  
                  "year_count:divisionD2" = "Year x Division D2",
                  "year_count:divisionD3" = "Year x Division D3",
                  "year_count:divisionD4" = "Year x Division D4",
                  "year_count:divisionD5" = "Year x Division D5",
                  
                  "AQI_daily_on_race_day:grade10" = "AQI x Grade 10",
                  "AQI_daily_on_race_day:grade11" = "AQI x Grade 11",
                  "AQI_daily_on_race_day:grade12" = "AQI x Grade 12",
                  
                  "AQI_daily_on_race_day:divisionD2" = "AQI x Division D2",
                  "AQI_daily_on_race_day:divisionD3" = "AQI x Division D3",
                  "AQI_daily_on_race_day:divisionD4" = "AQI x Division D4",
                  "AQI_daily_on_race_day:divisionD5" = "AQI x Division D5"),
                  
  title = func_yr("Table 1: Female finish times converged to male, state championships, 1987 - 2023"),
  
  notes = list(
    "Standard errors clustered by race identifier + runner identifier.",
    "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))


# ===== TABLES 2a and 2b, by division, 1987-2023 (from the published repository) =====

list_table_2a <- list(
  `Division 1` = reg_F_WP_1987_2023_D1,
  `Division 2` = reg_F_WP_1987_2023_D2,
  `Division 3` = reg_F_WP_1987_2023_D3,
  `Division 4` = reg_F_WP_1987_2023_D4,
  `Division 5` = reg_F_WP_1987_2023_D5)

summary_table_2a <- modelsummary(
  list_table_2a,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik",
  coef_rename = c("year_count" = "Year",
                  "AQI_daily_on_race_day" = "Daily AQI",
#                  "linear_school_AQI_14" = "School AQI",
                  "grade10" = "Grade 10",
                  "grade11" = "Grade 11",
                  "grade12" = "Grade 12"),
  title = func_yr("Table 2a: Female times became faster, state championships, 1987 - 2023"),

notes = list(
  "Standard errors clustered by race identifier + runner identifier.",
  "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))


list_table_2b <- list(
  `Division 1` = reg_M_WP_1987_2023_D1,
  `Division 2` = reg_M_WP_1987_2023_D2,
  `Division 3` = reg_M_WP_1987_2023_D3,
  `Division 4` = reg_M_WP_1987_2023_D4,
  `Division 5` = reg_M_WP_1987_2023_D5)

summary_table_2b <- modelsummary(
  list_table_2b,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik",
  coef_rename = c("year_count" = "Year",
                  "AQI_daily_on_race_day" = "Daily AQI",
#                  "linear_school_AQI_14" = "School AQI",
                  "grade10" = "Grade 10",
                  "grade11" = "Grade 11",
                  "grade12" = "Grade 12"),
  title = func_yr("Table 2b: Male times became faster, state championships, 1987 - 2023"),

notes = list(
  "Standard errors clustered by race identifier + runner identifier.",
  "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))

# ===== TABLE 3 =====
# 2000-2023, all divisions; this was list_table_3. The text calls it Table 3.
 
list_table_3 <- list(
`Female all divisions without interactions` = reg_F_WP_2000_2023_noix,
`Female all divisions with interactions`   = reg_F_WP_2000_2023_ix,
`Male all divisions without interactions` = reg_M_WP_2000_2023_noix,
`Male all divisions with interactions`   = reg_M_WP_2000_2023_ix)

summary_table_3 <- modelsummary(
  list_table_3,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik",
  coef_rename = c("year_count" = "Year",
                  
                  "ozone_racetime" = "Hourly ozone",
                  "temper_racetime" = "Hourly temperature",
                  
                  "PM25_daily_on_race_day" = "Daily PM25",
                   
                  "grade10" = "Grade 10",
                  "grade11" = "Grade 11",
                  "grade12" = "Grade 12",
                  
                  "divisionD2" = "Division 2",
                  "divisionD3" = "Division 3",
                  "divisionD4" = "Division 4",
                  "divisionD5" = "Division 5",
                  
                  "year_count:grade10" = "Year x Grade 10",
                  "year_count:grade11" = "Year x Grade 11",
                  "year_count:grade12" = "Year x Grade 12",
                  
                  "year_count:divisionD2" = "Year x Division D2",
                  "year_count:divisionD3" = "Year x Division D3",
                  "year_count:divisionD4" = "Year x Division D4",
                  "year_count:divisionD5" = "Year x Division D5",
                  
                  "AQI_daily_on_race_day:grade10" = "AQI x Grade 10",
                  "AQI_daily_on_race_day:grade11" = "AQI x Grade 11",
                  "AQI_daily_on_race_day:grade12" = "AQI x Grade 12",
                  
                  "AQI_daily_on_race_day:divisionD2" = "AQI x Division D2",
                  "AQI_daily_on_race_day:divisionD3" = "AQI x Division D3",
                  "AQI_daily_on_race_day:divisionD4" = "AQI x Division D4",
                  "AQI_daily_on_race_day:divisionD5" = "AQI x Division D5"),
  
  title = func_yr("Table 3: Female and male finish times fell, state championships, 2000 - 2023"),
  
  notes = list(
    "Standard errors clustered by race identifier + runner identifier.",
    "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))


# ===== POOLED FEMALES AND MALES, WOODWARD PARK, 1987-2023 =====
# This was list_table_pooled_WP. The text has no table for it, so it has a name of its own
# and is not in the numbered list below.

list_table_pooled_WP <- list(
  `Female and male, pooled with interactions` = reg_FM_WP_pool_1987_2023_ix)

table_pooled_WP <- modelsummary(
  list_table_pooled_WP,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik",
  coef_rename = c("year_count" = "Year",
                  
                  "AQI_daily_on_race_day" = "Daily AQI",
                  
                  "genderMALE" = "Male",
                  
                  "year_count:genderMALE" = "Year x Male",
                  
                  "grade10" = "Grade 10",
                  "grade11" = "Grade 11",
                  "grade12" = "Grade 12",
                  
                  "divisionD2" = "Division 2",
                  "divisionD3" = "Division 3",
                  "divisionD4" = "Division 4",
                  "divisionD5" = "Division 5",
                  
                  "genderMALE:grade10" = "Male x Grade 10",
                  "genderMALE:grade11" = "Male x Grade 11",
                  "genderMALE:grade12" = "Male x Grade 12",
                  
                  "genderMALE:divisionD2" = "Male x Division D2",
                  "genderMALE:divisionD3" = "Male x Division D3",
                  "genderMALE:divisionD4" = "Male x Division D4",
                  "genderMALE:divisionD5" = "Male x Division D5",
                  
                  "AQI_daily_on_race_day:genderMALE" = "Male x Daily AQI"),
  
  title = func_yr("Female and male finish times ***, state championships, 1987 - 2023"),
  
  notes = list(
    "Standard errors clustered by race identifier + runner identifier.",
    "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))


# ===== TABLES 4a, 4b and 4c (from the published repository) =====

list_table_4a <- list(
  `Division 1` = reg_F_WP_2000_2023_D1,
  `Division 2` = reg_F_WP_2000_2023_D2,
  `Division 3` = reg_F_WP_2000_2023_D3,
  `Division 4` = reg_F_WP_2000_2023_D4,
  `Division 5` = reg_F_WP_2000_2023_D5)

min_P_PM25_F_WP_2000 <- c(
  `SE_D1` = fixest::pvalue(reg_F_WP_2000_2023_D1)["PM25_daily_on_race_day"],
  `SE_D2` = fixest::pvalue(reg_F_WP_2000_2023_D2)["PM25_daily_on_race_day"],
  `SE_D3` = fixest::pvalue(reg_F_WP_2000_2023_D3)["PM25_daily_on_race_day"],
  `SE_D4` = fixest::pvalue(reg_F_WP_2000_2023_D4)["PM25_daily_on_race_day"],
  `SE_D5` = fixest::pvalue(reg_F_WP_2000_2023_D5)["PM25_daily_on_race_day"]) %>% 
  min()

summary_table_4a <- modelsummary(
  list_table_4a,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik",
  coef_rename = c("year_count" = "Year",
                  "ozone_racetime" = "Hourly ozone",
                  "temper_racetime" = "Hourly temperature",
                  "PM25_daily_on_race_day" = "Daily PM 2.5",
 #                 "linear_school_AQI_14" = "School AQI",
                  "grade10" = "Grade 10",
                  "grade11" = "Grade 11",
                  "grade12" = "Grade 12",
                  "divisionD2" = "Division 2",
                  "divisionD3" = "Division 3",
                  "divisionD4" = "Division 4",
                  "divisionD5" = "Division 5"),
  title = func_yr("Table 4a: Female times quickened with few environmental effects, state championships, 2000 - 2023"),
 
 notes = list(
   "Standard errors clustered by race identifier + runner identifier.",
   "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))

list_table_4b <- list(
  `Division 1` = reg_M_WP_2000_2023_D1,
  `Division 2` = reg_M_WP_2000_2023_D2,
  `Division 3` = reg_M_WP_2000_2023_D3,
  `Division 4` = reg_M_WP_2000_2023_D4,
  `Division 5` = reg_M_WP_2000_2023_D5)

min_P_PM25_M_WP_2000 <- c(
  `SE_D1` = fixest::pvalue(reg_M_WP_2000_2023_D1)["PM25_daily_on_race_day"],
  `SE_D2` = fixest::pvalue(reg_M_WP_2000_2023_D2)["PM25_daily_on_race_day"],
  `SE_D3` = fixest::pvalue(reg_M_WP_2000_2023_D3)["PM25_daily_on_race_day"],
  `SE_D4` = fixest::pvalue(reg_M_WP_2000_2023_D4)["PM25_daily_on_race_day"],
  `SE_D5` = fixest::pvalue(reg_M_WP_2000_2023_D5)["PM25_daily_on_race_day"]) %>% 
  min()


summary_table_4b <- modelsummary(
  list_table_4b,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik",
  coef_rename = c("year_count" = "Year",
                  "ozone_racetime" = "Hourly ozone",
                  "temper_racetime" = "Hourly temperature",
                  "PM25_daily_on_race_day" = "Daily PM 2.5",
#                  "linear_school_AQI_14" = "School AQI",
                  "grade10" = "Grade 10",
                  "grade11" = "Grade 11",
                  "grade12" = "Grade 12"),
 
  title = func_yr("Table 4b: Male times quickened with some slowing effect of temperature,
state championships, 2000 - 2023"),

notes = list(
  "Standard errors clustered by race identifier + runner identifier.",
  "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))

list_table_4c <- list(
  `Female, 1987-2023` = reg_F_WP_1987_2023_D1D2_Q5,
  `Male, 1987-2023` =   reg_M_WP_1987_2023_D1D2_Q5,
  `Female, 2000-2023` = reg_F_WP_2000_2023_D1D2_Q5,
  `Male, 2000-2023` = reg_M_WP_2000_2023_D1D2_Q5)

names(list_table_4c) <- func_yr(names(list_table_4c))


summary_table_4c <- modelsummary(
  list_table_4c,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik",
  coef_rename = c("year_count" = "Year",
                  "AQI_daily_on_race_day" = "Daily AQI",
                  "ozone_racetime" = "Hourly ozone",
                  "temper_racetime" = "Hourly temperature",
                  "PM25_daily_on_race_day" = "Daily PM 2.5",
                  "grade10" = "Grade 10",
                  "grade11" = "Grade 11",
                  "grade12" = "Grade 12",
                  "divisionD2" = "Division 2"),
  title = func_yr("Table 4c:  Top quintile times quickened at similar rates among females and males, D1 & D2, state championships, 1987 - 2023"),
  
  notes = list(
    "Standard errors clustered by race identifier + runner identifier.",
    "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))

# ===== 

list_table_5a <- list(
  `All divisions` = reg_F_MTSAC_ix,
  `Divisions 1 & 2` = reg_F_MTSAC_D1D2,
  `Division 3` = reg_F_MTSAC_D3D3,
  `Divisions 4 & 5` = reg_F_MTSAC_D4D5)

summary_table_5a <- modelsummary(
  list_table_5a,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik",
  coef_rename = c("year_count" = "Year",
                  "ozone_racetime" = "Hourly ozone",
                  "temper_racetime" = "Hourly temperature",
                  "course_long" = "Longer course, 2024 on",
                  "course_rain" = "Rain course, 2026",
                  "PM25_daily_on_race_day" = "Daily PM 2.5",
                  #                  "linear_school_AQI_14" = "School AQI",
                  "program_score" = "Program",
                  "grade10" = "Grade 10",
                  "grade11" = "Grade 11",
                  "grade12" = "Grade 12",
                  "divisionD3" = "Division 3",
                  "divisionD4_D5" = "Divisions 4 & 5"),
  title = func_yr("Table 5a: Female times generally became faster, Mt SAC, 2002 - 2023"),
  
  notes = list(
    "Standard errors clustered by race identifier + runner identifier.",
    "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))

list_table_5b <- list(
  `All divisions` = reg_M_MTSAC_ix,
  `Divisions 1 & 2` = reg_M_MTSAC_D1D2,
  `Division 3` = reg_M_MTSAC_D3D3,
  `Division 4 & 5` = reg_M_MTSAC_D4D5)

summary_table_5b <- modelsummary(
  list_table_5b,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik",
  coef_rename = c("year_count" = "Year",
                  "ozone_racetime" = "Hourly ozone",
                  "temper_racetime" = "Hourly temperature",
                  "course_long" = "Longer course, 2024 on",
                  "course_rain" = "Rain course, 2026",
                  "PM25_daily_on_race_day" = "Daily PM 2.5",
                  #                  "linear_school_AQI_14" = "School AQI",
                  "program_score" = "Program",
                  "grade10" = "Grade 10",
                  "grade11" = "Grade 11",
                  "grade12" = "Grade 12",
                  "divisionD3" = "Division 3",
                  "divisionD4_D5" = "Divisions 4 & 5"),
  title = func_yr("Table 5b: Male times quickened generally with some slowing effects of 
higher ozone levels, Mt SAC, 2002 - 2023"),
  
  notes = list(
    "Standard errors clustered by race identifier + runner identifier.",
    "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))

list_table_6 <- list(
  `Female` = reg_F_MTSAC_D1D2_Q5,
  `Male`   = reg_M_MTSAC_D1D2_Q5)

summary_table_6 <- modelsummary(
  list_table_6,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik",
  coef_rename = c("year_count" = "Year",
                  "ozone_racetime" = "Hourly ozone",
                  "temper_racetime" = "Hourly temperature",
                  "course_long" = "Longer course, 2024 on",
                  "course_rain" = "Rain course, 2026",
                  "PM25_daily_on_race_day" = "Daily PM 2.5",
                  #                 "linear_school_AQI_14" = "School AQI",
                  "program_score" = "Program",
                  "grade10" = "Grade 10",
                  "grade11" = "Grade 11",
                  "grade12" = "Grade 12"),
  title = func_yr("Table 6: Small effects of year and ozone, none of temperature, on top quintile times, D1 & D2, Mt SAC, 2002 - 2023"),
  
  notes = list(
    "Standard errors clustered by race identifier + runner identifier.",
    "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))


# ========== TABLE 7  ========== 
# render table 7 
# POOLED INTERACTIONS MODEL MT SAC FEMALES AND MALES, 2002 - 2023
# NB: PM 2.5 excluded because too many missing values for hourly and daily measurements

df_F_MTSAC_pool <- df_F_MTSAC %>% select(race_name,year,year_count,course,gender,
  section,school,program_score,runner_name,runner_id,
  ozone_racetime,temper_racetime,course_long,course_rain,PM25_daily_on_race_day,
  AQI_daily_on_race_day,grade,division,finish_time_seconds)

df_M_MTSAC_pool <- df_M_MTSAC %>% select(race_name,year,year_count,course,gender,
  section,school,program_score,runner_name,runner_id,
  ozone_racetime,temper_racetime,course_long,course_rain,PM25_daily_on_race_day,
  AQI_daily_on_race_day,grade,division,finish_time_seconds)

df_F_WP_2002_2023_pool <- df_F_WP_2000_2023 %>% select(race_name,year,year_count,
  course,gender,runner_name, runner_id,
  section,school,program_score,
  ozone_racetime,temper_racetime,course_long,course_rain,PM25_daily_on_race_day,
  AQI_daily_on_race_day,grade,division,finish_time_seconds) %>%
  filter(year >= 2002) %>%
  mutate(year_count = year - 2001)

df_F_WP_2002_2023_pool <- df_F_WP_2002_2023_pool %>% 
  mutate(division = as.character(division))

df_F_WP_2002_2023_pool$division <-  
  str_replace_all(df_F_WP_2002_2023_pool$division,
                  c("^D1" = "D1_D2",
                    "^D2" = "D1_D2",
                    "^D3"    = "D3",
                    "^D4" = "D4_D5",
                    "^D5" = "D4_D5"))

df_F_WP_2002_2023_pool <- df_F_WP_2002_2023_pool %>% mutate(division = 
  factor(division, levels = c("D1_D2","D3","D4_D5")))

# now the males
df_M_WP_2002_2023_pool <- df_M_WP_2000_2023 %>% select(race_name,year,year_count,course,gender,
  section,school,program_score,runner_name,runner_id,
  ozone_racetime,temper_racetime,course_long,course_rain,PM25_daily_on_race_day,
  AQI_daily_on_race_day,grade,division,finish_time_seconds) %>% 
  filter(year >= 2002)  %>%
  mutate(year_count = year - 2001)

df_M_WP_2002_2023_pool <- df_M_WP_2002_2023_pool %>% 
  mutate(division = as.character(division))

df_M_WP_2002_2023_pool$division <-  
  str_replace_all(df_M_WP_2002_2023_pool$division,
                  c("^D1" = "D1_D2",
                    "^D2" = "D1_D2",
                    "^D3"    = "D3",
                    "^D4" = "D4_D5",
                    "^D5" = "D4_D5"))

df_M_WP_2002_2023_pool <- df_M_WP_2002_2023_pool %>% mutate(division = 
    factor(division, levels = c("D1_D2","D3","D4_D5")))

# bind the files

df_pool_MTSAC_WP_2002_2023 <- rbind(df_F_MTSAC_pool,
  df_F_WP_2002_2023_pool,df_M_MTSAC_pool,df_M_WP_2002_2023_pool) %>%
  arrange(year,course,gender)

# do the pooled regressions

reg_pool_2002_2023_noix  <- feols(finish_time_seconds ~ 
  course +
  gender + 
  year_count + 
  year_count:gender +  
  ozone_racetime +
  temper_racetime +
  ..course +
  grade + 
  division,           
  cluster = ~ race_name + runner_id,
  data = df_pool_MTSAC_WP_2002_2023)

(sry_reg_pool_2002_2023_noix <- summary(reg_pool_2002_2023_noix))

reg_pool_2002_2023_ix  <- feols(finish_time_seconds ~ 
  course +
  gender + 
  year_count + 
  year_count:gender +  
  ozone_racetime +
  ozone_racetime:gender +  
  temper_racetime +
  ..course +
  temper_racetime:gender +
  grade + 
  gender:grade +
  division +
  division:gender,
  cluster = ~ race_name + runner_id,
  data = df_pool_MTSAC_WP_2002_2023)

(sry_reg_pool_2002_2023_ix <- summary(reg_pool_2002_2023_ix))

list_table_7 <- list(
  `pooled MTSAC WP without interactions` = reg_pool_2002_2023_noix,
  `pooled MTSAC WP with interactions` = reg_pool_2002_2023_ix)

# LIST Table 7

summary_table_7 <- modelsummary(
  list_table_7,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik",
  coef_rename = c("courseWoodward Park" = "Woodward Park",
                  "genderMALE" = "Male",
                  "year_count" = "Year",
                  "year_count:gender" = "Male x year",
                  "ozone_racetime" = "Hourly ozone",
                  "temper_racetime" = "Hourly temper",
                  "course_long" = "Longer Mt SAC course, 2024 on",
                  "course_rain" = "Mt SAC rain course, 2026",
                  "grade10" = "Grade 10",
                  "grade11" = "Grade 11",
                  "grade12" = "Grade 12",
                  "divisionD3" = "Division D3",
                  "divisionD4_D5" = "Division D4 D5",
                  "genderMALE:year_count" = "Male x year",
                  "genderMALE:ozone_racetime" = "Male x ozone",
                  "genderMALE:temper_racetime" = "Male x temperature",
                  "genderMALE:grade10" = "Male x Grade 10",
                  "genderMALE:grade11" = "Male x Grade 11",
                  "genderMALE:grade12" = "Male x Grade 12",
                  "genderMALE:divisionD3" = "Male x D3",
                  "genderMALE:divisionD4_D5" = "Male x D4-D5"),
  
  title = func_yr("Table 7: Gender interactions were unimportant for year and ozone but not for temperature, Mt SAC and Woodward Park, 2002-2023"),
  
  notes = list(
    "Standard errors clustered by race identifier + runner identifier.",
    "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))

# list Table 8

# LIST_REG_DND comes from 3A_COMPARE_WP_MTSAC_4.R


list_table_8 <- list(
  `Females, DnD` = LIST_REG_DND$reg_F_MTSAC_WP_DnD,
  `Females, DnD and runner FE` = LIST_REG_DND$reg_F_MTSAC_WP_DnD_FE,
  `Males, DnD` = LIST_REG_DND$reg_M_MTSAC_WP_DnD,
  `Males, DnD and runner FE` = LIST_REG_DND$reg_M_MTSAC_WP_DnD_FE)

summary_table_8 <- modelsummary(
  list_table_8,
  output = "flextable",
  estimate = c("{estimate}{stars}"),
  gof_omit = ".IC|Lik|Within|Std|FE",
  coef_rename = c("finish_time_seconds_MTSAC" = "Finish time at Mt SAC",
                  "year_count_MTSAC" = "Year",
                  "d_ozone_racetime" = "Delta ozone",
                  "d_temper_racetime" = "Delta temperature",
                  "course_long_MTSAC" = "Longer course, 2024 on",
                  "course_rain_MTSAC" = "Rain course, 2026",
                  "grade_MTSAC10" = "Grade 10",
                  "grade_MTSAC11" = "Grade 11",
                  "grade_MTSAC12" = "Grade 12"),
  
  title = func_yr("Table 8: Runner fixed effects improved the fit; temperature had significant effects and ozone did not, Mt SAC and Woodward Park, 2002 - 2023"),
  
  notes = list(
    "Standard errors clustered by year in all models; 
    columns 2 and 4 include runner fixed effects and only runners with two or more years.",
    "In columns 2 and 4 year and grade cannot be separated, because a runner advances one grade each year; their coefficients should not be interpreted.",
    "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))

# numbers for the text on runner fixed effects

# adjusted R2 of three models on the same runners, those with two or more years:
# covariates only, runner effects only, and both
func_fit_DnD <- function(df) {
  reg_both <- feols(fml_DnD, fixef = "runner_name_MTSAC", fixef.rm = "singletons",
                    data = df, notes = FALSE)
  df_same <- df[obs(reg_both), ]
  reg_covariates <- feols(fml_DnD, data = df_same)
  reg_runners <- feols(d_finish_time_seconds ~ 1 | runner_name_MTSAC, data = df_same)
  data.frame(adj_r2_covariates = unname(r2(reg_covariates, "ar2")),
             adj_r2_runners = unname(r2(reg_runners, "ar2")),
             adj_r2_both = unname(r2(reg_both, "ar2")))
}

df_fit_DnD <- rbind(F = func_fit_DnD(df_F_MTSAC_WP_mj), M = func_fit_DnD(df_M_MTSAC_WP_mj))

# female and male coefficients in Table 8, without and with runner effects
func_cmp_DnD <- function(reg_F, reg_M, term) {
  flx_diff <- unname(coef(reg_F)[term] - coef(reg_M)[term])
  flx_se <- sqrt(vcov(reg_F)[term, term] + vcov(reg_M)[term, term])
  data.frame(term = term, Female = unname(coef(reg_F)[term]), Male = unname(coef(reg_M)[term]),
             diff_FM = flx_diff, se_diff = flx_se, P_value = 2 * pnorm(-abs(flx_diff / flx_se)))
}

df_cmp_FM_DnD <- rbind(
  func_cmp_DnD(LIST_REG_DND$reg_F_MTSAC_WP_DnD, LIST_REG_DND$reg_M_MTSAC_WP_DnD, "year_count_MTSAC"),
  func_cmp_DnD(LIST_REG_DND$reg_F_MTSAC_WP_DnD, LIST_REG_DND$reg_M_MTSAC_WP_DnD, "d_temper_racetime"))
rownames(df_cmp_FM_DnD) <- df_cmp_FM_DnD$term

flx_P_temper_FE <- func_cmp_DnD(LIST_REG_DND$reg_F_MTSAC_WP_DnD_FE,
                                LIST_REG_DND$reg_M_MTSAC_WP_DnD_FE, "d_temper_racetime")$P_value

flx_P_year_DnD_F <- LIST_REG_DND$reg_F_MTSAC_WP_DnD$p.value["year_count_MTSAC"]
flx_P_year_DnD_M <- LIST_REG_DND$reg_M_MTSAC_WP_DnD$p.value["year_count_MTSAC"]

# make the list of tables

lst_summary_tab <- ls(pattern = "summary_table_\\d{1}")

names(lst_summary_tab) <- c(
  "Table 1", "Table 2a", "Table 2b", "Table 3",
  "Table 4a", "Table 4b", "Table 4c", "Table 5a",
  "Table 5b", "Table 6", "Table 7", "Table 8")

# ===== Apply flextable formatting to all summary tables =====
# Find all summary_table objects
table_names <- ls(pattern = "^summary_table_\\d")

# Apply formatting function to each
for (tbl in table_names) {
  assign(tbl, func_format_flextable(get(tbl)))
}

# Optional: confirmation message
message("Formatted ", length(table_names), " tables with func_format_flextable()")


df_M_WP_readin <- func_read_run(flx_file_M_WP)

count_original_sample_M_WP <- dim(df_M_WP_readin)[1]

# verify variable types and filter missing values

df_M_WP_1987_2023 <- func_filters_run_WP(df_M_WP_readin)

count_valid_sample_M_WP <- dim(df_M_WP_1987_2023)[1]

(abs_sample_erosion_M_WP <- count_original_sample_M_WP - count_valid_sample_M_WP)

(rel_sample_erosion_M_WP <- abs_sample_erosion_M_WP / count_original_sample_M_WP)

# ===== REGRESSIONS FOR WOODWARD PARK, MALES, ALL DIVISIONS, 1987-2023 =====

reg_M_WP_1987_2023_noix <- feols(finish_time_seconds ~ 
  year_count +
  AQI_daily_on_race_day +
  grade +
  division,
  cluster = ~ race_name + runner_id,
  data = df_M_WP_1987_2023)


reg_M_WP_1987_2023_ix <- feols(
  finish_time_seconds ~ year_count + AQI_daily_on_race_day + 
    grade + division +
    year_count:grade +
    year_count:division +
    AQI_daily_on_race_day:grade +
    AQI_daily_on_race_day:division,
  cluster = ~ race_name + runner_id, 
  data = df_M_WP_1987_2023)

sry_M_WP_AQI_1987_2023_noix <- func_sry_reg_dat_M_WP(df_M_WP_1987_2023)

sry_M_WP_AQI_1987_2023_ix <- func_sry_reg_dat_M_WP(df_M_WP_1987_2023)

func_M_WP_1987_2023_D <- function(df){
  feols(finish_time_seconds ~ 
  year_count + 
  AQI_daily_on_race_day +
  grade, 
  clusters = ~ race_name + runner_id,
  data = df)}

# text_stats_M_WP_AQI_1987_2023 <- func_stats_reg_WP(df_M_WP_1987_2023)

sry_M_WP_AQI_1987_2023 <- func_sry_reg_dat_M_WP(df_M_WP_1987_2023)

func_M_WP_1987_2023_D <- function(df){
  feols(finish_time_seconds ~ 
              year_count + 
              AQI_daily_on_race_day +
              grade, 
            cluster = ~ race_name + runner_id,
            data = df)}

# ===== REGRESSION DATA FOR WOODWARD PARK, maleS, DIVISIONS D1-D5, 1987 - 2023 =====

df_M_WP_1987_2023_D1 <- df_M_WP_1987_2023 %>% filter(division == "D1")
df_M_WP_1987_2023_D2 <- df_M_WP_1987_2023 %>% filter(division == "D2")
df_M_WP_1987_2023_D1D2 <- df_M_WP_1987_2023 %>% 
  filter(division == "D1" | division == "D2")
df_M_WP_1987_2023_D3 <- df_M_WP_1987_2023 %>% filter(division == "D3")
df_M_WP_1987_2023_D4 <- df_M_WP_1987_2023 %>% filter(division == "D4")
df_M_WP_1987_2023_D5 <- df_M_WP_1987_2023 %>% filter(division == "D5")

reg_M_WP_1987_2023_D1 <- func_M_WP_1987_2023_D(df_M_WP_1987_2023_D1)
reg_M_WP_1987_2023_D2 <- func_M_WP_1987_2023_D(df_M_WP_1987_2023_D2)
reg_M_WP_1987_2023_D1D2 <- func_M_WP_1987_2023_D(df_M_WP_1987_2023_D1D2)
reg_M_WP_1987_2023_D3 <- func_M_WP_1987_2023_D(df_M_WP_1987_2023_D3)
reg_M_WP_1987_2023_D4 <- func_M_WP_1987_2023_D(df_M_WP_1987_2023_D4)
reg_M_WP_1987_2023_D5 <- func_M_WP_1987_2023_D(df_M_WP_1987_2023_D5)

lsreg_M_WP_1987_2023_divs <- mget(ls(pattern = "reg_M_WP_1987_2023_D\\d{1}$"))

# ===== top quintile regressions for males D1D2 1987-2023 =====

# Calculate the 80th percentile threshold

threshold_M_WP_1987_2023_D1D2_Q5  <- quantile(df_M_WP_1987_2023_D1D2$finish_time_seconds, 
  probs = 0.2, na.rm = TRUE)

# Slice the D1 dataframe to get rows in the top quintile
# NB: "dfqnt" denotes a data frame sliced on a given quantile

dfqnt_M_WP_1987_2023_D1D2_Q5 <- df_M_WP_1987_2023_D1D2[df_M_WP_1987_2023_D1D2$finish_time_seconds <= threshold_M_WP_1987_2023_D1D2_Q5, ]

func_M_WP_1987_2023 <- function(df){
  
  df <- droplevels(df) 
  feols(finish_time_seconds ~ 
              year_count + 
              AQI_daily_on_race_day + 
              grade +
              division,
            cluster = ~ race_name + runner_id,
            data = df)}

reg_M_WP_1987_2023_D1D2_Q5 <- func_M_WP_1987_2023(dfqnt_M_WP_1987_2023_D1D2_Q5)

# ===== ESTIMATES FOR WOODWARD PARK, POOLED FEMALE & MALE, 1987-2023 =====

df_F_WP_1987_2023_pool <- df_F_WP_1987_2023 %>% select(race_name,year,year_count,course,gender,
section,school,program_score,runner_name,runner_id,
ozone_racetime,temper_racetime,PM25_daily_on_race_day,
AQI_daily_on_race_day,grade,division,finish_time_seconds)

df_M_WP_1987_2023_pool <- df_M_WP_1987_2023 %>% select(race_name,year,year_count,course,gender,
section,school,program_score,runner_name,runner_id,
ozone_racetime,temper_racetime,PM25_daily_on_race_day,
AQI_daily_on_race_day,grade,division,finish_time_seconds)

df_FM_WP_1987_2023_pool <- rbind(df_F_WP_1987_2023_pool,df_M_WP_1987_2023_pool)

reg_FM_WP_1987_pool_ix <- feols(finish_time_seconds ~ 
  year_count + 
  ozone_racetime +
  temper_racetime +
  PM25_daily_on_race_day +
  gender +
  grade +
  division +
  year_count:gender +
  gender:grade +
  gender:division,
  cluster = ~ race_name + runner_id,
  data = df_FM_WP_1987_2023_pool)

# ===== WOODWARD PARK, MALES, ALL DIVISIONS, 2000-2023 =====
# same steps as for females in 1A

df_M_WP_2000_2023 <- filter(df_M_WP_1987_2023, year >= 2000)

df_M_WP_2000_2023$year_count <- df_M_WP_2000_2023$year - 1999

reg_M_WP_2000_2023_noix <- feols(finish_time_seconds ~ 
  year_count + 
  ozone_racetime +
  temper_racetime +
  PM25_daily_on_race_day +
  grade +
  division, 
  cluster = ~ race_name + runner_id,
  data = df_M_WP_2000_2023)

reg_M_WP_2000_2023_ix <- feols(finish_time_seconds ~ 
  year_count + 
  ozone_racetime +
  temper_racetime +
  PM25_daily_on_race_day +
  grade +
  division +
  year_count:grade +
  year_count:division,
  cluster = ~ race_name + runner_id,
  data = df_M_WP_2000_2023)

func_M_WP_2000_2023_D <- function(df){
  feols(finish_time_seconds ~ 
              year_count + 
              ozone_racetime +
              temper_racetime +
              PM25_daily_on_race_day +
              grade, 
            cluster = ~ race_name + runner_id,
            data = df)}

# regressions by each of the five divisions plus merged D1D2

df_M_WP_2000_2023_D1 <- df_M_WP_2000_2023 %>% filter(division == "D1")
df_M_WP_2000_2023_D2 <- df_M_WP_2000_2023 %>% filter(division == "D2")
df_M_WP_2000_2023_D1D2 <- df_M_WP_2000_2023 %>% filter(division == "D1" | division == "D2")
df_M_WP_2000_2023_D3 <- df_M_WP_2000_2023 %>% filter(division == "D3")
df_M_WP_2000_2023_D4 <- df_M_WP_2000_2023 %>% filter(division == "D4")
df_M_WP_2000_2023_D5 <- df_M_WP_2000_2023 %>% filter(division == "D5")

reg_M_WP_2000_2023_D1 <- func_M_WP_2000_2023_D(df_M_WP_2000_2023_D1)
reg_M_WP_2000_2023_D2 <- func_M_WP_2000_2023_D(df_M_WP_2000_2023_D2)
reg_M_WP_2000_2023_D1D2 <- func_M_WP_2000_2023_D(df_M_WP_2000_2023_D1D2)
reg_M_WP_2000_2023_D3 <- func_M_WP_2000_2023_D(df_M_WP_2000_2023_D3)
reg_M_WP_2000_2023_D4 <- func_M_WP_2000_2023_D(df_M_WP_2000_2023_D4)
reg_M_WP_2000_2023_D5 <- func_M_WP_2000_2023_D(df_M_WP_2000_2023_D5)


# ===== top quintile regression for males D1D2 2003-2023 =====
# Calculate the 20th percentile threshold


threshold_M_WP_2000_2023_D1D2_Q5  <- quantile(df_M_WP_2000_2023_D1D2$finish_time_seconds, 
                                              probs = 0.2, na.rm = TRUE)

# Slice the D1D2 dataframe to get rows in the top quintile

dfqnt_M_WP_2000_2023_D1D2_Q5 <- 
  df_M_WP_2000_2023_D1D2[df_M_WP_2000_2023_D1D2$finish_time_seconds <= threshold_M_WP_2000_2023_D1D2_Q5, ]

lsdf_M_WP_qnt <- mget(ls(pattern = "dfqnt_M_WP.+_Q5$"))

dfqnt_M_WP_2000_2023_D1D2_Q5 <- dfqnt_M_WP_2000_2023_D1D2_Q5 %>% droplevels()


# describe data for D1D2_Q5
sry_M_WP_AQI_2000_2023_D1D2_Q5 <- func_sry_reg_dat_M_WP(dfqnt_M_WP_2000_2023_D1D2_Q5)

# Then run regression without and with interactions

reg_M_WP_2000_2023_D1D2_Q5_noix <- feols(finish_time_seconds ~
  year_count +
  ozone_racetime +
  temper_racetime +
  PM25_daily_on_race_day +
  division +
  grade,
  cluster = ~ race_name + runner_id,
  data = dfqnt_M_WP_2000_2023_D1D2_Q5)

reg_M_WP_2000_2023_D1D2_Q5_ix <- feols(finish_time_seconds ~
  year_count +
  ozone_racetime +
  temper_racetime +
  PM25_daily_on_race_day +
  division +
  grade +
  year_count:grade,
  cluster = ~ race_name + runner_id,
  data = dfqnt_M_WP_2000_2023_D1D2_Q5)

# name used by 1C and by the text and Table 4c, see flx_text_models in SETTINGS_2.R
reg_M_WP_2000_2023_D1D2_Q5 <- get(paste0("reg_M_WP_2000_2023_D1D2_Q5_", flx_text_models))

# POOLED INTERACTIONS MODELs WP FEMALES AND MALES
# 1987-2023 and 2000-2023
# NB: PM 2.5 excluded because too many missing values for hourly and daily measurements

df_F_WP_pool_1987_2023 <- df_F_WP_1987_2023 %>% select(race_name,year,year_count,course,gender,
  section,school,program_score,runner_name,runner_id,
  ozone_racetime,temper_racetime,PM25_daily_on_race_day,
  AQI_daily_on_race_day,grade,division,finish_time_seconds)

df_M_WP_pool_1987_2023 <- df_M_WP_1987_2023 %>% select(race_name,year,year_count,course,gender,
  section,school,program_score,runner_name,runner_id,
  ozone_racetime,temper_racetime,PM25_daily_on_race_day,
  AQI_daily_on_race_day,grade,division,finish_time_seconds)

df_FM_WP_pool_1987_2023 <- rbind(df_F_WP_pool_1987_2023,df_M_WP_pool_1987_2023)

reg_FM_WP_pool_1987_2023_ix <- feols(
  finish_time_seconds ~ 
    year_count + 
    AQI_daily_on_race_day + 
    gender + 
    grade + 
    division +
    
    gender:year_count +
    gender:AQI_daily_on_race_day +
    gender:grade +
    gender:division,
  
  cluster = ~ race_name + runner_id, 
  data = df_FM_WP_pool_1987_2023)

# The pooled Mt SAC - Woodward Park models and Table 7 were also here, before the
# Mt SAC data are read in 2A and 2B. 4A_RENDER_TABLES_2.R makes them.

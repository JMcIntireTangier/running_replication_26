# ===== 5A_RUN_BELLJEFF.R =====
#
# Bell-Jeff (Griffith Park) as the third site, 1999-2026. Tables 9, 10 and 11.
#  A  race-time conditions at the three sites (Table 9)
#  B  finish-time models at Bell-Jeff, women and men, in the form used for Mt SAC (Table 10)
#  C  the same runner at Bell-Jeff and Mt SAC in one year, in the form of Table 8 (Table 11)
#
# Bell-Jeff races are run on one day a year, and ozone and temperature rise together through
# that morning, so year, ozone and temperature are hard to separate there. Part C is the stronger test.
#
# Sourced by MARKDOWN_RUNNING_CA_7.Rmd after 4A_RENDER_TABLES_6.R. To run it alone, first source
# LIBRARIES_ARTICLE.R and SETTINGS_6.R. Prints nothing; the results are in df_cond, df_cond_year,
# df_tab_BJ, df_collinear and df_tab_BJ_MTSAC.

flx_file_BJ <- c(F = "RUN_F_BJ_V1.RDS", M = "RUN_M_BJ_V1.RDS")
flx_file_MT <- c(F = flx_file_F_MTSAC, M = flx_file_M_MTSAC)
flx_file_WP2 <- c(F = flx_file_F_WP, M = flx_file_M_WP)
flx_col <- c("race_name", "year", "start_time", "school", "runner_name", "runner_id", "grade", "finish_time_seconds",
             "ozone_racetime", "temper_racetime", "AQI_daily_on_race_day", "PM25_daily_on_race_day", "program_score", "course_variant")

# ===== sample =====
func_BJ <- function(g) readRDS(flx_file_BJ[[g]]) %>%
     filter(!is.na(ozone_racetime), !is.na(temper_racetime), !race_anomaly, data_quality != "low_ocr",
            finish_time_seconds <= 1800) %>%
     mutate(grade = factor(grade, levels = 9:12), course_length = fct_relevel(course_length, "1999-2018: not stated"))
LIST_BJ <- map(c(F = "F", M = "M"), func_BJ)
LIST_MT <- map(c(F = "F", M = "M"), ~ readRDS(flx_file_MT[[.x]]) %>% select(any_of(flx_col)) %>%
                    mutate(across(c(school, grade), as.character), start_time = as.numeric(start_time)))
LIST_WP <- map(c(F = "F", M = "M"), ~ readRDS(flx_file_WP2[[.x]]) %>% select(any_of(flx_col)) %>%
                    mutate(across(c(school, grade), as.character), start_time = as.numeric(start_time)))

# ===== A. conditions at the three sites, each race counted once =====
func_cond <- function(LIST, flx_site) bind_rows(LIST) %>%
     mutate(start_time = as.numeric(start_time)) %>% filter(year %in% 2002:2026) %>%
     distinct(year, race_name, .keep_all = TRUE) %>%
     filter(!is.na(ozone_racetime), !is.na(temper_racetime)) %>%
     summarise(site = flx_site, years = n_distinct(year), races = n(), start_hour_median = median(start_time) / 3600,
               ozone_mean = mean(ozone_racetime), ozone_sd = sd(ozone_racetime), ozone_max = max(ozone_racetime),
               temper_mean = mean(temper_racetime), temper_sd = sd(temper_racetime), temper_max = max(temper_racetime),
               share_over_30C = mean(temper_racetime > 30), share_ozone_over_54 = mean(ozone_racetime > 54),
               AQI_daily_mean = mean(AQI_daily_on_race_day, na.rm = TRUE))
flx_years_BJ <- unique(LIST_BJ$F$year)
df_cond <- bind_rows(func_cond(LIST_BJ, "Bell-Jeff"), func_cond(map(LIST_MT, ~ filter(.x, year %in% flx_years_BJ)), "Mt SAC"),
                     func_cond(map(LIST_WP, ~ filter(.x, year %in% flx_years_BJ)), "Woodward Park"))
df_cond_year <- map2(list(LIST_BJ, LIST_MT, LIST_WP), c("Bell-Jeff", "Mt SAC", "Woodward Park"), function(L, s)
     bind_rows(L) %>% mutate(start_time = as.numeric(start_time)) %>% distinct(year, race_name, .keep_all = TRUE) %>%
          group_by(site = s, year) %>% summarise(ozone = mean(ozone_racetime, na.rm = TRUE), temper = mean(temper_racetime, na.rm = TRUE),
                    AQI = mean(AQI_daily_on_race_day, na.rm = TRUE), .groups = "drop")) %>% bind_rows()

# ===== B. Bell-Jeff models =====
func_models <- function(df, flx_grade) {
     flx_g <- if (flx_grade) "+ grade" else ""
     fml <- function(x, fe = "") as.formula(paste("finish_time_seconds ~", x, "ozone_racetime + temper_racetime + program_score + race_level", flx_g, fe))
     list(linear_year = feols(fml("year_count +"), df, cluster = ~ race_name + runner_id),
          year_and_length = feols(fml("year_count + course_length +"), df, cluster = ~ race_name + runner_id),
          year_effects = feols(fml("", "| year"), df, cluster = ~ race_name + runner_id))
}
flx_main <- c("year_count", "ozone_racetime", "temper_racetime", "program_score", "grade10", "grade11", "grade12")
func_tidy <- function(m) {
     ct <- coeftable(m); cy <- coeftable(m, cluster = ~ year)
     tibble(term = rownames(ct), estimate = ct[, 1], std_error = ct[, 2], p_value = ct[, 4], p_value_year_cluster = cy[, 4],
            n = nobs(m), adj_r2 = as.numeric(r2(m, "ar2")))
}
LIST_REG_BJ <- list(); df_tab_BJ <- tibble()
for (g in c("F", "M")) for (s in c("grades_2011_2026", "all_1999_2026", "near_monitor_2011_2026", "elite_2011_2026")) {
     df <- LIST_BJ[[g]]
     if (s != "all_1999_2026") df <- df %>% filter(year >= 2011, !is.na(grade)) else df <- df %>% filter(race_level != "Not stated") 
     if (s == "near_monitor_2011_2026") df <- df %>% mutate(ozone_racetime = ozone_racetime_near, temper_racetime = temper_racetime_near) %>%
               filter(!is.na(ozone_racetime), !is.na(temper_racetime))
     if (s == "elite_2011_2026") df <- df %>% group_by(year) %>% filter(finish_time_seconds <= quantile(finish_time_seconds, 0.2)) %>% ungroup()
     df <- df %>% mutate(race_level = fct_drop(race_level), course_length = fct_drop(course_length))
     m <- func_models(df, s != "all_1999_2026")
     LIST_REG_BJ[[paste(g, s, sep = "_")]] <- m
     df_tab_BJ <- bind_rows(df_tab_BJ, imap(m, ~ func_tidy(.x) %>% mutate(gender = g, sample = s, model = .y, races = n_distinct(df$race_name), years = n_distinct(df$year))) %>% bind_rows())
}
df_tab_BJ <- df_tab_BJ %>% relocate(gender, sample, model, years, races)

# ozone, temperature and start time move together on one day, so Bell-Jeff alone cannot
# tell their effects apart: correlations between races within a year
df_collinear <- bind_rows(LIST_BJ) %>% mutate(start_hour = as.numeric(start_time) / 3600) %>%
     distinct(year, race_name, .keep_all = TRUE) %>% group_by(year) %>% filter(n() > 2) %>%
     mutate(across(c(ozone_racetime, temper_racetime, start_hour), ~ .x - mean(.x))) %>% ungroup() %>%
     summarise(races = n(), r_ozone_temper = cor(ozone_racetime, temper_racetime),
               r_ozone_start = cor(ozone_racetime, start_hour), r_temper_start = cor(temper_racetime, start_hour))

# ===== C. same runner at Bell-Jeff and Mt SAC =====
func_key <- function(x) x %>% iconv("UTF-8", "ASCII//TRANSLIT", sub = "") %>% str_to_upper() %>% str_remove("_\\d+$") %>%
     str_replace_all("[-.]", " ") %>% str_remove_all("[^A-Z ]") %>% str_squish() %>% str_remove(" (JR|SR|II|III|IV)$") %>%
     str_replace("^(\\S+) .* (\\S+)$", "\\1 \\2")
flx_time_cut <- 1800
func_match <- function(g) {
     a <- LIST_BJ[[g]] %>% filter(is_linked) %>% mutate(key = func_key(runner_name)) %>%
          group_by(year, school, key) %>% filter(n() == 1) %>% ungroup() %>%
          transmute(year, school, key, race_name_BJ = race_name, race_level, course_length, grade_BJ = as.character(grade),
                    finish_time_seconds_BJ = finish_time_seconds, ozone_racetime_BJ = ozone_racetime, temper_racetime_BJ = temper_racetime)
     b <- LIST_MT[[g]] %>% filter(!is.na(ozone_racetime), ozone_racetime > 0, !is.na(temper_racetime), !is.na(grade), finish_time_seconds <= flx_time_cut) %>%
          mutate(key = func_key(runner_name)) %>% group_by(year, school, key) %>% filter(n() == 1) %>% ungroup() %>%
          transmute(year, school, key, race_name_MTSAC = race_name, grade, finish_time_seconds_MTSAC = finish_time_seconds,
                    ozone_racetime_MTSAC = ozone_racetime, temper_racetime_MTSAC = temper_racetime, program_score,
                    course_long_MTSAC = as.integer(year >= 2024), course_rain_MTSAC = as.integer(course_variant %in% "rain"))
     inner_join(a, b, by = c("year", "school", "key")) %>% filter(is.na(grade_BJ) | grade_BJ == grade) %>%
          mutate(gender = g, runner_id = paste(school, key, sep = "_"), grade = factor(grade, levels = 9:12), year_count = year - 2001,
                 d_finish_time_seconds = finish_time_seconds_MTSAC - finish_time_seconds_BJ,
                 d_ozone_racetime = ozone_racetime_MTSAC - ozone_racetime_BJ,
                 d_temper_racetime = temper_racetime_MTSAC - temper_racetime_BJ)
}
LIST_MATCH <- map(c(F = "F", M = "M"), func_match)
fml_DnD_BJ <- d_finish_time_seconds ~ finish_time_seconds_MTSAC + year_count + grade + d_ozone_racetime + d_temper_racetime + course_long_MTSAC + course_rain_MTSAC
LIST_REG_BJ_MTSAC <- list(); df_tab_BJ_MTSAC <- tibble()
for (g in c("F", "M")) {
     df <- LIST_MATCH[[g]]
     m <- list(DnD = lm_robust(fml_DnD_BJ, df, clusters = year, se_type = "CR2"),
               DnD_length = lm_robust(update(fml_DnD_BJ, . ~ . - course_long_MTSAC + course_length), df, clusters = year, se_type = "CR2"),
               DnD_FE = feols(fml_DnD_BJ, df, fixef = "runner_id", fixef.rm = "singletons", cluster = ~ year, notes = FALSE),
               DnD_year_effects = feols(update(fml_DnD_BJ, . ~ . - year_count - course_long_MTSAC), df, fixef = "year", cluster = ~ race_name_MTSAC + race_name_BJ))
     LIST_REG_BJ_MTSAC[[g]] <- m
     df_tab_BJ_MTSAC <- bind_rows(df_tab_BJ_MTSAC, imap(m, function(x, nm) {
          ct <- if (inherits(x, "fixest")) coeftable(x)[, c(1, 2, 4)] else cbind(x$coefficients, x$std.error, x$p.value)
          tibble(gender = g, model = nm, term = rownames(ct), estimate = ct[, 1], std_error = ct[, 2], p_value = ct[, 3], n = nobs(x),
                 adj_r2 = if (inherits(x, "fixest")) as.numeric(r2(x, "ar2")) else x$adj.r.squared)
     }) %>% bind_rows())
}

# ===== numbers for the text =====
func_BJ_val <- function(flx_gender, flx_term, flx_model = "DnD", flx_what = "estimate", df = df_tab_BJ_MTSAC) {
     df %>% filter(gender == flx_gender, term == flx_term, model == flx_model) %>% pull(all_of(flx_what)) %>% first()
}
df_tab_BJ_grades <- df_tab_BJ %>% filter(sample == "grades_2011_2026")
func_site <- function(flx_site, flx_what) df_cond %>% filter(site == flx_site) %>% pull(all_of(flx_what))

# ===== Table 9 =====
summary_table_9 <- df_cond %>%
     transmute(site, years = as.character(years), races = format(races, big.mark = ",", trim = TRUE),
               start = sprintf("%d:%02d", start_hour_median %/% 1, round(60 * (start_hour_median %% 1))),
               ozone_mean = sprintf("%.1f", ozone_mean), ozone_max = sprintf("%.1f", ozone_max),
               share_ozone = sprintf("%.1f %%", 100 * share_ozone_over_54),
               temper_mean = sprintf("%.1f", temper_mean), temper_max = sprintf("%.1f", temper_max),
               share_temper = sprintf("%.1f %%", 100 * share_over_30C), AQI = sprintf("%.1f", AQI_daily_mean)) %>%
     pivot_longer(-site, names_to = "measure") %>% pivot_wider(names_from = site, values_from = value) %>%
     mutate(measure = c("Years", "Races", "Median start time", "Race-time ozone, mean, PPB", "Race-time ozone, maximum, PPB",
                        "Races above 54 PPB", "Race-time temperature, mean, degrees C", "Race-time temperature, maximum, degrees C",
                        "Races above 30 degrees C", "Daily AQI, mean")) %>%
     rename(" " = measure) %>% flextable() %>%
     set_caption("Table 9: Race-time ozone and temperature were similar at Bell-Jeff and Mt SAC, and lower at Woodward Park, 2002 - 2026") %>%
     align(j = 2:4, align = "right", part = "all") %>%
     add_footer_lines(c("Each race is counted once. All three columns use the years with Bell-Jeff results and start times.",
                        "Bell-Jeff start times are the scheduled times."))

# ===== Table 10 =====
flx_labels_BJ <- c("year_count" = "Year", "ozone_racetime" = "Race-time ozone", "temper_racetime" = "Race-time temperature",
                   "program_score" = "Program", "grade10" = "Grade 10", "grade11" = "Grade 11", "grade12" = "Grade 12")
summary_table_10 <- modelsummary(
     list(`Females` = LIST_REG_BJ$F_grades_2011_2026$linear_year, `Females, year effects` = LIST_REG_BJ$F_grades_2011_2026$year_effects,
          `Males` = LIST_REG_BJ$M_grades_2011_2026$linear_year, `Males, year effects` = LIST_REG_BJ$M_grades_2011_2026$year_effects),
     output = "flextable", estimate = "{estimate}{stars}", coef_map = flx_labels_BJ, gof_omit = ".IC|Lik|RMSE|Within|FE|Std",
     title = "Table 10: Ozone and temperature effects cannot be separated at Bell-Jeff alone, 2011 - 2026",
     notes = list("Standard errors clustered by race identifier + runner identifier.",
                  "Race level (varsity, seeded, junior varsity, frosh-soph) is included in all columns and not shown.",
                  "Columns 2 and 4 have a separate intercept for each year.",
                  "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))

# ===== Table 11 =====
summary_table_11 <- modelsummary(
     list(`Females, DnD` = LIST_REG_BJ_MTSAC$F$DnD, `Females, DnD and runner FE` = LIST_REG_BJ_MTSAC$F$DnD_FE,
          `Males, DnD` = LIST_REG_BJ_MTSAC$M$DnD, `Males, DnD and runner FE` = LIST_REG_BJ_MTSAC$M$DnD_FE),
     output = "flextable", estimate = "{estimate}{stars}", gof_omit = ".IC|Lik|RMSE|Within|FE|Std",
     coef_map = c("(Intercept)" = "(Intercept)", "finish_time_seconds_MTSAC" = "Finish time at Mt SAC", "year_count" = "Year",
                  "d_ozone_racetime" = "Delta ozone", "d_temper_racetime" = "Delta temperature",
                  "course_long_MTSAC" = "Longer Mt SAC course, 2024 on", "course_rain_MTSAC" = "Mt SAC rain course, 2026",
                  "grade10" = "Grade 10", "grade11" = "Grade 11", "grade12" = "Grade 12"),
     title = "Table 11: Temperature had significant effects and ozone did not, same runners at Mt SAC and Bell-Jeff, 2002 - 2026",
     notes = list("Differences are Mt SAC minus Bell-Jeff for the same runner in the same year.",
                  "Standard errors clustered by year; columns 2 and 4 include runner fixed effects and only runners with two or more years.",
                  "In columns 2 and 4 year and grade cannot be separated; their coefficients should not be interpreted.",
                  "+ p < 0.1, * p < 0.05, ** p < 0.01, *** p < 0.001"))

for (flx_tbl in paste0("summary_table_", 9:11)) assign(flx_tbl, func_format_flextable(get(flx_tbl)))
rm(LIST_MT, LIST_WP); invisible(gc())

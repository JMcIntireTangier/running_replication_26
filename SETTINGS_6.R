# ===== SETTINGS_6.R =====
# One place for the data files, the last year and the choice of models in the text.
# The article now runs to 2026 at Mt SAC and at Woodward Park.
# Sourced by MARKDOWN_RUNNING_CA_7.Rmd and SUPPLEMENTARY_6.Rmd after LIBRARIES_ARTICLE.R

# Object names keep "2023" (df_F_WP_2000_2023 ...); the last year of data is flx_last_year.
flx_last_year <- 2026

flx_file_F_WP    <- "RUN_F_WP_V11.RDS"
flx_file_M_WP    <- "RUN_M_WP_V8.RDS"
flx_file_F_MTSAC <- "RUN_F_MTSAC_V12.RDS"
flx_file_M_MTSAC <- "RUN_M_MTSAC_V10.RDS"

# The text of the paper uses names without a suffix (reg_F_MTSAC, df_cmp_FM_MTSAC ...).
# "noix" = models without interactions, as in the published repository.
# "ix"   = models with interactions; year and AQI are then the effects for grade 9
#          in the first division, not averages, so the sentences would need editing.
flx_text_models <- "noix"

# TRUE = fit the four Mt SAC - Woodward Park models (Table 8) again.
# FALSE = read the list saved by an earlier run with the same flx_last_year.
flx_run_DnD <- TRUE
flx_file_DnD <- paste0("LIST_REG_DND_6_", flx_last_year, ".RDS")

# TRUE = fit the two runner fixed-effect models with fixest: same coefficients, little
#        memory, standard errors clustered by year with the usual correction. Runners who
#        appear in only one year are dropped: they carry no information in these models,
#        so N in columns 2 and 4 of Table 8 is smaller than with lm_robust.
# FALSE = lm_robust with CR2 standard errors, as before. Slow, needs a lot of memory.
flx_FE_fixest <- TRUE

# The Mt SAC course went from 4,715 m to 4,828 m in 2024. course_long is 1 for Mt SAC
# from 2024 and 0 otherwise. The models use it only when flx_last_year is after 2023,
# so results through 2023 do not change. In feols, ..course stands for the term.
flx_course_term <- flx_last_year > 2023

# On Saturday, October 24, 2026 the Mt SAC races (all of Divisions 1 & 2) were run on a
# rain course. course_rain is 1 for those races. course_long is also 1 for them, so the
# course_rain coefficient is the rain course against the regular longer course.
# FALSE = the course-length term only, as in SETTINGS_4.R.
flx_rain_term <- flx_last_year > 2025
setFixest_fml(..course = if (flx_rain_term) ~ course_long + course_rain else
  if (flx_course_term) ~ course_long else ~ 1)

# read a race file and stop at flx_last_year
func_read_run <- function(file) {
  flx_MTSAC <- grepl("MTSAC", file)
  df <- readRDS(file) %>%
    filter(year <= flx_last_year) %>%
    mutate(course_long = as.integer(flx_MTSAC & year >= 2024),
           course_rain = 0L)
  if (flx_MTSAC) df$course_rain <- as.integer(df$course_variant %in% "rain")
  df
}

# put the last year into titles and labels written with 2023
func_yr <- function(x) gsub("2023", as.character(flx_last_year), x, fixed = TRUE)

# compare female and male coefficients (same arithmetic as 1C and 2C)
func_cmp_FM <- function(reg_F, reg_M, flx_digits) {
  stopifnot(identical(names(coef(reg_F)), names(coef(reg_M))))
  cf_F <- coef(reg_F); cf_M <- coef(reg_M)
  se_F <- sqrt(diag(vcov(reg_F))); se_M <- sqrt(diag(vcov(reg_M)))
  z <- (cf_M - cf_F) / sqrt(se_M^2 + se_F^2)
  data.frame(
    Coefficient = names(cf_M),
    Male = round(cf_M, flx_digits[1]), Male_SE = round(se_M, flx_digits[2]),
    Female = round(cf_F, flx_digits[1]), Female_SE = round(se_F, flx_digits[2]),
    Z_stat = round(z, flx_digits[2]),
    P_value = round(2 * (1 - pnorm(abs(z))), 3),
    diff_FM = round(cf_F - cf_M, flx_digits[3]),
    se_diff = round(sqrt(se_M^2 + se_F^2), 3))
}

# REPLICATION README

**Last updated:** December 25, 2026

**Author:** John McIntire

**Paper:** How do time, gender, air quality, temperature and coaching affect distance running performance in California adolescents?

**Repository:** https://github.com/JMcIntireTangier/NEW-REPOSITORY-NAME

---

## AI assistance

This replication package was developed with the assistance of DeepSeek (https://chat.deepseek.com). The full conversation log is available in `doc/conversation_with_DeepSeek_April2026.txt` (or as PDF in the same folder).

The AI helped with:
- Coding advice (R, fixest, modelsummary, flextable)
- Statistical methodology (two-way clustering, panel data diagnostics)
- Replication package structure
- GitHub version control

**All final code, statistical decisions, and interpretations are the sole responsibility of the author.**

---

## Files to exclude (not delete)

`MAKE_REPLIC_PACKAGE_5.R` copies only the files it lists into a new folder, `replication_package_2026`. Create the new GitHub repository from that folder. The files below stay in the project folder and are not copied. They are superseded, or they are working files the article does not read.

**Race files**
- RUN_F_WP_V2.RDS to RUN_F_WP_V10.RDS
- RUN_M_WP_V2.RDS to RUN_M_WP_V7.RDS
- RUN_F_MTSAC_V2.RDS to RUN_F_MTSAC_V11.RDS
- RUN_M_MTSAC_V2.RDS to RUN_M_MTSAC_V9.RDS

**Saved model results**
- LIST_REG_DND.RDS, LIST_REG_DND_4_2023.RDS, LIST_REG_DND_5_2026.RDS
- SUMMARY_TABLE_DND_*.RDS and POOLED_MTSAC.RDS (written again at each knit)

**R scripts**
- SETTINGS_2.R, SETTINGS_3.R, SETTINGS_4.R, SETTINGS_5.R
- 0D_MATCH_WP_MTSAC.R
- 1A_RUN_FEMALE_WP.R, 1B_RUN_MALE_WP.R, 1C_TEXT_INSERT_WP.R
- 2A_RUN_FEMALE_MTSAC.R and _2, 2B_RUN_MALE_MTSAC.R and _2, 2C_TEXT_INSERT_MTSAC.R
- 3A_COMPARE_WP_MTSAC.R, _2 and _3; 3A_POOL.R
- 4A_RENDER_TABLES.R and _2 to _5
- 4B_RENDER_FIGURES.R, _2 and _3
- TEST_ESTIMATION.R, _2 and _3
- N_DESCRIBE_REGR.R, RUN_MODELS_TO_2026.R
- MAKE_REPLIC_PACKAGE.R and _2 to _4

**Article and supplement**
- MARKDOWN_RUNNING_CA.Rmd and _2 to _7; SUPPLEMENTARY.Rmd and _2 to _5
- The Word files knitted from them, RUNNING_CA.docx and RUNNING_CA_2.docx to RUNNING_CA_7.docx
- README.txt, README_2.txt, README_3.txt, README_4.txt, and all README_*.md and SENTENCES_*.md files

**Files that built the race data**
- Scripts numbered 00 to 18D (for example 01_, 05_, 14A_, 18D_), the Python (.py) files, JOIN_*.RDS, META_*.RDS, and all .csv files
- LIST_REG_BJ_*.RDS and RUN_*_BJ_MTSAC_MATCH_1.RDS (written by 18D_BELLJEFF_MODELS.R)
- The Bell-Jeff files among these are described under "Bell-Jeff files" below

Do not exclude 0A_FUNCTIONS_WP.R, 0B_FUNCTIONS_MTSAC.R, 0C_SETUP_AIR_QUALITY.R, LIBRARIES_ARTICLE.R or PALETTES_ARTICLE.R. They have no numeric suffix but are current.

---

## Files in this package

- Text: MARKDOWN_RUNNING_CA_8.Rmd, SUPPLEMENTARY_6.Rmd, RUNNING_CA_8.docx, SUPPLEMENTARY_6.docx, README_5.txt
- Race data: RUN_F_WP_V11.RDS, RUN_M_WP_V8.RDS, RUN_F_MTSAC_V12.RDS, RUN_M_MTSAC_V10.RDS, RUN_F_BJ_V1.RDS, RUN_M_BJ_V1.RDS
- Monitoring data to 2023: SEND_MTSAC_AQI_PM25_DAILY.RDS, SEND_MTSAC_OZONE_HOURLY_LT.RDS, SEND_MTSAC_TEMPER_HOURLY_LT.RDS, SEND_WP_AQI_PM25_DAILY.RDS, SEND_WP_OZONE_HOURLY_LT.RDS, SEND_WP_TEMPER_HOURLY_LT.RDS
- Saved results: LIST_REG_DND_6_2026.RDS (Table 8)
- Code: LIBRARIES_ARTICLE.R, SETTINGS_6.R, PALETTES_ARTICLE.R, 0A_FUNCTIONS_WP.R, 0B_FUNCTIONS_MTSAC.R, 0C_SETUP_AIR_QUALITY.R, 0D_MATCH_WP_MTSAC_2.R, 1A_RUN_FEMALE_WP_2.R, 1B_RUN_MALE_WP_2.R, 1C_TEXT_INSERT_WP_2.R, 2A_RUN_FEMALE_MTSAC_3.R, 2B_RUN_MALE_MTSAC_3.R, 2C_TEXT_INSERT_MTSAC_2.R, 3A_COMPARE_WP_MTSAC_4.R, 4A_RENDER_TABLES_6.R, 4B_RENDER_FIGURES_4.R, 5A_RUN_BELLJEFF.R, TEST_ESTIMATION_4.R, MAKE_REPLIC_PACKAGE_5.R
- Word template and references: running_template_A.docx, nature-communications.csl, running_references.bib
- session_info.txt

---

## Bell-Jeff files

**Years**

| Use | Years | Number of years |
|---|---|---|
| Results compiled | 1985-2012, 2014-2019, 2021-2026 | 40 |
| Race files (RUN_F_BJ_V1.RDS, RUN_M_BJ_V1.RDS) | 1999-2012, 2014-2019, 2021-2026 | 26 |
| Usable in the models | 1999, 2001-2004, 2006-2012, 2015-2019, 2021-2026 | 23 |
| Table 9 (three sites) and Table 11 (same runners at Mt SAC) | 2002-2004, 2006-2012, 2015-2019, 2021-2026 | 21 |
| Table 10 (Bell-Jeff alone, with grade), men | 2011-2012, 2015-2019, 2021-2026 | 13 |
| Table 10, women | 2011, 2015-2019, 2021-2026 | 12 |

- 2013: no results found. 2020: no meet results (COVID).
- 2000 and 2014: results but no start times, so no race-time ozone or temperature.
- 2005: the scanned results could not be read reliably.
- 2001 and 2017: start times for only some races (59 % and 93 %).
- 2012: grades for some men and no women.
- 1985-1998: compiled, but not in the race files or models.

**In this package**

- RUN_F_BJ_V1.RDS: women, 16,336 rows
- RUN_M_BJ_V1.RDS: men, 24,455 rows
- 5A_RUN_BELLJEFF.R: Bell-Jeff models and Tables 9, 10 and 11

**In the project folder, not in this package**

- parse_belljeff_2019.py, parse_belljeff_2024.py: read the published results
- df_belljeff_2019_added.csv, df_belljeff_2024_all.csv: runners read by those scripts
- 18A_BUILD_BELLJEFF_RUNNERS_6.R: makes the runner and start-time files
- df_belljeff_1985_2026_6.csv: all compiled results, 60,229 rows
- df_belljeff_start_times_1989_2026.csv: scheduled start times
- 18B_BELLJEFF_AIR_1999_2026.R: makes the four air files
- BELLJEFF_AIR_HOURLY_1999_2026.csv, BELLJEFF_OZONE_DAILY_CA_1999_2026.csv, BELLJEFF_PM25_DAILY_1999_2026.csv, BELLJEFF_MONITORS_BY_YEAR.csv
- 18C_BUILD_BELLJEFF_RACE_FILES.R: makes the two race files
- BELLJEFF_SCHOOL_LINK.csv: Bell-Jeff school names linked to Mt SAC and Woodward Park names
- 18D_BELLJEFF_MODELS.R: the same models as 5A_RUN_BELLJEFF.R, saved as .csv files
- BELLJEFF_MODELS.csv, BELLJEFF_MTSAC_MATCHED_MODELS.csv, BELLJEFF_COLLINEARITY.csv, THREE_SITE_CONDITIONS.csv, THREE_SITE_CONDITIONS_BY_YEAR.csv
- README_BELLJEFF_V6.md: sources, rules and Warnings for these files

---

## Requirements

- **R version 4.6.0 or higher** (the code checks this automatically)
- Required packages are listed and installed automatically by `LIBRARIES_ARTICLE.R`
- Tested on Windows 11, should work on Mac and Linux

## How to replicate

1. Keep all files together in one folder; the code reads them from there
2. Open `MARKDOWN_RUNNING_CA_8.Rmd` in RStudio
3. Install required packages (see `LIBRARIES_ARTICLE.R`)
4. Knit `MARKDOWN_RUNNING_CA_8.Rmd` to Word (or HTML)
5. Open `SUPPLEMENTARY_6.Rmd` in RStudio
6. Knit `SUPPLEMENTARY_6.Rmd` to Word (or HTML)

---

## Clone this repository

To replicate this paper, run in your terminal:

```bash
git clone https://github.com/JMcIntireTangier/NEW-REPOSITORY-NAME.git
cd NEW-REPOSITORY-NAME
```

## Important note for RStudio users

The R Markdown files (`MARKDOWN_RUNNING_CA_8.Rmd` and `SUPPLEMENTARY_6.Rmd`) does **not** 
include `rstudioapi::documentSaveAll()` in its setup chunk. 
This function was removed to ensure compatibility with users 
who do not use RStudio.

**If you are using RStudio to replicate this paper:**

Add the following line to the setup chunk of `MARKDOWN_RUNNING_CA_8.Rmd` 
(after `knitr::opts_chunk$set(...)`):

```r
rstudioapi::documentSaveAll()
```

Email: jmcintire@1818alumniwbg.org

Data source
Publicly available race results from:

Mt SAC invitational

California state cross-country championships

Bell-Jeff Invitational

Runner names are included as they appear in public race results and are necessary for replicating the two-way clustering (race_name + runner_id) used in all regressions. Results for 2024-2026 are included and public.

Data organization and naming conventions
Three sites
Mt San Antonio College (MTSAC) – near Walnut, CA

Woodward Park (WP) – near Fresno, CA

Bell-Jeff Invitational (BJ) – Griffith Park, Los Angeles, CA

Two periods for Woodward Park
1987-2026

2000-2026 (distinguished by availability of hourly ozone and temperature data)

One period for MTSAC
2002-2026

Bell-Jeff
1999-2026 (2000, 2005, 2013, 2014 and 2020 are not in the models); school grades from 2011. See "Bell-Jeff files" above.

The six race files hold rows for 2024-2026, and the paper uses them.

Note: There are no data for the year 2020 because of the COVID pandemic.

Object names keep 2023 (for example df_F_WP_2000_2023) so that earlier code still runs, but they hold data to 2026. `flx_last_year <- 2026` in SETTINGS_6.R sets the last year at Mt SAC and Woodward Park. The Bell-Jeff tables (9-11) always run to 2026.

Object naming conventions
Prefix	Meaning	Example
df_	data frame	df_F_WP_1987_2023
df_F	female data frame	df_F_MTSAC
df_M	male data frame	df_M_WP_2000_2023
dfqnt_	top (fastest) quintile	dfqnt_F_WP_2000_2023_D1D2_Q5
Six basic data frames
df_F_WP_1987_2023

df_M_WP_1987_2023

df_F_WP_2000_2023

df_M_WP_2000_2023

df_F_MTSAC

df_M_MTSAC

School divisions
Divisions are factors with levels: D1, D2, D3, D4, D5

Division 1 – largest schools

Division 5 – smallest schools

Combined divisions:

D1D2 = filter(division == "D1" | division == "D2")

D4D5 = filter(division == "D4" | division == "D5")

At MTSAC, divisions were merged as:

D1D2

D3

D4D5

Top quintile subsets (largest schools)
dfqnt_F_WP_2000_2023_D1D2_Q5

dfqnt_M_WP_2000_2023_D1D2_Q5

dfqnt_F_MTSAC_D1D2_Q5

dfqnt_M_MTSAC_D1D2_Q5

**Clustering**
All regressions use two-way clustering (race_name + runner_id), 
except the Mt SAC and Woodward Park difference models (Table 8) and the Mt SAC and Bell-Jeff
difference models (Table 11), in which the clustering variable is year.

**Warnings**

- Air readings for 2026 are preliminary and may be revised by the monitoring agencies.
- The six SEND_ files end in 2023. Figures 1 and 2 and the hourly ozone percentages in the text therefore end in 2023.
- The Mt SAC course was lengthened in 2024, and one day of the 2026 meet was run on a rain course. The models include a term for each. The rain-course term rests on one day.
- Monitors used for Bell-Jeff changed over time: Lynwood closed in 2008, Burbank closed in June 2014, and North Hollywood opened in 2020.
- Near Mt SAC, the Azusa monitor closed in September 2022 and Pomona has no 2026 readings.
- Bell-Jeff is run on one day a year, and ozone and temperature rise together through it. Table 10 cannot separate their effects; Table 11 is the better test.
- Runners are matched by name, school and year. Two runners with the same name at one school cannot be told apart.

**Contact**

For questions: jmcintire@1818alumniwbg.org



# ===== MAKE_REPLIC_PACKAGE_6.R =====
# Builds replication_package_2026/ for the article ending in 2026, with three race sites.
# A new folder is used so files from earlier packages are left where they are and stay out.
# Run from the project root AFTER knitting MARKDOWN_RUNNING_CA_8.Rmd and SUPPLEMENTARY_6.Rmd:
# the knit makes the two Word files and LIST_REG_DND_6_2026.RDS.

# 1. Load needed packages
if (!requireNamespace("rmarkdown", quietly = TRUE)) {
  install.packages("rmarkdown")
}
if (!requireNamespace("fs", quietly = TRUE)) {
  install.packages("fs")
}

library(fs)

# Define paths
proj_root   <- getwd()  # run this script from the project root
rep_dir     <- path(proj_root, "replication_package_2026")

# Create replication package directory structure
dir_create(rep_dir)

# Copy code and data files that the Rmd sources
code_data_files <- c(
  "MAKE_REPLIC_PACKAGE_6.R",
  "MARKDOWN_RUNNING_CA_8.Rmd",
  "SUPPLEMENTARY_6.Rmd",
  
  "RUN_F_WP_V11.RDS",
  "RUN_M_WP_V8.RDS",
  "RUN_F_MTSAC_V12.RDS",
  "RUN_M_MTSAC_V10.RDS",
  "RUN_F_BJ_V1.RDS",              # Bell-Jeff, third site
  "RUN_M_BJ_V1.RDS",
  "LIST_REG_DND_6_2026.RDS",      # written by 3A_COMPARE_WP_MTSAC_4.R
  
  "SEND_MTSAC_AQI_PM25_DAILY.RDS",
  "SEND_MTSAC_OZONE_HOURLY_LT.RDS",
  "SEND_MTSAC_TEMPER_HOURLY_LT.RDS",
  
  "SEND_WP_AQI_PM25_DAILY.RDS",
  "SEND_WP_OZONE_HOURLY_LT.RDS",
  "SEND_WP_TEMPER_HOURLY_LT.RDS",
  
  "LIBRARIES_ARTICLE.R",
  "SETTINGS_6.R",                 # new: race file names, last year, model choices
  "PALETTES_ARTICLE.R",
  
  "0A_FUNCTIONS_WP.R",
  "0B_FUNCTIONS_MTSAC.R",
  "0C_SETUP_AIR_QUALITY.R",
  "0D_MATCH_WP_MTSAC_2.R",
  
  "1A_RUN_FEMALE_WP_2.R",
  "1B_RUN_MALE_WP_2.R",
  "1C_TEXT_INSERT_WP_2.R",
  "2A_RUN_FEMALE_MTSAC_3.R",
  "2B_RUN_MALE_MTSAC_3.R",
  "2C_TEXT_INSERT_MTSAC_2.R",
  
  "3A_COMPARE_WP_MTSAC_4.R",
  
  "4A_RENDER_TABLES_6.R",
  "4B_RENDER_FIGURES_4.R",
  "5A_RUN_BELLJEFF.R",            # Bell-Jeff models, Tables 9-11
  
  "TEST_ESTIMATION_4.R",
  "README_6.txt",
  
  "running_template_A.docx",      # Word template
  "nature-communications.csl",    # Citation style
  "running_references.bib")       # Bibliography

# Knitted Word files: name in the project root = name in the package
word_files <- c(
  "MARKDOWN_RUNNING_CA_8.docx" = "RUNNING_CA_8.docx",
  "SUPPLEMENTARY_6.docx"       = "SUPPLEMENTARY_6.docx")

# Stop before copying if anything is missing
all_files <- c(code_data_files, names(word_files))
missing_files <- all_files[!file_exists(path(proj_root, all_files))]
if (length(missing_files) > 0) {
  stop("Not found in ", proj_root, ":\n  ", paste(missing_files, collapse = "\n  "))
}

# Copy all files to root of replication package
file_copy(path(proj_root, code_data_files), 
          rep_dir, overwrite = TRUE)
file_copy(path(proj_root, names(word_files)),
          path(rep_dir, unname(word_files)), overwrite = TRUE)

# Save session info with timestamp
sink(path(rep_dir, "session_info.txt"))
cat("Replication package built on:", 
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n\n")
print(sessionInfo())
sink()

# List files left from earlier builds. Nothing is deleted.
old_files <- setdiff(path_file(dir_ls(rep_dir, all = TRUE)),
                     c(code_data_files, word_files, "session_info.txt", "README.md", ".git", ".gitignore"))
if (length(old_files) > 0) {
  message("In replication_package_2026 but not part of this version:\n  ",
          paste(old_files, collapse = "\n  "))
}

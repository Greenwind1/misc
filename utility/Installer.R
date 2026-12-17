# install pak ----
install.packages("pak")

# install packages ----
pkgs <- c(
  # Data Loading and Handling
  "duckdb", "DBI", "readxl", "writexl", 
  "dbplyr", "arrow", "data.table", "stringr", 
  # EDA
  "tidyverse", "janitor", "lubridate", "here", 
  "skimr", "naniar", "patchwork", "scales", 
  # APC Analysis
  "APCtools", "Epi", "mgcv", "splines2",
  # GLM, MLE, Hurdle
  "pscl", "glmmTMB", "lme4", "fixest",
  # Survival
  "survival", "survminer",
  # Fitted results checker
  "broom", "broom.mixed", "marginaleffects", "DHARMa", "performance",
  # parallel
  "boot", "future", "furrr",
  # Reporting
  "gtsummary", "gt", "flextable", "modelsummary", "tableone", "rmarkdown",
  # Pipeline Management
  "renv", "targets", 
  # Fonts
  "extrafont", "ggtext", "showtext"
)

pak::pkg_install(pkgs)

# =============================================================================
# 00_setup.R
# Packages, file paths and shared settings used by all other scripts.
# Run this first (the other scripts source it automatically).
# =============================================================================

# ---- Packages ---------------------------------------------------------------
# Install any missing packages once with:
# install.packages(c("here", "dplyr", "tidyr", "readr", "readxl",
#                    "ggplot2", "scales", "estimatr", "broom", "knitr"))
suppressPackageStartupMessages({
  library(here)      # project-relative file paths
  library(dplyr)     # data manipulation
  library(tidyr)     # reshaping
  library(readr)     # reading csv files
  library(readxl)    # reading xlsx files
})

# ---- Paths ------------------------------------------------------------------
# Raw data are NOT part of the repository (RWI-GEO-RED licence, file size).
# Copy them into data/raw/ as described in README.md.
path_raw       <- here("data", "raw")
path_schools   <- here("data", "raw", "school_data")
path_processed <- here("data", "processed")
path_tables    <- here("output", "tables")
path_figures   <- here("output", "figures")

for (p in c(path_processed, path_tables, path_figures)) {
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
}

# ---- Analysis settings --------------------------------------------------------
settings <- list(
  state          = "North Rhine-Westphalia",
  # Family-sized apartments: at least 3 rooms (e.g. living room + 2 bedrooms,
  # i.e. room for at least one child) AND at least 60 sqm. The area rule drops
  # small "3-room" flats with tiny rooms that are not realistic family homes.
  min_rooms      = 3,
  min_area       = 60,
  max_dist_km    = 2,     # max distance grid cell centre -> nearest elementary school
  # Donut design: "near" vs. "far" from the nearest elementary school,
  # leaving out a ring in between where the near/far status is uncertain
  # (locations are only known at the 1 km grid level).
  donut_near_km  = 0.5,
  donut_far_km   = c(1, 3),
  school_type    = 2,     # 2 = Grundschule (elementary school), see keys.xlsx
  trim_quantiles = c(0.01, 0.99)  # trim extreme price per sqm values
)

# Codes the RWI uses for missing values (housing_data_documentation-v7, Table 3).
# In the campus files they appear as text labels instead of numbers.
missing_labels <- c("Implausible value", "Old variable (no longer part of the platform)",
                    "Not specified", "Variable for other types only",
                    "Other missing", "Future variable", "Anonymized")

# ============================================================================
# LEO Dashboard – Demographic Data Preparation
# ============================================================================
# This script fetches and merges four demographic data layers:
#   1. County population (Census Bureau PEP)
#   2. Rural-Urban Continuum Codes / RUCC (USDA ERS)
#   3. Median household income + poverty rate (Census SAIPE)
#   4. Educational attainment – % bachelor's+ (ACS 5-year)
#
# It uses the {tidycensus} package, which calls the Census API directly.
# You need a free API key:  https://api.census.gov/data/key_signup.html
#
# Run this script ONCE to produce:
#   dashboard_data/jurisdiction_data_enhanced.csv
#
# The dashboard will automatically use the enhanced file when it exists.
# ============================================================================

library(dplyr)
library(readr)
library(stringr)

# ── 0.  Install / load tidycensus ──────────────────────────────────────────
if (!requireNamespace("tidycensus", quietly = TRUE)) {
  install.packages("tidycensus")
}
library(tidycensus)

# ── 1.  Set your Census API key ────────────────────────────────────────────
# Get a free key at: https://api.census.gov/data/key_signup.html
# Then replace the string below, or set it as an environment variable:
#   Sys.setenv(CENSUS_API_KEY = "your_key_here")

CENSUS_KEY <- Sys.getenv("CENSUS_API_KEY")
if (nchar(CENSUS_KEY) == 0) {
  stop(paste0(
    "\nCensus API key not found.\n",
    "1. Get a free key at: https://api.census.gov/data/key_signup.html\n",
    "2. Set it before running this script:\n",
    "   Sys.setenv(CENSUS_API_KEY = 'your_key_here')\n",
    "   source('demographic_prep.R')\n"
  ))
}
census_api_key(CENSUS_KEY, install = FALSE)

cat("Census API key set. Starting demographic data fetch...\n\n")

# ── 2.  Load existing jurisdiction data ───────────────────────────────────
cat("Loading jurisdiction data...\n")
jurisdiction_data <- read_csv("dashboard_data/jurisdiction_data.csv",
                              show_col_types = FALSE)
cat("  Loaded", nrow(jurisdiction_data), "jurisdictions\n")

# Extract standard 5-digit county FIPS from the 10-digit EAC code
jurisdiction_data <- jurisdiction_data %>%
  mutate(fips_5 = substr(fips_code, 1, 5))

cat("  FIPS sample:", paste(head(jurisdiction_data$fips_5, 4), collapse = ", "), "\n\n")

# ── 3.  County Population (Census PEP 2022) ───────────────────────────────
cat("Fetching county population estimates...\n")
pop_data <- tryCatch({
  tidycensus::get_estimates(
    geography = "county",
    product   = "population",
    year      = 2022,
    output    = "wide"
  ) %>%
    transmute(
      fips_5     = GEOID,
      population = as.integer(POP)
    )
}, error = function(e) {
  cat("  WARNING: Could not fetch population data:", e$message, "\n")
  NULL
})

if (!is.null(pop_data)) {
  cat("  Fetched", nrow(pop_data), "county population records\n\n")
} else {
  cat("  Skipping population data.\n\n")
}

# ── 4.  Median Household Income + Poverty Rate (SAIPE 2022) ───────────────
cat("Fetching income and poverty estimates (SAIPE)...\n")
income_data <- tryCatch({
  tidycensus::get_estimates(
    geography = "county",
    product   = "income",
    year      = 2022,
    output    = "wide"
  ) %>%
    transmute(
      fips_5                 = GEOID,
      median_household_income = as.numeric(MEDHHINC),
      poverty_rate            = as.numeric(PCTPOVALL_PT)
    )
}, error = function(e) {
  cat("  WARNING: Could not fetch income data:", e$message, "\n")
  NULL
})

if (!is.null(income_data)) {
  cat("  Fetched", nrow(income_data), "county income records\n\n")
} else {
  cat("  Skipping income data.\n\n")
}

# ── 5.  Educational Attainment (ACS 5-year 2022) ──────────────────────────
# B15003_001: Total population 25+
# B15003_022: Bachelor's degree
# B15003_023: Master's degree
# B15003_024: Professional degree
# B15003_025: Doctorate degree
cat("Fetching educational attainment (ACS 5-year)...\n")
edu_data <- tryCatch({
  tidycensus::get_acs(
    geography = "county",
    variables = c(
      total_25plus  = "B15003_001",
      bachelors     = "B15003_022",
      masters       = "B15003_023",
      professional  = "B15003_024",
      doctorate     = "B15003_025"
    ),
    year   = 2022,
    output = "wide"
  ) %>%
    transmute(
      fips_5 = GEOID,
      pct_bachelors_plus = round(
        ((bachelorsE + mastersE + professionalE + doctorateE) / total_25plusE) * 100,
        1
      )
    ) %>%
    filter(!is.na(pct_bachelors_plus))
}, error = function(e) {
  cat("  WARNING: Could not fetch education data:", e$message, "\n")
  NULL
})

if (!is.null(edu_data)) {
  cat("  Fetched", nrow(edu_data), "county education records\n\n")
} else {
  cat("  Skipping education data.\n\n")
}

# ── 6.  Age Demographics (ACS 5-year 2022) ────────────────────────────────
# B01002_001: Median age
# B01001_001: Total population
# B01001_020 … B01001_025: Male 65+ age groups
# B01001_044 … B01001_049: Female 65+ age groups
cat("Fetching age demographics (ACS 5-year)...\n")
age_data <- tryCatch({
  tidycensus::get_acs(
    geography = "county",
    variables = c(
      median_age  = "B01002_001",
      total_pop   = "B01001_001",
      # Male 65+: groups 020-025
      m65_66      = "B01001_020", m67_69 = "B01001_021",
      m70_74      = "B01001_022", m75_79 = "B01001_023",
      m80_84      = "B01001_024", m85up  = "B01001_025",
      # Female 65+: groups 044-049
      f65_66      = "B01001_044", f67_69 = "B01001_045",
      f70_74      = "B01001_046", f75_79 = "B01001_047",
      f80_84      = "B01001_048", f85up  = "B01001_049"
    ),
    year   = 2022,
    output = "wide"
  ) %>%
    transmute(
      fips_5     = GEOID,
      median_age = median_ageE,
      pct_65plus = round(
        ((m65_66E + m67_69E + m70_74E + m75_79E + m80_84E + m85upE +
          f65_66E + f67_69E + f70_74E + f75_79E + f80_84E + f85upE) /
         total_popE) * 100,
        1
      )
    ) %>%
    filter(!is.na(median_age))
}, error = function(e) {
  cat("  WARNING: Could not fetch age data:", e$message, "\n")
  NULL
})

if (!is.null(age_data)) {
  cat("  Fetched", nrow(age_data), "county age records\n\n")
} else {
  cat("  Skipping age data.\n\n")
}

# ── 7.  RUCC Codes (USDA ERS) ─────────────────────────────────────────────
# Download the Excel file manually from:
#   https://www.ers.usda.gov/data-products/rural-urban-continuum-codes/
# Save it as: raw_data/ruralurbancodes2023.xlsx
cat("Loading RUCC data...\n")
rucc_data <- tryCatch({
  rucc_path <- "raw_data/ruralurbancodes2023.xlsx"
  if (!file.exists(rucc_path)) {
    stop(paste0(
      "RUCC file not found.\n",
      "Download from: https://www.ers.usda.gov/data-products/rural-urban-continuum-codes/\n",
      "Save as: raw_data/ruralurbancodes2023.xlsx"
    ))
  }
  if (!requireNamespace("readxl", quietly = TRUE)) install.packages("readxl")
  raw <- readxl::read_excel(rucc_path)

  raw %>%
    transmute(
      fips_5            = sprintf("%05d", as.integer(FIPS)),
      rucc_code         = as.integer(RUCC_2023),
      rucc_description  = case_when(
        rucc_code == 1 ~ "Metro: 1M+ population",
        rucc_code == 2 ~ "Metro: 250K–1M",
        rucc_code == 3 ~ "Metro: <250K",
        rucc_code == 4 ~ "Urban 20K+, adj. to metro",
        rucc_code == 5 ~ "Urban 20K+, not adj.",
        rucc_code == 6 ~ "Urban 2.5K–20K, adj. to metro",
        rucc_code == 7 ~ "Urban 2.5K–20K, not adj.",
        rucc_code == 8 ~ "Rural, adj. to metro",
        rucc_code == 9 ~ "Rural, not adj. to metro",
        TRUE            ~ "Unknown"
      ),
      rurality_category = case_when(
        rucc_code %in% 1:3 ~ "Metro",
        rucc_code %in% 4:7 ~ "Urban Non-Metro",
        rucc_code %in% 8:9 ~ "Rural",
        TRUE               ~ "Unknown"
      )
    )
}, error = function(e) {
  cat("  WARNING:", e$message, "\n")
  NULL
})

if (!is.null(rucc_data)) {
  cat("  Loaded", nrow(rucc_data), "RUCC records\n\n")
} else {
  cat("  Skipping RUCC data. Download the Excel file to include it.\n\n")
}

# ── 8.  Merge all layers into jurisdiction data ───────────────────────────
cat("Merging all demographic layers...\n")
enhanced <- jurisdiction_data

if (!is.null(pop_data))    enhanced <- left_join(enhanced, pop_data,    by = "fips_5")
if (!is.null(income_data)) enhanced <- left_join(enhanced, income_data, by = "fips_5")
if (!is.null(edu_data))    enhanced <- left_join(enhanced, edu_data,    by = "fips_5")
if (!is.null(age_data))    enhanced <- left_join(enhanced, age_data,    by = "fips_5")
if (!is.null(rucc_data))   enhanced <- left_join(enhanced, rucc_data,   by = "fips_5")

# Derived metrics (only if source columns exist)
if ("population" %in% names(enhanced) && "a1a" %in% names(enhanced)) {
  enhanced <- enhanced %>%
    mutate(
      registration_rate = if_else(
        !is.na(population) & population > 0,
        round((a1a / population) * 100, 1),
        NA_real_
      ),
      votes_per_1000 = if_else(
        !is.na(population) & population > 0 & !is.na(f1a),
        round((f1a / population) * 1000, 1),
        NA_real_
      )
    )
  cat("  Added registration_rate and votes_per_1000\n")
}

# Drop helper column
enhanced <- enhanced %>% select(-fips_5)

cat("  Enhanced dataset:", nrow(enhanced), "rows,", ncol(enhanced), "columns\n\n")

# ── 9.  Save ──────────────────────────────────────────────────────────────
out_path <- "dashboard_data/jurisdiction_data_enhanced.csv"
write_csv(enhanced, out_path)
cat("Saved enhanced data to:", out_path, "\n")

# ── 10.  Summary ──────────────────────────────────────────────────────────
demo_cols <- intersect(
  c("population", "median_household_income", "poverty_rate",
    "pct_bachelors_plus", "median_age", "pct_65plus",
    "rucc_code", "rurality_category", "registration_rate", "votes_per_1000"),
  names(enhanced)
)
cat("\n=== Demographic columns added ===\n")
for (col in demo_cols) {
  non_na <- sum(!is.na(enhanced[[col]]))
  cat(sprintf("  %-30s  %d / %d rows populated\n", col, non_na, nrow(enhanced)))
}
cat("\nDone! Re-run eavs_dashboard.R to pick up the new data.\n")

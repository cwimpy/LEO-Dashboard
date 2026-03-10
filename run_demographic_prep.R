#!/usr/bin/env Rscript
# ============================================================================
# Run Demographic Data Preparation
# ============================================================================
# This script sets your Census API key and runs the demographic data fetch.
#
# Usage:
#   Rscript run_demographic_prep.R
#
# OR in R console:
#   source("run_demographic_prep.R")
# ============================================================================

# Set Census API key
Sys.setenv(CENSUS_API_KEY = "82cef47868af0e9baac60094e132cc6b535dae2c")

# Run the demographic preparation script
cat("Starting demographic data preparation...\n")
cat("This will fetch data from Census API and merge with EAVS data.\n\n")

source("demographic_prep.R")

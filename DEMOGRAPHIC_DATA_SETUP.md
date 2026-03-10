# Demographic Data Setup Guide

Your Census API key has been configured: `82cef47868af0e9baac60094e132cc6b535dae2c`

## Quick Start: Run the Data Preparation

### Step 1: Download RUCC Data (Required)

The USDA Rural-Urban Continuum Codes (RUCC) file must be downloaded manually:

**Direct Download Link:**
https://www.ers.usda.gov/media/5767/2023-rural-urban-continuum-codes.xlsx?v=56650

**Instructions:**
1. Click the link above in your web browser
2. Save the file as: `raw_data/ruralurbancodes2023.xlsx`
3. The file should be ~158 KB

**Alternative:** If the direct link doesn't work, visit the main page and download from there:
https://www.ers.usda.gov/data-products/rural-urban-continuum-codes/

### Step 2: Run the Demographic Data Fetch

Once you have the RUCC file in place, run:

```r
# Option A: Using the helper script
source("run_demographic_prep.R")

# Option B: Manual execution
Sys.setenv(CENSUS_API_KEY = "82cef47868af0e9baac60094e132cc6b535dae2c")
source("demographic_prep.R")
```

This will:
1. ✅ Fetch county population data from Census PEP 2022
2. ✅ Fetch median income & poverty rates from SAIPE 2022
3. ✅ Fetch educational attainment from ACS 5-year 2022
4. ✅ Fetch age demographics (median age, % 65+) from ACS 5-year 2022
5. ✅ Load and merge RUCC codes from the Excel file
6. ✅ Calculate derived metrics (registration rate, votes per 1000)
7. ✅ Save enhanced data to: `dashboard_data/jurisdiction_data_enhanced.csv`

### Step 3: Restart the Dashboard

After the enhanced data file is created:

```r
# In R/RStudio:
source("eavs_dashboard.R")
```

The dashboard will automatically detect and load the enhanced data with demographics!

## What Data Gets Added

### Census Bureau Data (via tidycensus API)

**Population (PEP 2022)**
- `population`: Total county population estimate

**Income & Poverty (SAIPE 2022)**
- `median_household_income`: Median household income in dollars
- `poverty_rate`: Percentage of population below poverty line

**Education (ACS 5-year 2022)**
- `pct_bachelors_plus`: Percentage of adults 25+ with bachelor's degree or higher

**Age (ACS 5-year 2022)**
- `median_age`: Median age of county population
- `pct_65plus`: Percentage of population 65 years or older

### USDA Data (manual download)

**Rural-Urban Continuum Codes (2023)**
- `rucc_code`: Integer 1-9 classification
  - 1 = Metro: 1M+ population
  - 2 = Metro: 250K–1M population
  - 3 = Metro: <250K population
  - 4 = Urban 20K+, adjacent to metro
  - 5 = Urban 20K+, not adjacent
  - 6 = Urban 2.5K–20K, adjacent to metro
  - 7 = Urban 2.5K–20K, not adjacent
  - 8 = Rural <2.5K, adjacent to metro
  - 9 = Rural <2.5K, not adjacent
- `rucc_description`: Human-readable description
- `rurality_category`: Simplified category (Metro / Urban Non-Metro / Rural)

### Derived Metrics

**Registration Rate**
- Formula: `(registered_voters / population) × 100`
- Shows what % of total population is registered to vote

**Votes Per 1000**
- Formula: `(total_votes / population) × 1000`
- Normalizes turnout by population size for comparison

## Troubleshooting

### Census API Errors

If you see errors like "Census API key not found" or "Invalid API key":
1. Verify your key is correct: https://api.census.gov/data/key_signup.html
2. Check for leading/trailing spaces in the key
3. Try setting it manually before running:
   ```r
   Sys.setenv(CENSUS_API_KEY = "your_key_here")
   census_api_key(Sys.getenv("CENSUS_API_KEY"))
   ```

### RUCC File Not Found

Error: `RUCC file not found.`

**Solution:** Download the Excel file from USDA and save it exactly as:
```
raw_data/ruralurbancodes2023.xlsx
```

The script will automatically read and process it.

### Missing Packages

If you see errors about missing packages, install them:
```r
install.packages(c("tidycensus", "readxl", "dplyr", "readr", "stringr"))
```

### Rate Limits

The Census API has rate limits. If you encounter errors:
- Wait a few minutes and try again
- The script includes error handling and will skip failed datasets

## Verifying Success

After running `demographic_prep.R`, you should see output like:

```
Census API key set. Starting demographic data fetch...

Loading jurisdiction data...
  Loaded 8057 jurisdictions
  FIPS sample: 01001, 01003, 01005, 01007

Fetching county population estimates...
  Fetched 3221 county population records

Fetching income and poverty estimates (SAIPE)...
  Fetched 3221 county income records

Fetching educational attainment (ACS 5-year)...
  Fetched 3221 county education records

Fetching age demographics (ACS 5-year)...
  Fetched 3221 county age records

Loading RUCC data...
  Loaded 3221 RUCC records

Merging all demographic layers...
  Added registration_rate and votes_per_1000
  Enhanced dataset: 8057 rows, 35 columns

Saved enhanced data to: dashboard_data/jurisdiction_data_enhanced.csv

=== Demographic columns added ===
  population                       8057 / 8057 rows populated
  median_household_income          8057 / 8057 rows populated
  poverty_rate                     8057 / 8057 rows populated
  pct_bachelors_plus               8057 / 8057 rows populated
  median_age                       8057 / 8057 rows populated
  pct_65plus                       8057 / 8057 rows populated
  rucc_code                        8057 / 8057 rows populated
  rurality_category                8057 / 8057 rows populated
  registration_rate                8057 / 8057 rows populated
  votes_per_1000                   8057 / 8057 rows populated

Done! Re-run eavs_dashboard.R to pick up the new data.
```

## Next Steps

Once demographic data is loaded:

1. **View Enhanced Profiles**: Jurisdiction profiles now show demographic context
2. **Better Comparisons**: Similar jurisdictions can match by demographics
3. **New Insights**: Map can display by population, income, education, rurality
4. **Rich Context**: Understand how jurisdiction characteristics relate to performance

## Data Sources

- **US Census Bureau Population Estimates Program (PEP)**: County population
- **US Census Bureau Small Area Income & Poverty Estimates (SAIPE)**: Income & poverty
- **US Census Bureau American Community Survey (ACS) 5-Year**: Education & age
- **USDA Economic Research Service (ERS)**: Rural-Urban Continuum Codes

## Need Help?

- Census API documentation: https://www.census.gov/data/developers.html
- tidycensus package guide: https://walker-data.com/tidycensus/
- RUCC documentation: https://www.ers.usda.gov/data-products/rural-urban-continuum-codes/documentation/

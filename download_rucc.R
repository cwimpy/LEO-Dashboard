#!/usr/bin/env Rscript
# ============================================================================
# Download RUCC Data File
# ============================================================================
# This script attempts to download the 2023 Rural-Urban Continuum Codes
# Excel file from USDA ERS.
#
# If automatic download fails (common with government sites), you'll need to:
# 1. Visit: https://www.ers.usda.gov/data-products/rural-urban-continuum-codes/
# 2. Download the Excel file manually
# 3. Save as: raw_data/ruralurbancodes2023.xlsx
# ============================================================================

cat("Attempting to download 2023 RUCC data from USDA...\n\n")

# Create raw_data directory if it doesn't exist
if (!dir.exists("raw_data")) {
  dir.create("raw_data")
  cat("Created raw_data/ directory\n")
}

# Direct URL to the Excel file
rucc_url <- "https://www.ers.usda.gov/media/5767/2023-rural-urban-continuum-codes.xlsx?v=56650"
dest_file <- "raw_data/ruralurbancodes2023.xlsx"

# Try to download
download_result <- tryCatch({
  download.file(
    url = rucc_url,
    destfile = dest_file,
    mode = "wb",
    quiet = FALSE
  )
  TRUE
}, error = function(e) {
  cat("\nERROR downloading file:\n")
  cat(e$message, "\n\n")
  FALSE
})

if (download_result && file.exists(dest_file)) {
  file_size <- file.info(dest_file)$size
  cat("\n✓ SUCCESS! Downloaded RUCC data to:", dest_file, "\n")
  cat("  File size:", round(file_size / 1024, 1), "KB\n\n")
  cat("You can now run: source('run_demographic_prep.R')\n")
} else {
  cat("\n× DOWNLOAD FAILED\n\n")
  cat("Government websites often block automated downloads.\n")
  cat("Please download manually:\n\n")
  cat("1. Open in your web browser:\n")
  cat("   https://www.ers.usda.gov/data-products/rural-urban-continuum-codes/\n\n")
  cat("2. Click the download link for the 2023 Excel file\n\n")
  cat("3. Save the file as:\n")
  cat("   raw_data/ruralurbancodes2023.xlsx\n\n")
  cat("Then run: source('run_demographic_prep.R')\n")
}

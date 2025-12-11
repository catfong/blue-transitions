library(tidyverse)

# -----------------------------
# Parameters
# -----------------------------
years <- 1990:2024
naics_codes <- c("1125", "1141")   # 1125 = Aquaculture, 1141 = Fishing

# Raw data folder on shared server
raw_data_dir <- "/home/shares/aquaculture/blue-transitions/raw_qcew"
if (!dir.exists(raw_data_dir)) dir.create(raw_data_dir, recursive = TRUE)

# Output CSV in shared server processed folder
output_csv <- "/home/shares/aquaculture/blue-transitions/processed_qcew/fishing_aquaculture_employment.csv"
if (!dir.exists(dirname(output_csv))) dir.create(dirname(output_csv), recursive = TRUE)


# -----------------------------
# Helper: validate ZIP
# -----------------------------
zip_is_valid <- function(zipfile) {
  tryCatch({
    info <- unzip(zipfile, list = TRUE)
    nrow(info) > 0
  }, error = function(e) FALSE)
}

# -----------------------------
# Helper: download with retries
# -----------------------------
download_with_retry <- function(url, dest, max_attempts = 5) {
  for (i in 1:max_attempts) {
    message("  Attempt ", i, "/", max_attempts)
    tryCatch({
      download.file(url, destfile = dest, mode = "wb", quiet = TRUE)
    }, error = function(e) {})
    
    if (zip_is_valid(dest)) {
      message("  ✓ Valid ZIP downloaded.")
      return(TRUE)
    } else {
      message("  ✗ Corrupt or partial ZIP.")
      if (file.exists(dest)) file.remove(dest)
      Sys.sleep(1.5)
    }
  }
  FALSE
}

# -----------------------------
# Main Loop
# -----------------------------
employment_totals <- tibble()

for (yr in years) {
  message("Processing year: ", yr)
  
  url <- paste0("https://data.bls.gov/cew/data/files/", yr, "/csv/", yr, "_annual_singlefile.zip")
  zip_file <- file.path(raw_data_dir, paste0(yr, "_annual_singlefile.zip"))
  csv_file <- file.path(raw_data_dir, paste0(yr, ".annual.singlefile.csv"))
  
  # Download if missing or corrupt
  if (!file.exists(zip_file) || !zip_is_valid(zip_file)) {
    message("  Downloading…")
    ok <- download_with_retry(url, zip_file)
    if (!ok) {
      warning("Skipping year ", yr, ": could not get a valid ZIP.")
      next
    }
  }
  
  # Extract CSV if missing
  if (!file.exists(csv_file)) {
    message("  Extracting CSV…")
    unzip(zip_file, files = paste0(yr, ".annual.singlefile.csv"),
          exdir = raw_data_dir, overwrite = TRUE)
  }
  
  if (!file.exists(csv_file)) {
    warning("Skipping year ", yr, ": expected CSV missing.")
    next
  }
  
  # Load CSV and filter national totals
  df <- read_csv(csv_file, show_col_types = FALSE) %>%
    mutate(industry_code = as.character(industry_code))
  
  df_filtered <- df %>%
    mutate(
      industry_code = as.character(industry_code),
      area_fips = as.character(area_fips)
    ) %>%
    filter(
      industry_code %in% naics_codes,
      area_fips == "US000", 
      own_code==5
    ) %>%
    transmute(
      year = yr,
      naics = industry_code,
      employment = as.numeric(annual_avg_emplvl)
    )
  
  employment_totals <- bind_rows(employment_totals, df_filtered)
}

# Save CSV
write_csv(employment_totals, output_csv)
message("DONE. Saved to: ", output_csv)

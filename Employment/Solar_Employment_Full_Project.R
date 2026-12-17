# ==================================================
# SOLAR INSTALLATIONS AND COUNTY EMPLOYMENT
# Compiled from the four original project scripts.
# Run sections in order to rebuild from the original solar CSV.
# PART 1: SOLAR INSTALLATION DATA CLEANING
# Source: Lawrence Berkeley National Laboratory
# Study Period: 2010-2023
# ==================================================


# 1. PACKAGES AND WORKING DIRECTORY
# ==================================================

# Install packages once if needed
# install.packages(c("data.table", "zipcodeR", "tigris", "fixest"))

####SET WORKING DIRECTORY 

# Change this to your own working directory
# setwd("C:/Your/Project/Folder")

library(data.table)
library(zipcodeR)
library(tigris)
library(fixest)
 
# Set seed for reproducibility
set.seed(676767)
# 2. IMPORT SOLAR DATA (select original Berkeley Lab CSV)
# ==================================================

path <- file.choose()

solar <- fread(
  path,
  select = c(
    "installation_date",
    "PV_system_size_DC",
    "zip_code",
    "state",
    "customer_segment",
    "technology_type"
  ),
  na.strings = c("-1", ""),
  colClasses = list(character = "zip_code")
)

print(head(solar))
print(dim(solar))
fwrite(solar, "Solar_Reduced.csv")

cat("Original observations:", nrow(solar), "\n")

cat("Missing ZIP codes:",
    round(mean(is.na(solar$zip_code)) * 100, 2),
    "%\n")


cat("Missing ZIP count:", sum(is.na(solar$zip_code)), "\n")
cat("Nonmissing ZIP count:", sum(!is.na(solar$zip_code)), "\n")

# 3. CLEAN SOLAR DATA
# ==================================================

# Extract installation year
solar[, year := as.integer(substr(installation_date, 1, 4))]

# Summarize geographic coverage before filtering
coverage <- solar[, .(
  total_installations = .N,
  valid_zip = sum(!is.na(zip_code)),
  missing_zip = sum(is.na(zip_code)),
  coverage_pct = round(mean(!is.na(zip_code)) * 100, 2)
), by = .(state, year)]

## # view(coverage)

# Standardize ZIP codes
solar[, zip_code := substr(trimws(zip_code), 1, 5)]

# Remove missing or invalid observations
solar_clean <- solar[
  !is.na(zip_code) &
    grepl("^[0-9]{5}$", zip_code) &
    !is.na(state) &
    !is.na(year) &
    !is.na(PV_system_size_DC) &
    PV_system_size_DC > 0 &
    technology_type %in% c("pv-only", "pv+storage")
]

cat("Cleaned observations:", nrow(solar_clean), "\n")


# 4. AGGREGATE TO ZIP-YEAR LEVEL
# ==================================================

solar_zip <- solar_clean[, .(
  installations = .N,
  total_capacity_kw = sum(PV_system_size_DC),
  total_capacity_mw = sum(PV_system_size_DC) / 1000,
  average_system_kw = mean(PV_system_size_DC)
), by = .(zip_code, state, year)]


## view(solar_zip)
fwrite(solar_zip, "Solar_ZIP_Year.csv")

# 5. CONSTRUCT COUNTY FIPS IDENTIFIERS
# ==================================================

# Load ZIP and county databases
crosswalk <- as.data.table(zipcodeR::zip_code_db)

data("fips_codes", package = "tigris")
fips <- as.data.table(fips_codes)

# Standardize county names
normalize_county <- function(x) {
  x <- tolower(trimws(x))
  x <- sub(" (county|parish|borough)$", "", x)
  x
}

crosswalk[, county_match := normalize_county(county)]
fips[, county_match := normalize_county(county)]

# Construct five-digit county FIPS codes
fips[, county_fips := sprintf(
  "%02d%03d",
  as.integer(state_code),
  as.integer(county_code)
)]

# Create county lookup
fips_lookup <- unique(
  fips[, .(state, county_match, county_fips)]
)

# Remove ambiguous county matches
fips_lookup <- fips_lookup[
  , if (uniqueN(county_fips) == 1) .SD,
  by = .(state, county_match)
]

# Construct ZIP-to-county crosswalk
county_lookup <- merge(
  crosswalk[, .(
    zip_code = zipcode,
    state,
    county_match
  )],
  fips_lookup,
  by = c("state", "county_match"),
  all.x = TRUE
)

county_lookup <- unique(
  county_lookup[, .(
    zip_code,
    state,
    county_fips
  )]
)

# Ensure unique ZIP-state identifiers
stopifnot(
  !anyDuplicated(county_lookup[, .(zip_code, state)])
)


# 6. MERGE SOLAR DATA WITH COUNTY FIPS
# ==================================================

solar_county_raw <- merge(
  solar_zip,
  county_lookup,
  by = c("zip_code", "state"),
  all.x = TRUE
)

# Check geographic match rates
cat("ZIP-year match rate:",
    round(mean(!is.na(solar_county_raw$county_fips)) * 100, 2),
    "%\n")

cat("Installation match rate:",
    round(
      solar_county_raw[!is.na(county_fips), sum(installations)] /
        sum(solar_county_raw$installations) * 100, 2
    ),
    "%\n")


# Examine unmatched geographic records
unmatched <- solar_county_raw[is.na(county_fips)]
## view(unmatched)
## view(solar_county_raw)

# 7. AGGREGATE TO COUNTY-YEAR LEVEL
# ==================================================

solar_county <- solar_county_raw[
  !is.na(county_fips),
  .(
    installations = sum(installations),
    total_capacity_kw = sum(total_capacity_kw),
    total_capacity_mw = sum(total_capacity_mw),
    average_system_kw = sum(total_capacity_kw) /
      sum(installations)
  ),
  by = .(county_fips, state, year)
]

setorder(solar_county, county_fips, year)

# Check for duplicate county-year observations
stopifnot(
  !anyDuplicated(solar_county[, .(county_fips, year)])
)


cat("Full historical county-year observations:", nrow(solar_county), "\n")
cat("Full historical counties:", uniqueN(solar_county$county_fips), "\n")
cat("Full historical states:", uniqueN(solar_county$state), "\n")
print(range(solar_county$year))
cat("Installations retained:", sum(solar_county$installations), "\n")
print(summary(solar_county))
## view(solar_county)
fwrite(solar_county, "Solar_County_Year.csv")

# 8. ANNUAL DATA COVERAGE
# ==================================================

annual_summary <- solar_county[, .(
  counties = uniqueN(county_fips),
  states = uniqueN(state),
  installations = sum(installations),
  capacity_mw = sum(total_capacity_mw)
), by = year]

setorder(annual_summary, year)

## view(annual_summary)


# 9. RESTRICT STUDY PERIOD
# ==================================================

solar_panel <- solar_county[
  year >= 2010 & year <= 2023
]

# Check county-level coverage
county_coverage <- solar_panel[, .(
  years_observed = uniqueN(year)
), by = .(county_fips, state)]

print(table(county_coverage$years_observed))
## view(county_coverage)


# 10. FINAL SUMMARY STATISTICS
# ==================================================

cat("County-year observations:", nrow(solar_panel), "\n")
cat("Unique counties:", uniqueN(solar_panel$county_fips), "\n")
cat("Unique states:", uniqueN(solar_panel$state), "\n")
cat("First year:", min(solar_panel$year), "\n")
cat("Last year:", max(solar_panel$year), "\n")
cat("Total installations:", sum(solar_panel$installations), "\n")
cat("Total installed MW:", sum(solar_panel$total_capacity_mw), "\n")

print(summary(solar_panel))


# 11. EXPORT FINAL DATASET
# ==================================================

fwrite(solar_panel, "Solar_County_Panel.csv")

## view(solar_panel)

# ==================================================
# PART 2: BLS COUNTY EMPLOYMENT DATA (2010-2023)
# ==================================================

options(timeout = 600)
dir.create("BLS_Data", showWarnings = FALSE)

# Download each year and extract the three industries
get_employment <- function(y) {
  cat("\nProcessing year:", y, "\n")

  url <- sprintf(
    "https://data.bls.gov/cew/data/files/%d/csv/%d_annual_by_industry.zip",
    y, y
  )

  zip_file <- file.path(
    "BLS_Data",
    paste0(y, "_annual_by_industry.zip")
  )

  if (!file.exists(zip_file)) {
    cat("Downloading:", y, "\n")
    download.file(url, zip_file, mode = "wb")
  } else {
    cat("Using existing archive:", y, "\n")
  }

  files <- unzip(zip_file, list = TRUE)$Name

  total_file <- grep("total,? all industries", files,
                     value = TRUE, ignore.case = TRUE)
  construction_file <- grep("\\.annual 23 ", files, value = TRUE)
  electrical_file <- grep("\\.annual 23821 ", files, value = TRUE)

  stopifnot(
    length(total_file) == 1,
    length(construction_file) == 1,
    length(electrical_file) == 1
  )

  # Delete temporary extracted CSVs but keep the ZIP archives
  folder <- tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))

  # Extract county employment for the selected industry
  clean_industry <- function(file, ownership, aggregation,
                             industry, variable_name) {
    raw <- fread(
      unzip(zip_file, files = file, exdir = folder),
      colClasses = list(character = c("area_fips", "industry_code"))
    )

    result <- raw[
      own_code == ownership &
        agglvl_code == aggregation &
        industry_code == industry &
        (is.na(disclosure_code) | disclosure_code == ""),
      .(county_fips = area_fips,
        year,
        employment = annual_avg_emplvl)
    ]

    setnames(result, "employment", variable_name)
    stopifnot(nrow(result) > 0,
              !anyDuplicated(result[, .(county_fips, year)]))
    return(result)
  }

  # Total employment, all ownership types
  total <- clean_industry(
    total_file, 0, 70, "10", "total_employment"
  )

  # Private construction employment
  construction <- clean_industry(
    construction_file, 5, 74, "23", "construction_employment"
  )

  # Private electrical and wiring contractor employment
  electrical <- clean_industry(
    electrical_file, 5, 77, "23821", "electrical_employment"
  )

  # Merge the three employment measures
  result <- merge(total, construction,
                  by = c("county_fips", "year"), all = TRUE)
  result <- merge(result, electrical,
                  by = c("county_fips", "year"), all = TRUE)
  return(result)
}

# Build the employment panel for all 14 years
employment_panel <- rbindlist(lapply(2010:2023, get_employment))
setorder(employment_panel, county_fips, year)
stopifnot(!anyDuplicated(employment_panel[, .(county_fips, year)]))
fwrite(employment_panel, "Employment_County_Panel_Expanded.csv")
## view(employment_panel)

# ==================================================
# PART 3: MERGE SOLAR AND EMPLOYMENT DATA
# ==================================================

# The two cleaned panels are already in memory from Parts 1 and 2.
# If starting here in a new R session, load the packages and set the
# working directory in Part 1, then uncomment these two imports:
# solar_panel <- fread("Solar_County_Panel.csv",
#                      colClasses = list(character = "county_fips"))
# employment_panel <- fread("Employment_County_Panel_Expanded.csv",
#                           colClasses = list(character = "county_fips"))

stopifnot(
  !anyDuplicated(solar_panel[, .(county_fips, year)]),
  !anyDuplicated(employment_panel[, .(county_fips, year)])
)

final_panel <- merge(
  solar_panel, employment_panel,
  by = c("county_fips", "year"), all.x = TRUE
)
setorder(final_panel, county_fips, year)
stopifnot(nrow(final_panel) == nrow(solar_panel))

# Data quality checks
cat("Observations:", nrow(final_panel), "\n")
cat("Counties:", uniqueN(final_panel$county_fips), "\n")
cat("States:", uniqueN(final_panel$state), "\n")
print(colSums(is.na(final_panel)))
print(round(colMeans(!is.na(final_panel)) * 100, 2))
print(summary(final_panel))

# Keep missing employment as NA, not zero
fwrite(final_panel, "Solar_Employment_Panel_Expanded.csv")
# view(final_panel)

# ==================================================
# PART 4: BASELINE REGRESSION ANALYSIS
# ==================================================

# If starting here, load the already merged dataset:
# final_panel <- fread("Solar_Employment_Panel_Expanded.csv",
#                     colClasses = list(character = "county_fips"))

# Six models: three outcomes and two separate solar measures
# County and year fixed effects; county-clustered standard errors
models <- feols(
  c(
    total_employment,
    construction_employment,
    electrical_employment
  ) ~ sw(installations, total_capacity_mw) |
    county_fips + year,
  data = final_panel,
  cluster = ~county_fips
)

print(etable(
  models,
  dict = c(
    total_employment = "Total Employment",
    construction_employment = "Construction Employment",
    electrical_employment = "Electrical Contractor Employment",
    installations = "Solar Installations",
    total_capacity_mw = "Installed Capacity (MW)",
    county_fips = "County",
    year = "Year"
  ),
  fitstat = ~ n + r2 + wr2,
  digits = 4
))

# These regressions estimate associations, not causal job creation.
# Missing county-years in solar data are not assumed to be zero.
# Electrical contractor employment is industry employment, not an
# occupational count of electricians or a count of solar-specific jobs.


# ==================================================
# PART 5: COUNTY POPULATION DATA
# Source: Bureau of Economic Analysis (BEA)
# Dataset: CAINC1
# Study Period: 2010-2023
# ==================================================

# Create permanent folder for BEA data
dir.create("BEA_Data", showWarnings = FALSE)

# Download population data
population_url <- "https://apps.bea.gov/regional/zip/CAINC1.zip"

population_zip <- "BEA_Data/CAINC1.zip"

# Download only if the file does not already exist
if (!file.exists(population_zip)) {
  download.file(
    population_url,
    population_zip,
    mode = "wb"
  )
}

# Identify the relevant CSV file
files <- unzip(population_zip, list = TRUE)$Name

population_file <- grep(
  "CAINC1__ALL_AREAS_.*\\.csv$",
  files,
  value = TRUE
)

stopifnot(length(population_file) == 1)

# Extract the CSV
unzip(
  population_zip,
  files = population_file,
  exdir = "BEA_Data"
)

# Import the BEA dataset
population_raw <- fread(
  file.path("BEA_Data", population_file),
  colClasses = list(character = "GeoFIPS"),
  na.strings = c("", "(NA)", "(D)", "(NM)")
)

# view(population_raw)

# Clean geographic identifiers
population_raw[, GeoFIPS := trimws(
  gsub('"', "", GeoFIPS)
)]

# Select population observations
population_wide <- population_raw[
  LineCode == 2 &
    grepl("^[0-9]{5}$", GeoFIPS) &
    substr(GeoFIPS, 3, 5) != "000"
]

# Select relevant years
years <- as.character(2010:2023)

# Convert from wide to long format
population_panel <- melt(
  population_wide,
  id.vars = "GeoFIPS",
  measure.vars = years,
  variable.name = "year",
  value.name = "population",
  variable.factor = FALSE
)

# Rename geographic identifier
setnames(
  population_panel,
  "GeoFIPS",
  "county_fips"
)

# Convert variables to numeric
population_panel[, year := as.integer(year)]

population_panel[, population := as.numeric(
  gsub(",", "", population)
)]

# Sort observations
setorder(population_panel, county_fips, year)

# Check for duplicate observations
stopifnot(
  !anyDuplicated(
    population_panel[, .(county_fips, year)]
  )
)

# Summary statistics
print(summary(population_panel))

# view(population_panel)

# Save population dataset
fwrite(
  population_panel,
  "Population_County_Panel.csv"
)

# ==================================================
# PART 6: MERGE POPULATION DATA
# ==================================================

final_panel <- fread(
  "Solar_Employment_Panel_Expanded.csv",
  colClasses = list(character = "county_fips")
)

# Merge population with existing data
controlled_panel <- merge(
  final_panel,
  population_panel,
  by = c("county_fips", "year"),
  all.x = TRUE
)

setorder(controlled_panel, county_fips, year)

# Confirm no additional observations were created
stopifnot(
  nrow(controlled_panel) == nrow(final_panel)
)

# Check population coverage
cat("Population match rate:",
    mean(!is.na(controlled_panel$population)) * 100,
    "%\n")

# Check missing observations
print(colSums(is.na(controlled_panel)))

# Summary statistics
print(summary(controlled_panel))

# Save new dataset
fwrite(
  controlled_panel,
  "Solar_Employment_Population_Panel.csv"
)

# view(controlled_panel)

# ==================================================
# PART 7: POPULATION CONTROLLED REGRESSIONS
# ==================================================

models_population <- feols(
  c(
    total_employment,
    construction_employment,
    electrical_employment
  ) ~ sw(installations, total_capacity_mw) +
    population |
    county_fips + year,
  
  data = controlled_panel,
  cluster = ~county_fips
)

etable(
  models_population,
  dict = c(
    total_employment = "Total Employment",
    construction_employment = "Construction Employment",
    electrical_employment = "Electrical Contractor Employment",
    installations = "Solar Installations",
    total_capacity_mw = "Installed Capacity (MW)",
    population = "County Population",
    county_fips = "County",
    year = "Year"
  ),
  fitstat = ~ n + r2 + wr2,
  digits = 4
)

# ==================================================
# PART 8: PLACEBO INDUSTRY - NURSING EMPLOYMENT
# Source: BLS QCEW
# NAICS 623: Nursing and Residential Care Facilities
# ==================================================

get_nursing <- function(y) {
  
  cat("Processing nursing employment:", y, "\n")
  
  zip_file <- file.path(
    "BLS_Data",
    paste0(y, "_annual_by_industry.zip")
  )
  
  # Identify nursing industry file
  files <- unzip(zip_file, list = TRUE)$Name
  
  nursing_file <- grep(
    "\\.annual 623 ",
    files,
    value = TRUE
  )
  
  stopifnot(length(nursing_file) == 1)
  
  # Extract temporary CSV
  folder <- tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  
  raw <- fread(
    unzip(zip_file,
          files = nursing_file,
          exdir = folder),
    colClasses = list(
      character = c("area_fips", "industry_code")
    )
  )
  
  # Select private county-level nursing employment
  result <- raw[
    own_code == 5 &
      agglvl_code == 75 &
      industry_code == "623" &
      (is.na(disclosure_code) |
         disclosure_code == ""),
    .(
      county_fips = area_fips,
      year,
      nursing_employment = annual_avg_emplvl
    )
  ]
  
  stopifnot(
    nrow(result) > 0,
    !anyDuplicated(result[, .(county_fips, year)])
  )
  
  return(result)
}

# Construct nursing employment panel
nursing_panel <- rbindlist(
  lapply(2010:2023, get_nursing)
)

setorder(nursing_panel, county_fips, year)

# Save nursing employment data
fwrite(
  nursing_panel,
  "Nursing_County_Panel.csv"
)

# Import population-controlled dataset
controlled_panel <- fread(
  "Solar_Employment_Population_Panel.csv",
  colClasses = list(character = "county_fips")
)

# Merge nursing employment
controlled_panel <- merge(
  controlled_panel,
  nursing_panel,
  by = c("county_fips", "year"),
  all.x = TRUE
)

setorder(controlled_panel, county_fips, year)

# Check data quality
stopifnot(
  !anyDuplicated(
    controlled_panel[, .(county_fips, year)]
  )
)

cat("Observations:", nrow(controlled_panel), "\n")

cat("Nursing employment coverage:",
    mean(!is.na(controlled_panel$nursing_employment)) * 100,
    "%\n")

print(colSums(is.na(controlled_panel)))
print(summary(controlled_panel))

# Export final employment dataset
fwrite(
  controlled_panel,
  "Full_Employment_Dataset.csv"
)

## view(controlled_panel)

# ==================================================
# PART 9: PLACEBO REGRESSION ANALYSIS
# ==================================================

placebo_models <- feols(
  nursing_employment ~
    sw(installations, total_capacity_mw) +
    population |
    county_fips + year,
  data = controlled_panel,
  cluster = ~county_fips
)

etable(
  placebo_models,
  dict = c(
    nursing_employment = "Nursing Employment",
    installations = "Solar Installations",
    total_capacity_mw = "Installed Capacity (MW)",
    population = "County Population",
    county_fips = "County",
    year = "Year"
  ),
  fitstat = ~ n + r2 + wr2,
  digits = 4
)


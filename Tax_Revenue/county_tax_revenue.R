# County Tax Revenue Data
# Source: Civilytics - US Census Government Finance

# Install necessary packages (only run once)
install.packages(c("arrow", "dplyr", "tidyr"))

# Load packages
library(arrow)
library(dplyr)
library(tidyr)

# Download 2022 government finance data
url <- paste0(
  "https://huggingface.co/datasets/civilytics/",
  "us-cog-finance/resolve/main/",
  "data/long/year=2022/part-0.parquet"
)

download.file(url, "tax_2022.parquet", mode = "wb")

# Read the data
tax_2022 <- read_parquet("tax_2022.parquet")

# Filter for county governments
county_tax_2022 <- tax_2022 |>
  filter(
    type == 1,
    is_aggregate == FALSE,
    fips_county > 0
  ) |>
  mutate(
    FIPS = sprintf("%02d%03d", fips_state, fips_county)
  )

# Inspect the data
names(county_tax_2022)

# Check the number of counties
n_distinct(county_tax_2022$FIPS)

# Check available tax codes
sort(unique(county_tax_2022$item_code))

# Preview the data
head(county_tax_2022)

# Select years
years <- 2010:2024

# Download county government data
get_county_data <- function(yr) {
  
  url <- paste0(
    "https://huggingface.co/datasets/civilytics/",
    "us-cog-finance/resolve/main/data/long/year=",
    yr, "/part-0.parquet"
  )
  
  file <- tempfile(fileext = ".parquet")
  
  download.file(url, file, mode = "wb")
  
  data <- read_parquet(file)
  
  data <- data |>
    filter(
      type == 1,
      is_aggregate == FALSE,
      fips_county > 0,
      grepl("^T[0-9]{2}$", item_code)
    ) |>
    mutate(
      FIPS = sprintf("%02d%03d",
                     fips_state, fips_county),
      year = yr
    )
  
  unlink(file)
  
  return(data)
}

# Combine all years
county_tax_all <- bind_rows(
  lapply(years, get_county_data)
)

#checking county coverage
county_tax_all |>
  group_by(year) |>
  summarise(counties = n_distinct(FIPS))

#checking for duplicates
county_tax_all |>
  count(FIPS, year, item_code) |>
  filter(n > 1)

#creating final revenue dataset
tax_final <- county_tax_all |>
  group_by(FIPS, year) |>
  summarise(
    total_tax_revenue = if (all(is.na(amt))) {
      NA_real_
    } else {
      sum(amt, na.rm = TRUE)
    },
    property_tax_revenue = if (any(item_code == "T01")) {
      sum(amt[item_code == "T01"])
    } else {
      NA_real_
    },
    .groups = "drop"
  ) |>
  arrange(FIPS, year)

# View final dataset
View(tax_final)

dim(tax_final)

head(tax_final)

summary(tax_final)

#saving new dataset as CSV
write.csv(
  tax_final,
  "county_tax_revenue.csv",
  row.names = FALSE
)

getwd()

# Convert tax revenue to dollars
tax_final <- tax_final |>
  mutate(
    total_tax_revenue = total_tax_revenue * 1000,
    property_tax_revenue = property_tax_revenue * 1000
  )

tax_final |>
  filter(
    total_tax_revenue < 0 |
      property_tax_revenue < 0
  )

write.csv(
  tax_final,
  "county_tax_revenue.csv",
  row.names = FALSE
)
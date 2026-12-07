# Run presentation scripts from the repository root. Original inputs are read only.
if (dir.exists(".r-library")) .libPaths(c(normalizePath(".r-library"), .libPaths()))
input_file <- "Full_Employment_Dataset.csv"
table_dir <- "slides/tables"
figure_dir <- "slides/figures"
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)
panel <- read.csv(input_file, colClasses = c(county_fips = "character"),
                  na.strings = c("", "NA"), check.names = FALSE)
stopifnot(!anyDuplicated(panel[c("county_fips", "year")]),
          all(grepl("^[0-9]{5}$", panel$county_fips)),
          all(panel$year %in% 2010:2023), all(panel$installations > 0),
          all(abs(panel$total_capacity_kw / 1000 - panel$total_capacity_mw) < 1e-7))
num <- function(x, digits = 0) formatC(x, digits = digits, format = "f", big.mark = ",")
tex_write <- function(lines, name) writeLines(lines, file.path(table_dir, name))
csv_write <- function(x, name) write.csv(x, file.path(table_dir, name), row.names = FALSE, na = "")
outcome_labels <- c(total_employment = "Total employment",
                    construction_employment = "Construction",
                    electrical_employment = "Electrical contractors",
                    nursing_employment = "Nursing / residential care")
navy <- "#1F3A5F"
muted <- "#6B7280"
red <- "#C0392B"

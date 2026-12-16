# Solar Installations and County Tax Revenue
# Study Period: 2010-2023

# Install packages if needed
# install.packages(c("data.table", "fixest"))

library(data.table)
library(fixest)

# Import solar dataset
solar <- fread(
  file.choose(),
  colClasses = list(character = "county_fips")
)

# Import tax revenue dataset
tax <- fread(
  file.choose(),
  colClasses = list(character = "FIPS")
)

dim(solar)
dim(tax)

# Keep relevant solar variables
solar <- solar[, .(
  county_fips,
  year,
  state,
  installations,
  total_capacity_mw,
  population
)]

# Rename tax FIPS column
setnames(tax, "FIPS", "county_fips")

# Standardize county FIPS codes
solar[, county_fips := sprintf(
  "%05d", as.integer(county_fips)
)]

tax[, county_fips := sprintf(
  "%05d", as.integer(county_fips)
)]

# Restrict tax data to 2010-2023
tax <- tax[year >= 2010 & year <= 2023]

# Check for duplicates
stopifnot(
  !anyDuplicated(solar[, .(county_fips, year)]),
  !anyDuplicated(tax[, .(county_fips, year)])
)

# Merge the datasets
final_panel <- merge(
  solar,
  tax,
  by = c("county_fips", "year"),
  all = FALSE
)

setorder(final_panel, county_fips, year)

View(final_panel)

dim(final_panel)

uniqueN(final_panel$county_fips)

range(final_panel$year)

nrow(final_panel) / nrow(solar) * 100

colSums(is.na(final_panel))

# Save merged solar and tax revenue dataset
fwrite(final_panel, "solar_tax_revenue_panel.csv")

# Check where the file was saved
getwd()

# Check available variables
names(final_panel)

# Check solar installation values
summary(final_panel$installations)

# Count observations with and without solar installations
final_panel[, .(
  without_solar = sum(installations == 0, na.rm = TRUE),
  with_solar = sum(installations > 0, na.rm = TRUE),
  missing = sum(is.na(installations))
)]

# Total number of unique counties
uniqueN(final_panel$county_fips)

# Counties with at least one positive installation observation
uniqueN(final_panel[installations > 0, county_fips])

# Counties with no recorded installations in observed years
final_panel[, .(
  never_solar = all(!is.na(installations) & installations == 0)
), by = county_fips][never_solar == TRUE, .N]

# Number of observations per year
final_panel[, .N, by = year][order(year)]

# Summary statistics for tax revenue
summary(final_panel$total_tax_revenue)

summary(final_panel$property_tax_revenue)

# Check for negative tax revenue values
sum(final_panel$total_tax_revenue < 0, na.rm = TRUE)

sum(final_panel$property_tax_revenue < 0, na.rm = TRUE)

# Check original solar installation data
summary(solar$installations)

# Check merged solar installation data
summary(final_panel$installations)

# Count observations with zero installations
sum(solar$installations == 0, na.rm = TRUE)

sum(final_panel$installations == 0, na.rm = TRUE)

# Check missing installation values
sum(is.na(final_panel$installations))

# Check available variables
names(final_panel)

# Load packages
library(data.table)
library(fixest)

# Model 1: Solar installations and total tax revenue
model1 <- feols(
  total_tax_revenue ~ installations |
    county_fips + year,
  data = final_panel,
  cluster = ~county_fips
)

summary(model1)

# Model 2: Solar installations and property tax revenue
model2 <- feols(
  property_tax_revenue ~ installations |
    county_fips + year,
  data = final_panel,
  cluster = ~county_fips
)

summary(model2)

# Model 3: Total tax revenue with population control
model3 <- feols(
  total_tax_revenue ~ installations + population |
    county_fips + year,
  data = final_panel,
  cluster = ~county_fips
)

summary(model3)

# Model 4: Property tax revenue with population control
model4 <- feols(
  property_tax_revenue ~ installations + population |
    county_fips + year,
  data = final_panel,
  cluster = ~county_fips
)

summary(model4)

# Compare regression results
etable(model1, model2, model3, model4)

# Model 5: Solar capacity and total tax revenue
model5 <- feols(
  total_tax_revenue ~ total_capacity_mw + population |
    county_fips + year,
  data = final_panel,
  cluster = ~county_fips
)

# Model 6: Solar capacity and property tax revenue
model6 <- feols(
  property_tax_revenue ~ total_capacity_mw + population |
    county_fips + year,
  data = final_panel,
  cluster = ~county_fips
)

# Compare all six regression models
etable(model1, model2, model3, model4, model5, model6)

View(etable(
  model1, model2, model3,
  model4, model5, model6,
  tex = FALSE
))

# Descriptive statistics

variables <- c(
  "installations",
  "total_capacity_mw",
  "population",
  "total_tax_revenue",
  "property_tax_revenue"
)

descriptive_stats <- final_panel[, lapply(
  .SD,
  function(x) c(
    Observations = sum(!is.na(x)),
    Mean = mean(x, na.rm = TRUE),
    SD = sd(x, na.rm = TRUE),
    Min = min(x, na.rm = TRUE),
    Median = median(x, na.rm = TRUE),
    Max = max(x, na.rm = TRUE)
  )
), .SDcols = variables]

descriptive_stats <- data.frame(
  Statistic = c(
    "Observations", "Mean", "SD",
    "Min", "Median", "Max"
  ),
  descriptive_stats
)

View(descriptive_stats)

# Logarithmic regression models

model7 <- feols(
  log(total_tax_revenue) ~
    log(installations) + log(population) |
    county_fips + year,
  data = final_panel,
  cluster = ~county_fips
)

model8 <- feols(
  log(property_tax_revenue) ~
    log(installations) + log(population) |
    county_fips + year,
  data = final_panel,
  cluster = ~county_fips
)

model9 <- feols(
  log(total_tax_revenue) ~
    log(total_capacity_mw) + log(population) |
    county_fips + year,
  data = final_panel,
  cluster = ~county_fips
)

model10 <- feols(
  log(property_tax_revenue) ~
    log(total_capacity_mw) + log(population) |
    county_fips + year,
  data = final_panel,
  cluster = ~county_fips
)

# Compare logarithmic regression results

etable(model7, model8, model9, model10)

# Examine largest solar installation observations

head(
  final_panel[order(-installations),
              .(county_fips, state, year,
                installations, population,
                total_tax_revenue)],
  10
)

# Examine largest solar capacity observations

head(
  final_panel[order(-total_capacity_mw),
              .(county_fips, state, year,
                total_capacity_mw, population,
                total_tax_revenue)],
  10
)

summary(model10)

# Robustness check excluding four large counties

large_counties <- c(
  "06073", "04013", "06065", "06037"
)

model11 <- feols(
  total_tax_revenue ~ installations + population |
    county_fips + year,
  data = final_panel[
    !county_fips %in% large_counties
  ],
  cluster = ~county_fips
)

model12 <- feols(
  property_tax_revenue ~ installations + population |
    county_fips + year,
  data = final_panel[
    !county_fips %in% large_counties
  ],
  cluster = ~county_fips
)

# Compare original and restricted models

etable(model3, model11, model4, model12)

# Install graphing package if needed
install.packages("ggplot2")

library(ggplot2)

# Total recorded solar installations by year
solar_trend <- final_panel[
  , .(total_installations = sum(installations)),
  by = year
]

graph1 <- ggplot(solar_trend,
       aes(x = year, y = total_installations)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue", size = 2) +
  labs(
    title = "Solar Installations Over Time",
    subtitle = "Matched County Observations, 2010-2023",
    x = "Year",
    y = "Number of Solar Installations"
  ) +
  
  scale_y_continuous(labels = scales::label_comma()) +
  theme_minimal()

# Average county tax revenue by year
tax_trend <- final_panel[
  , .(
    total_tax = mean(total_tax_revenue, na.rm = TRUE),
    property_tax = mean(property_tax_revenue, na.rm = TRUE)
  ),
  by = year
]

# Graph average county tax revenue
graph2 <- ggplot(tax_trend, aes(x = year)) +
  geom_line(aes(y = total_tax,
                color = "Total Tax Revenue"),
            linewidth = 1) +
  geom_line(aes(y = property_tax,
                color = "Property Tax Revenue"),
            linewidth = 1) +
  scale_color_manual(values = c(
    "Total Tax Revenue" = "steelblue",
    "Property Tax Revenue" = "darkorange"
  )) +
  scale_y_continuous(
    labels = scales::label_dollar(scale = 1e-6, suffix = "M")
  ) +
  labs(
    title = "Average County Tax Revenue Over Time",
    subtitle = "Matched County Observations, 2010-2023",
    x = "Year",
    y = "Average Tax Revenue",
    color = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

# Graph 3: Solar installations and total tax revenue

graph3 <- ggplot(final_panel,
                 aes(x = installations, y = total_tax_revenue)) +
  geom_point(color = "steelblue", alpha = 0.3, size = 1.5) +
  geom_smooth(method = "lm", color = "darkorange",
              se = TRUE) +
  scale_x_continuous(
    labels = scales::label_comma()
  ) +
  scale_y_continuous(
    labels = scales::label_dollar(scale = 1e-6, suffix = "M")
  ) +
  labs(
    title = "Solar Installations and County Tax Revenue",
    subtitle = "County-Year Observations, 2010-2023",
    x = "Number of Solar Installations",
    y = "Total Tax Revenue"
  ) +
  theme_minimal()

# Graph 4: Logarithmic relationship between solar
# installations and total tax revenue

graph4 <- ggplot(final_panel[
  installations > 0 & total_tax_revenue > 0
],
aes(x = installations, y = total_tax_revenue)) +
  geom_point(color = "steelblue", alpha = 0.3, size = 1.5) +
  geom_smooth(method = "lm", color = "darkorange",
              se = TRUE) +
  scale_x_log10(
    labels = scales::label_comma()
  ) +
  scale_y_log10(
    labels = scales::label_dollar(scale = 1e-6, suffix = "M")
  ) +
  labs(
    title = "Solar Installations and County Tax Revenue",
    subtitle = "Logarithmic Scale, 2010-2023",
    x = "Number of Solar Installations (Log Scale)",
    y = "Total Tax Revenue (Log Scale)"
  ) +
  theme_minimal()

# Graph 5: Regression coefficient comparison

# Extract regression coefficients and confidence intervals
get_coefficient <- function(model, outcome, sample) {
  ci <- confint(model, level = 0.95)
  
  data.frame(
    outcome = outcome,
    sample = sample,
    estimate = coef(model)["installations"],
    lower = ci["installations", 1],
    upper = ci["installations", 2]
  )
}

# Combine regression results
coefficient_data <- rbind(
  get_coefficient(model3, "Total Tax Revenue", "Original"),
  get_coefficient(model4, "Property Tax Revenue", "Original"),
  get_coefficient(model11, "Total Tax Revenue", "Restricted"),
  get_coefficient(model12, "Property Tax Revenue", "Restricted")
)

# Plot regression coefficients
graph5 <- ggplot(coefficient_data,
       aes(x = outcome, y = estimate, color = sample)) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "gray50") +
  geom_point(
    position = position_dodge(width = 0.4),
    size = 3
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    position = position_dodge(width = 0.4),
    width = 0.15
  ) +
  scale_color_manual(values = c(
    "Original" = "steelblue",
    "Restricted" = "darkorange"
  )) +
  scale_y_continuous(
    labels = scales::label_dollar()
  ) +
  labs(
    title = "Estimated Relationship Between Solar and Tax Revenue",
    subtitle = "County and Year Fixed Effects, 95% Confidence Intervals",
    x = NULL,
    y = "Estimated Revenue per Additional Installation",
    color = "Sample",
    caption = "Restricted sample excludes four large counties."
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

# Export all five graphs

dir.create("Tax_Revenue_Results", showWarnings = FALSE)

ggsave("Tax_Revenue_Results/01_solar_trends.png",
       plot = graph1, width = 10, height = 6, dpi = 300)

ggsave("Tax_Revenue_Results/02_tax_revenue_trends.png",
       plot = graph2, width = 10, height = 6, dpi = 300)

ggsave("Tax_Revenue_Results/03_solar_tax_scatterplot.png",
       plot = graph3, width = 10, height = 6, dpi = 300)

ggsave("Tax_Revenue_Results/04_log_scatterplot.png",
       plot = graph4, width = 10, height = 6, dpi = 300)

ggsave("Tax_Revenue_Results/05_coefficient_comparison.png",
       plot = graph5, width = 10, height = 6, dpi = 300)

# Verify that all five graphs were saved
list.files("Tax_Revenue_Results")

# Open the results folder
shell.exec(normalizePath("Tax_Revenue_Results"))

# Export descriptive statistics
write.csv(
  descriptive_stats,
  "Tax_Revenue_Results/descriptive_statistics.csv",
  row.names = FALSE
)

# Export all 12 regression models
regression_results <- etable(
  model1, model2, model3, model4,
  model5, model6, model7, model8,
  model9, model10, model11, model12,
  tex = FALSE
)

write.csv(
  regression_results,
  "Tax_Revenue_Results/regression_results.csv",
  row.names = TRUE
)

# Export final merged dataset
write.csv(
  final_panel,
  "Tax_Revenue_Results/final_solar_tax_dataset.csv",
  row.names = FALSE
)

# Verify all exported files
list.files("Tax_Revenue_Results")

# Open results folder
shell.exec(normalizePath("Tax_Revenue_Results"))
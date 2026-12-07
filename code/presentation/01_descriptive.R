source("code/presentation/common.R")
vars <- c("installations", "total_capacity_mw", "total_employment",
          "construction_employment", "electrical_employment", "population",
          "nursing_employment")
labels <- c("Installations (count)", "Capacity added (MW)", "Total employment",
            "Construction employment", "Electrical contractors", "Population",
            "Nursing / residential care")
stats <- do.call(rbind, lapply(seq_along(vars), function(i) {
  x <- panel[[vars[i]]]
  data.frame(variable = vars[i], label = labels[i], n = sum(!is.na(x)),
             mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE),
             median = median(x, na.rm = TRUE), p95 = unname(quantile(x, .95, na.rm = TRUE)),
             missing = sum(is.na(x)), missing_pct = 100 * mean(is.na(x)))
}))
csv_write(stats, "descriptive_statistics.csv")
rows <- vapply(seq_len(nrow(stats)), function(i) {
  d <- if (stats$variable[i] == "total_capacity_mw") 2 else 0
  paste0(paste(c(stats$label[i], num(stats$n[i]), num(stats$mean[i], d),
                 num(stats$sd[i], d), num(stats$median[i], d)), collapse = " & "), " \\\\")
}, character(1))
tex_write(c("\\begin{tabular}{lrrrr}", "\\toprule",
            "County-year measure & $N$ & Mean & SD & Median \\\\", "\\midrule", rows,
            "\\bottomrule", "\\end{tabular}"), "descriptive_statistics.tex")

county_years <- table(panel$county_fips)
balanced_ids <- names(county_years[county_years == 14])
annual <- do.call(rbind, lapply(sort(unique(panel$year)), function(y) {
  d <- panel[panel$year == y, ]; b <- d[d$county_fips %in% balanced_ids, ]
  data.frame(year = y, counties = nrow(d), installations = sum(d$installations),
             capacity_mw = sum(d$total_capacity_mw),
             balanced_counties = nrow(b), balanced_installations = sum(b$installations),
             balanced_capacity_mw = sum(b$total_capacity_mw))
}))
csv_write(annual, "annual_solar_coverage.csv")
states <- do.call(rbind, lapply(sort(unique(panel$state)), function(s) {
  d <- panel[panel$state == s, ]
  data.frame(state = s, counties = length(unique(d$county_fips)), county_years = nrow(d),
             installations = sum(d$installations), capacity_mw = sum(d$total_capacity_mw))
}))
states$installation_share_pct <- 100 * states$installations / sum(states$installations)
csv_write(states, "state_coverage.csv")
csv_write(data.frame(years_observed = as.integer(names(table(county_years))),
                     counties = as.integer(table(county_years))), "panel_balance.csv")

missing <- stats[stats$variable %in% c(names(outcome_labels), "population"), ]
tex_write(c("\\begin{tabular}{lrrr}", "\\toprule",
            "Measure & Available & Missing & Missing (\\%) \\\\", "\\midrule",
            vapply(seq_len(nrow(missing)), function(i) paste0(paste(c(missing$label[i],
                   num(missing$n[i]), num(missing$missing[i]), num(missing$missing_pct[i], 1)),
                   collapse = " & "), " \\\\"), character(1)),
            "\\bottomrule", "\\end{tabular}"), "missingness.tex")

macros <- c(SampleRows = num(nrow(panel)), SampleCounties = num(length(county_years)),
            SampleStates = num(length(setdiff(unique(panel$state), "DC"))),
            BalancedCounties = num(length(balanced_ids)),
            MinAnnualCounties = num(min(annual$counties)), MaxAnnualCounties = num(max(annual$counties)),
            CaliforniaShare = num(states$installation_share_pct[states$state == "CA"], 1))
tex_write(paste0("\\newcommand{\\", names(macros), "}{", macros, "}"), "sample_macros.tex")
writeLines(c("Descriptives use the supplied merged panel, with no new filters or imputation.",
             "Solar measures are annual flows among observed county-years, not installed stocks.",
             "The balanced subset contains counties present in every year, 2010-2023.",
             paste("Input MD5:", unname(tools::md5sum(input_file)))),
           file.path(table_dir, "data_provenance.txt"))
print(stats)
print(annual)

source("code/presentation/common.R")
if (!requireNamespace("fixest", quietly = TRUE)) {
  stop("Install fixest first. See slides/README.md. No regression placeholders are silently substituted.")
}
library(fixest)
setFixest_nthreads(1)
# Reproduce Parts 4, 7 and 9 of the original script using the final supplied panel.
# These are the original unweighted level specifications, not new robustness tests.
# Make the package's standard small-sample correction explicit for reproducibility.
correction <- ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE,
                  G.df = "min", t.df = "min", K.exact = FALSE)
specs <- rbind(expand.grid(group = c("baseline", "population"),
                           outcome = names(outcome_labels)[1:3],
                           solar = c("installations", "total_capacity_mw"),
                           stringsAsFactors = FALSE),
               expand.grid(group = "placebo", outcome = "nursing_employment",
                           solar = c("installations", "total_capacity_mw"),
                           stringsAsFactors = FALSE))
models <- list(); terms <- list(); samples <- list()
for (i in seq_len(nrow(specs))) {
  s <- specs[i, ]; controls <- if (s$group == "baseline") "" else " + population"
  f <- as.formula(paste0(s$outcome, " ~ ", s$solar, controls, " | county_fips + year"))
  id <- paste(s$group, s$outcome, s$solar, sep = "__")
  m <- feols(f, data = panel, cluster = ~county_fips, ssc = correction,
             fixef.rm = "perfect_fit", notes = FALSE)
  models[[id]] <- m
  ct <- coeftable(m); ci <- confint(m)
  r <- data.frame(model = id, group = s$group, outcome = s$outcome, solar = s$solar,
                  term = rownames(ct), estimate = ct[, 1], std_error = ct[, 2],
                  statistic = ct[, 3], p_value = ct[, 4],
                  conf_low = ci[, 1], conf_high = ci[, 2], row.names = NULL)
  r$n <- nobs(m); r$clusters <- unname(m$fixef_sizes["county_fips"])
  r$r2 <- as.numeric(fitstat(m, "r2")[[1]])
  r$within_r2 <- as.numeric(fitstat(m, "wr2")[[1]])
  terms[[i]] <- r
  fields <- c(s$outcome, s$solar, if (s$group != "baseline") "population")
  complete <- sum(complete.cases(panel[fields]))
  samples[[i]] <- data.frame(model = id, group = s$group, outcome = s$outcome, solar = s$solar,
                             input_rows = nrow(panel), complete_rows = complete,
                             estimation_rows = nobs(m), removed_fixed_effect_rows = complete - nobs(m),
                             county_clusters = r$clusters[1])
}
results <- do.call(rbind, terms)
csv_write(results, "regression_coefficients.csv")
csv_write(do.call(rbind, samples), "regression_samples.csv")
solar_results <- results[results$term == results$solar, ]
solar_results$display_multiplier <- ifelse(solar_results$solar == "installations", 100, 1)
for (k in c("estimate", "std_error", "conf_low", "conf_high")) {
  solar_results[[paste0("display_", k)]] <- solar_results[[k]] * solar_results$display_multiplier
}
csv_write(solar_results, "solar_coefficients_display.csv")

stars <- function(p) ifelse(p < .01, "^{***}", ifelse(p < .05, "^{**}", ifelse(p < .1, "^{*}", "")))
cell <- function(r, field = "estimate", mult = 1, significant = FALSE, digits = 2) {
  value <- num(r[[field]] * mult, digits)
  if (significant) paste0("$", value, stars(r$p_value), "$") else value
}
compact <- function(group, outcomes, filename) {
  lines <- c("\\begin{tabular}{lrr}", "\\toprule",
             "Outcome & Per 100 installations & Per MW added \\\\", "\\midrule")
  for (y in outcomes) {
    a <- solar_results[solar_results$group == group & solar_results$outcome == y & solar_results$solar == "installations", ]
    b <- solar_results[solar_results$group == group & solar_results$outcome == y & solar_results$solar == "total_capacity_mw", ]
    lines <- c(lines, paste0(outcome_labels[y], " & ", cell(a, mult = 100, significant = TRUE), " & ", cell(b, significant = TRUE), " \\\\"),
               paste0(" & (", cell(a, "std_error", 100), ") & (", cell(b, "std_error"), ") \\\\"),
               paste0("\\scriptsize $N$ / counties & \\scriptsize ", num(a$n), " / ", num(a$clusters),
                      " & \\scriptsize ", num(b$n), " / ", num(b$clusters), " \\\\ [3pt]"))
  }
  tex_write(c(lines, "\\bottomrule", "\\end{tabular}"), filename)
}
compact("baseline", names(outcome_labels)[1:3], "baseline_main.tex")
compact("population", names(outcome_labels)[1:3], "population_main.tex")
compact("placebo", "nursing_employment", "placebo_main.tex")

# Full coefficient tables for Q&A: four specifications per employment outcome.
for (y in names(outcome_labels)[1:3]) {
  ids <- paste(rep(c("baseline", "population"), each = 2), y,
               rep(c("installations", "total_capacity_mw"), 2), sep = "__")
  lines <- c("\\begin{tabular}{lrrrr}", "\\toprule",
             " & \\multicolumn{2}{c}{Baseline} & \\multicolumn{2}{c}{Population control} \\\\",
             " & Installations & MW & Installations & MW \\\\", "\\midrule")
  for (term in c("installations", "total_capacity_mw", "population")) {
    vals <- ses <- character(4)
    for (j in seq_along(ids)) {
      r <- results[results$model == ids[j] & results$term == term, ]
      precision <- if (term == "population") 3 else 2
      vals[j] <- if (nrow(r)) cell(r, significant = TRUE, digits = precision) else "--"
      ses[j] <- if (nrow(r)) paste0("(", cell(r, "std_error", digits = precision), ")") else ""
    }
    label <- c(installations = "Installations (one)", total_capacity_mw = "Capacity (MW)", population = "Population")[term]
    lines <- c(lines, paste0(label, " & ", paste(vals, collapse = " & "), " \\\\"),
               paste0(" & ", paste(ses, collapse = " & "), " \\\\") )
  }
  lines <- c(lines, "\\midrule")
  for (key in c("n", "clusters", "r2", "within_r2")) {
    vals <- vapply(ids, function(id) num(results[results$model == id, key][1], if (key %in% c("r2", "within_r2")) 3 else 0), character(1))
    label <- c(n = "Observations", clusters = "Counties", r2 = "$R^2$", within_r2 = "Within $R^2$")[key]
    lines <- c(lines, paste0(label, " & ", paste(vals, collapse = " & "), " \\\\") )
  }
  tex_write(c(lines, "County and year FE & Yes & Yes & Yes & Yes \\\\",
              "\\bottomrule", "\\end{tabular}"), paste0("full_", y, ".tex"))
}
# Persist models only in ignored build folder, while keeping transparent CSV/TeX outputs.
dir.create("slides/build", showWarnings = FALSE)
saveRDS(models, "slides/build/employment_models.rds")
writeLines(c(paste("fixest version:", packageVersion("fixest")),
             paste("Input MD5:", unname(tools::md5sum(input_file))),
             "Source specifications: original R script Parts 4, 7 and 9.",
             "Unweighted OLS; county and year FE; county-clustered standard errors.",
             "Missing outcome/control observations omitted separately per model.",
             "Singleton fixed-effect groups removed by fixest (perfect_fit default).",
             "Main tables rescale installation coefficients to 100 installations.",
             "Tax-revenue analysis is pending and is not estimated by these scripts.",
             trimws(capture.output(sessionInfo()), which = "right")), file.path(table_dir, "regression_provenance.txt"))
print(solar_results[c("group", "outcome", "solar", "display_estimate", "display_std_error", "p_value", "n", "clusters")], row.names = FALSE)

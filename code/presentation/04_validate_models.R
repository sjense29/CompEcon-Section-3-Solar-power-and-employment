# Compare presentation results with the actual model expressions in the original.
# Do not source that file: its other expressions download data and overwrite files.
source("code/presentation/common.R")
library(fixest)
setFixest_nthreads(1)
original <- parse("Solar_Employment_Full_Project.R")
assignments <- c(models = "baseline", models_population = "population",
                 placebo_models = "placebo")
env <- new.env(parent = globalenv())
env$final_panel <- panel
env$controlled_panel <- panel
reproduced <- readRDS("slides/build/employment_models.rds")
checked <- 0L
for (name in names(assignments)) {
  selected <- Filter(function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                       identical(e[[2]], as.name(name)), as.list(original))
  stopifnot(length(selected) == 1L)
  eval(selected[[1]], envir = env)
  original_models <- as.list(env[[name]])
  for (m in original_models) {
    y <- as.character(formula(m)[[2]])
    x <- setdiff(names(coef(m)), "population")
    stopifnot(length(x) == 1L)
    id <- paste(assignments[[name]], y, x, sep = "__")
    n <- reproduced[[id]]
    stopifnot(!is.null(n), nobs(m) == nobs(n),
              isTRUE(all.equal(coef(m), coef(n), tolerance = 1e-10)),
              isTRUE(all.equal(vcov(m), vcov(n), tolerance = 1e-10, check.attributes = FALSE)),
              isTRUE(all.equal(coeftable(m), coeftable(n), tolerance = 1e-10, check.attributes = FALSE)),
              identical(attr(vcov(m), "df.t"), attr(vcov(n), "df.t")))
    checked <- checked + 1L
  }
}
stopifnot(checked == 14L)
message("Verified all 14 employment models against the original expressions: coefficients, covariance matrices, and sample sizes agree.")

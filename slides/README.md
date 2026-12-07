# Solar installations, employment, and county tax revenue

The presentation has 16 main slides, including the title and references, plus 11 appendix slides for Q&A. Main-slide notes contain a rehearsal schedule totaling 20 minutes. Appendix slides are optional material for a 10-minute discussion. The tax-revenue analysis is explicitly unfinished.

## Build from the repository root

Requirements: R, the `fixest` package, and a LaTeX distribution containing Beamer, `booktabs`, and `latexmk`. The graphics use base R. The build does not download or refresh the data.

If `fixest` is unavailable, install it into an ignored local library:

```sh
mkdir -p .r-library
Rscript --vanilla -e 'install.packages("fixest", lib=".r-library", repos="https://cloud.r-project.org")'
```

Then run:

```sh
bash code/presentation/build.sh
```

Open `slides/solar_employment.pdf`. Edit slide text and speaker notes in `slides/presentation.tex`. Beamer notes are hidden in the audience PDF. The `Time:` cue in each main-slide note gives the rehearsal allocation, including 20 seconds for the references slide.

## Inputs and outputs

The only numerical input is `Full_Employment_Dataset.csv` at the repository root. The existing `Solar_Employment_Full_Project.R` provides the model specifications and provenance. Both original files remain unchanged and are checked by SHA-256 before and after the build. The original pipeline is never sourced because it would prompt for input, download data, and write files.

| File | Purpose |
| --- | --- |
| `code/presentation/common.R` | Read the final panel, validate keys and units, and define shared output helpers |
| `code/presentation/01_descriptive.R` | Summary statistics, annual trends, balanced-subset and state coverage, missingness, and slide macros |
| `code/presentation/02_regressions.R` | Reproduce the 14 original employment specifications and export full-precision coefficients, uncertainty, samples, and TeX tables |
| `code/presentation/03_figures.R` | Create four vector PDF figures from the generated CSV summaries and estimates |
| `code/presentation/04_validate_models.R` | Compare coefficients, covariance matrices, and sample sizes with the model expressions read directly from the original script |
| `code/presentation/build.sh` | Run all scripts, compile the deck, and verify input checksums |
| `slides/tables/` | Generated CSV evidence, TeX tables, data provenance, and R session information |
| `slides/figures/` | Generated solar trends, sample coverage, state shares, and coefficient comparison |
| `slides/solar_employment.pdf` | Compiled presentation for delivery |
| `slides/build/` | Ignored LaTeX intermediates, fitted model objects, and verification files |

Generated figure PDFs and table CSV/TeX files are reproducible project outputs. `slides/build/`, `slides/preview/`, and `.r-library/` are ignored. The original professor files under `references/` are also ignored, including the supplied `references/slide.pdf`. None of the professor's original PDFs or template sources is needed to rebuild this deck.

## Statistical conventions

- The baseline models use three employment outcomes and two separate annual solar measures. The population-controlled models add population. Two nursing-placebo models also include population.
- Every model is unweighted OLS in levels with county and year fixed effects and county-clustered standard errors. The scripts make the standard `fixest` small-sample correction explicit and record the installed package version.
- Outcomes and controls are omitted when missing, separately by model. `fixest` removes singleton fixed-effect groups under its default `perfect_fit` behavior. `regression_samples.csv` reports complete rows, estimation rows, and removed rows.
- Main tables multiply installation coefficients and standard errors by 100. Appendix tables report coefficients per one installation. MW coefficients are always per one MW DC added that year. The exposures are annual flows, not cumulative capacity stocks.
- Coefficients are associations. The positive nursing-placebo result is reported, not treated as validation of a causal claim. Changes between baseline and population-controlled results also reflect changes in sample composition.
- The trend figure labels both the full observed panel and the 209 counties present in all 14 years. Neither series is presented as a national total. Summary statistics use available observations for each variable.
- Tax revenue, same-sample comparisons, lags, county trends, state-year effects, and exclusion checks are unfinished. They are marked pending or proposed, with no fabricated estimates.

If a different dataset is supplied later, regenerate all exhibits and review the narrative as well as the computed numbers. The current prose interprets this supplied dataset; automated graphs alone cannot validate new conclusions.

## Style and source provenance

The deck adapts the professor's Beamer source at:

https://github.com/manab-prakash/template_project/blob/183554e375509ed8ce5072daac1edd29dd873318/slides/slide_example.tex

It retains 11-point, 16:9 Boadilla, removes navigation icons, and uses a simple slide counter. The supplied example talk informs the navy headings (`#1F3A5F`), Computer Modern Sans type, sparse layouts, equation explanations, booktabs tables, and separate backup numbering. The original PDF includes overlays; this deck uses one PDF page per main slide to keep rehearsal timing and navigation straightforward. Original copied references remain local and are excluded from Git by the repository ignore rules.

Data provenance follows the original script: Berkeley Lab solar records, BLS QCEW annual county/industry employment, and BEA CAINC1 population. Source edition and download dates are not recorded for the supplied dataset. The original solar input and intermediate panels are absent. Documentation links in the slides identify the sources but do not establish the exact vintage of the supplied data.

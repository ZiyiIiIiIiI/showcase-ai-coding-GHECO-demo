# Z-TRIAL cost-utility model

> All data and sources are fictional, except the general-population EQ-5D-3L values from the NICE DSU, used to adjust utilities for age.

A cohort state-transition model comparing the new-treatment strategy with the standard-care strategy for progressive disease Z, built from the handover pack in `handover/`. Every modelling choice and its reason is in [`docs/modelling-decisions.md`](docs/modelling-decisions.md), and the names used in code and outputs are defined in [`GLOSSARY.md`](GLOSSARY.md).

## About this repository

This repository is the worked example for a talk on coding with an AI agent. It follows one piece of work from start to finish: a cost-utility model built from an inherited handover pack. The model, tests, analyses and report were written with Claude Code, working from GitHub issues, one pull request per issue.

To follow the work in order:

1. [`handover/`](handover/): the handover pack as received.
2. Issue [#1](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/issues/1): the questions for the PI, ranked by how much each moves the ICER, and the PI's answers. It stays open because two answers will come after the steering committee meets.
3. [`docs/modelling-decisions.md`](docs/modelling-decisions.md) and [`docs/adr/`](docs/adr/): each modelling choice and its reason.
4. Issue [#2](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/issues/2): the spec, split into issues #3 to #9, with #15 and #16 following from the PI's answers.
5. The [merged pull requests](https://github.com/ZiyiIiIiIiI/showcase-ai-coding-GHECO-demo/pulls?q=is%3Apr+is%3Amerged), one per issue: what changed, the test evidence and the risk of merging each.
6. [The report to the steering committee](https://ziyiiiiiiii.github.io/showcase-ai-coding-GHECO-demo/report/z-trial-cua.html), rendered from `report/z-trial-cua.qmd`. Its orange "To write" boxes are left on purpose. The framing and wording for the committee need human judgement, so the report has every table and figure, and each box lists the numbers to draw on, but not the text.
7. [`CLAUDE.md`](CLAUDE.md) and [`docs/agents/`](docs/agents/): how the agent is set up to use the issue tracker, the triage labels and the glossary.

## Running the model

Open the project folder in Positron, or open `z-trial-cua.Rproj` in RStudio. renv activates itself when R starts in the project folder. Then, in the R console:

```r
renv::restore()                        # install the locked package versions (first time only)
testthat::test_dir("tests/testthat")   # run the test suite
source("analysis/run-model.R")         # run the analysis and write tables and figures to output/
```

From a terminal in the project folder, the same steps are `Rscript -e "renv::restore()"`, `Rscript -e "testthat::test_dir('tests/testthat')"` and `Rscript analysis/run-model.R`. The PSA runs the model 5,000 times, so the analysis takes a few minutes, and so does the test suite, which runs the PSA once.

`renv::restore()` installs the locked versions from a dated snapshot of CRAN on Posit Package Manager, which keeps prebuilt Windows and macOS packages for them. With an R version other than the one in `renv.lock`, some packages may need building from source, which needs Rtools on Windows or the Xcode command line tools on macOS.

## Layout

- `R/`: the model's functions. `run_model()` in `R/model.R` is the model run: it returns the cohort trace, the totals for each strategy and the incremental results. `default_settings()` beside it lists its settings (treatment-effect application, discontinuation pattern, cycle length, horizon, discount rates for costs and for QALYs, and the cost-effectiveness thresholds). `load_parameters()` in `R/parameters.R` builds its parameter set, with the distribution definitions for the PSA. `run_psa()` in `R/psa.R` runs the PSA: it draws each run's values of the sampled parameters, runs the model with them and returns both; `acceptability_curve()` beside it gives the probability that each strategy is cost-effective at each threshold. `threshold_search()` in `R/analyses.R` finds the value of one parameter at which the ICER equals a threshold, or reports that there is no crossing; `scenario_settings()` beside it defines the scenarios. `weibull_check_table()` in `R/weibull-check.R` compares the Z-COHORT Weibull with the Z-TRIAL control-arm Kaplan–Meier estimates.
- `data/parameters.csv`: the parameter table, written by hand from the handover pack.
- `data/nice-dsu-eq-5d-3l-by-age-and-sex.xls`: the general-population EQ-5D-3L by age and sex used to adjust utilities for age, as published by the NICE DSU (Hernández Alava et al., 2022). Kept unchanged.
- `data/z-trial-control-arm-km.csv`: the Kaplan–Meier estimates of time to progression in the Z-TRIAL control arm, transcribed from the PI's reply on #1 (question 4, in `handover/replies/pi-reply.md`). Used only to check the Weibull.
- `tests/testthat/`: the test suite.
- `analysis/run-model.R`: runs the analyses and writes to `output/`:
  - `cohort-trace.png` and `cohort-trace.csv`: the cohort trace of each strategy;
  - `weibull-check.png` and `weibull-check.csv`: the Z-COHORT Weibull against the Z-TRIAL control-arm Kaplan–Meier estimates, with the difference at each time point and whether the Weibull lies inside the 95% CI;
  - `base-case.csv`: the deterministic base case. Its `depends_on_placeholder` column names each placeholder that a result rests on, with its value. So does the same column in the next two tables;
  - `scenarios.csv`: the base case beside the ITT application and year-1-only discontinuation scenarios, with each strategy's costs and QALYs, the increments, the ICER, the net monetary benefit and the change in the ICER from the base case;
  - `threshold-analyses.csv`: the Sicker utility decrement and the annual monitoring cost at which the ICER reaches £25,000 and £35,000 per QALY. Its `result` column reads "no crossing" when the ICER does not reach the threshold within the search range, and the ICER at each end of the range shows how far the parameter moves it;
  - `psa-runs.csv`: each of the 5,000 PSA runs, with its sampled values and its costs, life years, QALYs, increments and net monetary benefit;
  - `psa-summary.csv`: the mean of each PSA result with its 2.5th and 97.5th percentiles, the ICER of the means and the probability that the new-treatment strategy is cost-effective at £25,000 and £35,000 per QALY. The PSA holds both placeholders at their values, so every result rests on them; this table has no `depends_on_placeholder` column, because tracing it would mean running the PSA again for each placeholder;
  - `cost-effectiveness-plane.png`: each PSA run's incremental QALYs and costs, with their mean and the two thresholds;
  - `acceptability-curve.png` and `acceptability-curve.csv`: the probability that each strategy is cost-effective, from £0 to £50,000 per QALY in £500 steps. The figure shows the new-treatment strategy;
  - `psa-convergence.png`: the running mean of the incremental net monetary benefit at £25,000 and £35,000 per QALY over the PSA runs.
- `report/z-trial-cua.qmd`: the steering-committee report. It reads every number and figure from `output/` and the parameter table, so run `analysis/run-model.R` first; it stops if `output/` was written with other placeholder values than the parameter table holds now. Render it with the Quarto bundled in Positron (open the file and use Preview), which is not on PATH. `report/helpers.R` holds its number formats, the marks for results that rest on a placeholder, and its tables. `report/z-trial-cua.html` is the rendered report, kept in the repository so that it can be read without R, and published on [GitHub Pages](https://ziyiiiiiiii.github.io/showcase-ai-coding-GHECO-demo/report/z-trial-cua.html) from `main`; render it again after any change to `output/` or the report.
- `handover/`: the handover pack as received. Never edited.

## The parameter table

`data/parameters.csv` has one row per parameter:

| Column | Content |
|---|---|
| `name` | The name used in code |
| `value` | The point estimate used in the deterministic run. Must be a number, except in rows whose unit is `name` (the progression baseline and the discontinuation hazard), which name the function to use, and the row whose unit is `file` (the general-population utility), which names the file in `data/` its values are read from |
| `unit` | Unit of `value`, `name` or `file` |
| `distribution` | How the parameter is sampled in the PSA: `fixed`, `beta`, `gamma`, `lognormal` or `bivariate_lognormal` (its log is sampled from a bivariate normal together with its partner's, using the correlation row). The pairs sampled together, and the row holding each pair's correlation, are listed in `jointly_sampled_parameters` in `R/parameters.R`; the correlation goes into the pair's distribution definition, not the point values |
| `dist_param_1`, `dist_param_2` | For `beta`: the two shape parameters (for a proportion, the number of patients with and without the event; for a utility, matched to its mean and SE). For `gamma`: the mean and SE, to which the PSA matches the shape and scale. For `lognormal` and `bivariate_lognormal`: the mean and SE on the log scale. Blank for `fixed` |
| `source` | Where the value comes from |
| `notes` | How the value was derived, and anything a reader needs to use it correctly |
| `placeholder` | `TRUE` if the value is a working assumption with no source yet |

The life table is not in this file: `load_parameters()` reads it directly from `handover/parameters.xlsx`.

## Licence

MIT: see [`LICENSE`](LICENSE). The licence does not cover `data/nice-dsu-eq-5d-3l-by-age-and-sex.xls`, which is the NICE DSU's file, kept unchanged.

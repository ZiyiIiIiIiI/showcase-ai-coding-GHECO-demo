# Runs the Z-TRIAL cost-utility model and writes its tables and figures to output/.
#
# Run from the project root, either in the console with
#   source("analysis/run-model.R")
# or in a terminal with
#   Rscript analysis/run-model.R

if (!file.exists("data/parameters.csv")) {
  stop("Run this script from the project root (the folder that contains data/ and R/).")
}

for (model_file in list.files("R", pattern = "[.]R$", full.names = TRUE)) {
  source(model_file)
}

params <- load_parameters()
settings <- default_settings()
placeholders <- read_placeholders()
results <- run_model(params, settings)

dir.create("output", showWarnings = FALSE)

# Cohort trace: the figure, and its data as a table
readr::write_csv(results$trace, "output/cohort-trace.csv")
ggplot2::ggsave(
  "output/cohort-trace.png",
  plot_cohort_trace(results$trace),
  width = 8, height = 5, dpi = 150,
  device = ragg::agg_png   # the same anti-aliased output on every platform
)
message("Wrote output/cohort-trace.png and output/cohort-trace.csv")

# Weibull check: the Z-COHORT Weibull against the Z-TRIAL control-arm
# Kaplan–Meier estimates (decisions record, section 3.1). A visual check only:
# no parameter or result depends on it.
control_arm_km <- read_control_arm_km()
weibull_check <- weibull_check_table(control_arm_km, params)
readr::write_csv(weibull_check, "output/weibull-check.csv", na = "")
ggplot2::ggsave(
  "output/weibull-check.png",
  plot_weibull_check(control_arm_km, params),
  width = 8, height = 5, dpi = 150,
  device = ragg::agg_png
)
message("\nWeibull check. Proportions not yet progressed; the CI is not reported at year 0.")
print_rounded_table(weibull_check, names(weibull_check))
message("Wrote output/weibull-check.png and output/weibull-check.csv")

# Base case: deterministic results at the point estimates, with each result
# that rests on a placeholder labelled with it
base_case <- base_case_table(params, settings, placeholders)
readr::write_csv(base_case, "output/base-case.csv", na = "")
message("\nBase case. Results with an entry under depends_on_placeholder rest on a value with no source yet.")
print_results_table(base_case)
message("Wrote output/base-case.csv")

# Scenarios: the base case beside each scenario, each a model run with one
# setting changed
scenarios <- scenarios_table(params, settings, placeholders)
readr::write_csv(scenarios, "output/scenarios.csv", na = "")
message("\nScenarios. Costs and QALYs are discounted; ICERs are in GBP per QALY gained.")
print_rounded_table(scenarios, c(
  "description", "incremental_cost", "incremental_qalys", "icer", "icer_change_from_base_case",
  net_monetary_benefit_column(settings$cost_effectiveness_thresholds)
))
message("Wrote output/scenarios.csv")

# Threshold analyses, at each cost-effectiveness threshold (decisions record,
# section 8):
# - the Sicker utility decrement, from 0 up to the Sick utility (0.74), where
#   Sicker utility reaches 0;
# - the annual monitoring cost, from GBP 0 up to GBP 10,000 a year, above the
#   acquisition cost of the new treatment itself. The check below stops the
#   run if that is not wide enough to bracket every threshold.
monitoring_cost_bound <- 10000
threshold_searches <- list(
  sicker_utility_decrement = c(0, params$utility_sick),
  cost_new_treatment_monitoring = c(0, monitoring_cost_bound)
)
threshold_analyses <- threshold_analyses_table(params, settings, threshold_searches, placeholders)

# Monitoring costs only add costs, so at the upper bound the ICER must be
# above every threshold. If it is not, a crossing could lie beyond the bound.
# Reading the ICER this way assumes the new treatment gains QALYs, as it does
# in every analysis here; with a QALY loss, a higher ICER would be better.
monitoring_searches <- threshold_analyses[threshold_analyses$parameter == "cost_new_treatment_monitoring", ]
if (any(monitoring_searches$icer_at_search_to < monitoring_searches$threshold)) {
  stop("At a monitoring cost of GBP ", format(monitoring_cost_bound, big.mark = ","),
       " a year the ICER is still below a threshold: raise monitoring_cost_bound.")
}

readr::write_csv(threshold_analyses, "output/threshold-analyses.csv", na = "")
message("\nThreshold analyses. 'no crossing' means the ICER does not reach the threshold anywhere in the search range;",
        "\nthe ICER at each end of the range shows how far the parameter moves it.")
print_rounded_table(threshold_analyses, c(
  "parameter", "threshold", "search_from", "search_to", "result", "icer_at_search_from", "icer_at_search_to"
))
message("Wrote output/threshold-analyses.csv")

# PSA: 5,000 runs with a fixed seed, the defaults of run_psa() (decisions
# record, section 7). Each run samples the parameters that have a distribution
# and holds every other parameter at its point value, the placeholders
# included.
message("\nRunning the PSA: 5,000 model runs, which takes a few minutes.")
psa <- run_psa(params, settings)
readr::write_csv(psa, "output/psa-runs.csv")

thresholds <- settings$cost_effectiveness_thresholds
psa_summary <- psa_summary_table(psa, settings)
readr::write_csv(psa_summary, "output/psa-summary.csv", na = "")

# The acceptability curve from GBP 0 to GBP 50,000 per QALY in GBP 500 steps
acceptability <- acceptability_curve(psa, seq(0, 50000, by = 500))
readr::write_csv(acceptability, "output/acceptability-curve.csv")

ggplot2::ggsave(
  "output/cost-effectiveness-plane.png",
  plot_cost_effectiveness_plane(psa, thresholds),
  width = 8, height = 5, dpi = 150,
  device = ragg::agg_png
)
ggplot2::ggsave(
  "output/acceptability-curve.png",
  plot_acceptability_curve(acceptability, thresholds),
  width = 8, height = 5, dpi = 150,
  device = ragg::agg_png
)
ggplot2::ggsave(
  "output/psa-convergence.png",
  plot_psa_convergence(psa, thresholds),
  width = 8, height = 6, dpi = 150,
  device = ragg::agg_png
)

message(
  "\nPSA summary, over ", format(nrow(psa), big.mark = ","), " runs. Means, with 2.5th and 97.5th percentiles.",
  "\nThe PSA holds the placeholders at their values (",
  paste0(placeholders, " = ", vapply(params[placeholders], format, character(1)), collapse = "; "),
  "), so every result rests on them, as in the base case."
)
print_rounded_table(psa_summary, c("description", "mean", "lower_95", "upper_95"))
message(
  "Wrote output/psa-runs.csv, output/psa-summary.csv, output/acceptability-curve.csv,",
  "\noutput/cost-effectiveness-plane.png, output/acceptability-curve.png and output/psa-convergence.png"
)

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

# Base case: deterministic results at the point estimates, with each result
# that rests on a placeholder labelled with it
base_case <- base_case_table(params, settings, read_placeholders())
readr::write_csv(base_case, "output/base-case.csv", na = "")
message("\nBase case. Results with an entry under depends_on_placeholder rest on a value with no source yet.")
print_results_table(base_case)
message("Wrote output/base-case.csv")

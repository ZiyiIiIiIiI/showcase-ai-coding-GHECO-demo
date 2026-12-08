# Shared by the tests of the model run. Loaded automatically by testthat before
# the tests run.

state_columns <- c("sick_on_new_treatment", "sick_off_new_treatment", "sicker", "dead")

standard_care_trace <- function(results) {
  results$trace[results$trace$strategy == "standard_care", ]
}

new_treatment_trace <- function(results) {
  results$trace[results$trace$strategy == "new_treatment", ]
}

# The cohort trace and the totals of one strategy, named "new_treatment" or
# "standard_care".
trace_for <- function(results, strategy) {
  results$trace[results$trace$strategy == strategy, ]
}

totals_for <- function(results, strategy) {
  totals <- results$totals[results$totals$strategy == strategy, ]
  testthat::expect_equal(nrow(totals), 1)
  totals
}

# The default settings with some changed, as in
# settings_with(treatment_effect_application = "itt").
settings_with <- function(...) {
  modifyList(default_settings(), list(...))
}

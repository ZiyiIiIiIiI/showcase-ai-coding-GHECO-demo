# Tables written by the analysis script. These are checked by reviewing the
# tables they write, not by unit tests.

table_value_columns <- c("new_treatment_strategy", "standard_care_strategy", "incremental")

#' Base-case results table
#'
#' Runs the model and lays out its results, one row per result, with a column
#' for each strategy and one for the increment (new-treatment strategy minus
#' standard-care strategy). The ICER and net monetary benefit are incremental
#' only.
#'
#' `depends_on_placeholder` names, with its value, each placeholder that a
#' result rests on. It is found by changing each placeholder in turn and seeing
#' which results move, so it stays right when a placeholder is replaced or
#' added. `placeholders` is the names of the placeholder parameters, as
#' `read_placeholders()` gives them.
base_case_table <- function(params, settings, placeholders) {
  base_case <- results_table(run_model(params, settings), settings)

  moved_by_placeholder <- vapply(placeholders, function(name) {
    value <- params[[name]]
    if (!is.numeric(value)) {
      stop("The placeholder '", name, "' is not a number, so its effect on results cannot be traced.")
    }
    # Any change will do: results that do not use the placeholder stay identical.
    nudged <- params
    nudged[[name]] <- value + 0.01 * max(1, abs(value))
    nudged_table <- results_table(run_model(nudged, settings), settings)
    rowSums(as.matrix(base_case[table_value_columns]) != as.matrix(nudged_table[table_value_columns]), na.rm = TRUE) > 0
  }, logical(nrow(base_case)))

  # One row per result, one column per placeholder
  placeholder_labels <- paste0(placeholders, " = ", vapply(params[placeholders], format, character(1)))
  base_case$depends_on_placeholder <- apply(moved_by_placeholder, 1, function(moved) {
    paste(placeholder_labels[moved], collapse = "; ")
  })
  base_case
}

# The results of a model run as a table, one row per result.
results_table <- function(results, settings) {
  new_treatment <- results$totals[results$totals$strategy == "new_treatment", ]
  standard_care <- results$totals[results$totals$strategy == "standard_care", ]
  incremental <- results$incremental

  costs <- paste0("GBP, discounted at ", 100 * settings$discount_rate_costs, "%")
  outcomes_discounted <- paste0("discounted at ", 100 * settings$discount_rate_qalys, "%")
  by_strategy <- c(
    cost_new_treatment_acquisition = paste0("Costs: new treatment acquisition (", costs, ")"),
    cost_new_treatment_monitoring = paste0("Costs: new treatment monitoring (", costs, ")"),
    cost_standard_care_drugs = paste0("Costs: standard care drugs (", costs, ")"),
    cost_health_care_sick = paste0("Costs: health care in Sick (", costs, ")"),
    cost_health_care_sicker = paste0("Costs: health care in Sicker (", costs, ")"),
    cost_total = paste0("Total costs (", costs, ")"),
    life_years_undiscounted = "Life years (undiscounted)",
    life_years_discounted = paste0("Life years (", outcomes_discounted, ")"),
    qalys = paste0("QALYs (age-adjusted, ", outcomes_discounted, ")"),
    proportion_alive_at_horizon = paste0("Proportion alive at age ", settings$horizon_age)
  )

  thresholds <- settings$cost_effectiveness_thresholds
  incremental_only <- c(
    icer = "ICER (GBP per QALY gained)",
    stats::setNames(
      paste0("Net monetary benefit at GBP ", format(thresholds, big.mark = ",", trim = TRUE), " per QALY (GBP)"),
      net_monetary_benefit_column(thresholds)
    )
  )

  descriptions <- c(by_strategy, incremental_only)
  # A result missing from a row (such as the ICER for one strategy) is NA
  value_or_na <- function(name, row) if (name %in% names(row)) row[[name]] else NA_real_
  column_of_values <- function(row) vapply(names(descriptions), value_or_na, numeric(1), row = row, USE.NAMES = FALSE)

  tibble::tibble(
    result = names(descriptions),
    description = unname(descriptions),
    new_treatment_strategy = column_of_values(new_treatment),
    standard_care_strategy = column_of_values(standard_care),
    incremental = column_of_values(incremental)
  )
}

#' Print a results table with rounded values, for reading in the console.
print_results_table <- function(table) {
  # Wide enough to keep each row on one line
  old_options <- options(width = max(getOption("width"), 250))
  on.exit(options(old_options))

  printable <- table
  printable[table_value_columns] <- lapply(table[table_value_columns], function(x) {
    # Values too small for three decimal places, such as the proportion alive
    # at age 100, are shown in scientific notation rather than as 0.000.
    too_small <- !is.na(x) & x != 0 & abs(x) < 0.0005
    dplyr::case_when(
      is.na(x) ~ "",
      too_small ~ formatC(x, format = "e", digits = 2),
      .default = formatC(x, format = "f", digits = 3, big.mark = ",")
    )
  })
  # Text columns left-aligned, numbers right-aligned
  printable$description <- format(printable$description)
  printable$depends_on_placeholder <- format(printable$depends_on_placeholder)
  print(as.data.frame(printable[setdiff(names(printable), "result")]), row.names = FALSE)
  invisible(table)
}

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
#' result rests on (see `with_placeholder_dependence()`). `placeholders` is the
#' names of the placeholder parameters, as `read_placeholders()` gives them.
base_case_table <- function(params, settings, placeholders) {
  with_placeholder_dependence(
    function(params) results_table(run_model(params, settings), settings),
    params, placeholders
  )
}

#' Scenarios table
#'
#' Runs the base case and each scenario in `scenario_settings()`, one row each:
#' total costs and QALYs of each strategy, the increments, the ICER, the
#' incremental net monetary benefit at each cost-effectiveness threshold and
#' the change in the ICER from the base case. Costs and QALYs are discounted,
#' and QALYs adjusted for age, as in the base case. `depends_on_placeholder` is
#' as in `base_case_table()`.
scenarios_table <- function(params, settings, placeholders) {
  net_monetary_benefit_columns <- net_monetary_benefit_column(settings$cost_effectiveness_thresholds)

  make_table <- function(params) {
    scenarios <- scenario_settings(settings)
    rows <- lapply(names(scenarios), function(name) {
      results <- run_model(params, scenarios[[name]])
      new_treatment <- results$totals[results$totals$strategy == "new_treatment", ]
      standard_care <- results$totals[results$totals$strategy == "standard_care", ]
      tibble::tibble(
        scenario = name,
        description = describe_settings(scenarios[[name]]),
        cost_new_treatment_strategy = new_treatment$cost_total,
        cost_standard_care_strategy = standard_care$cost_total,
        qalys_new_treatment_strategy = new_treatment$qalys,
        qalys_standard_care_strategy = standard_care$qalys,
        incremental_cost = results$incremental$cost_total,
        incremental_qalys = results$incremental$qalys,
        icer = results$incremental$icer,
        results$incremental[net_monetary_benefit_columns]
      )
    })
    table <- dplyr::bind_rows(rows)
    table$icer_change_from_base_case <- table$icer - table$icer[table$scenario == "base_case"]
    table
  }

  with_placeholder_dependence(make_table, params, placeholders)
}

# The settings that tell the scenarios apart, in words, as in "ITT
# application; discontinuation in all years".
describe_settings <- function(settings) {
  treatment_effect_application <- c(on_treatment = "On-treatment application", itt = "ITT application")
  discontinuation_pattern <- c(all_years = "discontinuation in all years", year_1_only = "discontinuation in year 1 only")
  paste0(
    choose_by_name(treatment_effect_application, settings$treatment_effect_application, "treatment-effect application"),
    "; ",
    choose_by_name(discontinuation_pattern, settings$discontinuation_pattern, "discontinuation pattern")
  )
}

# What the value found by the threshold analysis of each parameter means
# (decisions record, sections 4 and 5).
searched_parameter_descriptions <- c(
  sicker_utility_decrement =
    "Sicker utility decrement: the smallest at which the new treatment is cost-effective",
  cost_new_treatment_monitoring =
    "New treatment monitoring cost (GBP per year): the largest at which the new treatment is cost-effective"
)

#' Threshold analyses table
#'
#' Runs `threshold_search()` for each parameter in `searches`, a named list of
#' search ranges such as `list(sicker_utility_decrement = c(0, 0.74))`, at
#' each cost-effectiveness threshold in the settings, one row each. Each
#' parameter needs a description in `searched_parameter_descriptions`, which
#' says what the value found means.
#'
#' `result` is the value found, or "no crossing" when the ICER does not reach
#' the threshold within the range: then `value` is empty, and the ICER at each
#' end of the range shows how far the parameter moves it.
#' `depends_on_placeholder` is as in `base_case_table()`. The placeholder being
#' searched is never listed against its own search, because the search sets
#' its value.
threshold_analyses_table <- function(params, settings, searches, placeholders) {
  descriptions <- vapply(names(searches), function(parameter) {
    choose_by_name(searched_parameter_descriptions, parameter, "threshold-analysis parameter")
  }, character(1), USE.NAMES = FALSE)

  make_table <- function(params) {
    rows <- list()
    for (parameter in names(searches)) {
      for (threshold in settings$cost_effectiveness_thresholds) {
        rows[[length(rows) + 1]] <- threshold_search(params, settings, parameter, threshold, searches[[parameter]])
      }
    }
    table <- dplyr::bind_rows(rows)
    table$description <- descriptions[match(table$parameter, names(searches))]
    # Each value on its own, so that each keeps only the digits it has
    table$result <- ifelse(table$crossing, as.character(signif(table$value, 4)), "no crossing")
    dplyr::relocate(table, description, .after = parameter)
  }

  with_placeholder_dependence(make_table, params, placeholders)
}

#' PSA summary table
#'
#' Takes the PSA runs from `run_psa()` and the settings they were run with, and
#' summarises them, one row per result:
#'
#' - each strategy's total costs, life years and QALYs, the increments and the
#'   incremental net monetary benefit at each cost-effectiveness threshold, as
#'   the `mean` over runs and the 2.5th and 97.5th percentiles (`lower_95`,
#'   `upper_95`);
#' - the ICER of the means: mean incremental costs over mean incremental QALYs,
#'   in `mean`;
#' - the probability that the new-treatment strategy is cost-effective at each
#'   threshold, from `acceptability_curve()`, in `mean`.
#'
#' The PSA holds the placeholders at their values, so the results rest on them
#' as in the base case. The table has no `depends_on_placeholder` column,
#' because tracing it would mean running the whole PSA again for each
#' placeholder.
psa_summary_table <- function(psa, settings) {
  costs <- paste0("GBP, discounted at ", 100 * settings$discount_rate_costs, "%")
  outcomes_discounted <- paste0("discounted at ", 100 * settings$discount_rate_qalys, "%")
  qalys <- paste0("age-adjusted, ", outcomes_discounted)
  thresholds <- settings$cost_effectiveness_thresholds
  per_qaly <- paste0("GBP ", format(thresholds, big.mark = ",", trim = TRUE), " per QALY")

  # One result for each strategy, as in "QALYs, new-treatment strategy
  # (age-adjusted, discounted at 3.5%)", named as its column in the PSA runs
  strategy_names <- c(new_treatment_strategy = "new-treatment strategy", standard_care_strategy = "standard-care strategy")
  by_strategy <- function(column_stem, result, qualifier) {
    stats::setNames(
      paste0(result, ", ", strategy_names, " (", qualifier, ")"),
      paste0(column_stem, "_", names(strategy_names))
    )
  }

  # Results summarised by their mean and 95% interval over runs
  summarised <- c(
    by_strategy("cost", "Total costs", costs),
    by_strategy("life_years_undiscounted", "Life years", "undiscounted"),
    by_strategy("life_years_discounted", "Life years", outcomes_discounted),
    by_strategy("qalys", "QALYs", qalys),
    incremental_cost = paste0("Incremental costs (", costs, ")"),
    incremental_life_years_undiscounted = "Incremental life years (undiscounted)",
    incremental_life_years_discounted = paste0("Incremental life years (", outcomes_discounted, ")"),
    incremental_qalys = paste0("Incremental QALYs (", qalys, ")"),
    stats::setNames(
      paste0("Incremental net monetary benefit at ", per_qaly, " (GBP)"),
      net_monetary_benefit_column(thresholds)
    )
  )

  runs <- unname(as.list(psa[names(summarised)]))
  means_and_intervals <- tibble::tibble(
    result = names(summarised),
    description = unname(summarised),
    mean = vapply(runs, mean, numeric(1)),
    lower_95 = vapply(runs, stats::quantile, numeric(1), probs = 0.025, names = FALSE),
    upper_95 = vapply(runs, stats::quantile, numeric(1), probs = 0.975, names = FALSE)
  )

  icer <- tibble::tibble(
    result = "icer",
    description = "ICER of the means: mean incremental costs over mean incremental QALYs (GBP per QALY gained)",
    mean = mean(psa$incremental_cost) / mean(psa$incremental_qalys)
  )

  probabilities <- tibble::tibble(
    result = paste0("probability_cost_effective_", format(thresholds, scientific = FALSE, trim = TRUE)),
    description = paste0("Probability that the new-treatment strategy is cost-effective at ", per_qaly,
                         ": the share of runs with incremental net monetary benefit above 0"),
    mean = acceptability_curve(psa, thresholds)$new_treatment_strategy
  )

  # The ICER and the probabilities have no interval, so those are NA
  dplyr::bind_rows(means_and_intervals, icer, probabilities)
}

# Adds `depends_on_placeholder` to the table that `make_table(params)` builds:
# for each row, the placeholders it rests on, with their values, as in
# "cost_new_treatment_monitoring = 0; sicker_utility_decrement = 0.2". It is
# found by changing each placeholder in turn, building the table again and
# seeing which rows' numbers move, so it stays right when a placeholder is
# replaced or added.
with_placeholder_dependence <- function(make_table, params, placeholders) {
  table <- make_table(params)
  number_columns <- names(table)[vapply(table, is.numeric, logical(1))]

  moved_by_placeholder <- lapply(placeholders, function(name) {
    value <- params[[name]]
    if (!is.numeric(value)) {
      stop("The placeholder '", name, "' is not a number, so its effect on results cannot be traced.")
    }
    # Any change will do: results that do not use the placeholder stay identical.
    nudged <- params
    nudged[[name]] <- value + 0.01 * max(1, abs(value))
    nudged_table <- make_table(nudged)
    rowSums(values_differ(as.matrix(table[number_columns]), as.matrix(nudged_table[number_columns]))) > 0
  })

  placeholder_labels <- paste0(placeholders, " = ", vapply(params[placeholders], format, character(1)))
  table$depends_on_placeholder <- vapply(seq_len(nrow(table)), function(row) {
    moved <- vapply(moved_by_placeholder, function(moved) moved[[row]], logical(1))
    paste(placeholder_labels[moved], collapse = "; ")
  }, character(1))
  table
}

# Whether each pair of values differs, counting a number against NA as a
# difference (a threshold search that finds a crossing only once a placeholder
# changes) and NA against NA as none (a result missing from a row either way).
values_differ <- function(x, y) {
  ifelse(is.na(x) | is.na(y), is.na(x) != is.na(y), x != y)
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

#' Print the chosen columns of a table with every number to 3 decimal places
#' and missing values blank, for reading in the console.
print_rounded_table <- function(table, columns) {
  old_options <- options(width = max(getOption("width"), 250))
  on.exit(options(old_options))

  printable <- table[columns]
  numbers <- vapply(printable, is.double, logical(1))
  printable[numbers] <- lapply(printable[numbers], function(x) {
    ifelse(is.na(x), "", formatC(x, format = "f", digits = 3, big.mark = ","))
  })
  print(as.data.frame(printable), row.names = FALSE)
  invisible(table)
}

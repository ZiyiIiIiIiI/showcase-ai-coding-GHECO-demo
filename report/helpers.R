# Helpers for the steering-committee report, report/z-trial-cua.qmd: number
# formats, the marks for results that rest on a placeholder, and the tables
# laid out for reading. Every number in the report comes through these from
# output/ (written by analysis/run-model.R) or from the parameter set, so none
# is typed by hand.

# Number formats ------------------------------------------------------------

format_gbp <- scales::label_currency(prefix = "£", accuracy = 1, style_negative = "minus")

# A change in GBP, signed either way, as in "+£1,200" or "−£12,509"
format_gbp_change <- scales::label_currency(
  prefix = "£", accuracy = 1, style_negative = "minus", style_positive = "plus"
)

format_number <- function(x, accuracy = 0.001) {
  scales::label_number(accuracy = accuracy, big.mark = ",", style_negative = "minus")(x)
}

format_percent <- function(x, accuracy = 0.1) {
  scales::label_percent(accuracy = accuracy)(x)
}

format_per_qaly <- function(x) paste(format_gbp(x), "per QALY")

# A date as in "8 December 2026", in English whatever the system locale
format_date <- function(date) {
  paste(as.integer(format(date, "%d")), month.name[as.integer(format(date, "%m"))], format(date, "%Y"))
}

# The labels of the output tables say "GBP 25,000"; the report says "£25,000"
pounds_in_labels <- function(label) gsub("GBP ([0-9])", "£\\1", label)

# A value of a parameter in its own unit: GBP for costs, a plain number
# otherwise. `parameter_table` is data/parameters.csv as read in the report.
format_parameter_value <- function(parameter, x, parameter_table) {
  unit <- parameter_table$unit[match(parameter, parameter_table$name)]
  ifelse(startsWith(unit, "GBP"), format_gbp(x), format_number(x, accuracy = 0.01))
}

# A result from the base-case or PSA tables in the format its name implies:
# GBP for costs, ICERs and net monetary benefit, 3 decimal places for life
# years and QALYs. Missing values (an ICER has no value per strategy) are blank.
format_result <- function(result, x) {
  in_gbp <- grepl("^(cost|incremental_cost|icer|net_monetary_benefit)", result)
  formatted <- ifelse(in_gbp, format_gbp(x), format_number(x))
  ifelse(is.na(x), "", formatted)
}

# Placeholders --------------------------------------------------------------
#
# The deterministic tables in output/ have a `depends_on_placeholder` column
# naming, with its value, each placeholder a row rests on, as in
# "cost_new_treatment_monitoring = 0; sicker_utility_decrement = 0.2". The
# report marks those rows and explains each mark in a note under the table, so
# the labels follow the outputs: when a placeholder is replaced and the
# analysis re-run, its mark disappears.

# One mark per placeholder, in the order of the parameter table
placeholder_marks <- function(placeholders) {
  marks <- c("†", "‡", "§", "¶")
  if (length(placeholders) > length(marks)) {
    stop("There are more placeholders than marks: add marks to placeholder_marks().")
  }
  stats::setNames(marks[seq_along(placeholders)], placeholders)
}

# What each placeholder is, for the notes under tables. Each placeholder in
# the parameter table needs an entry here: the report stops if one is missing.
placeholder_wording <- function(params) {
  sicker_utility <- params$utility_sick - params$sicker_utility_decrement
  c(
    cost_new_treatment_monitoring = paste0(
      "the monitoring cost of the new treatment, ",
      format_gbp(params$cost_new_treatment_monitoring),
      " a year until the clinical lead confirms the monitoring schedule"
    ),
    sicker_utility_decrement = paste0(
      "the Sicker utility decrement, ",
      format_number(params$sicker_utility_decrement, accuracy = 0.01),
      " (Sicker utility ", format_number(sicker_utility, accuracy = 0.01),
      "), until a value is chosen from the literature"
    )
  )
}

# The placeholder names in each entry of a depends_on_placeholder column
placeholders_in <- function(depends_on_placeholder) {
  lapply(depends_on_placeholder, function(depends) {
    if (is.na(depends) || depends == "") {
      return(character(0))
    }
    sub(" = .*$", "", strsplit(depends, "; ", fixed = TRUE)[[1]])
  })
}

# The marks for each entry of a depends_on_placeholder column, as in "†‡"
marks_for <- function(depends_on_placeholder, marks) {
  vapply(placeholders_in(depends_on_placeholder), function(names) {
    paste(marks[names], collapse = "")
  }, character(1))
}

# The note under a table: what each mark in it stands for. `used` is the
# names of the placeholders the table's results rest on.
placeholder_note <- function(used, marks, wording) {
  used <- names(marks)[names(marks) %in% used]
  if (length(used) == 0) {
    return("")
  }
  # Each mark on its own line (a backslash before a line break in Markdown)
  paste0(marks[used], " Rests on ", wording[used], ".", collapse = "\\\n")
}

# The placeholders that any row of a depends_on_placeholder column rests on
placeholders_used <- function(depends_on_placeholder) {
  unique(unlist(placeholders_in(depends_on_placeholder)))
}

# Tables laid out for reading ------------------------------------------------

base_case_display <- function(base_case, marks) {
  rows <- base_case[base_case$result != "proportion_alive_at_horizon", ]
  tibble::tibble(
    Result = paste0(pounds_in_labels(rows$description), marks_for(rows$depends_on_placeholder, marks)),
    `New-treatment strategy` = format_result(rows$result, rows$new_treatment_strategy),
    `Standard-care strategy` = format_result(rows$result, rows$standard_care_strategy),
    Increment = format_result(rows$result, rows$incremental)
  )
}

scenarios_display <- function(scenarios, thresholds, marks) {
  net_monetary_benefit <- lapply(net_monetary_benefit_column(thresholds), function(column) {
    format_gbp(scenarios[[column]])
  })
  names(net_monetary_benefit) <- paste0("Net monetary benefit at ", format_gbp(thresholds), " per QALY")

  change <- ifelse(
    scenarios$scenario == "base_case", "",
    format_gbp_change(scenarios$icer_change_from_base_case)
  )

  tibble::tibble(
    Scenario = paste0(scenarios$description, marks_for(scenarios$depends_on_placeholder, marks)),
    `Incremental costs` = format_gbp(scenarios$incremental_cost),
    `Incremental QALYs` = format_number(scenarios$incremental_qalys),
    `ICER (£ per QALY)` = format_gbp(scenarios$icer),
    `Change in ICER` = change,
    !!!net_monetary_benefit
  )
}

threshold_analyses_display <- function(threshold_analyses, parameter_table, marks) {
  with_unit <- function(x) format_parameter_value(threshold_analyses$parameter, x, parameter_table)
  tibble::tibble(
    Parameter = paste0(
      pounds_in_labels(threshold_analyses$description),
      marks_for(threshold_analyses$depends_on_placeholder, marks)
    ),
    Threshold = format_per_qaly(threshold_analyses$threshold),
    `Search range` = paste(with_unit(threshold_analyses$search_from), "to", with_unit(threshold_analyses$search_to)),
    Result = ifelse(threshold_analyses$crossing, with_unit(threshold_analyses$value), "No crossing"),
    `ICER at start of range` = format_gbp(threshold_analyses$icer_at_search_from),
    `ICER at end of range` = format_gbp(threshold_analyses$icer_at_search_to)
  )
}

psa_summary_display <- function(psa_summary) {
  shown <- c(
    "incremental_cost", "incremental_life_years_discounted", "incremental_qalys",
    grep("^net_monetary_benefit_", psa_summary$result, value = TRUE),
    "icer",
    grep("^probability_cost_effective_", psa_summary$result, value = TRUE)
  )
  rows <- psa_summary[match(shown, psa_summary$result), ]

  is_probability <- startsWith(rows$result, "probability_cost_effective_")
  mean_formatted <- ifelse(is_probability, format_percent(rows$mean), format_result(rows$result, rows$mean))
  interval <- ifelse(
    is.na(rows$lower_95), "",
    paste0(" (", format_result(rows$result, rows$lower_95), " to ", format_result(rows$result, rows$upper_95), ")")
  )

  tibble::tibble(
    Result = pounds_in_labels(rows$description),
    `Mean (2.5th to 97.5th percentile)` = paste0(mean_formatted, interval)
  )
}

# The key inputs of the model, from the parameter table, with a label for
# each. Rows that name a function or a file are left out, as are any rows
# without a label here.
key_input_labels <- c(
  start_age = "Age at entry (years)",
  progression_weibull_lambda = "Progression on standard care: Weibull λ",
  progression_weibull_gamma = "Progression on standard care: Weibull γ",
  progression_weibull_log_correlation = "Correlation of log λ and log γ",
  treatment_effect_hr = "Treatment effect (hazard ratio for progression)",
  discontinuation_probability_12_months = "Discontinuation within 12 months (proportion of patients)",
  hr_death_sick = "Hazard ratio for death, Sick, against the general population",
  hr_death_sicker = "Hazard ratio for death, Sicker, against the general population",
  cost_new_treatment_acquisition = "New treatment, acquisition (£ a year)",
  cost_new_treatment_monitoring = "New treatment, monitoring (£ a year)",
  cost_standard_care_drugs = "Standard care, drugs (£ a year)",
  cost_health_care_sick = "Health care, Sick (£ a year)",
  cost_health_care_sicker = "Health care, Sicker (£ a year)",
  utility_sick = "Utility, Sick (EQ-5D-3L)",
  sicker_utility_decrement = "Sicker utility decrement",
  proportion_female = "Share of women"
)

distribution_labels <- c(
  fixed = "Fixed",
  beta = "Beta",
  gamma = "Gamma",
  lognormal = "Lognormal",
  bivariate_lognormal = "Bivariate lognormal, with the other Weibull parameter"
)

key_inputs_display <- function(parameter_table, marks) {
  rows <- parameter_table[parameter_table$name %in% names(key_input_labels), ]
  # Values as written in the parameter table, so that "0.080" keeps its
  # digits, with thousands separators and a true minus sign
  values <- as.numeric(rows$value)
  shown_values <- ifelse(abs(values) >= 1000, format_number(values, accuracy = 1), sub("^-", "−", rows$value))
  tibble::tibble(
    Input = paste0(key_input_labels[rows$name], ifelse(rows$name %in% names(marks), marks[rows$name], "")),
    Value = shown_values,
    `PSA distribution` = unname(distribution_labels[rows$distribution]),
    Source = rows$source
  )
}

# The provisional assumptions table -----------------------------------------

# How much an analysis in output/ moves the ICER, in words. `analysis_type` is
# "scenario" (a row of scenarios.csv), "threshold" (rows of
# threshold-analyses.csv) or NA, for an item no analysis covers.
icer_effect <- function(analysis_type, analysis_name, scenarios, threshold_analyses, parameter_table) {
  if (is.na(analysis_type)) {
    return("Not quantified")
  }

  if (analysis_type == "scenario") {
    row <- scenarios[scenarios$scenario == analysis_name, ]
    if (nrow(row) != 1) stop("No scenario '", analysis_name, "' in output/scenarios.csv.")
    return(paste0(
      row$description, ": ICER ", format_per_qaly(row$icer),
      " (", format_gbp_change(row$icer_change_from_base_case), " against the base case)"
    ))
  }

  if (analysis_type == "threshold") {
    rows <- threshold_analyses[threshold_analyses$parameter == analysis_name, ]
    if (nrow(rows) == 0) stop("No threshold analysis of '", analysis_name, "' in output/threshold-analyses.csv.")
    with_unit <- function(x) format_parameter_value(analysis_name, x, parameter_table)
    # The search range and the ICER at each end are the same at every threshold
    range_text <- paste0(
      "From ", with_unit(rows$search_from[1]), " to ", with_unit(rows$search_to[1]),
      ", the ICER runs from ", format_gbp(rows$icer_at_search_from[1]),
      " to ", format_gbp(rows$icer_at_search_to[1]), " per QALY"
    )
    reached <- rows[rows$crossing, ]
    not_reached <- rows[!rows$crossing, ]
    crossing_text <- c(
      if (nrow(reached) > 0) {
        paste0("It reaches ", format_gbp(reached$threshold), " at ", with_unit(reached$value), ".", collapse = " ")
      },
      if (nrow(not_reached) > 0) {
        paste0("It does not reach ", paste(format_gbp(not_reached$threshold), collapse = " or "), ".")
      }
    )
    return(paste0(range_text, ". ", paste(crossing_text, collapse = " ")))
  }

  stop("Unknown analysis type '", analysis_type, "'.")
}

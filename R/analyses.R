# Analyses built on the model run: scenarios and threshold analyses
# (decisions record, section 8).

#' Scenario settings
#'
#' The settings of the base case and of each scenario, by name. Each scenario
#' is the base case with one setting changed (decisions record, section 8):
#' ITT application of the treatment effect (#1, question 1) and
#' discontinuation in year 1 only (#1, question 3).
scenario_settings <- function(settings) {
  list(
    base_case = settings,
    itt_application = modifyList(settings, list(treatment_effect_application = "itt")),
    discontinuation_year_1_only = modifyList(settings, list(discontinuation_pattern = "year_1_only"))
  )
}

#' Threshold search
#'
#' Finds the value of one parameter at which the ICER equals a
#' cost-effectiveness threshold. Takes a parameter set (from
#' `load_parameters()`), settings, the name of the parameter to vary, the
#' threshold in GBP per QALY and the search range, as `c(from, to)`.
#'
#' Returns a one-row tibble with:
#'
#' - `parameter`, `threshold`, `search_from` and `search_to`: what was
#'   searched.
#' - `crossing`: whether the ICER reaches the threshold in the range.
#' - `value`: the value at which the ICER equals the threshold. NA when there
#'   is no crossing, so that a missing crossing is never read as a number.
#' - `icer_at_search_from`, `icer_at_search_to`: the ICER at each end of the
#'   range, which shows how far the parameter moves the ICER when there is no
#'   crossing.
#'
#' The search assumes the ICER moves one way across the range, so that it
#' crosses the threshold at most once. That holds for the parameters searched
#' in the analysis script: the Sicker utility decrement enters QALYs, and the
#' monitoring cost enters costs, in proportion to their value.
threshold_search <- function(params, settings, parameter, threshold, search_range) {
  # A misspelt name would add a value the model never reads, so the ICER would
  # not move and the search would report no crossing.
  if (!is.numeric(params[[parameter]]) || length(params[[parameter]]) != 1) {
    stop("'", parameter, "' is not a number in the parameter set, so it cannot be searched.")
  }
  if (!is.numeric(search_range) || length(search_range) != 2 || anyNA(search_range) ||
      search_range[1] >= search_range[2]) {
    stop("The search range must be two numbers, from the lower to the upper, as in c(0, 0.74).")
  }

  incremental_at <- function(value) {
    params[[parameter]] <- value
    run_model(params, settings)$incremental
  }
  # The ICER equals the threshold where the incremental net monetary benefit
  # is 0. Unlike the ICER, the net monetary benefit has no break where
  # incremental QALYs pass through 0, so it is the safer function to search.
  net_monetary_benefit <- function(incremental) threshold * incremental$qalys - incremental$cost_total

  at_from <- incremental_at(search_range[1])
  at_to <- incremental_at(search_range[2])
  net_monetary_benefit_at_ends <- c(net_monetary_benefit(at_from), net_monetary_benefit(at_to))
  # The same sign at both ends: cost-effective across the whole range, or
  # across none of it. A net monetary benefit of exactly 0 at an end is a
  # crossing there.
  crossing <- prod(sign(net_monetary_benefit_at_ends)) <= 0

  value <- NA_real_
  if (crossing) {
    value <- stats::uniroot(
      function(value) net_monetary_benefit(incremental_at(value)),
      interval = search_range,
      f.lower = net_monetary_benefit_at_ends[1],
      f.upper = net_monetary_benefit_at_ends[2],
      # Tight enough that the ICER at the value found is within pennies of
      # the threshold
      tol = 1e-9 * diff(search_range)
    )$root
  }

  tibble::tibble(
    parameter = parameter,
    threshold = threshold,
    search_from = search_range[1],
    search_to = search_range[2],
    crossing = crossing,
    value = value,
    icer_at_search_from = at_from$icer,
    icer_at_search_to = at_to$icer
  )
}

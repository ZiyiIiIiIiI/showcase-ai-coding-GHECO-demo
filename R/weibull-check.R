# The check of the Z-COHORT Weibull against the Z-TRIAL control-arm
# Kaplan–Meier estimates of time to progression (decisions record, section 3.1).
# A visual check only: nothing here feeds the model run.

#' Read the Z-TRIAL control-arm Kaplan–Meier estimates
#'
#' The estimates the PI supplied for the 300 patients on standard care (#1,
#' question 4): one row per time point, with `years_from_randomisation`,
#' `number_at_risk`, the proportion `not_yet_progressed` and its 95% CI,
#' `lower_95` to `upper_95`, and the `source`. The CI is not reported at year
#' 0, so it is NA there.
read_control_arm_km <- function(km_file = "data/z-trial-control-arm-km.csv") {
  readr::read_csv(
    km_file,
    col_types = readr::cols(
      years_from_randomisation = readr::col_double(),
      number_at_risk = readr::col_integer(),
      not_yet_progressed = readr::col_double(),
      lower_95 = readr::col_double(),
      upper_95 = readr::col_double(),
      source = readr::col_character()
    )
  )
}

# The proportion not yet progressed under the Z-COHORT Weibull at `t` years
# since diagnosis, S0(t) = exp(-lambda t^gamma), at the values of lambda and
# gamma in the parameter set. Deaths before progression are censored, as in
# both Z-COHORT and the Z-TRIAL estimates, so there is no death here.
#
# The Weibull is taken by name, not through the progression_baseline
# parameter: this is a check of the Z-COHORT Weibull, whichever baseline the
# model uses.
weibull_not_yet_progressed <- function(params, t) {
  cumulative_hazard <- progression_baselines$weibull(params)
  exp(-cumulative_hazard(t))
}

#' Weibull check table
#'
#' Takes the Kaplan–Meier estimates from `read_control_arm_km()` and a
#' parameter set, and returns one row per time point with the Kaplan–Meier
#' estimate and its 95% CI (`km_not_yet_progressed`, `km_lower_95`,
#' `km_upper_95`), the number at risk, the Weibull value
#' (`weibull_not_yet_progressed`), the Weibull minus the Kaplan–Meier estimate
#' (`weibull_minus_km`) and whether the Weibull lies inside the CI, limits
#' included (`weibull_inside_ci`). Where no CI is reported, as at year 0,
#' `weibull_inside_ci` is NA. Patients were randomised at diagnosis, so years
#' from randomisation are the model's years since diagnosis.
weibull_check_table <- function(km, params) {
  weibull_at_km_times <- weibull_not_yet_progressed(params, km$years_from_randomisation)
  tibble::tibble(
    years_from_randomisation = km$years_from_randomisation,
    number_at_risk = km$number_at_risk,
    km_not_yet_progressed = km$not_yet_progressed,
    km_lower_95 = km$lower_95,
    km_upper_95 = km$upper_95,
    weibull_not_yet_progressed = weibull_at_km_times,
    weibull_minus_km = weibull_at_km_times - km$not_yet_progressed,
    # NA where the CI is missing, since a comparison with NA is NA
    weibull_inside_ci = weibull_at_km_times >= km$lower_95 & weibull_at_km_times <= km$upper_95
  )
}

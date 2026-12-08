# Hazards as functions of time since diagnosis (t, in years).

# Baselines for progression on standard care, chosen by name through the
# `progression_baseline` parameter. Each entry takes the parameter set and
# returns the baseline cumulative hazard H0(t).
#
# To add a baseline (such as Gompertz), add an entry here and its parameter rows
# to data/parameters.csv, then set `progression_baseline` to its name.
progression_baselines <- list(
  # Z-COHORT Weibull in proportional hazards form: H0(t) = lambda * t^gamma.
  # lambda is not the scale argument of R's pweibull().
  weibull = function(params) {
    lambda <- params$progression_weibull_lambda
    gamma <- params$progression_weibull_gamma
    function(t) lambda * t^gamma
  }
)

# General-population rate of death at each age, mu(a) = -ln(1 - q_a), with the
# annual probability q held constant within each year of age (56.4 uses 56).
background_mortality_rate <- function(age, life_table) {
  # Ages are built from cycle number times cycle length, so a whole-year age can
  # land a rounding error below the whole number.
  completed_age <- floor(age + 1e-9)
  row <- match(completed_age, life_table$age)
  if (anyNA(row)) {
    stop("The life table has no annual probability of death for age ",
         paste(unique(completed_age[is.na(row)]), collapse = ", "), ".")
  }
  -log1p(-life_table$annual_death_probability[row])
}

# Hazards of discontinuation for patients Sick on new treatment, chosen by name
# through the `discontinuation_hazard` parameter. Each entry takes the parameter
# set and returns the cumulative hazard of discontinuation D(t).
#
# To add a time-varying rate, add an entry here and its parameter rows to
# data/parameters.csv, then set `discontinuation_hazard` to its name.
discontinuation_hazards <- list(
  # A constant rate from the proportion who discontinued within 12 months,
  # r = -ln(1 - p12), so that 1 - exp(-D(1)) reproduces that proportion.
  constant = function(params) {
    rate <- -log1p(-params$discontinuation_probability_12_months)
    function(t) rate * t
  }
)

progression_cumulative_hazard <- function(params) {
  baseline <- choose_by_name(progression_baselines, params$progression_baseline, "progression baseline")
  baseline(params)
}

discontinuation_cumulative_hazard <- function(params) {
  hazard <- choose_by_name(discontinuation_hazards, params$discontinuation_hazard, "discontinuation hazard")
  hazard(params)
}

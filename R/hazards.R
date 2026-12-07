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

progression_cumulative_hazard <- function(params) {
  baseline <- params$progression_baseline
  if (!is.character(baseline) || length(baseline) != 1 || !baseline %in% names(progression_baselines)) {
    stop("Unknown progression baseline '", format(baseline), "'. Known baselines: ",
         paste(names(progression_baselines), collapse = ", "), ".")
  }
  progression_baselines[[baseline]](params)
}

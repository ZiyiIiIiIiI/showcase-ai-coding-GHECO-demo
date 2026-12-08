# The model run: a cohort state-transition model of progressive disease Z.

health_states <- c("sick_on_new_treatment", "sick_off_new_treatment", "sicker", "dead")

#' Default settings for the model run
#'
#' - `treatment_effect_application`: where the treatment effect applies in the
#'   new-treatment strategy. "on_treatment" (the base case, ADR 0001): only in
#'   Sick on new treatment. "itt": in both Sick states.
#' - `discontinuation_pattern`: when discontinuation can happen. "all_years"
#'   (the base case): for as long as patients are Sick on new treatment.
#'   "year_1_only": in the first 12 months after diagnosis only. Either way the
#'   hazard itself is the one named in the parameter set.
#' - `cycle_length`: in years (one month).
#' - `horizon_age`: the age at which the model stops. The life table ends at 100.
default_settings <- function() {
  list(
    treatment_effect_application = "on_treatment",
    discontinuation_pattern = "all_years",
    cycle_length = 1 / 12,
    horizon_age = 100
  )
}

# Whether the treatment effect applies in Sick off new treatment, for each
# treatment-effect application. It always applies in Sick on new treatment and
# never in the standard-care strategy.
treatment_effect_off_new_treatment <- c(on_treatment = FALSE, itt = TRUE)

# Time since diagnosis, in years, after which nobody discontinues, for each
# discontinuation pattern.
discontinuation_ends <- c(all_years = Inf, year_1_only = 1)

# Look up a choice by name, refusing a name that is not one of the choices, so
# that a misspelt setting or parameter stops the run instead of being ignored.
choose_by_name <- function(choices, name, what) {
  if (!is.character(name) || length(name) != 1 || !name %in% names(choices)) {
    stop("Unknown ", what, " '", format(name), "'. Known ", what, "s: ",
         paste(names(choices), collapse = ", "), ".")
  }
  choices[[name]]
}

#' Run the model
#'
#' Takes a parameter set (from `load_parameters()`) and settings, and returns a
#' list with `trace`: the cohort trace of each strategy, one row per strategy
#' and cycle, with time since diagnosis and age in years and the proportion of
#' the cohort in each health state at the end of the cycle (cycle 0 is the start).
run_model <- function(params, settings = default_settings()) {
  clock <- model_clock(params, settings)
  cycle_start <- head(clock$time_since_diagnosis, -1)
  cycle_end <- tail(clock$time_since_diagnosis, -1)

  # Cumulative hazard of each exit over each cycle
  baseline_cumulative_hazard <- progression_cumulative_hazard(params)
  progression <- baseline_cumulative_hazard(cycle_end) - baseline_cumulative_hazard(cycle_start)
  progression_with_treatment_effect <- params$treatment_effect_hr * progression
  treatment_effect_applies_off_new_treatment <- choose_by_name(
    treatment_effect_off_new_treatment, settings$treatment_effect_application, "treatment-effect application"
  )
  progression_off_new_treatment <- if (treatment_effect_applies_off_new_treatment) progression_with_treatment_effect else progression

  # Holding time at the end of the discontinuation period stops the cumulative
  # hazard of discontinuation rising after it, whatever the named hazard is.
  cumulative_discontinuation <- discontinuation_cumulative_hazard(params)
  discontinuation_end <- choose_by_name(discontinuation_ends, settings$discontinuation_pattern, "discontinuation pattern")
  discontinuation <- cumulative_discontinuation(pmin(cycle_end, discontinuation_end)) -
    cumulative_discontinuation(pmin(cycle_start, discontinuation_end))

  background_death <- background_mortality_rate(params$start_age + cycle_start, params$life_table) *
    settings$cycle_length
  death_sick <- params$hr_death_sick * background_death
  death_sicker <- params$hr_death_sicker * background_death

  new_treatment <- simulate_cohort(
    start_state = "sick_on_new_treatment",
    exits = list(
      sick_on_new_treatment = list(sicker = progression_with_treatment_effect, dead = death_sick),
      sick_off_new_treatment = list(sicker = progression_off_new_treatment, dead = death_sick),
      sicker = list(dead = death_sicker)
    ),
    n_cycles = length(cycle_start),
    discontinuation = discontinuation
  )

  standard_care <- simulate_cohort(
    start_state = "sick_off_new_treatment",
    exits = list(
      sick_off_new_treatment = list(sicker = progression, dead = death_sick),
      sicker = list(dead = death_sicker)
    ),
    n_cycles = length(cycle_start)
  )

  list(
    trace = dplyr::bind_rows(
      tibble::tibble(strategy = "new_treatment", clock, tibble::as_tibble(new_treatment)),
      tibble::tibble(strategy = "standard_care", clock, tibble::as_tibble(standard_care))
    )
  )
}

# Cycle number, time since diagnosis and age at the start of each cycle.
# Everyone enters at diagnosis, so model time is time since diagnosis.
model_clock <- function(params, settings) {
  n_cycles <- round((settings$horizon_age - params$start_age) / settings$cycle_length)
  cycle <- 0:n_cycles
  time_since_diagnosis <- cycle * settings$cycle_length

  tibble::tibble(
    cycle = cycle,
    time_since_diagnosis = time_since_diagnosis,
    age = params$start_age + time_since_diagnosis
  )
}

# Occupancy of each health state, cycle by cycle, for a cohort that starts in
# one state.
#
# `exits` lists, for each state the cohort can leave through a change in health
# (progression or death), the states it can move to, each with a vector of
# cumulative hazards: one per cycle. These exits compete.
#
# `discontinuation` holds the cumulative hazard of discontinuation in each
# cycle. Discontinuation changes treatment, not health, so it does not compete
# with the health exits: it moves to Sick off new treatment a share
# 1 - exp(-cumulative hazard) of those still in Sick on new treatment at the end
# of the cycle. The proportion leaving Sick on new treatment is then
# 1 - exp(-(progression + death + discontinuation)), and when progression and
# death are the same on and off the new treatment, discontinuation changes
# nothing about health (decisions record, section 3.5).
simulate_cohort <- function(start_state, exits, n_cycles, discontinuation = rep(0, n_cycles)) {
  probabilities <- lapply(exits, exit_probabilities)
  discontinuation_probability <- -expm1(-discontinuation)

  occupancy <- matrix(0, nrow = n_cycles + 1, ncol = length(health_states),
                      dimnames = list(NULL, health_states))
  occupancy[1, start_state] <- 1

  for (cycle in seq_len(n_cycles)) {
    current_occupancy <- occupancy[cycle, ]
    next_occupancy <- current_occupancy
    for (from in names(probabilities)) {
      for (to in names(probabilities[[from]])) {
        flow <- current_occupancy[[from]] * probabilities[[from]][[to]][cycle]
        next_occupancy[[from]] <- next_occupancy[[from]] - flow
        next_occupancy[[to]] <- next_occupancy[[to]] + flow
      }
    }

    # Nothing enters Sick on new treatment, so everyone in it now started the
    # cycle there and neither progressed nor died.
    discontinuing <- next_occupancy[["sick_on_new_treatment"]] * discontinuation_probability[cycle]
    next_occupancy[["sick_on_new_treatment"]] <- next_occupancy[["sick_on_new_treatment"]] - discontinuing
    next_occupancy[["sick_off_new_treatment"]] <- next_occupancy[["sick_off_new_treatment"]] + discontinuing

    occupancy[cycle + 1, ] <- next_occupancy
  }

  occupancy
}

# Probability of leaving a state by each exit in each cycle. The exits compete:
# the probability of leaving at all is 1 - exp(-sum of their cumulative hazards),
# split between the exits in proportion to their cumulative hazards. This keeps
# the total below 1 however large the hazards are.
exit_probabilities <- function(cumulative_hazards) {
  total <- Reduce(`+`, cumulative_hazards)
  leaving <- -expm1(-total)
  leaving_per_unit_hazard <- ifelse(total > 0, leaving / total, 0)

  lapply(cumulative_hazards, function(cumulative_hazard) cumulative_hazard * leaving_per_unit_hazard)
}

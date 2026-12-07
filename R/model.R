# The model run: a cohort state-transition model of progressive disease Z.

health_states <- c("sick_on_new_treatment", "sick_off_new_treatment", "sicker", "dead")

#' Default settings for the model run
#'
#' - `cycle_length`: in years (one month).
#' - `horizon_age`: the age at which the model stops. The life table ends at 100.
default_settings <- function() {
  list(
    cycle_length = 1 / 12,
    horizon_age = 100
  )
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
  background_death <- background_mortality_rate(params$start_age + cycle_start, params$life_table) *
    settings$cycle_length
  death_sick <- params$hr_death_sick * background_death
  death_sicker <- params$hr_death_sicker * background_death

  trace <- simulate_cohort(
    start_state = "sick_off_new_treatment",
    exits = list(
      sick_off_new_treatment = list(sicker = progression, dead = death_sick),
      sicker = list(dead = death_sicker)
    ),
    n_cycles = length(cycle_start)
  )

  list(
    trace = tibble::tibble(strategy = "standard_care", clock, tibble::as_tibble(trace))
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
# `exits` lists, for each state the cohort can leave, the states it can move to,
# each with a vector of cumulative hazards: one per cycle.
simulate_cohort <- function(start_state, exits, n_cycles) {
  probabilities <- lapply(exits, exit_probabilities)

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

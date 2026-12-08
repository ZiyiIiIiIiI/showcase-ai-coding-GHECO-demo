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
#' - `discount_rate_costs`, `discount_rate_qalys`: annual discount rates, 3.5%
#'   for both (NICE reference case; decisions record, section 1). Discounted
#'   life years use the rate for QALYs.
#' - `cost_effectiveness_thresholds`: GBP per QALY, at which the incremental
#'   net monetary benefit is reported. NICE's standard range, £25,000 to
#'   £35,000 (decisions record, section 1).
default_settings <- function() {
  list(
    treatment_effect_application = "on_treatment",
    discontinuation_pattern = "all_years",
    cycle_length = 1 / 12,
    horizon_age = 100,
    discount_rate_costs = 0.035,
    discount_rate_qalys = 0.035,
    cost_effectiveness_thresholds = c(25000, 35000)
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
#' list with:
#'
#' - `trace`: the cohort trace of each strategy, one row per strategy and cycle,
#'   with time since diagnosis and age in years and the proportion of the cohort
#'   in each health state at the end of the cycle (cycle 0 is the start).
#' - `totals`: one row per strategy, with discounted costs by category
#'   (`cost_new_treatment_acquisition`, `cost_new_treatment_monitoring`,
#'   `cost_standard_care_drugs`, `cost_health_care_sick`,
#'   `cost_health_care_sicker`) and in total (`cost_total`), life years
#'   undiscounted and discounted, QALYs (discounted and adjusted for age), and
#'   the proportion of the cohort alive at the horizon age.
#' - `incremental`: one row, the new-treatment strategy minus the standard-care
#'   strategy for each cost, life years and QALYs, then the ICER (incremental
#'   costs over incremental QALYs) and the incremental net monetary benefit at
#'   each cost-effectiveness threshold, as `net_monetary_benefit_25000` and so
#'   on. The ICER is a plain ratio: read it with the increments, because a
#'   negative ICER can mean the new treatment either saves costs or loses QALYs.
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

  new_treatment_totals <- strategy_totals(new_treatment, cycle_start, params, settings)
  standard_care_totals <- strategy_totals(standard_care, cycle_start, params, settings)

  list(
    trace = dplyr::bind_rows(
      tibble::tibble(strategy = "new_treatment", clock, tibble::as_tibble(new_treatment)),
      tibble::tibble(strategy = "standard_care", clock, tibble::as_tibble(standard_care))
    ),
    totals = dplyr::bind_rows(
      tibble::tibble(strategy = "new_treatment", new_treatment_totals),
      tibble::tibble(strategy = "standard_care", standard_care_totals)
    ),
    incremental = incremental_results(new_treatment_totals, standard_care_totals, settings$cost_effectiveness_thresholds)
  )
}

# The new-treatment strategy against the standard-care strategy: differences in
# costs, life years and QALYs, the ICER and the incremental net monetary benefit
# at each threshold.
incremental_results <- function(new_treatment_totals, standard_care_totals, thresholds) {
  differences <- dplyr::select(new_treatment_totals, -proportion_alive_at_horizon) -
    dplyr::select(standard_care_totals, -proportion_alive_at_horizon)

  net_monetary_benefit <- thresholds * differences$qalys - differences$cost_total
  names(net_monetary_benefit) <- net_monetary_benefit_column(thresholds)

  tibble::tibble(
    differences,
    icer = differences$cost_total / differences$qalys,
    tibble::as_tibble_row(net_monetary_benefit)
  )
}

# The name of the incremental net monetary benefit at a threshold in GBP per
# QALY, as in net_monetary_benefit_25000.
net_monetary_benefit_column <- function(threshold) {
  paste0("net_monetary_benefit_", format(threshold, scientific = FALSE, trim = TRUE))
}

living_states <- c("sick_on_new_treatment", "sick_off_new_treatment", "sicker")

# One value per health state, zero unless given.
state_values <- function(sick_on_new_treatment = 0, sick_off_new_treatment = 0, sicker = 0, dead = 0) {
  c(sick_on_new_treatment = sick_on_new_treatment, sick_off_new_treatment = sick_off_new_treatment,
    sicker = sicker, dead = dead)
}

# Annual cost of each category in each health state, GBP per year (decisions
# record, section 4). The new treatment's costs accrue only in Sick on new
# treatment, so they follow actual treatment under both treatment-effect
# applications: they stop at discontinuation and at progression.
annual_costs_by_state <- function(params) {
  drugs <- params$cost_standard_care_drugs
  health_care_sick <- params$cost_health_care_sick

  rbind(
    cost_new_treatment_acquisition = state_values(sick_on_new_treatment = params$cost_new_treatment_acquisition),
    cost_new_treatment_monitoring = state_values(sick_on_new_treatment = params$cost_new_treatment_monitoring),
    cost_standard_care_drugs = state_values(sick_on_new_treatment = drugs, sick_off_new_treatment = drugs, sicker = drugs),
    cost_health_care_sick = state_values(sick_on_new_treatment = health_care_sick, sick_off_new_treatment = health_care_sick),
    cost_health_care_sicker = state_values(sicker = params$cost_health_care_sicker)
  )
}

# Utility in each health state at the start age (decisions record, section 5):
# Sick utility in both Sick states, and Sicker utility is Sick utility minus
# the Sicker utility decrement.
state_utilities <- function(params) {
  state_values(
    sick_on_new_treatment = params$utility_sick,
    sick_off_new_treatment = params$utility_sick,
    sicker = params$utility_sick - params$sicker_utility_decrement
  )
}

# Age adjustment of utility at each age (decisions record, section 5): the
# utility of every health state is multiplied by the general-population utility
# at that age over that at the start age. The general-population utility
# weights the values for women and men by the share of women. Like the life
# table, it is held constant within each year of age.
utility_age_adjustment <- function(age, params) {
  weighted_by_sex <- function(age) {
    utility_of <- function(sex) {
      value_at_completed_age(age, params$general_population_utility, sex, "general-population utility")
    }
    params$proportion_female * utility_of("female") + (1 - params$proportion_female) * utility_of("male")
  }
  weighted_by_sex(age) / weighted_by_sex(params$start_age)
}

# The value in a table by single year of age (such as the life table) at each
# age, held constant within each year of age: 56.4 uses the value for 56.
value_at_completed_age <- function(age, table, column, description) {
  # Ages are built from cycle number times cycle length, so a whole-year age can
  # land a rounding error below the whole number.
  completed_age <- floor(age + 1e-9)
  row <- match(completed_age, table$age)
  if (anyNA(row)) {
    stop("There is no ", description, " for age ",
         paste(unique(completed_age[is.na(row)]), collapse = ", "), ".")
  }
  table[[column]][row]
}

# Costs by category, life years and QALYs for one strategy, from its occupancy
# of each health state at the start of each cycle and at the end of the last.
# Costs and QALYs are discounted; life years are given both ways. QALYs are
# adjusted for age.
strategy_totals <- function(occupancy, cycle_start, params, settings) {
  years_undiscounted <- time_in_states(occupancy, cycle_start, settings$cycle_length, discount_rate = 0)
  years_for_costs <- time_in_states(occupancy, cycle_start, settings$cycle_length, settings$discount_rate_costs)
  years_for_qalys <- time_in_states(occupancy, cycle_start, settings$cycle_length, settings$discount_rate_qalys)
  age_adjusted_years_for_qalys <- time_in_states(
    occupancy, cycle_start, settings$cycle_length, settings$discount_rate_qalys,
    weight = utility_age_adjustment(params$start_age + cycle_start, params)
  )

  costs <- drop(annual_costs_by_state(params) %*% years_for_costs[health_states])

  tibble::tibble(
    tibble::as_tibble_row(costs),
    cost_total = sum(costs),
    life_years_undiscounted = sum(years_undiscounted[living_states]),
    life_years_discounted = sum(years_for_qalys[living_states]),
    qalys = sum(state_utilities(params) * age_adjusted_years_for_qalys[health_states]),
    proportion_alive_at_horizon = sum(occupancy[nrow(occupancy), living_states])
  )
}

# Years the cohort spends in each health state over the horizon. The half-cycle
# (trapezoidal) correction averages each state's occupancy at the start and end
# of each cycle, and each cycle is discounted from its midpoint, using exact
# time in years since diagnosis (decisions record, section 6). `weight`, one
# value per cycle, scales each cycle's years, such as by the age adjustment of
# utility.
time_in_states <- function(occupancy, cycle_start, cycle_length, discount_rate, weight = 1) {
  half_cycle_corrected <- (head(occupancy, -1) + tail(occupancy, -1)) / 2
  discount_factor <- (1 + discount_rate)^-(cycle_start + cycle_length / 2)
  # Multiplying the matrix by a vector with one value per cycle scales each row
  colSums(half_cycle_corrected * cycle_length * discount_factor * weight)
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

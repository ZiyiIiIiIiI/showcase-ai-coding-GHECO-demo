# Tests of the costs, life years and QALYs the model run accumulates, at the
# same seam as the cohort trace. Reference values come from the parameter
# values, closed-form sums or a hand calculation from the trace in the test.

# Costs and utilities set in the test, so that the expected totals below are
# written from known values rather than read from the parameter table. The
# general-population utility is held flat across age (at different values for
# women and men), so utilities are not adjusted for age.
with_known_costs_and_utilities <- function(params) {
  params$cost_new_treatment_acquisition <- 6000
  params$cost_new_treatment_monitoring <- 150
  params$cost_standard_care_drugs <- 800
  params$cost_health_care_sick <- 2000
  params$cost_health_care_sicker <- 9500
  params$utility_sick <- 0.74
  params$sicker_utility_decrement <- 0.20
  with_general_population_utility(params, female = function(age) 0.80, male = function(age) 0.85)
}

# Nobody progresses or dies, so everyone stays in their starting state for the
# whole 45-year horizon.
nobody_progresses_or_dies <- function(params) {
  params$progression_weibull_lambda <- 0
  params$hr_death_sick <- 0
  params$hr_death_sicker <- 0
  params
}

# General-population utility set in the test for every age the model reaches,
# from functions of age for women and men, so that the expected age adjustment
# below is written from known values rather than read from the NICE DSU file.
with_general_population_utility <- function(params, female, male) {
  ages <- 55:100
  params$general_population_utility <- tibble::tibble(age = ages, female = female(ages), male = male(ages))
  params
}

# Discounted years spent in a state that the whole cohort occupies throughout
# the 45 years: each month counts 1/12 year, discounted at the rate from its
# midpoint, (i - 0.5) / 12 years. The sum is a geometric series, written here in
# closed form.
discounted_years_throughout <- function(rate, years = 45, cycle_length = 1 / 12) {
  annual_discount_factor <- 1 / (1 + rate)
  cycle_length * annual_discount_factor^(cycle_length / 2) *
    (1 - annual_discount_factor^years) / (1 - annual_discount_factor^cycle_length)
}

test_that("when nobody progresses or dies, everyone lives the 45 years to age 100, discounted from each cycle's midpoint", {
  results <- run_model(nobody_progresses_or_dies(load_test_parameters()))

  for (strategy in c("new_treatment", "standard_care")) {
    totals <- totals_for(results, strategy)
    expect_equal(totals$life_years_undiscounted, 45, tolerance = 1e-12, info = strategy)
    expect_equal(totals$life_years_discounted, discounted_years_throughout(0.035), tolerance = 1e-12, info = strategy)
    expect_equal(totals$proportion_alive_at_horizon, 1, info = strategy)
  }
})

# Years spent in the states given, summed from the trace by the trapezoidal
# rule over monthly cycles, undiscounted.
undiscounted_years <- function(trace, states) {
  occupancy <- rowSums(as.matrix(trace[, states]))
  (sum(occupancy) - (occupancy[1] + occupancy[length(occupancy)]) / 2) / 12
}

alive <- c("sick_on_new_treatment", "sick_off_new_treatment", "sicker")

test_that("life years count each cycle at the average of the proportions alive at its start and end", {
  results <- run_model(load_test_parameters())

  for (strategy in c("new_treatment", "standard_care")) {
    trace <- trace_for(results, strategy)
    totals <- totals_for(results, strategy)
    expect_equal(totals$life_years_undiscounted, undiscounted_years(trace, alive), tolerance = 1e-12, info = strategy)
    expect_equal(totals$proportion_alive_at_horizon, 1 - trace$dead[trace$age == 100], tolerance = 1e-12, info = strategy)
    expect_gt(totals$proportion_alive_at_horizon, 0)
  }
})

test_that("each cost accrues in its own states, discounted at the rate for costs, and QALYs at the rate for QALYs", {
  params <- with_known_costs_and_utilities(nobody_progresses_or_dies(load_test_parameters()))
  params$discontinuation_probability_12_months <- 0
  # Different rates, so that each total shows which one it used
  settings <- settings_with(discount_rate_costs = 0.05, discount_rate_qalys = 0.015)
  results <- run_model(params, settings)

  # Everyone stays in their starting state: Sick on new treatment in the
  # new-treatment strategy, Sick off new treatment in the standard-care strategy.
  years_for_costs <- discounted_years_throughout(0.05)
  years_for_qalys <- discounted_years_throughout(0.015)

  new_treatment <- totals_for(results, "new_treatment")
  expect_equal(new_treatment$cost_new_treatment_acquisition, 6000 * years_for_costs, tolerance = 1e-12)
  expect_equal(new_treatment$cost_new_treatment_monitoring, 150 * years_for_costs, tolerance = 1e-12)
  expect_equal(new_treatment$cost_standard_care_drugs, 800 * years_for_costs, tolerance = 1e-12)
  expect_equal(new_treatment$cost_health_care_sick, 2000 * years_for_costs, tolerance = 1e-12)
  expect_equal(new_treatment$cost_health_care_sicker, 0)
  expect_equal(new_treatment$cost_total, (6000 + 150 + 800 + 2000) * years_for_costs, tolerance = 1e-12)

  standard_care <- totals_for(results, "standard_care")
  expect_equal(standard_care$cost_new_treatment_acquisition, 0)
  expect_equal(standard_care$cost_new_treatment_monitoring, 0)
  expect_equal(standard_care$cost_standard_care_drugs, 800 * years_for_costs, tolerance = 1e-12)
  expect_equal(standard_care$cost_health_care_sick, 2000 * years_for_costs, tolerance = 1e-12)
  expect_equal(standard_care$cost_health_care_sicker, 0)
  expect_equal(standard_care$cost_total, (800 + 2000) * years_for_costs, tolerance = 1e-12)

  for (totals in list(new_treatment, standard_care)) {
    expect_equal(totals$qalys, 0.74 * years_for_qalys, tolerance = 1e-12)
    expect_equal(totals$life_years_discounted, years_for_qalys, tolerance = 1e-12)
  }
})

test_that("utility is adjusted for age: each year counts the general-population utility at that age over that at the start age, weighted by the share of women (test 11)", {
  params <- nobody_progresses_or_dies(load_test_parameters())
  params$discontinuation_probability_12_months <- 0
  params$utility_sick <- 0.74
  params$proportion_female <- 0.3
  params <- with_general_population_utility(
    params,
    female = function(age) 0.90 - 0.006 * (age - 55),
    male = function(age) 0.95 - 0.004 * (age - 55)
  )
  results <- run_model(params, settings_with(discount_rate_costs = 0, discount_rate_qalys = 0))

  # Everyone stays Sick from 55 to 100: a whole year at each age from 55 to 99,
  # with the general-population utility held at its value for that age.
  ages <- 55:99
  general_population <- 0.3 * (0.90 - 0.006 * (ages - 55)) + 0.7 * (0.95 - 0.004 * (ages - 55))
  expected_qalys <- 0.74 * sum(general_population / general_population[ages == 55])

  for (strategy in c("new_treatment", "standard_care")) {
    totals <- totals_for(results, strategy)
    expect_equal(totals$qalys, expected_qalys, tolerance = 1e-12, info = strategy)
    # Age adjustment changes QALYs only
    expect_equal(totals$life_years_undiscounted, 45, tolerance = 1e-12, info = strategy)
  }
})

# Years spent in the states given, summed from the trace by the trapezoidal rule
# over monthly cycles, each discounted at the rate from its midpoint and scaled
# by `weight` (one value per cycle).
discounted_years <- function(trace, states, rate, weight = 1) {
  occupancy <- rowSums(as.matrix(trace[, states]))
  n <- length(occupancy)
  midpoint <- (trace$time_since_diagnosis[-n] + trace$time_since_diagnosis[-1]) / 2
  sum((occupancy[-n] + occupancy[-1]) / 2 / 12 * (1 + rate)^-midpoint * weight)
}

sick_states <- c("sick_on_new_treatment", "sick_off_new_treatment")

test_that("with the general-population utility flat across age, QALYs are unadjusted, and age adjustment changes nothing but QALYs (test 11)", {
  params <- load_test_parameters()
  params$utility_sick <- 0.74
  params$sicker_utility_decrement <- 0.20
  flat <- with_general_population_utility(params, female = function(age) 0.80, male = function(age) 0.85)

  for (application in c("on_treatment", "itt")) {
    settings <- settings_with(treatment_effect_application = application)
    adjusted <- run_model(params, settings)
    unadjusted <- run_model(flat, settings)
    expect_identical(adjusted$trace, unadjusted$trace)

    unadjusted_qalys <- c(new_treatment = NA_real_, standard_care = NA_real_)
    for (strategy in c("new_treatment", "standard_care")) {
      label <- paste(application, strategy)
      trace <- trace_for(unadjusted, strategy)
      unadjusted_totals <- totals_for(unadjusted, strategy)
      adjusted_totals <- totals_for(adjusted, strategy)

      # Sick utility 0.74 and Sicker utility 0.54 throughout, discounted at 3.5%
      unadjusted_qalys[[strategy]] <- 0.74 * discounted_years(trace, sick_states, 0.035) +
        0.54 * discounted_years(trace, "sicker", 0.035)
      expect_equal(unadjusted_totals$qalys, unadjusted_qalys[[strategy]], tolerance = 1e-12, info = label)

      # The general-population utility in the NICE DSU file falls with age
      expect_lt(adjusted_totals$qalys, unadjusted_totals$qalys, label = label)
      expect_equal(dplyr::select(adjusted_totals, -qalys), dplyr::select(unadjusted_totals, -qalys), info = label)
    }

    # Incremental results: only QALYs and the results built on them change
    expect_equal(unadjusted$incremental$qalys, unadjusted_qalys[["new_treatment"]] - unadjusted_qalys[["standard_care"]],
                 tolerance = 1e-12, info = application)
    built_on_qalys <- c("qalys", "icer", "net_monetary_benefit_25000", "net_monetary_benefit_35000")
    expect_equal(adjusted$incremental[setdiff(names(adjusted$incremental), built_on_qalys)],
                 unadjusted$incremental[setdiff(names(unadjusted$incremental), built_on_qalys)], info = application)
  }
})

test_that("age adjustment applies to the utility of every living state, held constant within each year of age and discounted with it (test 11)", {
  params <- load_test_parameters()
  params$utility_sick <- 0.74
  params$sicker_utility_decrement <- 0.20
  params$proportion_female <- 0.3
  params <- with_general_population_utility(
    params,
    female = function(age) 0.90 - 0.006 * (age - 55),
    male = function(age) 0.95 - 0.004 * (age - 55)
  )
  results <- run_model(params)

  # Age adjustment of each monthly cycle, from the completed age at its start
  completed_age <- 55 + (0:539) %/% 12
  general_population <- function(age) 0.3 * (0.90 - 0.006 * (age - 55)) + 0.7 * (0.95 - 0.004 * (age - 55))
  adjustment <- general_population(completed_age) / general_population(55)

  for (strategy in c("new_treatment", "standard_care")) {
    trace <- trace_for(results, strategy)
    expect_equal(
      totals_for(results, strategy)$qalys,
      0.74 * discounted_years(trace, sick_states, 0.035, adjustment) +
        0.54 * discounted_years(trace, "sicker", 0.035, adjustment),
      tolerance = 1e-12, info = strategy
    )
  }
})

test_that("a general-population utility missing for an age the model reaches stops the run", {
  params <- load_test_parameters()
  params$general_population_utility <- params$general_population_utility[params$general_population_utility$age <= 80, ]

  expect_error(run_model(params), "There is no general-population utility for age 81")
})

test_that("with both discount rates at 0%, discounted totals equal undiscounted totals (test 7)", {
  params <- with_known_costs_and_utilities(load_test_parameters())

  for (application in c("on_treatment", "itt")) {
    settings <- settings_with(treatment_effect_application = application,
                              discount_rate_costs = 0, discount_rate_qalys = 0)
    results <- run_model(params, settings)

    for (strategy in c("new_treatment", "standard_care")) {
      label <- paste(application, strategy)
      trace <- trace_for(results, strategy)
      totals <- totals_for(results, strategy)

      # Undiscounted years in each group of states, summed by hand from the trace
      on_new_treatment <- undiscounted_years(trace, "sick_on_new_treatment")
      sick <- undiscounted_years(trace, c("sick_on_new_treatment", "sick_off_new_treatment"))
      sicker <- undiscounted_years(trace, "sicker")

      expect_equal(totals$life_years_discounted, totals$life_years_undiscounted, tolerance = 1e-12, info = label)
      expect_equal(totals$cost_new_treatment_acquisition, 6000 * on_new_treatment, tolerance = 1e-12, info = label)
      expect_equal(totals$cost_new_treatment_monitoring, 150 * on_new_treatment, tolerance = 1e-12, info = label)
      expect_equal(totals$cost_standard_care_drugs, 800 * (sick + sicker), tolerance = 1e-12, info = label)
      expect_equal(totals$cost_health_care_sick, 2000 * sick, tolerance = 1e-12, info = label)
      expect_equal(totals$cost_health_care_sicker, 9500 * sicker, tolerance = 1e-12, info = label)
      expect_equal(
        totals$cost_total,
        (6000 + 150) * on_new_treatment + 800 * (sick + sicker) + 2000 * sick + 9500 * sicker,
        tolerance = 1e-12, info = label
      )
      # Sicker utility is Sick utility minus the decrement: 0.74 - 0.20
      expect_equal(totals$qalys, 0.74 * sick + 0.54 * sicker, tolerance = 1e-12, info = label)
    }
  }
})

test_that("the new treatment's costs follow actual treatment under both treatment-effect applications", {
  params <- load_test_parameters()
  params$cost_new_treatment_monitoring <- 150
  on_treatment <- totals_for(run_model(params, settings_with(treatment_effect_application = "on_treatment")), "new_treatment")
  itt <- totals_for(run_model(params, settings_with(treatment_effect_application = "itt")), "new_treatment")

  # Under ITT application the treatment effect is kept after discontinuation,
  # so health is better, but the new treatment's costs still stop there.
  expect_gt(itt$qalys, on_treatment$qalys)
  expect_equal(itt$cost_new_treatment_acquisition, on_treatment$cost_new_treatment_acquisition, tolerance = 1e-12)
  expect_equal(itt$cost_new_treatment_monitoring, on_treatment$cost_new_treatment_monitoring, tolerance = 1e-12)

  # Without discontinuation, the new treatment's costs would be higher.
  params$discontinuation_probability_12_months <- 0
  no_discontinuation <- totals_for(run_model(params), "new_treatment")
  expect_gt(no_discontinuation$cost_new_treatment_acquisition, on_treatment$cost_new_treatment_acquisition)
  expect_gt(no_discontinuation$cost_new_treatment_monitoring, on_treatment$cost_new_treatment_monitoring)
})

test_that("with the treatment effect set to HR 1, both strategies give identical life years and QALYs (test 3)", {
  params <- load_test_parameters()
  params$treatment_effect_hr <- 1

  for (application in c("on_treatment", "itt")) {
    results <- run_model(params, settings_with(treatment_effect_application = application))
    new_treatment <- totals_for(results, "new_treatment")
    standard_care <- totals_for(results, "standard_care")

    for (outcome in c("life_years_undiscounted", "life_years_discounted", "qalys", "proportion_alive_at_horizon")) {
      expect_equal(new_treatment[[outcome]], standard_care[[outcome]], tolerance = 1e-12, info = paste(application, outcome))
    }
    # The new treatment still costs money while it is taken
    expect_gt(new_treatment$cost_total, standard_care$cost_total)
  }
})

test_that("with discontinuation, ITT application gives at least as many life years and QALYs as on-treatment application (test 4)", {
  params <- load_test_parameters()
  on_treatment <- totals_for(run_model(params, settings_with(treatment_effect_application = "on_treatment")), "new_treatment")
  itt <- totals_for(run_model(params, settings_with(treatment_effect_application = "itt")), "new_treatment")

  # Strictly more: with the default rate, some patients discontinue and keep
  # the treatment effect only under ITT application.
  expect_gt(itt$life_years_undiscounted, on_treatment$life_years_undiscounted)
  expect_gt(itt$life_years_discounted, on_treatment$life_years_discounted)
  expect_gt(itt$qalys, on_treatment$qalys)
})

test_that("incremental results are the new-treatment strategy minus the standard-care strategy, with the ICER and net monetary benefit at GBP 25,000 and 35,000 per QALY", {
  params <- load_test_parameters()
  params$cost_new_treatment_monitoring <- 150
  results <- run_model(params)
  new_treatment <- totals_for(results, "new_treatment")
  standard_care <- totals_for(results, "standard_care")
  incremental <- results$incremental

  expect_equal(nrow(incremental), 1)
  differences <- c(
    "cost_new_treatment_acquisition", "cost_new_treatment_monitoring", "cost_standard_care_drugs",
    "cost_health_care_sick", "cost_health_care_sicker", "cost_total",
    "life_years_undiscounted", "life_years_discounted", "qalys"
  )
  for (column in differences) {
    expect_equal(incremental[[column]], new_treatment[[column]] - standard_care[[column]], tolerance = 1e-12, info = column)
  }

  # In the base case the new treatment costs more and gains QALYs, so the ICER
  # is the extra cost per QALY gained.
  extra_costs <- new_treatment$cost_total - standard_care$cost_total
  qalys_gained <- new_treatment$qalys - standard_care$qalys
  expect_gt(extra_costs, 0)
  expect_gt(qalys_gained, 0)
  expect_equal(incremental$icer, extra_costs / qalys_gained, tolerance = 1e-12)
  expect_equal(incremental$net_monetary_benefit_25000, 25000 * qalys_gained - extra_costs, tolerance = 1e-12)
  expect_equal(incremental$net_monetary_benefit_35000, 35000 * qalys_gained - extra_costs, tolerance = 1e-12)
})

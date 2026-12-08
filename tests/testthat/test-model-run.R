# Tests of the model run, the main test seam. Reference values come from the
# Z-COHORT paper, the handover workbook or a hand calculation in the test.

state_columns <- c("sick_on_new_treatment", "sick_off_new_treatment", "sicker", "dead")

standard_care_trace <- function(results) {
  results$trace[results$trace$strategy == "standard_care", ]
}

new_treatment_trace <- function(results) {
  results$trace[results$trace$strategy == "new_treatment", ]
}

# The default settings with some changed, as in
# settings_with(treatment_effect_application = "itt").
settings_with <- function(...) {
  modifyList(default_settings(), list(...))
}

test_that("the standard-care trace runs in monthly cycles from diagnosis at 55 to age 100", {
  trace <- standard_care_trace(run_model(load_test_parameters()))

  # 45 years of monthly cycles, plus the starting row
  expect_equal(trace$cycle, 0:540)
  expect_equal(trace$time_since_diagnosis, (0:540) / 12)
  expect_equal(trace$age, 55 + (0:540) / 12)

  # Everyone starts in Sick off new treatment and never enters Sick on new treatment
  expect_equal(unlist(trace[1, state_columns]), c(sick_on_new_treatment = 0, sick_off_new_treatment = 1, sicker = 0, dead = 0))
  expect_true(all(trace$sick_on_new_treatment == 0))
})

test_that("the cohort trace sums to 1, has no negative state and Dead never decreases (test 2)", {
  params <- load_test_parameters()
  all_settings <- expand.grid(
    treatment_effect_application = c("on_treatment", "itt"),
    discontinuation_pattern = c("all_years", "year_1_only"),
    stringsAsFactors = FALSE
  )

  for (i in seq_len(nrow(all_settings))) {
    settings <- do.call(settings_with, as.list(all_settings[i, ]))
    label <- paste(all_settings[i, ], collapse = ", ")
    trace <- run_model(params, settings)$trace
    expect_setequal(unique(trace$strategy), c("new_treatment", "standard_care"))

    for (strategy_trace in split(trace, trace$strategy)) {
      occupancy <- as.matrix(strategy_trace[, state_columns])
      expect_equal(rowSums(occupancy), rep(1, nrow(occupancy)), tolerance = 1e-12, info = label)
      expect_true(all(occupancy >= 0), info = label)
      expect_true(all(diff(strategy_trace$dead) >= 0), info = label)
    }
  }
})

test_that("the progression baseline is chosen by name in the parameter set", {
  params <- load_test_parameters()
  params$progression_baseline <- "gompertz"

  expect_error(run_model(params), "Unknown progression baseline 'gompertz'")
})

test_that("the discontinuation hazard is chosen by name in the parameter set", {
  params <- load_test_parameters()
  params$discontinuation_hazard <- "weibull"

  expect_error(run_model(params), "Unknown discontinuation hazard 'weibull'")
})

test_that("with no deaths, standard-care progression reproduces the Z-COHORT Weibull (test 1)", {
  params <- load_test_parameters()
  params$hr_death_sick <- 0
  params$hr_death_sicker <- 0

  trace <- standard_care_trace(run_model(params))
  sick <- trace$sick_on_new_treatment + trace$sick_off_new_treatment

  # Z-COHORT: 53.3% progressed by 5 years
  expect_lt(abs(sick[trace$cycle == 60] - 0.467), 0.001)

  # Z-COHORT: median time to progression 4.68 years, interpolated between cycles
  median_time <- approx(x = sick, y = trace$time_since_diagnosis, xout = 0.5)$y
  expect_lt(abs(median_time - 4.68), 1 / 12)
})

test_that("with no progression, Sick survival follows the life table with HR 2.0 (test 5)", {
  params <- load_test_parameters()
  params$progression_weibull_lambda <- 0
  params$hr_death_sick <- 2.0

  trace <- standard_care_trace(run_model(params))
  sick <- trace$sick_on_new_treatment + trace$sick_off_new_treatment

  # The annual probability of death q is held constant within each year of age,
  # so surviving one month at HR 2.0 has probability (1 - q)^(2.0 / 12).
  life_table <- read_handover_life_table()
  q <- life_table$`Annual probability of death`[match(55:99, life_table$`Age (years)`)]
  expected_survival <- c(1, cumprod(rep((1 - q)^(2.0 / 12), each = 12)))

  expect_equal(sick, expected_survival, tolerance = 1e-12)
  expect_true(all(trace$sicker == 0))
})

test_that("in the first cycle, progression and death compete through their cumulative hazards (test 6)", {
  params <- load_test_parameters()
  params$progression_weibull_lambda <- 0.080
  params$progression_weibull_gamma <- 1.40
  params$hr_death_sick <- 2.0

  first_cycle <- standard_care_trace(run_model(params))[2, ]

  # Cumulative hazards over the first month, from the inputs
  life_table <- read_handover_life_table()
  q_55 <- life_table$`Annual probability of death`[life_table$`Age (years)` == 55]
  progression <- 0.080 * (1 / 12)^1.40 - 0
  death <- 2.0 * -log(1 - q_55) * (1 / 12)
  leaving <- 1 - exp(-(progression + death))

  # Nothing enters Sick off new treatment in the standard-care strategy
  expect_equal(1 - first_cycle$sick_off_new_treatment, leaving, tolerance = 1e-12)
  # The exits are split in proportion to their cumulative hazards
  expect_equal(first_cycle$sicker, leaving * progression / (progression + death), tolerance = 1e-12)
  expect_equal(first_cycle$dead, leaving * death / (progression + death), tolerance = 1e-12)
})

test_that("in the first cycle of the new-treatment strategy, Sick on new treatment loses 1 - exp(-sum of the three cumulative hazards) (test 6)", {
  params <- load_test_parameters()
  params$progression_weibull_lambda <- 0.080
  params$progression_weibull_gamma <- 1.40
  params$treatment_effect_hr <- 0.65
  params$discontinuation_probability_12_months <- 0.18
  params$hr_death_sick <- 2.0

  trace <- new_treatment_trace(run_model(params))

  # Everyone starts in Sick on new treatment
  expect_equal(unlist(trace[1, state_columns]), c(sick_on_new_treatment = 1, sick_off_new_treatment = 0, sicker = 0, dead = 0))

  # Cumulative hazards of the three exits over the first month, from the inputs
  life_table <- read_handover_life_table()
  q_55 <- life_table$`Annual probability of death`[life_table$`Age (years)` == 55]
  progression <- 0.65 * (0.080 * (1 / 12)^1.40 - 0)
  discontinuation <- -log(1 - 0.18) * (1 / 12)
  death <- 2.0 * -log(1 - q_55) * (1 / 12)

  # Nothing enters Sick on new treatment, so the proportion that has left it is
  # 1 minus its occupancy at the end of the cycle.
  expect_equal(1 - trace$sick_on_new_treatment[2], 1 - exp(-(progression + discontinuation + death)), tolerance = 1e-12)

  # Progression and death compete, split in proportion to their cumulative
  # hazards. Discontinuation then moves those still in Sick on new treatment
  # (decisions record, section 3.5).
  leaving_by_progression_or_death <- 1 - exp(-(progression + death))
  expect_equal(trace$sicker[2], leaving_by_progression_or_death * progression / (progression + death), tolerance = 1e-12)
  expect_equal(trace$dead[2], leaving_by_progression_or_death * death / (progression + death), tolerance = 1e-12)
  expect_equal(trace$sick_off_new_treatment[2], exp(-(progression + death)) * (1 - exp(-discontinuation)), tolerance = 1e-12)
})

test_that("the treatment effect applies in Sick on new treatment, and also in Sick off new treatment under ITT application", {
  params <- load_test_parameters()
  params$progression_weibull_lambda <- 0.080
  params$progression_weibull_gamma <- 1.40
  params$treatment_effect_hr <- 0.65
  params$discontinuation_probability_12_months <- 0.18
  # With no deaths, progression is the only change in health
  params$hr_death_sick <- 0
  params$hr_death_sicker <- 0

  # Cumulative hazards over the first two months, from the inputs
  baseline_month_1 <- 0.080 * (1 / 12)^1.40
  baseline_month_2 <- 0.080 * (2 / 12)^1.40 - baseline_month_1
  discontinuation_per_month <- -log(1 - 0.18) / 12

  # End of month 1: everyone started on the new treatment, with HR 0.65
  sicker_month_1 <- 1 - exp(-0.65 * baseline_month_1)
  sick_on_month_1 <- exp(-(0.65 * baseline_month_1 + discontinuation_per_month))
  sick_off_month_1 <- exp(-0.65 * baseline_month_1) * (1 - exp(-discontinuation_per_month))

  # HR for progression in Sick off new treatment under each application
  hr_off_new_treatment <- c(on_treatment = 1, itt = 0.65)

  for (application in names(hr_off_new_treatment)) {
    trace <- new_treatment_trace(run_model(params, settings_with(treatment_effect_application = application)))

    # In month 2, Sicker gains 1 - exp(-HR x baseline) of each Sick state
    expected_sicker_month_2 <- sicker_month_1 +
      sick_on_month_1 * (1 - exp(-0.65 * baseline_month_2)) +
      sick_off_month_1 * (1 - exp(-hr_off_new_treatment[[application]] * baseline_month_2))
    expect_equal(trace$sicker[3], expected_sicker_month_2, tolerance = 1e-12, info = application)
  }

  # On-treatment application is the default (ADR 0001)
  expect_identical(run_model(params)$trace, run_model(params, settings_with(treatment_effect_application = "on_treatment"))$trace)
})

test_that("the treatment effect never applies in the standard-care strategy", {
  params <- load_test_parameters()
  no_effect <- params
  no_effect$treatment_effect_hr <- 1

  for (application in c("on_treatment", "itt")) {
    settings <- settings_with(treatment_effect_application = application)
    expect_identical(standard_care_trace(run_model(params, settings)), standard_care_trace(run_model(no_effect, settings)))
  }
})

test_that("an unknown treatment-effect application is refused", {
  settings <- settings_with(treatment_effect_application = "per_protocol")

  expect_error(run_model(load_test_parameters(), settings), "Unknown treatment-effect application 'per_protocol'")
})

test_that("discontinuation reproduces the 12-month proportion, and stops after 12 months when restricted to year 1", {
  params <- load_test_parameters()
  params$discontinuation_probability_12_months <- 0.18
  # Discontinuation is then the only way out of Sick on new treatment
  params$progression_weibull_lambda <- 0
  params$hr_death_sick <- 0

  all_years <- new_treatment_trace(run_model(params, settings_with(discontinuation_pattern = "all_years")))
  year_1_only <- new_treatment_trace(run_model(params, settings_with(discontinuation_pattern = "year_1_only")))
  up_to_12_months <- all_years$cycle <= 12
  from_12_months <- all_years$cycle >= 12

  # Z-TRIAL: 54 of 300 discontinued within 12 months
  expect_equal(all_years$sick_on_new_treatment[all_years$cycle == 12], 1 - 54 / 300, tolerance = 1e-12)
  expect_equal(year_1_only$sick_on_new_treatment[up_to_12_months], all_years$sick_on_new_treatment[up_to_12_months], tolerance = 1e-12)

  # Year 1 only: nobody discontinues after 12 months
  expect_equal(year_1_only$sick_on_new_treatment[from_12_months], rep(1 - 54 / 300, sum(from_12_months)), tolerance = 1e-12)
  # All years: the same proportion of those still on the new treatment discontinue each year
  expect_equal(all_years$sick_on_new_treatment[all_years$cycle == 24], (1 - 54 / 300)^2, tolerance = 1e-12)

  # Discontinuation in all years is the default
  expect_identical(run_model(params)$trace, run_model(params, settings_with(discontinuation_pattern = "all_years"))$trace)
})

test_that("an unknown discontinuation pattern is refused", {
  settings <- settings_with(discontinuation_pattern = "year_2_only")

  expect_error(run_model(load_test_parameters(), settings), "Unknown discontinuation pattern 'year_2_only'")
})

test_that("with the treatment effect set to HR 1, both strategies have identical health outcomes (test 3)", {
  params <- load_test_parameters()
  params$treatment_effect_hr <- 1
  alive <- function(trace) trace$sick_on_new_treatment + trace$sick_off_new_treatment + trace$sicker

  for (application in c("on_treatment", "itt")) {
    results <- run_model(params, settings_with(treatment_effect_application = application))
    new_treatment <- new_treatment_trace(results)
    standard_care <- standard_care_trace(results)

    # Discontinuation still moves people from Sick on to Sick off new treatment,
    # but with HR 1 the two Sick states have the same progression and death
    # hazards, so it changes nothing about health.
    expect_gt(max(new_treatment$sick_off_new_treatment), 0)
    expect_equal(alive(new_treatment), alive(standard_care), tolerance = 1e-12, info = application)
    expect_equal(new_treatment$sicker, standard_care$sicker, tolerance = 1e-12, info = application)
    expect_equal(new_treatment$dead, standard_care$dead, tolerance = 1e-12, info = application)
  }
})

test_that("with no discontinuation, on-treatment and ITT application give identical traces (test 4)", {
  params <- load_test_parameters()
  params$discontinuation_probability_12_months <- 0
  on_treatment <- settings_with(treatment_effect_application = "on_treatment")
  itt <- settings_with(treatment_effect_application = "itt")

  expect_identical(run_model(params, on_treatment)$trace, run_model(params, itt)$trace)
})

test_that("with discontinuation, ITT application keeps at least as many Sick as on-treatment application (test 4)", {
  params <- load_test_parameters()
  on_treatment <- settings_with(treatment_effect_application = "on_treatment")
  itt <- settings_with(treatment_effect_application = "itt")
  sick <- function(trace) trace$sick_on_new_treatment + trace$sick_off_new_treatment

  extra_sick_with_itt <- sick(new_treatment_trace(run_model(params, itt))) -
    sick(new_treatment_trace(run_model(params, on_treatment)))

  # In every cycle, allowing for rounding, and strictly more once anyone has discontinued
  expect_true(all(extra_sick_with_itt >= -1e-15))
  expect_gt(max(extra_sick_with_itt), 0)
})

# Tests of the model run, the main test seam. Reference values come from the
# Z-COHORT paper, the handover workbook or a hand calculation in the test.

state_columns <- c("sick_on_new_treatment", "sick_off_new_treatment", "sicker", "dead")

standard_care_trace <- function(results) {
  results$trace[results$trace$strategy == "standard_care", ]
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
  trace <- run_model(load_test_parameters())$trace

  for (strategy_trace in split(trace, trace$strategy)) {
    occupancy <- as.matrix(strategy_trace[, state_columns])
    expect_equal(rowSums(occupancy), rep(1, nrow(occupancy)), tolerance = 1e-12)
    expect_true(all(occupancy >= 0))
    expect_true(all(diff(strategy_trace$dead) >= 0))
  }
})

test_that("the progression baseline is chosen by name in the parameter set", {
  params <- load_test_parameters()
  params$progression_baseline <- "gompertz"

  expect_error(run_model(params), "Unknown progression baseline 'gompertz'")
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

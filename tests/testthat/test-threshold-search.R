# Test 10 (threshold search): the threshold search, used through its public
# interface. Each value it finds is checked by putting it back into the model
# run, so the reference is the threshold itself, never the search's own sums.

# The model run's ICER with one parameter set to a value.
icer_with <- function(params, parameter, value, settings = default_settings()) {
  params[[parameter]] <- value
  run_model(params, settings)$incremental$icer
}

test_that("putting each Sicker utility decrement found back into the model run gives an ICER within GBP 1 of the threshold (test 10)", {
  params <- load_test_parameters()
  # In the base case the ICER stays above GBP 35,000 per QALY for every
  # decrement from 0 to 0.74. A cheaper new treatment brings both thresholds
  # inside that range.
  params$cost_new_treatment_acquisition <- 3000

  for (threshold in c(25000, 35000)) {
    found <- threshold_search(params, default_settings(), "sicker_utility_decrement", threshold, c(0, 0.74))

    expect_true(found$crossing, info = threshold)
    expect_lt(abs(icer_with(params, "sicker_utility_decrement", found$value) - threshold), 1)
  }
})

test_that("putting each annual monitoring cost found back into the model run gives an ICER within GBP 1 of the threshold (test 10)", {
  params <- load_test_parameters()
  # In the base case the ICER is above both thresholds already at GBP 0. A
  # cheaper new treatment puts it below both, so that a monitoring cost raises
  # it through each.
  params$cost_new_treatment_acquisition <- 2000

  for (threshold in c(25000, 35000)) {
    found <- threshold_search(params, default_settings(), "cost_new_treatment_monitoring", threshold, c(0, 10000))

    expect_true(found$crossing, info = threshold)
    expect_lt(abs(icer_with(params, "cost_new_treatment_monitoring", found$value) - threshold), 1)
  }
})

test_that("when the ICER already exceeds a threshold at a monitoring cost of GBP 0, the result is no crossing", {
  params <- load_test_parameters()
  expect_gt(icer_with(params, "cost_new_treatment_monitoring", 0), 35000)

  for (threshold in c(25000, 35000)) {
    found <- threshold_search(params, default_settings(), "cost_new_treatment_monitoring", threshold, c(0, 10000))

    expect_false(found$crossing, info = threshold)
    expect_identical(found$value, NA_real_, info = threshold)
  }
})

test_that("a threshold the ICER never reaches within the search range returns no crossing, not a number (test 10)", {
  params <- load_test_parameters()

  # In the base case the ICER lies between about GBP 37,000 and 178,000 per QALY
  # for every decrement from 0 to 0.74: it never falls to GBP 1,000 and never
  # rises to GBP 1,000,000.
  for (unreachable in c(1000, 1e6)) {
    found <- threshold_search(params, default_settings(), "sicker_utility_decrement", unreachable, c(0, 0.74))

    expect_false(found$crossing, info = unreachable)
    expect_identical(found$value, NA_real_, info = unreachable)
  }
})

test_that("a parameter that is not a number in the parameter set is refused, rather than reported as no crossing", {
  params <- load_test_parameters()

  # Misspelt, the name would add a value the model never reads, and the ICER
  # would not move at all.
  expect_error(
    threshold_search(params, default_settings(), "sicker_utility_decrment", 25000, c(0, 0.74)),
    "'sicker_utility_decrment' is not a number in the parameter set"
  )
  expect_error(
    threshold_search(params, default_settings(), "progression_baseline", 25000, c(0, 1)),
    "'progression_baseline' is not a number in the parameter set"
  )
})

test_that("a search range that is not two increasing numbers is refused", {
  params <- load_test_parameters()

  for (search_range in list(c(0.74, 0), 0.74, c(0, NA))) {
    expect_error(
      threshold_search(params, default_settings(), "sicker_utility_decrement", 25000, search_range),
      "The search range must be two numbers, from the lower to the upper",
      info = format(search_range)
    )
  }
})

test_that("the search reports the ICER at each end of its range, so that a missing crossing shows how far the ICER moves", {
  params <- load_test_parameters()
  settings <- settings_with(treatment_effect_application = "itt")

  found <- threshold_search(params, settings, "sicker_utility_decrement", 35000, c(0.1, 0.6))

  expect_equal(found$icer_at_search_from, icer_with(params, "sicker_utility_decrement", 0.1, settings), tolerance = 1e-12)
  expect_equal(found$icer_at_search_to, icer_with(params, "sicker_utility_decrement", 0.6, settings), tolerance = 1e-12)
  # The settings are used throughout: under ITT application the base-case ICER
  # is below GBP 35,000 per QALY, so the decrement crosses it inside this range.
  expect_true(found$crossing)
  expect_lt(abs(icer_with(params, "sicker_utility_decrement", found$value, settings) - 35000), 1)
})

# Test 9 (PSA draws) and the PSA runner, used through its public interface.
# Reference values come from the parameter table as written, which test 8
# checks against the handover workbook and the Z-COHORT paper, never from the
# loader's distribution definitions.

# The PSA at its default number of runs (5,000) and seed. It takes a few
# minutes, so it runs once and the tests that need it share it.
default_psa <- local({
  psa <- NULL
  function() {
    if (is.null(psa)) {
      psa <<- run_psa(load_test_parameters(), default_settings())
    }
    psa
  }
})

# The row of the parameter table for one parameter.
parameter_row <- function(name) {
  parameter_table <- read_parameter_csv()
  row <- parameter_table[parameter_table$name == name, ]
  testthat::expect_equal(nrow(row), 1, info = name)
  row
}

# A sample's mean and SD match the expected mean and SD within Monte Carlo
# error, taken as four standard errors of each. The standard error of a
# sample SD is about SD / sqrt(2 (n - 1)) for a normal distribution, and close
# to that for the near-symmetric beta and gamma distributions sampled here.
expect_mean_and_sd <- function(sample, expected_mean, expected_sd, what) {
  n <- length(sample)
  expect_lt(abs(mean(sample) - expected_mean), 4 * expected_sd / sqrt(n),
            label = paste("Distance of the sample mean of", what, "from", expected_mean))
  expect_lt(abs(stats::sd(sample) - expected_sd), 4 * expected_sd / sqrt(2 * (n - 1)),
            label = paste("Distance of the sample SD of", what, "from", expected_sd))
}

test_that("Weibull log lambda and log gamma are sampled jointly, with the estimates, SEs and correlation of Z-COHORT (test 9)", {
  psa <- default_psa()
  expect_equal(nrow(psa), 5000)

  lambda_row <- parameter_row("progression_weibull_lambda")
  gamma_row <- parameter_row("progression_weibull_gamma")
  log_lambda <- log(psa$progression_weibull_lambda)
  log_gamma <- log(psa$progression_weibull_gamma)

  # Means on the log scale, against the log of the point estimates
  expect_mean_and_sd(log_lambda, log(as.numeric(lambda_row$value)), lambda_row$dist_param_2, "log lambda")
  expect_mean_and_sd(log_gamma, log(as.numeric(gamma_row$value)), gamma_row$dist_param_2, "log gamma")

  correlation <- as.numeric(parameter_row("progression_weibull_log_correlation")$value)
  expect_lt(abs(stats::cor(log_lambda, log_gamma) - correlation), 0.03)
})

test_that("the progression HR and both death HRs are lognormal around their point estimates, sampled independently (test 9)", {
  psa <- default_psa()
  hazard_ratios <- c("treatment_effect_hr", "hr_death_sick", "hr_death_sicker")

  for (name in hazard_ratios) {
    row <- parameter_row(name)
    # Mean on the log scale, against the log of the point estimate
    expect_mean_and_sd(log(psa[[name]]), log(as.numeric(row$value)), row$dist_param_2, paste("log", name))
  }

  # Independent of each other and of the Weibull. For 5,000 independent draws
  # the SE of a correlation is about 1 / sqrt(5000) = 0.014, so each sample
  # correlation should be within about four SEs of 0.
  weibull <- c("progression_weibull_lambda", "progression_weibull_gamma")
  correlations <- stats::cor(log(as.matrix(psa[c(hazard_ratios, weibull)])))
  # Leave out each value's correlation with itself, and the Weibull pair's
  # with each other, which test 9 checks above
  diag(correlations) <- 0
  correlations[weibull, weibull] <- 0
  expect_lt(max(abs(correlations)), 0.06)
})

test_that("discontinuation, health care costs and Sick utility are sampled around their point estimates with their SEs (test 9)", {
  psa <- default_psa()

  # Beta with shape parameters a and b: SD sqrt(a b / ((a + b)^2 (a + b + 1)))
  beta_sd <- function(row) {
    a <- row$dist_param_1
    b <- row$dist_param_2
    sqrt(a * b / ((a + b)^2 * (a + b + 1)))
  }

  # 54 of 300 patients discontinued within 12 months: beta(54, 246), whose mean
  # is the point estimate 0.18. The model run turns each draw into a rate.
  discontinuation <- parameter_row("discontinuation_probability_12_months")
  expect_mean_and_sd(psa$discontinuation_probability_12_months, as.numeric(discontinuation$value),
                     beta_sd(discontinuation), "the 12-month discontinuation probability")

  # Gamma, with the table's mean and SE
  for (name in c("cost_health_care_sick", "cost_health_care_sicker")) {
    row <- parameter_row(name)
    expect_mean_and_sd(psa[[name]], as.numeric(row$value), row$dist_param_2, name)
  }

  # Beta, with shape parameters matched to the mean 0.74 and SE 0.02 (test 8)
  utility <- parameter_row("utility_sick")
  expect_mean_and_sd(psa$utility_sick, as.numeric(utility$value), beta_sd(utility), "Sick utility")
})

# The parameters sampled in the PSA (decisions record, section 7). Every other
# parameter is fixed.
sampled_parameters <- c(
  "progression_weibull_lambda", "progression_weibull_gamma",
  "treatment_effect_hr", "hr_death_sick", "hr_death_sicker",
  "discontinuation_probability_12_months",
  "cost_health_care_sick", "cost_health_care_sicker",
  "utility_sick"
)

test_that("only the parameters in the decisions record are sampled, and each run returns its sampled values", {
  params <- load_test_parameters()
  psa <- run_psa(params, default_settings(), n_runs = 3, seed = 1)

  # Any parameter of the parameter set among the columns is a sampled value.
  # Acquisition and standard care drug costs, the monitoring cost, the Sicker
  # utility decrement, age, the share of women, the life table and the
  # general-population utility are not among them.
  expect_setequal(intersect(names(psa), names(params)), sampled_parameters)
  expect_equal(psa$run, 1:3)
})

test_that("each run's results are the model run with that run's sampled values and every other parameter at its point value", {
  params <- load_test_parameters()
  # Settings other than the defaults, to show that every run uses the settings
  # given, discount rates included
  settings <- settings_with(treatment_effect_application = "itt", discount_rate_costs = 0.015)
  psa <- run_psa(params, settings, n_runs = 3, seed = 1)

  # Each result of the model run, and the stem of its columns in the PSA
  result_stems <- c(
    cost_total = "cost",
    life_years_undiscounted = "life_years_undiscounted",
    life_years_discounted = "life_years_discounted",
    qalys = "qalys"
  )

  for (run in 1:3) {
    run_params <- params
    for (name in sampled_parameters) {
      run_params[[name]] <- psa[[name]][run]
    }
    expected <- run_model(run_params, settings)
    new_treatment <- totals_for(expected, "new_treatment")
    standard_care <- totals_for(expected, "standard_care")

    for (result in names(result_stems)) {
      stem <- result_stems[[result]]
      label <- paste("run", run, result)
      expect_equal(psa[[paste0(stem, "_new_treatment_strategy")]][run], new_treatment[[result]], info = label)
      expect_equal(psa[[paste0(stem, "_standard_care_strategy")]][run], standard_care[[result]], info = label)
      expect_equal(psa[[paste0("incremental_", stem)]][run], expected$incremental[[result]], info = label)
    }
    for (column in c("net_monetary_benefit_25000", "net_monetary_benefit_35000")) {
      expect_equal(psa[[column]][run], expected$incremental[[column]], info = paste("run", run, column))
    }
  }

  # The sampled values do vary between runs
  expect_equal(length(unique(psa$treatment_effect_hr)), 3)
})

test_that("the same seed gives identical results, and a different seed different ones", {
  params <- load_test_parameters()
  first <- run_psa(params, default_settings(), n_runs = 2, seed = 42)

  # Random numbers drawn in between do not change the result
  stats::runif(10)
  expect_identical(run_psa(params, default_settings(), n_runs = 2, seed = 42), first)

  # Nor does another kind of random number generator in the session
  previous_kinds <- RNGkind("Wichmann-Hill", "Box-Muller")
  on.exit(do.call(RNGkind, as.list(previous_kinds)), add = TRUE)
  expect_identical(run_psa(params, default_settings(), n_runs = 2, seed = 42), first)

  other_seed <- run_psa(params, default_settings(), n_runs = 2, seed = 43)
  expect_false(any(other_seed$treatment_effect_hr %in% first$treatment_effect_hr))
  expect_false(any(other_seed$incremental_qalys %in% first$incremental_qalys))
})

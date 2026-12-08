# The probabilistic sensitivity analysis (decisions record, section 7).

#' Run the PSA
#'
#' Takes a parameter set (from `load_parameters()`), settings, the number of
#' runs and a seed. Each run's values of the sampled parameters are drawn from
#' the distribution definitions in the parameter set (`params$distributions`),
#' and the model is run with them. Every other parameter stays at its point
#' value, and every run uses the same settings. The same seed gives the same
#' draws and so the same results.
#'
#' The point values of the sampled parameters are not used: to change how one
#' is sampled, change its distribution definition.
#'
#' Returns a tibble with one row per run: `run`, then each sampled value, named
#' as in the parameter set, then the run's results. Costs and QALYs are
#' discounted, and QALYs adjusted for age, as in `run_model()`:
#'
#' - `cost_new_treatment_strategy` and `cost_standard_care_strategy`: total
#'   costs;
#' - `life_years_undiscounted_*` and `life_years_discounted_*`, for each
#'   strategy;
#' - `qalys_new_treatment_strategy` and `qalys_standard_care_strategy`;
#' - `incremental_cost`, `incremental_life_years_undiscounted`,
#'   `incremental_life_years_discounted` and `incremental_qalys`: the
#'   new-treatment strategy minus the standard-care strategy;
#' - the incremental net monetary benefit at each cost-effectiveness threshold
#'   in the settings, as `net_monetary_benefit_25000` and so on.
run_psa <- function(params, settings = default_settings(), n_runs = 5000, seed = 20261208) {
  sampled <- draw_psa_values(params$distributions, n_runs, seed)

  results <- lapply(seq_len(n_runs), function(run) {
    run_params <- params
    for (name in names(sampled)) {
      run_params[[name]] <- sampled[[name]][run]
    }
    psa_run_results(run_model(run_params, settings), settings)
  })

  tibble::tibble(run = seq_len(n_runs), sampled, dplyr::bind_rows(results))
}

# The results of one PSA run, from the model run, as one row.
psa_run_results <- function(results, settings) {
  new_treatment <- results$totals[results$totals$strategy == "new_treatment", ]
  standard_care <- results$totals[results$totals$strategy == "standard_care", ]
  incremental <- results$incremental

  tibble::tibble(
    cost_new_treatment_strategy = new_treatment$cost_total,
    cost_standard_care_strategy = standard_care$cost_total,
    life_years_undiscounted_new_treatment_strategy = new_treatment$life_years_undiscounted,
    life_years_undiscounted_standard_care_strategy = standard_care$life_years_undiscounted,
    life_years_discounted_new_treatment_strategy = new_treatment$life_years_discounted,
    life_years_discounted_standard_care_strategy = standard_care$life_years_discounted,
    qalys_new_treatment_strategy = new_treatment$qalys,
    qalys_standard_care_strategy = standard_care$qalys,
    incremental_cost = incremental$cost_total,
    incremental_life_years_undiscounted = incremental$life_years_undiscounted,
    incremental_life_years_discounted = incremental$life_years_discounted,
    incremental_qalys = incremental$qalys,
    incremental[net_monetary_benefit_column(settings$cost_effectiveness_thresholds)]
  )
}

# Draws `n_runs` values of every parameter that has a distribution definition,
# one column per parameter. The seed, and R's default kinds of random number
# generator, are set only while drawing: the draws do not depend on the kinds
# in use in the session, and the state of the generator outside is left as it
# was.
draw_psa_values <- function(distributions, n_runs, seed) {
  draw_all <- function() {
    lapply(distributions, function(definition) {
      sampler <- choose_by_name(psa_samplers, definition$distribution, "PSA distribution")
      values <- matrix(sampler(definition, n_runs), nrow = n_runs)
      colnames(values) <- definition$parameters
      values
    })
  }
  draws <- withr::with_seed(
    seed, draw_all(),
    .rng_kind = "default", .rng_normal_kind = "default", .rng_sample_kind = "default"
  )
  tibble::as_tibble(do.call(cbind, unname(draws)))
}

# Samplers for each distribution in the parameter table. Each takes a
# distribution definition and the number of runs, and returns one value per run
# of each parameter the definition gives values to, as one column per
# parameter.
psa_samplers <- list(
  beta = function(definition, n_runs) {
    stats::rbeta(n_runs, shape1 = definition$shape_1, shape2 = definition$shape_2)
  },
  # Shape and scale matched to the mean and SE: the mean is shape x scale and
  # the variance shape x scale^2.
  gamma = function(definition, n_runs) {
    shape <- (definition$mean / definition$se)^2
    scale <- definition$se^2 / definition$mean
    stats::rgamma(n_runs, shape = shape, scale = scale)
  },
  lognormal = function(definition, n_runs) {
    exp(stats::rnorm(n_runs, mean = definition$log_mean, sd = definition$log_se))
  },
  # The logs of the two parameters are bivariate normal, with the correlation
  # between them, so the pair is never sampled independently.
  bivariate_lognormal = function(definition, n_runs) {
    log_se <- definition$log_se
    correlation <- matrix(c(1, definition$log_correlation, definition$log_correlation, 1), nrow = 2)
    covariance <- diag(log_se) %*% correlation %*% diag(log_se)
    exp(MASS::mvrnorm(n_runs, mu = definition$log_mean, Sigma = covariance))
  }
)

#' Cost-effectiveness acceptability curve
#'
#' Takes the PSA runs from `run_psa()` and cost-effectiveness thresholds in GBP
#' per QALY. Returns one row per threshold with the probability that each
#' strategy is cost-effective there (`new_treatment_strategy` and
#' `standard_care_strategy`): the share of runs in which it has the higher net
#' monetary benefit. The new-treatment strategy has the higher net monetary
#' benefit when its incremental net monetary benefit is above 0. With two
#' strategies the probabilities sum to 1.
acceptability_curve <- function(psa, thresholds) {
  new_treatment_cost_effective <- vapply(thresholds, function(threshold) {
    mean(threshold * psa$incremental_qalys - psa$incremental_cost > 0)
  }, numeric(1))

  tibble::tibble(
    threshold = thresholds,
    new_treatment_strategy = new_treatment_cost_effective,
    standard_care_strategy = 1 - new_treatment_cost_effective
  )
}

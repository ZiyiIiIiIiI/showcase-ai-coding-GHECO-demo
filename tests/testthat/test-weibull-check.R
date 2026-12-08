# The check of the Z-COHORT Weibull against the Z-TRIAL control-arm
# Kaplan–Meier estimates (decisions record, section 3.1; #16).

# The table under question 4 of the PI's reply, read by the test itself so that
# the reference values never come from the model's own loader. A row reads
#   | 0.5 | 292 | 98.0 (95.6 to 99.1) |
# and the first row has no CI: | 0.0 | 300 | 100 |
read_reply_km_table <- function() {
  reply <- readLines(project_path("handover", "replies", "pi-reply.md"), encoding = "UTF-8")

  question_4 <- grep("^4\\. \\*\\*Control-arm Kaplan", reply)
  question_5 <- grep("^5\\. ", reply)
  expect_length(question_4, 1)
  expect_length(question_5, 1)
  answer <- reply[question_4:(question_5 - 1)]

  row_pattern <- "^ *\\| ([0-9.]+) \\| ([0-9]+) \\| ([0-9.]+)(?: \\(([0-9.]+) to ([0-9.]+)\\))? \\|$"
  rows <- regmatches(answer, regexec(row_pattern, answer, perl = TRUE))
  rows <- do.call(rbind, rows[lengths(rows) > 0])

  # An unmatched optional group comes back as "", which as.numeric() turns into
  # NA without a warning
  tibble::tibble(
    years_from_randomisation = as.numeric(rows[, 2]),
    number_at_risk = as.integer(rows[, 3]),
    not_yet_progressed = as.numeric(rows[, 4]) / 100,
    lower_95 = as.numeric(rows[, 5]) / 100,
    upper_95 = as.numeric(rows[, 6]) / 100
  )
}

test_that("the control-arm Kaplan–Meier estimates match the PI's reply to #1 question 4 (test 12)", {
  reply_table <- read_reply_km_table()
  expect_equal(reply_table$years_from_randomisation, seq(0, 4.5, by = 0.5))

  km <- read_control_arm_km(project_path("data", "z-trial-control-arm-km.csv"))

  value_columns <- c("years_from_randomisation", "number_at_risk", "not_yet_progressed", "lower_95", "upper_95")
  expect_equal(km[value_columns], reply_table, ignore_attr = TRUE, tolerance = 1e-12)

  # The CI is not reported at year 0, and is reported at every later time point
  expect_true(all(is.na(km$lower_95[km$years_from_randomisation == 0])))
  expect_true(all(is.na(km$upper_95[km$years_from_randomisation == 0])))
  expect_false(anyNA(km[km$years_from_randomisation > 0, c("lower_95", "upper_95")]))

  expect_true(all(grepl("#1, question 4", km$source, fixed = TRUE)))
})

# Kaplan–Meier estimates made up for the tests: no CI at year 0, the Weibull
# inside the CI at year 1 and above it at year 2.
made_up_km <- tibble::tibble(
  years_from_randomisation = c(0, 1, 2),
  number_at_risk = c(100L, 80L, 50L),
  not_yet_progressed = c(1, 0.95, 0.60),
  lower_95 = c(NA, 0.90, 0.55),
  upper_95 = c(NA, 0.99, 0.65),
  source = "Made up for the test"
)

# Weibull parameters chosen so that S0(t) = exp(-0.1 t^2) is easy to check by
# hand: exp(-0.1) = 0.904837 at 1 year and exp(-0.4) = 0.670320 at 2 years.
simple_weibull_parameters <- function() {
  params <- load_test_parameters()
  params$progression_weibull_lambda <- 0.1
  params$progression_weibull_gamma <- 2
  params
}

test_that("the Weibull check takes the Weibull from the parameter set (test 12)", {
  check <- weibull_check_table(made_up_km, simple_weibull_parameters())

  expect_equal(check$years_from_randomisation, c(0, 1, 2))
  expect_equal(check$weibull_not_yet_progressed, c(1, 0.904837, 0.670320), tolerance = 1e-6)
})

test_that("the Weibull check gives the Weibull minus the Kaplan–Meier estimate, and whether it lies inside the 95% CI (test 12)", {
  check <- weibull_check_table(made_up_km, simple_weibull_parameters())

  expect_equal(check$weibull_minus_km, c(0, -0.045163, 0.070320), tolerance = 1e-6)
  # No CI is reported at year 0, so there is nothing to lie inside
  expect_identical(check$weibull_inside_ci, c(NA, TRUE, FALSE))
})

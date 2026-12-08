# Test 8 (parameters): the hand-written parameter table matches its sources.

# Parameters transcribed from the handover workbook, by their label in its
# "Parameters" sheet.
workbook_labels <- c(
  start_age = "Age at entry",
  treatment_effect_hr = "Hazard ratio for progression, new treatment vs standard care",
  discontinuation_probability_12_months = "Stopped the new treatment within 12 months",
  hr_death_sick = "Hazard ratio for death, Sick vs general population",
  hr_death_sicker = "Hazard ratio for death, Sicker vs general population"
)

# Parameters taken from the Z-COHORT paper extract (Table 2 and section 3.2).
paper_parameters <- c(
  "progression_weibull_lambda", "progression_weibull_gamma", "progression_weibull_log_correlation"
)

# Rows that record a modelling decision rather than a value from the handover.
modelling_choices <- c("progression_baseline", "discontinuation_hazard")

test_that("the parameter table has one row per parameter with every required column", {
  parameter_table <- read_parameter_csv()

  expect_identical(
    names(parameter_table),
    c("name", "value", "unit", "distribution", "dist_param_1", "dist_param_2",
      "source", "notes", "placeholder")
  )
  expect_false(anyDuplicated(parameter_table$name) > 0)
  expect_false(any(is.na(parameter_table$value)))
  expect_false(any(is.na(parameter_table$source)))
  expect_false(any(is.na(parameter_table$placeholder)))
})

test_that("the loader refuses a value that is not a number, unless the row's unit is 'name'", {
  mistyped_file <- tempfile(fileext = ".csv")
  on.exit(unlink(mistyped_file))
  lines <- readLines(project_path("data", "parameters.csv"))
  writeLines(sub("^hr_death_sick,2.0,", "hr_death_sick,2.O,", lines), mistyped_file)

  expect_error(
    load_parameters(mistyped_file, project_path("handover", "parameters.xlsx")),
    "hr_death_sick"
  )

  params <- load_test_parameters()
  expect_identical(params$progression_baseline, "weibull")
  expect_identical(params$discontinuation_hazard, "constant")
})

test_that("every row is checked against the workbook or the paper, or is a modelling choice", {
  parameter_table <- read_parameter_csv()

  # A new row fails here until it is added to the checks above.
  expect_setequal(parameter_table$name, c(names(workbook_labels), paper_parameters, modelling_choices))
})

test_that("every value transcribed from the handover workbook matches it", {
  params <- load_test_parameters()
  workbook <- read_handover_parameters()

  for (name in names(workbook_labels)) {
    workbook_row <- workbook[workbook$Parameter == workbook_labels[[name]], ]
    expect_equal(nrow(workbook_row), 1, info = name)
    expect_equal(params[[name]], as.numeric(workbook_row$Value), info = name)
  }
})

test_that("the Weibull rows match Z-COHORT Table 2", {
  parameter_table <- read_parameter_csv()
  extract <- readLines(project_path("handover", "z-cohort-paper-extract.md"), encoding = "UTF-8")

  # A Table 2 row reads: | Scale, $\lambda$ | 0.080 | 0.064 to 0.099 | $-2.526$ (0.11) |
  # The log-scale estimate is in maths delimiters in one row but not the other.
  read_table_2_row <- function(label) {
    line <- grep(paste0("^\\| ", label, ", "), extract, value = TRUE)
    expect_length(line, 1)
    cells <- trimws(strsplit(line, "|", fixed = TRUE)[[1]])
    log_scale <- regmatches(cells[5], regexec("^\\$?(-?[0-9.]+)\\$? \\(([0-9.]+)\\)$", cells[5]))[[1]]
    list(estimate = as.numeric(cells[3]),
         log_estimate = as.numeric(log_scale[2]),
         log_se = as.numeric(log_scale[3]))
  }

  for (row in list(list(name = "progression_weibull_lambda", label = "Scale"),
                   list(name = "progression_weibull_gamma", label = "Shape"))) {
    paper <- read_table_2_row(row$label)
    csv_row <- parameter_table[parameter_table$name == row$name, ]

    expect_equal(nrow(csv_row), 1, info = row$name)
    expect_equal(as.numeric(csv_row$value), paper$estimate, info = row$name)
    expect_equal(csv_row$distribution, "bivariate_lognormal", info = row$name)
    expect_equal(csv_row$dist_param_1, paper$log_estimate, info = row$name)
    expect_equal(csv_row$dist_param_2, paper$log_se, info = row$name)
  }

  correlation_line <- grep("correlation between the estimates", extract, value = TRUE)
  paper_correlation <- as.numeric(regmatches(correlation_line, regexpr("-?[0-9.]+(?=\\$\\.$)", correlation_line, perl = TRUE)))
  expect_equal(as.numeric(parameter_table$value[parameter_table$name == "progression_weibull_log_correlation"]), paper_correlation)
})

test_that("transcribed rows cite the workbook's source", {
  parameter_table <- read_parameter_csv()
  workbook <- read_handover_parameters()

  for (name in names(workbook_labels)) {
    workbook_source <- workbook$Source[workbook$Parameter == workbook_labels[[name]]]
    expect_equal(parameter_table$source[parameter_table$name == name], workbook_source, info = name)
  }
})

test_that("lognormal hazard ratios are centred on the workbook value with a log SE from its 95% CI", {
  parameter_table <- read_parameter_csv()
  workbook <- read_handover_parameters()
  lognormal_rows <- parameter_table[parameter_table$distribution == "lognormal" & parameter_table$name %in% names(workbook_labels), ]

  expect_setequal(lognormal_rows$name, c("treatment_effect_hr", "hr_death_sick", "hr_death_sicker"))

  for (i in seq_len(nrow(lognormal_rows))) {
    name <- lognormal_rows$name[i]
    workbook_row <- workbook[workbook$Parameter == workbook_labels[[name]], ]
    ci <- regmatches(
      workbook_row$Uncertainty,
      regexec("^95% CI ([0-9.]+) to ([0-9.]+)$", workbook_row$Uncertainty)
    )[[1]]
    lower <- as.numeric(ci[2])
    upper <- as.numeric(ci[3])
    log_se_from_ci <- (log(upper) - log(lower)) / (2 * qnorm(0.975))

    # The table holds the log mean to 4 decimal places and the log SE to 3.
    expect_lt(abs(lognormal_rows$dist_param_1[i] - log(as.numeric(workbook_row$Value))), 0.00005)
    expect_lt(abs(lognormal_rows$dist_param_2[i] - log_se_from_ci), 0.0005)
  }
})

test_that("12-month discontinuation is beta distributed on the workbook's count of patients", {
  parameter_table <- read_parameter_csv()
  workbook <- read_handover_parameters()
  workbook_row <- workbook[workbook$Parameter == workbook_labels[["discontinuation_probability_12_months"]], ]

  # The workbook's Uncertainty column reads "54 of 300 patients".
  expect_match(workbook_row$Uncertainty, "^[0-9]+ of [0-9]+ patients$")
  count <- regmatches(workbook_row$Uncertainty, regexec("^([0-9]+) of ([0-9]+) patients$", workbook_row$Uncertainty))[[1]]
  discontinued <- as.numeric(count[2])
  patients <- as.numeric(count[3])

  csv_row <- parameter_table[parameter_table$name == "discontinuation_probability_12_months", ]
  expect_equal(csv_row$distribution, "beta")
  expect_equal(csv_row$dist_param_1, discontinued)
  expect_equal(csv_row$dist_param_2, patients - discontinued)
  expect_equal(as.numeric(csv_row$value), discontinued / patients)
})

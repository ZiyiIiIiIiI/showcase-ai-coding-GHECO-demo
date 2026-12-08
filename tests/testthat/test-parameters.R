# Test 8 (parameters): the hand-written parameter table matches its sources.

# Parameters transcribed from the handover workbook, by their label in its
# "Parameters" sheet.
workbook_labels <- c(
  start_age = "Age at entry",
  treatment_effect_hr = "Hazard ratio for progression, new treatment vs standard care",
  discontinuation_probability_12_months = "Stopped the new treatment within 12 months",
  hr_death_sick = "Hazard ratio for death, Sick vs general population",
  hr_death_sicker = "Hazard ratio for death, Sicker vs general population",
  cost_new_treatment_acquisition = "New treatment, acquisition",
  cost_standard_care_drugs = "Standard care, drugs",
  cost_health_care_sick = "Health care, Sick",
  cost_health_care_sicker = "Health care, Sicker",
  utility_sick = "Utility, Sick"
)

# Parameters taken from the Z-COHORT paper extract (Table 2 and section 3.2).
paper_parameters <- c(
  "progression_weibull_lambda", "progression_weibull_gamma", "progression_weibull_log_correlation"
)

# Rows that record a modelling decision rather than a value from the handover.
modelling_choices <- c("progression_baseline", "discontinuation_hazard")

# Rows taken from a published source outside the handover, each checked against
# it in its own test below.
published_sources <- c("general_population_utility")

# Rows taken from the PI's replies to the evidence questions on #1
# (handover/replies/pi-reply.md), each checked against its answer in its own
# test below.
pi_reply_parameters <- c("proportion_female")

# Working assumptions with no source yet, filling gaps marked TBC in the
# workbook, with their values from the modelling decisions record (sections 4
# and 5). These are the only placeholders allowed.
placeholders <- c(cost_new_treatment_monitoring = 0, sicker_utility_decrement = 0.20)
placeholder_workbook_labels <- c(
  cost_new_treatment_monitoring = "New treatment, monitoring",
  sicker_utility_decrement = "Utility, Sicker"
)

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

test_that("the loader refuses a value that is not a number, unless the row's unit is 'name' or 'file'", {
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
  # The row whose unit is "file" names the file its table is read from
  expect_s3_class(params$general_population_utility, "data.frame")
})

test_that("the loader refuses a distribution the PSA cannot sample, naming the row", {
  original_lines <- readLines(project_path("data", "parameters.csv"))

  # Each case changes one line of the table: its pattern, its replacement and
  # the error expected
  cases <- list(
    list("^utility_sick,0.74,EQ-5D index,beta,", "utility_sick,0.74,EQ-5D index,normal,",
         "'utility_sick' has the distribution 'normal'"),
    list("^(cost_health_care_sick,2000,\"GBP per year, 2024/25 prices\",gamma,2000),200,", "\\1,,",
         "'cost_health_care_sick' has the distribution 'gamma' but not both"),
    # Sampled jointly, but with no partner
    list("^hr_death_sick,2.0,hazard ratio,lognormal,", "hr_death_sick,2.0,hazard ratio,bivariate_lognormal,",
         "'hr_death_sick' has the distribution 'bivariate_lognormal' but no partner"),
    # One of the Weibull pair fixed, so it would no longer be sampled jointly
    list("^progression_weibull_gamma,1.40,none,bivariate_lognormal,", "progression_weibull_gamma,1.40,none,fixed,",
         "'progression_weibull_gamma' is sampled together with"),
    list("^progression_weibull_log_correlation,-0.62,", "progression_weibull_log_correlation,-6.2,",
         "'progression_weibull_log_correlation' is a correlation"),
    list("^proportion_female,", "distributions,",
         "'distributions' is reserved")
  )

  # The edited table sits beside a copy of the general-population utility file
  # it names, so that only the edit can make loading fail
  edited_folder <- tempfile()
  dir.create(edited_folder)
  on.exit(unlink(edited_folder, recursive = TRUE))
  file.copy(project_path("data", "nice-dsu-eq-5d-3l-by-age-and-sex.xls"), edited_folder)
  edited_file <- file.path(edited_folder, "parameters.csv")

  writeLines(original_lines, edited_file)
  expect_no_error(load_parameters(edited_file, project_path("handover", "parameters.xlsx")))

  for (case in cases) {
    edited_lines <- sub(case[[1]], case[[2]], original_lines)
    expect_false(identical(edited_lines, original_lines), info = case[[1]])

    writeLines(edited_lines, edited_file)
    expect_error(
      load_parameters(edited_file, project_path("handover", "parameters.xlsx")),
      case[[3]], fixed = TRUE, info = case[[1]]
    )
  }
})

test_that("every row is checked against its source, or is a modelling choice or working assumption", {
  parameter_table <- read_parameter_csv()

  # A new row fails here until it is added to the checks above.
  expect_setequal(
    parameter_table$name,
    c(names(workbook_labels), paper_parameters, modelling_choices, published_sources,
      pi_reply_parameters, names(placeholders))
  )
})

test_that("the share of women matches the PI's reply to #1 question 8, from Z-TRIAL Table 1", {
  parameter_table <- read_parameter_csv()
  reply <- readLines(project_path("handover", "replies", "pi-reply.md"), encoding = "UTF-8")

  # The answer reads: 8. **Sex split?** Of all Z-TRIAL patients, 58% were
  # female (Table 1, both arms together).
  answer <- grep("^8\\. \\*\\*Sex split\\?\\*\\*", reply, value = TRUE)
  expect_length(answer, 1)
  expect_match(answer, "Table 1, both arms together", fixed = TRUE)
  share <- regmatches(answer, regexec("([0-9.]+)% were female", answer))[[1]]
  percent_female <- as.numeric(share[2])

  csv_row <- parameter_table[parameter_table$name == "proportion_female", ]
  expect_equal(nrow(csv_row), 1)
  expect_equal(load_test_parameters()$proportion_female, percent_female / 100)
  expect_equal(csv_row$distribution, "fixed")
  expect_match(csv_row$source, "Z-TRIAL, Table 1", fixed = TRUE)
  expect_match(csv_row$source, "#1, question 8", fixed = TRUE)
  expect_no_match(csv_row$notes, "provisional", ignore.case = TRUE)
})

test_that("the only placeholders are the monitoring cost and the Sicker utility decrement, and both are flagged (test 8)", {
  parameter_table <- read_parameter_csv()
  workbook <- read_handover_parameters()

  expect_setequal(parameter_table$name[parameter_table$placeholder], names(placeholders))

  for (name in names(placeholders)) {
    csv_row <- parameter_table[parameter_table$name == name, ]
    expect_equal(as.numeric(csv_row$value), placeholders[[name]], info = name)
    # A placeholder has no uncertainty to sample until it has a source.
    expect_equal(csv_row$distribution, "fixed", info = name)

    # Each fills a gap in the handover workbook.
    workbook_row <- workbook[workbook$Parameter == placeholder_workbook_labels[[name]], ]
    expect_equal(nrow(workbook_row), 1, info = name)
    expect_equal(workbook_row$Value, "TBC", info = name)
  }
})

test_that("the loader lists the parameters flagged as placeholders", {
  expect_setequal(read_placeholders(project_path("data", "parameters.csv")), names(placeholders))
})

test_that("values with no uncertainty reported in the workbook are fixed in the PSA", {
  parameter_table <- read_parameter_csv()
  workbook <- read_handover_parameters()

  no_uncertainty <- names(workbook_labels)[is.na(workbook$Uncertainty[match(workbook_labels, workbook$Parameter)])]
  expect_setequal(no_uncertainty, c("cost_new_treatment_acquisition", "cost_standard_care_drugs"))

  for (name in no_uncertainty) {
    expect_equal(parameter_table$distribution[parameter_table$name == name], "fixed", info = name)
  }
})

# The workbook's Uncertainty column reads "SE" and a number for these rows, as in "SE 200".
workbook_se <- function(workbook_row) {
  expect_match(workbook_row$Uncertainty, "^SE [0-9.]+$")
  as.numeric(sub("^SE ", "", workbook_row$Uncertainty))
}

test_that("health care costs are gamma distributed on the workbook's mean and SE", {
  parameter_table <- read_parameter_csv()
  workbook <- read_handover_parameters()

  for (name in c("cost_health_care_sick", "cost_health_care_sicker")) {
    workbook_row <- workbook[workbook$Parameter == workbook_labels[[name]], ]
    csv_row <- parameter_table[parameter_table$name == name, ]

    expect_equal(csv_row$distribution, "gamma", info = name)
    expect_equal(csv_row$dist_param_1, as.numeric(workbook_row$Value), info = name)
    expect_equal(csv_row$dist_param_2, workbook_se(workbook_row), info = name)
  }
})

test_that("Sick utility is beta distributed with the workbook's mean and SE", {
  parameter_table <- read_parameter_csv()
  workbook <- read_handover_parameters()
  workbook_row <- workbook[workbook$Parameter == workbook_labels[["utility_sick"]], ]
  csv_row <- parameter_table[parameter_table$name == "utility_sick", ]

  expect_equal(csv_row$distribution, "beta")
  shape_1 <- csv_row$dist_param_1
  shape_2 <- csv_row$dist_param_2
  beta_mean <- shape_1 / (shape_1 + shape_2)
  beta_sd <- sqrt(shape_1 * shape_2 / ((shape_1 + shape_2)^2 * (shape_1 + shape_2 + 1)))

  expect_equal(beta_mean, as.numeric(workbook_row$Value), tolerance = 1e-12)
  expect_equal(beta_sd, workbook_se(workbook_row), tolerance = 1e-12)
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

test_that("general-population utility by age and sex comes from the NICE DSU file named in the parameter table, for every age from 55 to 100 (test 11)", {
  parameter_table <- read_parameter_csv()
  csv_row <- parameter_table[parameter_table$name == "general_population_utility", ]
  expect_equal(nrow(csv_row), 1)
  expect_match(csv_row$source, "Alava")
  expect_match(csv_row$source, "NICE DSU")
  expect_equal(csv_row$distribution, "fixed")

  utility <- load_test_parameters()$general_population_utility
  in_model <- utility[match(55:100, utility$age), ]
  expect_equal(in_model$age, 55:100)
  for (sex in c("female", "male")) {
    expect_true(all(in_model[[sex]] > 0 & in_model[[sex]] < 1), info = sex)
  }

  # Hernández Alava, Pudney and Wailoo (2022), Table 1: expected EQ-5D-3L by
  # age and sex, HSE 2014 columns, to 3 decimal places. Table 1 also gives
  # 0.672 for women aged 90, which is the DSU file's value at 89; the file gives
  # 0.666 at 90. Recomputing from the report's appendix coefficients gives 0.665
  # at 90, close to the file, so the file is taken as correct and that value is
  # not checked here.
  table_1 <- tibble::tribble(
    ~age, ~male, ~female,
    30,   0.923, 0.904,
    50,   0.879, 0.859,
    70,   0.817, 0.781,
    90,   0.738, NA
  )
  for (i in seq_len(nrow(table_1))) {
    for (sex in c("female", "male")) {
      if (is.na(table_1[[sex]][i])) next
      file_value <- utility[[sex]][utility$age == table_1$age[i]]
      expect_lt(abs(file_value - table_1[[sex]][i]), 0.0005, label = paste(sex, table_1$age[i]))
    }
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

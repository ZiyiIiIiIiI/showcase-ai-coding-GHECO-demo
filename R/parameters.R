# Parameter loading: turns the hand-written parameter table, the handover life
# table and the NICE DSU general-population utility into a parameter set for
# the model run.

parameter_table_columns <- c(
  "name", "value", "unit", "distribution", "dist_param_1", "dist_param_2",
  "source", "notes", "placeholder"
)

# Parameters sampled together in the PSA, each pair with the row of the
# parameter table that holds the correlation between their logs. The pair's
# rows have the distribution "bivariate_lognormal", but only their names link
# them to each other and to the correlation, so each pair is listed here.
jointly_sampled_parameters <- list(
  progression_weibull = list(
    parameters = c("progression_weibull_lambda", "progression_weibull_gamma"),
    log_correlation = "progression_weibull_log_correlation"
  )
)

#' Load the parameter set
#'
#' Returns a plain named list with:
#'
#' - one point value per row of the parameter table, for the deterministic run,
#'   except the correlation of each pair in `jointly_sampled_parameters`, which
#'   the model run never uses and which belongs to the pair's distribution
#'   definition;
#' - `life_table`: the general-population annual probability of death by single
#'   year of age, read directly from the handover workbook (which is never
#'   written to);
#' - `distributions`: the distribution definitions for the PSA (see
#'   `psa_distributions()`).
#'
#' `general_population_utility` is a table, not a single value: EQ-5D-3L by
#' single year of age (`age`) for women (`female`) and men (`male`), read from
#' the file its row names. Scenarios and tests change values and distributions
#' by modifying this list.
load_parameters <- function(parameter_file = "data/parameters.csv",
                            workbook_file = "handover/parameters.xlsx") {
  parameter_table <- read_parameter_table(parameter_file)
  distributions <- psa_distributions(parameter_table)

  correlation_rows <- vapply(jointly_sampled_parameters, `[[`, character(1), "log_correlation")
  point_value_rows <- parameter_table[!parameter_table$name %in% correlation_rows, ]
  values <- Map(parse_parameter_value, point_value_rows$name, point_value_rows$value, point_value_rows$unit)

  # A file named in the parameter table sits beside it
  values$general_population_utility <- read_general_population_utility(
    file.path(dirname(parameter_file), values$general_population_utility)
  )

  c(values, list(life_table = read_life_table(workbook_file), distributions = distributions))
}

# What the distribution parameters of the parameter table, `dist_param_1` and
# `dist_param_2`, are for each distribution, named as in the distribution
# definitions.
distribution_parameter_names <- list(
  beta = c("shape_1", "shape_2"),
  gamma = c("mean", "se"),
  lognormal = c("log_mean", "log_se"),
  bivariate_lognormal = c("log_mean", "log_se")
)

# Distribution definitions for the PSA (decisions record, section 7), in the
# order of the parameter table: one for each row whose distribution is not
# "fixed", named after it, except that each pair in `jointly_sampled_parameters`
# has one definition, named after the pair. Each is a list naming the
# `distribution`, the `parameters` it gives values to, and its distribution
# parameters, named as in `distribution_parameter_names`. A pair's definition
# holds the values for both parameters, in the order of `parameters`, and
# `log_correlation`, the correlation between their logs.
#
# A row the PSA cannot sample stops the loading, with its name.
psa_distributions <- function(parameter_table) {
  known_distributions <- c("fixed", names(distribution_parameter_names))
  unknown <- parameter_table[!parameter_table$distribution %in% known_distributions, ]
  if (nrow(unknown) > 0) {
    stop("'", unknown$name[1], "' has the distribution '", unknown$distribution[1],
         "', which the PSA cannot sample. Known distributions: ", paste(known_distributions, collapse = ", "), ".")
  }

  sampled <- parameter_table[parameter_table$distribution != "fixed", ]
  incomplete <- sampled[is.na(sampled$dist_param_1) | is.na(sampled$dist_param_2), ]
  if (nrow(incomplete) > 0) {
    stop("'", incomplete$name[1], "' has the distribution '", incomplete$distribution[1],
         "' but not both of its distribution parameters (dist_param_1 and dist_param_2).")
  }

  # Each bivariate_lognormal row belongs to a pair, and each pair's rows are
  # bivariate_lognormal, so that the table and the pairs agree on what is
  # sampled jointly
  paired <- unlist(lapply(jointly_sampled_parameters, `[[`, "parameters"))
  bivariate <- sampled$name[sampled$distribution == "bivariate_lognormal"]
  unpaired <- setdiff(bivariate, paired)
  if (length(unpaired) > 0) {
    stop("'", unpaired[1], "' has the distribution 'bivariate_lognormal' but no partner to be sampled with. ",
         "Pairs sampled together are listed in jointly_sampled_parameters (R/parameters.R).")
  }
  for (pair in jointly_sampled_parameters) {
    not_bivariate <- setdiff(pair$parameters, bivariate)
    if (length(not_bivariate) > 0) {
      stop("'", not_bivariate[1], "' is sampled together with ",
           paste0("'", setdiff(pair$parameters, not_bivariate[1]), "'", collapse = " and "),
           " (jointly_sampled_parameters in R/parameters.R), so its row in the parameter table must have ",
           "the distribution 'bivariate_lognormal'.")
    }
  }

  definitions <- list()
  for (i in seq_len(nrow(sampled))) {
    row <- sampled[i, ]
    if (row$distribution == "bivariate_lognormal") {
      in_pair <- vapply(jointly_sampled_parameters, function(pair) row$name %in% pair$parameters, logical(1))
      pair_name <- names(jointly_sampled_parameters)[in_pair]
      # Defined once, at the first of the pair's rows
      if (is.null(definitions[[pair_name]])) {
        definitions[[pair_name]] <- joint_distribution(jointly_sampled_parameters[[pair_name]], parameter_table)
      }
    } else {
      definitions[[row$name]] <- distribution_definition(row$distribution, row$name, row$dist_param_1, row$dist_param_2)
    }
  }
  definitions
}

distribution_definition <- function(distribution, parameters, dist_param_1, dist_param_2) {
  parameter_names <- choose_by_name(distribution_parameter_names, distribution, "distribution")
  c(
    list(distribution = distribution, parameters = parameters),
    stats::setNames(list(dist_param_1, dist_param_2), parameter_names)
  )
}

# The definition of a pair sampled together, with the correlation between their
# logs from the pair's correlation row.
joint_distribution <- function(pair, parameter_table) {
  rows <- parameter_table[match(pair$parameters, parameter_table$name), ]

  correlation_row <- parameter_table[parameter_table$name == pair$log_correlation, ]
  if (nrow(correlation_row) != 1) {
    stop("The parameter table has no row '", pair$log_correlation, "' for the correlation of ",
         paste(pair$parameters, collapse = " and "), ".")
  }
  correlation <- parse_parameter_value(correlation_row$name, correlation_row$value, correlation_row$unit)
  if (correlation < -1 || correlation > 1) {
    stop("'", pair$log_correlation, "' is a correlation, so it must lie between -1 and 1, not ", correlation, ".")
  }

  c(
    distribution_definition("bivariate_lognormal", pair$parameters, rows$dist_param_1, rows$dist_param_2),
    list(log_correlation = correlation)
  )
}

#' Placeholders in the parameter table
#'
#' Returns the names of the parameters flagged as placeholders: working
#' assumptions with no source yet. Outputs use it to label the results that
#' rest on them.
read_placeholders <- function(parameter_file = "data/parameters.csv") {
  parameter_table <- read_parameter_table(parameter_file)
  parameter_table$name[parameter_table$placeholder]
}

read_parameter_table <- function(parameter_file) {
  parameter_table <- readr::read_csv(
    parameter_file,
    col_types = readr::cols(
      .default = readr::col_character(),
      dist_param_1 = readr::col_double(),
      dist_param_2 = readr::col_double(),
      placeholder = readr::col_logical()
    )
  )

  missing_columns <- setdiff(parameter_table_columns, names(parameter_table))
  if (length(missing_columns) > 0) {
    stop("The parameter table has no column ", paste(missing_columns, collapse = ", "), ".")
  }

  duplicated_names <- unique(parameter_table$name[duplicated(parameter_table$name)])
  if (length(duplicated_names) > 0) {
    stop("The parameter table has more than one row for ", paste(duplicated_names, collapse = ", "), ".")
  }

  # Names the loader gives to what it adds to the parameter set
  reserved_names <- c(life_table = "the life table", distributions = "the distribution definitions for the PSA")
  reserved <- intersect(names(reserved_names), parameter_table$name)
  if (length(reserved) > 0) {
    stop("'", reserved[1], "' is reserved for ", reserved_names[[reserved[1]]],
         " and cannot be a row of the parameter table.")
  }

  parameter_table
}

# Values are numbers, except in rows whose unit is "name" (such as the
# progression baseline), which hold a name, and rows whose unit is "file" (the
# general-population utility), which hold the name of a file.
parse_parameter_value <- function(name, value, unit) {
  if (unit %in% c("name", "file")) {
    return(value)
  }
  number <- suppressWarnings(as.numeric(value))
  if (is.na(number)) {
    stop("The value of '", name, "' in the parameter table is not a number: '", value, "'.")
  }
  number
}

read_life_table <- function(workbook_file) {
  sheet <- readxl::read_excel(workbook_file, sheet = "Life table")

  expected_columns <- c("Age (years)", "Annual probability of death")
  if (!all(expected_columns %in% names(sheet))) {
    stop("The 'Life table' sheet of ", workbook_file, " must have the columns ",
         paste0("'", expected_columns, "'", collapse = " and "), ".")
  }

  tibble::tibble(
    age = as.integer(sheet[["Age (years)"]]),
    annual_death_probability = as.numeric(sheet[["Annual probability of death"]])
  )
}

# The NICE DSU's file of expected EQ-5D-3L by age and sex (Hernández Alava et
# al., 2022), as published: its first row is a title, above the column names.
read_general_population_utility <- function(utility_file) {
  sheet <- readxl::read_excel(utility_file, sheet = "Expected EQ-5D-3L", skip = 1)

  expected_columns <- c("age", "Females", "Males")
  if (!all(expected_columns %in% names(sheet))) {
    stop("The 'Expected EQ-5D-3L' sheet of ", utility_file, " must have the columns ",
         paste0("'", expected_columns, "'", collapse = ", "), " below its title row.")
  }

  tibble::tibble(
    age = as.integer(sheet[["age"]]),
    female = as.numeric(sheet[["Females"]]),
    male = as.numeric(sheet[["Males"]])
  )
}

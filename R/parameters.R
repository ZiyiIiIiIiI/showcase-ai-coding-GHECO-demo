# Parameter loading: turns the hand-written parameter table and the handover
# life table into a parameter set for the model run.

parameter_table_columns <- c(
  "name", "value", "unit", "distribution", "dist_param_1", "dist_param_2",
  "source", "notes", "placeholder"
)

#' Load the parameter set
#'
#' Returns a plain named list with one point value per row of the parameter
#' table, plus `life_table`: the general-population annual probability of death
#' by single year of age, read directly from the handover workbook (which is
#' never written to). Scenarios and tests change values by modifying this list.
load_parameters <- function(parameter_file = "data/parameters.csv",
                            workbook_file = "handover/parameters.xlsx") {
  parameter_table <- read_parameter_table(parameter_file)

  values <- Map(parse_parameter_value, parameter_table$name, parameter_table$value, parameter_table$unit)

  c(values, list(life_table = read_life_table(workbook_file)))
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

  if ("life_table" %in% parameter_table$name) {
    stop("'life_table' is reserved for the life table and cannot be a row of the parameter table.")
  }

  parameter_table
}

# Values are numbers, except in rows whose unit is "name" (such as the
# progression baseline), which hold a name.
parse_parameter_value <- function(name, value, unit) {
  if (identical(unit, "name")) {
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

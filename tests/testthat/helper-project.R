# Loaded automatically by testthat before the tests run.
#
# testthat runs tests with the working directory set to tests/testthat, so
# paths to the project's files are built from there back to the project root.

project_path <- function(...) {
  testthat::test_path("..", "..", ...)
}

# Make the model's functions available to the tests.
for (model_file in list.files(project_path("R"), pattern = "[.]R$", full.names = TRUE)) {
  source(model_file, local = TRUE)
}

load_test_parameters <- function() {
  load_parameters(
    parameter_file = project_path("data", "parameters.csv"),
    workbook_file = project_path("handover", "parameters.xlsx")
  )
}

# The parameter table as written, for checks on columns the loader does not
# return (distribution parameters, sources, placeholder flags).
read_parameter_csv <- function() {
  readr::read_csv(
    project_path("data", "parameters.csv"),
    col_types = readr::cols(.default = readr::col_character(),
                            dist_param_1 = readr::col_double(),
                            dist_param_2 = readr::col_double(),
                            placeholder = readr::col_logical())
  )
}

# The handover workbook and paper extract, read by the tests themselves so that
# reference values never come from the model's own loader.
read_handover_parameters <- function() {
  readxl::read_excel(project_path("handover", "parameters.xlsx"), sheet = "Parameters")
}

read_handover_life_table <- function() {
  readxl::read_excel(project_path("handover", "parameters.xlsx"), sheet = "Life table")
}

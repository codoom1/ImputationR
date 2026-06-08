required_packages <- function() {
  c(
    "mice",
    "missForest",
    "miceRanger",
    "dplyr",
    "Metrics",
    "readxl",
    "readr",
    "VIM",
    "ggplot2",
    "MASS"
  )
}

project_config <- function() {
  default_data_file <- if (file.exists("Agona.xlsx")) {
    "Agona.xlsx"
  } else {
    file.path("data", "Agona.xlsx")
  }

  config <- list(
    data_file = Sys.getenv("DATA_FILE", unset = default_data_file),
    output_dir = Sys.getenv("OUTPUT_DIR", unset = "outputs"),
    monte_carlo_reps = as.integer(Sys.getenv("B", unset = "100")),
    simulation_n = as.integer(Sys.getenv("SIM_N", unset = "500")),
    simulation_workers = as.integer(Sys.getenv("WORKERS", unset = "1")),
    include_real_missing_rate = parse_logical_env("INCLUDE_REAL_RATE", default = TRUE),
    rates = c(0.05, 0.10, 0.20),
    mechanisms = c("MCAR", "MAR", "MNAR"),
    seed = 123,
    prediction_test_fraction = 0.20,
    mice_m = 5,
    mice_maxit = 5,
    miceforest_trees = 100
  )

  validate_config(config)
}

validate_config <- function(config) {
  if (is.na(config$monte_carlo_reps) || config$monte_carlo_reps < 1) {
    stop("B must be a positive integer. Example: B=100 Rscript R/run_pipeline.R")
  }

  if (is.na(config$simulation_n) || config$simulation_n < 2) {
    stop("SIM_N must be an integer greater than one.")
  }

  if (is.na(config$simulation_workers) || config$simulation_workers < 1) {
    stop("WORKERS must be a positive integer.")
  }

  if (
    !is.finite(config$prediction_test_fraction) ||
      config$prediction_test_fraction <= 0 ||
      config$prediction_test_fraction >= 1
  ) {
    stop("prediction_test_fraction must be between zero and one.")
  }

  if (!file.exists(config$data_file)) {
    stop(
      "Input file not found: ", config$data_file, "\n",
      "Place Agona.xlsx in the project root or data/, or set DATA_FILE to the Excel file path."
    )
  }

  config
}

parse_logical_env <- function(name, default) {
  value <- Sys.getenv(name, unset = NA_character_)

  if (is.na(value) || value == "") {
    return(default)
  }

  value <- tolower(value)
  if (value %in% c("true", "t", "1", "yes", "y")) {
    return(TRUE)
  }

  if (value %in% c("false", "f", "0", "no", "n")) {
    return(FALSE)
  }

  stop(name, " must be TRUE or FALSE.")
}

real_missing_rate <- function(data) {
  mean(is.na(data))
}

add_real_missing_rate_to_config <- function(config, real_data) {
  config$real_missing_rate <- real_missing_rate(real_data)
  config$simulation_variables <- names(generate_simulated_data(2))

  if (isTRUE(config$include_real_missing_rate) && config$real_missing_rate > 0) {
    config$rates <- sort(unique(c(config$rates, config$real_missing_rate)))
  }

  config$selection_target_rate <- if (config$real_missing_rate > 0) {
    config$real_missing_rate
  } else {
    NA_real_
  }

  config
}

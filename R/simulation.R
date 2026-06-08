run_simulation <- function(config) {
  replications <- seq_len(config$monte_carlo_reps)
  workers <- min(config$simulation_workers, config$monte_carlo_reps)
  run_one <- function(rep_id) run_simulation_replication(rep_id, config)

  replication_results <- if (workers > 1 && .Platform$OS.type != "windows") {
    parallel::mclapply(replications, run_one, mc.cores = workers, mc.preschedule = FALSE)
  } else {
    lapply(replications, run_one)
  }

  results <- dplyr::bind_rows(replication_results)

  if (nrow(results) == 0) {
    stop("No results generated. Check the simulation settings.")
  }

  results
}

run_simulation_replication <- function(rep_id, config) {
  set.seed(config$seed + rep_id)
  methods <- imputation_methods()
  true_data <- generate_simulated_data(config$simulation_n)
  reference_model_results <- safe_ordinal_model_results(true_data, "Complete synthetic data")
  results <- data.frame()

  for (mechanism in config$mechanisms) {
    for (rate in config$rates) {
      data_miss <- generate_missing_data(true_data, mechanism, rate)
      miss_pos <- is.na(data_miss)

      run_results <- dplyr::bind_rows(lapply(
        names(methods),
        function(method_name) {
          evaluate_imputation(
            method_name = method_name,
            impute_fn = methods[[method_name]],
            data_miss = data_miss,
            miss_pos = miss_pos,
            true_data = true_data,
            reference_model_results = reference_model_results,
            config = config
          )
        }
      ))

      run_results <- dplyr::mutate(
        run_results,
        Rep = rep_id,
        Mechanism = mechanism,
        Rate = rate,
        RealizedMissingRate = mean(miss_pos),
        .before = Method
      )

      results <- dplyr::bind_rows(results, run_results)
    }
  }

  message("Completed Monte Carlo replication: ", rep_id)
  results
}

select_best_method <- function(final_results, target_rate = NULL) {
  selection_data <- final_results
  selection_rate <- NA_real_

  if (!is.null(target_rate) && is.finite(target_rate)) {
    available_rates <- sort(unique(final_results$Rate))
    selection_rate <- available_rates[which.min(abs(available_rates - target_rate))]
    selection_data <- dplyr::filter(final_results, .data$Rate == selection_rate)
  }

  ranked <- selection_data |>
    dplyr::group_by(.data$Mechanism, .data$Rate) |>
    dplyr::mutate(
      RMSErank = rank(.data$RMSE, ties.method = "average", na.last = "keep"),
      MAErank = rank(.data$MAE, ties.method = "average", na.last = "keep"),
      BiasRank = rank(abs(.data$Bias), ties.method = "average", na.last = "keep"),
      CategoricalErrorRank = rank(.data$CategoricalError, ties.method = "average", na.last = "keep"),
      CoefficientRMSErank = rank(.data$CoefficientRMSE, ties.method = "average", na.last = "keep"),
      CoefficientMAErank = rank(.data$CoefficientMAE, ties.method = "average", na.last = "keep"),
      CoefficientBiasRank = rank(abs(.data$CoefficientBias), ties.method = "average", na.last = "keep"),
      DirectionErrorRank = rank(1 - .data$DirectionAgreement, ties.method = "average", na.last = "keep"),
      CellRecoveryRank = rowMeans(
        cbind(.data$RMSErank, .data$MAErank, .data$BiasRank, .data$CategoricalErrorRank),
        na.rm = TRUE
      ),
      ModelRecoveryRank = rowMeans(
        cbind(
          .data$CoefficientRMSErank,
          .data$CoefficientMAErank,
          .data$CoefficientBiasRank,
          .data$DirectionErrorRank
        ),
        na.rm = TRUE
      ),
      OverallRank = rowMeans(cbind(.data$CellRecoveryRank, .data$ModelRecoveryRank), na.rm = TRUE)
    ) |>
    dplyr::ungroup() |>
    dplyr::group_by(.data$Method) |>
    dplyr::summarise(
      MeanRMSE = mean_or_na(.data$RMSE),
      MeanMAE = mean_or_na(.data$MAE),
      MeanAbsBias = mean_or_na(abs(.data$Bias)),
      MeanCategoricalError = mean_or_na(.data$CategoricalError),
      MeanCoefficientRMSE = mean_or_na(.data$CoefficientRMSE),
      MeanCoefficientMAE = mean_or_na(.data$CoefficientMAE),
      MeanAbsCoefficientBias = mean_or_na(abs(.data$CoefficientBias)),
      MeanDirectionAgreement = mean_or_na(.data$DirectionAgreement),
      MeanReferenceCoverage = mean_or_na(.data$ReferenceCoverage),
      MeanCellRecoveryRank = mean_or_na(.data$CellRecoveryRank),
      MeanModelRecoveryRank = mean_or_na(.data$ModelRecoveryRank),
      MeanRank = mean_or_na(.data$OverallRank),
      TargetRate = ifelse(is.null(target_rate), NA_real_, target_rate),
      SelectionRate = selection_rate,
      .groups = "drop"
    ) |>
    dplyr::arrange(
      .data$MeanRank,
      .data$MeanRMSE,
      .data$MeanMAE,
      .data$MeanAbsBias,
      .data$MeanCategoricalError
    )

  if (nrow(ranked) == 0 || !is.finite(ranked$MeanRank[[1]])) {
    stop("No imputation method produced enough valid simulation results to select a winner.")
  }

  list(method = ranked$Method[[1]], summary = ranked)
}

impute_real_data <- function(real_data, method_name, config) {
  if (!method_name %in% names(imputation_methods())) {
    stop("Unknown selected imputation method: ", method_name)
  }

  if (!anyNA(real_data)) {
    return(real_data)
  }

  imputed <- imputation_methods()[[method_name]](real_data, config)
  imputed <- align_imputed_data(imputed, real_data)
  completed <- real_data

  for (column in names(real_data)) {
    missing <- is.na(real_data[[column]])
    completed[[column]][missing] <- imputed[[column]][missing]
  }

  completed
}

summarise_results <- function(results) {
  results |>
    dplyr::group_by(.data$Mechanism, .data$Rate, .data$Method) |>
    dplyr::summarise(
      RMSE = mean_or_na(.data$RMSE),
      MAE = mean_or_na(.data$MAE),
      Bias = mean_or_na(.data$Bias),
      CategoricalAccuracy = mean_or_na(.data$CategoricalAccuracy),
      CategoricalError = mean_or_na(.data$CategoricalError),
      CoefficientRMSE = mean_or_na(.data$CoefficientRMSE),
      CoefficientMAE = mean_or_na(.data$CoefficientMAE),
      CoefficientBias = mean_or_na(.data$CoefficientBias),
      DirectionAgreement = mean_or_na(.data$DirectionAgreement),
      ReferenceCoverage = mean_or_na(.data$ReferenceCoverage),
      RealizedMissingRate = mean_or_na(.data$RealizedMissingRate),
      .groups = "drop"
    )
}

impute_real_data_all <- function(real_data, config) {
  methods <- imputation_methods()
  completed <- lapply(
    names(methods),
    function(method) impute_real_data(real_data, method, config)
  )
  names(completed) <- names(methods)
  completed
}

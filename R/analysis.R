research_analysis_variables <- function() {
  c(
    "OutcomeLevel",
    "Age",
    "Gender",
    "EmploymentStatus",
    "Education",
    "OutcomeType",
    "marital.status"
  )
}

prepare_real_analysis_cohort <- function(data) {
  missing_outcome <- is.na(data$OutcomeLevel)
  sparse_education <- !is.na(data$Education) & as.character(data$Education) == "3"
  keep <- !missing_outcome & !sparse_education

  cohort <- droplevels(data[keep, , drop = FALSE])
  attr(cohort, "exclusion_summary") <- data.frame(
    Reason = c(
      "Original data",
      "Missing OutcomeLevel",
      "Observed Education level 3",
      "Eligible analytic cohort"
    ),
    Rows = c(nrow(data), sum(missing_outcome), sum(sparse_education & !missing_outcome), sum(keep))
  )
  cohort
}

prepare_research_data <- function(data) {
  variables <- research_analysis_variables()
  missing_variables <- setdiff(variables, names(data))

  if (length(missing_variables) > 0) {
    stop("Research analysis is missing variable(s): ", paste(missing_variables, collapse = ", "))
  }

  analysis_data <- data[variables]
  analysis_data$OutcomeLevel <- ordered(
    as.character(analysis_data$OutcomeLevel),
    levels = sort(unique(as.character(stats::na.omit(analysis_data$OutcomeLevel))))
  )

  factor_variables <- setdiff(variables, c("OutcomeLevel", "Age"))
  analysis_data[factor_variables] <- lapply(analysis_data[factor_variables], factor)
  droplevels(analysis_data)
}

fit_outcome_level_model <- function(data) {
  MASS::polr(
    OutcomeLevel ~ Age + Gender + EmploymentStatus + Education + OutcomeType + marital.status,
    data = data,
    Hess = TRUE,
    method = "logistic"
  )
}

ordinal_model_results <- function(model, analysis_name) {
  coefficients <- coef(summary(model))
  terms <- names(stats::coef(model))
  coefficients <- coefficients[terms, , drop = FALSE]
  p_values <- 2 * stats::pnorm(abs(coefficients[, "t value"]), lower.tail = FALSE)

  data.frame(
    Analysis = analysis_name,
    Term = terms,
    Estimate = coefficients[, "Value"],
    StdError = coefficients[, "Std. Error"],
    OddsRatio = exp(coefficients[, "Value"]),
    ConfLow = exp(coefficients[, "Value"] - 1.96 * coefficients[, "Std. Error"]),
    ConfHigh = exp(coefficients[, "Value"] + 1.96 * coefficients[, "Std. Error"]),
    PValue = p_values,
    Significant = p_values < 0.05,
    row.names = NULL
  )
}

model_recovery_metrics <- function(reference_results, imputed_results) {
  comparison <- dplyr::inner_join(
    dplyr::select(
      reference_results,
      "Term",
      ReferenceEstimate = "Estimate"
    ),
    dplyr::select(
      imputed_results,
      "Term",
      ImputedEstimate = "Estimate",
      "ConfLow",
      "ConfHigh"
    ),
    by = "Term"
  ) |>
    dplyr::filter(
      is.finite(.data$ReferenceEstimate),
      is.finite(.data$ImputedEstimate)
    ) |>
    dplyr::mutate(
      Error = .data$ImputedEstimate - .data$ReferenceEstimate,
      DirectionCorrect = sign(.data$ImputedEstimate) == sign(.data$ReferenceEstimate),
      ReferenceOddsRatio = exp(.data$ReferenceEstimate),
      ReferenceCovered = .data$ConfLow <= .data$ReferenceOddsRatio &
        .data$ConfHigh >= .data$ReferenceOddsRatio
    )

  if (nrow(comparison) == 0) {
    return(empty_model_recovery_metrics())
  }

  data.frame(
    CoefficientRMSE = sqrt(mean(comparison$Error^2)),
    CoefficientMAE = mean(abs(comparison$Error)),
    CoefficientBias = mean(comparison$Error),
    DirectionAgreement = mean(comparison$DirectionCorrect),
    ReferenceCoverage = mean(comparison$ReferenceCovered)
  )
}

empty_model_recovery_metrics <- function() {
  data.frame(
    CoefficientRMSE = NA_real_,
    CoefficientMAE = NA_real_,
    CoefficientBias = NA_real_,
    DirectionAgreement = NA_real_,
    ReferenceCoverage = NA_real_
  )
}

safe_ordinal_model_results <- function(data, analysis_name) {
  tryCatch(
    {
      model <- fit_outcome_level_model(prepare_research_data(data))
      ordinal_model_results(model, analysis_name)
    },
    error = function(error) {
      warning(analysis_name, " ordinal model failed: ", conditionMessage(error), call. = FALSE)
      NULL
    }
  )
}

outcome_distribution <- function(data, analysis_name) {
  counts <- table(data$OutcomeLevel)
  data.frame(
    Analysis = analysis_name,
    OutcomeLevel = names(counts),
    Count = as.integer(counts),
    Proportion = as.numeric(counts) / sum(counts)
  )
}

compare_model_results <- function(complete_results, imputed_results) {
  complete <- dplyr::select(
    complete_results,
    "Term",
    CompleteCaseEstimate = "Estimate",
    CompleteCaseOddsRatio = "OddsRatio",
    CompleteCasePValue = "PValue",
    CompleteCaseSignificant = "Significant"
  )

  dplyr::left_join(imputed_results, complete, by = "Term") |>
    dplyr::mutate(
      OddsRatioDifference = .data$OddsRatio - .data$CompleteCaseOddsRatio,
      OddsRatioPercentChange = 100 * (
        .data$OddsRatio - .data$CompleteCaseOddsRatio
      ) / .data$CompleteCaseOddsRatio,
      DirectionChanged = sign(.data$Estimate) != sign(.data$CompleteCaseEstimate),
      SignificanceChanged = .data$Significant != .data$CompleteCaseSignificant
    )
}

run_research_analysis <- function(real_data, imputed_datasets) {
  complete_case <- prepare_research_data(stats::na.omit(real_data))
  complete_model <- fit_outcome_level_model(complete_case)
  complete_results <- ordinal_model_results(complete_model, "Complete case")

  imputed_prepared <- lapply(imputed_datasets, prepare_research_data)
  imputed_results <- dplyr::bind_rows(lapply(
    names(imputed_prepared),
    function(method) {
      model <- fit_outcome_level_model(imputed_prepared[[method]])
      ordinal_model_results(model, method)
    }
  ))

  sample_summary <- data.frame(
    Analysis = c("Original data", "Complete case", names(imputed_prepared)),
    Rows = c(nrow(real_data), nrow(complete_case), vapply(imputed_prepared, nrow, integer(1))),
    RowsDropped = c(
      NA_integer_,
      nrow(real_data) - nrow(complete_case),
      rep(0L, length(imputed_prepared))
    ),
    MissingCells = c(
      sum(is.na(real_data)),
      0L,
      vapply(imputed_prepared, function(data) sum(is.na(data)), integer(1))
    )
  )

  distributions <- dplyr::bind_rows(
    outcome_distribution(complete_case, "Complete case"),
    dplyr::bind_rows(lapply(
      names(imputed_prepared),
      function(method) outcome_distribution(imputed_prepared[[method]], method)
    ))
  )

  list(
    sample_summary = sample_summary,
    outcome_distribution = distributions,
    model_results = dplyr::bind_rows(complete_results, imputed_results),
    model_comparison = compare_model_results(complete_results, imputed_results)
  )
}

create_prediction_holdout <- function(real_data, test_fraction, seed) {
  complete <- stats::complete.cases(real_data[research_analysis_variables()])
  candidates <- which(complete)

  if (length(candidates) < 10) {
    stop("Too few fully observed eligible rows to create a prediction holdout.")
  }

  set.seed(seed)
  outcomes <- as.character(real_data$OutcomeLevel[candidates])
  test_indices <- unlist(lapply(split(candidates, outcomes), function(indices) {
    n_test <- max(1L, floor(length(indices) * test_fraction))
    sample(indices, min(n_test, length(indices) - 1L))
  }), use.names = FALSE)

  list(
    train = droplevels(real_data[-test_indices, , drop = FALSE]),
    test = droplevels(real_data[test_indices, , drop = FALSE]),
    source_rows = as.integer(rownames(real_data)[test_indices])
  )
}

prediction_metrics <- function(truth, predicted, method) {
  truth_numeric <- as.integer(ordered(as.character(truth), levels = c("1", "2", "3")))
  predicted_numeric <- as.integer(ordered(as.character(predicted), levels = c("1", "2", "3")))
  errors <- abs(predicted_numeric - truth_numeric)

  data.frame(
    Method = method,
    TestRows = length(truth_numeric),
    Accuracy = mean(predicted_numeric == truth_numeric),
    MeanAbsoluteClassError = mean(errors),
    WithinOneLevel = mean(errors <= 1)
  )
}

run_prediction_validation <- function(real_data, config) {
  split <- create_prediction_holdout(
    real_data,
    test_fraction = config$prediction_test_fraction,
    seed = config$seed
  )
  train_imputed <- impute_real_data_all(split$train, config)

  predictions <- dplyr::bind_rows(lapply(names(train_imputed), function(method) {
    model <- fit_outcome_level_model(prepare_research_data(train_imputed[[method]]))
    predicted <- predict(model, newdata = prepare_research_data(split$test), type = "class")
    data.frame(
      Method = method,
      SourceDataRow = split$source_rows,
      ObservedOutcomeLevel = as.character(split$test$OutcomeLevel),
      PredictedOutcomeLevel = as.character(predicted)
    )
  }))

  metrics <- dplyr::bind_rows(lapply(split(predictions, predictions$Method), function(rows) {
    prediction_metrics(rows$ObservedOutcomeLevel, rows$PredictedOutcomeLevel, rows$Method[[1]])
  }))

  list(
    metrics = dplyr::arrange(metrics, dplyr::desc(.data$Accuracy), .data$MeanAbsoluteClassError),
    predictions = predictions
  )
}

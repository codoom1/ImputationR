continuous_columns <- function(data) {
  names(data)[vapply(data, is.numeric, logical(1))]
}

categorical_columns <- function(data) {
  names(data)[vapply(data, function(x) is.factor(x) || is.character(x), logical(1))]
}

extract_missing_values <- function(data, miss_pos, columns) {
  if (length(columns) == 0) {
    return(NULL)
  }

  as.data.frame(data)[columns][as.matrix(miss_pos[, columns, drop = FALSE])]
}

continuous_metric_values <- function(true, imputed, miss_pos) {
  columns <- continuous_columns(true)

  if (length(columns) == 0) {
    return(list(true = numeric(), imputed = numeric()))
  }

  true_vals <- as.numeric(extract_missing_values(true, miss_pos, columns))
  imputed_vals <- as.numeric(extract_missing_values(imputed, miss_pos, columns))
  valid <- is.finite(true_vals) & is.finite(imputed_vals)

  list(
    true = true_vals[valid],
    imputed = imputed_vals[valid]
  )
}

categorical_metric_values <- function(true, imputed, miss_pos) {
  columns <- categorical_columns(true)

  if (length(columns) == 0) {
    return(list(true = character(), imputed = character()))
  }

  true_vals <- as.character(extract_missing_values(true, miss_pos, columns))
  imputed_vals <- as.character(extract_missing_values(imputed, miss_pos, columns))
  valid <- !is.na(true_vals) & !is.na(imputed_vals)

  list(
    true = true_vals[valid],
    imputed = imputed_vals[valid]
  )
}

empty_metrics <- function(method_name) {
  cbind(data.frame(
    Method = method_name,
    RMSE = NA_real_,
    MAE = NA_real_,
    Bias = NA_real_,
    CategoricalAccuracy = NA_real_,
    CategoricalError = NA_real_
  ), empty_model_recovery_metrics())
}

calculate_metrics <- function(true, imputed, miss_pos) {
  continuous <- continuous_metric_values(true, imputed, miss_pos)
  categorical <- categorical_metric_values(true, imputed, miss_pos)

  continuous_metrics <- if (length(continuous$true) == 0) {
    data.frame(RMSE = NA_real_, MAE = NA_real_, Bias = NA_real_)
  } else {
    data.frame(
      RMSE = Metrics::rmse(continuous$true, continuous$imputed),
      MAE = Metrics::mae(continuous$true, continuous$imputed),
      Bias = mean(continuous$imputed - continuous$true)
    )
  }

  categorical_metrics <- if (length(categorical$true) == 0) {
    data.frame(CategoricalAccuracy = NA_real_, CategoricalError = NA_real_)
  } else {
    accuracy <- mean(categorical$true == categorical$imputed)
    data.frame(
      CategoricalAccuracy = accuracy,
      CategoricalError = 1 - accuracy
    )
  }

  cbind(continuous_metrics, categorical_metrics)
}

evaluate_imputation <- function(
  method_name,
  impute_fn,
  data_miss,
  miss_pos,
  true_data,
  reference_model_results,
  config
) {
  imputed <- tryCatch(
    impute_fn(data_miss, config),
    error = function(error) {
      warning(method_name, " failed: ", conditionMessage(error), call. = FALSE)
      NULL
    }
  )

  if (is.null(imputed)) {
    return(empty_metrics(method_name))
  }

  imputed <- align_imputed_data(imputed, true_data)
  imputed_model_results <- safe_ordinal_model_results(imputed, method_name)
  recovery <- if (is.null(imputed_model_results) || is.null(reference_model_results)) {
    empty_model_recovery_metrics()
  } else {
    model_recovery_metrics(reference_model_results, imputed_model_results)
  }

  cbind(Method = method_name, calculate_metrics(true_data, imputed, miss_pos), recovery)
}

align_imputed_data <- function(imputed, reference) {
  imputed <- as.data.frame(imputed)

  missing_columns <- setdiff(names(reference), names(imputed))
  if (length(missing_columns) > 0) {
    stop("Imputed data is missing column(s): ", paste(missing_columns, collapse = ", "))
  }

  imputed <- imputed[names(reference)]

  for (column in names(reference)) {
    if (is.factor(reference[[column]])) {
      imputed[[column]] <- factor(as.character(imputed[[column]]), levels = levels(reference[[column]]))
    } else {
      imputed[[column]] <- as.numeric(imputed[[column]])
    }
  }

  imputed
}

mean_or_na <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }

  mean(x, na.rm = TRUE)
}

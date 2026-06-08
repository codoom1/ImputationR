make_mcar <- function(data, rate) {
  data_miss <- as.data.frame(data)
  total_cells <- nrow(data_miss) * ncol(data_miss)
  num_miss <- floor(rate * total_cells)

  if (num_miss == 0) {
    return(data_miss)
  }

  miss_idx <- sample.int(total_cells, num_miss)
  miss_rows <- ((miss_idx - 1) %% nrow(data_miss)) + 1
  miss_cols <- ((miss_idx - 1) %/% nrow(data_miss)) + 1
  data_miss[cbind(miss_rows, miss_cols)] <- NA
  data_miss
}

missingness_probability <- function(linear_predictor, target_rate) {
  if (target_rate <= 0 || target_rate >= 1) {
    stop("Missingness rate must be greater than 0 and less than 1.")
  }

  linear_predictor <- as.numeric(linear_predictor)
  if (all(!is.finite(linear_predictor))) {
    return(rep(target_rate, length(linear_predictor)))
  }

  linear_predictor[!is.finite(linear_predictor)] <- 0

  objective <- function(intercept) {
    mean(stats::plogis(intercept + linear_predictor)) - target_rate
  }

  intercept <- stats::uniroot(objective, interval = c(-30, 30))$root
  stats::plogis(intercept + linear_predictor)
}

numeric_missingness_proxy <- function(x) {
  if (is.factor(x)) {
    return(as.numeric(x))
  }

  as.numeric(x)
}

make_mar <- function(data, rate) {
  data_miss <- as.data.frame(data)
  driver_cols <- mar_driver_columns(data_miss)
  target_cols <- setdiff(seq_along(data_miss), driver_cols)
  target_rate <- min(rate * ncol(data_miss) / length(target_cols), 0.99)
  predictor <- 0.03 * numeric_missingness_proxy(data_miss[[driver_cols[[1]]]]) +
    0.40 * numeric_missingness_proxy(data_miss[[driver_cols[[2]]]])
  prob <- missingness_probability(predictor, target_rate)

  for (j in target_cols) {
    miss <- stats::runif(nrow(data_miss)) < prob
    data_miss[miss, j] <- NA
  }

  data_miss
}

mar_driver_columns <- function(data) {
  if (all(c("Month", "Gender") %in% names(data))) {
    return(match(c("Month", "Gender"), names(data)))
  }

  c(1, min(2, ncol(data)))
}

make_mnar <- function(data, rate) {
  data_miss <- as.data.frame(data)

  for (j in seq_len(ncol(data_miss))) {
    proxy <- numeric_missingness_proxy(data_miss[[j]])
    predictor <- as.numeric(scale(proxy))
    predictor[!is.finite(predictor)] <- 0
    prob <- missingness_probability(predictor, rate)
    miss <- stats::runif(nrow(data_miss)) < prob
    data_miss[miss, j] <- NA
  }

  data_miss
}

generate_missing_data <- function(data, mechanism, rate) {
  switch(
    mechanism,
    MCAR = make_mcar(data, rate),
    MAR = make_mar(data, rate),
    MNAR = make_mnar(data, rate),
    stop("Unknown missingness mechanism: ", mechanism)
  )
}

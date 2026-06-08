load_real_data <- function(data_file) {
  data_full <- readxl::read_excel(data_file, na = "NA")
  colnames(data_full) <- make.names(colnames(data_full), unique = TRUE)
  data_full <- as.data.frame(lapply(data_full, prepare_survey_variable))

  all_missing <- vapply(data_full, function(x) all(is.na(x)), logical(1))
  if (any(all_missing)) {
    warning(
      "Dropping entirely missing real-data column(s): ",
      paste(names(data_full)[all_missing], collapse = ", "),
      call. = FALSE
    )
    data_full <- data_full[!all_missing]
  }

  if (ncol(data_full) < 2 || nrow(data_full) < 2) {
    stop("The real dataset must contain at least two rows and two usable columns.")
  }

  data_full
}

prepare_survey_variable <- function(x) {
  if (is.character(x) || is.logical(x)) {
    return(factor(x))
  }

  if (is.numeric(x)) {
    return(classify_survey_variable(x))
  }

  x
}

classify_survey_variable <- function(x, max_factor_levels = 10) {
  values <- stats::na.omit(x)
  unique_values <- unique(values)
  is_integer_coded <- all(abs(values - round(values)) < .Machine$double.eps^0.5)

  if (is_integer_coded && length(unique_values) <= max_factor_levels) {
    return(factor(x))
  }

  as.numeric(x)
}

generate_simulated_data <- function(n) {
  age <- round(pmin(pmax(stats::rnorm(n, mean = 35, sd = 10), 18), 70))
  gender <- stats::rbinom(n, 1, 0.60) + 1
  employment_probability <- stats::plogis(-0.20 + 0.03 * (age - 35))
  employment <- stats::rbinom(n, 1, employment_probability) + 1
  education <- sample(1:3, n, replace = TRUE, prob = c(0.40, 0.55, 0.05))
  marital_probability <- stats::plogis(-0.55 + 0.045 * (age - 35))
  marital_status <- stats::rbinom(n, 1, marital_probability) + 1
  outcome_type_probability <- stats::plogis(
    0.15 + 0.25 * (gender == 2) - 0.20 * (employment == 2)
  )
  outcome_type <- stats::rbinom(n, 1, outcome_type_probability) + 1
  outcome_score <- -0.25 +
    1.10 * (outcome_type == 2) +
    0.20 * (marital_status == 2) -
    0.20 * (employment == 2) +
    stats::rlogis(n)
  outcome_level <- cut(
    outcome_score,
    breaks = c(-Inf, -0.35, 1.10, Inf),
    labels = c("1", "2", "3")
  )

  data.frame(
    Month = factor(sample(month.name, n, replace = TRUE), levels = month.name),
    Age = as.numeric(age),
    Gender = factor(gender, levels = 1:2),
    EmploymentStatus = factor(employment, levels = 1:2),
    Education = factor(education, levels = 1:3),
    OutcomeType = factor(outcome_type, levels = 1:2),
    OutcomeLevel = factor(outcome_level, levels = c("1", "2", "3")),
    marital.status = factor(marital_status, levels = 1:2)
  )
}

save_missingness_summary <- function(data, output_dir) {
  summary <- data.frame(
    Variable = missingness_variable_label(names(data)),
    Missing = colSums(is.na(data)),
    MissingRate = colMeans(is.na(data))
  )
  summary <- summary[order(summary$MissingRate), ]
  summary$Variable <- factor(summary$Variable, levels = summary$Variable)

  plot <- ggplot2::ggplot(
    summary,
    ggplot2::aes(x = .data$Variable, y = .data$MissingRate)
  ) +
    ggplot2::geom_col(width = 0.68, fill = "#4472C4") +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.1f%%", .data$MissingRate * 100)),
      hjust = -0.15,
      size = 3.5
    ) +
    ggplot2::coord_flip() +
    ggplot2::scale_y_continuous(
      labels = function(x) paste0(round(x * 100), "%"),
      limits = c(0, max(summary$MissingRate) * 1.22),
      expand = ggplot2::expansion(mult = c(0, 0.02))
    ) +
    ggplot2::labs(x = NULL, y = "Missing observations (%)") +
    publication_theme(base_size = 11) +
    ggplot2::theme(
      plot.title = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank()
    )

  save_publication_plot(plot, "missingness_summary", output_dir)
  invisible(TRUE)
}

missingness_variable_label <- function(x) {
  labels <- c(
    "EmploymentStatus" = "EmploymentStatus",
    "OutcomeType" = "OutcomeType",
    "OutcomeLevel" = "OutcomeLevel",
    "marital.status" = "marital.status"
  )
  ifelse(x %in% names(labels), unname(labels[x]), x)
}

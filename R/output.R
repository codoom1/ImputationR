write_results <- function(
  results,
  final_results,
  selection_summary,
  real_imputed_datasets,
  selected_method,
  output_dir
) {
  table_dir <- output_subdir(output_dir, "tables")
  data_dir <- output_subdir(output_dir, "data")
  readr::write_csv(results, file.path(table_dir, "simulation_results.csv"))
  readr::write_csv(final_results, file.path(table_dir, "final_results.csv"))
  readr::write_csv(selection_summary, file.path(table_dir, "method_selection.csv"))
  for (method in names(real_imputed_datasets)) {
    readr::write_csv(
      real_imputed_datasets[[method]],
      file.path(data_dir, paste0("real_data_imputed_", method, ".csv"))
    )
  }
  readr::write_csv(
    real_imputed_datasets[[selected_method]],
    file.path(data_dir, "real_data_imputed_selected.csv")
  )
  invisible(TRUE)
}

write_research_analysis <- function(analysis, output_dir) {
  table_dir <- output_subdir(output_dir, "tables")
  data_dir <- output_subdir(output_dir, "data")
  readr::write_csv(analysis$analytic_cohort, file.path(data_dir, "real_analysis_cohort.csv"))
  readr::write_csv(analysis$sample_summary, file.path(table_dir, "research_sample_summary.csv"))
  readr::write_csv(analysis$outcome_distribution, file.path(table_dir, "research_outcome_distribution.csv"))
  readr::write_csv(analysis$model_results, file.path(table_dir, "research_model_results.csv"))
  readr::write_csv(analysis$model_comparison, file.path(table_dir, "research_model_comparison.csv"))
  readr::write_csv(analysis$exclusion_summary, file.path(table_dir, "research_exclusion_summary.csv"))
  readr::write_csv(
    analysis$prediction_validation$metrics,
    file.path(table_dir, "prediction_validation_metrics.csv")
  )
  readr::write_csv(
    analysis$prediction_validation$predictions,
    file.path(table_dir, "prediction_validation_predictions.csv")
  )
  save_research_comparison_plot(analysis$model_results, output_dir)
  invisible(TRUE)
}

write_config_summary <- function(config, selected_method, output_dir) {
  summary <- data.frame(
    Setting = c(
      "Data file",
      "Monte Carlo replications",
      "Synthetic sample size",
      "Simulation variables",
      "Parallel workers",
      "Simulation mechanisms",
      "Simulation rates",
      "Real-data missing rate",
      "Selection target rate",
      "Selected balanced imputation method",
      "Real-data algorithms applied",
      "Prediction holdout fraction",
      "MICE imputations",
      "MICE maximum iterations",
      "MICEForest trees",
      "Random seed"
    ),
    Value = c(
      config$data_file,
      config$monte_carlo_reps,
      config$simulation_n,
      paste(config$simulation_variables, collapse = ", "),
      config$simulation_workers,
      paste(config$mechanisms, collapse = ", "),
      paste0(paste(format(round(config$rates * 100, 2), trim = TRUE), collapse = "%, "), "%"),
      ifelse(is.null(config$real_missing_rate), NA, round(config$real_missing_rate * 100, 2)),
      ifelse(is.null(config$selection_target_rate), NA, round(config$selection_target_rate * 100, 2)),
      selected_method,
      paste(names(imputation_methods()), collapse = ", "),
      config$prediction_test_fraction,
      config$mice_m,
      config$mice_maxit,
      config$miceforest_trees,
      config$seed
    )
  )

  readr::write_csv(summary, file.path(output_subdir(output_dir, "tables"), "study_configuration.csv"))
  invisible(summary)
}

output_subdir <- function(output_dir, name) {
  path <- file.path(output_dir, name)
  dir.create(path, showWarnings = FALSE, recursive = TRUE)
  path
}

save_research_comparison_plot <- function(model_results, output_dir) {
  plot_data <- dplyr::filter(
    model_results,
    .data$Term != "Education3",
    is.finite(.data$OddsRatio),
    is.finite(.data$ConfLow),
    is.finite(.data$ConfHigh)
  )
  plot_data$Term <- predictor_label(plot_data$Term)
  plot_data$Term <- factor(plot_data$Term, levels = rev(unique(plot_data$Term)))

  plot <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = .data$Term,
      y = .data$OddsRatio,
      ymin = .data$ConfLow,
      ymax = .data$ConfHigh,
      color = .data$Analysis,
      shape = .data$Analysis
    )
  ) +
    ggplot2::geom_hline(yintercept = 1, linetype = "dashed", color = "grey45", linewidth = 0.5) +
    ggplot2::geom_pointrange(position = ggplot2::position_dodge(width = 0.5), linewidth = 0.55) +
    ggplot2::coord_flip() +
    ggplot2::scale_y_log10(
      breaks = c(0.25, 0.5, 1, 2, 4, 8, 16),
      labels = c("0.25", "0.5", "1", "2", "4", "8", "16")
    ) +
    ggplot2::scale_color_manual(values = analysis_palette()) +
    ggplot2::scale_shape_manual(values = analysis_shapes()) +
    ggplot2::labs(
      x = NULL,
      y = "Adjusted odds ratio (95% CI; log scale)",
      color = NULL,
      shape = NULL
    ) +
    publication_theme(base_size = 11) +
    ggplot2::theme(
      plot.title = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank()
    )

  save_publication_plot(plot, "research_odds_ratio_comparison", output_dir)
}

analysis_palette <- function() {
  c(
    "Complete case" = "#000000",
    "MICE" = "#0072B2",
    "MissForest" = "#D55E00",
    "MICEForest" = "#009E73"
  )
}

analysis_shapes <- function() {
  c("Complete case" = 18, "MICE" = 16, "MissForest" = 17, "MICEForest" = 15)
}

predictor_label <- function(x) {
  labels <- c(
    "Age" = "Age (per year)",
    "Gender2" = "Gender: code 2 vs code 1",
    "EmploymentStatus2" = "EmploymentStatus: code 2 vs code 1",
    "Education2" = "Education: code 2 vs code 1",
    "Education3" = "Education: code 3 vs code 1",
    "OutcomeType2" = "OutcomeType: code 2 vs code 1",
    "marital.status2" = "marital.status: code 2 vs code 1"
  )
  ifelse(x %in% names(labels), unname(labels[x]), x)
}

save_metric_plots <- function(final_results, output_dir) {
  plot_data <- dplyr::filter(
    final_results,
    is.finite(.data$RMSE) |
      is.finite(.data$MAE) |
      is.finite(.data$Bias) |
      is.finite(.data$CategoricalError)
  )

  if (nrow(plot_data) == 0) {
    warning("No finite results available for plotting.", call. = FALSE)
    return(invisible(FALSE))
  }

  plots <- list(
    RMSE_plot = metric_plot(plot_data, "RMSE", "Continuous RMSE by Missing Rate and Mechanism", "RMSE"),
    MAE_plot = metric_plot(plot_data, "MAE", "Continuous MAE by Missing Rate and Mechanism", "MAE"),
    Bias_plot = bias_plot(plot_data),
    Categorical_error_plot = metric_plot(
      plot_data,
      "CategoricalError",
      "Categorical Error by Missing Rate and Mechanism",
      "Categorical error"
    ),
    Coefficient_RMSE_plot = metric_plot(
      plot_data,
      "CoefficientRMSE",
      "Ordinal-Model Coefficient RMSE by Missing Rate and Mechanism",
      "Coefficient RMSE"
    ),
    imputation_benchmark_panel = benchmark_panel_plot(plot_data)
  )

  for (plot_name in names(plots)) {
    save_publication_plot(plots[[plot_name]], plot_name, output_dir)
  }

  invisible(TRUE)
}

metric_plot <- function(data, metric, title, y_label) {
  data <- add_rate_labels(data)
  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$RateLabel,
      y = .data[[metric]],
      color = .data$Method,
      linetype = .data$Method,
      shape = .data$Method,
      group = .data$Method
    )
  ) +
    ggplot2::geom_line(linewidth = 1.05) +
    ggplot2::geom_point(size = 3.1, stroke = 0.9) +
    ggplot2::facet_wrap(~ Mechanism, nrow = 1) +
    publication_scales() +
    ggplot2::labs(
      title = title,
      x = "Missingness rate",
      y = y_label
    ) +
    publication_theme()
}

bias_plot <- function(data) {
  plot_data <- dplyr::mutate(data, AbsBias = abs(.data$Bias))
  metric_plot(plot_data, "AbsBias", "Continuous Absolute Bias by Missing Rate and Mechanism", "Abs(Bias)")
}

benchmark_panel_plot <- function(data) {
  panel_data <- dplyr::bind_rows(
    dplyr::transmute(data, .data$Mechanism, .data$Rate, .data$Method, Metric = "RMSE", Value = .data$RMSE),
    dplyr::transmute(data, .data$Mechanism, .data$Rate, .data$Method, Metric = "MAE", Value = .data$MAE),
    dplyr::transmute(data, .data$Mechanism, .data$Rate, .data$Method, Metric = "Absolute bias", Value = abs(.data$Bias)),
    dplyr::transmute(data, .data$Mechanism, .data$Rate, .data$Method, Metric = "Categorical error", Value = .data$CategoricalError)
  )

  panel_data <- dplyr::filter(panel_data, is.finite(.data$Value))
  panel_data <- add_rate_labels(panel_data)
  panel_data$Metric <- factor(panel_data$Metric, levels = c("RMSE", "MAE", "Absolute bias", "Categorical error"))

  ggplot2::ggplot(
    panel_data,
    ggplot2::aes(
      x = .data$RateLabel,
      y = .data$Value,
      color = .data$Method,
      linetype = .data$Method,
      shape = .data$Method,
      group = .data$Method
    )
  ) +
    ggplot2::geom_line(linewidth = 0.95) +
    ggplot2::geom_point(size = 2.8, stroke = 0.85) +
    ggplot2::facet_grid(
      rows = ggplot2::vars(.data$Metric),
      cols = ggplot2::vars(.data$Mechanism),
      scales = "free_y",
      switch = "y"
    ) +
    publication_scales() +
    ggplot2::labs(
      x = "Missingness rate",
      y = NULL
    ) +
    publication_theme(base_size = 10) +
    ggplot2::theme(
      plot.title = ggplot2::element_blank(),
      strip.placement = "outside",
      strip.text.y.left = ggplot2::element_text(angle = 0, face = "bold", margin = ggplot2::margin(3, 5, 3, 3)),
      panel.spacing = grid::unit(0.65, "lines"),
      axis.text.x = ggplot2::element_text(size = 8),
      legend.position = "bottom"
    )
}

publication_scales <- function() {
  list(
    ggplot2::scale_color_manual(values = publication_palette(), breaks = method_order()),
    ggplot2::scale_linetype_manual(
      values = c("MICE" = "solid", "MissForest" = "longdash", "MICEForest" = "dotdash"),
      breaks = method_order()
    ),
    ggplot2::scale_shape_manual(
      values = c("MICE" = 16, "MissForest" = 17, "MICEForest" = 15),
      breaks = method_order()
    )
  )
}

add_rate_labels <- function(data) {
  rates <- sort(unique(data$Rate))
  labels <- vapply(
    rates,
    function(rate) {
      percent <- rate * 100
      if (abs(percent - round(percent)) < 0.005) {
        paste0(round(percent), "%")
      } else {
        paste0(format(round(percent, 2), nsmall = 2, trim = TRUE), "%")
      }
    },
    character(1)
  )
  data$RateLabel <- factor(data$Rate, levels = rates, labels = labels)
  data
}

method_order <- function() {
  c("MICE", "MissForest", "MICEForest")
}

publication_palette <- function() {
  c(
    "MICE" = "#0072B2",
    "MissForest" = "#D55E00",
    "MICEForest" = "#009E73"
  )
}

publication_theme <- function(base_size = 13) {
  ggplot2::theme_classic(base_size = base_size, base_family = "sans") +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 2, hjust = 0, margin = ggplot2::margin(b = 8)),
      axis.title = ggplot2::element_text(face = "bold"),
      axis.text = ggplot2::element_text(color = "black"),
      axis.line = ggplot2::element_line(color = "black", linewidth = 0.45),
      axis.ticks = ggplot2::element_line(color = "black", linewidth = 0.45),
      strip.background = ggplot2::element_rect(fill = "grey92", color = "black", linewidth = 0.35),
      strip.text = ggplot2::element_text(face = "bold", color = "black"),
      legend.position = "bottom",
      legend.title = ggplot2::element_blank(),
      legend.key.width = grid::unit(1.4, "cm"),
      legend.text = ggplot2::element_text(size = base_size - 1),
      panel.grid.major.y = ggplot2::element_line(color = "grey88", linewidth = 0.3),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(10, 12, 8, 10)
    )
}

save_publication_plot <- function(plot, plot_name, output_dir) {
  figure_dir <- output_subdir(output_dir, "figures")
  is_panel <- identical(plot_name, "imputation_benchmark_panel")
  is_forest <- identical(plot_name, "research_odds_ratio_comparison")
  is_missing <- identical(plot_name, "missingness_summary")
  width <- if (is_panel) 8.5 else if (is_forest) 7.8 else if (is_missing) 6.5 else 7.2
  height <- if (is_panel) 7.3 else if (is_forest) 4.8 else if (is_missing) 4.2 else 4.4

  ggplot2::ggsave(
    filename = file.path(figure_dir, paste0(plot_name, ".png")),
    plot = plot,
    width = width,
    height = height,
    units = "in",
    dpi = 600,
    bg = "white"
  )

  ggplot2::ggsave(
    filename = file.path(figure_dir, paste0(plot_name, ".pdf")),
    plot = plot,
    width = width,
    height = height,
    units = "in",
    device = grDevices::pdf,
    bg = "white"
  )
}

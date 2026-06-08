script_path <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
script_path <- gsub("~[+]~", " ", script_path)
project_root <- if (length(script_path) == 1) {
  dirname(dirname(normalizePath(script_path)))
} else {
  getwd()
}

source(file.path(project_root, "R", "config.R"))
source(file.path(project_root, "R", "packages.R"))
source(file.path(project_root, "R", "data.R"))
source(file.path(project_root, "R", "missingness.R"))
source(file.path(project_root, "R", "imputation.R"))
source(file.path(project_root, "R", "metrics.R"))
source(file.path(project_root, "R", "simulation.R"))
source(file.path(project_root, "R", "analysis.R"))
source(file.path(project_root, "R", "output.R"))

main <- function() {
  old_wd <- setwd(project_root)
  on.exit(setwd(old_wd), add = TRUE)

  config <- project_config()
  check_required_packages(required_packages())

  set.seed(config$seed)
  dir.create(config$output_dir, showWarnings = FALSE, recursive = TRUE)
  output_subdir(config$output_dir, "figures")
  output_subdir(config$output_dir, "tables")
  output_subdir(config$output_dir, "data")

  real_data <- load_real_data(config$data_file)
  analysis_cohort <- prepare_real_analysis_cohort(real_data)
  exclusion_summary <- attr(analysis_cohort, "exclusion_summary")
  config <- add_real_missing_rate_to_config(config, analysis_cohort)
  save_missingness_summary(analysis_cohort, config$output_dir)

  results <- run_simulation(config)
  final_results <- summarise_results(results)
  selection <- select_best_method(final_results, config$selection_target_rate)
  real_imputed_datasets <- impute_real_data_all(analysis_cohort, config)
  research_analysis <- run_research_analysis(analysis_cohort, real_imputed_datasets)
  research_analysis$analytic_cohort <- analysis_cohort
  research_analysis$exclusion_summary <- exclusion_summary
  research_analysis$prediction_validation <- run_prediction_validation(analysis_cohort, config)

  print(final_results)
  message("Selected method for real data: ", selection$method)

  write_results(
    results,
    final_results,
    selection$summary,
    real_imputed_datasets,
    selection$method,
    config$output_dir
  )
  write_research_analysis(research_analysis, config$output_dir)
  write_config_summary(config, selection$method, config$output_dir)
  save_metric_plots(final_results, config$output_dir)

  invisible(final_results)
}

main()

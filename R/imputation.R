impute_mice <- function(data, config) {
  imp <- mice::mice(
    data,
    m = config$mice_m,
    maxit = config$mice_maxit,
    printFlag = FALSE
  )

  as.data.frame(mice::complete(imp))
}

impute_missforest <- function(data, config) {
  unused(config)
  as.data.frame(missForest::missForest(data, verbose = FALSE)$ximp)
}

impute_miceforest <- function(data, config) {
  kernel <- miceRanger::miceRanger(
    data,
    m = config$mice_m,
    maxiter = config$mice_maxit,
    num.trees = config$miceforest_trees,
    verbose = FALSE
  )

  completed <- miceRanger::completeData(kernel, datasets = 1, verbose = FALSE)

  if (is.list(completed) && !is.data.frame(completed)) {
    completed <- completed[[1]]
  }

  as.data.frame(completed)
}

imputation_methods <- function() {
  list(
    MICE = impute_mice,
    MissForest = impute_missforest,
    MICEForest = impute_miceforest
  )
}

unused <- function(...) {
  invisible(NULL)
}

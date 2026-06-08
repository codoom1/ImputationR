check_required_packages <- function(packages) {
  missing_packages <- packages[
    !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
  ]

  if (length(missing_packages) > 0) {
    stop(
      "Install missing package(s) before running this script: ",
      paste(missing_packages, collapse = ", "),
      "\nWith renv, run: renv::restore()"
    )
  }

  invisible(TRUE)
}

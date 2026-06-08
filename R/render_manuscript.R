script_path <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
script_path <- gsub("~[+]~", " ", script_path)
project_root <- if (length(script_path) == 1) {
  dirname(dirname(normalizePath(script_path)))
} else {
  getwd()
}

old_wd <- setwd(project_root)
on.exit(setwd(old_wd), add = TRUE)

source(file.path(project_root, "R", "packages.R"))

check_required_packages(c("knitr", "rmarkdown"))

render_output <- function(format) {
  rmarkdown::render(
    "manuscript_report.Rmd",
    output_format = format,
    output_dir = "outputs",
    quiet = TRUE,
    clean = TRUE
  )
}

# Render sequentially because simultaneous formats share knitr intermediate files.
render_output("html_document")
render_output("pdf_document")

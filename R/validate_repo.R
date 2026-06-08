script_path <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
script_path <- gsub("~[+]~", " ", script_path)
project_root <- if (length(script_path) == 1) {
  dirname(dirname(normalizePath(script_path)))
} else {
  getwd()
}

old_wd <- setwd(project_root)
on.exit(setwd(old_wd), add = TRUE)

r_files <- list.files("R", pattern = "[.]R$", full.names = TRUE)

for (file in r_files) {
  parse(file = file)
}

required_files <- c(
  "README.md",
  "LICENSE",
  "renv.lock",
  "manuscript_report.Rmd",
  "data/README.md",
  "R/run_pipeline.R",
  "R/render_manuscript.R"
)

missing_files <- required_files[!file.exists(required_files)]
if (length(missing_files) > 0) {
  stop("Missing required repository file(s): ", paste(missing_files, collapse = ", "))
}

cat("Analysis repository validation passed.\n")

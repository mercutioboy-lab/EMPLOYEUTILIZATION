# Run once to install project dependencies and create a full renv lockfile.
source("requirements.R")
if (!requireNamespace("renv", quietly = TRUE)) {
  install.packages("renv", repos = "https://cloud.r-project.org")
}
renv::activate(project = ".")
lock_is_populated <- file.exists("renv.lock") &&
  !grepl('"Packages"\\s*:\\s*\\{\\s*\\}', paste(readLines("renv.lock"), collapse = " "))
if (lock_is_populated) {
  renv::restore(prompt = FALSE)
} else {
  install.packages(c(runtime_packages, development_packages),
    repos = "https://cloud.r-project.org")
  renv::snapshot(type = "all", prompt = FALSE)
}


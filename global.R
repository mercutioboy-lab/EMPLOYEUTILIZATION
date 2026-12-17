required_packages <- c(
  "shiny", "shinydashboard", "bslib", "plotly", "DT", "readxl",
  "openxlsx", "dplyr", "tidyr", "blastula", "htmltools"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop("Missing packages: ", paste(missing_packages, collapse = ", "),
       ". Run Rscript bootstrap.R to install dependencies.")
}

invisible(lapply(c("shiny", "shinydashboard", "plotly", "DT", "dplyr", "tidyr"),
  library, character.only = TRUE))

source("R/data_source.R", local = TRUE)
source("R/utilization.R", local = TRUE)
source("R/auth.R", local = TRUE)
source("R/mod_filters.R", local = TRUE)
source("R/mod_analytics.R", local = TRUE)
source("R/mod_email.R", local = TRUE)
source("R/mod_reports.R", local = TRUE)


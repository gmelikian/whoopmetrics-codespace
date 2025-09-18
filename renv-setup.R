# renv-setup.R
# Idempotent bootstrap for renv projects; safe for repeated Codespaces runs.

# Prefer Posit binaries; Linux will fall back to source when binaries absent.
options(
  repos = c(
    PPM  = "https://packagemanager.posit.co/cran/latest",
    CRAN = "https://cran.rstudio.com/"
  ),
  pkgType = "binary",
  timeout = 600,
  HTTPUserAgent = sprintf(
    "R/%s (%s %s %s)",
    getRversion(),
    R.version$platform, R.version$arch, R.version$os
  )
)

# Ensure renv is ready.
if (!requireNamespace("renv", quietly = TRUE)) {
  install.packages("renv")
}
renv::consent(provided = TRUE)

lock_exists <- file.exists("renv.lock")
if (lock_exists) {
  message("Activating existing renv project and restoring lockfile...")
  renv::activate()
  renv::restore(prompt = FALSE)
} else {
  message("No renv.lock detected; initializing fresh project...")
  renv::init(
    bare = TRUE,
    settings = list(
      use.cache = TRUE,
      vcs.ignore.library = TRUE,
      package.dependency.fields = c("Depends", "Imports", "LinkingTo")
    ),
    restart = FALSE
  )
  # Force activate within the current session
  renv::activate()
}

packages <- c(
  "shiny", "shinydashboard", "ggplot2", "plotly", "dplyr",
  "quantreg", "tidyverse", "zoo", "lubridate", "shinycssloaders",
  "shinyWidgets", "promises", "future", "readr", "httr",
  "jsonlite", "yaml", "purrr"
)

installed <- rownames(renv::installed_packages())
to_install <- setdiff(packages, installed)
if (length(to_install)) {
  message("Installing packages: ", paste(to_install, collapse = ", "))
  renv::install(to_install)
} else {
  message("All requested packages already present in the project library.")
}

if (!lock_exists || length(to_install)) {
  renv::snapshot(prompt = FALSE)
  message("renv lockfile updated.")
} else {
  message("renv lockfile already up to date.")
}

cat("\n✅ renv ready (init/restore complete)\n")
cat("📦 Project packages installed.\n")
cat("🚀 You can now run the Shiny app with shiny::runApp(host = '0.0.0.0', port = 3838).\n")

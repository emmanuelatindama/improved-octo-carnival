# -----------------------------------------------------------------------------
# Stability App - shared setup (libraries + helpers)
# Sourced automatically by shiny::runApp() before ui.R and server.R.
# Works both for local testing and for Domino hosting.
# -----------------------------------------------------------------------------

# Resolve the app directory first. It is used by the dependency bootstrap below
# and by the helper-sourcing block at the end. Robust to the working directory
# the app is launched from (local RStudio, runApp() from a parent folder, or
# Domino via app.sh).
app_dir <- tryCatch(
  dirname(normalizePath(sys.frame(1)$ofile)),
  error = function(e) getwd()
)

# --- Hands-off dependency bootstrap ------------------------------------------
# Ensures the required packages are present before they are loaded, so a fresh
# clone (any device) or a fresh Domino container "just runs". It does work only
# when something is actually missing, so normal launches stay fast. Order:
#   1. Activate renv and renv::restore() from renv.lock (pinned versions), then
#   2. install.packages() as a fallback for anything still missing.
# The fallback respects whatever CRAN mirror is already configured (corporate
# mirror, Posit Package Manager, etc.) and only defaults to public CRAN when
# none is set.
local({
  required <- c("shiny", "DT", "readxl", "lmerTest", "lme4", "ggplot2",
                "officer", "flextable", "pdftools")
  still_missing <- function() {
    required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  }

  missing <- still_missing()
  if (length(missing) == 0) return(invisible())

  # (1) renv: activate the project library, then restore from the lockfile.
  activate <- file.path(app_dir, "renv", "activate.R")
  lockfile <- file.path(app_dir, "renv.lock")
  if (file.exists(activate)) {
    try(source(activate), silent = TRUE)   # puts the renv library on .libPaths
    missing <- still_missing()             # activation alone may resolve it
  }
  if (length(missing) > 0 && file.exists(lockfile) &&
      requireNamespace("renv", quietly = TRUE)) {
    message("Stability App: restoring packages from renv.lock ...")
    try(renv::restore(project = app_dir, prompt = FALSE), silent = TRUE)
    missing <- still_missing()
  }

  # (2) Fallback: install anything still missing from the configured mirror.
  if (length(missing) > 0) {
    repos <- getOption("repos")
    if (is.null(repos) || any(repos %in% c("@CRAN@", ""))) {
      repos <- c(CRAN = "https://cloud.r-project.org")
    }
    message("Stability App: installing missing packages: ",
            paste(missing, collapse = ", "))
    try(utils::install.packages(missing, repos = repos), silent = TRUE)
  }

  still <- still_missing()
  if (length(still) > 0) {
    warning("Stability App: these packages are still unavailable: ",
            paste(still, collapse = ", "),
            ". Install them manually, then restart.", call. = FALSE)
  }
})

library(shiny)
library(DT)
library(readxl)
library(lmerTest)
library(ggplot2)

# Source helper modules from R/ (app_dir resolved above).
r_dir <- file.path(app_dir, "R")
if (dir.exists(r_dir)) {
  for (f in sort(list.files(r_dir, pattern = "\\.R$", full.names = TRUE))) {
    source(f)
  }
}

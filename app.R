# Development entry point for running the packaged Shiny app from a source checkout.
# Canonical app implementation lives in inst/shiny-app/vegclass_app_main.R.

resolve_dev_app_dir <- function() {
  candidates <- character(0)

  # Typical case: launched from package root.
  candidates <- c(candidates, file.path(getwd(), "inst", "shiny-app"))

  # If sourced from file, try the script location.
  ofile <- tryCatch(sys.frames()[[1]]$ofile, error = function(e) NULL)
  if (!is.null(ofile) && nzchar(ofile)) {
    script_dir <- dirname(normalizePath(ofile, winslash = "/", mustWork = FALSE))
    candidates <- c(candidates, file.path(script_dir, "inst", "shiny-app"))
  }

  # If run via Rscript --file=..., parse command args.
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) > 0) {
    script_path <- sub("^--file=", "", file_arg[[1]])
    script_dir <- dirname(normalizePath(script_path, winslash = "/", mustWork = FALSE))
    candidates <- c(candidates, file.path(script_dir, "inst", "shiny-app"))
  }

  candidates <- unique(candidates)
  existing <- candidates[dir.exists(candidates)]
  if (length(existing) > 0) {
    return(normalizePath(existing[[1]], winslash = "/", mustWork = TRUE))
  }

  stop(
    "Could not locate app assets under inst/shiny-app. ",
    "Run this script from the package root or use runVegClassApp()."
  )
}

app_dir <- resolve_dev_app_dir()
app_file <- file.path(app_dir, "vegclass_app_main.R")
if (!file.exists(app_file)) {
  stop(sprintf("App entry point was not found: %s", app_file))
}

app_project_root <- normalizePath(file.path(app_dir, "..", ".."), winslash = "/", mustWork = FALSE)
assign("app_root_path", app_dir, envir = globalenv())
assign("app_project_root", app_project_root, envir = globalenv())
sys.source(app_file, envir = globalenv())

if (exists("app", envir = globalenv(), inherits = FALSE)) {
  invisible(get("app", envir = globalenv(), inherits = FALSE))
}

run_dev_app <- function(launch.browser = TRUE, ...) {
  if (!exists("app", envir = globalenv(), inherits = FALSE)) {
    stop("Shiny app object 'app' was not created. Check app initialization in inst/shiny-app/vegclass_app_main.R")
  }

  shiny::runApp(
    appDir = get("app", envir = globalenv(), inherits = FALSE),
    launch.browser = launch.browser,
    ...
  )
}

# Allow one-line launch from console: source("app.R")
if (interactive() && identical(environment(), globalenv())) {
  runVegClassApp()
}

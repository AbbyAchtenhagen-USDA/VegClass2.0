#' Run the vegClass Shiny App
#'
#' Launches the packaged vegClass Shiny application.
#'
#' @param launch.browser Logical. Passed to [shiny::runApp()].
#' @param ... Additional arguments passed to [shiny::runApp()] when
#'   `launch = TRUE`.
#' @param launch Logical. If `TRUE`, run the app. If `FALSE`, return the app
#'   object.
#'
#' @return A Shiny app object when `launch = FALSE`; otherwise starts the app.
#' @export
runVegClassApp <- function(launch.browser = TRUE, ..., launch = TRUE) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("Package 'shiny' is required to run the app. Please install it.")
  }

  find_app_file_in_dir <- function(dir_path) {
    if (!nzchar(dir_path) || !dir.exists(dir_path)) return("")

    exact <- file.path(dir_path, "vegclass_app_main.R")
    if (file.exists(exact)) {
      return(normalizePath(exact, winslash = "/", mustWork = TRUE))
    }

    # Fallback for case or extension variation in installed artifacts.
    alt <- list.files(
      dir_path,
      pattern = "^vegclass_app_main\\\\.[Rr]$",
      full.names = TRUE,
      ignore.case = TRUE
    )
    if (length(alt) > 0) {
      return(normalizePath(alt[[1]], winslash = "/", mustWork = TRUE))
    }

    ""
  }

  safe_system_file <- function(...) {
    out <- tryCatch(
      system.file(..., package = "vegClass2.0"),
      error = function(e) ""
    )
    if (length(out) == 0 || !nzchar(out[[1]])) "" else out[[1]]
  }

  pkg_root <- normalizePath(safe_system_file(), winslash = "/", mustWork = FALSE)
  cwd_norm <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  candidate_dirs <- c(
    # Installed package layout.
    safe_system_file("shiny-app"),
    # Local source layout (load_all / checkout).
    file.path(pkg_root, "shiny-app"),
    file.path(pkg_root, "inst", "shiny-app"),
    file.path(cwd_norm, "inst", "shiny-app"),
    file.path(cwd_norm, "shiny-app")
  )
  candidate_dirs <- unique(candidate_dirs[nzchar(candidate_dirs)])

  app_file <- ""
  for (dir_path in candidate_dirs) {
    maybe <- find_app_file_in_dir(dir_path)
    if (nzchar(maybe)) {
      app_file <- maybe
      break
    }
  }

  if (!nzchar(app_file)) {
    stop(
      "Could not locate vegClass app entry point 'vegclass_app_main.R'. ",
      "If you are using an installed package, reinstall/update vegClass2.0. ",
      "If you are in a source checkout, run from package root or use source('app.R')."
    )
  }

  app_dir <- dirname(app_file)

  app_env <- new.env(parent = globalenv())
  app_env$app_root_path <- normalizePath(app_dir, winslash = "/", mustWork = TRUE)
  app_env$app_project_root <- if (basename(dirname(app_dir)) == "inst") {
    normalizePath(file.path(app_dir, "..", ".."), winslash = "/", mustWork = FALSE)
  } else {
    normalizePath(file.path(app_dir, ".."), winslash = "/", mustWork = FALSE)
  }
  app_env$vegclass_app_autorun <- FALSE

  sys.source(app_file, envir = app_env)

  if (!exists("app", envir = app_env, inherits = FALSE)) {
    stop("The packaged app did not create an 'app' object.")
  }

  app_obj <- get("app", envir = app_env, inherits = FALSE)
  if (!isTRUE(launch)) {
    return(app_obj)
  }

  shiny::runApp(app_obj, launch.browser = launch.browser, ...)
}

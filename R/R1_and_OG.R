#' Run Combined Region 1 and Region 1 Old-Growth Outputs
#'
#' Runs the standalone `R1_OG` workflow first and then appends Region 1 outputs
#' from the standard integrated pathway, aligned by stand-year keys.
#'
#' @param input Path to FVS output SQLite database.
#' @param output Optional output CSV path. If provided, writes combined results.
#' @param num_cores Integer number of cores used by the nested Region 1 run.
#' @param runTitles Optional run title(s) to process.
#' @param allRuns Logical. If `TRUE`, process all run titles in `FVS_Cases`.
#' @param startYear Optional first year to include.
#' @param endYear Optional last year to include.
#' @param startCycle Optional first cycle index to include.
#' @param endCycle Optional last cycle index to include.
#' @param overwriteOut Logical. Included for interface compatibility.
#' @param MPSGcovTyp Included for interface compatibility.
#' @param addHSS Logical. Passed through to both workflows.
#' @param addCompute Logical. Passed through to both workflows.
#' @param addPotFire Logical. Passed through to both workflows.
#' @param addFuels Logical. Passed through to both workflows.
#' @param addCarbon Logical. Passed through to both workflows.
#' @param addVolume Logical. Passed through to both workflows.
#' @param vol1DBH Numeric volume threshold passed through to both workflows.
#' @param vol2DBH Numeric volume threshold passed through to both workflows.
#' @param vol3DBH Numeric volume threshold passed through to both workflows.
#' @param includeCoreMetrics Logical toggle applied to the `R1_OG` segment.
#' @param modStandID Logical. Passed through to nested Region 1 workflow.
#' @param InvDB Path to inventory SQLite database.
#' @param InvStandTbl Inventory stand table name.
#' @param customVars Optional custom variable definition file path.
#' @param use_proj_attributes Logical toggle for `R1_OG` tree attribute mode.
#' @param ProjectName Optional project label passed into `R1_OG` output.
#' @param customOutputScripts Optional character vector of custom script paths.
#' @param custom_script_paths Optional resolved custom script paths.
#' @param custom_output_fn_names Optional function names discovered from custom
#'   scripts, typically passed from `main()`.
#' @param excludeAttributes Optional character vector of attribute names to
#'   remove from final combined output (case-insensitive).
#' @param show_progress Logical. If `TRUE`, prints progress messages.
#' @param progress_callback Optional progress callback passed to nested `main()`.
#'
#' @return Data frame containing `R1_OG` outputs with Region 1 columns appended.
#' @export
R1_and_OG <- function(input,
                      output = NULL,
                      num_cores = NULL,
                      runTitles = NULL,
                      allRuns = FALSE,
                      startYear = NA,
                      endYear = NA,
                      startCycle = NA,
                      endCycle = NA,
                      overwriteOut = TRUE,
                      MPSGcovTyp = NA,
                      addHSS = FALSE,
                      addCompute = FALSE,
                      addPotFire = FALSE,
                      addFuels = FALSE,
                      addCarbon = FALSE,
                      addVolume = FALSE,
                      vol1DBH = 0.1,
                      vol2DBH = 5,
                      vol3DBH = 9,
                      includeCoreMetrics = TRUE,
                      modStandID = TRUE,
                      InvDB = NULL,
                      InvStandTbl = NULL,
                      customVars = NULL,
                      use_proj_attributes = TRUE,
                      ProjectName = NULL,
                      customOutputScripts = NULL,
                      custom_script_paths = NULL,
                      custom_output_fn_names = NULL,
                      excludeAttributes = NULL,
                      show_progress = TRUE,
                      progress_callback = NULL) {

  vcat <- function(...) {
    if (isTRUE(show_progress)) {
      cat(...)
    }
  }

  if (is.null(custom_script_paths)) {
    custom_script_paths <- if (is.null(customOutputScripts)) character(0) else as.character(customOutputScripts)
  }
  custom_script_paths <- unique(trimws(as.character(custom_script_paths)))
  custom_script_paths <- custom_script_paths[nzchar(custom_script_paths)]

  custom_fn_raw <- if (is.null(custom_output_fn_names)) character(0) else custom_output_fn_names
  custom_output_fn_names <- unique(trimws(as.character(custom_fn_raw)))
  custom_output_fn_names <- custom_output_fn_names[nzchar(custom_output_fn_names)]

  vcat("Routing combined processing to R1OG() + main(region=1) for region: R1_and_R1OG\n")

  if (length(custom_script_paths) > 0) {
    for (script_path in custom_script_paths) {
      try(sys.source(script_path, envir = .GlobalEnv), silent = TRUE)
    }
  }

  r1_og_result <- R1OG(
    FVSOutDB = input,
    input = input,
    InvDB = InvDB,
    InvStandTbl = InvStandTbl,
    region = "R1_OG",
    runTitles = runTitles,
    allRuns = allRuns,
    startYear = startYear,
    endYear = endYear,
    startCycle = startCycle,
    endCycle = endCycle,
    showProgress = show_progress,
    # In R1_and_R1OG mode, keep standalone output focused on R1_OG-specific
    # classification fields. Core/core metrics and optional module outputs are
    # sourced from main(region = 1) and appended below.
    includeCoreMetrics = FALSE,
    addHSS = addHSS,
    addCompute = FALSE,
    addPotFire = FALSE,
    addFuels = FALSE,
    addCarbon = FALSE,
    addVolume = FALSE,
    vol1DBH = vol1DBH,
    vol2DBH = vol2DBH,
    vol3DBH = vol3DBH,
    customVars = NULL,
    use_proj_attributes = use_proj_attributes,
    ProjectName = ProjectName,
    customOutputFns = character(0)
  )

  r1_temp_out <- tempfile(pattern = "vegclass_R1_and_R1OG_", fileext = ".csv")
  on.exit(if (file.exists(r1_temp_out)) unlink(r1_temp_out), add = TRUE)

  # Reuse the existing Region 1 pathway and append its outputs onto R1_OG rows.
  main(
    input = input,
    output = r1_temp_out,
    num_cores = num_cores,
    runTitles = runTitles,
    allRuns = allRuns,
    startYear = startYear,
    endYear = endYear,
    startCycle = startCycle,
    endCycle = endCycle,
    overwriteOut = TRUE,
    region = 1,
    MPSGcovTyp = MPSGcovTyp,
    addHSS = addHSS,
    addCompute = addCompute,
    addPotFire = addPotFire,
    addFuels = addFuels,
    addCarbon = addCarbon,
    addVolume = addVolume,
    vol1DBH = vol1DBH,
    vol2DBH = vol2DBH,
    vol3DBH = vol3DBH,
    includeCoreMetrics = TRUE,
    modStandID = modStandID,
    InvDB = InvDB,
    InvStandTbl = InvStandTbl,
    customVars = customVars,
    use_proj_attributes = use_proj_attributes,
    ProjectName = ProjectName,
    customOutputScripts = customOutputScripts,
    excludeAttributes = NULL,
    removeCaseIndices = FALSE,
    show_progress = show_progress,
    progress_callback = progress_callback
  )

  r1_result <- if (file.exists(r1_temp_out)) {
    utils::read.csv(r1_temp_out, stringsAsFactors = FALSE, check.names = FALSE)
  } else {
    data.frame()
  }

  if (nrow(r1_og_result) > 0 && nrow(r1_result) > 0) {
    r1_merge <- as.data.frame(r1_result, stringsAsFactors = FALSE, check.names = FALSE)
    r1_merge$.CASEID_KEY <- as.character(r1_merge$CASEID)
    r1_merge$.STANDID_KEY <- gsub("^_+", "", as.character(r1_merge$STANDID))
    r1_merge$.YEAR_KEY <- suppressWarnings(as.integer(r1_merge$YEAR))

    r1_key_cols <- c("RUNTITLE", "CASEID", "STAND_CN", "STANDID", "VARIANT", "REGION", "YEAR", "CY")
    r1_exclude_cols <- c(r1_key_cols, ".CASEID_KEY", ".STANDID_KEY", ".YEAR_KEY")
    r1_payload <- colnames(r1_merge)[!(toupper(colnames(r1_merge)) %in% toupper(r1_exclude_cols))]
    rename_map <- setNames(r1_payload, r1_payload)
    dup_payload <- r1_payload[r1_payload %in% colnames(r1_og_result)]
    if (length(dup_payload) > 0) {
      rename_map[dup_payload] <- paste0(dup_payload, "_R1")
    }
    colnames(r1_merge)[match(names(rename_map), colnames(r1_merge))] <- unname(rename_map)

    og_merge <- as.data.frame(r1_og_result, stringsAsFactors = FALSE, check.names = FALSE)
    og_merge$.CASEID_KEY <- as.character(og_merge[["Case Id"]])
    og_merge$.STANDID_KEY <- gsub("^_+", "", as.character(og_merge[["Stand Id"]]))
    og_merge$.YEAR_KEY <- suppressWarnings(as.integer(og_merge[["FVS Cycle Year"]]))

    r1_keep <- c(
      ".CASEID_KEY", ".STANDID_KEY", ".YEAR_KEY",
      colnames(r1_merge)[!(toupper(colnames(r1_merge)) %in% toupper(r1_exclude_cols))]
    )

    combined_result <- dplyr::left_join(
      og_merge,
      r1_merge[, r1_keep, drop = FALSE],
      by = c(".CASEID_KEY", ".STANDID_KEY", ".YEAR_KEY")
    )
    combined_result$.CASEID_KEY <- NULL
    combined_result$.STANDID_KEY <- NULL
    combined_result$.YEAR_KEY <- NULL
  } else {
    combined_result <- r1_og_result
    if (nrow(r1_og_result) > 0 && nrow(r1_result) == 0) {
      warning("R1_and_R1OG mode produced R1_OG rows but no Region 1 rows to append.")
    }
  }

  # Guard against key columns leaking back into final combined output,
  # including helper key variants created by join suffixing (for example .1).
  tagged_key_cols <- toupper(colnames(combined_result)) %in% c("CASEID", "STANDID", "YEAR")
  helper_key_cols <- grepl(
    "^\\.?(CASEID|STANDID|YEAR)_KEY(\\.[0-9]+)?$",
    toupper(colnames(combined_result))
  )
  drop_cols <- tagged_key_cols | helper_key_cols
  if (any(drop_cols)) {
    combined_result <- combined_result[, !drop_cols, drop = FALSE]
  }

  excluded_raw <- if (is.null(excludeAttributes)) character(0) else excludeAttributes
  excluded_attr_names <- toupper(trimws(as.character(excluded_raw)))
  excluded_attr_names <- excluded_attr_names[nzchar(excluded_attr_names)]

  if (!is.null(combined_result) && nrow(combined_result) > 0 && length(excluded_attr_names) > 0) {
    col_upper <- toupper(colnames(combined_result))
    keep_cols <- !(col_upper %in% excluded_attr_names)
    dropped_cols <- colnames(combined_result)[!keep_cols]

    if (length(dropped_cols) > 0) {
      combined_result <- combined_result[, keep_cols, drop = FALSE]
      vcat("Excluded attributes from R1_and_R1OG output:", paste(dropped_cols, collapse = ", "), "\n")
    }
  }

  if (!is.null(output) && nzchar(as.character(output)[1])) {
    utils::write.csv(combined_result, file = output, row.names = FALSE)
    vcat("R1_and_R1OG output written to:", output, "\n")
  }

  combined_result
}

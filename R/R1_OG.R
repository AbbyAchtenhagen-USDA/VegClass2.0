r1_og_find_pkg_file <- function(filename) {
  # Prefer installed package extdata; fall back to local project paths.
  candidate_pkgs <- c("vegClass2.0", "vegClass2.0_Draft", "vegClass2.0_Draft_2")
  for (pkg in candidate_pkgs) {
    p <- system.file("extdata", filename, package = pkg)
    if (nzchar(p) && file.exists(p)) return(p)
  }

  fallback_paths <- c(
    file.path(getwd(), "inst", "extdata", filename),
    file.path(getwd(), "extdata", filename)
  )
  existing <- fallback_paths[file.exists(fallback_paths)]
  if (length(existing) > 0) return(existing[[1]])

  ""
}

r1_og_get_lookup_tables <- function() {
  # Cache lookup tables per process to reduce repeated I/O.
  cache <- get0(".vegclass_r1_og_cache", envir = .GlobalEnv, inherits = FALSE)
  if (is.list(cache) && isTRUE(cache$ready)) return(cache)

  if (!requireNamespace("RODBC", quietly = TRUE)) {
    stop("Package 'RODBC' is required to read US_OFE_config.accdb for R1 old-growth output.")
  }
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("Package 'readxl' is required to read TotalAge_Calc.xlsx for R1 old-growth output.")
  }

  config_path <- r1_og_find_pkg_file("US_OFE_config.accdb")
  if (!nzchar(config_path)) {
    stop("US_OFE_config.accdb was not found in package extdata paths.")
  }

  total_age_path <- r1_og_find_pkg_file("TotalAge_Calc.xlsx")
  if (!nzchar(total_age_path)) {
    stop("TotalAge_Calc.xlsx was not found in package extdata paths.")
  }

  configDB <- RODBC::odbcConnectAccess2007(config_path)
  on.exit(try(RODBC::odbcClose(configDB), silent = TRUE), add = TRUE)

  r1Thresholds <- subset(
    RODBC::sqlFetch(configDB, "R1_OFE"),
    select = -c(
      DBH_Variation,
      Percent_Dead_Broken_Top,
      Probability_Down_Woody,
      Percent_Decay,
      Number_Canopy_Layers,
      TPA_Snags_gt9in,
      Number_Samples
    )
  )
  r1Thresholds$Zone <- trimws(as.character(r1Thresholds$Zone))
  r1Thresholds$OG_Vegtype <- trimws(as.character(r1Thresholds$OG_Vegtype))

  r1.htog.xwalk <- RODBC::sqlFetch(configDB, "R1_HT_OGxwalk")
  names(r1.htog.xwalk)[names(r1.htog.xwalk) == "HT_CODE_N"] <- "PV_CODE"
  r1.htog.xwalk$PV_CODE <- trimws(as.character(r1.htog.xwalk$PV_CODE))
  r1.htog.xwalk$HT_Desc <- trimws(as.character(r1.htog.xwalk$HT_Desc))
  r1.htog.xwalk$EMT_OGG_A <- trimws(as.character(r1.htog.xwalk$EMT_OGG_A))
  r1.htog.xwalk$WMT_OGG_A <- trimws(as.character(r1.htog.xwalk$WMT_OGG_A))
  r1.htog.xwalk$NID_OGG_A <- trimws(as.character(r1.htog.xwalk$NID_OGG_A))

  r1.OGtypes <- RODBC::sqlFetch(configDB, "R1_OGtypes")
  r1.OGtypes$Zone <- trimws(as.character(r1.OGtypes$Zone))
  r1.OGtypes$Domspp <- trimws(as.character(r1.OGtypes$Domspp))
  r1.OGtypes$Habitat_Type_Group <- trimws(as.character(r1.OGtypes$Habitat_Type_Group))
  r1.OGtypes$OG_Vegtype <- trimws(as.character(r1.OGtypes$OG_Vegtype))

  r1.spptypes <- RODBC::sqlFetch(configDB, "R1_spptypes")
  r1.spptypes$Zone <- trimws(as.character(r1.spptypes$Zone))
  r1.spptypes$Domspp <- trimws(as.character(r1.spptypes$Domspp))
  r1.spptypes$SpeciesFIA <- suppressWarnings(as.integer(r1.spptypes$SPCD))
  r1.spptypes <- r1.spptypes[!(r1.spptypes$Domspp == "MAF" & r1.spptypes$SpeciesFIA == 19), , drop = FALSE]

  TotalAgeCalc <- readxl::read_excel(total_age_path)
  TotalAgeCalc <- as.data.frame(TotalAgeCalc, stringsAsFactors = FALSE)
  TotalAgeCalc$Zone <- trimws(as.character(TotalAgeCalc$Zone))
  TotalAgeCalc$SpeciesPLANTS <- trimws(as.character(TotalAgeCalc$SpeciesPLANTS))
  TotalAgeCalc$Habitat_Type_Group <- trimws(as.character(TotalAgeCalc$Habitat_Type_Group))
  TotalAgeCalc$Age_to_Add <- suppressWarnings(as.numeric(TotalAgeCalc$Age_to_Add))

  cache <- list(
    ready = TRUE,
    r1Thresholds = r1Thresholds,
    r1.htog.xwalk = r1.htog.xwalk,
    r1.OGtypes = r1.OGtypes,
    r1.spptypes = r1.spptypes,
    TotalAgeCalc = TotalAgeCalc
  )
  assign(".vegclass_r1_og_cache", cache, envir = .GlobalEnv)
  cache
}

r1_og_resolve_inv_table <- function(con, preferred_table = NULL) {
  # Resolve table name robustly across case differences and legacy naming.
  all_tables <- dbListTables(con)

  if (!is.null(preferred_table) && nzchar(preferred_table)) {
    exact <- all_tables[all_tables == preferred_table]
    if (length(exact) > 0) return(exact[[1]])

    ci <- all_tables[tolower(all_tables) == tolower(preferred_table)]
    if (length(ci) > 0) return(ci[[1]])
  }

  matched <- all_tables[grep("FVS_STANDINIT", all_tables, ignore.case = TRUE)]
  if (length(matched) > 0) return(matched[[1]])

  if (!is.null(preferred_table) && nzchar(preferred_table)) return(preferred_table)
  if (length(all_tables) > 0) return(all_tables[[1]])
  ""
}

r1_og_match_inv_cols <- function(con, table_name, expected_cols) {
  # Build a case-insensitive source->target column map for inventory queries.
  normalize_col_name <- function(x) gsub("[^a-z0-9]", "", tolower(as.character(x)))
  db_cols <- dbListFields(con, table_name)
  out <- setNames(rep(NA_character_, length(expected_cols)), expected_cols)
  for (nm in expected_cols) {
    m <- db_cols[normalize_col_name(db_cols) == normalize_col_name(nm)]
    if (length(m) > 0) out[[nm]] <- m[[1]]
  }
  out
}

`%||%` <- function(lhs, rhs) if (is.null(lhs) || length(lhs) == 0) rhs else lhs

#' Run Region 1 Old-Growth Classification in Standalone Mode
#'
#' Runs the Region 1 old-growth workflow directly from FVS output and inventory
#' databases without using `main()`. 
#' @param FVSOutDB Path to FVS output SQLite database containing
#'   `FVS_Cases`, `FVS_Summary2`, and `FVS_TreeList`.
#' @param input Optional alias for `FVSOutDB`, for compatibility with
#'   `main()`-style calls.
#' @param InvDB Path to inventory SQLite database containing stand-init fields.
#' @param InvStandTbl Preferred stand-init table name in `InvDB`.
#' @param region Region value to classify. Must be `"R1_OG"`.
#' @param runTitles Optional run title(s) to process. Ignored when `allRuns = TRUE`.
#' @param allRuns If `TRUE`, process all run titles in `FVS_Cases`.
#' @param startYear Optional first year to include.
#' @param endYear Optional last year to include.
#' @param startCycle Optional first cycle index (within each stand) to include.
#' @param endCycle Optional last cycle index (within each stand) to include.
#' @param rmvCodes Integer vector of `RmvCode` values to keep from `FVS_Summary2`.
#'   Default is `c(0L, 1L)`.
#' @param showProgress If `TRUE`, print stage progress messages.
#' @param includeCoreMetrics If `TRUE`, compute and append standard core metrics
#'   (for example, `CAN_COV`, `BA`, `TPA`, `QMD`) to R1_OG output.
#'   Metrics are calculated from each stand-year tree slice.
#' @param addHSS Logical. Included for interface compatibility with `main()` and
#'   ignored by this function.
#' @param addCompute Logical. If `TRUE`, appends columns from `FVS_COMPUTE`
#'   for matching case-year records.
#' @param addPotFire Logical. If `TRUE`, appends potential fire columns from
#'   `FVS_POTFIRE`/`FVS_POTFIRE_EAST` based on variant.
#' @param addFuels Logical. If `TRUE`, appends columns from `FVS_FUELS`
#'   for matching case-year records.
#' @param addCarbon Logical. If `TRUE`, appends columns from `FVS_CARBON`
#'   for matching case-year records.
#' @param addVolume Logical. Included for interface compatibility with `main()`
#'   and used to append volume outputs.
#' @param vol1DBH Minimum DBH threshold used in `VOL1`/`DEADVOL1` calculations
#'   when `addVolume = TRUE`.
#' @param vol2DBH Minimum DBH threshold used in `VOL2`/`DEADVOL2` calculations
#'   when `addVolume = TRUE`.
#' @param vol3DBH Minimum DBH threshold used in `VOL3`/`DEADVOL3` calculations
#'   when `addVolume = TRUE`.
#' @param customVars Optional path to custom variable specification file
#'   used by `customAttr()`. When provided, custom attributes are appended
#'   to `R1_OG` output.
#' @param use_proj_attributes Logical flag for R1_OG tree inputs. When `TRUE`
#'   (default), each stand-year uses projected tree attributes from that year.
#'   Trees first appearing after a stand's first modeled year are treated as
#'   regeneration and assigned a starting age of 5.
#'   When `FALSE`, classifier inputs use tree attributes from each stand's
#'   inventory year (`INV_YEAR` from the inventory stand table), reused across
#'   stand-years with each tree age reduced by 1 before classification.
#' @param customOutputFns Optional character vector of custom function names,
#'   where each function has signature `function(data, context)`. Each function
#'   is executed once per stand-year slice. Return a one-row object (data frame,
#'   list, or vector) to append custom columns to the output.
#' @param ... Additional arguments accepted for compatibility with
#'   `main()`-style standalone calls and ignored by this function (including
#'   `output` and `excludeAttributes`, which are handled by `main()`).
#'
#' @details
#' Progress output includes a final elapsed-time line using the same format as
#' `main()`:
#' `"Total processing time: <hours> hours <minutes> minutes <seconds> seconds"`.
#'
#' For `customOutputFns`, each function receives:
#' - `data`: the current stand-year tree slice from `FVS_TreeList`.
#' - `context`: a list of runtime metadata (for example `region`, `caseID`,
#'   `standID`, `year`, `variant`, DB/table info, volume thresholds, and flags).
#'
#' @return Data frame of Region 1 old-growth results, keyed by stand-year
#'   records and optionally augmented with core metrics, module outputs,
#'   custom variables, and custom output function columns.
#' @export
R1OG <- function(FVSOutDB,
                              input = NULL,
                              InvDB,
                              InvStandTbl = "FVS_STANDINIT",
                              region = "R1_OG",
                              runTitles = NULL,
                              allRuns = FALSE,
                              startYear = NA,
                              endYear = NA,
                              startCycle = NA,
                              endCycle = NA,
                              rmvCodes = c(0L, 1L),
                              showProgress = TRUE,
                              includeCoreMetrics = FALSE,
                              addHSS = FALSE,
                              addCompute = FALSE,
                              addPotFire = FALSE,
                              addFuels = FALSE,
                              addCarbon = FALSE,
                              addVolume = FALSE,
                              vol1DBH = 0,
                              vol2DBH = 5,
                              vol3DBH = 9,
                              customVars = NULL,
                              use_proj_attributes = TRUE,
                              customOutputFns = NULL,
                              ...) {
  # =============================================================================
  # 0. SETUP AND INPUT VALIDATION
  # =============================================================================

  advance_progress <- function(label = NULL) {
    if (isTRUE(showProgress) && !is.null(label) && nzchar(label)) {
      cat(sprintf("%s\n", label))
    }
  }

  r1og_start_time <- Sys.time()
  on.exit({
    # Mirror main() elapsed-time formatting for consistency across pathways.
    elapsed_seconds <- as.numeric(difftime(Sys.time(), r1og_start_time, units = "secs"))
    elapsed_seconds <- as.integer(round(elapsed_seconds, 0))

    elapsed_hours <- elapsed_seconds %/% 3600
    elapsed_minutes <- (elapsed_seconds %/% 60) %% 60
    remaining_seconds <- elapsed_seconds %% 60

    advance_progress(sprintf(
      "Total processing time: %s hours %s minutes %s seconds",
      elapsed_hours,
      elapsed_minutes,
      remaining_seconds
    ))
  }, add = TRUE)

  if ((missing(FVSOutDB) || is.null(FVSOutDB) || !nzchar(as.character(FVSOutDB))) &&
      !is.null(input) && nzchar(as.character(input))) {
    FVSOutDB <- input
  }

  if (!requireNamespace("DBI", quietly = TRUE) || !requireNamespace("RSQLite", quietly = TRUE)) {
    stop("Packages 'DBI' and 'RSQLite' are required.")
  }
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("Package 'dplyr' is required.")
  }
  suppressPackageStartupMessages(library(dplyr))

  if (is.null(FVSOutDB) || !nzchar(FVSOutDB) || !file.exists(FVSOutDB)) {
    stop("FVSOutDB must be a valid SQLite file path.")
  }
  if (is.null(InvDB) || !nzchar(InvDB) || !file.exists(InvDB)) {
    stop("InvDB must be a valid SQLite file path.")
  }

  region_norm <- toupper(trimws(as.character(region)[1]))
  if (!identical(region_norm, "R1_OG")) {
    stop("region must be exactly 'R1_OG' for R1_OG mode.")
  }
  region_num <- 1L

  if (!allRuns && is.null(runTitles)) {
    stop("No runs specified in runTitles and allRuns is FALSE.")
  }

  if (!is.null(runTitles)) {
    runTitles <- toupper(trimws(as.character(runTitles)))
    runTitles <- runTitles[nzchar(runTitles)]
  }

  dots <- list(...)
  project_name <- dots$ProjectName %||% dots$projectName %||% NA_character_
  project_name <- as.character(project_name)[1]
  output <- dots$output %||% NULL
  excludeAttributes <- dots$excludeAttributes %||% NULL
  customOutputFns <- unique(trimws(as.character(customOutputFns %||% character(0))))
  customOutputFns <- customOutputFns[nzchar(customOutputFns)]

  includeCoreMetrics <- isTRUE(includeCoreMetrics)
  use_proj_attributes <- isTRUE(use_proj_attributes)

  if (!is.null(output) || (!is.null(excludeAttributes) && length(excludeAttributes) > 0)) {
    advance_progress("Some optional arguments are ignored in R1OG(): output and excludeAttributes.")
  }

  # =============================================================================
  # 1. LOAD REQUIRED TABLES FROM OUTPUT + INVENTORY DATABASES
  # =============================================================================

  out_con <- DBI::dbConnect(RSQLite::SQLite(), FVSOutDB)
  on.exit(try(DBI::dbDisconnect(out_con), silent = TRUE), add = TRUE)

  inv_con <- DBI::dbConnect(RSQLite::SQLite(), InvDB)
  on.exit(try(DBI::dbDisconnect(inv_con), silent = TRUE), add = TRUE)

  advance_progress("Connected to databases")

  required_out_tables <- c("FVS_Cases", "FVS_Summary2", "FVS_TreeList")
  out_tables <- DBI::dbListTables(out_con)
  missing_out_tables <- required_out_tables[!required_out_tables %in% out_tables]
  if (length(missing_out_tables) > 0) {
    stop(sprintf("FVSOutDB is missing required tables: %s", paste(missing_out_tables, collapse = ", ")))
  }

  cases <- DBI::dbGetQuery(
    out_con,
    "SELECT CaseID, StandID, Stand_CN, RunTitle, Groups, Variant FROM FVS_Cases"
  )
  if (nrow(cases) > 0) {
    cases$RunTitle <- toupper(as.character(cases$RunTitle))
  }
  if (!allRuns) {
    found_runs <- unique(cases$RunTitle)
    missing_runs <- setdiff(runTitles, found_runs)
    if (length(missing_runs) > 0) {
      stop(sprintf(
        "Run titles not found in FVS_Cases: %s",
        paste(missing_runs, collapse = ", ")
      ))
    }
    cases <- cases[cases$RunTitle %in% runTitles, , drop = FALSE]
  }
  summary2 <- DBI::dbGetQuery(
    out_con,
    "SELECT StandID, ForTyp, CaseID, Year, RmvCode FROM FVS_Summary2"
  )
  tree_fields <- DBI::dbListFields(out_con, "FVS_TreeList")
  tree_required <- c("CaseID", "StandID", "Year", "TreeId", "SpeciesPLANTS", "SpeciesFIA", "DBH", "TPA", "TreeAge")
  missing_tree_required <- setdiff(tree_required, tree_fields)
  if (length(missing_tree_required) > 0) {
    stop(sprintf("FVS_TreeList is missing required columns: %s", paste(missing_tree_required, collapse = ", ")))
  }

  # Optional columns used by core metric calculations.
  tree_optional <- c("Ht", "CrWidth", "TCuFt", "MCuFt", "SCuFt", "BdFt", "SBdFt", "MortPA")
  tree_present <- c(tree_required, intersect(tree_optional, tree_fields))
  treelist <- DBI::dbGetQuery(
    out_con,
    paste("SELECT", paste(tree_present, collapse = ", "), "FROM FVS_TreeList")
  )

  for (opt_col in setdiff(tree_optional, names(treelist))) {
    treelist[[opt_col]] <- NA_real_
  }

  advance_progress("Loaded FVS output tables")

  inv_tbl_resolved <- r1_og_resolve_inv_table(inv_con, InvStandTbl)
  if (!nzchar(inv_tbl_resolved)) {
    stop("Unable to resolve inventory stand table in InvDB.")
  }

  inv_expected <- c("STAND_ID", "STAND_CN", "INV_YEAR", "NUM_PLOTS", "STATE", "REGION", "FOREST", "DISTRICT", "PV_CODE", "PV_REF_CODE")
  inv_col_map <- r1_og_match_inv_cols(inv_con, inv_tbl_resolved, inv_expected)

  inv_select <- vapply(inv_expected, function(nm) {
    # Keep a stable output schema: missing columns are returned as NULL aliases.
    src <- inv_col_map[[nm]]
    if (is.na(src)) {
      paste0("NULL AS ", DBI::dbQuoteIdentifier(inv_con, nm))
    } else if (nm == "STAND_CN") {
      paste0("CAST(", DBI::dbQuoteIdentifier(inv_con, src), " AS TEXT) AS ", DBI::dbQuoteIdentifier(inv_con, nm))
    } else {
      paste0(DBI::dbQuoteIdentifier(inv_con, src), " AS ", DBI::dbQuoteIdentifier(inv_con, nm))
    }
  }, character(1))
  stand_id_source <- inv_col_map[["STAND_ID"]]
  stand_id_output_select <- if (is.na(stand_id_source)) {
    paste0("NULL AS ", DBI::dbQuoteIdentifier(inv_con, "STAND_ID_OUTPUT"))
  } else {
    paste0(
      "CAST(", DBI::dbQuoteIdentifier(inv_con, stand_id_source), " AS TEXT) AS ",
      DBI::dbQuoteIdentifier(inv_con, "STAND_ID_OUTPUT")
    )
  }
  inv_select <- c(inv_select, stand_id_output_select)

  inv_qry <- paste(
    paste("SELECT", paste(inv_select, collapse = ", ")),
    "FROM", DBI::dbQuoteIdentifier(inv_con, inv_tbl_resolved)
  )
  stand_input <- DBI::dbGetQuery(inv_con, inv_qry)
  names(stand_input) <- toupper(names(stand_input))

  stand_input <- stand_input |>
    rename(StandID = STAND_ID, Stand_CN = STAND_CN, StandID_Output = STAND_ID_OUTPUT) |>
    mutate(Stand_CN = as.character(Stand_CN))

  advance_progress("Loaded inventory stand table")

  # =============================================================================
  # 2. BUILD STAND-YEAR RECORDS FOR REGION 1
  # =============================================================================

  rmvCodes <- suppressWarnings(as.integer(rmvCodes))
  rmvCodes <- rmvCodes[!is.na(rmvCodes)]

  stand_data <- cases |>
    inner_join(summary2, by = c("StandID", "CaseID")) |>
    filter(.data$RmvCode %in% rmvCodes) |>
    left_join(stand_input, by = c("Stand_CN", "StandID")) |>
    mutate(REGION = suppressWarnings(as.integer(.data$REGION))) |>
    filter(.data$REGION == region_num)

  # At this point each row is one stand-year record eligible for R1_OG tests.

  stand_data$Year <- suppressWarnings(as.integer(stand_data$Year))
  if (!is.na(startYear)) {
    stand_data <- stand_data[stand_data$Year >= suppressWarnings(as.integer(startYear)), , drop = FALSE]
  }
  if (!is.na(endYear)) {
    stand_data <- stand_data[stand_data$Year <= suppressWarnings(as.integer(endYear)), , drop = FALSE]
  }

  # Cycle filters are applied after ordering years within each stand/case sequence.
  if (!is.na(startCycle) || !is.na(endCycle)) {
    stand_data <- stand_data |>
      group_by(.data$CaseID, .data$StandID) |>
      arrange(.data$Year, .by_group = TRUE) |>
      mutate(.cycle_idx = row_number())

    if (!is.na(startCycle)) {
      stand_data <- stand_data |>
        filter(.data$.cycle_idx >= suppressWarnings(as.integer(startCycle)))
    }
    if (!is.na(endCycle)) {
      stand_data <- stand_data |>
        filter(.data$.cycle_idx <= suppressWarnings(as.integer(endCycle)))
    }

    stand_data <- stand_data |>
      ungroup() |>
      select(-".cycle_idx")
  }

  n_region1_stands <- length(unique(as.character(stand_data$StandID)))
  n_region1_rows <- nrow(stand_data)
  if (isTRUE(showProgress)) {
    cat(sprintf(
      "REGION == %s unique stands found: %s (all stand-year records: %s)\n",
      region_num,
      format(n_region1_stands, big.mark = ","),
      format(n_region1_rows, big.mark = ",")
    ))
  }

  advance_progress("Joined and filtered stand-year records")

  if (nrow(stand_data) == 0) {
    warning(sprintf("No stand-year records found for REGION == %s after Summary2 and stand joins.", region_num))
    return(data.frame())
  }

  # =============================================================================
  # 3. PREP TREE DATA AND R1 LOOKUPS
  # =============================================================================

  tree <- treelist |>
    mutate(
      Year = suppressWarnings(as.integer(.data$Year)),
      SpeciesFIA = suppressWarnings(as.integer(.data$SpeciesFIA)),
      DBH = suppressWarnings(as.numeric(.data$DBH)),
      TPA = suppressWarnings(as.numeric(.data$TPA)),
      TreeAge = suppressWarnings(as.numeric(.data$TreeAge)),
      Ht = suppressWarnings(as.numeric(.data$Ht)),
      CrWidth = suppressWarnings(as.numeric(.data$CrWidth)),
      TCuFt = suppressWarnings(as.numeric(.data$TCuFt)),
      MCuFt = suppressWarnings(as.numeric(.data$MCuFt)),
      SCuFt = suppressWarnings(as.numeric(.data$SCuFt)),
      BdFt = suppressWarnings(as.numeric(.data$BdFt)),
      SBdFt = suppressWarnings(as.numeric(.data$SBdFt)),
      MortPA = suppressWarnings(as.numeric(.data$MortPA)),
      tbaac = ifelse(.data$TPA > 0, .data$TPA * 3.141593 * (.data$DBH / 24)^2, NA_real_),
      TREEBA = .data$tbaac,
      TREECC = ifelse(.data$TPA > 0, pi * (.data$CrWidth / 2)^2 * (.data$TPA / 43560) * 100, NA_real_)
    )

  if (use_proj_attributes) {
    # In projected mode, trees that first appear after the stand's first
    # modeled year are treated as regeneration and assigned a starting age of 5.
    stand_first_year <- tree |>
      group_by(.data$CaseID, .data$StandID) |>
      summarise(.stand_first_year = suppressWarnings(min(.data$Year, na.rm = TRUE)), .groups = "drop")

    tree_first_year <- tree |>
      group_by(.data$CaseID, .data$StandID, .data$TreeId) |>
      summarise(.tree_first_year = suppressWarnings(min(.data$Year, na.rm = TRUE)), .groups = "drop")

    tree <- tree |>
      left_join(stand_first_year, by = c("CaseID", "StandID")) |>
      left_join(tree_first_year, by = c("CaseID", "StandID", "TreeId")) |>
      mutate(
        .is_regenerated = !is.na(.data$.tree_first_year) & !is.na(.data$.stand_first_year) &
          .data$.tree_first_year > .data$.stand_first_year,
        TreeAge = ifelse(
          .data$.is_regenerated,
          5 + pmax(0, .data$Year - .data$.tree_first_year),
          .data$TreeAge
        )
      ) |>
      select(-".stand_first_year", -".tree_first_year", -".is_regenerated")

    advance_progress("Using projected tree attributes by year (regenerated trees start at TreeAge 5)")
  }

  if (!use_proj_attributes) {
  # 1. Get each stand-case's inventory year (INV_YEAR) and coerce to integer
  stand_inv_year <- unique(stand_data[, c("CaseID", "StandID", "INV_YEAR"), drop = FALSE])
  stand_inv_year$INV_YEAR <- suppressWarnings(as.integer(stand_inv_year$INV_YEAR))

  # Warn about stand-cases missing a valid INV_YEAR (they will be dropped)
  missing_inv_year_pairs <- stand_inv_year[is.na(stand_inv_year$INV_YEAR), c("CaseID", "StandID"), drop = FALSE]
  if (nrow(missing_inv_year_pairs) > 0) {
    warning(sprintf(
      "%s stand-case combinations had no INV_YEAR value in the inventory table and will be skipped when use_proj_attributes is FALSE.",
      nrow(missing_inv_year_pairs)
    ))
  }

  # Keep only stand-cases with a valid INV_YEAR; abort if none remain
  stand_inv_year_valid <- stand_inv_year[!is.na(stand_inv_year$INV_YEAR), , drop = FALSE]
  if (nrow(stand_inv_year_valid) == 0) {
    stop("No valid INV_YEAR values were found in inventory data for selected stand/case combinations.")
  }

  # 2. Match tree$Year type to INV_YEAR, then keep only inventory-year tree rows
  #    (drops modeled growth, mortality, and post-inventory regeneration)
  tree$Year <- suppressWarnings(as.integer(tree$Year))

  inv_tree <- dplyr::inner_join(
    tree,
    dplyr::rename(stand_inv_year_valid, INV_YEAR_KEY = INV_YEAR),
    by = c("CaseID", "StandID")
  ) |>
    dplyr::filter(.data$Year == .data$INV_YEAR_KEY)

  if (nrow(inv_tree) == 0) {
    stop("No FVS_TreeList records matched stand-level INV_YEAR values for selected stands.")
  }

  # 3. Warn if a stand-case had a valid INV_YEAR but no tree rows in that year
  inv_tree_keys <- unique(inv_tree[, c("CaseID", "StandID"), drop = FALSE])
  missing_key_pairs <- dplyr::anti_join(
    stand_inv_year_valid[, c("CaseID", "StandID"), drop = FALSE],
    inv_tree_keys,
    by = c("CaseID", "StandID")
  )

  if (nrow(missing_key_pairs) > 0) {
    warning(sprintf(
      "%s stand-case combinations had INV_YEAR values but no matching FVS_TreeList records at that year and will be skipped when use_proj_attributes is FALSE.",
      nrow(missing_key_pairs)
    ))
  }

  # 4. Apply R1's -1 offset to baseline age, then drop year-specific columns
  #    so all other tree attributes stay frozen at INV_YEAR
  inv_tree$BaseTreeAge <- suppressWarnings(as.numeric(inv_tree$TreeAge)) - 1
  inv_tree$TreeAge <- NULL
  inv_tree$INV_YEAR_KEY <- NULL
  inv_tree$Year <- NULL

  # 5. Build the list of (CaseID, StandID, Year) slices to populate, carrying INV_YEAR along
  target_keys <- unique(stand_data[, c("CaseID", "StandID", "Year"), drop = FALSE])
  target_keys$Year <- suppressWarnings(as.integer(target_keys$Year))
  target_keys <- dplyr::inner_join(
    target_keys,
    stand_inv_year_valid,
    by = c("CaseID", "StandID")
  )

  # 6. Repeat each stand's frozen inventory tree list across all of its years
  #    (many-to-many is expected: multiple years x multiple trees per stand-case)
  tree <- dplyr::inner_join(
    target_keys,
    inv_tree,
    by = c("CaseID", "StandID"),
    relationship = "many-to-many"
  )

  # 7. Advance TreeAge linearly by elapsed years from INV_YEAR, then drop helpers
  tree$TreeAge <- tree$BaseTreeAge + (tree$Year - tree$INV_YEAR)
  tree$BaseTreeAge <- NULL
  tree$INV_YEAR <- NULL

  advance_progress(
    "Using stand-level INV_YEAR tree attributes for all stand-years (TreeAge adjusted by -1)"
  )
  }

  advance_progress("Prepared tree-level attributes")

  lookups <- r1_og_get_lookup_tables()

  # Assign zone and habitat group fields used for OG type/threshold mapping.
  r1StandConditions <- stand_data |>
    mutate(
      Zone = ifelse((!is.na(.data$FOREST) & .data$FOREST > 0),
                    ifelse(.data$FOREST %in% c(2, 8, 11, 12, 15, 18, 9), "EM",
                           ifelse(.data$FOREST %in% c(3, 10, 14, 16) | (.data$FOREST == 13 & .data$STATE == 30), "WM",
                                  ifelse(.data$FOREST %in% c(4, 5, 17, 6) | (.data$FOREST == 13 & .data$STATE %in% c(16, 41, 53)), "NI", ""))),
                    ""),
      PV_CODE = case_when(
        .data$PV_CODE == "000" ~ "0",
        .data$PV_CODE == "010" ~ "10",
        .data$PV_CODE == "040" ~ "40",
        .data$PV_CODE == "050" ~ "50",
        .data$PV_CODE == "051" ~ "51",
        .data$PV_CODE == "052" ~ "52",
        .data$PV_CODE == "070" ~ "70",
        TRUE ~ as.character(.data$PV_CODE)
      )
    ) |>
    left_join(lookups$r1.htog.xwalk, by = c("PV_CODE")) |>
    mutate(
      Habitat_Type_Group = case_when(
        .data$PV_CODE != "" & .data$HT_Desc == "" ~ case_when(
          startsWith(.data$PV_CODE, "CC") ~ "G",
          startsWith(.data$PV_CODE, "CD") ~ "B",
          startsWith(.data$PV_CODE, "CE") & .data$PV_REF_CODE != "202" ~ "I",
          startsWith(.data$PV_CODE, "CH") ~ "G",
          startsWith(.data$PV_CODE, "CP") ~ "A",
          startsWith(.data$PV_CODE, "CW") ~ "E",
          TRUE ~ ""
        ),
        .data$Zone == "EM" ~ .data$EMT_OGG_A,
        .data$Zone == "WM" ~ .data$WMT_OGG_A,
        .data$Zone == "NI" ~ .data$NID_OGG_A,
        TRUE ~ ""
      ),
      OG_Forest_Type_Numeric = case_when(
        .data$Zone == "EM" ~ .data$EMT_OGG_N,
        .data$Zone == "WM" ~ .data$WMT_OGG_N,
        .data$Zone == "NI" ~ .data$NID_OGG_N,
        TRUE ~ NA_real_
      )
    )

  # Identify stand-level dominant species using highest live BA for DBH >= 9.
  stand_dominance_mapping <- r1StandConditions |>
    left_join(tree, by = c("StandID", "CaseID", "Year")) |>
    filter(!is.na(.data$TPA), .data$DBH >= 9) |>
    left_join(lookups$r1.spptypes[, c("Zone", "SpeciesFIA", "Domspp")], by = c("Zone", "SpeciesFIA")) |>
    group_by(.data$StandID, .data$CaseID, .data$Year, .data$Zone, .data$Domspp) |>
    summarise(Species_Stand_BA = sum(.data$tbaac, na.rm = TRUE), .groups = "drop") |>
    group_by(.data$StandID, .data$CaseID, .data$Year) |>
    slice_max(order_by = .data$Species_Stand_BA, n = 1, with_ties = FALSE) |>
    ungroup() |>
    select("StandID", "CaseID", "Year", "Domspp", "Species_Stand_BA")

  # Join thresholds and derive tree-level indicators used in stand-level OG tests.
  r1.tree <- r1StandConditions |>
    left_join(tree, by = c("StandID", "CaseID", "Year")) |>
    left_join(lookups$TotalAgeCalc, by = c("Zone", "SpeciesPLANTS", "Habitat_Type_Group")) |>
    mutate(Total_TreeAge = .data$TreeAge + .data$Age_to_Add) |>
    filter(!is.na(.data$TPA)) |>
    left_join(stand_dominance_mapping, by = c("StandID", "CaseID", "Year")) |>
    left_join(lookups$r1.OGtypes, by = c("Zone", "Domspp", "Habitat_Type_Group")) |>
    mutate(
      tba5 = ifelse(.data$TPA > 0 & .data$DBH >= 5, .data$tbaac, NA_real_),
      tage = ifelse(.data$TPA > 0 & !is.na(.data$Total_TreeAge), .data$Total_TreeAge, NA_real_)
    ) |>
    left_join(lookups$r1Thresholds, by = c("Zone", "OG_Vegtype")) |>
    mutate(
      # WM + OG type 5A uses custom BA threshold only for dominant species SAF.
      minBAgt5ac = case_when(
        .data$Zone == "WM" & toupper(trimws(as.character(.data$OG_Vegtype))) == "5a" & toupper(trimws(as.character(.data$Domspp))) == "SAF" ~ 70,
        TRUE ~ .data$minBAgt5ac
      )
    ) |>
    mutate(
      TPAliveOG = ifelse(.data$TPA > 0 & (.data$minDIAlive > 0 & .data$DBH >= .data$minDIAlive), .data$TPA, NA_real_),
      TPAlgold = ifelse(.data$TPA > 0 & (.data$tage >= .data$minTreeAge), .data$TPAliveOG, NA_real_)
    )

  # =============================================================================
  # 4. STAND-LEVEL AGGREGATION AND OG DECISION LOGIC
  # =============================================================================

  r1.tree.groups <- r1.tree |>
    group_by(.data$CaseID, .data$StandID, .data$Year) |>
    slice(1) |>
    ungroup() |>
    select(-TPAliveOG, -TPAlgold, -tba5)

  r1StandConditionSum <- r1.tree |>
    group_by(.data$CaseID, .data$StandID, .data$Year) |>
    summarise(across(c(TPAliveOG, TPAlgold, tba5), \(x) sum(x, na.rm = TRUE)), .groups = "drop") |>
    left_join(r1.tree.groups, by = c("CaseID", "StandID", "Year"))

  advance_progress("Computed stand-level classification metrics")

  habitat_col <- if ("Habitat_Type_Group.x" %in% names(r1StandConditionSum)) "Habitat_Type_Group.x" else "Habitat_Type_Group"

  missing_reason_map <- c(
    missing_pv_code = "Habitat Type Code",
    missing_domspp = "Domspp",
    missing_habitat_type_group = "OG Habitat Group",
    missing_og_vegtype = "OG_Vegtype",
    missing_thresholds = "Thresholds (Min TPA Meeting Age/DBH, Min Tree Age, Min Tree DBH, Min Live BA/Acre >= 5\" DBH)",
    missing_tree_metrics = "Tree metrics (TPA Live, TPA Meeting Age/DBH, Live BA/Acre >= 5\" DBH)"
  )

  missing_reason_flags <- data.frame(
    missing_pv_code = is.na(r1StandConditionSum$PV_CODE) | trimws(as.character(r1StandConditionSum$PV_CODE)) == "",
    missing_domspp = is.na(r1StandConditionSum$Domspp) | trimws(as.character(r1StandConditionSum$Domspp)) == "",
    missing_habitat_type_group = is.na(r1StandConditionSum[[habitat_col]]) | trimws(as.character(r1StandConditionSum[[habitat_col]])) == "",
    missing_og_vegtype = is.na(r1StandConditionSum$OG_Vegtype) | trimws(as.character(r1StandConditionSum$OG_Vegtype)) == "",
    missing_thresholds = is.na(r1StandConditionSum$minTPAlive) | is.na(r1StandConditionSum$minTreeAge) |
      is.na(r1StandConditionSum$minDIAlive) | is.na(r1StandConditionSum$minBAgt5ac),
    missing_tree_metrics = is.na(r1StandConditionSum$TPAliveOG) | is.na(r1StandConditionSum$TPAlgold) | is.na(r1StandConditionSum$tba5)
  )
  missing_reason_flags[is.na(missing_reason_flags)] <- FALSE

  # Missing-reason flags are evaluated before old-growth criteria to preserve
  # clear diagnostics for records that cannot be assessed.

  # Compute OFE status and preserve explicit reason strings for non-assessable/failing rows.
  r1OG <- r1StandConditionSum |>
    ungroup() |>
    mutate(
      assessable = rowSums(missing_reason_flags) == 0,
      TPAliveOGc = ifelse(!is.na(.data$minTPAlive) & .data$minTPAlive > 0, .data$TPAliveOG, NA_real_),
      TPAlgoldc = ifelse(!is.na(.data$minTPAlive) & .data$minTPAlive > 0, .data$TPAlgold, NA_real_),
      tba5c = ifelse(!is.na(.data$minTPAlive) & .data$minTPAlive > 0, .data$tba5, NA_real_),
      OGlarge = ifelse(!is.na(.data$minTPAlive) & .data$minTPAlive > 0 & .data$TPAliveOGc >= .data$minTPAlive, 1L, 0L),
      OGlargeold = ifelse(!is.na(.data$minTPAlive) & .data$minTPAlive > 0 & .data$TPAlgoldc >= .data$minTPAlive, 1L, 0L),
      OGba = ifelse(!is.na(.data$minTPAlive) & .data$minTPAlive > 0 & .data$tba5c >= .data$minBAgt5ac, 1L, 0L),
      OFE_base = case_when(
        !.data$assessable ~ 2L,
        .data$OGlarge == 1L & .data$OGlargeold == 1L & .data$OGba == 1L ~ 1L,
        TRUE ~ 0L
      ),
      OFE = ifelse(.data$ForTyp == 999, 0, .data$OFE_base)
    )

  r1OG$OFE_comment <- NA_character_
  needs_comment <- rowSums(missing_reason_flags) > 0
  if (any(needs_comment)) {
    r1OG$OFE_comment[needs_comment] <- apply(
      missing_reason_flags[needs_comment, , drop = FALSE],
      1,
      function(flag_row) {
        missing_fields <- unname(missing_reason_map[as.logical(flag_row)])
        paste("Unable to assess old growth. Missing:", missing_fields[1])
      }
    )
  }

  zero_idx <- which(r1OG$OFE == 0)
  if (length(zero_idx) > 0) {
    r1OG$OFE_comment[zero_idx] <- vapply(zero_idx, function(i) {
      if (isTRUE(r1OG$ForTyp[i] == 999)) return("Not Old Growth: Forest Type == 999")
      if (isTRUE(r1OG$OGlarge[i] == 0)) return("Not Old Growth: TPA >= Min Tree DBH below Min Threshold")
      if (isTRUE(r1OG$OGlargeold[i] == 0)) return("Not Old Growth: TPA Meeting Age & DBH below Min Threshold")
      if (isTRUE(r1OG$OGba[i] == 0)) return("Not Old Growth: Live Stand BA/Acre >= 5\" DBH below Min Threshold")
      "Not Old Growth: Is Old Growth? criteria not met"
    }, character(1))
  }

  core_metric_cols <- c(
    "CAN_COV", "BA", "TPA", "QMD", "ZSDI", "RSDI",
    "BA_STM", "TPA_STM", "QMD_STM", "ZSDI_STM", "RSDI_STM",
    "BA_WT_DIA", "BA_WT_HT", "QMD_TOP20"
  )

  if (isTRUE(includeCoreMetrics)) {

    metric_keys <- unique(r1OG[, c("CaseID", "StandID", "Year"), drop = FALSE])
    metric_tree <- inner_join(metric_keys, tree, by = c("CaseID", "StandID", "Year"))

    # Mirror the per-record eligibility used by plotAttr() for core metrics:
    # include rows with DBH in [0, 999), and no additional hidden row filters.
    metric_tree <- metric_tree |>
      filter(!is.na(.data$DBH), .data$DBH >= 0, .data$DBH < 999) |>
      mutate(
        # Keep formulas aligned with plotAttr() internals.
        TBA_CALC = (.data$DBH^2) * .data$TPA * 0.005454154,
        TCC_CALC = pi * (.data$CrWidth / 2)^2 * (.data$TPA / 43560) * 100,
        DBHSQ_CALC = (.data$DBH^2) * .data$TPA,
        ZSDI_CALC = .data$TPA * (.data$DBH / 10)^1.605,
        BAWTD_CALC = .data$DBH * .data$TBA_CALC,
        BAWTH_CALC = .data$Ht * .data$TBA_CALC
      )

    if (nrow(metric_tree) > 0) {
      all_metrics <- metric_tree |>
        group_by(.data$CaseID, .data$StandID, .data$Year) |>
        summarise(
          UNCC = sum(.data$TCC_CALC, na.rm = TRUE),
          BA = sum(.data$TBA_CALC, na.rm = TRUE),
          TPA = sum(.data$TPA, na.rm = TRUE),
          DBHSQ = sum(.data$DBHSQ_CALC, na.rm = TRUE),
          ZSDI = sum(.data$ZSDI_CALC, na.rm = TRUE),
          BAWTD = sum(.data$BAWTD_CALC, na.rm = TRUE),
          BAWTH = sum(.data$BAWTH_CALC, na.rm = TRUE),
          .groups = "drop"
        ) |>
        mutate(
          CAN_COV = correctCC(.data$UNCC),
          QMD = ifelse(.data$TPA > 0, sqrt(.data$DBHSQ / .data$TPA), 0),
          RSDI = .data$TPA * (.data$QMD / 10)^1.605,
          BA_WT_DIA = ifelse(.data$BA > 0, .data$BAWTD / .data$BA, 0),
          BA_WT_HT = ifelse(.data$BA > 0, .data$BAWTH / .data$BA, 0)
        )

      stem_metrics <- metric_tree |>
        group_by(.data$CaseID, .data$StandID, .data$Year) |>
        summarise(
          BA_STM = sum(ifelse(.data$DBH >= 1, .data$TBA_CALC, 0), na.rm = TRUE),
          TPA_STM = sum(ifelse(.data$DBH >= 1, .data$TPA, 0), na.rm = TRUE),
          DBHSQ_STM = sum(ifelse(.data$DBH >= 1, .data$DBHSQ_CALC, 0), na.rm = TRUE),
          ZSDI_STM = sum(ifelse(.data$DBH >= 1, .data$ZSDI_CALC, 0), na.rm = TRUE),
          .groups = "drop"
        ) |>
        mutate(
          QMD_STM = ifelse(.data$TPA_STM > 0, sqrt(.data$DBHSQ_STM / .data$TPA_STM), 0),
          RSDI_STM = .data$TPA_STM * (.data$QMD_STM / 10)^1.605
        )

      all_metrics <- left_join(
        all_metrics,
        stem_metrics[, c("CaseID", "StandID", "Year", "BA_STM", "TPA_STM", "QMD_STM", "ZSDI_STM", "RSDI_STM")],
        by = c("CaseID", "StandID", "Year")
      )

      all_metrics$key_id <- paste(all_metrics$CaseID, all_metrics$StandID, all_metrics$Year, sep = "||")
      tree_split <- split(metric_tree, paste(metric_tree$CaseID, metric_tree$StandID, metric_tree$Year, sep = "||"))

      qmd20_vals <- vapply(names(tree_split), function(k) {
        df <- tree_split[[k]]
        tpa_val <- all_metrics$TPA[match(k, all_metrics$key_id)]
        cc_val <- all_metrics$CAN_COV[match(k, all_metrics$key_id)]
        if (length(tpa_val) == 0 || is.na(tpa_val)) tpa_val <- 0
        if (length(cc_val) == 0 || is.na(cc_val)) cc_val <- 0
        suppressWarnings(as.numeric(qmdTop20(
          data = df,
          stand = "StandID",
          dbh = "DBH",
          expf = "TPA",
          TPA = tpa_val,
          CC = cc_val
        )))
      }, numeric(1))

      all_metrics$QMD_TOP20 <- qmd20_vals[match(all_metrics$key_id, names(qmd20_vals))]

      core_metrics <- left_join(
        metric_keys,
        all_metrics[, c(
          "CaseID", "StandID", "Year",
          "CAN_COV", "BA", "TPA", "QMD", "ZSDI", "RSDI",
          "BA_STM", "TPA_STM", "QMD_STM", "ZSDI_STM", "RSDI_STM",
          "BA_WT_DIA", "BA_WT_HT", "QMD_TOP20"
        )],
        by = c("CaseID", "StandID", "Year")
      )

      for (nm in intersect(core_metric_cols, colnames(core_metrics))) {
        core_metrics[[nm]] <- round(suppressWarnings(as.numeric(core_metrics[[nm]])), 2)
      }
    } else {
      core_metrics <- metric_keys
      for (nm in core_metric_cols) core_metrics[[nm]] <- NA_real_
    }

    # Avoid .x/.y suffix collisions (for example TPA.x/TPA.y) when r1OG already
    # carries tree-level fields from upstream joins.
    existing_metric_cols <- intersect(core_metric_cols, colnames(r1OG))
    if (length(existing_metric_cols) > 0) {
      r1OG <- r1OG[, setdiff(colnames(r1OG), existing_metric_cols), drop = FALSE]
    }

    r1OG <- left_join(r1OG, core_metrics, by = c("CaseID", "StandID", "Year"))
  }

  # Build final output columns/order to match existing R1 OG reporting outputs.
  stand_cn_out <- if ("Stand_CN" %in% names(r1OG)) {
    as.character(r1OG$Stand_CN)
  } else {
    rep(NA_character_, nrow(r1OG))
  }
  stand_id_out <- if ("StandID_Output" %in% names(r1OG)) {
    as.character(r1OG$StandID_Output)
  } else {
    rep(NA_character_, nrow(r1OG))
  }
  missing_stand_id_out <- is.na(stand_id_out) | !nzchar(trimws(stand_id_out))
  stand_id_out[missing_stand_id_out] <- as.character(r1OG$StandID[missing_stand_id_out])
  has_leading_zero <- !is.na(stand_id_out) & grepl("^0", stand_id_out)
  stand_id_out[has_leading_zero] <- paste0("_", stand_id_out[has_leading_zero])

  result <- data.frame(
    `Case Id` = as.character(r1OG$CaseID),
    `Stand CN` = stand_cn_out,
    `SETTING_ID` = stand_id_out,
    `PROJECT_NAME` = project_name,
    `Inventory Year` = suppressWarnings(as.integer(r1OG$INV_YEAR)),
    `FVS Cycle Year` = suppressWarnings(as.integer(r1OG$Year)),
    `Number of Plots` = suppressWarnings(as.numeric(r1OG$NUM_PLOTS)),
    Region = suppressWarnings(as.integer(r1OG$REGION)),
    State = suppressWarnings(as.integer(r1OG$STATE)),
    Forest = suppressWarnings(as.integer(r1OG$FOREST)),
    District = as.character(r1OG$DISTRICT),
    `OG Zone` = as.character(r1OG$Zone),
    Domspp = as.character(r1OG$Domspp),
    `OG Forest Type Numeric` = round(suppressWarnings(as.numeric(r1OG$OG_Forest_Type_Numeric)), 2),
    `PV_CODE` = as.character(r1OG$PV_CODE),
    `PV_REF_CODE` = as.character(r1OG$PV_REF_CODE),
    `OG_HAB_TYPE` = as.character(r1OG[[habitat_col]]),
    `Min TPA Meeting Age & DBH` = round(suppressWarnings(as.numeric(r1OG$minTPAlive)), 2),
    `Min Tree Age` = round(suppressWarnings(as.numeric(r1OG$minTreeAge)), 2),
    `Min Tree DBH` = round(suppressWarnings(as.numeric(r1OG$minDIAlive)), 2),
    `Min Live BA/Acre >= 5" DBH` = round(suppressWarnings(as.numeric(r1OG$minBAgt5ac)), 2),
    `TPA >=Min Tree DBH` = round(suppressWarnings(as.numeric(r1OG$TPAliveOG)), 2),
    `TPA Meeting DBH & Age` = round(suppressWarnings(as.numeric(r1OG$TPAlgold)), 2),
    `Live BA/Acre >= 5" DBH` = round(suppressWarnings(as.numeric(r1OG$tba5)), 2),
    `TPA >= Min Tree DBH Criteria` = suppressWarnings(as.integer(r1OG$OGlarge)),
    `TPA Meeting DBH & Age Criteria` = suppressWarnings(as.integer(r1OG$OGlargeold)),
    `Stand BA Criteria` = suppressWarnings(as.integer(r1OG$OGba)),
    `OLD_GROWTH` = suppressWarnings(as.integer(r1OG$OFE)),
    Comment = as.character(r1OG$OFE_comment),
    `FIA Forest Type` = suppressWarnings(as.integer(r1OG$ForTyp)),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  if (isTRUE(includeCoreMetrics)) {
    base_cols <- intersect(core_metric_cols, colnames(r1OG))
    if (length(base_cols) > 0) {
      base_out <- as.data.frame(r1OG[, base_cols, drop = FALSE], stringsAsFactors = FALSE)
      for (nm in base_cols) {
        base_out[[nm]] <- round(suppressWarnings(as.numeric(base_out[[nm]])), 2)
      }
      result <- cbind(result, base_out)
    }
  }

  # Optional enrichments: compute, potfire, fuels, carbon, and volume.
  join_by_case_year <- function(base_df, add_df) {
    # Standardize supplemental tables so optional outputs can be merged
    # consistently on CaseID + Year regardless of original column casing.
    if (is.null(add_df) || nrow(add_df) == 0) return(base_df)

    names(add_df) <- toupper(names(add_df))
    if (!("CASEID" %in% names(add_df)) || !("YEAR" %in% names(add_df))) {
      return(base_df)
    }

    add_df$CASEID <- as.character(add_df$CASEID)
    add_df$YEAR <- suppressWarnings(as.integer(add_df$YEAR))
    if ("STANDID" %in% names(add_df)) add_df$STANDID <- NULL

    base_df$.CASEID_KEY <- as.character(base_df[["Case Id"]])
    base_df$.YEAR_KEY <- suppressWarnings(as.integer(base_df[["FVS Cycle Year"]]))

    add_cols <- setdiff(names(add_df), c("CASEID", "YEAR"))
    merged <- dplyr::left_join(
      base_df,
      add_df,
      by = c(".CASEID_KEY" = "CASEID", ".YEAR_KEY" = "YEAR")
    )

    merged$.CASEID_KEY <- NULL
    merged$.YEAR_KEY <- NULL
    merged
  }

  selected_case_ids <- unique(as.character(stand_data$CaseID))

  if (isTRUE(addCompute)) {
    if (!RSQLite::dbExistsTable(out_con, "FVS_COMPUTE")) {
      stop("FVS_COMPUTE table not found in input database and addCompute is TRUE.")
    }
    compute_df <- RSQLite::dbGetQuery(out_con, computeQuery(selected_case_ids))
    result <- join_by_case_year(result, compute_df)
    advance_progress("Added FVS_COMPUTE outputs")
  }

  if (isTRUE(addPotFire)) {
    has_potfire <- RSQLite::dbExistsTable(out_con, "FVS_POTFIRE") ||
      RSQLite::dbExistsTable(out_con, "FVS_POTFIRE_EAST")
    if (!has_potfire) {
      stop("No FVS_POTFIRE or FVS_POTFIRE_EAST table found in input database and addPotFire is TRUE.")
    }

    potfire_parts <- list()
    case_variant <- unique(cases[, c("CaseID", "Variant"), drop = FALSE])
    case_variant$Variant <- toupper(as.character(case_variant$Variant))
    variant_groups <- split(as.character(case_variant$CaseID), case_variant$Variant)

    for (v in names(variant_groups)) {
      case_ids_v <- variant_groups[[v]]
      if (length(case_ids_v) == 0) next
      pf <- tryCatch(
        RSQLite::dbGetQuery(out_con, potFireQuery(case_ids_v, v)),
        error = function(e) data.frame()
      )
      if (nrow(pf) > 0) potfire_parts[[length(potfire_parts) + 1]] <- pf
    }

    if (length(potfire_parts) > 0) {
      potfire_df <- dplyr::bind_rows(potfire_parts)
      result <- join_by_case_year(result, potfire_df)
      advance_progress("Added FVS_POTFIRE outputs")
    }
  }

  if (isTRUE(addFuels)) {
    if (!RSQLite::dbExistsTable(out_con, "FVS_FUELS")) {
      stop("FVS_FUELS table not found in input database and addFuels is TRUE.")
    }
    fuels_df <- RSQLite::dbGetQuery(out_con, fuelsQuery(selected_case_ids))
    result <- join_by_case_year(result, fuels_df)
    advance_progress("Added FVS_FUELS outputs")
  }

  if (isTRUE(addCarbon)) {
    if (!RSQLite::dbExistsTable(out_con, "FVS_CARBON")) {
      stop("FVS_CARBON table not found in input database and addCarbon is TRUE.")
    }
    carbon_df <- RSQLite::dbGetQuery(out_con, carbonQuery(selected_case_ids))
    result <- join_by_case_year(result, carbon_df)
    advance_progress("Added FVS_CARBON outputs")
  }

  if (isTRUE(addVolume)) {
    vol_keys <- unique(r1OG[, c("CaseID", "StandID", "Year", "Variant"), drop = FALSE])
    vol_rows <- vector("list", nrow(vol_keys))

    for (i in seq_len(nrow(vol_keys))) {
      k_case <- as.character(vol_keys$CaseID[[i]])
      k_stand <- as.character(vol_keys$StandID[[i]])
      k_year <- suppressWarnings(as.integer(vol_keys$Year[[i]]))
      k_variant <- toupper(as.character(vol_keys$Variant[[i]]))

      tree_slice <- tree[
        tree$CaseID == k_case & tree$StandID == k_stand & tree$Year == k_year,
        ,
        drop = FALSE
      ]

      if (k_variant %in% c("CS", "LS", "NE", "SN")) {
        vol1 <- "MCuFt"; vol2 <- "SCuFt"; vol3 <- "SBdFt"
      } else {
        vol1 <- "TCuFt"; vol2 <- "MCuFt"; vol3 <- "BdFt"
      }

      vols <- volumeCalc(
        data = tree_slice,
        stand = "StandID",
        dbh = "DBH",
        expf = "TPA",
        expfM = "MortPA",
        vol1 = vol1,
        vol2 = vol2,
        vol3 = vol3,
        vol1DBH = vol1DBH,
        vol2DBH = vol2DBH,
        vol3DBH = vol3DBH
      )

      vol_rows[[i]] <- data.frame(
        CASEID = k_case,
        YEAR = k_year,
        VOL1 = as.numeric(vols[["VOL1"]]),
        VOL2 = as.numeric(vols[["VOL2"]]),
        VOL3 = as.numeric(vols[["VOL3"]]),
        DEADVOL1 = as.numeric(vols[["VOL4"]]),
        DEADVOL2 = as.numeric(vols[["VOL5"]]),
        DEADVOL3 = as.numeric(vols[["VOL6"]]),
        stringsAsFactors = FALSE
      )
    }

    volume_df <- do.call(rbind, vol_rows)
    result <- join_by_case_year(result, volume_df)
    advance_progress("Added volume outputs")
  }

  if (!is.null(customVars) && nzchar(trimws(as.character(customVars)[1]))) {
    cust_path <- as.character(customVars)[1]
    if (!file.exists(cust_path)) {
      warning(sprintf("customVars file not found: %s", cust_path))
    } else {
      custom_keys <- unique(r1OG[, c("CaseID", "StandID", "Year", "Variant"), drop = FALSE])
      custom_rows <- vector("list", nrow(custom_keys))

      for (i in seq_len(nrow(custom_keys))) {
        k_case <- as.character(custom_keys$CaseID[[i]])
        k_stand <- as.character(custom_keys$StandID[[i]])
        k_year <- suppressWarnings(as.integer(custom_keys$Year[[i]]))
        k_variant <- toupper(as.character(custom_keys$Variant[[i]]))

        tree_slice <- tree[
          tree$CaseID == k_case & tree$StandID == k_stand & tree$Year == k_year,
          ,
          drop = FALSE
        ]

        if (k_variant %in% c("CS", "LS", "NE", "SN")) {
          vol1 <- "MCuFt"; vol2 <- "SCuFt"; vol3 <- "SBdFt"
        } else {
          vol1 <- "TCuFt"; vol2 <- "MCuFt"; vol3 <- "BdFt"
        }

        cust_df <- tryCatch(
          customAttr(
            data = tree_slice,
            region = 1,
            stand = "StandID",
            species = "SpeciesPLANTS",
            dbh = "DBH",
            ht = "Ht",
            crwidth = "CrWidth",
            expf = "TPA",
            vol1 = vol1,
            vol2 = vol2,
            vol3 = vol3,
            vol1DBH = vol1DBH,
            vol2DBH = vol2DBH,
            vol3DBH = vol3DBH,
            customVars = cust_path
          ),
          error = function(e) NULL
        )

        row_df <- data.frame(
          CASEID = k_case,
          YEAR = k_year,
          stringsAsFactors = FALSE
        )

        if (!is.null(cust_df) && nrow(cust_df) > 0) {
          for (nm in colnames(cust_df)) {
            row_df[[nm]] <- suppressWarnings(as.numeric(cust_df[[nm]][[1]]))
          }
        }

        custom_rows[[i]] <- row_df
      }

      custom_df <- do.call(rbind, custom_rows)
      result <- join_by_case_year(result, custom_df)
      advance_progress("Added customVars outputs")
    }
  }

  if (length(customOutputFns) > 0) {
    custom_keys <- unique(r1OG[, c("CaseID", "StandID", "Year", "Variant"), drop = FALSE])
    custom_rows <- vector("list", nrow(custom_keys))

    missing_fn_warned <- character(0)
    failed_fn_warned <- character(0)
    invalid_row_warned <- character(0)

    for (i in seq_len(nrow(custom_keys))) {
      k_case <- as.character(custom_keys$CaseID[[i]])
      k_stand <- as.character(custom_keys$StandID[[i]])
      k_year <- suppressWarnings(as.integer(custom_keys$Year[[i]]))
      k_variant <- toupper(as.character(custom_keys$Variant[[i]]))

      tree_slice <- tree[
        tree$CaseID == k_case & tree$StandID == k_stand & tree$Year == k_year,
        ,
        drop = FALSE
      ]

      if (k_variant %in% c("CS", "LS", "NE", "SN")) {
        vol1 <- "MCuFt"; vol2 <- "SCuFt"; vol3 <- "SBdFt"
      } else {
        vol1 <- "TCuFt"; vol2 <- "MCuFt"; vol3 <- "BdFt"
      }

      context <- list(
        # Context mirrors main() custom output contract so shared functions can
        # run unchanged in standalone R1_OG mode.
        region = region,
        MPSGcovTyp = NULL,
        addHSS = addHSS,
        plotvals = NULL,
        stand = "StandID",
        species = "SpeciesPLANTS",
        dbh = "DBH",
        ht = "Ht",
        expf = "TPA",
        crwidth = "CrWidth",
        vol1 = vol1,
        vol2 = vol2,
        vol3 = vol3,
        vol1DBH = vol1DBH,
        vol2DBH = vol2DBH,
        vol3DBH = vol3DBH,
        InvDB = InvDB,
        InvStandTbl = InvStandTbl,
        customVars = customVars,
        includeCoreMetrics = includeCoreMetrics,
        caseID = k_case,
        standID = k_stand,
        year = k_year,
        variant = k_variant,
        runTitles = runTitles,
        allRuns = allRuns
      )

      row_df <- data.frame(
        CASEID = k_case,
        YEAR = k_year,
        stringsAsFactors = FALSE
      )

      for (fn_name in customOutputFns) {
        fn <- get0(fn_name, mode = "function", inherits = TRUE)
        if (is.null(fn)) {
          if (!(fn_name %in% missing_fn_warned)) {
            warning(sprintf("Custom output function '%s' was not found in the current environment.", fn_name))
            missing_fn_warned <- c(missing_fn_warned, fn_name)
          }
          next
        }

        extra <- tryCatch(
          fn(data = tree_slice, context = context),
          error = function(e) {
            if (!(fn_name %in% failed_fn_warned)) {
              warning(sprintf("Custom output function '%s' failed: %s", fn_name, e$message))
              failed_fn_warned <<- c(failed_fn_warned, fn_name)
            }
            NULL
          }
        )
        if (is.null(extra)) next

        if (!is.data.frame(extra)) {
          if (is.list(extra)) {
            extra <- as.data.frame(extra, stringsAsFactors = FALSE, check.names = FALSE)
          } else {
            extra <- as.data.frame(as.list(extra), stringsAsFactors = FALSE, check.names = FALSE)
          }
        }

        if (nrow(extra) != 1) {
          if (!(fn_name %in% invalid_row_warned)) {
            warning(sprintf("Custom output function '%s' returned %d rows; expected 1. Skipping.", fn_name, nrow(extra)))
            invalid_row_warned <- c(invalid_row_warned, fn_name)
          }
          next
        }

        existing_names <- colnames(row_df)
        input_names <- colnames(extra)
        output_names <- input_names
        used_names <- existing_names

        # De-duplicate returned column names to avoid overwriting previous
        # custom outputs when multiple functions emit the same field name.
        for (k in seq_along(input_names)) {
          base_name <- input_names[k]
          candidate <- base_name
          suffix <- 2

          while (candidate %in% used_names) {
            candidate <- paste0(base_name, suffix)
            suffix <- suffix + 1
          }

          output_names[k] <- candidate
          used_names <- c(used_names, candidate)
        }

        colnames(extra) <- output_names
        if (ncol(extra) > 0) row_df <- cbind(row_df, extra)
      }

      custom_rows[[i]] <- row_df
    }

    custom_output_df <- dplyr::bind_rows(custom_rows)
    if (nrow(custom_output_df) > 0) {
      result <- join_by_case_year(result, custom_output_df)
      advance_progress("Added customOutputFns outputs")
    }
  }

  # =============================================================================
  # 5. FINALIZE
  # =============================================================================

  advance_progress("Assembled final output table")

  advance_progress("Finished R1_OG run")

  result
}


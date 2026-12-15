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

  configDB <- odbcConnectAccess2007(config_path)
  on.exit(try(odbcClose(configDB), silent = TRUE), add = TRUE)

  r1Thresholds <- subset(
    sqlFetch(configDB, "R1_OFE"),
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

  r1.htog.xwalk <- sqlFetch(configDB, "R1_HT_OGxwalk")
  names(r1.htog.xwalk)[names(r1.htog.xwalk) == "HT_CODE_N"] <- "PV_CODE"
  r1.htog.xwalk$PV_CODE <- trimws(as.character(r1.htog.xwalk$PV_CODE))
  r1.htog.xwalk$HT_Desc <- trimws(as.character(r1.htog.xwalk$HT_Desc))
  r1.htog.xwalk$EMT_OGG_A <- trimws(as.character(r1.htog.xwalk$EMT_OGG_A))
  r1.htog.xwalk$WMT_OGG_A <- trimws(as.character(r1.htog.xwalk$WMT_OGG_A))
  r1.htog.xwalk$NID_OGG_A <- trimws(as.character(r1.htog.xwalk$NID_OGG_A))

  r1.OGtypes <- sqlFetch(configDB, "R1_OGtypes")
  r1.OGtypes$Zone <- trimws(as.character(r1.OGtypes$Zone))
  r1.OGtypes$Domspp <- trimws(as.character(r1.OGtypes$Domspp))
  r1.OGtypes$Habitat_Type_Group <- trimws(as.character(r1.OGtypes$Habitat_Type_Group))
  r1.OGtypes$OG_Vegtype <- trimws(as.character(r1.OGtypes$OG_Vegtype))

  r1.spptypes <- sqlFetch(configDB, "R1_spptypes")
  r1.spptypes$Zone <- trimws(as.character(r1.spptypes$Zone))
  r1.spptypes$Domspp <- trimws(as.character(r1.spptypes$Domspp))
  r1.spptypes$SpeciesFIA <- suppressWarnings(as.integer(r1.spptypes$SPCD))
  r1.spptypes <- r1.spptypes[!(r1.spptypes$Domspp == "MAF" & r1.spptypes$SpeciesFIA == 19), , drop = FALSE]

  TotalAgeCalc <- read_excel(total_age_path)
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

r1_og_pick_col <- function(data, candidates) {
  match <- candidates[candidates %in% colnames(data)]
  if (length(match) == 0) return(NULL)
  match[[1]]
}

r1_og_resolve_inv_table <- function(con, preferred_table = NULL) {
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
  db_cols <- dbListFields(con, table_name)
  out <- setNames(rep(NA_character_, length(expected_cols)), expected_cols)
  for (nm in expected_cols) {
    m <- db_cols[tolower(db_cols) == tolower(nm)]
    if (length(m) > 0) out[[nm]] <- m[[1]]
  }
  out
}

r1_og_report_region1_count <- function(con, inv_db, inv_tbl) {
  cache <- get0(".vegclass_r1_og_region1_count_cache", envir = .GlobalEnv, inherits = FALSE)
  if (!is.list(cache)) cache <- list()

  cache_key <- paste0(normalizePath(inv_db, winslash = "/", mustWork = FALSE), "::", tolower(inv_tbl %||% ""))
  if (!is.null(cache[[cache_key]])) return(invisible(cache[[cache_key]]))

  inv_tbl_resolved <- r1_og_resolve_inv_table(con, inv_tbl)
  if (!nzchar(inv_tbl_resolved)) {
    warning("[R1_OG] Could not resolve inventory stand table for REGION == 1 precheck.")
    cache[[cache_key]] <- NA_integer_
    assign(".vegclass_r1_og_region1_count_cache", cache, envir = .GlobalEnv)
    return(invisible(NA_integer_))
  }

  col_map <- r1_og_match_inv_cols(con, inv_tbl_resolved, c("REGION"))
  region_col <- col_map[["REGION"]]
  if (is.na(region_col)) {
    warning("[R1_OG] REGION column not found in inventory stand table; cannot report REGION == 1 count.")
    cache[[cache_key]] <- NA_integer_
    assign(".vegclass_r1_og_region1_count_cache", cache, envir = .GlobalEnv)
    return(invisible(NA_integer_))
  }

  qry <- paste(
    "SELECT COUNT(*) AS n_region1",
    "FROM", dbQuoteIdentifier(con, inv_tbl_resolved),
    "WHERE CAST(", dbQuoteIdentifier(con, region_col), " AS INTEGER) = 1"
  )

  n_region1 <- tryCatch({
    suppressWarnings(as.integer(dbGetQuery(con, qry)$n_region1[[1]]))
  }, error = function(e) NA_integer_)

  cache[[cache_key]] <- n_region1
  assign(".vegclass_r1_og_region1_count_cache", cache, envir = .GlobalEnv)
  invisible(n_region1)
}

r1_og_intish <- function(x) {
  chr <- trimws(as.character(x))
  chr[!nzchar(chr)] <- NA_character_
  num <- suppressWarnings(as.numeric(chr))
  suppressWarnings(as.integer(num))
}

`%||%` <- function(lhs, rhs) if (is.null(lhs) || length(lhs) == 0) rhs else lhs

#' Run Region 1 Old-Growth Classification in Standalone Mode
#'
#' Runs the Region 1 old-growth workflow directly from FVS output and inventory
#' databases without using `main()`. This follows the same bulk-join pattern as
#' the standalone R1 test script (Cases + Summary2 + TreeList + stand-init).
#'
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
#' @param includeBaseMetrics If `TRUE`, compute and append standard base metrics
#'   (for example, `CAN_COV`, `BA`, `TPA`, `QMD`) to standalone R1_OG output.
#'   This argument is accepted for compatibility but ignored by this function.
#' @param addHSS Logical. Included for interface compatibility with `main()` and
#'   ignored by this function.
#' @param addCompute Logical. Included for interface compatibility with `main()`
#'   and ignored by this function.
#' @param addPotFire Logical. Included for interface compatibility with `main()`
#'   and ignored by this function.
#' @param addFuels Logical. Included for interface compatibility with `main()`
#'   and ignored by this function.
#' @param addCarbon Logical. Included for interface compatibility with `main()`
#'   and ignored by this function.
#' @param addVolume Logical. Included for interface compatibility with `main()`
#'   and ignored by this function.
#' @param customVars Optional path to custom variable specification file
#'   used by `customAttr()`. Accepted for compatibility but ignored by this
#'   function.
#' @param customOutputFns Optional character vector of custom function names,
#'   where each function has signature `function(data, context)`. Accepted for
#'   compatibility but ignored by this function.
#' @param output Optional output file path. Use `.csv` or `.xlsx` extension.
#'   When `NULL`, no file is written.
#' @param excludeAttributes Optional character vector of output columns to
#'   remove from final output. Matching is case-insensitive.
#' @param ... Additional arguments accepted for compatibility with
#'   `main()`-style standalone calls and ignored by this function.
#'
#' @return Data frame of Region 1 old-growth results.
#' @export
runR1OGStandalone <- function(FVSOutDB,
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
                              includeBaseMetrics = FALSE,
                              addHSS = FALSE,
                              addCompute = FALSE,
                              addPotFire = FALSE,
                              addFuels = FALSE,
                              addCarbon = FALSE,
                              addVolume = FALSE,
                              customVars = NULL,
                              customOutputFns = NULL,
                              output = NULL,
                              excludeAttributes = NULL,
                              ...) {
  # =============================================================================
  # 0. SETUP AND INPUT VALIDATION
  # =============================================================================

  advance_progress <- function(label = NULL) {
    if (isTRUE(showProgress) && !is.null(label) && nzchar(label)) {
      cat(sprintf("%s\n", label))
    }
  }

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

  if (is.null(FVSOutDB) || !nzchar(FVSOutDB) || !file.exists(FVSOutDB)) {
    stop("FVSOutDB must be a valid SQLite file path.")
  }
  if (is.null(InvDB) || !nzchar(InvDB) || !file.exists(InvDB)) {
    stop("InvDB must be a valid SQLite file path.")
  }

  region_norm <- toupper(trimws(as.character(region)[1]))
  if (!identical(region_norm, "R1_OG")) {
    stop("region must be exactly 'R1_OG' for standalone R1_OG mode.")
  }
  region_num <- 1L

  if (!allRuns && is.null(runTitles)) {
    stop("No runs specified in runTitles and allRuns is FALSE.")
  }

  if (!is.null(runTitles)) {
    runTitles <- toupper(trimws(as.character(runTitles)))
    runTitles <- runTitles[nzchar(runTitles)]
  }

  if (isTRUE(includeBaseMetrics) || isTRUE(addVolume) || isTRUE(addCompute) ||
      isTRUE(addPotFire) || isTRUE(addFuels) || isTRUE(addCarbon) ||
      !is.null(customVars) || (!is.null(customOutputFns) && length(customOutputFns) > 0)) {
    advance_progress("Optional enrichment arguments are ignored here; use main(..., region = 'R1_OG') for enriched outputs")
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

  # Optional columns used by base metric calculations.
  tree_optional <- c("Ht", "CrWidth", "TCuFt", "MCuFt", "SCuFt", "BdFt", "SBdFt")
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
    src <- inv_col_map[[nm]]
    if (is.na(src)) {
      paste0("NULL AS ", DBI::dbQuoteIdentifier(inv_con, nm))
    } else if (nm == "STAND_CN") {
      paste0("CAST(", DBI::dbQuoteIdentifier(inv_con, src), " AS TEXT) AS ", DBI::dbQuoteIdentifier(inv_con, nm))
    } else {
      paste0(DBI::dbQuoteIdentifier(inv_con, src), " AS ", DBI::dbQuoteIdentifier(inv_con, nm))
    }
  }, character(1))

  inv_qry <- paste(
    paste("SELECT", paste(inv_select, collapse = ", ")),
    "FROM", DBI::dbQuoteIdentifier(inv_con, inv_tbl_resolved)
  )
  stand_input <- DBI::dbGetQuery(inv_con, inv_qry)
  names(stand_input) <- toupper(names(stand_input))

  stand_input <- stand_input |>
    rename(StandID = STAND_ID, Stand_CN = STAND_CN) |>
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
      select(-.data$.cycle_idx)
  }

  n_region1_stands <- length(unique(as.character(stand_data$StandID)))
  n_region1_rows <- nrow(stand_data)
  if (isTRUE(showProgress)) {
    cat(sprintf(
      "REGION == %s stands found: %s (stand-year records: %s)\n",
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
      SpeciesFIA = suppressWarnings(as.integer(.data$SpeciesFIA)),
      DBH = suppressWarnings(as.numeric(.data$DBH)),
      TPA = suppressWarnings(as.numeric(.data$TPA)),
      TreeAge = suppressWarnings(as.numeric(.data$TreeAge)),
      Ht = suppressWarnings(as.numeric(.data$Ht)),
      CrWidth = suppressWarnings(as.numeric(.data$CrWidth)),
      MCuFt = suppressWarnings(as.numeric(.data$MCuFt)),
      SCuFt = suppressWarnings(as.numeric(.data$SCuFt)),
      SBdFt = suppressWarnings(as.numeric(.data$SBdFt)),
      tbaac = ifelse(.data$TPA > 0, .data$TPA * 3.141593 * (.data$DBH / 24)^2, NA_real_),
      TREEBA = .data$tbaac,
      TREECC = ifelse(.data$TPA > 0, pi * (.data$CrWidth / 2)^2 * (.data$TPA / 43560) * 100, NA_real_)
    )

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
        .data$Zone == "WM" & toupper(trimws(as.character(.data$OG_Vegtype))) == "5A" & toupper(trimws(as.character(.data$Domspp))) == "SAF" ~ 70,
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

  if (nrow(r1.tree) > 0) {
    r1.tree.groups <- r1.tree |>
      group_by(.data$CaseID, .data$StandID, .data$Year) |>
      slice(1) |>
      ungroup() |>
      select(-TPAliveOG, -TPAlgold, -tba5)

    r1StandConditionSum <- r1.tree |>
      group_by(.data$CaseID, .data$StandID, .data$Year) |>
      summarise(across(c(TPAliveOG, TPAlgold, tba5), \(x) sum(x, na.rm = TRUE)), .groups = "drop") |>
      left_join(r1.tree.groups, by = c("CaseID", "StandID", "Year"))
  } else {
    r1StandConditionSum <- r1StandConditions |>
      mutate(
        TPAliveOG = NA_real_,
        TPAlgold = NA_real_,
        tba5 = NA_real_,
        Domspp = NA_character_,
        OG_Vegtype = NA_character_,
        minTPAlive = NA_real_,
        minTreeAge = NA_real_,
        minDIAlive = NA_real_,
        minBAgt5ac = NA_real_
      )
  }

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
      OFE = ifelse(!is.na(.data$ForTyp) & .data$ForTyp == 999, 0L, .data$OFE_base)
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
      if (isTRUE(r1OG$ForTyp[i] == 999)) return("Not old growth: Forest Type == 999")
      if (isTRUE(r1OG$OGlarge[i] == 0)) return("Not old growth: TPA Live below Min TPA Meeting Age/DBH")
      if (isTRUE(r1OG$OGlargeold[i] == 0)) return("Not old growth: TPA Meeting Age/DBH below Min TPA Meeting Age/DBH")
      if (isTRUE(r1OG$OGba[i] == 0)) return("Not old growth: Live BA/Acre >= 5\" DBH below Min Live BA/Acre >= 5\" DBH")
      "Not old growth: Is Old Growth? criteria not met"
    }, character(1))
  }

  # Build final output columns/order to match existing R1 OG reporting outputs.
  result <- data.frame(
    `Case Id` = as.character(r1OG$CaseID),
    `Stand Id` = as.character(r1OG$StandID),
    `FVS Cycle Year` = suppressWarnings(as.integer(r1OG$Year)),
    `Inventory Year` = suppressWarnings(as.integer(r1OG$INV_YEAR)),
    `Number of Plots` = suppressWarnings(as.numeric(r1OG$NUM_PLOTS)),
    Region = suppressWarnings(as.integer(r1OG$REGION)),
    State = suppressWarnings(as.integer(r1OG$STATE)),
    Forest = suppressWarnings(as.integer(r1OG$FOREST)),
    District = as.character(r1OG$DISTRICT),
    `OG Zone` = as.character(r1OG$Zone),
    Domspp = as.character(r1OG$Domspp),
    `OG Vegtype` = as.character(r1OG$OG_Vegtype),
    `Forest Type` = suppressWarnings(as.integer(r1OG$ForTyp)),
    `Habitat Type Code` = as.character(r1OG$PV_CODE),
    `PV Ref Code` = as.character(r1OG$PV_REF_CODE),
    `OG Habitat Group` = as.character(r1OG[[habitat_col]]),
    `OG Forest Type Numeric` = round(suppressWarnings(as.numeric(r1OG$OG_Forest_Type_Numeric)), 2),
    `Min TPA Meeting Age/DBH` = round(suppressWarnings(as.numeric(r1OG$minTPAlive)), 2),
    `Min Tree Age` = round(suppressWarnings(as.numeric(r1OG$minTreeAge)), 2),
    `Min Tree DBH` = round(suppressWarnings(as.numeric(r1OG$minDIAlive)), 2),
    `Min Live BA/Acre >= 5" DBH` = round(suppressWarnings(as.numeric(r1OG$minBAgt5ac)), 2),
    `TPA Live` = round(suppressWarnings(as.numeric(r1OG$TPAliveOG)), 2),
    `TPA Meeting Age/DBH` = round(suppressWarnings(as.numeric(r1OG$TPAlgold)), 2),
    `Live BA/Acre >= 5" DBH` = round(suppressWarnings(as.numeric(r1OG$tba5)), 2),
    `OG Large` = suppressWarnings(as.integer(r1OG$OGlarge)),
    `OG Large Old` = suppressWarnings(as.integer(r1OG$OGlargeold)),
    `OG BA` = suppressWarnings(as.integer(r1OG$OGba)),
    `Is Old Growth?` = suppressWarnings(as.integer(r1OG$OFE)),
    Comment = as.character(r1OG$OFE_comment),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  # =============================================================================
  # 5. FINALIZE (COLUMN EXCLUSIONS + FILE OUTPUT)
  # =============================================================================

  if (!is.null(excludeAttributes) && length(excludeAttributes) > 0 && nrow(result) > 0) {
    drop_upper <- unique(toupper(trimws(as.character(excludeAttributes))))
    drop_upper <- drop_upper[nzchar(drop_upper)]
    keep <- !(toupper(names(result)) %in% drop_upper)
    result <- result[, keep, drop = FALSE]
  }

  advance_progress("Assembled final output table")

  if (!is.null(output) && nzchar(output)) {
    out_dir <- dirname(output)
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

    ext <- tolower(tools::file_ext(output))
    if (ext == "csv") {
      utils::write.csv(result, file = output, row.names = FALSE)
    } else if (ext == "xlsx") {
      if (!requireNamespace("writexl", quietly = TRUE)) {
        stop("Package 'writexl' is required to write .xlsx outputs.")
      }
      writexl::write_xlsx(result, path = output)
    } else {
      stop("Unsupported output extension. Use .csv or .xlsx")
    }
  }

  advance_progress("Finished standalone R1_OG run")

  result
}


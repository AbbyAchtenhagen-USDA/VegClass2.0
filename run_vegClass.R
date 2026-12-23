### Use this script to run vegClass without the App ###
### Script will also populate App with all inputs below ###


### Scroll down to USER INPUTS ###

##install vegClass2.0 from github, only needs to be installed once
# install.packages("remotes")
# remotes::install_github("https://github.com/AbbyAchtenhagen-USDA/VegClass2.0")

# library(vegClass2.0)

# Ensure required packages are installed and loaded.
cran_packages <- c("foreach", "doSNOW", "RSQLite", "devtools", "dplyr", "RODBC", "readxl")
missing_packages <- cran_packages[!vapply(
  cran_packages,
  requireNamespace,
  logical(1),
  quietly = TRUE
)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, dependencies = TRUE)
}

invisible(lapply(cran_packages, library, character.only = TRUE))

# if (!requireNamespace("vegClass2.0", quietly = TRUE)) {
#   stop("Package 'vegClass2.0' is not installed. Install it first, then rerun this script.")
# }

# Load local package source for development/testing so recent local edits are used.
local_pkg_path <- normalizePath(".", winslash = "/", mustWork = TRUE)
devtools::load_all(path = local_pkg_path, quiet = TRUE, reset = TRUE)

########----------USER INPUTS------------########

# All file paths must have forward slashes (/)

# Set your input database (.db)
input <- "E:/AbbyA/FVS/VegClass/VegClass/Outputs/FVS_Out_CSE_AGES_INVyearkept.db"

# Set your output directory
output_dir <- "G:/FVS_batch/PostProcessing/Outputs_batch_improved2"

# Set output CSV file name
output_csv_name <- "R1_OG_RANDCREEK_NONPROJECTED_test_age3.csv"

# Set number of cores to do parallel processing on. Currently set up to select half
# of the machines cores but it can be set to any number in the main function.
num_cores<- parallel::detectCores()/2

# Set run title(s) to process. Use c("run1", "run2") for multiple runs.
runTitles <-("KT_NG")

# Set to TRUE to process all runtitles in the input database.
allRuns <- FALSE

# Region selection:
# - Use 1, 2, 3, 8, or "MPSG" for built-in vegClass outputs.
# - Use "R1_OG" to run the standalone Region 1 old-growth classifier.
# - Use "R1_and_R1OG" to run R1_OG first, then append Region 1 outputs.
# - Note that R8 classification was built for a custom project in North Carolina.
# - Use "CUSTOM" or NULL if you only want custom output scripts.
# - Custom output scripts can also be added on top of any built-in region.
region <- "R1_OG"

# Set MPSG cover type algorithm (only used when region = "MPSG") Valid values are for regions 1, 2, and 3.
MPSGcovTyp <- 1

# R1_OG / R1_and_R1OG only: if TRUE, include standard core metrics (CAN_COV,
# BA, TPA, QMD, etc.) in standalone Region 1 old-growth output.
includeR1OGCoreMetrics <- TRUE

# R1_OG / R1_and_R1OG only - Project name
ProjectName <- "Rand Creek"

# R1_OG / R1_and_R1OG only: when FALSE, classifier uses tree attributes from
# each stand's INV_YEAR in the inventory stand table for all stand-years and
# subtracts 1 from each tree age before classification.
# When TRUE, projected stand-year tree attributes are used and regenerated trees
# start at age 5 when first appearing.
use_proj_attributes <- FALSE

# Add optional output groups from the main workflow.
addHSS <- FALSE # Applies to region 2 and MPSG
addCompute <- FALSE
addPotFire <- FALSE
addFuels <- FALSE
addCarbon <- FALSE
addVolume <- FALSE

# Overwrite existing output csv if it already exists.
overwriteOut <- TRUE

# DBH thresholds used when volume outputs are included.
vol1DBH <- 0
vol2DBH <- 4
vol3DBH <- 9

# Required. Set the first cycle year to include in outputs.
startYear <- 2025

# Inventory database and stand table (needed for region 1, R1_OG, or if MPSGcovTyp = 1. Not case sensitive).
InvDB <- "E:/AbbyA/FVS/VegClass/VegClass/Inputs/FVS_CSE_Input_AgesFilled.db"
InvStandTbl <- "FVS_STANDINIT"

# Optional custom attribute order form path (CustomVars_vegClass.xlsx). Keep NULL if not used.
customVars <- NULL

# Optional output attributes to exclude from final CSV (case-insensitive).
# Example: excludeAttributes <- c("QMD_TOP20", "ZDSI", "RSDI")
excludeAttributes <- NULL

# Optional custom output scripts.
# If script is in local R/ folder, provide script name (for example "custom_project_attr.r").
# If script is elsewhere, provide full path (for example "C:/path/to/custom_project_attr.r").
# You can provide one value or multiple values with c(...).
# set to NULL if none used
customOutputScripts <- NULL

# Remove case indices from input DB after processing.
removeCaseIndices <- FALSE

########---------- END USER INPUTS ------------########

# Creating output file name and location. Do not change.
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
output <- file.path(output_dir, output_csv_name)

########---------- RUNNING MAIN FUNCTION ------------########

  main(input = input,
  num_cores = num_cores,
  output = output,
  runTitles = runTitles,
  allRuns = allRuns,
  region = region,
  MPSGcovTyp = MPSGcovTyp,
  addHSS = addHSS,
  addCompute = addCompute,
  addPotFire = addPotFire,
  addFuels = addFuels,
  addCarbon = addCarbon,
  addVolume = addVolume,
  overwriteOut = overwriteOut,
  vol1DBH = vol1DBH,
  vol2DBH = vol2DBH,
  vol3DBH = vol3DBH,
  includeCoreMetrics = includeR1OGCoreMetrics,
  use_proj_attributes = use_proj_attributes,
  ProjectName = ProjectName,
  startYear = startYear,
  InvDB = InvDB,
  InvStandTbl = InvStandTbl,
  customVars = customVars,
  excludeAttributes = excludeAttributes,
  customOutputScripts = customOutputScripts,
  removeCaseIndices = removeCaseIndices)

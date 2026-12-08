# Copyright 2026 Bassett Healthcare Network (NYCAMH/NEC)
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# =============================================================================
# config_template.R
# Site configuration for the HCUP AFF Injury Pipeline.
#
#   >>> SETUP: copy this file to  config.R  and edit the paths in Section 1. <<<
#   config.R is git-ignored, so your local paths never get committed.
#
# This is the ONLY file you normally edit, together with the per-state files
# state_config_SEDD.R / state_config_SID.R. All other scripts read from here.
#
# Pipeline developed by:
#   New York Center for Agricultural Medicine and Health (NYCAMH) /
#   Northeast Center for Occupational Health and Safety (NEC),
#   Bassett Medical Center, Cooperstown, New York. CDC-NIOSH 2U54OH007542.
#   Contact: Laura Jones (laura.jones@bassett.org)
# =============================================================================


# -----------------------------------------------------------------------------
# SECTION 1: Directory paths
# End every path with a forward slash "/". Use forward slashes even on Windows.
#
# NOTE: always run R with the working directory set to the repository root
# (the folder containing this file, R/, and crosswalk/). CODE_DIR and
# LOOKUP_PATH below are given as RELATIVE paths on that assumption, so they
# work unchanged once config.R lives at the repo root. You only have to set
# the data/output paths for your machine.
# -----------------------------------------------------------------------------

# Parent directory holding one sub-folder per state of processed "_cases" files
# (and where Stage 1 writes them). e.g. this folder contains NY/, ME/, MA/, ...
# Per-state data_path values in state_config_*.R are built from this.
HCUP_ROOT      <- "C:/path/to/HCUP/"                 # <-- SET THIS

# --- Stage 1 (building _cases files from raw HCUP) ---------------------------
# Only needed if you are starting from raw HCUP data (the usual public path).
# RAW_DATA_ROOT: parent of the raw HCUP folders, i.e. contains
#   <ST>/<ST>_<STREAM>C_<year>_<TYPE>/<ST>_<STREAM>_<year>_<TYPE>.asc
# LOADPROG_DIR: folder of HCUP SAS load programs (used only as layout specs;
#   HCUP ships these with your data purchase -- the pipeline needs no SAS).
RAW_DATA_ROOT  <- "C:/path/to/HCUP/RAW/"             # <-- SET THIS (or = HCUP_ROOT)
LOADPROG_DIR   <- "C:/path/to/HCUP/LoadPrograms/"    # <-- SET THIS

# Output directory for analytic CSVs (and tables, if you run reporting/).
# Created automatically if it does not exist.
OUTPUT_DIR     <- "C:/path/to/HCUP/Results/"         # <-- SET THIS
Output_path    <- OUTPUT_DIR                          # alias (backward compat)

# The R/ folder of this repository (where LoadMe.R, FlagMe.R, etc. live).
# Relative to the repo root -- leave as is if you run R from the repo root.
CODE_DIR       <- "R/"

# The crosswalk/ folder of this repository (the two OIICS CSVs ship with it).
# Relative to the repo root -- leave as is if you run R from the repo root.
LOOKUP_PATH    <- "crosswalk/"

# Crosswalk CSV files (derived from LOOKUP_PATH -- normally no need to change).
SINGLE_XWALK   <- paste0(LOOKUP_PATH, "SingleICD10-OIICS3-2022-update.csv")
MULTIPLE_XWALK <- paste0(LOOKUP_PATH, "MultipleICD10-OIICS3-2022-update.csv")

# Optional: HCUP cost-to-charge-ratio (CCR) files. Not used by the base
# pipeline (the state SEDD/SID files lack the NEDS hospital id needed to join),
# so leave NULL unless you have added a CCR step.
CCR_PATH       <- NULL


# -----------------------------------------------------------------------------
# SECTION 2: Analysis years  (edit to match what you have)
# -----------------------------------------------------------------------------
YEARS          <- 2018:2022

# -----------------------------------------------------------------------------
# SECTION 3: Inflation reference year (charges are adjusted to this year's $)
# -----------------------------------------------------------------------------
REFERENCE_YEAR <- 2022

# -----------------------------------------------------------------------------
# SECTION 4: Case-determination variable
# The crosswalk attaches a `casedetermine` column (Class "1:" = confirmed,
# "2:" = suspected). Leave as is unless you supply your own determination
# variable; set NULL to disable determination flags.
# -----------------------------------------------------------------------------
PI_CODING_VAR  <- "casedetermine"

# -----------------------------------------------------------------------------
# SECTION 5: States to process (each needs an entry in the state_config_*.R)
# -----------------------------------------------------------------------------
STATES_TO_PROCESS <- c("NY", "ME", "MA", "VT", "NJ", "MD", "DE", "WV", "RI")

# -----------------------------------------------------------------------------
# SECTION 6: Options
# -----------------------------------------------------------------------------
RUN_COST_MODEL <- TRUE     # internal log-linear charge model (needs charge data)
EXPORT_CSV     <- TRUE     # write per-state + combined analytic CSVs
EXPORT_VARS    <- "curated" # "all" (~800 cols), "curated" (~120), or a vector

# Summary-table generation lives in reporting/ (run separately, not part of the
# core pipeline). These apply only if you run the reporting scripts.
EXPORT_TABLES       <- FALSE
TABLES_TO_EXPORT    <- c("determination", "identification", "demographics")
SHOW_TABLE_CAPTIONS <- TRUE

# -----------------------------------------------------------------------------
# SECTION 7: Required packages
# -----------------------------------------------------------------------------
required_packages <- c(
  "data.table", "dplyr", "tidyr", "readr", "stringr", "haven",
  "icdpicr2",                         # ISS from ICD-10-CM
  "officer", "flextable", "forcats", "scales"   # reporting only
)
missing_packages <- required_packages[
  !sapply(required_packages, requireNamespace, quietly = TRUE)]
if (length(missing_packages)) {
  message("Missing packages: ", paste(missing_packages, collapse = ", "),
          "\nInstall with: install.packages(c(\"",
          paste(missing_packages, collapse = "\", \""), "\"))")
} else message("All required packages are installed.")

# -----------------------------------------------------------------------------
# SECTION 8: Validation (runs on source())
# -----------------------------------------------------------------------------
.chk <- list(HCUP_ROOT = HCUP_ROOT, RAW_DATA_ROOT = RAW_DATA_ROOT,
             LOADPROG_DIR = LOADPROG_DIR, CODE_DIR = CODE_DIR,
             LOOKUP_PATH = LOOKUP_PATH)
for (nm in names(.chk)) {
  p <- .chk[[nm]]
  if (!is.null(p) && !dir.exists(p))
    warning(nm, " does not exist: ", p, "\n  Edit config.R.")
}
if (!dir.exists(Output_path)) {
  dir.create(Output_path, recursive = TRUE, showWarnings = FALSE)
  message("Created output directory: ", Output_path)
}
for (x in c(SINGLE_XWALK, MULTIPLE_XWALK))
  if (!file.exists(x)) warning("Crosswalk CSV not found: ", x)

message("config loaded. States: ", paste(STATES_TO_PROCESS, collapse = ", "),
        " | Years: ", paste(range(YEARS), collapse = "-"))

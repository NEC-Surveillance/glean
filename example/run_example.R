#!/usr/bin/env Rscript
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
# example/run_example.R
# End-to-end DEMO of the AFF pipeline on SYNTHETIC data (no restricted files).
#
# It reproduces the real public workflow in miniature:
#   Stage 1  : raw CORE .asc  --(OIICS crosswalk)-->  _cases file   (build_aff_files)
#   Load     : read the _cases file back                           (load_all_years)
#   Classify : crosswalk determination + sector + injury variables (FlagMe)
#
# Run from anywhere:
#   Rscript example/run_example.R
#
# It needs only: data.table, dplyr, tidyr, readr, stringr, haven
# (the cost/ISS steps, which need icdpicr2, are not exercised here).
#
# Exits non-zero if any check fails, so it doubles as a smoke test.
# =============================================================================

suppressWarnings(suppressMessages({
  ok <- all(vapply(c("data.table","dplyr","tidyr","readr","stringr","haven"),
                   requireNamespace, logical(1), quietly = TRUE))
}))
if (!ok) stop("Install: data.table, dplyr, tidyr, readr, stringr, haven")

# --- Locate the repository root from this script's own path ------------------
.args    <- commandArgs(trailingOnly = FALSE)
.file    <- sub("^--file=", "", .args[grep("^--file=", .args)])
.here    <- if (length(.file)) dirname(normalizePath(.file)) else getwd()
REPO_ROOT <- normalizePath(file.path(.here, ".."))
CODE_DIR  <- file.path(REPO_ROOT, "R")
XWALK_DIR <- file.path(REPO_ROOT, "crosswalk")

cat("Repository root : ", REPO_ROOT, "\n")

# --- Source the Stage-1 chain (the same files run_stage1.R sources) ----------
source(file.path(CODE_DIR, "load_hcup_ascii.R"))
source(file.path(CODE_DIR, "stage1_apply_crosswalk.R"))
source(file.path(CODE_DIR, "LoadMe.R"))
source(file.path(CODE_DIR, "FlagMe.R"))
source(file.path(CODE_DIR, "load_raw.R"))
source(file.path(CODE_DIR, "build_aff_files.R"))
source(file.path(.here,    "make_example_data.R"))

suppressPackageStartupMessages({ library(dplyr) })

# --- Scratch directories (all under the session temp dir) --------------------
.tmp        <- file.path(tempdir(), "aff_example")
raw_root    <- file.path(.tmp, "raw")
loadprog    <- file.path(.tmp, "loadprograms")
data_path   <- file.path(.tmp, "data", "EX")
unlink(.tmp, recursive = TRUE)
dir.create(data_path, recursive = TRUE, showWarnings = FALSE)

YEAR <- 2021

# --- 1) Generate synthetic raw HCUP-style data -------------------------------
cat("\n==== (1) Generate synthetic raw CORE ====\n")
gen <- generate_example_raw(raw_root, loadprog, state = "EX",
                            stream = "SEDD", year = YEAR)

# --- Build the raw cfg (what config.R + state_config would supply) -----------
cfg <- list(
  RAW_DATA_ROOT  = raw_root,
  LOADPROG_DIR   = loadprog,
  SINGLE_XWALK   = file.path(XWALK_DIR, "SingleICD10-OIICS3-2022-update.csv"),
  MULTIPLE_XWALK = file.path(XWALK_DIR, "MultipleICD10-OIICS3-2022-update.csv"),
  years          = YEAR,
  age_var        = "AGE",
  age_type       = "continuous",
  file_prefix    = "ex_sedd",
  data_path      = data_path
)

# --- 2) Stage 1: raw -> _cases file (applies the crosswalk) ------------------
cat("\n==== (2) Stage 1: build _cases file from raw ====\n")
build_aff_files("EX", "SEDD", cfg, out_dir = data_path,
                format = "rds", file_prefix = "ex_sedd")

# --- 3) Load the _cases file back (the run_SEDD entry point) -----------------
cat("\n==== (3) Load _cases file ====\n")
dat <- load_all_years(data_path, years = YEAR, file_prefix = "ex_sedd",
                      age_var = "AGE", age_type = "continuous")

# --- 4) Classify: determination + sector + injury variables ------------------
cat("\n==== (4) Classify (FlagMe) ====\n")
flagged <- dat %>%
  flag_target_sectors() %>%
  add_encounter_type() %>%
  add_injury_classifications()

summarise_flags(flagged, state = "EX")

# =============================================================================
# Checks  (the synthetic file has 15 records: 9 AFF, 6 non-AFF)
# =============================================================================
cat("==== CHECKS ====\n")
fail <- character(0)
chk  <- function(cond, msg) {
  cat(if (isTRUE(cond)) "  [PASS] " else "  [FAIL] ", msg, "\n", sep = "")
  if (!isTRUE(cond)) fail[[length(fail) + 1L]] <<- msg
}

aff_keys <- grep("^EX0+[1-9]$", flagged$KEY)   # records 1-9 are the AFF ones
chk(nrow(flagged) == 9,
    paste0("Stage-1 crosswalk kept 9 AFF records, dropped 6 non-AFF (got ",
           nrow(flagged), ")"))
chk(all(as.integer(sub("^EX0+", "", flagged$KEY)) <= 9),
    "no non-AFF record (KEY > 9) survived the crosswalk filter")
chk(sum(flagged$xwalk_confirmed, na.rm = TRUE) >= 1,
    "at least one confirmed case (casedetermine '1: true case')")
chk(sum(flagged$xwalk_suspected, na.rm = TRUE) >= 1,
    "at least one suspected case (casedetermine '2: ... suspected')")
chk(any(flagged$sector_label == "Agriculture"), "Agriculture sector present")
chk(any(flagged$sector_label == "Fishing"),     "Fishing sector present")
chk(any(flagged$sector_label == "Forestry"),    "Forestry sector present")
chk(sum(flagged$flag_pediatric, na.rm = TRUE) >= 1,
    "pediatric flag set on the under-18 record")
chk(all(flagged$flag_target == 1),
    "every retained record carries a usable determination (flag_target == 1)")

cat("\n")
if (length(fail)) {
  cat("EXAMPLE FAILED (", length(fail), " check(s)):\n", sep = "")
  for (m in fail) cat("  - ", m, "\n", sep = "")
  quit(status = 1L)
} else {
  cat("EXAMPLE OK -- all checks passed. The crosswalk-first pipeline runs ",
      "end to end on synthetic data.\n", sep = "")
  quit(status = 0L)
}

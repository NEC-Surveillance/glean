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

# Make_ISS.R
# 28 May 2026 

# =============================================================================
#
# Injury Severity Score Computation via icdpicr2
# NB: icdpicr2 is October 2025 release.
#
# Functions:
#   prepare_dx_wide()     -- reshape I10_DX columns to icdpicr2 input format
#   compute_iss()         -- run cat_trauma2() on prepared data
#   merge_iss()           -- join ISS results back to analytic dataset
#   summarise_iss()       -- diagnostic summary of ISS distribution
#
# Dependencies: dplyr, icdpicr2
#
# Notes:
#   - Run on target cases only (flag_target == 1) for efficiency
#   - Uses roc_max_NIS method -- appropriate for HCUP ED data
#   - I10_DX columns renamed to dx1..dxN prefix for icdpicr2 compatibility
#   - Results merged back to full dataset on KEY
# =============================================================================

library(dplyr)
library(icdpicr2)


# -----------------------------------------------------------------------------
# prepare_dx_wide()
#
# Selects and renames ICD-10-CM diagnosis cols from analytic dataset
# into format expected by cat_trauma2():
#   KEY, dx1, dx2, ..., dxN
#
# Uses I10_DX1 through I10_DX34 as input.
# Visit reason cols (I10_DX_Visit_Reason1-3) included as 
# may contain injury codes relevant to ISS.
#
# Args:
#   df : analytic tibble containing KEY and I10_DX* cols
#
# Returns:
#   tibble with KEY and dx1, ..., dx37 cols (34 DX + 3 visit reason cols)
# -----------------------------------------------------------------------------

prepare_dx_wide <- function(df) {
  
  # Select visit reason cols + main DX cols
  visit_reason_cols <- paste0("I10_DX_Visit_Reason", 1:3)
  dx_cols           <- paste0("I10_DX", 1:34)
  
  # Check which cols actually exist
  visit_reason_cols <- intersect(visit_reason_cols, names(df))
  dx_cols           <- intersect(dx_cols,           names(df))
  
  all_dx_cols <- c(visit_reason_cols, dx_cols)
  
  message("  Using ", length(all_dx_cols), " diagnosis columns for ISS")
  
  df_wide <- df %>%
    select(KEY, all_of(all_dx_cols))
  
  # Rename to dx1..dxN prefix for icdpicr2
  n_dx <- length(all_dx_cols)
  new_names <- paste0( "dx",  seq_len(n_dx) )
  names(df_wide)[ names(df_wide) %in% all_dx_cols ] <- new_names
  
  return(df_wide)
}


# -----------------------------------------------------------------------------
# compute_iss()
#
# Runs cat_trauma2() on prepared wide diagnosis data.
# Returns original data with ISS and related fields appended.
#
# Args:
#   df_wide   : output of prepare_dx_wide()
#   iss_method: ISS mapping method (default "roc_max_NIS" for HCUP data)
#               alternatives: "roc_max_TQIP", "gem_max", "gem_min"
#   verbose   : print icdpicr2 progress messages (default FALSE)
#
# Returns:
#   tibble with KEY plus all icdpicr2 output cols:
#     riss       : Injury Severity Score
#     niss       : New Injury Severity Score  
#     maxais     : Maximum AIS across all body regions
#     mxaisbr1-6 : Maximum AIS per body region
#     Pmort      : Predicted probability of mortality
#     ecode_1-4  : Extracted mechanism/E-codes
#     mechmaj1-4 : CDC major mechanism categories
# -----------------------------------------------------------------------------

compute_iss <- function(df_wide, 
                        messages = FALSE) {
  
  message("Running cat_trauma2() on ", nrow(df_wide), " records...")
  
  result <- cat_trauma2(
    df      = df_wide,
    dx_pre  = "dx",
    messages = messages
  )
  
  message("  Complete. Output columns: ", ncol(result))
  
  # Report how many records received a valid ISS
  if ("riss" %in% names(result)) {
    n_valid <- sum(!is.na(result$riss) & result$riss > 0)
    message("  Records with valid ISS > 0: ", n_valid, 
            " (", round(n_valid / nrow(result) * 100, 1), "%)")
  }
  
  return(result)
}


# -----------------------------------------------------------------------------
# merge_iss()
#
# Joins ISS results back to the full analytic dataset on KEY.
# Retains only ISS summary columns (not per-diagnosis sev/issbr
# columns -> numerous and not needed for analysis).
#
# Args:
#   df_analytic : full analytic dataset (output of flag_target_sectors)
#   df_iss      : output of compute_iss()
#
# Returns:
#   tibble: df_analytic with ISS columns added
# -----------------------------------------------------------------------------

merge_iss <- function(df_analytic, df_iss) {
  
  # Summary columns to keep from ISS output
  iss_keep <- c(
    "KEY",
    "riss",          # Injury Severity Score
    "niss",          # New Injury Severity Score
    "maxais",        # Maximum AIS across all body regions
    "mxaisbr_H",     # Head/neck max AIS
    "mxaisbr_F",     # Face max AIS
    "mxaisbr_C",     # Chest max AIS
    "mxaisbr_A",     # Abdomen max AIS
    "mxaisbr_E",     # Extremities max AIS
    "mxaisbr_G",     # General max AIS
    "PmortTQP",      # Predicted mortality -- TQP model
    "PmortNIS",      # Predicted mortality -- NIS model
    "mechcode_1",    # Primary mechanism code
    "mech_1",        # Primary CDC mechanism category
    "intent_1"       # Primary intent category
  )
  
  iss_keep  <- intersect(iss_keep, names(df_iss))
  
  df_iss_slim <- df_iss %>%
    select(all_of(iss_keep))
  
  df_out <- df_analytic %>%
    left_join(df_iss_slim, by = "KEY")
  
  message("ISS merge complete: ", ncol(df_out), " columns in analytic dataset")
  
  return(df_out)
}



# -----------------------------------------------------------------------------
# summarise_iss()
#
# Prints diagnostic summary of ISS distribution by sector.
# Use after merge_iss() to verify ISS computation is sensible.
#
# Args:
#   df : analytic dataset after merge_iss()
#
# Returns:
#   invisibly returns the summary tibble
# -----------------------------------------------------------------------------


summarise_iss <- function(df) {
  
  cat("=== ISS SUMMARY ===\n\n")
  
  cat("Overall ISS distribution (target cases):\n")
  overall <- df %>%
    filter(flag_target == 1, !is.na(riss)) %>%
    summarise(
      n            = n(),
      n_valid_iss  = sum(riss > 0),
      mean_iss     = round(mean(riss,    na.rm = TRUE), 1),
      median_iss   = median(riss,        na.rm = TRUE),
      mean_niss    = round(mean(niss,    na.rm = TRUE), 1),
      mean_maxais  = round(mean(maxais,  na.rm = TRUE), 2),
      mean_pmortTQP = round(mean(PmortTQP, na.rm = TRUE), 4),
      mean_pmortNIS = round(mean(PmortNIS, na.rm = TRUE), 4),
      pct_minor    = round(mean(riss <= 8)  * 100, 1),
      pct_moderate = round(mean(riss > 8  & riss <= 15) * 100, 1),
      pct_serious  = round(mean(riss > 15 & riss <= 24) * 100, 1),
      pct_severe   = round(mean(riss > 24 & riss <= 40) * 100, 1),
      pct_critical = round(mean(riss > 40) * 100, 1)
    )
  print(overall)
  
  cat("\nISS by sector:\n")
  by_sector <- df %>%
    filter(flag_target == 1, !is.na(riss)) %>%
    group_by(sector_label) %>%
    summarise(
      n             = n(),
      mean_iss      = round(mean(riss,    na.rm = TRUE), 1),
      median_iss    = median(riss,        na.rm = TRUE),
      mean_maxais   = round(mean(maxais,  na.rm = TRUE), 2),
      mean_pmortTQP = round(mean(PmortTQP, na.rm = TRUE), 4),
      pct_severe    = round(mean(riss > 15, na.rm = TRUE) * 100, 1),
      .groups = "drop"
    )
  print(by_sector)
  
  cat("\nMean ISS by year:\n")
  by_year <- df %>%
    filter(flag_target == 1, !is.na(riss)) %>%
    group_by(AYEAR) %>%
    summarise(
      n          = n(),
      mean_iss   = round(mean(riss, na.rm = TRUE), 1),
      median_iss = median(riss,     na.rm = TRUE),
      .groups    = "drop"
    )
  print(by_year)
  
  cat("\nPrimary injury mechanism (target cases, top 10):\n")
  mech_dist <- df %>%
    filter(flag_target == 1, !is.na(mech_1)) %>%
    count(mech_1, sort = TRUE) %>%
    mutate(pct = round(n / sum(n) * 100, 1)) %>%
    head(10)
  print(mech_dist)
  
  invisible(by_sector)
}



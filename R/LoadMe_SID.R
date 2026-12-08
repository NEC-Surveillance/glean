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
# LoadMe_SID.R
# Load, clean, and harmonize HCUP SID (State Inpatient Data) files
#
# Parallel to LoadMe.R (SEDD pipeline). Key differences:
#   - TOTCHG is in the cases file directly (no revenue code aggregation needed
#     for charges, except ME which has revenue codes only)
#   - Age variable is continuous AGE for all states except ME (AGEGROUP)
#   - New SID-specific variables: LOS, DIED, ATYPE, HCUP_ED, TRAN_IN, TRAN_OUT
#   - DRG and procedure codes (I10_PR1-I10_PR25) available
#   - dx_pr file has pre-computed HCUP injury mechanism flags
#   - No dx_pr file for 2018 (any state) -- returns NULL
#   - encounter_class variable derived: "ED_admitted" vs "Direct_admission"
#
# Functions:
#   load_sid_cases()     -- load and clean core cases file
#   load_sid_chgs()      -- load charge line items
#   load_sid_dx_pr()     -- load HCUP injury flags
#   harmonize_sid_age()  -- age harmonization
#   join_sid_files()     -- join cases + dx_pr into analytic dataset
#   load_all_sid_years() -- wrapper: load and combine all years for one state
#
# Pipeline developed by:
#   New York Center for Agricultural Medicine and Health (NYCAMH)
#   Northeast Center for Occupational Health and Safety (NEC)
#   Bassett Medical Center, Cooperstown, New York
#   CDC-NIOSH Grant No. 2U54OH007542
# =============================================================================

library(haven)
library(dplyr)
library(tidyr)


# -----------------------------------------------------------------------------
# load_sid_cases()
#
# Loads the SID core cases file for one state and year.
# Cleans KEY to character, derives encounter_class from HCUP_ED.
#
# Args:
#   data_path   : state data directory
#   year        : calendar year (integer)
#   file_prefix : e.g. "ny_sid", "me_sid"
#
# Returns:
#   data frame or NULL if file not found
# -----------------------------------------------------------------------------
load_sid_cases <- function(data_path, year, file_prefix) {
  
  infile <- file.path(data_path,
                      paste0(file_prefix, "_", year,
                             "_cases.sas7bdat"))
  
  if (!file.exists(infile)) {
    warning("SID cases file not found for year ", year,
            " -- returning NULL")
    return(NULL)
  }
  
  message("  Loading SID cases: ", basename(infile))
  
  df <- read_sas(infile) %>%
    mutate(
      # KEY to character -- avoid floating point precision loss
      KEY = as.character(KEY),
      
      # Encounter class -- key analytic distinction for SID
      # HCUP_ED == 1: admitted through ED (overlaps with SEDD population)
      # HCUP_ED == 0: direct admission (unique to SID, not in SEDD)
      encounter_class = case_when(
        is.na(HCUP_ED)   ~ "Unknown",
        HCUP_ED == 0     ~ "Direct_admission",
        HCUP_ED %in% 1:4 ~ "ED_admitted",   # HCUP_ED 1-4 all indicate ED services (AHRQ)
        TRUE             ~ "Unknown"
      ),
      
      # Clean DIED -- recode sentinel values
      DIED = if_else(DIED %in% c(-99, -88, -66), NA_real_, DIED),
      
      # Clean LOS -- recode sentinel values and implausible values
      LOS  = if_else(LOS < 0 | LOS > 365, NA_real_, as.numeric(LOS)),
      
      # Clean TOTCHG if present
      TOTCHG = if ("TOTCHG" %in% names(.)) {
        if_else(TOTCHG <= 0, NA_real_, as.numeric(TOTCHG))
      } else {
        NA_real_
      },
      
      # ATYPE human-readable label
      ATYPE_label = case_when(
        ATYPE == 1 ~ "Emergency",
        ATYPE == 2 ~ "Urgent",
        ATYPE == 3 ~ "Elective",
        ATYPE == 4 ~ "Newborn",
        ATYPE == 5 ~ "Trauma_center",
        ATYPE == 6 ~ "Other",
        TRUE       ~ NA_character_
      ),
      
      # Transfer in status
      transfer_in = case_when(
        TRAN_IN == 0 ~ "Not_transfer",
        TRAN_IN == 1 ~ "Transfer_from_hospital",
        TRAN_IN == 2 ~ "Transfer_from_other",
        TRUE         ~ NA_character_
      )
    )
  
  message("    n = ", nrow(df),
          "  ED-admitted = ", sum(df$HCUP_ED == 1, na.rm = TRUE),
          "  Direct = ",      sum(df$HCUP_ED == 0, na.rm = TRUE),
          "  Died = ",        sum(df$DIED == 1,    na.rm = TRUE))
  
  return(df)
}


# -----------------------------------------------------------------------------
# load_sid_chgs()
#
# Loads the SID charge file for one state and year.
# For most states TOTCHG is already in the cases file so this function
# is used only when component charges are needed.
# Returns NULL for ME (revenue codes only, no dollar amounts).
#
# Args:
#   data_path    : state data directory
#   year         : calendar year
#   file_prefix  : e.g. "ny_sid"
#   charge_source: from state config ("totchg" or "none")
#
# Returns:
#   data frame or NULL
#
# NOTE: not called by the current SID pipeline -- SID TOTCHG comes from the
# cases file. Retained in case SID component charges are needed in future.
# -----------------------------------------------------------------------------

load_sid_chgs <- function(data_path, year, file_prefix,
                          charge_source = "totchg") {
  
  if (charge_source == "none") {
    message("  SID charges: none available for this state -- skipping")
    return(NULL)
  }
  
  infile <- file.path(data_path,
                      paste0(file_prefix, "_", year,
                             "_chgs_cases.sas7bdat"))
  
  if (!file.exists(infile)) {
    message("  SID charge file not found for year ", year,
            " -- returning NULL")
    return(NULL)
  }
  
  message("  Loading SID charges: ", basename(infile))
  
  raw <- read_sas(infile) %>%
    mutate(KEY = as.character(KEY))
  
  # Detect format: long (CHARGE column) vs wide (REVCD columns)
  if ("CHARGE" %in% names(raw)) {
    message("    Long format: ", nrow(raw), " charge lines")
    return(raw)
  } else if (any(grepl("^REVCD\\d+$", names(raw)))) {
    message("    Wide format (revenue codes only, no dollars) -- ",
            "returning NULL")
    return(NULL)
  } else {
    message("    Unrecognized charge file format -- returning NULL")
    return(NULL)
  }
}


# -----------------------------------------------------------------------------
# load_sid_dx_pr()
#
# Loads the SID dx_pr file containing HCUP pre-computed injury flags.
# Not available for 2018 (any state) -- returns NULL, handled in join.
#
# All 17 flag variables are binary 0/1:
#   I10_INJURY, I10_INJURY_CUT, I10_INJURY_DROWN, I10_INJURY_FALL,
#   I10_INJURY_FIRE, I10_INJURY_FIREARM, I10_INJURY_MACHINERY,
#   I10_INJURY_MVT, I10_INJURY_NATURE, I10_INJURY_OVEREXERTION,
#   I10_INJURY_POISON, I10_INJURY_STRUCK, I10_INJURY_SUFFOCATION,
#   I10_INTENT_ASSAULT, I10_INTENT_SELF_HARM,
#   I10_INTENT_UNINTENTIONAL, I10_MULTINJURY
#
# These complement icdpicr2-derived mech_1 with HCUP's own classifications.
#
# Args:
#   data_path   : state data directory
#   year        : calendar year
#   file_prefix : e.g. "ny_sid"
#
# Returns:
#   data frame or NULL
# -----------------------------------------------------------------------------

load_sid_dx_pr <- function(data_path, year, file_prefix) {
  
  infile <- file.path(data_path,
                      paste0(file_prefix, "_", year,
                             "_dx_pr_cases.sas7bdat"))
  
  if (!file.exists(infile)) {
    message("  SID dx_pr not found for year ", year,
            " -- returning NULL (expected for 2018)")
    return(NULL)
  }
  
  message("  Loading SID dx_pr: ", basename(infile))
  
  df <- read_sas(infile) %>%
    mutate(KEY = as.character(KEY))
  
  message("    n = ", nrow(df),
          "  injury flags: ", ncol(df) - 1, " variables")
  
  return(df)
}


# -----------------------------------------------------------------------------
# harmonize_sid_age()
#
# Harmonizes age variable across SID states.
# ME uses AGEGROUP (19 grouped categories).
# All other states use continuous AGE.
# Adds AGE_HARMONIZED and sector-specific age group variables.
# Identical grouping thresholds to harmonize_age() in LoadMe.R.
#
# Args:
#   df       : cases data frame
#   age_var  : "AGE" or "AGEGROUP" from state config
#   age_type : "continuous" or "grouped"
#
# Returns:
#   df with AGE_HARMONIZED, age_group, age_group_ag,
#          age_group_fishing, age_group_forestry added
# -----------------------------------------------------------------------------

harmonize_sid_age <- function(df, age_var = "AGE",
                              age_type = "continuous") {
  
  if (age_type == "continuous") {
    
    df <- df %>%
      mutate(
        AGE_HARMONIZED = if_else(
          .data[[age_var]] > 100 | .data[[age_var]] < 0,
          NA_real_,
          as.numeric(.data[[age_var]])
        )
      )
    
  } else if (age_type == "grouped") {
    
    # HCUP AGEGROUP midpoints -- same as LoadMe.R
    age_midpoints <- c(
      "1"  = 0.5,  "2"  = 2.0,  "3"  = 7.0,  "4"  = 12.5,
      "5"  = 17.0, "6"  = 19.5, "7"  = 22.5, "8"  = 27.5,
      "9"  = 32.5, "10" = 37.5, "11" = 42.5, "12" = 47.5,
      "13" = 52.5, "14" = 57.5, "15" = 62.5, "16" = 67.5,
      "17" = 72.5, "18" = 77.5, "19" = 90.0
    )
    
    df <- df %>%
      mutate(
        AGE_HARMONIZED = age_midpoints[
          as.character(.data[[age_var]])
        ]
      )
  }
  
  # Sector-specific age groupings -- identical to SEDD pipeline
  df <- df %>%
    mutate(
      age_group = cut(
        AGE_HARMONIZED,
        breaks    = c(-Inf, 20, 40, 60, 80, Inf),
        labels    = c("20 or less", "21-40", "41-60", "61-80", "81+"),
        right     = TRUE, include.lowest = TRUE
      ),
      age_group_ag = age_group,
      
      age_group_fishing = cut(
        AGE_HARMONIZED,
        breaks = c(-Inf, 30, 60, Inf),
        labels = c("30 or less", "31-60", "61+"),
        right  = TRUE, include.lowest = TRUE
      ),
      
      age_group_forestry = cut(
        AGE_HARMONIZED,
        breaks = c(-Inf, 30, 60, Inf),
        labels = c("30 or less", "31-60", "61+"),
        right  = TRUE, include.lowest = TRUE
      )
    )
  
  return(df)
}


# -----------------------------------------------------------------------------
# join_sid_files()
#
# Joins cases + dx_pr into a single analytic record per patient.
# TOTCHG is already in the cases file so no charge aggregation needed.
# Adds NA columns for dx_pr variables when dx_pr is NULL (2018).
#
# Args:
#   cases  : output of load_sid_cases()
#   dx_pr  : output of load_sid_dx_pr() -- NULL for 2018
#
# Returns:
#   joined data frame
# -----------------------------------------------------------------------------


join_sid_files <- function(cases, dx_pr = NULL) {
  
  if (is.null(cases)) return(NULL)
  
  df <- cases
  
  dx_pr_vars <- c(
    "I10_INJURY", "I10_INJURY_CUT", "I10_INJURY_DROWN",
    "I10_INJURY_FALL", "I10_INJURY_FIRE", "I10_INJURY_FIREARM",
    "I10_INJURY_MACHINERY", "I10_INJURY_MVT", "I10_INJURY_NATURE",
    "I10_INJURY_OVEREXERTION", "I10_INJURY_POISON",
    "I10_INJURY_STRUCK", "I10_INJURY_SUFFOCATION",
    "I10_INTENT_ASSAULT", "I10_INTENT_SELF_HARM",
    "I10_INTENT_UNINTENTIONAL", "I10_MULTINJURY"
  )
  
  cmr_vars <- c(
    "CMR_AIDS", "CMR_ALCOHOL", "CMR_ANEMDEF", "CMR_ARTH",
    "CMR_BLDLOSS", "CMR_CANCER_LEUK", "CMR_CANCER_LYMPH",
    "CMR_CANCER_METS", "CMR_CANCER_NSITU", "CMR_CANCER_SOLID",
    "CMR_CBVD", "CMR_CHF", "CMR_COAG", "CMR_DEMENTIA",
    "CMR_DEPRESS", "CMR_DIAB_CX", "CMR_DIAB_UNCX",
    "CMR_DRUG_ABUSE", "CMR_HTN_CX", "CMR_HTN_UNCX",
    "CMR_LIVER_MLD", "CMR_LIVER_SEV", "CMR_LUNG_CHRONIC",
    "CMR_NEURO_MOVT", "CMR_NEURO_OTH", "CMR_NEURO_SEIZ",
    "CMR_OBESE", "CMR_PARALYSIS", "CMR_PERIVASC",
    "CMR_PSYCHOSES", "CMR_PULMCIRC", "CMR_RENLFL_MOD",
    "CMR_RENLFL_SEV", "CMR_THYROID_HYPO", "CMR_THYROID_OTH",
    "CMR_ULCER_PEPTIC", "CMR_VALVE", "CMR_WGHTLOSS"
  )
  
  all_flag_vars <- c(dx_pr_vars, cmr_vars)
  
  if (!is.null(dx_pr)) {
    # Select only the variables we need -- drop DXCCSR/PRCCSR
    dx_pr_slim <- dx_pr %>%
      select(any_of(c("KEY", all_flag_vars)))
    df <- df %>% left_join(dx_pr_slim, by = "KEY")
    message("  dx_pr joined: ",
            sum(all_flag_vars %in% names(dx_pr_slim)),
            " flag variables added (injury + comorbidity)")
  } else {
    # Set all flag variables to NA for 2018
    for (v in all_flag_vars) df[[v]] <- NA_real_
    message("  dx_pr not available -- ",
            length(all_flag_vars),
            " flag variables set to NA")
  }
  
  return(df)
}


# -----------------------------------------------------------------------------
# load_all_sid_years()
#
# Wrapper: loads and combines all years of SID data for one state.
# Parallel to load_all_years() in LoadMe.R.
#
# Args:
#   data_path    : state data directory
#   years        : integer vector
#   file_prefix  : e.g. "ny_sid"
#   age_var      : from state config
#   age_type     : from state config
#   charge_source: from state config
#
# Returns:
#   combined data frame for all years, or NULL if no data loaded
# -----------------------------------------------------------------------------

load_all_sid_years <- function(data_path,
                               years,
                               file_prefix,
                               age_var       = "AGE",
                               age_type      = "continuous",
                               charge_source = "totchg") {
  
  message("\nLoading SID data: ", file_prefix,
          " years ", min(years), "-", max(years))
  
  year_dfs <- list()
  
  for (yr in years) {
    
    message("\nYear ", yr, ":")
    
    cases <- load_sid_cases(data_path, yr, file_prefix)
    dx_pr <- load_sid_dx_pr(data_path, yr, file_prefix)
    
    if (is.null(cases)) {
      message("  No cases file for ", yr, " -- skipping")
      next
    }
    
    cases   <- harmonize_sid_age(cases, age_var, age_type)
    combined <- join_sid_files(cases, dx_pr)
    combined <- combined %>% mutate(AYEAR = as.integer(yr))
    
    year_dfs[[as.character(yr)]] <- combined
    message("  Year ", yr, " complete: n = ", nrow(combined))
  }
  
  if (length(year_dfs) == 0) {
    warning("No SID data loaded for ", file_prefix)
    return(NULL)
  }
  
  all_years <- bind_rows(year_dfs)
  message("\nSID load complete: ", file_prefix,
          "  n = ",     nrow(all_years),
          "  years = ", min(all_years$AYEAR),
          "-",          max(all_years$AYEAR))
  
  return(all_years)
}
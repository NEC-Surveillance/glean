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

# LoadMe.R
# Utility/subroutines file to load HCUP data
# 25 May 2026 initial
# 29 May 2026
# 11 November 2026

# =============================================================================
# 
# HCUP SEDD NY Data Loading Functions
# 
# Functions:
#   get_keep_vars()     -- identify columns to retain (drop CPT blocks)
#   clean_missing()     -- convert empty spaces from SAS format to NA
#   harmonize_age()     -- harmonize age to 18-level HCUP age structure
#   load_cases()        -- load and trim cases file for a given year
#   load_chgs()         -- load charges file for a given year
#   load_dx_pr()        -- load diagnosis/procedure file for a given year
#   deduplicate_cases() -- omit dupes
#   load_year()         -- wrapper: load and join all three files for a year
#   load_all_years()    -- loop over all available years, return combined data
#
# Dependencies: haven, dplyr
# =============================================================================


library(haven)
library(dplyr)
library(tidyr)
library(stringr)
library(readr)


# -----------------------------------------------------------------------------
# get_keep_vars()
#
# Reads column names from the cases file without loading data, returns
# the subset of columns to retain (drops all CPT* blocks).
#
# Args:
#   filepath : full path to the cases .sas7bdat file
#
# Returns:
#   character vector of column names to keep
# -----------------------------------------------------------------------------


get_keep_vars <- function(filepath) {
  cols <- names(read_sas(filepath, n_max = 0))
  keep <- cols[!grepl("^CPT", cols)]
  message("  Retaining ", length(keep), " of ", length(cols), 
          " columns (dropped ", length(cols) - length(keep), " CPT columns)")
  return(keep)
}



# -----------------------------------------------------------------------------
# clean_missing()
#
# Converts empty strings and whitespace-only strings to NA across all
# character columns. SAS character missing values come through as "" or " "
# after read_sas() and need explicit conversion.
#
# Also trims leading/trailing whitespace from character columns, which
# is common in HCUP SAS files and causes silent matching failures
# (e.g., " 231" != "231" in extract_oiics_code()).
#
# Args:
#   df : any tibble fresh from read_sas()
#
# Returns:
#   tibble with cleaned character columns
# -----------------------------------------------------------------------------


clean_missing <- function(df) {
  df %>%
    mutate(across(
      where(is.character),
      ~ na_if(str_trim(.x), "")
    ))
}


# -----------------------------------------------------------------------------
# harmonize_age()
#
# Args:
#   df : any tibble fresh from read_sas()
#
# Returns:
#   tibble with harmonized age.
# -----------------------------------------------------------------------------


harmonize_age <- function(df, age_var = "AGE", age_type = "continuous") {
  
  cat("  harmonize_age called with age_var =",
      deparse(age_var),
      "age_type =", 
      deparse(age_type), 
      "\n")
  
  if (is.null(age_var) || length(age_var) == 0 || age_var == "") {
    stop("harmonize_age: age_var is empty or NULL -- ",
         "check state_config.R age_var setting")
  }
  
  if (!age_var %in% names(df)) {
    stop("harmonize_age: '", age_var, "' not found in data -- ",
         "available columns: ", 
         paste(names(df)[grepl("age|AGE", names(df), 
                               ignore.case = TRUE)], 
               collapse = ", "))
  }
  
  if (age_type == "continuous") {
    df %>%
      mutate(
        AGE_HARMONIZED = as.numeric(.data[[age_var]]),
        # Recode HCUP sentinel values to NA -- ages >100 are
        # missing value codes not real ages (n=2 in NY SEDD)
        AGE_HARMONIZED = if_else(AGE_HARMONIZED > 100,
                                 NA_real_,
                                 AGE_HARMONIZED),
        AGE_GROUP = case_when(
          AGE_HARMONIZED <   1 ~ "Under 1",
          AGE_HARMONIZED <   5 ~ "1-4",
          AGE_HARMONIZED <  10 ~ "5-9",
          AGE_HARMONIZED <  15 ~ "10-14",
          AGE_HARMONIZED <  20 ~ "15-19",
          AGE_HARMONIZED <  25 ~ "20-24",
          AGE_HARMONIZED <  30 ~ "25-29",
          AGE_HARMONIZED <  35 ~ "30-34",
          AGE_HARMONIZED <  40 ~ "35-39",
          AGE_HARMONIZED <  45 ~ "40-44",
          AGE_HARMONIZED <  50 ~ "45-49",
          AGE_HARMONIZED <  55 ~ "50-54",
          AGE_HARMONIZED <  60 ~ "55-59",
          AGE_HARMONIZED <  65 ~ "60-64",
          AGE_HARMONIZED <  70 ~ "65-69",
          AGE_HARMONIZED <  75 ~ "70-74",
          AGE_HARMONIZED <  80 ~ "75-79",
          AGE_HARMONIZED <  85 ~ "80-84",
          AGE_HARMONIZED >= 85 ~ "85+",
          TRUE                 ~ NA_character_
        )
      )
    
  } else {
    # HCUP 19-group AGEGROUP coding (0-18)
    # Midpoints assigned as approximate center of each range
    df %>%
      mutate(
        .ag = as.integer(.data[[age_var]]),
        AGE_HARMONIZED = case_when(
          .ag ==  0 ~  0.5,  # Under 1
          .ag ==  1 ~  2.5,  # 1-4
          .ag ==  2 ~  7.0,  # 5-9
          .ag ==  3 ~ 12.0,  # 10-14
          .ag ==  4 ~ 17.0,  # 15-19
          .ag ==  5 ~ 22.0,  # 20-24
          .ag ==  6 ~ 27.0,  # 25-29
          .ag ==  7 ~ 32.0,  # 30-34
          .ag ==  8 ~ 37.0,  # 35-39
          .ag ==  9 ~ 42.0,  # 40-44
          .ag == 10 ~ 47.0,  # 45-49
          .ag == 11 ~ 52.0,  # 50-54
          .ag == 12 ~ 57.0,  # 55-59
          .ag == 13 ~ 62.0,  # 60-64
          .ag == 14 ~ 67.0,  # 65-69
          .ag == 15 ~ 72.0,  # 70-74
          .ag == 16 ~ 77.0,  # 75-79
          .ag == 17 ~ 82.0,  # 80-84
          .ag == 18 ~ 90.0,  # 85+
          TRUE      ~ NA_real_
        ),
        AGE_GROUP = case_when(
          .ag ==  0 ~ "Under 1",
          .ag ==  1 ~ "1-4",
          .ag ==  2 ~ "5-9",
          .ag ==  3 ~ "10-14",
          .ag ==  4 ~ "15-19",
          .ag ==  5 ~ "20-24",
          .ag ==  6 ~ "25-29",
          .ag ==  7 ~ "30-34",
          .ag ==  8 ~ "35-39",
          .ag ==  9 ~ "40-44",
          .ag == 10 ~ "45-49",
          .ag == 11 ~ "50-54",
          .ag == 12 ~ "55-59",
          .ag == 13 ~ "60-64",
          .ag == 14 ~ "65-69",
          .ag == 15 ~ "70-74",
          .ag == 16 ~ "75-79",
          .ag == 17 ~ "80-84",
          .ag == 18 ~ "85+",
          TRUE      ~ NA_character_
        )
      ) %>%
      select(-.ag)
  }
}


# -----------------------------------------------------------------------------
# load_cases()
#
# Loads the core cases file for a given year, dropping CPT columns.
# Adds AYEAR as explicit integer column (defensive -- it should already
# be present but this ensures it).
#
# Args:
#   data_path : directory containing SEDD files
#   year      : 4-digit integer year
#
# Returns:
#   tibble of cases
# -----------------------------------------------------------------------------

load_cases <- function(data_path, year,
                       file_prefix = "ny_sedd",
                       age_var     = "AGE",
                       age_type    = "continuous") {
  
  base     <- file.path(data_path, paste0(file_prefix, "_", year, "_cases"))
  path_rds <- paste0(base, ".rds")
  path_sas <- paste0(base, ".sas7bdat")
  
  if (file.exists(path_rds)) {
    message("Loading cases (rds): ", basename(path_rds))
    df <- dplyr::as_tibble(readRDS(path_rds))      # <-- coerce (raw-built file is a data.table)
    df <- df[, !grepl("^CPT", names(df)), drop = FALSE]
  } else if (file.exists(path_sas)) {
    message("Loading cases: ", basename(path_sas))
    keep_vars <- get_keep_vars(path_sas)
    df <- read_sas(path_sas, col_select = all_of(keep_vars))
  } else {
    stop("Cases file not found: ", path_sas, " (or .rds)")
  }
  
  df <- df %>%
    clean_missing() %>%
    mutate(KEY = as.character(KEY), AYEAR = as.integer(AYEAR)) %>%
    harmonize_age(age_var = age_var, age_type = age_type)
  
  message("  Loaded ", nrow(df), " rows, ", ncol(df), " columns")
  return(df)
}

# -----------------------------------------------------------------------------
# load_chgs()
#
# Loads the charges file for a given year.
# The charges file is in long format -- one row per CPT/HCPCS line item.
# Aggregates to one row per KEY by summing CHARGE across all line items.
# Also computes charge subtotals by broad REVCODE category.
#
# KEY is converted to character to avoid floating point precision issues
# with large numeric identifiers during joining.
#
# Args:
#   data_path : directory containing SEDD files
#   year      : 4-digit integer year
#
# Returns:
#   tibble with one row per KEY containing:
#     KEY, TOTCHG, n_charge_lines, and REVCODE category subtotals
# -----------------------------------------------------------------------------

load_chgs <- function(data_path, year, file_prefix = "ny_sedd") {
  
  # Try SAS file first, then preprocessed CSV fallback
  filepath_sas <- file.path(data_path,
                            paste0(file_prefix, "_", year,
                                   "_chgs_cases.sas7bdat"))
  filepath_csv <- file.path(data_path,
                            paste0(file_prefix, "_", year,
                                   "_chgs_cases_long.csv"))
  
  if (file.exists(filepath_sas)) {
    filepath <- filepath_sas
    message("Loading charges: ", basename(filepath))
    df_raw <- read_sas(filepath)
    
  } else if (file.exists(filepath_csv)) {
    filepath <- filepath_csv
    message("Loading charges (preprocessed CSV): ", basename(filepath))
    df_raw <- read_csv(filepath,
                       col_types = cols(
                         KEY      = col_character(),
                         REVCODE  = col_character(),
                         CHARGE   = col_double(),
                         CPTHCPCS = col_character(),
                         SERVDAY  = col_double(),
                         UNITS    = col_double()
                       ),
                       show_col_types = FALSE)
    
  } else {
    warning("No charge file found for year ", year, " -- returning NULL")
    return(NULL)
  }
  
  # Rest of load_chgs() unchanged from here
  message("  Raw charge lines: ", nrow(df_raw))
  
  df <- df_raw %>%
    mutate(
      KEY    = as.character(KEY),
      CHARGE = as.numeric(CHARGE)
    ) %>%
    mutate(
      revcode_cat = case_when(
        grepl("^045", REVCODE)                       ~ "chg_ed_facility",   # ED only; 046 is Pulmonary
        grepl("^030|^031", REVCODE)                  ~ "chg_lab",
        grepl("^032|^034|^035|^040|^061", REVCODE)   ~ "chg_imaging",       # diag rad, nuc med, CT, other imaging, MRI
        grepl("^025|^026|^027", REVCODE)             ~ "chg_pharmacy",      # pharmacy, IV therapy, med/surg supplies
        grepl("^0762", REVCODE)                      ~ "chg_observation",   # observation room (was mislabeled 077)
        TRUE                                         ~ "chg_other"
      )
    ) %>%
    group_by(KEY) %>%
    summarise(
      TOTCHG          = sum(CHARGE, na.rm = TRUE),
      n_charge_lines  = n(),
      chg_ed_facility = sum(CHARGE[revcode_cat == "chg_ed_facility"],
                            na.rm = TRUE),
      chg_lab         = sum(CHARGE[revcode_cat == "chg_lab"],
                            na.rm = TRUE),
      chg_imaging     = sum(CHARGE[revcode_cat == "chg_imaging"],
                            na.rm = TRUE),
      chg_pharmacy    = sum(CHARGE[revcode_cat == "chg_pharmacy"],
                            na.rm = TRUE),
      chg_observation = sum(CHARGE[revcode_cat == "chg_observation"], 
                            na.rm = TRUE),
      chg_other       = sum(CHARGE[revcode_cat == "chg_other"],
                            na.rm = TRUE),
      .groups = "drop"
    )
  
  message("  Charge summary: ", nrow(df), " visits")
  return(df)
}



# -----------------------------------------------------------------------------
# load_dx_pr()
#
# Loads the diagnosis/procedure file for a given year.
# Returns NULL with a warning if file does not exist (e.g., 2018).
#
# Args:
#   data_path : directory containing SEDD files
#   year      : 4-digit integer year
#
# Returns:
#   tibble or NULL
# -----------------------------------------------------------------------------


load_dx_pr <- function(data_path, year, file_prefix = "ny_sedd" ) {
  
  filepath <- file.path(data_path,
                        paste0(file_prefix, "_", year, 
                               "_dx_pr_cases.sas7bdat"))
  
  message("Loading dx_pr: ", basename(filepath))
  
  if (!file.exists(filepath)) {
    warning("dx_pr file not found for year ", year, " -- returning NULL")
    return(NULL)
  }
  
  df <- read_sas(filepath)%>%
    clean_missing()%>%
    mutate(KEY = as.character(KEY))
  
  message("  Loaded ", nrow(df), " rows, ", ncol(df), " columns")
  return(df)
}

# -----------------------------------------------------------------------------
# deduplicate_cases()
#
# Removes duplicate rows within KEY, keeping the first occurrence.
# Duplication appears to be an upstream export artifact -- all repeated
# rows for a given KEY are identical on all analytic variables.
#
# A duplication report is printed so the analyst can verify the
# deduplication rate is consistent and expected across years.
#
# Args:
#   df : tibble freshly loaded from load_cases() or load_year()
#
# Returns:
#   tibble with one row per KEY
# -----------------------------------------------------------------------------

deduplicate_cases <- function(df) {
  
  n_before <- nrow(df)
  n_keys   <- n_distinct(df$KEY)
  
  df_dedup <- df %>%
    arrange(KEY) %>%
    distinct(KEY, .keep_all = TRUE)
  
  n_after  <- nrow(df_dedup)
  n_dropped <- n_before - n_after
  
  cat("=== DEDUPLICATION REPORT ===\n")
  cat("  Rows before : ", n_before,  "\n")
  cat("  Unique KEYs : ", n_keys,    "\n")
  cat("  Rows after  : ", n_after,   "\n")
  cat("  Rows dropped: ", n_dropped, "\n")
  cat("  Avg rows per KEY before dedup: ", 
      round(n_before / n_keys, 1), "\n\n")
  
  if (n_after != n_keys) {
    warning("Row count after dedup does not equal unique KEY count -- ",
            "investigate before proceeding")
  }
  
  return(df_dedup)
}


# -----------------------------------------------------------------------------
# load_year()
#
# Wrapper: this file loads all three files for a given year and joins them.
# Cases is the base; charges and dx_pr are left-joined on KEY.
# TOTCHG/TOTCHG_X from chgs file take precedence if also in cases.
#
# Args:
#   data_path    : directory containing SEDD files
#   year         : 4-digit integer year
#   include_chgs : logical, whether to join charges file (default TRUE)
#   include_dx   : logical, whether to join dx_pr file (default TRUE)
#
# Returns:
#   tibble: one row per ED visit, all relevant columns joined
# -----------------------------------------------------------------------------

load_year <- function(data_path, year,
                      file_prefix  = "ny_sedd",
                      include_chgs = TRUE,
                      include_dx   = TRUE,
                      age_var      = "AGE",
                      age_type     = "continuous") {
  
  message("\n===== Loading year: ", year, " =====")
  
  
  df <- load_cases(data_path, year, 
                   file_prefix = file_prefix,
                   age_var     = age_var,
                   age_type    = age_type) %>%
    deduplicate_cases()
  
  if (include_chgs) {
    chgs <- load_chgs(data_path, year,
                      file_prefix = file_prefix)
    if (!is.null(chgs)) {
      df <- df %>%
        select(-any_of(c("TOTCHG", "TOTCHG_X"))) %>%
        left_join(chgs, by = "KEY")
      message("  Joined charges: ", ncol(df), " columns after join")
    } else {
      message("  No charges available for ", year,
              " -- skipping charge join")
    }
  }
  
  if (include_dx) {
    
    dx <- load_dx_pr(data_path, year, 
                     file_prefix = file_prefix)
    if (!is.null(dx)) {
      # Only join columns not already present in cases
      dx_new_cols <- setdiff(names(dx), names(df))
      if (length(dx_new_cols) == 0) {
        message("  dx_pr adds no new columns -- skipping join")
      } else {
        dx_slim <- dx %>% select(KEY, all_of(dx_new_cols))
        df <- df %>%
          left_join(dx_slim, by = "KEY")
        message("  Joined dx_pr: ", length(dx_new_cols), 
                " new columns added")
      }
    } else {
      message("  dx_pr unavailable for ", year, 
              " -- cases file columns sufficient")
    }
  }
  
  return(df)
}

# -----------------------------------------------------------------------------
# load_all_years()
#
# Loops over a vector of years, calls load_year() for each, and
# row-binds into a single multi-year tibble.
#
# Args:
#   data_path : directory containing SEDD files
#   years     : integer vector of years to load (default 2018:2022)
#   ...       : additional arguments passed to load_year()
#
# Returns:
#   tibble: all years combined, one row per ED visit
# -----------------------------------------------------------------------------

load_all_years <- function(data_path,
                           years       = YEARS,
                           file_prefix = "ny_sedd",
                           age_var     = "AGE",
                           age_type    = "continuous",
                           ...) {
  
  year_list <- lapply(years, function(yr) {
    tryCatch(
      load_year(data_path, yr,
                file_prefix = file_prefix,
                age_var     = age_var,
                age_type    = age_type,
                ...),
      error = function(e) {
        warning("Failed to load year ", yr, ": ", e$message)
        return(NULL)
      }
    )
  })
  
  year_list <- Filter(Negate(is.null), year_list)
  df        <- bind_rows(year_list)
  df        <- df %>% filter(AYEAR %in% years)
  
  message("\n===== Load complete =====")
  message("Total rows: ", nrow(df))
  message("Years present: ",
          paste(sort(unique(df$AYEAR)), collapse = ", "))
  
  return(df)
}


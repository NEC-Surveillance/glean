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

# Compute_Costs.R
# Harmonizes and adjusts costs for inflation in 2022 dollars
# Computes cost summaries as billed rather than actual charges


# =============================================================================
# Cost Harmonization and Inflation Adjustment
#
# Functions:
#   get_cpi_multipliers()   -- returns medical CPI multipliers by year
#   adjust_inflation()      -- apply CPI adjustment to charge variables
#   winsorize_charges()     -- cap extreme values at specified percentile
#   compute_cost_metrics()  -- compute cost summary variables per case
#   summarise_costs()       -- diagnostic and analytic cost summaries
#
# Notes:
#   - TOTCHG represents billed charges, not actual costs
#   - No CCR files available; charges used as cost proxy
#   - All charges inflated to 2022 dollars using medical care CPI
#   - Right skew handled by reporting median alongside mean
#   - Winsorization at 99th percentile for regression analyses
#
# Dependencies: dplyr
# =============================================================================

library(dplyr)
library(tidyr)


# -----------------------------------------------------------------------------
# get_cpi_multipliers()
#
# Returns named vector of medical care CPI multipliers to convert
# charges from a given year to constant 2022 dollars.
#
# Source: BLS CPI, medical care services component (series CUUR0000SAM2)
# Base year: 2022 (multiplier = 1.000)
#
# IMPORTANT: Verify these values against current BLS data before
# publication at: https://data.bls.gov/cgi-bin/surveymost?cu
#
# Returns:
#   named numeric vector, names are 4-digit year strings
# -----------------------------------------------------------------------------

get_cpi_multipliers <- function() {
  # BLS CPI-U Medical Care Services (CUUR0000SAM2), annual averages;
  # multiplier = mean(2022) / mean(year); base year 2022 (597.710).
  c(
    "2018" = 1.154,
    "2019" = 1.115,
    "2020" = 1.062,
    "2021" = 1.043,
    "2022" = 1.000
  )
}

# -----------------------------------------------------------------------------
# adjust_inflation()
#
# Applies medical CPI (Consumer Prices Index) multipliers to charge variables
# to convert to constant 2022 dollars.
#
# Args:
#   df          : analytic tibble containing AYEAR and charge columns
#   charge_vars : character vector of charge column names to adjust
#                 (default: TOTCHG and all chg_* component columns)
#   cpi         : named vector of multipliers from get_cpi_multipliers()
#
# Returns:
#   tibble with new columns named {var}_2022 for each adjusted variable
# -----------------------------------------------------------------------------

adjust_inflation <- function(df,
                             charge_vars = NULL,
                             cpi         = get_cpi_multipliers()) {
  
  if (is.null(charge_vars)) {
    charge_vars <- names(df)[grepl("^TOTCHG$|^chg_", names(df))]
  }
  
  # Only adjust columns that actually exist
  charge_vars <- intersect(charge_vars, names(df))
  
  if (length(charge_vars) == 0) {
    message("  No charge variables found -- skipping inflation adjustment")
    return(df)
  }
  
  message("Adjusting ", length(charge_vars),
          " charge variables to 2022 dollars")
  
  df %>%
    mutate(
      cpi_multiplier = cpi[as.character(AYEAR)],
      across(
        all_of(charge_vars),
        ~ .x * cpi_multiplier,
        .names = "{.col}_2022"
      )
    )
}

# -----------------------------------------------------------------------------
# winsorize_charges()
#
# NB: Winsorization is a statistical technique that reduces the impact 
# of extreme outliers by capping them at specified percentiles.
#
# Thus we cap extreme charge values at a specified upper percentile to reduce
# influence of outliers in regression analyses.
# Does NOT modify the original charge columns -- creates new _wins columns.
#
# Args:
#   df          : analytic tibble
#   charge_vars : charge columns to winsorize (default: TOTCHG_2022)
#   upper_pct   : upper percentile cap (default 0.99)
#
# Returns:
#   tibble with new {var}_wins columns
# -----------------------------------------------------------------------------

winsorize_charges <- function(df,
                              charge_vars = "TOTCHG_2022",
                              upper_pct   = 0.99) {
  
  charge_vars <- intersect(charge_vars, names(df))
  
  df %>%
    mutate(
      across(
        all_of(charge_vars),
        ~ {
          cap <- quantile(.x, upper_pct, na.rm = TRUE)
          pmin(.x, cap)
        },
        .names = "{.col}_wins"
      )
    )
}


# -----------------------------------------------------------------------------
# compute_cost_metrics()
#
# Computes derived cost variables useful for analysis:
#   - Log-transformed charges (for regression)
#   - Charge components as proportions of total
#   - High-cost flag (top quartile)
#
# Args:
#   df : analytic tibble after adjust_inflation()
#
# Returns:
#   tibble with additional derived cost columns
# -----------------------------------------------------------------------------



compute_cost_metrics <- function(df) {
  
  # return the named column if it exists, else an all-NA vector
  col_or_na <- function(nm) if (nm %in% names(df)) df[[nm]] else NA_real_
  
  df %>%
    mutate(
      log_TOTCHG_2022 = log(TOTCHG_2022 + 1),
      
      # component shares -- NA for total-only states (MA, VT) with no line items
      pct_chg_ed       = col_or_na("chg_ed_facility_2022") / TOTCHG_2022,
      pct_chg_lab      = col_or_na("chg_lab_2022")         / TOTCHG_2022,
      pct_chg_imaging  = col_or_na("chg_imaging_2022")     / TOTCHG_2022,
      pct_chg_pharmacy = col_or_na("chg_pharmacy_2022")    / TOTCHG_2022,
      
      high_cost = as.integer(
        TOTCHG_2022 >= quantile(TOTCHG_2022, 0.75, na.rm = TRUE)
      )
    )
}

# -----------------------------------------------------------------------------
# summarise_costs()
#
# Produces cost summaries for the analytic dataset:
#   - Overall distribution
#   - By sector
#   - By year (trend analysis)
#   - By mechanism
#   - Charge component breakdown
#
# Args:
#   df       : analytic tibble after compute_cost_metrics()
#   year_var : year column name (default "AYEAR")
#
# Returns:
#   invisibly returns the by-year summary tibble
# -----------------------------------------------------------------------------


summarise_costs <- function(df, year_var = "AYEAR") {
  
  cat("=== COST SUMMARY (2022 dollars) ===\n\n")
  
  cat("Overall charge distribution (target cases):\n")
  overall <- df %>%
    filter(flag_target == 1, !is.na(TOTCHG_2022)) %>%
    summarise(
      n_cases    = n(),                                         
      mean_chg   = round(mean(TOTCHG_2022),            0),
      median_chg = round(median(TOTCHG_2022),          0),
      p25        = round(quantile(TOTCHG_2022, 0.25),  0),
      p75        = round(quantile(TOTCHG_2022, 0.75),  0),
      p95        = round(quantile(TOTCHG_2022, 0.95),  0),
      total_chg  = round(sum(TOTCHG_2022, na.rm = TRUE), 0)
    )
  print(overall)
  
  cat("\nBy sector:\n")
  by_sector <- df %>%
    filter(flag_target == 1, !is.na(TOTCHG_2022)) %>%
    group_by(sector_label) %>%
    summarise(
      n_cases    = n(),
      mean_chg   = round(mean(TOTCHG_2022),   0),
      median_chg = round(median(TOTCHG_2022), 0),
      p75        = round(quantile(TOTCHG_2022, 0.75), 0),
      p95        = round(quantile(TOTCHG_2022, 0.95), 0),
      total_chg  = round(sum(TOTCHG_2022, na.rm = TRUE), 0),
      .groups    = "drop"
    )
  print(by_sector)
  
  cat("\nBy year (trend):\n")
  by_year <- df %>%
    filter(flag_target == 1, !is.na(TOTCHG_2022)) %>%
    group_by(.data[[year_var]]) %>%
    summarise(
      n_cases    = n(),
      mean_chg   = round(mean(TOTCHG_2022),   0),
      median_chg = round(median(TOTCHG_2022), 0),
      p75        = round(quantile(TOTCHG_2022, 0.75), 0),
      total_chg  = round(sum(TOTCHG_2022, na.rm = TRUE), 0),
      .groups    = "drop"
    )
  print(by_year)
  
  cat("\nBy year and sector:\n")
  by_year_sector <- df %>%
    filter(flag_target == 1, !is.na(TOTCHG_2022)) %>%
    group_by(.data[[year_var]], sector_label) %>%
    summarise(
      n_cases    = n(),
      mean_chg   = round(mean(TOTCHG_2022),   0),
      median_chg = round(median(TOTCHG_2022), 0),
      .groups    = "drop"
    )
  print(by_year_sector)
  
  cat("\nCharge components as % of total (target cases):\n")
  components <- df %>%
    filter(flag_target == 1, !is.na(TOTCHG_2022)) %>%
    summarise(
      pct_ed       = round(mean(pct_chg_ed,       na.rm = TRUE) * 100, 1),
      pct_lab      = round(mean(pct_chg_lab,       na.rm = TRUE) * 100, 1),
      pct_imaging  = round(mean(pct_chg_imaging,   na.rm = TRUE) * 100, 1),
      pct_pharmacy = round(mean(pct_chg_pharmacy,  na.rm = TRUE) * 100, 1)
    )
  print(components)
  
  cat("\nMedian charges by mechanism (top 8 by volume):\n")
  by_mech <- df %>%
    filter(flag_target == 1, !is.na(TOTCHG_2022), !is.na(mech_1)) %>%
    group_by(mech_1) %>%
    summarise(
      n_cases    = n(),
      mean_chg   = round(mean(TOTCHG_2022),   0),
      median_chg = round(median(TOTCHG_2022), 0),
      mean_iss   = round(mean(riss, na.rm = TRUE), 1),
      .groups    = "drop"
    ) %>%
    arrange(desc(n_cases)) %>%
    head(8)
  print(by_mech)
  
  invisible(by_year)
}








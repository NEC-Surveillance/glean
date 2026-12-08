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
# state_config_SEDD.R
# Per-state configuration for the HCUP SEDD (State Emergency Department) pipeline.
#
# One list entry per state. Fields the pipeline reads:
#   data_path   : folder holding this state's _cases files (and raw build output)
#   file_prefix : cases-file stem, e.g. "ny_sedd" -> ny_sedd_2019_cases.rds
#   years       : data years available for this state
#   has_charges : TRUE if dollar charges are available (FALSE => Peterson only)
#   age_var     : "AGE" (continuous) or "AGEGROUP" (grouped, HCUP midpoints)
#   age_type    : "continuous" | "grouped"
#   sid_only    : TRUE for SID-only states (excluded from the SEDD run)
#
# The remaining fields (charge_var, format, has_dx_pr, forestry_state) are
# descriptive only -- the SEDD scripts do not read them -- but are kept for
# documentation and parity across entries.
#
# Charge tiers (for reference; handled automatically by the raw loader):
#   itemized  (revenue-code line items)  : NY, NJ, MD
#   total-only (TOTCHG only)             : MA, VT, RI
#   none                                 : ME
#
# Pipeline developed by:
#   New York Center for Agricultural Medicine and Health (NYCAMH) /
#   Northeast Center for Occupational Health and Safety (NEC),
#   Bassett Medical Center, Cooperstown, New York. CDC-NIOSH 2U54OH007542.
#   Contact: Laura Jones (laura.jones@bassett.org)
# =============================================================================

STATE_CONFIG <- list(

  NY = list(
    data_path      = paste0(HCUP_ROOT, "NY/"),
    file_prefix    = "ny_sedd",
    years          = 2018:2022,
    has_charges    = TRUE,
    has_dx_pr      = TRUE,
    charge_var     = "TOTCHG",
    format         = "wide",
    age_var        = "AGE",
    age_type       = "continuous",
    forestry_state = FALSE,
    sid_only       = FALSE
  ),

  ME = list(
    data_path        = paste0(HCUP_ROOT, "ME/"),
    file_prefix      = "me_sedd",
    years            = 2018:2022,
    has_charges      = FALSE,          # revenue codes only, no dollar amounts
    has_dx_pr        = TRUE,
    charge_var       = NA,
    format           = "wide",
    age_var          = "AGEGROUP",     # grouped age
    age_type         = "grouped",
    forestry_state   = TRUE,
    sid_only         = FALSE,
    preprocessed     = TRUE,           # run preprocess_me.R before processing
    preprocess_notes = "Charge files converted wide to long; CHARGE = NA (no dollars)."
  ),

  MA = list(
    data_path      = paste0(HCUP_ROOT, "MA/"),
    file_prefix    = "ma_sedd",
    years          = 2018:2022,
    has_charges    = TRUE,
    has_dx_pr      = TRUE,
    charge_var     = "TOTCHG",
    format         = "wide",
    age_var        = "AGE",
    age_type       = "continuous",
    forestry_state = FALSE,
    sid_only       = FALSE
  ),

  VT = list(
    data_path      = paste0(HCUP_ROOT, "VT/"),
    file_prefix    = "vt_sedd",
    years          = 2018:2022,
    has_charges    = TRUE,
    has_dx_pr      = TRUE,
    charge_var     = "TOTCHG",
    format         = "wide",
    age_var        = "AGE",
    age_type       = "continuous",
    forestry_state = FALSE,
    sid_only       = FALSE
  ),

  NJ = list(
    data_path      = paste0(HCUP_ROOT, "NJ/"),
    file_prefix    = "nj_sedd",
    years          = 2018:2022,
    has_charges    = TRUE,
    has_dx_pr      = TRUE,
    charge_var     = "TOTCHG",
    format         = "wide",
    age_var        = "AGE",
    age_type       = "continuous",
    forestry_state = FALSE,
    sid_only       = FALSE
  ),

  MD = list(
    data_path      = paste0(HCUP_ROOT, "MD/"),
    file_prefix    = "md_sedd",
    years          = 2018:2020,        # MD: 2018-2020 only
    has_charges    = TRUE,
    has_dx_pr      = TRUE,
    charge_var     = "TOTCHG",
    format         = "wide",
    age_var        = "AGE",
    age_type       = "continuous",
    forestry_state = FALSE,
    sid_only       = FALSE
  ),

  RI = list(
    data_path      = paste0(HCUP_ROOT, "RI/"),
    file_prefix    = "ri_sedd",
    years          = 2018:2022,
    has_charges    = TRUE,
    has_dx_pr      = TRUE,
    charge_var     = "TOTCHG",         # total-only, like MA/VT; raw loader
    format         = "wide",           #   row-sums wide CHGS into TOTCHG
    age_var        = "AGE",
    age_type       = "continuous",
    forestry_state = FALSE,
    sid_only       = FALSE
  ),

  # --- SID-only states: present so a shared STATES_TO_PROCESS works, but
  #     excluded from the SEDD run by sid_only = TRUE. -----------------------
  DE = list(
    data_path      = paste0(HCUP_ROOT, "DE/"),
    file_prefix    = "de_sid",
    years          = 2018:2022,
    has_charges    = TRUE,
    has_dx_pr      = TRUE,
    charge_var     = "TOTCHG",
    format         = "wide",
    age_var        = "AGE",
    age_type       = "continuous",
    forestry_state = FALSE,
    sid_only       = TRUE
  ),

  WV = list(
    data_path      = paste0(HCUP_ROOT, "WV/"),
    file_prefix    = "wv_sid",
    years          = 2018:2022,
    has_charges    = TRUE,
    has_dx_pr      = TRUE,
    charge_var     = "TOTCHG",
    format         = "wide",
    age_var        = "AGE",
    age_type       = "continuous",
    forestry_state = TRUE,
    sid_only       = TRUE
  )
)

SEDD_STATES     <- names(Filter(function(s) !isTRUE(s$sid_only), STATE_CONFIG))
SID_ONLY_STATES <- names(Filter(function(s)  isTRUE(s$sid_only), STATE_CONFIG))

message("state_config_SEDD.R loaded: ", length(STATE_CONFIG), " states (",
        length(SEDD_STATES), " SEDD, ", length(SID_ONLY_STATES), " SID-only).")

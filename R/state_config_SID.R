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
# state_config_SID.R
# Per-state configuration for HCUP SID (State Inpatient Data) pipeline
#
# Parallel to state_config.R (SEDD pipeline) but covers inpatient data.
# Key differences from SEDD configuration:
#   - TOTCHG is present in cases file directly for all states
#     (no revenue code aggregation needed for charges)
#   - ME uses AGEGROUP (grouped); all other states use AGE (continuous)
#   - DE, WV, RI are SID-only states (no SEDD complement)
#   - NY SID covers 2018-2022 (full coverage unlike SEDD which had full coverage)
#   - VT has TOTCHG in SID (unlike SEDD where VT had no charges)
#   - MD SID covers 2018-2020 (same as SEDD)
#
# New fields vs SEDD config:
#   charge_source : "totchg"  -- TOTCHG in cases file
#                   "none"    -- no dollar charges available
#   has_sid_only  : TRUE if state has no SEDD complement
#
# Analytic approach:
#   SID captures the inpatient severity spectrum of AFF injuries.
#   Cases are classified by admission route:
#     HCUP_ED == 1 : admitted through ED (overlaps with SEDD population)
#     HCUP_ED == 0 : direct admission (unique to SID)
#   Both groups are retained; analysts should note the overlap with SEDD
#   when combining data sources.
#
# Pipeline developed by:
#   New York Center for Agricultural Medicine and Health (NYCAMH)
#   Northeast Center for Occupational Health and Safety (NEC)
#   Bassett Medical Center, Cooperstown, New York
#   CDC-NIOSH Grant No. 2U54OH007542
#   For questions contact: Laura Jones (laura.jones@bassett.org)
# =============================================================================

SID_STATE_CONFIG <- list(
  
  NY = list(
    data_path     = paste0(HCUP_ROOT, "NY/"),
    file_prefix   = "ny_sid",
    age_var       = "AGE",
    age_type      = "continuous",
    has_charges   = TRUE,
    charge_source = "totchg",     # TOTCHG in cases file
    years         = 2018:2022,
    forestry      = FALSE,
    has_sid_only  = FALSE         # SEDD also available
  ),
  
  ME = list(
    data_path     = paste0(HCUP_ROOT, "ME/"),
    file_prefix   = "me_sid",
    age_var       = "AGEGROUP",   # grouped age - same as ME SEDD
    age_type      = "grouped",
    has_charges   = FALSE,        # revenue codes only, no dollar amounts
    charge_source = "none",
    years         = 2018:2022,
    forestry      = TRUE,
    has_sid_only  = FALSE
  ),
  
  MA = list(
    data_path     = paste0(HCUP_ROOT, "MA/"),
    file_prefix   = "ma_sid",
    age_var       = "AGE",
    age_type      = "continuous",
    has_charges   = TRUE,
    charge_source = "totchg",
    years         = 2018:2022,
    forestry      = FALSE,
    has_sid_only  = FALSE
  ),
  
  VT = list(
    data_path     = paste0(HCUP_ROOT, "VT/"),
    file_prefix   = "vt_sid",
    age_var       = "AGE",
    age_type      = "continuous",
    has_charges   = TRUE,         # NOTE: SID has TOTCHG, unlike VT SEDD
    charge_source = "totchg",
    years         = 2018:2022,
    forestry      = TRUE,
    has_sid_only  = FALSE     # SEDD also available
  ),
  
  NJ = list(
    data_path     = paste0(HCUP_ROOT, "NJ/"),
    file_prefix   = "nj_sid",
    age_var       = "AGE",
    age_type      = "continuous",
    has_charges   = TRUE,
    charge_source = "totchg",
    years         = 2018:2022,  
    forestry      = FALSE,
    has_sid_only  = FALSE     # SEDD also available
  ),
  
  MD = list(
    data_path     = paste0(HCUP_ROOT, "MD/"),
    file_prefix   = "md_sid",
    age_var       = "AGE",
    age_type      = "continuous",
    has_charges   = TRUE,
    charge_source = "totchg",
    years         = 2018:2020,    
    forestry      = FALSE,
    has_sid_only  = FALSE    # SEDD also available
  ),
  
  DE = list(
    data_path     = paste0(HCUP_ROOT, "DE/"),
    file_prefix   = "de_sid",
    age_var       = "AGE",
    age_type      = "continuous",
    has_charges   = TRUE,
    charge_source = "totchg",
    years         = 2018:2022,
    forestry      = FALSE,
    has_sid_only  = TRUE          # SID only 
  ),
  
  WV = list(
    data_path     = paste0(HCUP_ROOT, "WV/"),
    file_prefix   = "wv_sid",
    age_var       = "AGE",
    age_type      = "continuous",
    has_charges   = TRUE,
    charge_source = "totchg",
    years         = 2018:2022,
    forestry      = FALSE,        # has logging but small case counts expected
    has_sid_only  = TRUE          # SID only
  ),
  
  RI = list(
    data_path     = paste0(HCUP_ROOT, "RI/"),
    file_prefix   = "ri_sid",
    age_var       = "AGE",
    age_type      = "continuous",
    has_charges   = TRUE,
    charge_source = "totchg",
    years         = 2018:2022,
    forestry      = FALSE,
    has_sid_only  = FALSE         # SEDD also available
  )
)

SID_STATES <- names(SID_STATE_CONFIG)

message("state_config_SID.R loaded: ", length(SID_STATES),
        " states configured")
message("  SID-only states: ",
        paste(names(Filter(function(x) x$has_sid_only,
                           SID_STATE_CONFIG)),
              collapse = ", "))
message("  States with charges: ",
        paste(names(Filter(function(x) x$has_charges,
                           SID_STATE_CONFIG)),
              collapse = ", "))
message("  States without charges: ",
        paste(names(Filter(function(x) !x$has_charges,
                           SID_STATE_CONFIG)),
              collapse = ", "))
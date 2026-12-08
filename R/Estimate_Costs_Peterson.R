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
# get_peterson_costs()
#
# Returns mechanism-specific 12-month attributable medical costs from:
#   Peterson C, Xu L, Florence C. Average medical cost of fatal and non-fatal
#   injuries by type in the USA. Inj Prev. 2021;27(1):24-33.
#   DOI: 10.1136/injuryprev-2019-043544
#
# WHAT THESE COSTS REPRESENT:
#   12-month attributable medical costs for ED-treated non-fatal injuries
#   among commercially insured and Medicaid patients, 2014-2015.
#   "Attributable" = costs among injured patients MINUS costs among
#   matched non-injured controls during the same period.
#   Includes: inpatient, outpatient, and pharmaceutical costs across
#   ALL clinical settings for 12 months following the index ED visit.
#   Source: MarketScan commercial insurance and Medicaid claims data.
#
# IMPORTANT CONCEPTUAL NOTE:
#   These costs are NOT equivalent to HCUP billed charges for the index
#   ED visit. They are systematically higher because they capture:
#     (1) all downstream care for 12 months, not just the ED visit
#     (2) actual payments, not billed charges
#     (3) inpatient admissions following the ED visit
#   For context: Peterson 2021 overall mean = $6,620 (2015 USD) vs
#   mean NY AFF ED billed charge = $3,802 (2022 USD) in this study.
#   These figures measure different things and should not be directly
#   compared without acknowledging this distinction.
#
# USE IN THIS PIPELINE:
#   Applied to ME (state(s) without HCUP charge data) to provide
#   contextual cost estimates. Labeled as "peterson_attributable" in
#   cost_source variable to distinguish from actual charges.
#   NOT used to derive charge-equivalent estimates.
#
# INFLATION ADJUSTMENT:
#   Peterson 2021 costs are in 2015 USD.
#   Inflated to 2022 USD using BLS CPI-U Medical Care Services index
#   (series CUUR0000SAM2): factor = 2022 index / 2015 index.
#   Approximate factor: 1.255 [Verified]
#
# Args:
#   cpi_factor : inflation factor from 2015 to 2022 (default 1.255)
#                VERIFY against BLS CUUR0000SAM2 before submission
#
# Returns:
#   data frame with columns: mechanism, cost_2015_usd, cost_2022_usd
# =============================================================================

get_peterson_costs <- function(cpi_factor = 1.255) {
  
  # Source: Peterson, Xu & Florence (2021) Table 3
  # Unintentional mechanism costs (2015 USD)
  # Mechanism labels match icdpicr2 mech_1 output
  costs <- tribble(
    ~mechanism,                        ~cost_2015_usd,
    
    # High-confidence mechanism matches
    "Cut/Pierce",                       3119,
    "Drowning/Submersion",             12940,
    "Fall",                             9399,
    "Fire/Flame",                      11552,
    "Hot Object/Substance",             6200,
    "Firearm",                         22805,
    "Machinery",                        5340,
    "MVT-Occupant",                     7396,
    "MVT-Motorcyclist",                20415,
    "MVT-Pedestrian",                  19440,
    "Natural/Environmental, Other",     5838,
    "Bites and Stings, nonvenomous",    3307,
    "Overexertion",                     5251,
    "Struck by/against",                3989,
    "Suffocation",                      8331,
    "Other Specified, Classifiable",    4207,
    "Other Specified, NEC",             5411,
    "Unspecified",                      7434,
    
    # Approximate matches -- mechanism labels differ slightly
    # Peterson "Other transport" -> our "Other Land Transport"
    "Other Land Transport",            11089,
    
    # Peterson "Other pedal cyclist" -> our "Pedal cyclist, other"
    "Pedal cyclist, other",            14193,
    
    # Peterson "Other pedestrian" -> our "Pedestrian, other"
    "Pedestrian, other",               9484,
    
    # Peterson "MVT-Unspecified" -> our "Motor Vehicle-Nontraffic"
    # Note: approximate match -- verify mechanism classification
    "Motor Vehicle-Nontraffic",        12054,
    
    # Peterson "Child/Adult Abuse" -> not in Table 3 unintentional
    # Use all-mechanism mean as approximation
    "Other Specified, Child/Adult Abuse", 6658,
    
    # Rare/collapsed mechanisms -- use all-mechanism mean
    "Other/Rare",                       6658
  ) %>%
    mutate(
      cost_2022_usd = round(cost_2015_usd * cpi_factor),
      source        = "Peterson, Xu & Florence (2021) Inj Prev 27:24-33",
      cost_type     = "12-month attributable medical cost",
      dollar_year   = "2015 (inflated to 2022 using BLS CUUR0000SAM2)"
    )
  
  return(costs)
}


# =============================================================================
# estimate_costs_peterson()
#
# Applies Peterson 2021 attributable costs to states without charge data.
# Creates cost_peterson_attributable variable.
#
# IMPORTANT: These are 12-month attributable costs, NOT ED visit charges.
# They are presented as contextual cost estimates only and should not be
# directly compared to TOTCHG_2022 without acknowledging the distinction.
#
# Args:
#   df         : state dataset with mech_1 variable
#   peterson   : output of get_peterson_costs()
#
# Returns:
#   df with cost_peterson_attributable and cost_source columns added
# =============================================================================

estimate_costs_peterson <- function(df, peterson) {
  
  df %>%
    left_join(
      peterson %>%
        select(mechanism, cost_2022_usd),
      by = c("mech_1" = "mechanism")
    ) %>%
    rename(cost_peterson_attributable = cost_2022_usd) %>%
    mutate(
      # Label the cost source for transparency
      cost_source = case_when(
        !is.na(TOTCHG_2022) & TOTCHG_2022 > 0 ~
          "Actual billed charges (HCUP SEDD)",
        !is.na(cost_peterson_attributable) ~
          "12-month attributable cost (Peterson et al. 2021)",
        TRUE ~
          "Not available -- no charge data and no mechanism code"
      ),
      
      # Unified cost variable for descriptive purposes
      # USE WITH CAUTION -- mixes two conceptually different measures
      # Actual charges where TOTCHG present (NY/NJ/MD);
      # attributable costs for ME/MA/VT.
      
      cost_for_analysis = case_when(
        !is.na(TOTCHG_2022) & TOTCHG_2022 > 0 ~ TOTCHG_2022,
        !is.na(cost_peterson_attributable)      ~ cost_peterson_attributable,
        TRUE                                    ~ NA_real_
      )
    )
}




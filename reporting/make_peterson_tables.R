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
# make_peterson_tables.R
# Table functions for Peterson 2021 attributable cost analyses
#
# Functions:
#   make_peterson_by_state()       -- mean and total by state
#   make_peterson_by_state_year()  -- mean and total by state and year
#   make_peterson_by_sector()      -- mean and total by state and sector
#   make_peterson_by_mech()        -- mechanism cost decomposition
#
# All functions accept a combined or single-state dataset and return
# a flextable suitable for export via export_tables().
#
# Dependencies:
#   flextable, dplyr, officer
#   cost_peterson_attributable variable must be present in df
#   make_flextable() from Make_Tables.R
#
# Pipeline developed by:
#   New York Center for Agricultural Medicine and Health (NYCAMH)
#   Northeast Center for Occupational Health and Safety (NEC)
#   Bassett Medical Center, Cooperstown, New York
#   CDC-NIOSH Grant No. 2U54OH007542
# =============================================================================


# -----------------------------------------------------------------------------
# make_peterson_by_state()
#
# Summary of Peterson 2021 attributable costs by state.
# Variation across states reflects differences in injury mechanism mix --
# Peterson unit costs are fixed by mechanism and do not vary by state.
#
# Args:
#   df         : sedd_combined or subset
#   year_range : string for caption e.g. "2018-2022"
# -----------------------------------------------------------------------------
make_peterson_by_state <- function(df, year_range = "2018-2022") {
  
  tbl <- df %>%
    filter(flag_target == 1, !is.na(cost_peterson_attributable)) %>%
    group_by(STATE) %>%
    summarise(
      `Cases with mechanism` = n(),
      `Mean attributable cost` = paste0("$", formatC(
        round(mean(cost_peterson_attributable), 0),
        format = "d", big.mark = ",")),
      `Total attributable cost` = paste0("$", formatC(
        round(sum(cost_peterson_attributable), 0),
        format = "d", big.mark = ",")),
      .groups = "drop"
    )
  
  make_flextable(
    tbl,
    caption = paste0(
      "Peterson 2021 mechanism-specific attributable costs by state, ",
      year_range, ". ",
      "Attributable costs represent estimated 12-month total medical payments ",
      "following ED-treated non-fatal injuries, from Peterson, Xu & Florence ",
      "(Inj Prev 2021;27:24-33), inflated to 2022 dollars (BLS CUUR0000SAM2 ",
      "factor 1.255). ",
      "Variation across states reflects differences in local injury mechanism ",
      "distributions -- Peterson unit costs are fixed nationally by mechanism. ",
      "Cases missing mechanism code (mech_1 = NA) excluded."
    )
  )
}


# -----------------------------------------------------------------------------
# make_peterson_by_state_year()
#
# Summary of Peterson 2021 attributable costs by state and year.
# Temporal trends within states reflect year-to-year shifts in mechanism mix.
#
# Args:
#   df         : sedd_combined or subset
#   year_range : string for caption
# -----------------------------------------------------------------------------

make_peterson_by_state_year <- function(df, year_range = "2018-2022") {
  
  tbl <- df %>%
    filter(flag_target == 1, !is.na(cost_peterson_attributable)) %>%
    group_by(STATE, Year = AYEAR) %>%
    summarise(
      `Cases` = n(),
      `Mean attributable cost` = paste0("$", formatC(
        round(mean(cost_peterson_attributable), 0),
        format = "d", big.mark = ",")),
      `Total attributable cost` = paste0("$", formatC(
        round(sum(cost_peterson_attributable), 0),
        format = "d", big.mark = ",")),
      .groups = "drop"
    )
  
  make_flextable(
    tbl,
    caption = paste0(
      "Peterson 2021 attributable costs by state and year, ",
      year_range, ". ",
      "Year-to-year variation reflects shifts in injury mechanism mix. ",
      "Peterson unit costs are fixed at 2014-2015 national values inflated ",
      "to 2022 dollars and do not vary by year."
    )
  )
}


# -----------------------------------------------------------------------------
# make_peterson_by_sector()
#
# Summary of Peterson 2021 attributable costs by state and sector.
# Sector differences reflect mechanism profiles of agriculture vs fishing.
#
# Args:
#   df         : sedd_combined or subset
#   year_range : string for caption
# -----------------------------------------------------------------------------

make_peterson_by_sector <- function(df, year_range = "2018-2022") {
  
  tbl <- df %>%
    filter(flag_target == 1,
           !is.na(cost_peterson_attributable),
           sector_label != "Unspecified") %>%
    group_by(STATE, Sector = sector_label) %>%
    summarise(
      n_cases            = n(),
      mean_attributable  = round(mean(cost_peterson_attributable), 0),
      total_attributable = round(sum(cost_peterson_attributable), 0),
      .groups            = "drop"
    ) %>%
    filter( n_cases >= 10) %>%       
    arrange(STATE, Sector)%>%
    mutate(
      `Cases`                  = n_cases,
      `Mean attributable cost` = paste0("$", formatC(mean_attributable,
                                                     format = "d", big.mark = ",")),
      `Total attributable cost` = paste0("$", formatC(total_attributable,
                                                      format = "d", big.mark = ","))
    ) %>%
    select(STATE, Sector, `Cases`,
           `Mean attributable cost`, `Total attributable cost`)
  
  make_flextable(
    tbl,
    caption = paste0(
      "Peterson 2021 attributable costs by state and sector, ",
      year_range, ". ",
      "Sector differences reflect variation in injury mechanism profiles. ",
      "Fishing cases dominated by water vehicle and drowning mechanisms ",
      "carry higher unit costs than agriculture cases dominated by ",
      "animal contact and natural/environmental mechanisms."
    )
  )
}


# -----------------------------------------------------------------------------
# make_peterson_by_mech()
#
# Mechanism cost decomposition -- shows what drives total attributable burden.
# Most informative for a single state; run on sedd_combined for multi-state.
#
# Args:
#   df         : single state or sedd_combined
#   state      : state label for caption (e.g. "NY" or "All states")
#   year_range : string for caption
# -----------------------------------------------------------------------------
make_peterson_by_mech <- function(df, state = "NY",
                                  year_range = "2018-2022") {
  
  total_cost <- df %>%
    filter(flag_target == 1, !is.na(cost_peterson_attributable)) %>%
    pull(cost_peterson_attributable) %>%
    sum()
  
  tbl <- df %>%
    filter(flag_target == 1, !is.na(cost_peterson_attributable)) %>%
    group_by(Mechanism = mech_1) %>%
    summarise(
      `Cases` = n(),
      `Unit cost (2022$)` = paste0("$", formatC(
        round(mean(cost_peterson_attributable), 0),
        format = "d", big.mark = ",")),
      `Total attributable cost` = paste0("$", formatC(
        round(sum(cost_peterson_attributable), 0),
        format = "d", big.mark = ",")),
      `% of total burden` = paste0(
        round(sum(cost_peterson_attributable) / total_cost * 100, 1), "%"),
      .groups = "drop"
    ) %>%
    arrange(desc(as.numeric(gsub("[^0-9]", "",
                                 `Total attributable cost`))))
  
  make_flextable(
    tbl,
    caption = paste0(
      state, " HCUP SEDD ", year_range, ". ",
      "Mechanism cost decomposition using Peterson 2021 attributable costs. ",
      "Unit costs are fixed nationally by mechanism; variation in total burden ",
      "reflects both case volume and mechanism-specific unit cost. ",
      "Falls account for the largest share of attributable burden (32.4%) ",
      "despite moderate case volume, reflecting the high Peterson unit cost ",
      "for falls ($11,796 per case in 2022 dollars)."
    )
  )
}

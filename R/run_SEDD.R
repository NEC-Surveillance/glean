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
# run_SEDD.R
# HCUP AFF Injury Analysis -- Multi-State Pipeline (SEDD)
#
# Reads per-state "_cases" files (produced by Stage 1 / build_aff_files, or by
# your own pre-processing), derives analytic variables, costs, and severity,
# and writes per-state + combined analytic CSVs.
#
# Determination and sector come from the crosswalk (casedetermine) via the
# shared FlagMe.R (xwalk_* variables); there is no secondary occupational score.
#
# Summary-table generation is NOT part of this pipeline -- it lives in
# reporting/ (run separately). This script produces analytic datasets only.
#
# USAGE: run R with the working directory set to the repository root, create
#   config.R from config_template.R, then:  source(file.path("R", "run_SEDD.R"))
#   (To build _cases files from raw HCUP first, run R/run_stage1.R.)
#
# Pipeline developed by:
#   New York Center for Agricultural Medicine and Health (NYCAMH)
#   Northeast Center for Occupational Health and Safety (NEC)
#   Bassett Medical Center, Cooperstown, New York
#   CDC-NIOSH Grant No. 2U54OH007542
# =============================================================================

# (0) Load site configuration  (expects config.R, created from config_template.R)
if (!exists("CODE_DIR")) {
  if (file.exists("config.R")) source("config.R") else
    stop("config.R not found. Set the working directory to the repository root ",
         "and create config.R from config_template.R.")
}

# (1) Load pipeline scripts
source(file.path(CODE_DIR, "state_config_SEDD.R"))
source(file.path(CODE_DIR, "LoadMe.R"))
source(file.path(CODE_DIR, "FlagMe.R"))
source(file.path(CODE_DIR, "Make_ISS.R"))
source(file.path(CODE_DIR, "Compute_Costs.R"))
source(file.path(CODE_DIR, "Estimate_Costs.R"))
source(file.path(CODE_DIR, "Estimate_Costs_Peterson.R"))


# -----------------------------------------------------------------------------
# (2)  process_state() -- full pipeline for a single state
# -----------------------------------------------------------------------------
process_state <- function(state_abbr) {

  cfg <- STATE_CONFIG[[state_abbr]]

  message("\n", strrep("=", 50))
  message("Processing state: ", state_abbr)
  message(strrep("=", 50), "\n")

  # (1) Load
  sedd_all <- load_all_years(
    data_path   = cfg$data_path,
    years       = cfg$years,
    file_prefix = cfg$file_prefix,
    age_var     = cfg$age_var,
    age_type    = cfg$age_type
  )

  # (2) Flag -- attaches crosswalk determination + sector (xwalk_* variables)
  sedd_flagged <- flag_target_sectors(sedd_all, state = state_abbr)

  # (3) State label
  sedd_flagged <- sedd_flagged %>%
    mutate(STATE = state_abbr)

  # (4) Create analytic dataset
  sedd_analytic <- sedd_flagged %>%
    filter(AYEAR %in% YEARS) %>%
    add_encounter_type() %>%
    add_injury_classifications()

  # (4a) Sector-aware age grouping
  #   Agriculture : PCR-compatible 5-level (<=20, 21-40, 41-60, 61-80, 81+)
  #   Fishing     : coarser working-age grouping
  #   Forestry    : matches PCR forestry paper (<=30, 31-60, 61+)
  sedd_analytic <- sedd_analytic %>%
    mutate(
      age_group_ag = case_when(
        is.na(AGE_HARMONIZED) ~ NA_character_,
        AGE_HARMONIZED <= 20  ~ "20 or less",
        AGE_HARMONIZED <= 40  ~ "21-40",
        AGE_HARMONIZED <= 60  ~ "41-60",
        AGE_HARMONIZED <= 80  ~ "61-80",
        TRUE                  ~ "81+"
      ),
      age_group_ag = factor(age_group_ag,
                            levels = c("20 or less", "21-40", "41-60", "61-80", "81+")),

      age_group_fishing = case_when(
        is.na(AGE_HARMONIZED) ~ NA_character_,
        AGE_HARMONIZED <= 30  ~ "30 or less",
        AGE_HARMONIZED <= 60  ~ "31-60",
        TRUE                  ~ "61+"
      ),
      age_group_fishing = factor(age_group_fishing,
                                 levels = c("30 or less", "31-60", "61+")),

      age_group_forestry = case_when(
        is.na(AGE_HARMONIZED) ~ NA_character_,
        AGE_HARMONIZED <= 30  ~ "30 or less",
        AGE_HARMONIZED <= 60  ~ "31-60",
        TRUE                  ~ "61+"
      ),
      age_group_forestry = factor(age_group_forestry,
                                  levels = c("30 or less", "31-60", "61+")),

      # General age group -- PCR agriculture grouping, most broadly comparable
      age_group = age_group_ag
    )

  # (5) Costs -- only if charges available
  if (cfg$has_charges) {
    sedd_analytic <- sedd_analytic %>%
      adjust_inflation() %>%
      winsorize_charges() %>%
      compute_cost_metrics()
  } else {
    message("  No charge data for ", state_abbr, " -- skipping cost computation")
  }

  # (6) ISS
  dx_wide       <- sedd_analytic %>%
    filter(flag_target == 1) %>%
    prepare_dx_wide()
  iss_results   <- compute_iss(dx_wide)
  sedd_analytic <- merge_iss(sedd_analytic, iss_results)

  # (7) Summaries
  summarise_flags(sedd_analytic)
  if (cfg$has_charges) summarise_costs(sedd_analytic)
  summarise_iss(sedd_analytic)

  return(sedd_analytic)
}


# -----------------------------------------------------------------------------
# Run pipeline
# -----------------------------------------------------------------------------

# SEDD_STATES / SID_ONLY_STATES are defined in state_config_SEDD.R (states not
# flagged sid_only). Re-derive defensively in case the config did not.
if (!exists("SEDD_STATES"))
  SEDD_STATES <- names(Filter(function(s) !isTRUE(s$sid_only), STATE_CONFIG))
if (!exists("SID_ONLY_STATES"))
  SID_ONLY_STATES <- names(Filter(function(s) isTRUE(s$sid_only), STATE_CONFIG))

sedd_results <- setNames(vector("list", length(SEDD_STATES)), SEDD_STATES)

for (state in SEDD_STATES) {
  cfg <- STATE_CONFIG[[state]]

  # ME-specific pre-processing (wide-format charge files -> long)
  if (state == "ME") {
    me_sas_check <- list.files(cfg$data_path, pattern = "chgs_cases\\.sas7bdat$")
    if (length(me_sas_check) > 0) {
      message("ME SAS charge files found -- running preprocessing...")
      source(file.path(CODE_DIR, "preprocess_me.R"))
      preprocess_me_charges(data_path = cfg$data_path, years = cfg$years,
                            file_prefix = cfg$file_prefix)
      message("ME preprocessing complete.")
    } else {
      message("ME charge files already preprocessed -- skipping.")
    }
  }

  sedd_results[[state]] <- tryCatch(
    process_state(state),
    error = function(e) {
      message("  !! ERROR processing SEDD state ", state, ": ", conditionMessage(e))
      NULL
    }
  )
  assign(paste0("sedd_", tolower(state)), sedd_results[[state]])
}

message("\nAll SEDD states processed.")
message("SID-only states (", paste(SID_ONLY_STATES, collapse = ", "),
        ") handled by the SID pipeline.")

# =============================================================
# Cost estimation -- NY log-linear model (optional) + Peterson
# =============================================================
cost_model <- NULL
if (RUN_COST_MODEL) {
  if (is.null(sedd_ny)) {
    warning("RUN_COST_MODEL is TRUE but NY did not process -- skipping cost model.")
  } else {
    cost_model <- build_cost_model(sedd_ny)
    validate_cost_model(cost_model)
    summarise_cost_model(cost_model)
  }
}

Peterson_costs <- get_peterson_costs()

for (state in SEDD_STATES) {
  nm  <- paste0("sedd_", tolower(state))
  obj <- get(nm)
  if (is.null(obj)) next
  if (!is.null(cost_model)) obj <- estimate_costs(obj, cost_model)
  obj <- estimate_costs_peterson(obj, Peterson_costs)
  assign(nm, obj)
  sedd_results[[state]] <- obj
}

# =============================================================
# Combine data files
# =============================================================
sedd_combined <- bind_rows(Filter(Negate(is.null), sedd_results)) %>%
  mutate(
    STATE      = factor(STATE, levels = SEDD_STATES),
    age_source = case_when(STATE == "ME" ~ "Grouped (HCUP midpoints)",
                           TRUE          ~ "Continuous (years)")
  )

message("Combined dataset: ", nrow(sedd_combined), " total records")
write_csv(sedd_combined, file.path(Output_path, "HCUP_AllStates_sedd_FULL.csv"))

sedd_combined %>%
  group_by(STATE) %>%
  summarise(
    n_total       = n(),
    n_target      = sum(flag_target == 1,       na.rm = TRUE),
    has_charges   = any(!is.na(TOTCHG_2022) & TOTCHG_2022 > 0),
    age_type      = first(age_source),
    n_confirmed   = sum(xwalk_confirmed == 1,   na.rm = TRUE),
    n_suspected   = sum(xwalk_suspected == 1,   na.rm = TRUE),
    mean_age      = round(mean(AGE_HARMONIZED,  na.rm = TRUE), 1),
    pct_ag        = round(mean(xwalk_ag == 1,       na.rm = TRUE) * 100, 1),
    pct_fishing   = round(mean(xwalk_fishing == 1,  na.rm = TRUE) * 100, 1),
    pct_forestry  = round(mean(xwalk_forestry == 1, na.rm = TRUE) * 100, 1),
    .groups = "drop"
  ) %>%
  print()


# =============================================================
# CSV export -- variable selection
#   EXPORT_VARS (config.R) controls what is written:
#     "all" or NULL          -> every variable (~800 cols; a LOT)
#     "curated"              -> CURATED_VARS + full I10_DX* array (~120 cols)
#     c("KEY","STATE",...)   -> exactly those variables (via any_of)
# =============================================================

# Curated analytic set: the maintained variable list, plus the full I10_DX*
# array (added by pattern in .select_export_vars so Y99/Y92 etc. survive --
# this is what keeps the convergent-validity audit reproducible from disk).
CURATED_VARS <- c(
  # Identifiers
  "KEY", "STATE", "AYEAR", "AMONTH", "ZIP",

  # Demographics
  "AGE_HARMONIZED", "age_group", "age_group_ag",
  "age_group_fishing", "age_group_forestry",
  "FEMALE", "RACE", "HISPANIC", "ZIPINC_QRTL", "DISPUNIFORM",

  # Payer + record linkage
  "PAY1", "PAY1_X", "VisitLink", "DaysToEvent",

  # Sector + crosswalk determination (from casedetermine)
  "sector_label", "flag_target",
  "xwalk_ag", "xwalk_fishing", "xwalk_forestry",
  "xwalk_determination", "xwalk_confirmed", "xwalk_suspected", "xwalk_coded",
  "casedetermine",

  # Pediatric
  "flag_pediatric",

  # Matched crosswalk diagnosis codes
  "dx1", "dx2", "dx3",

  # Mechanism and intent
  "mech_1", "intent_1",

  # Injury severity
  "riss", "niss", "maxais",
  "mxaisbr_H", "mxaisbr_F", "mxaisbr_C",
  "mxaisbr_A", "mxaisbr_E", "mxaisbr_G",
  "PmortTQP", "PmortNIS",

  # Charges (2022 dollars) + components
  "TOTCHG_2022",
  "chg_ed_facility", "chg_lab", "chg_imaging",
  "chg_pharmacy", "chg_observation", "chg_other",
  "pct_chg_ed", "pct_chg_imaging",

  # Estimated costs
  "cost_peterson_attributable", "cost_source", "cost_for_analysis",
  "TOTCHG_estimated",

  # Encounter type
  "encounter_type",

  # OIICS crosswalk attributes (descriptive)
  "workeractivity", "location", "event", "source1", "source2",
  "source1_grouped", "event_grouped",

  # Injury classification (full I10_DX* array added by pattern below)
  "injury_bodyregion", "injury_nature", "injury_nature_grouped"
)

# Resolve EXPORT_VARS into a selected data frame.
.select_export_vars <- function(df) {
  mode <- if (exists("EXPORT_VARS")) EXPORT_VARS else "all"
  if (is.null(mode) || identical(mode, "all")) {
    df
  } else if (identical(mode, "curated")) {
    df %>% select(any_of(CURATED_VARS), matches("^I10_DX[0-9]+$"))
  } else if (is.character(mode)) {
    df %>% select(any_of(mode))
  } else {
    warning("EXPORT_VARS not recognized (", class(mode),
            ") -- exporting all variables.")
    df
  }
}

# =============================================================
# export_csv_files()
# Writes per-state and combined CSVs using the EXPORT_VARS selection.
# Default states = all processed SEDD states.
# =============================================================
export_csv_files <- function(states = SEDD_STATES, output_dir = Output_path) {

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  for (state_abbr in states) {
    sedd_obj <- get0(paste0("sedd_", tolower(state_abbr)))
    if (is.null(sedd_obj)) {
      message("  (", state_abbr, " did not process -- skipping export)")
      next
    }
    out      <- .select_export_vars(sedd_obj)
    out_path <- file.path(output_dir, paste0("HCUP_", state_abbr, "_sedd_Data.csv"))
    write_csv(out, out_path)
    message("Written: ", basename(out_path),
            " (", nrow(out), " rows, ", ncol(out), " cols)")
  }

  # Combined file
  if (exists("sedd_combined")) {
    out           <- .select_export_vars(sedd_combined)
    combined_path <- file.path(output_dir, "HCUP_AllStates_sedd_Data.csv")
    write_csv(out, combined_path)
    message("Written: ", basename(combined_path),
            " (", nrow(out), " rows, ", ncol(out), " cols)")
  }

  message("\nAll CSV exports written to: ", output_dir)
}

# =============================================================
# CSV export (optional)
# =============================================================
if (EXPORT_CSV) export_csv_files()

# -----------------------------------------------------------------------------
# Summary tables (determination, Peterson cost, etc.) are produced separately
# by the scripts in reporting/ (Make_Tables.R, make_peterson_tables.R), which
# operate on sedd_combined after this pipeline has run. See reporting/README.
#
# Site-specific post-run hooks (backup / sync) were removed for the public
# release. Add your own here if needed, e.g.:
#   if (file.exists(file.path(CODE_DIR, "site_backup.R")))
#     source(file.path(CODE_DIR, "site_backup.R"))
# -----------------------------------------------------------------------------

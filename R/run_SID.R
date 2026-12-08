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
# run_SID.R
# HCUP AFF Injury Analysis -- SID (Inpatient) Pipeline
#
# Processes State Inpatient Data (SID) for AFF occupational injury analysis.
# Parallel to run_SEDD.R (SEDD pipeline) but for inpatient data.
#
# States processed: every state in state_config_SID.R
#   NY, ME, MA, VT, NJ, MD -- SID alongside existing SEDD data
#   DE, WV, RI             -- SID only (no SEDD complement)
#
# Key differences from SEDD pipeline:
#   - Uses LoadMe_SID.R and state_config_SID.R
#   - TOTCHG read from the cases file directly (no revenue-code aggregation);
#     inflation-adjusted inline (same CPI series as Compute_Costs.R)
#   - Additional variables: LOS, DIED, ATYPE, HCUP_ED, TRAN_IN/OUT, DRG,
#     CMR comorbidity flags, encounter_class (ED_admitted vs Direct_admission)
#   - Determination and sector read from the crosswalk (casedetermine) via the
#     shared FlagMe.R (xwalk_* variables); no secondary occupational score
#
# USAGE: run R with the working directory set to the repository root, create
#   config.R from config_template.R, then:  source(file.path("R", "run_SID.R"))
#
# Pipeline developed by:
#   New York Center for Agricultural Medicine and Health (NYCAMH)
#   Northeast Center for Occupational Health and Safety (NEC)
#   Bassett Medical Center, Cooperstown, New York
#   CDC-NIOSH Grant No. 2U54OH007542
# =============================================================================

# -----------------------------------------------------------------------------
# (0) Configuration  (expects config.R, created from config_template.R)
# -----------------------------------------------------------------------------
if (!exists("CODE_DIR")) {
  if (file.exists("config.R")) source("config.R") else
    stop("config.R not found. Set the working directory to the repository root ",
         "and create config.R from config_template.R.")
}
library(readr)

# SID outputs go to a subfolder of the configured results directory
OUTPUT_DIR  <- file.path(OUTPUT_DIR, "SID/")
Output_path <- OUTPUT_DIR
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# -----------------------------------------------------------------------------
# (1) Load pipeline scripts
# -----------------------------------------------------------------------------
source(file.path(CODE_DIR, "state_config_SID.R"))        # SID state config
source(file.path(CODE_DIR, "LoadMe_SID.R"))              # SID load functions
source(file.path(CODE_DIR, "FlagMe.R"))                  # Determination + sector (shared)
source(file.path(CODE_DIR, "Make_ISS.R"))               # ISS computation (shared)
source(file.path(CODE_DIR, "Estimate_Costs_Peterson.R")) # Peterson costs (shared)
source(file.path(CODE_DIR, "OIICS_Lookups.R"))          # Lookup tables (shared)

# -----------------------------------------------------------------------------
# (2) process_sid_state() -- full SID pipeline for a single state
# -----------------------------------------------------------------------------
process_sid_state <- function(state_abbr) {

  cfg <- SID_STATE_CONFIG[[state_abbr]]

  message("\n", strrep("=", 50))
  message("Processing SID state: ", state_abbr)
  message(strrep("=", 50), "\n")

  # (1) Load all years
  sid_all <- load_all_sid_years(
    data_path     = cfg$data_path,
    years         = cfg$years,
    file_prefix   = cfg$file_prefix,
    age_var       = cfg$age_var,
    age_type      = cfg$age_type,
    charge_source = cfg$charge_source
  )

  if (is.null(sid_all)) {
    message("No data loaded for ", state_abbr, " -- skipping")
    return(NULL)
  }

  # Ensure dx2/dx3 exist -- some states may not have them
  if (!"dx2" %in% names(sid_all)) sid_all$dx2 <- NA_character_
  if (!"dx3" %in% names(sid_all)) sid_all$dx3 <- NA_character_

  # (2) Flag AFF cases -- attaches crosswalk determination + sector (xwalk_*)
  sid_flagged <- flag_target_sectors(sid_all, state = state_abbr)

  # (3) State identifier
  sid_flagged <- sid_flagged %>%
    mutate(STATE = state_abbr)

  # (4) Analytic dataset
  #   No AYEAR filter (years already set in config).
  #   No add_encounter_type() -- SID uses ATYPE, not the ICD 7th character.
  sid_analytic <- sid_flagged %>%
    add_injury_classifications()

  # (5) Inflation-adjust TOTCHG if charges available
  #     CPI series matches get_cpi_multipliers() in Compute_Costs.R
  #     (BLS CUUR0000SAM2, 2022 base).
  if (cfg$has_charges) {
    sid_analytic <- sid_analytic %>%
      mutate(
        cpi_multiplier = case_when(
          AYEAR == 2018 ~ 1.154,
          AYEAR == 2019 ~ 1.115,
          AYEAR == 2020 ~ 1.062,
          AYEAR == 2021 ~ 1.043,
          AYEAR == 2022 ~ 1.000,
          TRUE          ~ NA_real_
        ),
        TOTCHG_2022 = if_else(
          !is.na(TOTCHG) & !is.na(cpi_multiplier),
          TOTCHG * cpi_multiplier, NA_real_
        )
      ) %>%
      select(-cpi_multiplier)
    message("  Charges inflation-adjusted to 2022 dollars")
  } else {
    sid_analytic <- sid_analytic %>% mutate(TOTCHG_2022 = NA_real_)
    message("  No charge data for ", state_abbr, " -- TOTCHG_2022 set to NA")
  }

  # (6) ISS -- before Peterson (provides mech_1)
  dx_wide      <- sid_analytic %>% filter(flag_target == 1) %>% prepare_dx_wide()
  iss_results  <- compute_iss(dx_wide)
  sid_analytic <- merge_iss(sid_analytic, iss_results)
  message("  ISS computed")

  # (7) Peterson attributable cost estimates
  peterson_costs <- get_peterson_costs()
  sid_analytic   <- estimate_costs_peterson(sid_analytic, peterson_costs)
  message("  Peterson attributable costs assigned")

  # (8) Diagnostic summary
  summarise_flags(sid_analytic, state = state_abbr)

  message("\n  SID summary for ", state_abbr, ":")
  message("    Total records:      ", nrow(sid_analytic))
  message("    flag_target == 1:   ", sum(sid_analytic$flag_target == 1, na.rm = TRUE))
  message("    ED-admitted:        ",
          sum(sid_analytic$encounter_class == "ED_admitted", na.rm = TRUE))
  message("    Direct admission:   ",
          sum(sid_analytic$encounter_class == "Direct_admission", na.rm = TRUE))
  message("    In-hospital deaths: ", sum(sid_analytic$DIED == 1, na.rm = TRUE))
  if (cfg$has_charges) {
    message("    Mean TOTCHG_2022: $",
            formatC(round(mean(sid_analytic$TOTCHG_2022, na.rm = TRUE), 0),
                    format = "d", big.mark = ","))
    message("    Median LOS: ", median(sid_analytic$LOS, na.rm = TRUE), " days")
  }

  return(sid_analytic)
}

# -----------------------------------------------------------------------------
# (3) Run pipeline for all SID states -- fault-tolerant
# -----------------------------------------------------------------------------
SID_STATES_RUN <- names(SID_STATE_CONFIG)

sid_results <- setNames(vector("list", length(SID_STATES_RUN)), SID_STATES_RUN)
for (state in SID_STATES_RUN) {
  sid_results[[state]] <- tryCatch(
    process_sid_state(state),
    error = function(e) {
      message("  !! ERROR processing SID state ", state, ": ", conditionMessage(e))
      NULL
    }
  )
}

# Per-state objects for interactive inspection
for (state in SID_STATES_RUN)
  assign(paste0("sid_", tolower(state)), sid_results[[state]])

# -----------------------------------------------------------------------------
# (4) Combine the states that succeeded
# -----------------------------------------------------------------------------
ok <- Filter(Negate(is.null), sid_results)
if (length(ok) == 0L) stop("No SID states processed successfully.")

sid_combined <- bind_rows(ok) %>%
  mutate(
    STATE      = factor(STATE, levels = SID_STATES_RUN),
    age_source = case_when(STATE == "ME" ~ "Grouped (HCUP midpoints)",
                           TRUE          ~ "Continuous (years)"),
    data_type  = "SID"
  )

message("Combined SID dataset: ", nrow(sid_combined), " total records")

# Per-state determination summary (confirmed/suspected)
cat("\n=== SID case determination by state ===\n")
sid_combined %>%
  group_by(STATE) %>%
  summarise(
    n_total     = n(),
    n_target    = sum(flag_target == 1,     na.rm = TRUE),
    confirmed   = sum(xwalk_confirmed == 1, na.rm = TRUE),
    suspected   = sum(xwalk_suspected == 1, na.rm = TRUE),
    ed_admitted = sum(encounter_class == "ED_admitted", na.rm = TRUE),
    deaths      = sum(DIED == 1, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

# -----------------------------------------------------------------------------
# (5) CSV export -- variable selection
#   EXPORT_VARS (config.R) controls what is written:
#     "all" or NULL        -> every variable (a LOT)
#     "curated"            -> CURATED_VARS + full I10_DX* array
#     c("KEY","STATE",...) -> exactly those variables (via any_of)
# -----------------------------------------------------------------------------

# Curated SID analytic set: analytic vars + SID inpatient variables, plus the
# full I10_DX* array (added by pattern so Y99/Y92 survive for the convergent-
# validity audit). SEDD-only charge components are absent here; any_of() drops
# any variable not present for a given state.
CURATED_VARS <- c(
  # Identifiers
  "KEY", "STATE", "AYEAR", "AMONTH",

  # Demographics
  "AGE_HARMONIZED", "age_group", "age_group_ag",
  "age_group_fishing", "age_group_forestry",
  "FEMALE", "ZIPINC_QRTL",

  # Payer + record linkage
  "PAY1", "PAY1_X", "VisitLink", "DaysToEvent",

  # SID-specific clinical variables
  "LOS", "DIED", "ATYPE", "ATYPE_label",
  "HCUP_ED", "encounter_class",
  "TRAN_IN", "TRAN_OUT", "transfer_in",
  "DISPUNIFORM", "DRG",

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

  # HCUP injury flags (dx_pr, 2019-2022)
  "I10_INJURY", "I10_INJURY_FALL", "I10_INJURY_MACHINERY",
  "I10_INJURY_MVT", "I10_INJURY_STRUCK", "I10_INJURY_CUT",
  "I10_INJURY_NATURE", "I10_INJURY_OVEREXERTION",
  "I10_INTENT_UNINTENTIONAL", "I10_INTENT_ASSAULT",
  "I10_MULTINJURY",

  # Comorbidity flags (dx_pr, 2020-2022)
  "CMR_CHF", "CMR_DIAB_CX", "CMR_DIAB_UNCX",
  "CMR_HTN_CX", "CMR_HTN_UNCX", "CMR_LUNG_CHRONIC",
  "CMR_OBESE", "CMR_ALCOHOL", "CMR_DRUG_ABUSE",

  # Injury severity
  "riss", "niss", "maxais",
  "mxaisbr_H", "mxaisbr_F", "mxaisbr_C",
  "mxaisbr_A", "mxaisbr_E", "mxaisbr_G",
  "PmortTQP", "PmortNIS",

  # Charges and costs
  "TOTCHG_2022",
  "cost_peterson_attributable", "cost_source",

  # OIICS crosswalk attributes (descriptive)
  "workeractivity", "location", "event", "source1", "source2",
  "source1_grouped", "event_grouped",

  # Injury classification (full I10_DX* array added by pattern)
  "injury_bodyregion", "injury_nature", "injury_nature_grouped"
)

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

# Full combined (all columns) -- always written
write_csv(sid_combined, file.path(Output_path, "HCUP_AllStates_sid_FULL.csv"))

# Selected exports (per-state + combined), gated by EXPORT_CSV
if (EXPORT_CSV) {
  out <- .select_export_vars(sid_combined)
  write_csv(out, file.path(Output_path, "HCUP_AllStates_sid_Data.csv"))
  message("Combined SID CSV written: HCUP_AllStates_sid_Data.csv (",
          nrow(out), " rows, ", ncol(out), " cols)")

  for (state_abbr in SID_STATES_RUN) {
    obj <- get0(paste0("sid_", tolower(state_abbr)))
    if (is.null(obj)) next
    out <- .select_export_vars(obj)
    write_csv(out, file.path(Output_path, paste0("HCUP_", state_abbr, "_sid_Data.csv")))
    message("Written: HCUP_", state_abbr, "_sid_Data.csv (",
            nrow(out), " rows, ", ncol(out), " cols)")
  }
}

# -----------------------------------------------------------------------------
# (6) Workspace checkpoint (optional; full workspace, can be large)
# -----------------------------------------------------------------------------
save.image(file.path(Output_path,
                     paste0("sid_pipeline_checkpoint_",
                            format(Sys.Date(), "%Y%m%d"), ".RData")))
message("Workspace checkpoint saved.")

# -----------------------------------------------------------------------------
# Site-specific post-run hooks (backup / sync) were removed for the public
# release. Add your own here if needed, e.g.:
#   if (file.exists(file.path(CODE_DIR, "site_backup.R")))
#     source(file.path(CODE_DIR, "site_backup.R"))
# -----------------------------------------------------------------------------

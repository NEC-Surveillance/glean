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
# load_raw.R  --  Raw-mode loader
#   Stage 0 (read HCUP ASCII) -> Stage 1 (crosswalk pre-filter) -> charges +
#   dx_pr joins, per state-year. Produces, straight from the raw .asc files,
#   the AFF-case dataset the pipeline previously read from pre-processed
#   "_cases" SAS files -- so process_state() can run unchanged after this.
#
# Requires (sourced by Master before this file):
#   load_hcup_ascii.R        -> read_hcup_asc()
#   stage1_apply_crosswalk.R -> extract_aff_cases()
#   LoadMe.R                 -> deduplicate_cases(), harmonize_age()
#
# cfg is a list with:
#   RAW_DATA_ROOT  parent dir holding per-state folders of raw HCUP files
#   LOADPROG_DIR   dir holding the HCUP SAS load programs (layout specs)
#   SINGLE_XWALK   full path to the SingleICD10-OIICS3 crosswalk CSV
#   MULTIPLE_XWALK full path to the MultipleICD10-OIICS3 crosswalk CSV
#   age_var, age_type   (from state_config, e.g. "AGE","continuous")
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(stringr) })

# ---- path resolvers ---------------------------------------------------------
# HCUP packaging seen on the server:
#   <RAW_DATA_ROOT>/<ST>/<ST>_<STREAM>C_<year>_<TYPE>/<ST>_<STREAM>_<year>_<TYPE>.asc
# The enclosing folder carries the extra "C" (SEDDC/SIDC); the .asc inside and
# the matching .sas load program do not. Matching is case-insensitive so the
# lowercase 2021 files resolve too.

.hcup_asc_path <- function(raw_root, state, stream, year, type) {
  state_dir <- file.path(raw_root, state)
  if (!dir.exists(state_dir)) return(NA_character_)
  fld <- list.files(state_dir,
                    pattern = sprintf("^%s_%sC_%d_%s$", state, stream, year, type),
                    ignore.case = TRUE, full.names = TRUE)
  fld <- fld[dir.exists(fld)]
  if (!length(fld)) return(NA_character_)
  asc <- list.files(fld[1], pattern = "\\.asc$", ignore.case = TRUE,
                    full.names = TRUE)
  if (!length(asc)) NA_character_ else asc[1]
}

.hcup_sas_path <- function(loadprog_dir, state, stream, year, type) {
  f <- list.files(loadprog_dir,
                  pattern = sprintf("^%s_%s_%d_%s\\.sas$", state, stream, year, type),
                  ignore.case = TRUE, full.names = TRUE)
  if (!length(f)) NA_character_ else f[1]
}

# Default CORE columns the pipeline uses (everything else in the ~1,100-column
# CORE is skipped at parse time for speed). All I10_* columns are always kept
# (diagnoses, procedures, injury flags), plus these demographics / encounter
# fields. Extend via cfg$core_keep if your analysis needs more.
.CORE_KEEP_DEFAULT <- c(
  "KEY", "AYEAR", "AMONTH", "DQTR", "AGE", "AGEDAY", "AGEMONTH", "AGEGROUP",
  "FEMALE", "RACE", "HISPANIC", "ZIP", "ZIP3", "ZIPINC_QRTL", "PSTCO",
  "PAY1", "PAY2", "DISPUNIFORM", "AWEEKEND", "ATYPE", "HCUP_ED",
  "DIED", "LOS", "DRG", "MDC", "TRAN_IN", "TRAN_OUT",
  "PointOfOriginUB04", "VisitLink", "DaysToEvent",
  # Total charge from CORE -- the only charge source for total-only states
  # (MA/VT); for itemized states (NY/NJ/MD) attach_charges_raw overwrites it
  # with the line-item sum.
  "TOTCHG", "TOTCHG_X"
)

# ---- CORE -> AFF cases for one year (the proven backbone) --------------------

load_core_aff <- function(state, stream, year, cfg, n_max = Inf) {
  core_asc <- .hcup_asc_path(cfg$RAW_DATA_ROOT, state, stream, year, "CORE")
  core_sas <- .hcup_sas_path(cfg$LOADPROG_DIR,  state, stream, year, "CORE")
  if (is.na(core_asc)) stop("CORE .asc not found: ", state, " ", stream, " ", year)
  if (is.na(core_sas)) stop("CORE load program not found: ", state, " ", stream, " ", year)
  
  # Parse only the columns we use: all I10_* (dx/pr/injury) + the keep-set.
  core_vars <- parse_hcup_load_program(core_sas)$var
  keep <- union(grep("^I10_", core_vars, value = TRUE),
                intersect(c(.CORE_KEEP_DEFAULT, cfg$core_keep), core_vars))
  
  message("\n[", state, " ", stream, " ", year, "] Stage 0: read CORE ",
          basename(core_asc), " (", length(keep), " of ", length(core_vars), " cols)")
  core <- read_hcup_asc(core_asc, core_sas, keep = keep, n_max = n_max)
  
  message("[", state, " ", stream, " ", year, "] Stage 1: crosswalk pre-filter")
  res <- extract_aff_cases(core, single_path = cfg$SINGLE_XWALK,
                           multiple_path = cfg$MULTIPLE_XWALK, verbose = TRUE)
  cases <- res$cases
  if (!nrow(cases)) { message("  no AFF cases"); return(cases) }
  
  cases <- deduplicate_cases(cases)                       # defensive (LoadMe)
  cases <- harmonize_age(cases, age_var = cfg$age_var,    # LoadMe
                         age_type = cfg$age_type)
  cases$AYEAR <- as.integer(cases$AYEAR)
  cases
}

# ---- itemized charges for one year (mirrors LoadMe::load_chgs aggregation) ---
# First, helper functions follow below:

# Classify a CHGS load-program layout into one of three shapes.
.charge_format <- function(lay) {
  v <- lay$var
  if (all(c("REVCODE", "CHARGE") %in% v)) return("long")           # NY/NJ/MD
  has_chg   <- any(grepl("^CHG[0-9]+$",   v))
  has_revcd <- any(grepl("^REVCD[0-9]+$", v))
  if (has_chg && has_revcd) return("wide_revcd")                   # ME
  if (has_chg)              return("wide_totalonly")               # RI
  stop("Unrecognized CHGS layout: ", paste(v, collapse = ", "))
}

# Wide-with-revenue-codes (ME): pivot CHG_i / REVCD_i -> long KEY/REVCODE/CHARGE,
# pairing by trailing integer so file order doesn't matter.
.pivot_wide_charges <- function(chg_asc, chg_sas, lay) {
  chg_cols   <- grep("^CHG[0-9]+$",   lay$var, value = TRUE)
  revcd_cols <- grep("^REVCD[0-9]+$", lay$var, value = TRUE)
  chg_cols   <- chg_cols[  order(as.integer(sub("\\D+", "", chg_cols)))]
  revcd_cols <- revcd_cols[order(as.integer(sub("\\D+", "", revcd_cols)))]
  n <- min(length(chg_cols), length(revcd_cols))
  chg_cols <- chg_cols[seq_len(n)]; revcd_cols <- revcd_cols[seq_len(n)]
  
  w  <- read_hcup_asc(chg_asc, chg_sas, keep = c("KEY", chg_cols, revcd_cols))
  rv <- as.vector(as.matrix(w[, revcd_cols, drop = FALSE]))
  # revenue codes need to be 4-char strings w/ leading zeros to match the
  # grepl("^045", ...) buckets; zero-pad when they arrive numeric.
  if (is.numeric(rv)) rv <- ifelse(is.na(rv), NA_character_,
                                   formatC(as.integer(rv), width = 4, flag = "0"))
  tibble(
    KEY     = rep(w$KEY, times = n),
    REVCODE = as.character(rv),
    CHARGE  = as.vector(as.matrix(w[, chg_cols, drop = FALSE]))
  ) %>% filter(!is.na(CHARGE) & CHARGE != 0)
}

# Now charges for one year:
attach_charges_raw <- function(cases, state, stream, year, cfg) {
  chg_asc <- .hcup_asc_path(cfg$RAW_DATA_ROOT, state, stream, year, "CHGS")
  chg_sas <- .hcup_sas_path(cfg$LOADPROG_DIR,  state, stream, year, "CHGS")
  if (is.na(chg_asc) || is.na(chg_sas)) {
    message("  No CHGS file for ", state, " ", year, " -- skipping charges")
    return(cases)
  }
  message("  Stage 0: read CHGS ", basename(chg_asc))
  
  lay <- parse_hcup_load_program(chg_sas)
  fmt <- .charge_format(lay)
  message("  CHGS format: ", fmt)
  
  ## ---- total-only wide (RI): no revenue codes, sum the line charges ----
  
  if (fmt == "wide_totalonly") {
    chg_cols <- grep("^CHG[0-9]+$", lay$var, value = TRUE)
    w <- read_hcup_asc(chg_asc, chg_sas, keep = c("KEY", chg_cols)) %>%
      filter(KEY %in% cases$KEY)
    if (!nrow(w)) { message("  no charge lines for AFF cases"); return(cases) }
    m <- as.matrix(w[, chg_cols, drop = FALSE])
    agg <- tibble(
      KEY             = w$KEY,
      TOTCHG          = rowSums(m, na.rm = TRUE),
      n_charge_lines  = rowSums(!is.na(m) & m != 0),
      chg_ed_facility = NA_real_, chg_lab         = NA_real_,
      chg_imaging     = NA_real_, chg_pharmacy    = NA_real_,
      chg_observation = NA_real_, chg_other       = NA_real_)
    return(cases %>% select(-any_of(c("TOTCHG", "TOTCHG_X"))) %>%
             left_join(agg, by = "KEY"))
  }
  
  ## ---- long (NY) or wide-with-revcodes (ME): one long KEY/REVCODE/CHARGE frame ----
  chg <- if (fmt == "long") {
    read_hcup_asc(chg_asc, chg_sas, keep = c("KEY", "REVCODE", "CHARGE"))
  } else {
    .pivot_wide_charges(chg_asc, chg_sas, lay)        # ME
  }
  chg <- chg %>% filter(KEY %in% cases$KEY)            # AFF only, for speed
  if (!nrow(chg)) { message("  no charge lines for AFF cases"); return(cases) }
  
  agg <- chg %>%
    mutate(revcode_cat = case_when(
      grepl("^045", REVCODE)                     ~ "chg_ed_facility",
      grepl("^030|^031", REVCODE)                ~ "chg_lab",
      grepl("^032|^034|^035|^040|^061", REVCODE) ~ "chg_imaging",
      grepl("^025|^026|^027", REVCODE)           ~ "chg_pharmacy",
      grepl("^0762", REVCODE)                    ~ "chg_observation",
      TRUE                                       ~ "chg_other")) %>%
    group_by(KEY) %>%
    summarise(
      TOTCHG          = sum(CHARGE, na.rm = TRUE),
      n_charge_lines  = n(),
      chg_ed_facility = sum(CHARGE[revcode_cat == "chg_ed_facility"], na.rm = TRUE),
      chg_lab         = sum(CHARGE[revcode_cat == "chg_lab"],         na.rm = TRUE),
      chg_imaging     = sum(CHARGE[revcode_cat == "chg_imaging"],     na.rm = TRUE),
      chg_pharmacy    = sum(CHARGE[revcode_cat == "chg_pharmacy"],    na.rm = TRUE),
      chg_observation = sum(CHARGE[revcode_cat == "chg_observation"], na.rm = TRUE),
      chg_other       = sum(CHARGE[revcode_cat == "chg_other"],       na.rm = TRUE),
      .groups = "drop")
  
  cases %>% select(-any_of(c("TOTCHG", "TOTCHG_X"))) %>% left_join(agg, by = "KEY")
}

# Finds and attaches diagnosis and procedure groups
attach_dxpr_raw <- function(cases, state, stream, year, cfg) {
  dx_asc <- .hcup_asc_path(cfg$RAW_DATA_ROOT, state, stream, year, "DX_PR_GRPS")
  dx_sas <- .hcup_sas_path(cfg$LOADPROG_DIR,  state, stream, year, "DX_PR_GRPS")
  if (is.na(dx_asc) || is.na(dx_sas)) {
    message("  No DX_PR_GRPS for ", state, " ", year, " (expected for 2018)")
    return(cases)
  }
  message("  Stage 0: read DX_PR_GRPS ", basename(dx_asc))
  dx <- read_hcup_asc(dx_asc, dx_sas) %>% filter(KEY %in% cases$KEY)
  new_cols <- setdiff(names(dx), names(cases))
  if (!length(new_cols)) return(cases)
  cases %>% left_join(dx %>% select(KEY, all_of(new_cols)), by = "KEY")
}


# ---- one state-year, end to end ---------------------------------------------
load_year_raw <- function(state, stream, year, cfg, n_max = Inf) {
  cases <- load_core_aff(state, stream, year, cfg, n_max = n_max)
  if (!nrow(cases)) return(cases)
  cases <- attach_charges_raw(cases, state, stream, year, cfg)
  cases <- attach_dxpr_raw(cases, state, stream, year, cfg)
  cases$STATE <- state
  cases
}


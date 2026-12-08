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
# stage1_apply_crosswalk.R
#
# Stage 1 of the HCUP AFF injury pipeline: apply the ICD-10-CM -> OIICS
# crosswalk to a raw HCUP SEDD/SID core file and extract the subset of
# records that match an AFF (agriculture / forestry / fishing) code or
# code-combination, re-attaching the full HCUP record for each match.
#
# This is an R port of N. Krupa's SAS data steps
# ("HCUP-SAS_datasteps_to_AFF_dataset"). It reproduces the SAS logic
# exactly, with two defensive additions (see NOTE 1 and NOTE 2 below):
#   - combinations present on a visit but absent from the Multiple
#     crosswalk are RETURNED (as `unmatched_combos`) instead of silently
#     dropped;
#   - visits with more than three matching codes are FLAGGED.
#
# Dependencies: data.table (for memory-safe reads of large state files).
# =============================================================================

suppressPackageStartupMessages(library(data.table))

# -----------------------------------------------------------------------------
# Column layouts, taken verbatim from the SAS `input` statements.
# Nicole's SAS reads both CSVs positionally (firstobs=2 skips a header row),
# so we read positionally too and assign these names. If a future crosswalk
# file changes column order, change it here in one place.
# -----------------------------------------------------------------------------
.SINGLE_COLS <- c("id", "dx", "dxdescrip", "casedetermine", "nature",
                  "bodypart", "source1", "source2", "event", "location",
                  "workeractivity", "notes")

.MULTIPLE_COLS <- c("id", "casedetermine", "event", "source1", "source2",
                    "location", "workeractivity", "dx1", "dx2", "dx3", "dx4")

# OIICS attribute columns carried onto each matched visit.
.ATTR_COLS <- c("casedetermine", "nature", "bodypart", "source1", "source2",
                "event", "location", "workeractivity")

# -----------------------------------------------------------------------------
# Helper functions
# -----------------------------------------------------------------------------

# Trim and upcase an ICD code; SAS compares to blank (' '), so empty -> "".
.clean_code <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x[is.na(x)] <- ""
  x
}

# Read the single-code crosswalk (one ICD code per row).
.read_single_crosswalk <- function(path) {
  dt <- fread(path, header = FALSE, skip = 1L, colClasses = "character",
              sep = ",", quote = "\"", strip.white = TRUE,
              showProgress = FALSE)
  if (ncol(dt) != length(.SINGLE_COLS)) {
    warning(sprintf(
      "Single crosswalk has %d columns; SAS spec expects %d. Reading the first %d and ignoring the rest.",
      ncol(dt), length(.SINGLE_COLS), length(.SINGLE_COLS)))
    dt <- dt[, seq_len(min(ncol(dt), length(.SINGLE_COLS))), with = FALSE]
  }
  setnames(dt, names(dt), .SINGLE_COLS[seq_len(ncol(dt))])
  dt[, dx := .clean_code(dx)]
  dt <- dt[dx != ""]
  unique(dt, by = "dx")                 # one attribute row per code
}


# Read the multiple-code crosswalk and canonicalize each combination so its
# codes are in ascending order (mirrors the SAS transpose/sort/transpose).

.read_multiple_crosswalk <- function(path) {
  dt <- fread(path, header = FALSE, skip = 1L, colClasses = "character",
              sep = ",", quote = "\"", strip.white = TRUE,
              showProgress = FALSE)
  if (ncol(dt) != length(.MULTIPLE_COLS)) {
    warning(sprintf(
      "Multiple crosswalk has %d columns; SAS spec expects %d.",
      ncol(dt), length(.MULTIPLE_COLS)))
  }
  setnames(dt, names(dt), .MULTIPLE_COLS[seq_len(ncol(dt))])
  for (v in c("dx1", "dx2", "dx3", "dx4")) dt[[v]] <- .clean_code(dt[[v]])
  
  # SAS: "if dx4 ne ' ' then delete" -- drop any 4-code combination.
  dt <- dt[dx4 == ""]
  dt[, dx4 := NULL]
  
  # Sort the (dx1,dx2,dx3) of each combination into ascending order.
  sorted <- t(apply(dt[, .(dx1, dx2, dx3)], 1L, .sort_codes3))
  dt[, c("dx1", "dx2", "dx3") := list(sorted[, 1], sorted[, 2], sorted[, 3])]
  dt[]
}

# Sort up to three codes ascending, blanks last, padded back to length 3.
# Radix/byte order on uppercase-alphanumeric ASCII matches SAS's sort order.
.sort_codes3 <- function(codes) {
  codes <- codes[codes != "" & !is.na(codes)]
  codes <- sort(codes, method = "radix")
  length(codes) <- 3L                    # pad with NA
  codes[is.na(codes)] <- ""
  codes
}

# -----------------------------------------------------------------------------
# Main entry point
# -----------------------------------------------------------------------------
#
# core        : a data.frame/data.table, OR a file path to a HCUP core file.
# single_path : path to the single-code crosswalk CSV.
# multiple_path: path to the multiple-code crosswalk CSV.
# key_var     : the record-identifier column in the core file (default "KEY").
# dx_vars     : explicit vector of diagnosis column names. If NULL, they are
#               discovered by `dx_pattern` -- this is what makes the function
#               work across states whose DX field counts differ.
# dx_pattern  : regex identifying diagnosis columns when dx_vars is NULL.
#
# Returns a list:
#   cases            : the AFF subset of the core, with OIICS attributes.
#   unmatched_combos : multi-code visits whose combination was not in the
#                      Multiple crosswalk (should be empty; see NOTE 1).
#   over3_keys       : keys with >3 matching codes (see NOTE 2).
#   n                : named counts for logging.
# -----------------------------------------------------------------------------
extract_aff_cases <- function(core,
                              single_path,
                              multiple_path,
                              key_var    = "KEY",
                              dx_vars    = NULL,
                              dx_pattern = "^(I10_DX_Visit_Reason[0-9]+|I10_DX[0-9]+)$",
                              verbose    = TRUE) {
  
  single   <- .read_single_crosswalk(single_path)
  multiple <- .read_multiple_crosswalk(multiple_path)
  
  core_is_path <- is.character(core) && length(core) == 1L
  
  # --- Identify the diagnosis columns -------------------------------------
  header_names <- if (core_is_path) {
    names(fread(core, nrows = 0L, showProgress = FALSE))
  } else {
    names(core)
  }
  if (is.null(dx_vars)) {
    dx_vars <- grep(dx_pattern, header_names, value = TRUE)
  }
  if (!length(dx_vars)) stop("No diagnosis columns found (check dx_pattern/dx_vars).")
  if (!key_var %in% header_names) stop(sprintf("key_var '%s' not in core.", key_var))
  
  # --- Read only key + dx columns for the matching pass (memory-safe) -----
  dx_slice <- if (core_is_path) {
    fread(core, select = c(key_var, dx_vars), colClasses = "character",
          showProgress = FALSE)
  } else {
    as.data.table(core)[, c(key_var, dx_vars), with = FALSE]
  }
  setnames(dx_slice, key_var, "KEY")
  
  # --- Step 1: wide -> long, drop blanks, dedup (key, dx) -----------------
  long <- melt(dx_slice, id.vars = "KEY", measure.vars = dx_vars,
               value.name = "dx", variable.name = "src", variable.factor = FALSE)
  long[, dx := .clean_code(dx)]
  long <- long[dx != ""]
  long <- unique(long, by = c("KEY", "dx"))
  
  # --- Step 2/3: inner join with single crosswalk ("farm") ----------------
  farm <- merge(long[, .(KEY, dx)], single, by = "dx")   # keeps matches only
  if (!nrow(farm)) {
    if (verbose) message("No AFF-matching codes found in this file.")
    return(list(cases = data.table(), unmatched_combos = data.table(),
                over3_keys = character(0),
                n = c(records = nrow(dx_slice), matched_codes = 0L,
                      singles = 0L, multi_keys = 0L, cases = 0L)))
  }
  
  # --- Count matches per key ----------------------------------------------
  farm[, n_match := .N, by = KEY]
  single_keys <- farm[n_match == 1L]
  multi_keys  <- farm[n_match >= 2L]
  
  over3 <- unique(farm[n_match > 3L, KEY])   # NOTE 2: assumption check
  
  # --- Singles: carry single-code attributes, name the code dx1 -----------
  singles <- single_keys[, c("KEY", "dx", .ATTR_COLS), with = FALSE]
  setnames(singles, "dx", "dx1")
  singles[, c("dx2", "dx3") := ""]
  
  # --- Multi: build sorted (dx1,dx2,dx3) per key, match Multiple crosswalk -
  all_multi <- data.table()
  unmatched <- data.table()
  if (nrow(multi_keys)) {
    combo <- multi_keys[, {
      s <- .sort_codes3(dx)
      .(dx1 = s[1], dx2 = s[2], dx3 = s[3])
    }, by = KEY]
    
    matched <- merge(combo, multiple, by = c("dx1", "dx2", "dx3"),
                     all.x = TRUE)
    hit  <- matched[!is.na(casedetermine)]
    miss <- matched[is.na(casedetermine), .(KEY, dx1, dx2, dx3)]
    
    # multiple crosswalk lacks nature/bodypart -> fill NA to align columns
    hit[, c("nature", "bodypart") := NA_character_]
    all_multi <- hit[, c("KEY", "dx1", "dx2", "dx3", .ATTR_COLS), with = FALSE]
    unmatched <- miss
  }
  
  # --- Union singles + multi, then join back to full core -----------------
  cases_attr <- rbindlist(list(singles, all_multi), use.names = TRUE, fill = TRUE)
  
  core_full <- if (core_is_path) {
    fread(core, colClasses = list(character = key_var), showProgress = FALSE)
  } else {
    as.data.table(core)
  }
  setnames(core_full, key_var, "KEY", skip_absent = TRUE)
  core_full[, KEY := as.character(KEY)]
  
  cases <- merge(cases_attr, core_full, by = "KEY", all.x = TRUE)
  setnames(cases, "KEY", key_var)        # restore caller's key name
  
  # --- Report --------------------------------------------------------------
  n <- c(records       = nrow(dx_slice),
         matched_codes = nrow(farm),
         singles       = nrow(singles),
         multi_keys    = uniqueN(multi_keys$KEY),
         cases         = nrow(cases))
  if (verbose) {
    message(sprintf("Stage 1: %s records -> %s AFF cases (%s single-code, %s multi-code).",
                    n["records"], n["cases"], n["singles"], n["multi_keys"]))
    if (nrow(unmatched))
      warning(sprintf("NOTE 1: %d multi-code visit(s) had a combination NOT in the Multiple crosswalk; returned in `unmatched_combos` (SAS would drop these silently).", nrow(unmatched)))
    if (length(over3))
      warning(sprintf("NOTE 2: %d visit(s) had >3 matching codes; the match uses only the 3 lowest codes. Keys in `over3_keys`.", length(over3)))
  }
  
  list(cases = cases, unmatched_combos = unmatched, over3_keys = over3, n = n)
}

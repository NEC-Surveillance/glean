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
# example/make_example_data.R
# Generate a SYNTHETIC raw HCUP-style CORE file + matching SAS load program,
# so the pipeline can be demonstrated end-to-end with no restricted data.
#
# EVERYTHING THIS SCRIPT WRITES IS FABRICATED. The records are invented; the
# only real content is a handful of ICD-10-CM codes chosen so that the OIICS
# crosswalk produces matches of each sector/determination. No HCUP data, and
# no HCUP SAS load program, is redistributed -- this generates its own.
#
# It writes, under a temporary root, the exact folder layout the raw loader
# expects (see R/load_raw.R):
#   <raw_root>/<ST>/<ST>_<STREAM>C_<year>_CORE/<ST>_<STREAM>_<year>_CORE.asc
#   <loadprog_dir>/<ST>_<STREAM>_<year>_CORE.sas
# =============================================================================

# Fixed-width CORE layout (start column, width, type). Mirrors how HCUP packs
# a CORE file; the companion .sas load program below declares the same layout.
.EX_LAYOUT <- list(
  list(var = "KEY",     start =  1, width = 15, type = "chr"),
  list(var = "AYEAR",   start = 16, width =  4, type = "num"),
  list(var = "AMONTH",  start = 20, width =  2, type = "num"),
  list(var = "AGE",     start = 22, width =  3, type = "num"),
  list(var = "FEMALE",  start = 25, width =  2, type = "num"),
  list(var = "RACE",    start = 27, width =  2, type = "num"),
  list(var = "I10_DX1", start = 29, width =  7, type = "chr"),
  list(var = "I10_DX2", start = 36, width =  7, type = "chr"),
  list(var = "I10_DX3", start = 43, width =  7, type = "chr"),
  list(var = "I10_DX4", start = 50, width =  7, type = "chr")
)

# One synthetic record -> a fixed-width line matching .EX_LAYOUT.
.ex_pack <- function(rec) {
  pieces <- vapply(.EX_LAYOUT, function(col) {
    v <- rec[[col$var]]
    if (is.na(v) || is.null(v)) v <- ""
    v <- as.character(v)
    if (col$type == "chr") {           # left-justified text
      formatC(v, width = -col$width, flag = "-")
    } else {                            # right-justified number
      formatC(v, width = col$width)
    }
  }, character(1))
  substr(paste0(pieces, collapse = ""), 1, 56)
}

# The SAS load program -- used ONLY as a layout spec (no SAS is ever run).
.ex_load_program <- function() {
  input <- vapply(.EX_LAYOUT, function(col) {
    fmt <- if (col$type == "chr") paste0("$CHAR", col$width, ".")
    else                      paste0(col$width, ".")
    sprintf("  @%-5d %-10s %s", col$start, col$var, fmt)
  }, character(1))
  c("/* SYNTHETIC HCUP-style load program -- layout spec only, not real HCUP */",
    "DATA EX.CORE;",
    "INFILE EXCORE LRECL=56 FIRSTOBS=3;",
    "INPUT",
    input,
    ";",
    "RUN;")
}

# -----------------------------------------------------------------------------
# generate_example_raw()
#   Writes the synthetic CORE .asc and .sas into the HCUP folder layout.
#   Returns a list with the paths it created.
# -----------------------------------------------------------------------------
generate_example_raw <- function(raw_root, loadprog_dir,
                                  state = "EX", stream = "SEDD", year = 2021,
                                  seed = 42) {
  set.seed(seed)

  # --- Real ICD-10-CM codes that the crosswalk matches, by sector/determination
  ag_true   <- "V840XXA"   # single -> "1: true case, Agriculture"
  ag_susp   <- "V8002XA"   # single -> "2: ... suspected Agriculture"
  fishing   <- "V9002XA"   # single -> "2: ... suspected Fishing"
  forestry  <- "Y92821"    # single -> "2: ... suspected Forestry"
  multi_a   <- "V80929A"   # multi combo -> "2: ... suspected Agriculture"
  multi_b   <- "Y9271"     #   (V80929A + Y9271)
  # Codes NOT in the crosswalk (should be filtered out by Stage 1):
  non_aff   <- c("J069", "E119", "S52501A", "M25511", "R079")

  # A clinical injury code to sit in a second dx slot on some AFF records,
  # so body-region / nature classification has something to read.
  inj <- c("S61411A", "S42001A", "T230XXA", "W000XXA")

  mk <- function(i, dx1, dx2 = "", dx3 = "", dx4 = "", age = NA) {
    list(
      KEY     = sprintf("EX%013d", i),
      AYEAR   = year,
      AMONTH  = sample(1:12, 1),
      AGE     = if (is.na(age)) sample(18:72, 1) else age,
      FEMALE  = sample(0:1, 1),
      RACE    = sample(1:6, 1),
      I10_DX1 = dx1, I10_DX2 = dx2, I10_DX3 = dx3, I10_DX4 = dx4
    )
  }

  recs <- list(
    # --- AFF single-code matches (one+ of each sector/determination) ----------
    mk( 1, ag_true,  sample(inj, 1)),
    mk( 2, ag_true,  "", "", "", age = 9),          # a pediatric AFF case
    mk( 3, ag_susp,  sample(inj, 1)),
    mk( 4, ag_susp),
    mk( 5, fishing,  sample(inj, 1)),
    mk( 6, fishing),
    mk( 7, forestry, sample(inj, 1)),
    # --- AFF multi-code combination (needs two specific codes together) -------
    mk( 8, multi_a,  multi_b),
    mk( 9, multi_b,  multi_a),                       # order shouldn't matter
    # --- Non-AFF records: must be dropped by the Stage-1 crosswalk filter -----
    mk(10, non_aff[1]),
    mk(11, non_aff[2], non_aff[3]),
    mk(12, non_aff[3]),
    mk(13, non_aff[4], non_aff[5]),
    mk(14, non_aff[5]),
    mk(15, "J45909")                                 # asthma, non-injury
  )

  core_dir <- file.path(raw_root, state,
                        sprintf("%s_%sC_%d_CORE", state, stream, year))
  dir.create(core_dir,     recursive = TRUE, showWarnings = FALSE)
  dir.create(loadprog_dir, recursive = TRUE, showWarnings = FALSE)

  asc_path <- file.path(core_dir,
                        sprintf("%s_%s_%d_CORE.asc", state, stream, year))
  sas_path <- file.path(loadprog_dir,
                        sprintf("%s_%s_%d_CORE.sas", state, stream, year))

  # Two header lines (HCUP FIRSTOBS=3 -> the reader skips 2), then the data.
  body  <- vapply(recs, .ex_pack, character(1))
  lines <- c("SYNTHETIC HCUP EXAMPLE -- header line 1 (skipped)",
             "SYNTHETIC HCUP EXAMPLE -- header line 2 (skipped)",
             body)
  writeLines(lines, asc_path)
  writeLines(.ex_load_program(), sas_path)

  message("Wrote synthetic CORE : ", asc_path, " (", length(recs), " records)")
  message("Wrote load program   : ", sas_path)

  list(asc = asc_path, sas = sas_path, core_dir = core_dir,
       state = state, stream = stream, year = year, n = length(recs))
}

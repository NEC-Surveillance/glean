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
# build_aff_files_from_raw.R
# Convert raw HCUP ASCII -> the pipeline-ready AFF "_cases" files, so a state
# that only has raw data (e.g. RI) runs through run_SEDD exactly like a state
# with Nicole-pre-processed files. This is the general "run from raw" on-ramp:
# a public user with only raw HCUP downloads can build their own _cases files.
#
# How it works:
#   load_year_raw() (load_raw.R) already reads raw CORE, applies the stage-1
#   crosswalk, and attaches charges + dx_pr -- i.e. it produces the full AFF
#   record. We simply write that out as one all-in-one "_cases" file per year.
#   LoadMe's load_chgs()/load_dx_pr() then find no separate files and skip, so
#   the charge/dx_pr columns already in the cases file are used as-is.
#
# Output format toggle:
#   "rds" -- robust, fast, lossless at any size  (recommended, esp. big states)
#   "sas" -- haven::write_sas(); zero reader change, but fragile on big/wide
#            files. Fine for small states like RI.
#   (load_cases() reads whichever of _cases.rds / _cases.sas7bdat exists.)
#
# Requires sourced first (same as the raw loader):
#   load_hcup_ascii.R, stage1_apply_crosswalk.R, LoadMe.R, FlagMe.R, load_raw.R
#
# Usage:
#   cfg_raw <- list(
#     RAW_DATA_ROOT  = "C:/Users/NYCAMH/HCUP/RAW/",   # parent of <ST>/ folders
#     LOADPROG_DIR   = "C:/Users/NYCAMH/HCUP/LoadPrograms/",
#     SINGLE_XWALK   = file.path(LOOKUP_PATH, "SingleICD10-OIICS3-2022-update.csv"),
#     MULTIPLE_XWALK = file.path(LOOKUP_PATH, "MultipleICD10-OIICS3-2022-update.csv"),
#     years          = 2018:2022,
#     age_var        = "AGE", age_type = "continuous",
#     file_prefix    = "ri_sedd"
#   )
#   build_aff_files("RI", "SEDD", cfg_raw,
#                   out_dir = STATE_CONFIG$RI$data_path, format = "rds")
# =============================================================================

library(haven)

# -----------------------------------------------------------------------------
# build_aff_files()
#   state, stream : e.g. "RI", "SEDD"
#   cfg           : raw cfg (RAW_DATA_ROOT, LOADPROG_DIR, SINGLE/MULTIPLE_XWALK,
#                   years, age_var, age_type, file_prefix)
#   out_dir       : where to write (default cfg$data_path if present) -- this
#                   must be the state's data_path in state_config so run_SEDD
#                   finds the files.
#   format        : "rds" or "sas"
# -----------------------------------------------------------------------------
build_aff_files <- function(state, stream, cfg,
                            out_dir     = cfg$data_path,
                            format      = c("rds", "sas"),
                            file_prefix = cfg$file_prefix) {
  
  format <- match.arg(format)
  if (is.null(out_dir)) stop("build_aff_files(): out_dir is NULL -- pass the ",
                             "state's data_path so run_SEDD can find the files.")
  if (is.null(file_prefix)) stop("build_aff_files(): file_prefix is NULL.")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  ext <- if (format == "rds") "rds" else "sas7bdat"
  
  n_written <- 0L
  for (yr in cfg$years) {
    message("\n==== Building AFF cases file: ", state, " ", stream, " ", yr,
            " (", format, ") ====")
    
    cases <- tryCatch(
      load_year_raw(state, stream, yr, cfg),
      error = function(e) { message("  !! ", conditionMessage(e)); NULL }
    )
    if (is.null(cases) || !nrow(cases)) {
      message("  no AFF cases for ", yr, " -- no file written")
      next
    }
    
    out_path <- file.path(out_dir, paste0(file_prefix, "_", yr, "_cases.", ext))
    if (format == "rds") {
      saveRDS(cases, out_path)
    } else {
      # SAS variable names: <=32 chars, must start with a letter/underscore.
      # haven::write_sas is best-effort; .rds avoids these limits entirely.
      haven::write_sas(cases, out_path)
    }
    message("  wrote ", basename(out_path),
            "  (", nrow(cases), " cases, ", ncol(cases), " cols)")
    n_written <- n_written + 1L
  }
  
  message("\nDone. ", n_written, " AFF cases file(s) written to: ", out_dir)
  message("run_SEDD will now read ", state, " like any pre-processed state ",
          "(load_chgs/load_dx_pr find no separate files and skip; the ",
          "charge/dx_pr columns are already in the cases file).")
  invisible(NULL)
}

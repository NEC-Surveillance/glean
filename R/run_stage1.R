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
# run_stage1.R
# STAGE 1 -- build the pipeline-ready AFF "_cases" files from raw HCUP data.
#
# THIS IS THE FIRST STEP of the pipeline for anyone starting from raw HCUP
# downloads (the usual case). For each state, it reads the raw CORE ASCII,
# applies the OIICS crosswalk to keep only AFF-related injury records, attaches
# charges and diagnosis/procedure groups, and writes one "_cases" file per
# year into that state's data_path.
#
#   run_SEDD.R / run_SID.R then read those _cases files. If you already have
#   pre-processed _cases files (e.g. produced elsewhere), you can skip Stage 1
#   entirely and run run_SEDD / run_SID directly.
#
# Safe to re-run: a year whose _cases file already exists is skipped, so an
# interrupted build resumes where it left off. Delete a _cases file (or set
# STAGE1_FORCE_REBUILD <- TRUE) to rebuild it.
#
# USAGE: run R with the working directory set to the repository root, create
#   config.R from config_template.R, then:
#     source(file.path("R", "run_stage1.R"))
#
# Requires (sourced below): load_hcup_ascii.R, stage1_apply_crosswalk.R,
#   LoadMe.R, FlagMe.R, load_raw.R, build_aff_files.R, and the state configs.
#
# Pipeline developed by:
#   New York Center for Agricultural Medicine and Health (NYCAMH) /
#   Northeast Center for Occupational Health and Safety (NEC),
#   Bassett Medical Center, Cooperstown, New York. CDC-NIOSH 2U54OH007542.
# =============================================================================

# (0) Load site configuration (expects config.R, created from config_template.R)
if (!exists("CODE_DIR")) {
  if (file.exists("config.R")) source("config.R") else
    stop("config.R not found. Set the working directory to the repository root ",
         "and create config.R from config_template.R.")
}

# (1) Stage-1 scripts + both state configs
source(file.path(CODE_DIR, "load_hcup_ascii.R"))
source(file.path(CODE_DIR, "stage1_apply_crosswalk.R"))
source(file.path(CODE_DIR, "LoadMe.R"))
source(file.path(CODE_DIR, "FlagMe.R"))
source(file.path(CODE_DIR, "load_raw.R"))
source(file.path(CODE_DIR, "build_aff_files.R"))
source(file.path(CODE_DIR, "state_config_SEDD.R"))
source(file.path(CODE_DIR, "state_config_SID.R"))

# -----------------------------------------------------------------------------
# (2) Options  (override in config.R if you like)
# -----------------------------------------------------------------------------
# Which streams to build. Defaults to both.
if (!exists("STAGE1_STREAMS"))       STAGE1_STREAMS       <- c("SEDD", "SID")
# Output file format for the _cases files: "rds" (recommended) or "sas".
if (!exists("STAGE1_FORMAT"))        STAGE1_FORMAT        <- "rds"
# TRUE rebuilds every year even if a _cases file already exists.
if (!exists("STAGE1_FORCE_REBUILD")) STAGE1_FORCE_REBUILD <- FALSE

# -----------------------------------------------------------------------------
# (3) Merge global config paths with a per-state state_config entry into the
#     raw cfg that build_aff_files()/load_year_raw() expect.
# -----------------------------------------------------------------------------
.raw_cfg_for <- function(state_entry) {
  modifyList(state_entry, list(
    RAW_DATA_ROOT  = RAW_DATA_ROOT,
    LOADPROG_DIR   = LOADPROG_DIR,
    SINGLE_XWALK   = SINGLE_XWALK,
    MULTIPLE_XWALK = MULTIPLE_XWALK
  ))
}

# Years still needing a _cases file for this state/prefix in out_dir.
.missing_years <- function(cfg, out_dir) {
  if (isTRUE(STAGE1_FORCE_REBUILD)) return(cfg$years)
  Filter(function(yr) {
    stem <- file.path(out_dir, paste0(cfg$file_prefix, "_", yr, "_cases."))
    !file.exists(paste0(stem, "rds")) && !file.exists(paste0(stem, "sas7bdat"))
  }, cfg$years)
}

# -----------------------------------------------------------------------------
# (4) Build one stream across its states.
# -----------------------------------------------------------------------------
.build_stream <- function(stream, state_cfg_list, states) {
  message("\n", strrep("#", 60))
  message("# STAGE 1 -- ", stream, "  (", paste(states, collapse = ", "), ")")
  message(strrep("#", 60))

  for (state in states) {
    entry <- state_cfg_list[[state]]
    if (is.null(entry)) {
      message("  (", state, ": no ", stream, " config entry -- skipping)")
      next
    }
    cfg     <- .raw_cfg_for(entry)
    out_dir <- entry$data_path
    todo    <- .missing_years(cfg, out_dir)

    if (!length(todo)) {
      message("\n[", state, " ", stream, "] all _cases files present -- skipping.")
      next
    }
    message("\n[", state, " ", stream, "] building years: ",
            paste(unlist(todo), collapse = ", "))

    cfg_todo <- modifyList(cfg, list(years = unlist(todo)))
    tryCatch(
      build_aff_files(state, stream, cfg_todo,
                      out_dir     = out_dir,
                      format      = STAGE1_FORMAT,
                      file_prefix = cfg$file_prefix),
      error = function(e)
        message("  !! ERROR building ", state, " ", stream, ": ",
                conditionMessage(e))
    )
  }
}

# -----------------------------------------------------------------------------
# (5) Run
#   SEDD states : STATE_CONFIG entries that are not sid_only
#   SID states  : every SID_STATE_CONFIG entry
#   (both intersected with STATES_TO_PROCESS from config.R)
# -----------------------------------------------------------------------------
if ("SEDD" %in% STAGE1_STREAMS) {
  sedd_build <- intersect(
    STATES_TO_PROCESS,
    names(Filter(function(s) !isTRUE(s$sid_only), STATE_CONFIG))
  )
  .build_stream("SEDD", STATE_CONFIG, sedd_build)
}

if ("SID" %in% STAGE1_STREAMS) {
  sid_build <- intersect(STATES_TO_PROCESS, names(SID_STATE_CONFIG))
  .build_stream("SID", SID_STATE_CONFIG, sid_build)
}

message("\nStage 1 complete. Next: source R/run_SEDD.R and/or R/run_SID.R.")

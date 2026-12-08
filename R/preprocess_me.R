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
# preprocess_me.R
#
# Converts ME SEDD charge files from wide format (REVCD1..REVCDn, no dollars)
# to NY-equivalent long format (KEY, REVCODE, CHARGE) so they can pass
# through load_chgs() without modification.
#
# ME charge files have revenue codes only -- no dollar amounts.
# CHARGE is set to NA throughout; ME contributes service type profiles
# but not cost data.
#
# Run once per state data refresh before running process_state("ME").
# Output files are written to the ME data directory with the same naming
# convention as NY: me_sedd_YYYY_chgs_cases.sas7bdat is replaced by
# a preprocessed CSV that load_chgs() can read.
#
# NOTE: Because we are writing CSV not SAS, load_chgs() needs a small
# tweak to try .csv if .sas7bdat is not found -- see note at bottom.
# =============================================================================


library(haven)
library(dplyr)
library(tidyr)
library(readr)

preprocess_me_charges <- function(
    data_path   = "C:/Users/NYCAMH/HCUP/ME/",
    years       = 2018:2022,
    file_prefix = "me_sedd") {
  
  # IMPORTANT NOTE FOR DATA MANAGERS:
  # The preprocessed CSV files created by this function:
  #   me_sedd_YYYY_chgs_cases_long.csv
  # are PIPELINE OUTPUTS -- do NOT delete or overwrite when refreshing
  # source data. Original SAS charge files are renamed to .bak/.bak2
  # by this function. If new SAS files appear after a data refresh,
  # re-running this function will reprocess and rename them.
  
  for (yr in years) {
    
    infile <- file.path(data_path,
                        paste0(file_prefix, "_", yr,
                               "_chgs_cases.sas7bdat"))
    
    outfile <- file.path(data_path,
                         paste0(file_prefix, "_", yr,
                                "_chgs_cases_long.csv"))
    
    if (!file.exists(infile)) {
      message("ME charge file not found for year ", yr,
              " -- skipping (may already be renamed to .bak)")
      next
    }
    
    message("Processing ME charges year ", yr, " ...")
    
    raw <- read_sas(infile)
    
    revcd_cols <- names(raw)[grepl("^REVCD\\d+$", names(raw))]
    
    message("  Found ", length(revcd_cols),
            " revenue code columns, ",
            nrow(raw), " visits")
    
    long <- raw %>%
      mutate(KEY = as.character(KEY)) %>%
      select(KEY, all_of(revcd_cols)) %>%
      pivot_longer(
        cols      = all_of(revcd_cols),
        names_to  = "revcd_position",
        values_to = "REVCODE"
      ) %>%
      filter(!is.na(REVCODE), REVCODE != "") %>%
      mutate(
        CHARGE   = NA_real_,
        CPTHCPCS = NA_character_,
        SERVDAY  = NA_real_,
        UNITS    = NA_real_
      ) %>%
      select(KEY, REVCODE, CHARGE, CPTHCPCS, SERVDAY, UNITS)
    
    message("  Long format: ", nrow(long), " charge lines")
    
    write_csv(long, outfile)
    message("  Written to: ", basename(outfile))
    
    # Rename original SAS file so CSV is found first on subsequent runs.
    # Handles multiple data refreshes by incrementing suffix.
    bak_file <- paste0(infile, ".bak")
    if (file.exists(bak_file)) {
      bak_file <- paste0(infile, ".bak2")
    }
    if (file.exists(bak_file)) {
      bak_file <- paste0(infile, ".bak3")
    }
    file.rename(infile, bak_file)
    message("  SAS file renamed to: ", basename(bak_file))
  }
  
  message("\nME preprocessing complete. CSVs ready for pipeline.")
}

# Run it
preprocess_me_charges()
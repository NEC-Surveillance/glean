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
# load_hcup_ascii.R  --  Stage 0: read a raw HCUP fixed-width ASCII (.asc) file
#                        into R, using HCUP's own SAS load program as the layout.
#
# No SAS required. The SAS load program is read only as a LAYOUT SPEC: its
# INPUT statement (@position VAR informat.) gives each variable's start column,
# width, type, and implied decimals. We feed that to readr::read_fwf().
#
# Public functions:
#   parse_hcup_load_program(sas_path)  -> layout data.frame
#   read_hcup_asc(asc_path, sas_path, ...) -> tibble of the data
#
# HCUP conventions handled:
#   - FIRSTOBS=3 in the load program  -> skip 2 header rows (default skip = 2)
#   - informat width/decimals from the name (N12P2F = width 12, 2 decimals;
#     $CHAR5 = 5-char text; 15. = 15-wide numeric; DATE10F/MMDDYY10 = date)
#   - negative sentinels (-9/-99..., -8..., -6..., -5) mean missing -> NA
#   - w.d numeric informats insert d implied decimals when the field has no "."
#
# Dependencies: readr, stringr
# =============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(stringr)
})

# ---- parse one informat token (no trailing dot) into width/decimals/type -----
.hcup_parse_informat <- function(fmt) {
  if (grepl("^\\$CHAR[0-9]+$", fmt))
    return(list(w = as.integer(sub("^\\$CHAR", "", fmt)), d = 0L, t = "chr"))
  if (grepl("^\\$[0-9]+$", fmt))
    return(list(w = as.integer(sub("^\\$", "", fmt)), d = 0L, t = "chr"))
  if (grepl("^DATE[0-9]+F?$", fmt) || grepl("^MMDDYY[0-9]+$", fmt))
    return(list(w = as.integer(gsub("[^0-9]", "", fmt)), d = 0L, t = "date"))
  if (grepl("^N[0-9]+P[0-9]+F$", fmt))
    return(list(w = as.integer(sub("^N([0-9]+)P.*$", "\\1", fmt)),
                d = as.integer(sub(".*P([0-9]+)F$", "\\1", fmt)), t = "num"))
  if (grepl("^N[0-9]+PF$", fmt))
    return(list(w = as.integer(sub("^N([0-9]+)PF$", "\\1", fmt)), d = 0L, t = "num"))
  if (grepl("^[0-9]+$", fmt))                       # plain width, e.g. KEY "15."
    return(list(w = as.integer(fmt), d = 0L, t = "num"))
  stop("Unrecognized HCUP informat: '", fmt, "'")
}

# ---- parse a HCUP SAS load program into a fixed-width layout table -----------
parse_hcup_load_program <- function(sas_path) {
  lines <- readLines(sas_path, warn = FALSE)
  # Only INPUT entries carry "@<pos> <VAR> <informat>." -- PROC FORMAT / ATTRIB
  # lines never match, so we can scan the whole file safely.
  pat <- "@\\s*([0-9]+)\\s+([A-Za-z_][A-Za-z0-9_]*)\\s+(\\$?[A-Za-z0-9]+)\\."
  m <- str_match(lines, pat)
  m <- m[!is.na(m[, 1]), , drop = FALSE]
  if (!nrow(m)) stop("No INPUT '@position VAR informat.' entries in ", sas_path)
  
  start <- as.integer(m[, 2]); var <- m[, 3]; informat <- m[, 4]
  pr    <- lapply(informat, .hcup_parse_informat)
  width <- vapply(pr, `[[`, integer(1), "w")
  dec   <- vapply(pr, `[[`, integer(1), "d")
  type  <- vapply(pr, `[[`, character(1), "t")
  
  lay <- data.frame(var = var, start = start, end = start + width - 1L,
                    width = width, dec = dec, type = type,
                    informat = informat, stringsAsFactors = FALSE)
  lay <- lay[order(lay$start), ]
  rownames(lay) <- NULL
  lay
}

# ---- read the .asc using a layout parsed from its load program --------------
# asc_path : path to the extracted fixed-width ASCII data file
# sas_path : path to the matching HCUP SAS load program (layout only)
# keep     : optional character vector of variables to keep (default all)
# skip     : header rows to skip (HCUP FIRSTOBS=3 -> 2)
read_hcup_asc <- function(asc_path, sas_path, keep = NULL, skip = 2L,
                          char_vars = c("KEY", "VisitLink", "DaysToEvent"),
                          n_max = Inf, progress = FALSE) {
  layout <- parse_hcup_load_program(sas_path)
  
  # Parse ONLY the requested columns -- huge speed/memory win on wide HCUP
  # files (CORE is ~1,100 columns; the pipeline uses far fewer).
  if (!is.null(keep)) {
    layout <- layout[layout$var %in% keep, , drop = FALSE]
    if (!nrow(layout))
      stop("read_hcup_asc(): none of `keep` matched the layout's variables.")
  }
  
  df <- read_fwf(
    asc_path,
    col_positions = fwf_positions(layout$start, layout$end, layout$var),
    col_types     = cols(.default = col_character()),
    skip          = skip, n_max = n_max, progress = progress
  )
  
  # Type-convert per the layout
  for (i in seq_len(nrow(layout))) {
    v <- layout$var[i]
    if (is.null(df[[v]])) next
    raw <- str_trim(df[[v]])
    raw[raw == ""] <- NA_character_
    
    # Identifiers (KEY, revisit vars) stay character to avoid precision/
    # leading-zero problems and to keep joins exact.
    if (v %in% char_vars) {
      df[[v]] <- raw
      next
    }
    
    if (layout$type[i] == "chr") {
      df[[v]] <- raw
      
    } else if (layout$type[i] == "date") {
      df[[v]] <- suppressWarnings(as.Date(raw, format = "%m/%d/%Y"))
      
    } else {                                   # numeric
      num <- suppressWarnings(as.numeric(raw))
      # implied decimals: if field had no "." but informat has d>0, scale down
      d <- layout$dec[i]
      if (d > 0) {
        no_dot <- !is.na(raw) & !grepl("\\.", raw)
        num[no_dot] <- num[no_dot] / (10^d)
      }
      # HCUP negative sentinels (-5/-6/-8/-9 families) = missing
      num[!is.na(num) & num < 0] <- NA_real_
      df[[v]] <- num
    }
  }
  
  df
}
